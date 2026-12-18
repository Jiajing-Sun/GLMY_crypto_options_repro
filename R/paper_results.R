# Construct window-aligned market outcomes and the paper's empirical tables.
suppressPackageStartupMessages(library(data.table))
data.table::setDTthreads(1L)
source("spot.R")
dir.create("tables", showWarnings = FALSE)

top_decile <- function(x) x >= stats::quantile(x, .90, names = FALSE)
zscore <- function(x) as.numeric(scale(x))
jaccard <- function(x, y) sum(x & y) / sum(x | y)
read_dates <- function(path) {
  if (!file.exists(path)) stop("Required input is missing: ", path, call. = FALSE)
  dat <- fread(path)
  dat[, date := as.Date(date)]
  dat
}

# Use t+1 through t+h. Windows without the full forward sample remain missing.
forward_extreme <- function(x, h, stat) {
  answer <- rep(NA_real_, length(x))
  if (length(x) > h) {
    end_points <- seq_len(length(x) - h)
    answer[end_points] <- vapply(end_points, function(i) stat(x[i + seq_len(h)]), numeric(1L))
  }
  answer
}
assets <- c("BTC", "ETH")
source_table <- function(asset, name) {
  read_dates(file.path("topology", "outputs", paste0(tolower(asset), "_validated"), paste0(name, ".csv")))
}
regime_inputs <- lapply(assets, function(asset) {
  scores <- source_table(asset, "topology_summary_dual")[, .(date, joint_score)]
  stopifnot(!anyDuplicated(scores$date), all(is.finite(scores$joint_score)))
  close <- asset_prices(asset)
  drawdown <- forward_extreme(close$drawdown, 30, min)
  scores[, future_min_drawdown30 := drawdown[match(date, close$date)]]
  setnames(scores, c("joint_score", "future_min_drawdown30"), paste0(tolower(asset), c("_joint_score", "_future_min_drawdown30")))
  scores
})
regime <- merge(regime_inputs[[1L]], regime_inputs[[2L]], by = "date")
regime[, btc_burst := top_decile(btc_joint_score)]
regime[, eth_burst := top_decile(eth_joint_score)]
regime[, category := fcase(btc_burst & eth_burst, "synchronized",
                          btc_burst, "BTC-only", eth_burst, "ETH-only", default = "quiet")]
fwrite(regime, "two_asset_regimes_beta1.csv")
# Rotate one sequence to preserve its spacing and marginal frequency.
offsets <- 0:(nrow(regime) - 1L)
overlaps <- vapply(offsets, function(k) {
  idx <- (offsets + k) %% nrow(regime) + 1L
  sum(regime$btc_burst & regime$eth_burst[idx])
}, integer(1L))
fwrite(data.table(offset_windows = offsets, synchronized = overlaps), "tables/circular_overlap.csv")
if ("regimes" %in% commandArgs(trailingOnly = TRUE)) quit(save = "no")

stress <- read_dates("chain/stablecoin_daily.csv")[, .(date, stablecoin_stress_z)]
funding <- read_dates("binance/daily/binance_official_funding_daily.csv")
symbols <- paste0(assets, "USDT")
funding <- funding[symbol %in% symbols & date %in% regime$date]
stopifnot(!anyDuplicated(funding, by = c("date", "symbol")),
          nrow(funding) == length(symbols) * nrow(regime),
          "funding_mean" %in% names(funding), all(is.finite(funding$funding_mean)))
primary <- read_dates("market_index/daily_market_pressure.csv")
primary <- primary[method == "dynamic_top100" & lagged_median_volume_floor_usd == 1000000,
                   .(date, market_stress_index = pressure_reference)]
regime <- merge(merge(regime, primary, by = "date", all.x = TRUE), stress, by = "date", all.x = TRUE)
paired <- regime[is.finite(stablecoin_stress_z) & is.finite(market_stress_index)]
fwrite(paired, "external.csv")
regime_order <- c("quiet", "BTC-only", "ETH-only", "synchronized")
means <- function(dat, label) {
  out <- dat[, .(n = .N, dd_n = sum(is.finite(btc_future_min_drawdown30)),
                 btc_dd = mean(btc_future_min_drawdown30, na.rm = TRUE),
                 eth_dd = mean(eth_future_min_drawdown30, na.rm = TRUE),
                 stable = mean(stablecoin_stress_z, na.rm = TRUE),
                 market = mean(market_stress_index, na.rm = TRUE)), by = category]
  out[match(regime_order, category)][, sample := label]
}
fwrite(rbind(means(regime, "overall"), means(paired, "paired")), "tables/regimes.csv")

# Resample calendar blocks together for both comparison groups.
# Match the study's random stream for the resampling counts. All estimates are computed in R.
bootstrap_counts <- function(blocks, days, reps) {
  seed <- 20261218L + days
  filename <- file.path("cache", sprintf("block_counts_%d_%d_%d.bin", blocks, seed, reps))
  if (!file.exists(filename)) {
    dir.create("cache", showWarnings = FALSE)
    python <- Sys.getenv("GLMY_PYTHON", unset = "python3")
    script <- file.path("tools", "block_counts.py")
    status <- system2(python, shQuote(c(script, blocks, seed, reps, filename)))
    if (status != 0L) stop("Could not generate calendar-block draws using NumPy.")
  }
  draws <- readBin(filename, integer(), n = blocks * reps, size = 4L, endian = "little")
  stopifnot(length(draws) == blocks * reps, all(draws >= 0L))
  weights <- matrix(draws, ncol = blocks, byrow = TRUE)
  stopifnot(all(rowSums(weights) == blocks))
  weights
}
block_contrast <- function(dat, measure, block_days, reps = 4999L) {
  x <- dat[is.finite(get(measure)), .(date, category, value = get(measure))]
  x[, block := as.integer(date - as.Date("2020-09-01")) %/% block_days]
  cross <- CJ(block = unique(x$block), category = regime_order)
  sums <- x[, .(n = .N, total = sum(value)), by = .(block, category)]
  panel <- sums[cross, on = .(block, category)]
  panel[is.na(n), c("n","total") := list(0L,0)]
  counts <- as.matrix(dcast(panel, block ~ category, value.var = "n")[, ..regime_order])
  totals <- as.matrix(dcast(panel, block ~ category, value.var = "total")[, ..regime_order])
  weights <- bootstrap_counts(nrow(counts), block_days, reps)
  draws <- (weights %*% totals) / (weights %*% counts)
  result <- lapply(seq_along(regime_order), function(i) {
    diffs <- draws[, i] - draws[, 1L]
    valid <- is.finite(diffs)
    bounds <- if (any(valid)) quantile(diffs[valid], c(.025, .975), names = FALSE) else c(NA,NA)
    point <- colSums(totals) / colSums(counts)
    data.table(category = regime_order[i], n = sum(counts[,i]),
               n_quiet = sum(counts[,1L]), calendar_block_days = block_days,
               bootstrap_valid = sum(valid), mean = point[i], quiet_mean = point[1L],
               minus_quiet = point[i] - point[1L], ci95_low = bounds[1L], ci95_high = bounds[2L])
  })
  rbindlist(result)
}

sample_sets <- list(full = regime, paired = paired)
fields <- c("btc_future_min_drawdown30", "eth_future_min_drawdown30", "market_stress_index", "stablecoin_stress_z")
intervals <- rbindlist(lapply(names(sample_sets), function(sample_name) {
  rbindlist(lapply(fields, function(field) {
    rbindlist(lapply(c(30L,45L,60L), function(days) block_contrast(sample_sets[[sample_name]], field, days)))[
      , c("sample", "measure") := list(sample_name,field)]
  }))
}))
fwrite(intervals, "tables/block_intervals.csv")

basket_methods <- c("dynamic_top50","dynamic_top100","fixed100_clean")
provider_paths <- c(CG = "market_index/daily_market_pressure.csv", CMC = "market_index/cmc/daily_market_pressure.csv")
read_pressure <- function(provider) {
  panel <- read_dates(provider_paths[[provider]])
  if (provider == "CMC") panel <- panel[date >= as.Date("2025-08-01")]
  stopifnot(!anyDuplicated(panel, by = c("date","method","lagged_median_volume_floor_usd")))
  panel
}
pressure <- rbindlist(lapply(names(provider_paths), function(provider) {
  x <- read_pressure(provider)
  rbindlist(lapply(sort(unique(x$lagged_median_volume_floor_usd)), function(volume) {
    wide <- dcast(x[lagged_median_volume_floor_usd == volume], date ~ method, value.var = "pressure_reference")
    rbindlist(lapply(names(sample_sets), function(sample_name) {
      same_dates <- merge(sample_sets[[sample_name]][, .(date, category)], wide, by = "date")
      same_dates <- same_dates[complete.cases(same_dates[, ..basket_methods])]
      rbindlist(lapply(basket_methods, function(method) {
        block_contrast(same_dates, method, 30L)[, c("provider","method","volume","sample") :=
                                               list(provider,method,volume,sample_name)]
      }))
    }))
  }))
}))
fwrite(pressure, "tables/pressure.csv")

# Compare both providers with the same outcome window dates and same three baskets.
provider_wide <- lapply(names(provider_paths), function(provider) {
  x <- read_pressure(provider)
  x <- dcast(x[lagged_median_volume_floor_usd == 1000000], date ~ method, value.var = "pressure_reference")
  setnames(x, basket_methods, paste0(provider, "_", basket_methods))
  x
})
matched <- Reduce(function(a,b) merge(a,b,by="date"),
                  c(list(regime[, .(date,category)]),provider_wide))
matched <- matched[complete.cases(matched)]
matched_results <- rbindlist(lapply(setdiff(names(matched),c("date","category")), function(field) {
  block_contrast(matched, field, 30L)[, index := field]
}))
fwrite(matched, "tables/pressure_common_dates.csv")
fwrite(matched_results, "tables/pressure_matched_dates.csv")

auc <- function(score, outcome, upper = TRUE) {
  stopifnot(all(is.finite(score)))
  use <- is.finite(outcome)
  values <- outcome[use]
  cutoff <- stats::quantile(values, if (upper) .90 else .10)
  event <- if (upper) values >= cutoff else values <= cutoff
  n <- sum(event)
  (sum(rank(score[use])[event]) - n * (n + 1) / 2) / (n * (length(event) - n))
}
panels <- list()
density_rows <- list()
residual_burst <- list()
coverage_rows <- list()
selected <- setNames(lapply(assets, function(asset) {
  fread(file.path("topology","outputs",paste0(tolower(asset),"_validated"),"selected_nodes.csv"))$node
}),assets)
shared <- intersect(selected[["BTC"]],selected[["ETH"]])

for (asset in assets) {
  score <- source_table(asset, "topology_summary_dual")
  bench <- source_table(asset, "benchmark_metrics")
  beta2 <- source_table(asset, "higher_order_joint_beta2_summary")
  density <- read_dates(file.path("tables",paste0("fixed_threshold_",asset,".csv")))
  edges <- read_dates(file.path("tables",paste0("edges_",asset,".csv")))
  stopifnot(all(score$date == bench$date), all(score$date == density$date),
            all(score$date == edges$date), all(score$date == beta2$date), all(score$date == regime$date))
  bench[, backbone_density := density$backbone_density]
  metrics <- c("iv_tfi","flow_tfi","joint_score","dy_total_connectedness","mean_abs_corr",
               "mst_mean_abs_corr","backbone_density","forman_backbone_curvature")
  benchmark <- rbindlist(lapply(metrics, function(metric) {
    data.table(metric = metric, dd = auc(bench[[metric]], bench$future_min_drawdown30, FALSE),
               rv = auc(bench[[metric]], bench$future_rv14, TRUE))
  }))
  fwrite(benchmark, file.path("tables",paste0("benchmark_",asset,".csv")))

  y <- score$joint_score
  edge_count <- edges$joint_edgecount_score
  density_value <- bench$backbone_density
  residual <- stats::resid(stats::lm(y ~ edge_count + density_value))
  edge_resid <- stats::resid(stats::lm(y ~ edge_count))
  baseline <- top_decile(y)
  filtered <- top_decile(residual)
  residual_burst[[asset]] <- filtered
  high_edge_count <- top_decile(edge_count)
  field <- paste0(tolower(asset),"_future_min_drawdown30")
  contrast <- function(v, flag) mean(v[flag],na.rm=TRUE)-mean(v[!flag],na.rm=TRUE)
  checks <- cbind(regime[[field]],
                  paired$stablecoin_stress_z[match(regime$date,paired$date)],
                  paired$market_stress_index[match(regime$date,paired$date)])
  signs <- apply(checks,2,contrast, flag=filtered)
  density_rows[[asset]] <- data.table(
    asset=asset, edgeonly_r2=1-var(edge_resid)/var(y), edgeonly_jac=jaccard(baseline,top_decile(edge_resid)),
    corr=cor(y,edge_count), overlap=sum(baseline & high_edge_count), n_both=sum(score$joint_burst),
    overlap_both=sum(score$joint_burst & high_edge_count), r2=1-var(residual)/var(y),
    jaccard=jaccard(baseline,filtered), dd=signs[1L], stable=signs[2L], market=signs[3L],
    preserve=sum(signs * apply(checks,2,contrast,flag=baseline)>0), corr2=cor(y,beta2$joint_beta2_score),
    overlap2=sum(baseline & top_decile(beta2$joint_beta2_score))
  )

  daily <- asset_prices(asset)
  spot <- daily$spot_w
  low <- forward_extreme(spot,30,min)/spot-1
  high <- forward_extreme(spot,30,max)/spot-1
  panels[[asset]] <- bench[, .(date, backbone_density, current_abs_drawdown, current_vol_7d)]
  panels[[asset]][, c("joint_std","edge_std","eth","asset","Downside","Upside","residual") :=
    list(zscore(y),zscore(edge_count),as.integer(asset=="ETH"),asset,
         low[match(date,daily$date)],high[match(date,daily$date)],residual)]
  panels[[asset]][, ("Two-sided") := pmax(Upside, abs(Downside))]

  raw <- read_dates(file.path("topology","cache",tolower(asset),"daily_bucket_aggregate_dual_graphs.csv.gz"))
  coverage_rows[[asset]] <- rbindlist(lapply(c("retained","shared"), function(core) {
    members <- if (core == "retained") selected[[asset]] else shared
    hit <- raw$node %in% members
    shares <- vapply(c("gross_premium_usd","vol","n_trades"), function(col) sum(raw[[col]][hit])/sum(raw[[col]]), numeric(1))
    data.table(asset=asset, core=core, n=length(members), total_rows=nrow(raw),
               total_trades=sum(raw$n_trades), missing_cells=uniqueN(raw$date)*length(members)-sum(hit),
               gross_premium_usd=shares[["gross_premium_usd"]], vol=shares[["vol"]],
               n_trades=shares[["n_trades"]])
  }))
}
agree <- (residual_burst[["BTC"]]==regime$btc_burst) & (residual_burst[["ETH"]]==regime$eth_burst)
synchronized <- residual_burst[["BTC"]] & residual_burst[["ETH"]]
original <- regime$btc_burst & regime$eth_burst
density_summary <- rbindlist(density_rows)
density_summary[, c("agreement","s_inter","s_union") := list(mean(agree),sum(synchronized & original),sum(synchronized | original))]
fwrite(density_summary,"tables/density.csv")
fwrite(rbindlist(coverage_rows),"tables/coverage.csv")
nodes <- sort(union(selected[["BTC"]],selected[["ETH"]]))
fwrite(data.table(node=nodes,btc=nodes %in% selected[["BTC"]],eth=nodes %in% selected[["ETH"]],shared=nodes %in% shared),"tables/nodes.csv")

# A three-day window date is the time unit in the Newey-West covariance.
# For pooled fits, sum the two score contributions on each date before computing lags.
panel <- rbindlist(panels)
fwrite(panel,"tables/regression_panel.csv")
fit <- function(which_asset,outcome) {
  x <- if (which_asset=="Pooled") copy(panel) else panel[asset==which_asset]
  predictors <- c("joint_std","edge_std","backbone_density","current_abs_drawdown","current_vol_7d")
  if (which_asset=="Pooled") predictors <- c(predictors,"eth")
  x[, Y := get(outcome)]
  x <- x[complete.cases(x[, c("Y",predictors),with=FALSE])]
  setorder(x,date)
  model <- stats::lm(stats::reformulate(predictors,"Y"),x)
  X <- stats::model.matrix(model)
  score <- rowsum(X*stats::resid(model),x$date,reorder=TRUE)
  lag <- 10L
  cov_sum <- crossprod(score)
  for (i in seq_len(lag)) {
    n <- nrow(score)
    product <- crossprod(score[(i+1L):n,,drop=FALSE],score[seq_len(n-i),,drop=FALSE])
    cov_sum <- cov_sum + (1-i/(lag+1))*(product+t(product))
  }
  inverse <- solve(crossprod(X))
  se <- sqrt(diag(inverse %*% cov_sum %*% inverse*nrow(x)/stats::df.residual(model)))
  beta <- stats::coef(model)
  data.table(asset=which_asset,outcome=outcome,term=sub("^[(]Intercept[)]$","constant",names(beta)),
             beta=as.numeric(beta),se=as.numeric(se),p=2*stats::pt(-abs(beta/se),stats::df.residual(model)),
             n=nrow(x),r2=summary(model)$r.squared)
}
coefficients <- rbindlist(lapply(c(assets,"Pooled"), function(asset) {
  rbindlist(lapply(c("Downside","Upside","Two-sided"), function(outcome) fit(asset,outcome)))
}))
fwrite(coefficients,"tables/regressions_checked.csv")
message("Wrote matched outcomes, market-pressure contrasts, density controls and Newey-West regression tables.")
