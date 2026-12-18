
source(file.path(dirname(normalizePath(sub("^--file=", "", grep("^--file=", gsub("~+~", " ", commandArgs(FALSE), fixed = TRUE), value = TRUE)[1]), winslash = "/", mustWork = TRUE)), "runner_bootstrap.R"))

suppressPackageStartupMessages({
  library(data.table)
})

script_path <- sub("^--file=", "", grep("^--file=", gsub("~+~", " ", commandArgs(FALSE), fixed = TRUE), value = TRUE)[1])
repo_root <- if (!is.na(script_path)) normalizePath(file.path(dirname(script_path), ".."), mustWork = FALSE) else getwd()
split_root <- Sys.getenv("MANUSCRIPT_ROOT", repo_root)
analysis_root <- Sys.getenv("DERIBIT_ANALYSIS_ROOT", repo_root)
Sys.setenv(DERIBIT_ANALYSIS_ROOT = analysis_root)

source(file.path(analysis_root, "R", "common.R"))
source(file.path(analysis_root, "R", "build_topology_monitoring.R"))
source(file.path(analysis_root, "R", "build_two_asset_system_extension.R"))

cache_dir <- file.path(split_root, "cache", "s4_sensitivity")
table_dir <- file.path(split_root, "tables")
dir.create(cache_dir, recursive = TRUE, showWarnings = FALSE)
dir.create(table_dir, recursive = TRUE, showWarnings = FALSE)

source("../topology_fast/solver.R");source("../topology_fast/lag.R")
source("R/fast_benchmark.R");source("../spot.R")
compute_forward_targets_two_asset <- compute_forward_targets
base_common <- fread('../two_asset_regimes_beta1.csv')
if(file.exists('../external.csv')){
 ext=fread('../external.csv')[,.(date,stablecoin_stress_z,market_stress_index)]
 base_common=merge(base_common,ext,by='date',all.x=TRUE)
}else base_common[,c("stablecoin_stress_z","market_stress_index"):=list(NA_real_,NA_real_)]
base_common[, date := as.Date(date)]
baseline_dates <- base_common$date
baseline_end <- max(base_common$date, na.rm = TRUE)

baseline_end <- as.Date('2026-12-17')
asset_daily_path <- function(asset) file.path(analysis_root, 'cache',tolower(asset),'daily_bucket_aggregate_dual_graphs.csv.gz')
baseline_bundle_path <- function(asset) file.path(analysis_root,'cache',paste0(tolower(asset),'_validated'),'analysis_bundle_dual_graphs.rds')
asset_market_daily <- asset_prices
safe_z <- function(x) {
  out <- rep(NA_real_, length(x))
  ok <- is.finite(x)
  if (!any(ok)) return(out)
  s <- stats::sd(x[ok], na.rm = TRUE)
  m <- mean(x[ok], na.rm = TRUE)
  if (!is.finite(s) || s <= 0 || !is.finite(m)) {
    out[ok] <- 0
  } else {
    out[ok] <- (x[ok] - m) / s
  }
  out
}

safe_top_decile <- function(x) {
  out <- rep(FALSE, length(x))
  ok <- is.finite(x)
  if (!any(ok)) return(out)
  q <- suppressWarnings(as.numeric(stats::quantile(x[ok], 0.90, na.rm = TRUE, names = FALSE)))
  if (!is.finite(q)) return(out)
  out[ok] <- x[ok] >= q
  out
}

jaccard_dates <- function(a, b) {
  a <- unique(as.Date(a))
  b <- unique(as.Date(b))
  u <- union(a, b)
  if (!length(u)) return(NA_real_)
  length(intersect(a, b)) / length(u)
}

fmt_num <- function(x, digits = 2) {
  ifelse(is.finite(x), sprintf(paste0("%.", digits, "f"), x), "--")
}

compute_tfi_from_topology <- function(topology_obj, strong_band = 0.30) {
  if (!is.null(topology_obj$computed_strong_band) &&
      isTRUE(abs(topology_obj$computed_strong_band - strong_band) < 1e-10) &&
      "tfi" %in% names(topology_obj$topology_summary)) {
    return(as.numeric(topology_obj$topology_summary$tfi))
  }
  lambda_grid <- topology_obj$lambda_grid
  beta1_mat <- as.matrix(topology_obj$beta1_mat)
  cutoff <- stats::quantile(lambda_grid, 1 - strong_band, na.rm = TRUE)
  strong_idx <- which(lambda_grid >= cutoff)
  if (!length(strong_idx)) strong_idx <- length(lambda_grid)
  strong_w <- trapz_weights(lambda_grid[strong_idx])
  as.numeric(beta1_mat[, strong_idx, drop = FALSE] %*% strong_w)
}

compute_topology_series_band_only <- function(network_obj, config, strong_band = 0.30) {
  if (!file.exists(config$pathhomology_path)) {
    stop("Could not find pathhomology source at ", config$pathhomology_path)
  }
  all_weights <- unlist(lapply(network_obj$W_list, function(W) as.numeric(W[is.finite(W) & W > 0])))
  if (length(all_weights) < 10L) stop("Too few positive weights for the filtration grid.")
  full_lambda_grid <- as.numeric(stats::quantile(all_weights, probs = config$lambda_probs, na.rm = TRUE))
  full_lambda_grid <- sort(unique(full_lambda_grid))
  cutoff <- stats::quantile(full_lambda_grid, 1 - strong_band, na.rm = TRUE)
  lambda_grid <- full_lambda_grid[full_lambda_grid >= cutoff]
  if (!length(lambda_grid)) lambda_grid <- max(full_lambda_grid)

  n_windows <- length(network_obj$W_list)
  topo_workers <- max(1L, min(as.integer(config$topology_workers), n_windows))
  idx_all <- seq_len(n_windows)
  chunk_size <- max(10L, ceiling(n_windows / max(1L, topo_workers * 3L)))
  idx_chunks <- split(idx_all, ceiling(seq_along(idx_all) / chunk_size))

  message(sprintf(
    "Starting strong-band topology computation for %d windows, %d thresholds, %d worker(s), %d chunk(s)",
    n_windows, length(lambda_grid), topo_workers, length(idx_chunks)
  ))

  chunk_results <- if (topo_workers > 1L) {
    parallel::mclapply(
      idx_chunks,
      FUN = function(idx_chunk) {
        source(config$pathhomology_path, local = FALSE)
        ph <- PathHomology()
        lapply(idx_chunk, function(ii) {
          betti_from_weightmat(network_obj$W_list[[ii]], lambda_grid, max_path_dim = 1L, ph = ph)
        })
      },
      mc.cores = topo_workers
    )
  } else {
    source(config$pathhomology_path, local = FALSE)
    ph <- PathHomology()
    lapply(idx_chunks, function(idx_chunk) {
      lapply(idx_chunk, function(ii) {
        betti_from_weightmat(network_obj$W_list[[ii]], lambda_grid, max_path_dim = 1L, ph = ph)
      })
    })
  }

  betti_list <- list()
  for (chunk_id in seq_along(chunk_results)) {
    betti_list <- c(betti_list, chunk_results[[chunk_id]])
    done_n <- min(chunk_id * chunk_size, n_windows)
    message(sprintf("Computed strong-band topology %d/%d", done_n, n_windows))
  }

  beta0_mat <- as.matrix(do.call(rbind, lapply(betti_list, function(x) x[, "beta0"])))
  beta1_mat <- as.matrix(do.call(rbind, lapply(betti_list, function(x) x[, "beta1"])))
  strong_w <- trapz_weights(lambda_grid)
  tfi <- as.numeric(beta1_mat %*% strong_w)
  topology_summary <- data.table(
    date = as.Date(network_obj$network_dates),
    tfi = tfi,
    beta1_peak = apply(beta1_mat, 1, max, na.rm = TRUE),
    beta1_auc = as.numeric(beta1_mat %*% strong_w),
    beta0_auc = as.numeric(beta0_mat %*% strong_w)
  )
  list(
    family = network_obj$family,
    lambda_grid = lambda_grid,
    beta0_mat = beta0_mat,
    beta1_mat = beta1_mat,
    beta2_mat = NULL,
    topology_summary = topology_summary,
    computed_strong_band = strong_band
  )
}

compose_state_from_topology <- function(topology_map, market_daily, strong_band = 0.30) {
  iv_topo <- topology_map[["iv_spillover"]]
  flow_topo <- topology_map[["flow_pressure"]]
  iv_dt <- data.table(
    date = as.Date(iv_topo$topology_summary$date),
    iv_tfi = compute_tfi_from_topology(iv_topo, strong_band = strong_band)
  )
  flow_dt <- data.table(
    date = as.Date(flow_topo$topology_summary$date),
    flow_tfi = compute_tfi_from_topology(flow_topo, strong_band = strong_band)
  )
  dual <- merge(iv_dt, flow_dt, by = "date", all = TRUE, sort = TRUE)
  dual[, iv_tfi_z := safe_z(iv_tfi)]
  dual[, flow_tfi_z := safe_z(flow_tfi)]
  dual[, joint_score := iv_tfi_z + flow_tfi_z]
  targets <- compute_forward_targets_two_asset(market_daily, dual$date)
  dual <- merge(dual, targets, by = "date", all.x = TRUE, sort = TRUE)
  dual
}

baseline_topology_pack <- function(asset) {
  cache_path <- file.path(cache_dir, paste0(tolower(asset), "_baseline_topology_pack.rds"))
  if (file.exists(cache_path)) return(readRDS(cache_path))
  bundle <- readRDS(baseline_bundle_path(asset))
  bundle <- trim_bundle_to_end_date(bundle, baseline_end)
  pack <- list(
    topology_map = bundle$topology_map,
    network_map = bundle$network_map,
    market_daily = asset_market_daily(asset),
    node_meta = bundle$node_obj$node_meta,
    asset = asset
  )
  saveRDS(pack, cache_path)
  pack
}

compute_asset_topology_pack <- function(asset, spec_id, keep_top_nodes = 18L,
                                        roll_days = 45L, step_days = 3L,
                                        lag_order = 1L) {
  if (identical(spec_id, "baseline")) return(baseline_topology_pack(asset))
  cache_path <- file.path(cache_dir, sprintf("%s_%s_topology_pack.rds", tolower(asset), spec_id))
  if (file.exists(cache_path)) {
    message("Reusing cached topology pack: ", basename(cache_path))
    return(readRDS(cache_path))
  }

  message(sprintf("Computing %s sensitivity pack: %s", asset, spec_id))
  cfg <- make_default_config()
  cfg$underlier <- asset
  cfg$data_dir <- file.path(dirname(analysis_root),"option_sources",asset)
  cfg$spot_symbol <- paste0(asset, "USDT")
  cfg$keep_top_nodes <- as.integer(keep_top_nodes)
  cfg$roll_days <- as.integer(roll_days)
  cfg$step_days <- as.integer(step_days)
  cfg$lag_order <- as.integer(lag_order)
  cfg$max_path_dim <- 1L
  cfg$topology_workers <- 2L
  cfg$pathhomology_path <- file.path(analysis_root, "R", "pathhomology_clean.R")
  cfg$status_log <- file.path(cache_dir, sprintf("%s_%s_status.log", tolower(asset), spec_id))
  cfg$output_dir <- file.path(cache_dir, sprintf("%s_%s_outputs", tolower(asset), spec_id))
  cfg$cache_dir <- file.path(cache_dir, sprintf("%s_%s_cache", tolower(asset), spec_id))
  cfg$family_checkpoint_dir <- file.path(cfg$cache_dir, "family_checkpoints")
  dir.create(cfg$output_dir, recursive = TRUE, showWarnings = FALSE)
  dir.create(cfg$family_checkpoint_dir, recursive = TRUE, showWarnings = FALSE)

  daily_dt <- fread(asset_daily_path(asset))
  daily_dt[, date := as.Date(date)]
  if ("underlier" %in% names(daily_dt)) daily_dt <- daily_dt[toupper(underlier) == asset]
  daily_dt <- daily_dt[date <= baseline_end]
  if (!nrow(daily_dt)) stop("No daily rows for ", asset)

  node_obj <- build_node_panel(daily_dt, keep_top_nodes = cfg$keep_top_nodes)
  family_keys <- c("iv_spillover", "flow_pressure")
  network_map <- setNames(vector("list", length(family_keys)), family_keys)
  topology_map <- setNames(vector("list", length(family_keys)), family_keys)
  for (family in family_keys) {
    network_map[[family]] <- build_network_series(node_obj$panel, node_obj$node_meta, cfg, family = family)
    topology_map[[family]] <- compute_topology_series_band_only(network_map[[family]], cfg, strong_band = 0.30)
  }
  aligned <- harmonize_family_dates(network_map, topology_map, anchor_family = "iv_spillover", target_family = "flow_pressure")
  pack <- list(
    topology_map = aligned$topology_map,
    network_map = aligned$network_map,
    market_daily = asset_market_daily(asset),
    node_meta = node_obj$node_meta,
    asset = asset,
    config = cfg
  )
  saveRDS(pack, cache_path)
  pack
}

state_for_spec <- function(asset, spec) {
  pack <- if (identical(spec$dimension, "Strong-threshold band")) {
    baseline_topology_pack(asset)
  } else {
    compute_asset_topology_pack(
      asset = asset,
      spec_id = spec$spec_id,
      keep_top_nodes = spec$keep_top_nodes,
      roll_days = spec$roll_days,
      step_days = spec$step_days,
      lag_order = spec$lag_order
    )
  }
  compose_state_from_topology(pack$topology_map, pack$market_daily, strong_band = spec$strong_band)
}

align_state_to_baseline_dates <- function(state, prefix, max_gap_days = 3L) {
  dt <- copy(state)
  dt[, date := as.Date(date)]
  setorder(dt, date)
  rows <- vector("list", length(baseline_dates))
  for (i in seq_along(baseline_dates)) {
    d <- baseline_dates[i]
    if (!nrow(dt)) {
      rows[[i]] <- data.table(date = d)
      next
    }
    gaps <- abs(as.integer(dt$date - d))
    idx <- which.min(gaps)
    if (!length(idx) || !is.finite(gaps[idx]) || gaps[idx] > max_gap_days) {
      rows[[i]] <- data.table(date = d)
      next
    }
    one <- copy(dt[idx])
    one[, source_date := date]
    one[, date := d]
    rows[[i]] <- one
  }
  out <- rbindlist(rows, fill = TRUE)
  keep <- intersect(
    c("date", "source_date", "joint_score", "future_min_drawdown30", "future_rv14"),
    names(out)
  )
  out <- out[, ..keep]
  setnames(out, setdiff(names(out), "date"), paste0(prefix, "_", setdiff(names(out), "date")))
  out
}

make_common_panel_for_spec <- function(btc_state, eth_state) {
  btc <- align_state_to_baseline_dates(btc_state, "btc")
  eth <- align_state_to_baseline_dates(eth_state, "eth")
  out <- merge(btc, eth, by = "date", all = TRUE, sort = TRUE)
  external_cols <- intersect(
    c("date", "stablecoin_stress_z", "market_stress_index"),
    names(base_common)
  )
  out <- merge(out, base_common[, ..external_cols], by = "date", all.x = TRUE, sort = TRUE)
  out=out[is.finite(btc_joint_score) & is.finite(eth_joint_score)]
  out[, btc_burst := safe_top_decile(btc_joint_score)]
  out[, eth_burst := safe_top_decile(eth_joint_score)]
  out[, synchronized_burst := btc_burst & eth_burst]
  out[, category := fcase(
    btc_burst & eth_burst, "synchronized",
    btc_burst & !eth_burst, "BTC-only",
    !btc_burst & eth_burst, "ETH-only",
    default = "quiet"
  )]
  out
}

external_contrasts <- function(panel) {
  mean_by <- function(var, cat) {
    x <- panel[category == cat, get(var)]
    if (!length(x)) return(NA_real_)
    mean(x, na.rm = TRUE)
  }
  quiet_btc <- mean_by("btc_future_min_drawdown30", "quiet")
  quiet_eth <- mean_by("eth_future_min_drawdown30", "quiet")
  quiet_stable <- mean_by("stablecoin_stress_z", "quiet")
  quiet_market <- mean_by("market_stress_index", "quiet")
  c(
    btc_only_btc_downside = mean_by("btc_future_min_drawdown30", "BTC-only") - quiet_btc,
    eth_only_eth_downside = mean_by("eth_future_min_drawdown30", "ETH-only") - quiet_eth,
    sync_stablecoin = mean_by("stablecoin_stress_z", "synchronized") - quiet_stable,
    sync_market = mean_by("market_stress_index", "synchronized") - quiet_market
  )
}

preserved_sign_count <- function(alt_panel, base_signs) {
  alt <- external_contrasts(alt_panel)
  ok <- is.finite(alt) & is.finite(base_signs) & base_signs != 0
  if (!any(ok)) return("--")
  paste0(sum(sign(alt[ok]) == sign(base_signs[ok])), "/", sum(ok))
}

score_spec <- function(spec, base_signs) {
  btc_state <- state_for_spec("BTC", spec)
  eth_state <- state_for_spec("ETH", spec)
  alt <- make_common_panel_for_spec(btc_state, eth_state)
  fwrite(alt,file.path(cache_dir,paste0("aligned_",spec$spec_id,".csv")))
  cmp <- merge(
    base_common[, .(date, base_btc_joint_score = btc_joint_score, base_eth_joint_score = eth_joint_score,
                    base_btc_burst = btc_burst, base_eth_burst = eth_burst,
                    base_category = as.character(category))],
    alt[, .(date, alt_btc_joint_score = btc_joint_score, alt_eth_joint_score = eth_joint_score,
            alt_btc_burst = btc_burst, alt_eth_burst = eth_burst,
            alt_category = as.character(category))],
    by = "date",
    all = FALSE,
    sort = TRUE
  )

  btc_ok <- is.finite(cmp$base_btc_joint_score) & is.finite(cmp$alt_btc_joint_score)
  eth_ok <- is.finite(cmp$base_eth_joint_score) & is.finite(cmp$alt_eth_joint_score)
  btc_rho <- if (sum(btc_ok) > 3L) suppressWarnings(cor(cmp$base_btc_joint_score[btc_ok], cmp$alt_btc_joint_score[btc_ok], method = "spearman")) else NA_real_
  eth_rho <- if (sum(eth_ok) > 3L) suppressWarnings(cor(cmp$base_eth_joint_score[eth_ok], cmp$alt_eth_joint_score[eth_ok], method = "spearman")) else NA_real_

  btc_j <- jaccard_dates(cmp[base_btc_burst == TRUE, date], cmp[alt_btc_burst == TRUE, date])
  eth_j <- jaccard_dates(cmp[base_eth_burst == TRUE, date], cmp[alt_eth_burst == TRUE, date])
  label_ok <- !is.na(cmp$base_category) & !is.na(cmp$alt_category)
  agree <- if (sum(label_ok) > 0L) mean(cmp$base_category[label_ok] == cmp$alt_category[label_ok]) else NA_real_
  base_sync <- cmp[base_category == "synchronized", date]
  alt_sync <- cmp[alt_category == "synchronized", date]
  sync_inter <- length(intersect(base_sync, alt_sync))
  sync_union <- length(union(base_sync, alt_sync))
  sync_overlap <- if (sync_union > 0L) sprintf("%d/%d", sync_inter, sync_union) else "--"

  data.table(
    dimension = spec$dimension,
    specification = spec$label,
    btc_spearman = btc_rho,
    eth_spearman = eth_rho,
    btc_burst_jaccard = btc_j,
    eth_burst_jaccard = eth_j,
    regime_agreement = agree,
    synchronized_overlap = sync_overlap,
    external_signs_preserved = preserved_sign_count(alt, base_signs)
  )
}

specs <- list(
  list(spec_id = "baseline", dimension = "Baseline", label = "18 nodes; 45d window; 3d step; upper 30%; lag 1",
       keep_top_nodes = 18L, roll_days = 45L, step_days = 3L, strong_band = 0.30, lag_order = 1L),
  list(spec_id = "core12", dimension = "Retained core", label = "12 nodes",
       keep_top_nodes = 12L, roll_days = 45L, step_days = 3L, strong_band = 0.30, lag_order = 1L),
  list(spec_id = "core24", dimension = "Retained core", label = "24 nodes",
       keep_top_nodes = 24L, roll_days = 45L, step_days = 3L, strong_band = 0.30, lag_order = 1L),
  list(spec_id = "roll30", dimension = "Rolling window", label = "30 days",
       keep_top_nodes = 18L, roll_days = 30L, step_days = 3L, strong_band = 0.30, lag_order = 1L),
  list(spec_id = "roll60", dimension = "Rolling window", label = "60 days",
       keep_top_nodes = 18L, roll_days = 60L, step_days = 3L, strong_band = 0.30, lag_order = 1L),
  list(spec_id = "roll90", dimension = "Rolling window", label = "90 days",
       keep_top_nodes = 18L, roll_days = 90L, step_days = 3L, strong_band = 0.30, lag_order = 1L),
  list(spec_id = "step1", dimension = "Update step", label = "1 day",
       keep_top_nodes = 18L, roll_days = 45L, step_days = 1L, strong_band = 0.30, lag_order = 1L),
  list(spec_id = "step7", dimension = "Update step", label = "7 days",
       keep_top_nodes = 18L, roll_days = 45L, step_days = 7L, strong_band = 0.30, lag_order = 1L),
  list(spec_id = "band20", dimension = "Strong-threshold band", label = "Upper 20%",
       keep_top_nodes = 18L, roll_days = 45L, step_days = 3L, strong_band = 0.20, lag_order = 1L),
  list(spec_id = "band40", dimension = "Strong-threshold band", label = "Upper 40%",
       keep_top_nodes = 18L, roll_days = 45L, step_days = 3L, strong_band = 0.40, lag_order = 1L),
  list(spec_id = "lag2", dimension = "Lag order", label = "Lag 2",
       keep_top_nodes = 18L, roll_days = 45L, step_days = 3L, strong_band = 0.30, lag_order = 2L)
)

base_signs <- external_contrasts(base_common)
message("Baseline external-validation directional contrasts:")
print(base_signs)

results <- rbindlist(lapply(specs, score_spec, base_signs = base_signs), fill = TRUE)
results[, `:=`(
  btc_spearman_fmt = fmt_num(btc_spearman),
  eth_spearman_fmt = fmt_num(eth_spearman),
  btc_burst_jaccard_fmt = fmt_num(btc_burst_jaccard),
  eth_burst_jaccard_fmt = fmt_num(eth_burst_jaccard),
  regime_agreement_fmt = fmt_num(regime_agreement)
)]

csv_path <- file.path(table_dir, "si_s4_design_sensitivity_stability.csv")
fwrite(results, csv_path)
