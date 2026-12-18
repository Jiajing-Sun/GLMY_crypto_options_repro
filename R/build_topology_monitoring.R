
resolve_local_analysis_root <- function() {
  env_root <- Sys.getenv("DERIBIT_ANALYSIS_ROOT", unset = "")
  if (nzchar(env_root) && dir.exists(env_root)) {
    return(normalizePath(env_root, winslash = "/", mustWork = TRUE))
  }
  wd <- normalizePath(getwd(), winslash = "/", mustWork = TRUE)
  if (file.exists(file.path(wd, "README.md")) && file.exists(file.path(wd, "run_all.R")) && dir.exists(file.path(wd, "R"))) {
    return(wd)
  }
  if (basename(wd) == "R" && file.exists(file.path(dirname(wd), "README.md")) && file.exists(file.path(dirname(wd), "run_all.R"))) {
    return(dirname(wd))
  }
  stop("Could not resolve analysis root for build_topology_monitoring.R")
}

.analysis_root_bt <- resolve_local_analysis_root()
source(file.path(.analysis_root_bt, "R", "common_clean.R"))
stream_deribit_path <- file.path(.analysis_root_bt, "R", "stream_deribit_daily.R")
stream_binance_path <- file.path(.analysis_root_bt, "R", "stream_binance_daily.R")
if (file.exists(stream_deribit_path)) {
  source(stream_deribit_path)
} else {
  run_daily_aggregate_stage <- function(...) {
    stop(
      "Raw Deribit parsing is not included in the public repository. ",
      "Full reproduction requires locally permitted transaction-level data and a private parser/configuration.",
      call. = FALSE
    )
  }
}
if (file.exists(stream_binance_path)) {
  source(stream_binance_path)
}

build_node_panel <- function(daily_dt, keep_top_nodes = 18L) {
  node_rank <- daily_dt[, .(
    total_volume = sum(vol, na.rm = TRUE),
    total_trades = sum(n_trades, na.rm = TRUE),
    total_premium_usd = sum(gross_premium_usd, na.rm = TRUE),
    n_days = data.table::uniqueN(date)
  ), by = .(node, expiry_bucket, mny_bucket, cp_flag)][order(-total_premium_usd, -total_volume, -total_trades)]

  keep_top_nodes <- min(as.integer(keep_top_nodes), nrow(node_rank))
  node_meta <- node_rank[seq_len(keep_top_nodes)]
  selected_nodes <- node_meta$node

  date_grid <- seq(min(daily_dt$date), max(daily_dt$date), by = "day")
  panel <- data.table::CJ(date = as.Date(date_grid), node = selected_nodes)
  panel <- merge(
    panel,
    daily_dt[node %in% selected_nodes, .(
      date, node, iv_w, flow_pressure, mark_pressure,
      vol, n_trades, gross_premium_usd, signed_premium_usd
    )],
    by = c("date", "node"),
    all.x = TRUE,
    sort = TRUE
  )
  panel[is.na(vol), vol := 0]
  panel[is.na(n_trades), n_trades := 0]
  panel[is.na(gross_premium_usd), gross_premium_usd := 0]
  panel[is.na(signed_premium_usd), signed_premium_usd := 0]
  panel[is.na(flow_pressure), flow_pressure := 0]
  panel[is.na(mark_pressure), mark_pressure := 0]

  global_iv_median <- stats::median(daily_dt$iv_w[is.finite(daily_dt$iv_w)], na.rm = TRUE)
  for (node_name in selected_nodes) {
    idx <- which(panel$node == node_name)
    v <- panel$iv_w[idx]
    v <- data.table::nafill(v, type = "locf")
    v <- data.table::nafill(v, type = "nocb")
    if (all(is.na(v))) {
      v[] <- global_iv_median
    } else if (anyNA(v)) {
      node_median <- stats::median(v, na.rm = TRUE)
      v[is.na(v)] <- ifelse(is.finite(node_median), node_median, global_iv_median)
    }
    panel$iv_w[idx] <- v
  }

  list(panel = panel, node_meta = node_meta)
}

build_market_daily <- function(daily_dt, config) {
  market <- daily_dt[, .(
    spot_num_deribit = sum(spot_num, na.rm = TRUE),
    volume = sum(vol, na.rm = TRUE),
    trades = sum(n_trades, na.rm = TRUE)
  ), by = date][order(date)]
  market[, spot_deribit := spot_num_deribit / pmax(volume, 1e-8)]

  if (isTRUE(config$use_binance)) {
    binance_daily <- load_or_build_binance_daily(config)
  } else {
    binance_daily <- data.table::data.table()
  }

  if (nrow(binance_daily)) {
    market <- merge(
      market,
      binance_daily[, .(date, spot_binance, binance_volume_btc = qty_sum, binance_trades = n_trades)],
      by = "date",
      all.x = TRUE,
      sort = TRUE
    )
    market[, spot_source := data.table::fifelse(is.finite(spot_binance) & spot_binance > 0, "Binance", "Deribit")]
    market[, spot_w := data.table::fifelse(is.finite(spot_binance) & spot_binance > 0, spot_binance, spot_deribit)]
  } else {
    market[, spot_source := "Deribit"]
    market[, spot_w := spot_deribit]
  }

  market[!is.finite(spot_w) | spot_w <= 0, spot_w := NA_real_]
  market[, spot_w := data.table::nafill(spot_w, type = "locf")]
  market[, spot_w := data.table::nafill(spot_w, type = "nocb")]
  market[, log_return := c(NA_real_, diff(log(spot_w)))]
  market[, drawdown := spot_w / cummax(spot_w) - 1]
  market[, vol_7d := data.table::frollapply(log_return, 7, function(x) stats::sd(x, na.rm = TRUE), align = "right")]
  market[, vol_30d := data.table::frollapply(log_return, 30, function(x) stats::sd(x, na.rm = TRUE), align = "right")]
  market
}

granger_weight_sign_fast <- function(x, y, p = 1L, eps = 1e-12) {
  x <- as.numeric(x)
  y <- as.numeric(y)
  ok <- is.finite(x) & is.finite(y)
  x <- x[ok]
  y <- y[ok]

  if (length(x) <= (3L * p + 5L)) return(c(weight = 0, sign = 0))
  if (stats::sd(x) == 0 || stats::sd(y) == 0) return(c(weight = 0, sign = 0))

  y_embed <- embed(y, p + 1L)
  x_embed <- embed(x, p + 1L)
  response <- y_embed[, 1L]
  ylags <- y_embed[, -1L, drop = FALSE]
  xlags <- x_embed[, -1L, drop = FALSE]

  Xr <- cbind(1, ylags)
  Xf <- cbind(1, ylags, xlags)
  fit_r <- .lm.fit(Xr, response)
  fit_f <- .lm.fit(Xf, response)

  rss_r <- sum(fit_r$residuals^2)
  rss_f <- sum(fit_f$residuals^2)
  df1 <- p
  df2 <- length(response) - ncol(Xf)

  if (!is.finite(rss_r) || !is.finite(rss_f) || rss_f <= 0 || rss_r < rss_f || df2 <= 1L) {
    return(c(weight = 0, sign = 0))
  }

  f_stat <- ((rss_r - rss_f) / df1) / (rss_f / df2)
  if (!is.finite(f_stat) || f_stat <= 0) return(c(weight = 0, sign = 0))

  p_value <- stats::pf(f_stat, df1 = df1, df2 = df2, lower.tail = FALSE)
  if (!is.finite(p_value)) return(c(weight = 0, sign = 0))

  beta_x <- fit_f$coefficients[(ncol(Xr) + 1L):ncol(Xf)]
  beta_x <- beta_x[is.finite(beta_x)]
  sign_x <- if (length(beta_x)) sign(sum(beta_x)) else 0

  c(weight = -log10(max(p_value, eps)), sign = sign_x)
}

compute_weight_sign_matrix <- function(X_window, p = 1L) {
  X_window <- as.matrix(X_window)
  n_nodes <- ncol(X_window)
  weights <- matrix(0, nrow = n_nodes, ncol = n_nodes, dimnames = list(colnames(X_window), colnames(X_window)))
  signs <- matrix(0, nrow = n_nodes, ncol = n_nodes, dimnames = list(colnames(X_window), colnames(X_window)))

  for (i in seq_len(n_nodes)) {
    for (j in seq_len(n_nodes)) {
      if (i == j) next
      out <- granger_weight_sign_fast(X_window[, i], X_window[, j], p = p)
      weights[i, j] <- out["weight"]
      signs[i, j] <- out["sign"]
    }
  }

  list(weight = weights, sign = signs)
}

build_series_matrix <- function(panel, family) {
  family <- as.character(family)[1L]
  if (identical(family, "iv_spillover")) {
    wide <- data.table::dcast(panel, date ~ node, value.var = "iv_w")
    data.table::setorder(wide, date)
    node_cols <- setdiff(names(wide), "date")
    X_level <- as.matrix(wide[, ..node_cols])
    X_series <- apply(log(pmax(X_level, 1e-6)), 2, diff)
    X_series <- as.matrix(X_series)
    out_dates <- wide$date[-1L]
    return(list(wide = wide, matrix = X_series, dates = out_dates, series_label = "IV log-return"))
  }

  if (identical(family, "flow_pressure")) {
    wide <- data.table::dcast(panel, date ~ node, value.var = "flow_pressure")
    data.table::setorder(wide, date)
    node_cols <- setdiff(names(wide), "date")
    X_level <- as.matrix(wide[, ..node_cols])
    X_level[!is.finite(X_level)] <- 0
    X_series <- asinh(X_level[-1L, , drop = FALSE])
    return(list(wide = wide, matrix = X_series, dates = wide$date[-1L], series_label = "Signed premium-flow pressure"))
  }

  stop("Unknown network family: ", family)
}

build_network_series <- function(panel, node_meta, config, family = "iv_spillover") {
  family <- as.character(family)[1L]
  series_obj <- build_series_matrix(panel, family = family)
  wide <- series_obj$wide
  node_cols <- setdiff(names(wide), "date")
  X_series <- as.matrix(series_obj$matrix)
  time_index <- as.Date(series_obj$dates)

  roll_days <- as.integer(config$roll_days)
  step_days <- as.integer(config$step_days)
  lag_order <- as.integer(config$lag_order)

  end_idx <- seq(roll_days, nrow(X_series), by = step_days)
  if (!length(end_idx)) stop("No rolling windows available. Reduce roll_days or use a longer sample.")

  W_list <- vector("list", length(end_idx))
  S_list <- vector("list", length(end_idx))

  for (ii in seq_along(end_idx)) {
    eidx <- end_idx[ii]
    Xw <- X_series[(eidx - roll_days + 1L):eidx, , drop = FALSE]
    out <- compute_weight_sign_matrix(Xw, p = lag_order)
    W_list[[ii]] <- out$weight
    S_list[[ii]] <- out$sign
    if (ii %% 25L == 0L) {
      message(sprintf("Computed %d/%d rolling networks", ii, length(end_idx)))
      append_line_utf8(
        sprintf("[%s] Stage 2 progress: computed %d/%d rolling networks",
                format(Sys.time(), "%Y-%m-%d %H:%M:%S"), ii, length(end_idx)),
        config$status_log
      )
    }
  }

  list(
    family = family,
    series_label = series_obj$series_label,
    iv_wide = wide,
    series_matrix = X_series,
    network_dates = time_index[end_idx],
    end_idx = end_idx,
    W_list = W_list,
    sign_list = S_list,
    node_meta = node_meta
  )
}

harmonize_family_dates <- function(network_map, topology_map, anchor_family = "iv_spillover", target_family = "flow_pressure") {
  if (is.null(network_map[[anchor_family]]) || is.null(network_map[[target_family]])) {
    return(list(network_map = network_map, topology_map = topology_map, applied_shift_days = 0L))
  }

  anchor_dates <- as.Date(network_map[[anchor_family]]$network_dates)
  target_dates <- as.Date(network_map[[target_family]]$network_dates)
  if (!length(anchor_dates) || length(anchor_dates) != length(target_dates)) {
    return(list(network_map = network_map, topology_map = topology_map, applied_shift_days = 0L))
  }
  if (identical(anchor_dates, target_dates)) {
    return(list(network_map = network_map, topology_map = topology_map, applied_shift_days = 0L))
  }

  date_diff <- as.integer(anchor_dates - target_dates)
  if (all(is.finite(date_diff)) && length(unique(date_diff)) == 1L && unique(date_diff) %in% c(-2L, -1L, 1L, 2L)) {
    shift_days <- unique(date_diff)
    network_map[[target_family]]$network_dates <- target_dates + shift_days
    topology_map[[target_family]]$topology_summary[, date := as.Date(date) + shift_days]
    topology_map[[target_family]]$topology_long[, date := as.Date(date) + shift_days]
    return(list(network_map = network_map, topology_map = topology_map, applied_shift_days = shift_days))
  }

  list(network_map = network_map, topology_map = topology_map, applied_shift_days = 0L)
}

betti_from_weightmat <- function(W, lambda_grid, max_path_dim, ph) {
  n_nodes <- nrow(W)
  nodes0 <- as.integer(0:(n_nodes - 1L))
  out <- matrix(0L, nrow = length(lambda_grid), ncol = max_path_dim + 1L)

  for (k in seq_along(lambda_grid)) {
    lam <- lambda_grid[k]
    idx <- which(W >= lam & row(W) != col(W), arr.ind = TRUE)
    if (!nrow(idx)) {
      out[k, ] <- c(n_nodes, rep(0L, max_path_dim))
      next
    }
    edges0 <- cbind(as.integer(idx[, 1L] - 1L), as.integer(idx[, 2L] - 1L))
    out[k, ] <- as.integer(ph$path_homology(edges0, nodes0, as.integer(max_path_dim)))
  }

  colnames(out) <- paste0("beta", 0:max_path_dim)
  out
}

compute_topology_series <- function(network_obj, config) {
  if (!file.exists(config$pathhomology_path)) {
    stop("Could not find pathhomology source at ", config$pathhomology_path)
  }

  all_weights <- unlist(lapply(network_obj$W_list, function(W) as.numeric(W[is.finite(W) & W > 0])))
  if (length(all_weights) < 10L) stop("Too few positive spillover weights for the filtration grid.")

  lambda_grid <- as.numeric(stats::quantile(all_weights, probs = config$lambda_probs, na.rm = TRUE))
  lambda_grid <- sort(unique(lambda_grid))

  n_windows <- length(network_obj$W_list)
  topo_workers <- max(1L, min(as.integer(config$topology_workers), n_windows))
  idx_all <- seq_len(n_windows)
  chunk_size <- max(10L, ceiling(n_windows / max(1L, topo_workers * 3L)))
  idx_chunks <- split(idx_all, ceiling(seq_along(idx_all) / chunk_size))

  message(sprintf(
    "Starting topology computation for %d windows, %d thresholds, %d worker(s), %d chunk(s)",
    n_windows, length(lambda_grid), topo_workers, length(idx_chunks)
  ))
  if (!is.null(config$status_log) && nzchar(config$status_log)) {
    append_line_utf8(
      sprintf("[%s] Stage 2 progress: topology start windows=%d thresholds=%d workers=%d chunks=%d",
              format(Sys.time(), "%Y-%m-%d %H:%M:%S"),
              n_windows, length(lambda_grid), topo_workers, length(idx_chunks)),
      config$status_log
    )
  }

  chunk_results <- if (topo_workers > 1L) {
    parallel::mclapply(
      idx_chunks,
      FUN = function(idx_chunk) {
        source(config$pathhomology_path, local = FALSE)
        ph <- PathHomology()
        lapply(idx_chunk, function(ii) {
          betti_from_weightmat(network_obj$W_list[[ii]], lambda_grid, max_path_dim = config$max_path_dim, ph = ph)
        })
      },
      mc.cores = topo_workers
    )
  } else {
    source(config$pathhomology_path, local = FALSE)
    ph <- PathHomology()
    lapply(idx_chunks, function(idx_chunk) {
      lapply(idx_chunk, function(ii) {
        betti_from_weightmat(network_obj$W_list[[ii]], lambda_grid, max_path_dim = config$max_path_dim, ph = ph)
      })
    })
  }

  betti_list <- list()
  for (chunk_id in seq_along(chunk_results)) {
    betti_list <- c(betti_list, chunk_results[[chunk_id]])
    done_n <- min(chunk_id * chunk_size, n_windows)
    message(sprintf("Computed topology %d/%d", done_n, n_windows))
    append_line_utf8(
      sprintf("[%s] Stage 2 progress: computed topology %d/%d",
              format(Sys.time(), "%Y-%m-%d %H:%M:%S"), done_n, n_windows),
      config$status_log
    )
  }

  beta0_mat <- do.call(rbind, lapply(betti_list, function(x) x[, "beta0"]))
  beta1_mat <- do.call(rbind, lapply(betti_list, function(x) x[, "beta1"]))
  beta2_mat <- if (config$max_path_dim >= 2L) {
    do.call(rbind, lapply(betti_list, function(x) x[, "beta2"]))
  } else {
    NULL
  }
  beta0_mat <- as.matrix(beta0_mat)
  beta1_mat <- as.matrix(beta1_mat)
  if (!is.null(beta2_mat)) beta2_mat <- as.matrix(beta2_mat)

  strong_idx <- which(lambda_grid >= stats::quantile(lambda_grid, 0.70))
  strong_w <- trapz_weights(lambda_grid[strong_idx])
  tfi <- as.numeric(beta1_mat[, strong_idx, drop = FALSE] %*% strong_w)
  beta2_tfi <- if (!is.null(beta2_mat)) {
    as.numeric(beta2_mat[, strong_idx, drop = FALSE] %*% strong_w)
  } else {
    NULL
  }

  long <- data.table::data.table(
    date = rep(network_obj$network_dates, each = length(lambda_grid)),
    lambda = rep(lambda_grid, times = nrow(beta1_mat)),
    beta0 = as.vector(t(beta0_mat)),
    beta1 = as.vector(t(beta1_mat))
  )
  if (!is.null(beta2_mat)) {
    long[, beta2 := as.vector(t(beta2_mat))]
  }

  topo_summary <- data.table::data.table(
    date = network_obj$network_dates,
    tfi = tfi,
    beta1_peak = apply(beta1_mat, 1, max, na.rm = TRUE),
    beta1_auc = as.numeric(beta1_mat %*% trapz_weights(lambda_grid)),
    beta0_auc = as.numeric(beta0_mat %*% trapz_weights(lambda_grid))
  )
  if (!is.null(beta2_mat)) {
    topo_summary[, `:=`(
      beta2_tfi = beta2_tfi,
      beta2_peak = apply(beta2_mat, 1, max, na.rm = TRUE),
      beta2_auc = as.numeric(beta2_mat %*% trapz_weights(lambda_grid))
    )]
  }

  list(
    family = network_obj$family,
    lambda_grid = lambda_grid,
    beta0_mat = beta0_mat,
    beta1_mat = beta1_mat,
    beta2_mat = beta2_mat,
    topology_long = long,
    topology_summary = topo_summary
  )
}

fit_discrete_fpca <- function(curve_mat, grid, training_fraction = 0.35, q_cap = 6L, fve_threshold = 0.90) {
  curve_mat <- as.matrix(curve_mat)
  n_total <- nrow(curve_mat)
  m_train <- max(40L, floor(training_fraction * n_total))
  m_train <- min(m_train, n_total - 20L)
  if (m_train < 20L) stop("Training block is too short for monitoring.")

  weights <- trapz_weights(grid)
  sqrt_w <- sqrt(weights / sum(weights))
  train_curves <- curve_mat[1:m_train, , drop = FALSE]
  mean_train <- colMeans(train_curves)
  centered_all <- sweep(curve_mat, 2, mean_train, FUN = "-")
  weighted_all <- sweep(centered_all, 2, sqrt_w, FUN = "*")

  pca <- stats::prcomp(weighted_all[1:m_train, , drop = FALSE], center = FALSE, scale. = FALSE)
  explained <- pca$sdev^2 / sum(pca$sdev^2)
  q_used <- which(cumsum(explained) >= fve_threshold)[1L]
  q_used <- min(max(1L, q_used), q_cap, ncol(weighted_all))

  scores_all <- weighted_all %*% pca$rotation[, 1:q_used, drop = FALSE]

  list(
    m_train = m_train,
    q_used = q_used,
    explained = explained,
    mean_train = mean_train,
    scores_train = scores_all[1:m_train, , drop = FALSE],
    scores_monitor = scores_all[(m_train + 1L):n_total, , drop = FALSE],
    scores_all = scores_all
  )
}

build_empirical_main_catalog <- function() {
  rows <- list()
  idx <- 1L
  for (std in c("HAC", "SSMS", "RSMS")) {
    for (g in c(0, 0.15)) {
      rows[[idx]] <- data.frame(
        standardizer = std,
        type = "KS",
        gamma = g,
        weight_name = NA_character_,
        method_label = method_label_main(std, "KS", gamma = g, weight_name = NA_character_),
        stringsAsFactors = FALSE
      )
      idx <- idx + 1L
    }
    for (w in c("U", "Early", "Mid", "Late")) {
      rows[[idx]] <- data.frame(
        standardizer = std,
        type = "CvM",
        gamma = NA_real_,
        weight_name = w,
        method_label = method_label_main(std, "CvM", gamma = NA_real_, weight_name = w),
        stringsAsFactors = FALSE
      )
      idx <- idx + 1L
    }
  }
  data.table::rbindlist(rows)
}

compute_method_path <- function(scores_train, scores_monitor, standardizer, type, gamma = NA_real_, weight_name = "U") {
  ctx <- prepare_standardizer_context(scores_train, scores_monitor, standardizer = standardizer)
  s <- ctx$process$s
  k_index <- seq_len(ctx$process$k_max)
  quad <- quad_metric_rows(ctx$process$U_full, ctx)

  if (toupper(type) == "KS") {
    path <- quad / g_gamma_sq(s, gamma)
  } else {
    T_value <- ctx$process$k_max / ctx$process$m
    w <- make_cvm_weight_finite(k_index, m = ctx$process$m, T = T_value, weight = weight_name)
    path <- cumsum(w * (quad / ((1 + s)^2))) / ctx$process$m
  }

  list(path = as.numeric(path), stat = max(path), k_index = k_index)
}

circular_block_bootstrap <- function(Z, n_out, block_length) {
  Z <- as.matrix(Z)
  n <- nrow(Z)
  starts <- sample.int(n, size = ceiling(n_out / block_length), replace = TRUE)
  idx <- integer(0L)
  for (s in starts) {
    idx <- c(idx, ((s - 1L + 0:(block_length - 1L)) %% n) + 1L)
    if (length(idx) >= n_out) break
  }
  Z[idx[seq_len(n_out)], , drop = FALSE]
}

calibrate_monitoring_methods <- function(scores_train, k_max, method_catalog, bootstrap_reps = 199L, alpha = 0.05, block_length = NA_integer_) {
  m <- nrow(scores_train)
  Z_centered <- scale(scores_train, center = TRUE, scale = FALSE)
  block_length <- if (is.na(block_length)) max(5L, floor(sqrt(m))) else as.integer(block_length)

  stat_mat <- matrix(NA_real_, nrow = bootstrap_reps, ncol = nrow(method_catalog))
  colnames(stat_mat) <- method_catalog$method_label

  for (b in seq_len(bootstrap_reps)) {
    Zb <- circular_block_bootstrap(Z_centered, n_out = m + k_max, block_length = block_length)
    boot_train <- Zb[1:m, , drop = FALSE]
    boot_monitor <- Zb[(m + 1L):(m + k_max), , drop = FALSE]
    for (j in seq_len(nrow(method_catalog))) {
      row <- method_catalog[j]
      stat_mat[b, j] <- compute_method_path(
        boot_train, boot_monitor,
        standardizer = row$standardizer,
        type = row$type,
        gamma = row$gamma,
        weight_name = ifelse(is.na(row$weight_name), "U", row$weight_name)
      )$stat
    }
    if (b %% 25L == 0L) {
      message(sprintf("Bootstrap calibration %d/%d", b, bootstrap_reps))
      append_line_utf8(
        sprintf("[%s] Stage 2 progress: bootstrap calibration %d/%d",
                format(Sys.time(), "%Y-%m-%d %H:%M:%S"), b, bootstrap_reps),
        config$status_log
      )
    }
  }

  data.table::data.table(
    method_label = method_catalog$method_label,
    critical_value = apply(stat_mat, 2, stats::quantile, probs = 1 - alpha, na.rm = TRUE, type = 8),
    bootstrap_reps = bootstrap_reps,
    block_length = block_length
  )
}

compute_alarm_outcomes <- function(alarm_date, market_daily) {
  if (is.na(alarm_date)) {
    return(data.table::data.table(
      fwd_7d_return = NA_real_,
      fwd_30d_return = NA_real_,
      min_30d_return = NA_real_,
      min_30d_drawdown = NA_real_
    ))
  }
  idx <- match(alarm_date, market_daily$date)
  if (is.na(idx)) {
    idx <- max(which(market_daily$date <= alarm_date))
  }
  if (!length(idx) || is.na(idx) || idx >= nrow(market_daily)) {
    return(data.table::data.table(
      fwd_7d_return = NA_real_,
      fwd_30d_return = NA_real_,
      min_30d_return = NA_real_,
      min_30d_drawdown = NA_real_
    ))
  }
  base_price <- market_daily$spot_w[idx]
  look7 <- market_daily[(idx + 1L):min(nrow(market_daily), idx + 7L)]
  look30 <- market_daily[(idx + 1L):min(nrow(market_daily), idx + 30L)]
  data.table::data.table(
    fwd_7d_return = if (nrow(look7) == 7L && all(is.finite(look7$spot_w))) tail(look7$spot_w, 1L) / base_price - 1 else NA_real_,
    fwd_30d_return = if (nrow(look30) == 30L && all(is.finite(look30$spot_w))) tail(look30$spot_w, 1L) / base_price - 1 else NA_real_,
    min_30d_return = if (nrow(look30) == 30L && all(is.finite(look30$spot_w))) min(look30$spot_w / base_price - 1, na.rm = TRUE) else NA_real_,
    min_30d_drawdown = if (nrow(look30) == 30L && all(is.finite(look30$spot_w))) min(look30$drawdown, na.rm = TRUE) else NA_real_
  )
}

run_monitoring_stage <- function(topology_obj, network_obj, market_daily, config) {
  load_external_monitoring_modules(config)
  fpca <- fit_discrete_fpca(
    curve_mat = topology_obj$beta1_mat,
    grid = topology_obj$lambda_grid,
    training_fraction = config$training_fraction,
    q_cap = config$q_cap,
    fve_threshold = config$fve_threshold
  )

  method_catalog <- build_empirical_main_catalog()
  cv_dt <- calibrate_monitoring_methods(
    fpca$scores_train,
    k_max = nrow(fpca$scores_monitor),
    method_catalog = method_catalog,
    bootstrap_reps = config$bootstrap_reps,
    alpha = config$alpha,
    block_length = config$bootstrap_block_length
  )

  monitor_dates <- network_obj$network_dates[(fpca$m_train + 1L):nrow(topology_obj$beta1_mat)]
  result_rows <- vector("list", nrow(method_catalog))
  path_store <- list()

  for (j in seq_len(nrow(method_catalog))) {
    row <- method_catalog[j]
    out <- compute_method_path(
      fpca$scores_train,
      fpca$scores_monitor,
      standardizer = row$standardizer,
      type = row$type,
      gamma = row$gamma,
      weight_name = ifelse(is.na(row$weight_name), "U", row$weight_name)
    )
    cv <- cv_dt[method_label == row$method_label, critical_value][1L]
    first_k <- first_crossing(out$path, cv, k_index = out$k_index)
    alarm_date <- if (is.na(first_k)) as.Date(NA) else monitor_dates[first_k]
    outcomes <- compute_alarm_outcomes(alarm_date, market_daily)

    result_rows[[j]] <- data.table::data.table(
      standardizer = row$standardizer,
      type = row$type,
      gamma = row$gamma,
      weight_name = row$weight_name,
      method_label = row$method_label,
      statistic = out$stat,
      critical_value = cv,
      reject = out$stat > cv,
      first_alarm_k = first_k,
      first_alarm_date = as.character(alarm_date)
    )
    result_rows[[j]] <- cbind(result_rows[[j]], outcomes)

    path_store[[row$method_label]] <- data.table::data.table(
      date = monitor_dates,
      step_index = out$k_index,
      statistic_path = out$path,
      critical_value = cv,
      method_label = row$method_label
    )
  }

  results <- data.table::rbindlist(result_rows, use.names = TRUE, fill = TRUE)
  results[, detection_rank := frank(first_alarm_k, ties.method = "min", na.last = "keep")]
  paths <- data.table::rbindlist(path_store, use.names = TRUE, fill = TRUE)

  list(fpca = fpca, critical_values = cv_dt, results = results, paths = paths)
}

make_empty_monitoring_object <- function() {
  list(
    critical_values = data.table::data.table(
      method_label = character(),
      critical_value = numeric()
    ),
    results = data.table::data.table(
      method_label = character(),
      reject = logical(),
      first_alarm_k = integer(),
      first_alarm_date = as.character(character()),
      fwd_7d_return = numeric(),
      min_30d_return = numeric(),
      min_30d_drawdown = numeric()
    ),
    paths = data.table::data.table(
      method_label = character(),
      date = as.Date(character()),
      statistic_path = numeric(),
      critical_value = numeric()
    ),
    fpca = list(m_train = NA_integer_)
  )
}

family_analysis_checkpoint_path <- function(config, family) {
  file.path(config$cache_dir, sprintf("family_analysis_%s.rds", family))
}

family_analysis_signature <- function(config, family) {
  list(
    family = family,
    underlier = config$underlier,
    end_date = as.character(config$end_date),
    keep_top_nodes = as.integer(config$keep_top_nodes),
    roll_days = as.integer(config$roll_days),
    step_days = as.integer(config$step_days),
    lag_order = as.integer(config$lag_order),
    max_path_dim = as.integer(config$max_path_dim),
    lambda_probs = as.numeric(config$lambda_probs),
    use_binance = isTRUE(config$use_binance),
    spot_symbol = config$spot_symbol,
    daily_aggregate_path = normalizePath(config$daily_aggregate_path, winslash = "/", mustWork = TRUE)
  )
}

same_family_analysis_signature <- function(a, b) {
  if (is.null(a) || is.null(b)) return(FALSE)
  identical(a$family, b$family) &&
    identical(a$underlier, b$underlier) &&
    identical(a$end_date, b$end_date) &&
    identical(a$keep_top_nodes, b$keep_top_nodes) &&
    identical(a$roll_days, b$roll_days) &&
    identical(a$step_days, b$step_days) &&
    identical(a$lag_order, b$lag_order) &&
    identical(a$max_path_dim, b$max_path_dim) &&
    identical(isTRUE(a$use_binance), isTRUE(b$use_binance)) &&
    identical(a$spot_symbol, b$spot_symbol) &&
    identical(a$daily_aggregate_path, b$daily_aggregate_path) &&
    isTRUE(all.equal(as.numeric(a$lambda_probs), as.numeric(b$lambda_probs), tolerance = 0))
}

read_family_analysis_checkpoint <- function(config, family) {
  checkpoint_path <- family_analysis_checkpoint_path(config, family)
  if (!file.exists(checkpoint_path) || isTRUE(config$force_recompute)) {
    return(NULL)
  }

  obj <- tryCatch(readRDS(checkpoint_path), error = function(e) NULL)
  if (is.null(obj) || is.null(obj$signature) || is.null(obj$network_obj) || is.null(obj$topology_obj)) {
    return(NULL)
  }
  if (!same_family_analysis_signature(obj$signature, family_analysis_signature(config, family))) {
    return(NULL)
  }
  obj
}

write_family_analysis_checkpoint <- function(config, family, network_obj, topology_obj) {
  checkpoint_path <- family_analysis_checkpoint_path(config, family)
  saveRDS(
    list(
      signature = family_analysis_signature(config, family),
      network_obj = network_obj,
      topology_obj = topology_obj
    ),
    checkpoint_path,
    compress = FALSE
  )
  checkpoint_path
}

run_topology_monitoring_stage <- function(config) {
  daily_path <- config$daily_aggregate_path
  if (!file.exists(daily_path)) {
    stop("Missing daily aggregate cache at ", daily_path, ". Run stage 1 first.")
  }
  append_line_utf8(
    sprintf("[%s] Stage 2 start: loading daily aggregate", format(Sys.time(), "%Y-%m-%d %H:%M:%S")),
    config$status_log
  )

  daily_dt <- data.table::fread(daily_path)
  daily_dt[, date := as.Date(date)]
  if ("underlier" %in% names(daily_dt) && nzchar(config$underlier)) {
    daily_dt <- daily_dt[toupper(underlier) == toupper(config$underlier)]
  }
  if (!nrow(daily_dt)) {
    stop("No daily rows remain after filtering for underlier ", config$underlier, ".")
  }
  if (has_end_date(config)) daily_dt <- filter_dt_to_end_date(daily_dt, config$end_date)
  if (!nrow(daily_dt)) stop("No daily rows remain before the configured end_date.")
  node_obj <- build_node_panel(daily_dt, keep_top_nodes = config$keep_top_nodes)
  market_daily <- build_market_daily(daily_dt, config)
  family_keys <- intersect(config$network_families, c("iv_spillover", "flow_pressure"))
  network_map <- setNames(vector("list", length(family_keys)), family_keys)
  topology_map <- setNames(vector("list", length(family_keys)), family_keys)
  for (family in family_keys) {
    cached_family <- read_family_analysis_checkpoint(config, family)
    if (!is.null(cached_family)) {
      network_map[[family]] <- cached_family$network_obj
      topology_map[[family]] <- cached_family$topology_obj
      append_line_utf8(
        sprintf("[%s] Stage 2 progress: reused cached family analysis for %s",
                format(Sys.time(), "%Y-%m-%d %H:%M:%S"), family),
        config$status_log
      )
      next
    }

    network_map[[family]] <- build_network_series(node_obj$panel, node_obj$node_meta, config, family = family)
    topology_map[[family]] <- compute_topology_series(network_map[[family]], config)
    write_family_analysis_checkpoint(config, family, network_map[[family]], topology_map[[family]])
    append_line_utf8(
      sprintf("[%s] Stage 2 progress: saved family checkpoint for %s",
              format(Sys.time(), "%Y-%m-%d %H:%M:%S"), family),
      config$status_log
    )
  }
  aligned <- harmonize_family_dates(network_map, topology_map, anchor_family = "iv_spillover", target_family = "flow_pressure")
  network_map <- aligned$network_map
  topology_map <- aligned$topology_map
  if (!is.null(aligned$applied_shift_days) && aligned$applied_shift_days != 0L) {
    append_line_utf8(
      sprintf("[%s] Stage 2 note: shifted flow-pressure dates by %+d day(s) to align with IV windows",
              format(Sys.time(), "%Y-%m-%d %H:%M:%S"), aligned$applied_shift_days),
      config$status_log
    )
  }
  monitoring_obj <- make_empty_monitoring_object()
  append_line_utf8(
    sprintf("[%s] Stage 2 progress: topology series constructed; writing outputs", format(Sys.time(), "%Y-%m-%d %H:%M:%S")),
    config$status_log
  )

  iv_cols <- c("date", "tfi", "beta1_peak", "beta1_auc", "beta0_auc")
  flow_cols <- c("date", "tfi", "beta1_peak", "beta1_auc", "beta0_auc")
  if ("beta2_tfi" %in% names(topology_map[["iv_spillover"]]$topology_summary)) {
    iv_cols <- c(iv_cols, "beta2_tfi", "beta2_peak", "beta2_auc")
  }
  if ("beta2_tfi" %in% names(topology_map[["flow_pressure"]]$topology_summary)) {
    flow_cols <- c(flow_cols, "beta2_tfi", "beta2_peak", "beta2_auc")
  }

  iv_summary <- data.table::copy(topology_map[["iv_spillover"]]$topology_summary)[, ..iv_cols]
  flow_summary <- data.table::copy(topology_map[["flow_pressure"]]$topology_summary)[, ..flow_cols]
  for (nm in c("beta2_tfi", "beta2_peak", "beta2_auc")) {
    if (!nm %in% names(iv_summary)) iv_summary[, (nm) := NA_real_]
    if (!nm %in% names(flow_summary)) flow_summary[, (nm) := NA_real_]
  }

  dual_topology <- merge(
    iv_summary[, .(
      date,
      iv_tfi = tfi,
      iv_beta1_peak = beta1_peak,
      iv_beta1_auc = beta1_auc,
      iv_beta0_auc = beta0_auc,
      iv_beta2_tfi = beta2_tfi,
      iv_beta2_peak = beta2_peak,
      iv_beta2_auc = beta2_auc
    )],
    flow_summary[, .(
      date,
      flow_tfi = tfi,
      flow_beta1_peak = beta1_peak,
      flow_beta1_auc = beta1_auc,
      flow_beta0_auc = beta0_auc,
      flow_beta2_tfi = beta2_tfi,
      flow_beta2_peak = beta2_peak,
      flow_beta2_auc = beta2_auc
    )],
    by = "date",
    all = TRUE,
    sort = TRUE
  )

  safe_zscore <- function(x) {
    finite_idx <- is.finite(x)
    out <- rep(NA_real_, length(x))
    if (!any(finite_idx)) return(out)
    s <- stats::sd(x[finite_idx], na.rm = TRUE)
    m <- mean(x[finite_idx], na.rm = TRUE)
    if (!is.finite(s) || s <= 0 || !is.finite(m)) {
      out[finite_idx] <- 0
      return(out)
    }
    out[finite_idx] <- as.numeric((x[finite_idx] - m) / s)
    out
  }

  safe_top_decile <- function(x, p = 0.90) {
    finite_idx <- is.finite(x)
    out <- rep(FALSE, length(x))
    if (!any(finite_idx)) return(out)
    q <- suppressWarnings(as.numeric(stats::quantile(x[finite_idx], p, na.rm = TRUE, names = FALSE)))
    if (!is.finite(q)) return(out)
    out[finite_idx] <- x[finite_idx] >= q
    out
  }

  dual_topology[, iv_tfi_z := safe_zscore(iv_tfi)]
  dual_topology[, flow_tfi_z := safe_zscore(flow_tfi)]
  dual_topology[, joint_score := iv_tfi_z + flow_tfi_z]
  if (all(c("iv_beta2_tfi", "flow_beta2_tfi") %in% names(dual_topology))) {
    dual_topology[, iv_beta2_tfi_z := safe_zscore(iv_beta2_tfi)]
    dual_topology[, flow_beta2_tfi_z := safe_zscore(flow_beta2_tfi)]
    dual_topology[, joint_beta2_score := iv_beta2_tfi_z + flow_beta2_tfi_z]
  }
  dual_topology[, iv_burst := safe_top_decile(iv_tfi)]
  dual_topology[, flow_burst := safe_top_decile(flow_tfi)]
  dual_topology[, joint_burst := iv_burst & flow_burst]
  if ("joint_beta2_score" %in% names(dual_topology)) {
    dual_topology[, iv_beta2_burst := safe_top_decile(iv_beta2_tfi)]
    dual_topology[, flow_beta2_burst := safe_top_decile(flow_beta2_tfi)]
    dual_topology[, joint_beta2_burst := iv_beta2_burst & flow_beta2_burst]
  }

  data.table::fwrite(node_obj$node_meta, file.path(config$output_dir, "selected_nodes.csv"))
  data.table::fwrite(market_daily, file.path(config$output_dir, "market_daily_summary.csv"))
  data.table::fwrite(topology_map[["iv_spillover"]]$topology_long, file.path(config$output_dir, "topology_curves_long_iv_spillover.csv"))
  data.table::fwrite(topology_map[["flow_pressure"]]$topology_long, file.path(config$output_dir, "topology_curves_long_flow_pressure.csv"))
  data.table::fwrite(topology_map[["iv_spillover"]]$topology_summary, file.path(config$output_dir, "topology_summary_iv_spillover.csv"))
  data.table::fwrite(topology_map[["flow_pressure"]]$topology_summary, file.path(config$output_dir, "topology_summary_flow_pressure.csv"))
  data.table::fwrite(topology_map[["iv_spillover"]]$topology_summary, file.path(config$output_dir, "topology_summary.csv"))
  data.table::fwrite(dual_topology, file.path(config$output_dir, "topology_summary_dual.csv"))
  data.table::fwrite(monitoring_obj$critical_values, file.path(config$output_dir, "monitoring_critical_values.csv"))
  data.table::fwrite(monitoring_obj$results, file.path(config$output_dir, "monitoring_results.csv"))
  data.table::fwrite(monitoring_obj$paths, file.path(config$output_dir, "monitoring_paths.csv"))
  append_line_utf8(
    sprintf("[%s] Stage 2 progress: CSV outputs written; saving bundle", format(Sys.time(), "%Y-%m-%d %H:%M:%S")),
    config$status_log
  )

  saveRDS(
    list(
      node_obj = node_obj,
      market_daily = market_daily,
      network_map = network_map,
      topology_map = topology_map,
      dual_topology = dual_topology,
      monitoring_obj = monitoring_obj,
      config = config
    ),
    config$analysis_bundle_path,
    compress = FALSE
  )
  append_line_utf8(
    sprintf("[%s] Stage 2 progress: analysis bundle saved", format(Sys.time(), "%Y-%m-%d %H:%M:%S")),
    config$status_log
  )

  summary_lines <- c(
    sprintf("Selected nodes: %d", nrow(node_obj$node_meta)),
    sprintf("Daily sample: %s to %s", min(market_daily$date), max(market_daily$date)),
    sprintf("Network windows: %d", length(network_map[["iv_spillover"]]$W_list)),
    sprintf("IV lambda grid length: %d", length(topology_map[["iv_spillover"]]$lambda_grid)),
    sprintf("Flow lambda grid length: %d", length(topology_map[["flow_pressure"]]$lambda_grid)),
    sprintf("Joint burst windows: %d", sum(dual_topology$joint_burst, na.rm = TRUE)),
    sprintf("Training windows: %s", ifelse(is.na(monitoring_obj$fpca$m_train), "NA", as.character(monitoring_obj$fpca$m_train))),
    sprintf("Bootstrap reps: %d", config$bootstrap_reps)
  )
  write_lines_utf8(summary_lines, file.path(config$output_dir, "stage2_topology_monitoring_summary.txt"))
  append_line_utf8(
    sprintf("[%s] Stage 2 done: topology and monitoring outputs written", format(Sys.time(), "%Y-%m-%d %H:%M:%S")),
    config$status_log
  )

  invisible(list(
    node_obj = node_obj,
    market_daily = market_daily,
    network_map = network_map,
    topology_map = topology_map,
    dual_topology = dual_topology,
    monitoring_obj = monitoring_obj
  ))
}
