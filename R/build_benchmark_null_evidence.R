
source(file.path(resolve_analysis_root(), "R", "common_clean.R"))
source(file.path(resolve_analysis_root(), "R", "build_topology_monitoring.R"))

betti_from_adjacency <- function(adj, max_path_dim, ph) {
  adj <- as.matrix(adj)
  n_nodes <- nrow(adj)
  nodes0 <- as.integer(0:(n_nodes - 1L))
  idx <- which(adj & row(adj) != col(adj), arr.ind = TRUE)
  if (!nrow(idx)) {
    out <- c(n_nodes, rep(0L, max_path_dim))
    names(out) <- paste0("beta", 0:max_path_dim)
    return(out)
  }
  edges0 <- cbind(as.integer(idx[, 1L] - 1L), as.integer(idx[, 2L] - 1L))
  out <- as.integer(ph$path_homology(edges0, nodes0, as.integer(max_path_dim)))
  names(out) <- paste0("beta", 0:max_path_dim)
  out
}

get_window_slice <- function(network_obj, window_idx, config) {
  eidx <- network_obj$end_idx[window_idx]
  start_idx <- eidx - as.integer(config$roll_days) + 1L
  network_obj$series_matrix[start_idx:eidx, , drop = FALSE]
}

compute_forward_targets <- function(market_daily, dates, rv_horizon = 14L, dd_horizon = 30L) {
  md <- data.table::as.data.table(market_daily)
  data.table::setorder(md, date)
  if (!"log_return" %in% names(md)) stop("market_daily must contain log_return.")
  targets <- vector("list", length(dates))
  for (i in seq_along(dates)) {
    d <- as.Date(dates[i])
    idx <- match(d, md$date)
    if (is.na(idx) || idx >= nrow(md)) {
      targets[[i]] <- data.table::data.table(
        date = d,
        future_rv14 = NA_real_,
        future_min_drawdown30 = NA_real_
      )
      next
    }
    rv_idx <- (idx + 1L):min(nrow(md), idx + rv_horizon)
    dd_idx <- (idx + 1L):min(nrow(md), idx + dd_horizon)
    future_rv14 <- if (length(rv_idx) == rv_horizon && all(is.finite(md$log_return[rv_idx]))) sqrt(sum(md$log_return[rv_idx]^2, na.rm = TRUE)) else NA_real_
    future_min_drawdown30 <- if (length(dd_idx) == dd_horizon && all(is.finite(md$drawdown[dd_idx]))) min(md$drawdown[dd_idx], na.rm = TRUE) else NA_real_
    targets[[i]] <- data.table::data.table(
      date = d,
      future_rv14 = future_rv14,
      future_min_drawdown30 = future_min_drawdown30
    )
  }
  data.table::rbindlist(targets)
}

ridge_var1_connectedness <- function(X, H = 5L, ridge = 1e-4) {
  X <- as.matrix(X)
  X <- X[, apply(X, 2, function(v) stats::sd(v, na.rm = TRUE) > 0), drop = FALSE]
  k <- ncol(X)
  n <- nrow(X)
  if (k < 2L || n < 10L) return(NA_real_)

  Y <- X[-1L, , drop = FALSE]
  XL <- X[-n, , drop = FALSE]
  XtX <- crossprod(XL)
  A <- solve(XtX + diag(ridge, ncol(XL)), crossprod(XL, Y))
  U <- Y - XL %*% A
  Sigma <- stats::cov(U)
  if (any(!is.finite(Sigma))) return(NA_real_)

  # Regression rows satisfy Y = XL %*% A. Impulse responses act on column innovations.
  transition <- t(A)
  psi_list <- vector("list", H)
  psi_list[[1L]] <- diag(k)
  if (H >= 2L) {
    psi_list[[2L]] <- transition
  }
  if (H > 2L) {
    for (h in 3:H) psi_list[[h]] <- psi_list[[h - 1L]] %*% transition
  }

  fevd <- matrix(0, nrow = k, ncol = k)
  for (i in seq_len(k)) {
    denom <- 0
    numer <- numeric(k)
    for (h in seq_len(H)) {
      Psi <- psi_list[[h]]
      row_i <- Psi[i, , drop = FALSE]
      denom <- denom + as.numeric(row_i %*% Sigma %*% t(row_i))
      for (j in seq_len(k)) {
        numer[j] <- numer[j] + (as.numeric(row_i %*% Sigma[, j, drop = FALSE])^2) / max(Sigma[j, j], 1e-8)
      }
    }
    if (denom > 0) fevd[i, ] <- numer / denom
  }
  rs <- rowSums(fevd)
  fevd <- fevd / pmax(rs, 1e-8)
  100 * (1 - mean(diag(fevd), na.rm = TRUE))
}

mst_backbone_metrics <- function(corr_mat) {
  corr_mat <- as.matrix(corr_mat)
  abs_corr <- abs(corr_mat)
  diag(abs_corr) <- NA_real_
  if (all(!is.finite(abs_corr))) {
    return(c(
      mean_abs_corr = NA_real_,
      max_abs_corr = NA_real_,
      eig_share1 = NA_real_,
      mst_mean_abs_corr = NA_real_,
      mst_total_abs_corr = NA_real_,
      backbone_mean_abs_corr = NA_real_,
      backbone_density = NA_real_,
      forman_backbone_curvature = NA_real_
    ))
  }

  mean_abs_corr <- mean(abs_corr, na.rm = TRUE)
  max_abs_corr <- max(abs_corr, na.rm = TRUE)

  eig_vals <- eigen(corr_mat, symmetric = TRUE, only.values = TRUE)$values
  eig_vals[!is.finite(eig_vals)] <- 0
  eig_share1 <- if (sum(pmax(eig_vals, 0)) > 0) max(eig_vals, na.rm = TRUE) / sum(pmax(eig_vals, 0)) else NA_real_

  dist_mat <- 1 - abs(corr_mat)
  diag(dist_mat) <- 0
  dist_mat[!is.finite(dist_mat)] <- 1
  g_dist <- igraph::graph_from_adjacency_matrix(dist_mat, mode = "undirected", weighted = TRUE, diag = FALSE)
  mst_g <- igraph::mst(g_dist, weights = igraph::E(g_dist)$weight)
  mst_dist <- igraph::E(mst_g)$weight
  mst_abs <- 1 - mst_dist

  upper_vals <- abs_corr[upper.tri(abs_corr)]
  upper_vals <- upper_vals[is.finite(upper_vals)]
  q_backbone <- if (length(upper_vals)) stats::quantile(upper_vals, 0.85, na.rm = TRUE) else NA_real_
  backbone_adj <- matrix(FALSE, nrow = nrow(abs_corr), ncol = ncol(abs_corr), dimnames = dimnames(abs_corr))
  if (is.finite(q_backbone)) {
    backbone_adj <- abs_corr >= q_backbone
    backbone_adj[!is.finite(backbone_adj)] <- FALSE
  }
  diag(backbone_adj) <- FALSE
  backbone_g <- igraph::graph_from_adjacency_matrix(backbone_adj * 1, mode = "undirected", diag = FALSE)
  degs <- igraph::degree(backbone_g)
  if (igraph::ecount(backbone_g) > 0) {
    ed <- igraph::ends(backbone_g, igraph::E(backbone_g), names = FALSE)
    curvature <- 4 - degs[ed[, 1L]] - degs[ed[, 2L]]
    # Divide once so graphs with the same integer sum and edge count tie exactly.
    mean_curv <- sum(curvature) / length(curvature)
  } else {
    mean_curv <- NA_real_
  }

  c(
    mean_abs_corr = mean_abs_corr,
    max_abs_corr = max_abs_corr,
    eig_share1 = eig_share1,
    mst_mean_abs_corr = mean(mst_abs, na.rm = TRUE),
    mst_total_abs_corr = sum(mst_abs, na.rm = TRUE),
    backbone_mean_abs_corr = if (is.finite(q_backbone)) mean(upper_vals[upper_vals >= q_backbone], na.rm = TRUE) else NA_real_,
    backbone_density = mean(backbone_adj[upper.tri(backbone_adj)], na.rm = TRUE),
    forman_backbone_curvature = mean_curv
  )
}

compute_benchmark_metrics <- function(bundle, config, workers = 1L) {
  network_obj <- bundle$network_map[["iv_spillover"]]
  market_daily <- bundle$market_daily
  dual_topology <- data.table::as.data.table(bundle$dual_topology)

  idx_chunks <- split(seq_along(network_obj$network_dates), ceiling(seq_along(network_obj$network_dates) / max(20L, ceiling(length(network_obj$network_dates) / max(1L, workers * 4L)))))

  chunk_fun <- function(idx_chunk) {
    lapply(idx_chunk, function(ii) {
      Xw <- get_window_slice(network_obj, ii, config)
      corr_mat <- suppressWarnings(stats::cor(Xw, use = "pairwise.complete.obs"))
      base_metrics <- mst_backbone_metrics(corr_mat)
      W <- network_obj$W_list[[ii]]
      out_strength <- rowSums(W, na.rm = TRUE)
      in_strength <- colSums(W, na.rm = TRUE)
      data.table::data.table(
        date = network_obj$network_dates[ii],
        dy_total_connectedness = ridge_var1_connectedness(Xw, H = 5L),
        granger_total_weight = mean(W[row(W) != col(W)], na.rm = TRUE),
        granger_out_strength_dispersion = stats::sd(out_strength, na.rm = TRUE),
        granger_in_strength_dispersion = stats::sd(in_strength, na.rm = TRUE),
        mean_abs_corr = base_metrics["mean_abs_corr"],
        max_abs_corr = base_metrics["max_abs_corr"],
        eig_share1 = base_metrics["eig_share1"],
        mst_mean_abs_corr = base_metrics["mst_mean_abs_corr"],
        mst_total_abs_corr = base_metrics["mst_total_abs_corr"],
        backbone_mean_abs_corr = base_metrics["backbone_mean_abs_corr"],
        backbone_density = base_metrics["backbone_density"],
        forman_backbone_curvature = base_metrics["forman_backbone_curvature"]
      )
    })
  }

  res_chunks <- if (workers > 1L) parallel::mclapply(idx_chunks, chunk_fun, mc.cores = workers) else lapply(idx_chunks, chunk_fun)
  metrics_dt <- data.table::rbindlist(unlist(res_chunks, recursive = FALSE), use.names = TRUE, fill = TRUE)

  # Curvature uses the 23 largest pairs in each window. Density uses a
  # single pooled cutoff so that it can vary across windows.
  correlations <- vapply(seq_along(network_obj$network_dates), function(i) {
    corr <- abs(stats::cor(get_window_slice(network_obj, i, config), use = "pairwise.complete.obs"))
    corr[upper.tri(corr)]
  }, numeric(choose(ncol(network_obj$series_matrix), 2L)))
  stopifnot(all(is.finite(correlations)))
  fixed_cutoff <- stats::quantile(correlations, 0.85, names = FALSE)
  metrics_dt[, within_window_density := backbone_density]
  metrics_dt[, backbone_density := colMeans(correlations >= fixed_cutoff)]
  target_dt <- compute_forward_targets(market_daily, metrics_dt$date)
  metrics_dt <- merge(metrics_dt, target_dt, by = "date", all.x = TRUE, sort = TRUE)
  metrics_dt <- merge(
    metrics_dt,
    dual_topology[, c("date", intersect(
      c("iv_tfi", "flow_tfi", "joint_score", "iv_beta2_tfi", "flow_beta2_tfi", "joint_beta2_score"),
      names(dual_topology)
    )), with = FALSE],
    by = "date",
    all.x = TRUE,
    sort = TRUE
  )
  md <- data.table::as.data.table(market_daily)[, .(date, current_vol_7d = vol_7d, current_abs_drawdown = abs(drawdown))]
  metrics_dt <- merge(metrics_dt, md, by = "date", all.x = TRUE, sort = TRUE)
  metrics_dt
}

rank_auc <- function(score, label) {
  ok <- is.finite(score) & !is.na(label)
  score <- score[ok]
  label <- as.integer(label[ok])
  if (length(unique(label)) < 2L || !length(score)) return(NA_real_)
  r <- rank(score, ties.method = "average")
  n1 <- sum(label == 1L)
  n0 <- sum(label == 0L)
  (sum(r[label == 1L]) - n1 * (n1 + 1) / 2) / (n1 * n0)
}

evaluate_benchmarks <- function(metrics_dt) {
  dt <- data.table::copy(metrics_dt)
  severe_dd_cut <- stats::quantile(dt$future_min_drawdown30, 0.10, na.rm = TRUE)
  high_rv_cut <- stats::quantile(dt$future_rv14, 0.90, na.rm = TRUE)
  dt[, severe_drawdown_event := future_min_drawdown30 <= severe_dd_cut]
  dt[, high_rv_event := future_rv14 >= high_rv_cut]

  metric_cols <- setdiff(names(dt), c("date", "future_rv14", "future_min_drawdown30", "severe_drawdown_event", "high_rv_event"))
  metric_cols <- setdiff(metric_cols, "within_window_density")
  metric_cols <- metric_cols[vapply(dt[, ..metric_cols], function(x) any(is.finite(x)), logical(1))]
  rows <- lapply(metric_cols, function(m) {
    x <- dt[[m]]
    data.table::data.table(
      metric = m,
      spearman_future_drawdown = suppressWarnings(stats::cor(x, dt$future_min_drawdown30, method = "spearman", use = "pairwise.complete.obs")),
      spearman_future_rv14 = suppressWarnings(stats::cor(x, dt$future_rv14, method = "spearman", use = "pairwise.complete.obs")),
      auc_severe_drawdown = rank_auc(x, dt$severe_drawdown_event),
      auc_high_rv14 = rank_auc(x, dt$high_rv_event),
      top_decile_mean_future_dd = {
        q <- stats::quantile(x, 0.90, na.rm = TRUE)
        mean(dt$future_min_drawdown30[x >= q], na.rm = TRUE)
      },
      top_decile_mean_future_rv14 = {
        q <- stats::quantile(x, 0.90, na.rm = TRUE)
        mean(dt$future_rv14[x >= q], na.rm = TRUE)
      }
    )
  })
  data.table::rbindlist(rows, use.names = TRUE, fill = TRUE)[order(-auc_severe_drawdown, -auc_high_rv14)]
}

block_shuffle_series <- function(X, block_length = 10L) {
  X <- as.matrix(X)
  n <- nrow(X)
  k <- ncol(X)
  blocks <- split(seq_len(n), ceiling(seq_len(n) / block_length))
  out <- matrix(NA_real_, nrow = n, ncol = k, dimnames = dimnames(X))
  for (j in seq_len(k)) {
    ord <- sample(seq_along(blocks))
    idx <- unlist(blocks[ord], use.names = FALSE)
    out[, j] <- X[idx[seq_len(n)], j]
  }
  out
}

bucket_label_randomize_series <- function(X) {
  X <- as.matrix(X)
  out <- X
  for (i in seq_len(nrow(X))) {
    out[i, ] <- X[i, sample.int(ncol(X))]
  }
  out
}

safe_zscore_local <- function(x) {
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

safe_peak <- function(x) {
  x <- x[is.finite(x)]
  if (!length(x)) return(NA_real_)
  max(x, na.rm = TRUE)
}

peak_date_for_series <- function(x, dates) {
  if (!length(x) || !length(dates)) return(as.Date(NA))
  ok <- is.finite(x)
  if (!any(ok)) return(as.Date(NA))
  dates[which.max(ifelse(ok, x, -Inf))]
}

normalize_with_reference <- function(x, center, scale) {
  if (!is.finite(x) || !is.finite(center) || !is.finite(scale) || scale <= 0) return(NA_real_)
  as.numeric((x - center) / scale)
}

compute_joint_index <- function(iv_series, flow_series) {
  safe_zscore_local(iv_series) + safe_zscore_local(flow_series)
}

compute_joint_index_with_reference <- function(iv_value, flow_value, iv_center, iv_scale, flow_center, flow_scale) {
  normalize_with_reference(iv_value, iv_center, iv_scale) +
    normalize_with_reference(flow_value, flow_center, flow_scale)
}

compute_tfi_series_from_weight_list <- function(W_list, lambda_grid, config, max_path_dim = 2L) {
  source(config$pathhomology_path, local = FALSE)
  ph <- PathHomology()
  strong_w <- trapz_weights(lambda_grid)
  beta1_tfi <- numeric(length(W_list))
  beta2_tfi <- rep(NA_real_, length(W_list))
  for (ii in seq_along(W_list)) {
    betti <- betti_from_weightmat(W_list[[ii]], lambda_grid, max_path_dim = max_path_dim, ph = ph)
    beta1_tfi[ii] <- sum(betti[, "beta1"] * strong_w)
    if (max_path_dim >= 2L && "beta2" %in% colnames(betti)) {
      beta2_tfi[ii] <- sum(betti[, "beta2"] * strong_w)
    }
  }
  data.table::data.table(beta1_tfi = beta1_tfi, beta2_tfi = beta2_tfi)
}

compute_strong_tfi_for_series <- function(X_series, network_obj, config, lambda_grid, window_idx = seq_along(network_obj$end_idx), max_path_dim = 2L) {
  W_list <- vector("list", length(window_idx))
  for (jj in seq_along(window_idx)) {
    ii <- window_idx[jj]
    eidx <- network_obj$end_idx[ii]
    start_idx <- eidx - as.integer(config$roll_days) + 1L
    Xw <- X_series[start_idx:eidx, , drop = FALSE]
    W_list[[jj]] <- compute_weight_sign_matrix(Xw, p = config$lag_order)$weight
  }
  compute_tfi_series_from_weight_list(W_list, lambda_grid, config = config, max_path_dim = max_path_dim)
}

compute_tfi_for_selected_windows_from_series <- function(X_series, network_obj, config, lambda_grid, window_idx, max_path_dim = 2L) {
  if (!length(window_idx)) return(data.table::data.table(window_idx = integer(), date = as.Date(character()), beta1_tfi = numeric(), beta2_tfi = numeric()))
  out <- compute_strong_tfi_for_series(
    X_series = X_series,
    network_obj = network_obj,
    config = config,
    lambda_grid = lambda_grid,
    window_idx = window_idx,
    max_path_dim = max_path_dim
  )
  out[, window_idx := window_idx]
  out[, date := network_obj$network_dates[window_idx]]
  data.table::setcolorder(out, c("window_idx", "date", setdiff(names(out), c("window_idx", "date"))))
  out
}

degree_preserving_tfi_null_series <- function(W_list, lambda_grid, config, max_path_dim = 2L) {
  source(config$pathhomology_path, local = FALSE)
  ph <- PathHomology()
  strong_w <- trapz_weights(lambda_grid)
  beta1_tfi <- numeric(length(W_list))
  beta2_tfi <- rep(NA_real_, length(W_list))
  for (ii in seq_along(W_list)) {
    beta_vals <- matrix(0, nrow = length(lambda_grid), ncol = max_path_dim + 1L)
    colnames(beta_vals) <- paste0("beta", 0:max_path_dim)
    for (kk in seq_along(lambda_grid)) {
      A <- (W_list[[ii]] >= lambda_grid[kk]) * 1L
      diag(A) <- 0L
      if (sum(A) == 0L) {
        beta_vals[kk, ] <- c(nrow(A), rep(0L, max_path_dim))
      } else {
        gobs <- igraph::graph_from_adjacency_matrix(A, mode = "directed", diag = FALSE)
        n_switch <- max(20L, 10L * igraph::ecount(gobs))
        gnull <- tryCatch(
          suppressWarnings(igraph::rewire(gobs, with = igraph::keeping_degseq(niter = n_switch))),
          error = function(e) NULL
        )
        if (is.null(gnull)) {
          beta_vals[kk, ] <- c(nrow(A), rep(0L, max_path_dim))
        } else {
          A_null <- as.matrix(igraph::as_adjacency_matrix(gnull, sparse = FALSE))
          beta_vals[kk, ] <- betti_from_adjacency(A_null > 0, max_path_dim = max_path_dim, ph = ph)
        }
      }
    }
    beta1_tfi[ii] <- sum(beta_vals[, "beta1"] * strong_w)
    if (max_path_dim >= 2L && "beta2" %in% colnames(beta_vals)) {
      beta2_tfi[ii] <- sum(beta_vals[, "beta2"] * strong_w)
    }
  }
  data.table::data.table(beta1_tfi = beta1_tfi, beta2_tfi = beta2_tfi)
}

empty_beta2_reference_targets <- function() {
  list(
    observed = data.table::data.table(statistic = character(), observed_peak = numeric(), observed_date = as.Date(character())),
    iv_center = NA_real_,
    iv_scale = NA_real_,
    flow_center = NA_real_,
    flow_scale = NA_real_,
    iv_peak_idx = NA_integer_,
    flow_peak_idx = NA_integer_,
    joint_peak_idx_iv = NA_integer_,
    joint_peak_idx_flow = NA_integer_
  )
}

make_beta2_reference_targets <- function(beta2_wide, bundle) {
  beta2_wide <- data.table::as.data.table(beta2_wide)
  if (!all(c("date", "iv_spillover", "flow_pressure") %in% names(beta2_wide))) {
    return(empty_beta2_reference_targets())
  }
  beta2_wide[, date := as.Date(date)]
  beta2_wide[, joint_beta2_score := compute_joint_index(iv_spillover, flow_pressure)]
  if (!any(is.finite(beta2_wide$iv_spillover)) || !any(is.finite(beta2_wide$flow_pressure))) {
    return(empty_beta2_reference_targets())
  }

  iv_peak_date <- beta2_wide$date[which.max(beta2_wide$iv_spillover)]
  flow_peak_date <- beta2_wide$date[which.max(beta2_wide$flow_pressure)]
  joint_peak_date <- beta2_wide$date[which.max(beta2_wide$joint_beta2_score)]

  iv_dates <- bundle$network_map[["iv_spillover"]]$network_dates
  flow_dates <- bundle$network_map[["flow_pressure"]]$network_dates

  list(
    observed = data.table::data.table(
      statistic = c("iv_beta2_tfi", "flow_beta2_tfi", "joint_beta2_score"),
      observed_peak = c(
        max(beta2_wide$iv_spillover, na.rm = TRUE),
        max(beta2_wide$flow_pressure, na.rm = TRUE),
        max(beta2_wide$joint_beta2_score, na.rm = TRUE)
      ),
      observed_date = as.Date(c(iv_peak_date, flow_peak_date, joint_peak_date))
    ),
    iv_center = mean(beta2_wide$iv_spillover, na.rm = TRUE),
    iv_scale = stats::sd(beta2_wide$iv_spillover, na.rm = TRUE),
    flow_center = mean(beta2_wide$flow_pressure, na.rm = TRUE),
    flow_scale = stats::sd(beta2_wide$flow_pressure, na.rm = TRUE),
    iv_peak_idx = match(iv_peak_date, iv_dates),
    flow_peak_idx = match(flow_peak_date, flow_dates),
    joint_peak_idx_iv = match(joint_peak_date, iv_dates),
    joint_peak_idx_flow = match(joint_peak_date, flow_dates)
  )
}

load_beta2_reference_targets <- function(bundle, config) {
  beta2_bundle_path <- file.path(config$cache_dir, "signed_persistent_extension_bundle.rds")
  if (file.exists(beta2_bundle_path)) {
    beta2_bundle <- readRDS(beta2_bundle_path)
    if (has_end_date(config)) {
      beta2_bundle <- trim_signed_bundle_to_end_date(beta2_bundle, config$end_date)
    }
    summary_all <- data.table::as.data.table(beta2_bundle$summary_all)
    if (all(c("date", "family", "full_beta2_tfi") %in% names(summary_all))) {
      beta2_wide <- data.table::dcast(
        summary_all[, .(date, family, full_beta2_tfi)],
        date ~ family,
        value.var = "full_beta2_tfi"
      )
      ref <- make_beta2_reference_targets(beta2_wide, bundle)
      if (nrow(ref$observed)) return(ref)
    }
  }

  # ETH may have beta2 computed by the lighter direct dimension-2 pass rather
  # than by the full signed/persistent extension.  Use that output as the same
  # observed beta2 target so the null suite remains symmetric across assets.
  component_path <- file.path(config$output_dir, "higher_order_beta2_components.csv")
  if (!file.exists(component_path)) return(empty_beta2_reference_targets())

  components <- data.table::fread(component_path)
  if (!all(c("date", "family", "full_beta2_tfi") %in% names(components))) {
    return(empty_beta2_reference_targets())
  }
  components[, date := as.Date(date)]
  if (has_end_date(config)) {
    components <- filter_dt_to_end_date(components, config$end_date)
  }
  beta2_wide <- data.table::dcast(
    components[, .(date, family, full_beta2_tfi)],
    date ~ family,
    value.var = "full_beta2_tfi"
  )
  make_beta2_reference_targets(beta2_wide, bundle)
}

compute_observed_null_targets <- function(bundle, config, window_stride = 3L) {
  family_keys <- c("iv_spillover", "flow_pressure")
  use_idx <- seq(1L, length(bundle$network_map[[family_keys[1L]]]$end_idx), by = max(1L, as.integer(window_stride)))
  family_series <- setNames(vector("list", length(family_keys)), family_keys)

  for (family in family_keys) {
    network_obj <- bundle$network_map[[family]]
    topology_obj <- bundle$topology_map[[family]]
    lambda_grid <- topology_obj$lambda_grid[topology_obj$lambda_grid >= stats::quantile(topology_obj$lambda_grid, 0.70, na.rm = TRUE)]
    family_series[[family]] <- compute_tfi_series_from_weight_list(
      W_list = network_obj$W_list[use_idx],
      lambda_grid = lambda_grid,
      config = config,
      max_path_dim = 1L
    )
    family_series[[family]][, date := network_obj$network_dates[use_idx]]
  }

  dates <- family_series[["iv_spillover"]]$date
  joint_beta1 <- compute_joint_index(family_series[["iv_spillover"]]$beta1_tfi, family_series[["flow_pressure"]]$beta1_tfi)
  beta2_ref <- load_beta2_reference_targets(bundle, config)

  observed_beta1 <- data.table::data.table(
    statistic = c("iv_tfi", "flow_tfi", "joint_score", "iv_beta2_tfi", "flow_beta2_tfi", "joint_beta2_score"),
    observed_peak = c(
      safe_peak(family_series[["iv_spillover"]]$beta1_tfi),
      safe_peak(family_series[["flow_pressure"]]$beta1_tfi),
      safe_peak(joint_beta1),
      NA_real_,
      NA_real_,
      NA_real_
    ),
    observed_date = as.Date(c(
      peak_date_for_series(family_series[["iv_spillover"]]$beta1_tfi, dates),
      peak_date_for_series(family_series[["flow_pressure"]]$beta1_tfi, dates),
      peak_date_for_series(joint_beta1, dates),
      NA,
      NA,
      NA
    ))
  )
  observed_dt <- data.table::rbindlist(
    list(
      observed_beta1[statistic %in% c("iv_tfi", "flow_tfi", "joint_score")],
      beta2_ref$observed
    ),
    use.names = TRUE,
    fill = TRUE
  )

  list(use_idx = use_idx, family_series = family_series, observed = observed_dt, beta2_ref = beta2_ref)
}

collect_peak_statistics <- function(iv_series, flow_series, beta2_null_values, beta2_ref, null_type, replicate, dates) {
  joint_beta1 <- compute_joint_index(iv_series$beta1_tfi, flow_series$beta1_tfi)
  beta1_dt <- data.table::data.table(
    null_type = null_type,
    replicate = replicate,
    statistic = c("iv_tfi", "flow_tfi", "joint_score"),
    null_peak = c(
      safe_peak(iv_series$beta1_tfi),
      safe_peak(flow_series$beta1_tfi),
      safe_peak(joint_beta1)
    ),
    null_peak_date = as.Date(c(
      peak_date_for_series(iv_series$beta1_tfi, dates),
      peak_date_for_series(flow_series$beta1_tfi, dates),
      peak_date_for_series(joint_beta1, dates)
    ))
  )
  if (is.null(beta2_null_values) || !nrow(beta2_ref$observed)) {
    return(beta1_dt)
  }
  beta2_dt <- data.table::data.table(
    null_type = null_type,
    replicate = replicate,
    statistic = c("iv_beta2_tfi", "flow_beta2_tfi", "joint_beta2_score"),
    null_peak = c(
      beta2_null_values$iv_beta2_tfi,
      beta2_null_values$flow_beta2_tfi,
      beta2_null_values$joint_beta2_score
    ),
    null_peak_date = as.Date(c(
      beta2_ref$observed[statistic == "iv_beta2_tfi", observed_date],
      beta2_ref$observed[statistic == "flow_beta2_tfi", observed_date],
      beta2_ref$observed[statistic == "joint_beta2_score", observed_date]
    ))
  )
  data.table::rbindlist(list(beta1_dt, beta2_dt), use.names = TRUE, fill = TRUE)
}

compute_null_suite <- function(bundle, config, reps = 20L, window_stride = 3L, workers = 1L) {
  family_keys <- c("iv_spillover", "flow_pressure")
  family_specs <- setNames(vector("list", length(family_keys)), family_keys)
  for (family in family_keys) {
    topology_obj <- bundle$topology_map[[family]]
    family_specs[[family]] <- list(
      network_obj = bundle$network_map[[family]],
      X_series = bundle$network_map[[family]]$series_matrix,
      lambda_grid = topology_obj$lambda_grid[topology_obj$lambda_grid >= stats::quantile(topology_obj$lambda_grid, 0.70, na.rm = TRUE)]
    )
  }

  observed_obj <- compute_observed_null_targets(bundle, config, window_stride = window_stride)
  use_idx <- observed_obj$use_idx
  use_dates <- observed_obj$family_series[["iv_spillover"]]$date
  beta2_ref <- observed_obj$beta2_ref

  has_beta2_ref <- nrow(beta2_ref$observed) > 0L
  iv_beta2_idx <- if (has_beta2_ref) sort(unique(stats::na.omit(c(beta2_ref$iv_peak_idx, beta2_ref$joint_peak_idx_iv)))) else integer()
  flow_beta2_idx <- if (has_beta2_ref) sort(unique(stats::na.omit(c(beta2_ref$flow_peak_idx, beta2_ref$joint_peak_idx_flow)))) else integer()

  run_block_or_label_null <- function(rep_id, null_type) {
    seed_offset <- if (identical(null_type, "block_shuffle")) 1000L else 2000L
    set.seed(config$seed + seed_offset + rep_id)
    randomizer <- if (identical(null_type, "block_shuffle")) {
      function(X) block_shuffle_series(X, block_length = 10L)
    } else {
      bucket_label_randomize_series
    }
    iv_x_null <- randomizer(family_specs[["iv_spillover"]]$X_series)
    flow_x_null <- randomizer(family_specs[["flow_pressure"]]$X_series)
    iv_series <- compute_strong_tfi_for_series(
      iv_x_null,
      family_specs[["iv_spillover"]]$network_obj,
      config,
      family_specs[["iv_spillover"]]$lambda_grid,
      window_idx = use_idx,
      max_path_dim = 1L
    )
    flow_series <- compute_strong_tfi_for_series(
      flow_x_null,
      family_specs[["flow_pressure"]]$network_obj,
      config,
      family_specs[["flow_pressure"]]$lambda_grid,
      window_idx = use_idx,
      max_path_dim = 1L
    )
    beta2_null_values <- NULL
    if (has_beta2_ref && length(iv_beta2_idx) && length(flow_beta2_idx)) {
      iv_beta2_eval <- compute_tfi_for_selected_windows_from_series(
        X_series = iv_x_null,
        network_obj = family_specs[["iv_spillover"]]$network_obj,
        config = config,
        lambda_grid = family_specs[["iv_spillover"]]$lambda_grid,
        window_idx = iv_beta2_idx,
        max_path_dim = 2L
      )
      flow_beta2_eval <- compute_tfi_for_selected_windows_from_series(
        X_series = flow_x_null,
        network_obj = family_specs[["flow_pressure"]]$network_obj,
        config = config,
        lambda_grid = family_specs[["flow_pressure"]]$lambda_grid,
        window_idx = flow_beta2_idx,
        max_path_dim = 2L
      )
      beta2_null_values <- list(
        iv_beta2_tfi = iv_beta2_eval[window_idx == beta2_ref$iv_peak_idx, beta2_tfi][1],
        flow_beta2_tfi = flow_beta2_eval[window_idx == beta2_ref$flow_peak_idx, beta2_tfi][1],
        joint_beta2_score = compute_joint_index_with_reference(
          iv_value = iv_beta2_eval[window_idx == beta2_ref$joint_peak_idx_iv, beta2_tfi][1],
          flow_value = flow_beta2_eval[window_idx == beta2_ref$joint_peak_idx_flow, beta2_tfi][1],
          iv_center = beta2_ref$iv_center,
          iv_scale = beta2_ref$iv_scale,
          flow_center = beta2_ref$flow_center,
          flow_scale = beta2_ref$flow_scale
        )
      )
    }
    collect_peak_statistics(
      iv_series,
      flow_series,
      beta2_null_values = beta2_null_values,
      beta2_ref = beta2_ref,
      null_type = null_type,
      replicate = rep_id,
      dates = use_dates
    )
  }

  run_degree_null <- function(rep_id) {
    set.seed(config$seed + 3000L + rep_id)
    iv_series <- degree_preserving_tfi_null_series(
      W_list = family_specs[["iv_spillover"]]$network_obj$W_list[use_idx],
      lambda_grid = family_specs[["iv_spillover"]]$lambda_grid,
      config = config,
      max_path_dim = 1L
    )
    flow_series <- degree_preserving_tfi_null_series(
      W_list = family_specs[["flow_pressure"]]$network_obj$W_list[use_idx],
      lambda_grid = family_specs[["flow_pressure"]]$lambda_grid,
      config = config,
      max_path_dim = 1L
    )
    beta2_null_values <- NULL
    if (has_beta2_ref && length(iv_beta2_idx) && length(flow_beta2_idx)) {
      iv_beta2_eval <- degree_preserving_tfi_null_series(
        W_list = family_specs[["iv_spillover"]]$network_obj$W_list[iv_beta2_idx],
        lambda_grid = family_specs[["iv_spillover"]]$lambda_grid,
        config = config,
        max_path_dim = 2L
      )
      flow_beta2_eval <- degree_preserving_tfi_null_series(
        W_list = family_specs[["flow_pressure"]]$network_obj$W_list[flow_beta2_idx],
        lambda_grid = family_specs[["flow_pressure"]]$lambda_grid,
        config = config,
        max_path_dim = 2L
      )
      beta2_null_values <- list(
        iv_beta2_tfi = iv_beta2_eval[match(beta2_ref$iv_peak_idx, iv_beta2_idx), beta2_tfi],
        flow_beta2_tfi = flow_beta2_eval[match(beta2_ref$flow_peak_idx, flow_beta2_idx), beta2_tfi],
        joint_beta2_score = compute_joint_index_with_reference(
          iv_value = iv_beta2_eval[match(beta2_ref$joint_peak_idx_iv, iv_beta2_idx), beta2_tfi],
          flow_value = flow_beta2_eval[match(beta2_ref$joint_peak_idx_flow, flow_beta2_idx), beta2_tfi],
          iv_center = beta2_ref$iv_center,
          iv_scale = beta2_ref$iv_scale,
          flow_center = beta2_ref$flow_center,
          flow_scale = beta2_ref$flow_scale
        )
      )
    }
    collect_peak_statistics(
      iv_series,
      flow_series,
      beta2_null_values = beta2_null_values,
      beta2_ref = beta2_ref,
      null_type = "degree_preserving_graph",
      replicate = rep_id,
      dates = use_dates
    )
  }

  checkpoint_path <- function(null_type) {
    file.path(
      config$output_dir,
      sprintf("null_suite_raw_%s_B%d_stride%d.csv", null_type, as.integer(reps), as.integer(window_stride))
    )
  }

  compute_null_with_checkpoint <- function(null_type, rep_fun) {
    path <- checkpoint_path(null_type)
    completed <- data.table::data.table()
    if (file.exists(path)) {
      completed <- data.table::fread(path)
      if ("replicate" %in% names(completed) && data.table::uniqueN(completed$replicate) >= reps) {
        message("Using existing null checkpoint: ", path)
        return(completed)
      }
      if ("replicate" %in% names(completed)) {
        message(
          "Resuming incomplete null checkpoint: ", path,
          " (", data.table::uniqueN(completed$replicate), "/", reps, " replicates)"
        )
      } else {
        message("Ignoring malformed null checkpoint: ", path)
        completed <- data.table::data.table()
      }
    }

    completed_reps <- if (nrow(completed) && "replicate" %in% names(completed)) {
      sort(unique(completed$replicate))
    } else {
      integer()
    }
    missing_reps <- setdiff(seq_len(reps), completed_reps)
    # Use several tasks per worker so slow null replicates do not leave the
    # remaining cores idle while still checkpointing often enough to resume.
    batch_size <- max(1L, min(as.integer(workers) * 2L, length(missing_reps)))
    batches <- split(missing_reps, ceiling(seq_along(missing_reps) / batch_size))

    for (batch in batches) {
      batch_res <- if (workers > 1L && length(batch) > 1L) {
        parallel::mclapply(batch, rep_fun, mc.cores = min(workers, length(batch)), mc.preschedule = FALSE)
      } else {
        lapply(batch, rep_fun)
      }
      batch_dt <- data.table::rbindlist(batch_res, use.names = TRUE, fill = TRUE)
      completed <- data.table::rbindlist(list(completed, batch_dt), use.names = TRUE, fill = TRUE)
      data.table::setorder(completed, replicate, statistic)
      tmp_path <- paste0(path, ".tmp")
      data.table::fwrite(completed, tmp_path)
      file.rename(tmp_path, path)
      message(
        "Checkpointed ", null_type, ": ",
        data.table::uniqueN(completed$replicate), "/", reps, " replicates"
      )
    }

    completed
  }

  block_dt <- compute_null_with_checkpoint(
    "block_shuffle",
    function(rep_id) run_block_or_label_null(rep_id, "block_shuffle")
  )
  label_dt <- compute_null_with_checkpoint(
    "bucket_label_randomization",
    function(rep_id) run_block_or_label_null(rep_id, "bucket_label_randomization")
  )
  degree_dt <- compute_null_with_checkpoint(
    "degree_preserving_graph",
    run_degree_null
  )
  null_dt <- data.table::rbindlist(list(block_dt, label_dt, degree_dt), use.names = TRUE, fill = TRUE)

  summary_dt <- null_dt[, .(
    null_mean_peak = mean(null_peak, na.rm = TRUE),
    null_q95_peak = stats::quantile(null_peak, 0.95, na.rm = TRUE),
    null_sd_peak = stats::sd(null_peak, na.rm = TRUE)
  ), by = .(null_type, statistic)]
  summary_dt <- merge(summary_dt, observed_obj$observed, by = "statistic", all.x = TRUE, sort = FALSE)
  summary_dt[, p_value_peak := (1 + vapply(seq_len(.N), function(i) {
    comp <- null_dt[null_type == summary_dt$null_type[i] & statistic == summary_dt$statistic[i], null_peak]
    sum(comp >= summary_dt$observed_peak[i], na.rm = TRUE)
  }, numeric(1L))) / (reps + 1)]

  list(raw = null_dt, summary = summary_dt, observed = observed_obj$observed)
}

plot_benchmark_rankings <- function(eval_dt, config) {
  asset_label <- if (!is.null(config$underlier) && nzchar(config$underlier)) toupper(config$underlier) else "BTC"
  selected_metrics <- c(
    "iv_tfi",
    "flow_tfi",
    "joint_score",
    "dy_total_connectedness",
    "mean_abs_corr",
    "mst_mean_abs_corr",
    "backbone_density",
    "forman_backbone_curvature"
  )
  metric_labels <- c(
    iv_tfi = "IV-TFI (GLMY)",
    flow_tfi = "Flow-TFI (GLMY)",
    joint_score = "Joint topology score (GLMY)",
    dy_total_connectedness = "DY connectedness",
    mean_abs_corr = "Mean abs. corr.",
    mst_mean_abs_corr = "MST mean abs. corr.",
    backbone_density = "Corr-backbone density",
    forman_backbone_curvature = "Forman curvature"
  )
  dt <- data.table::melt(
    eval_dt[metric %in% selected_metrics, .(metric, auc_severe_drawdown, auc_high_rv14)],
    id.vars = "metric",
    variable.name = "target",
    value.name = "score"
  )
  dt <- dt[is.finite(score)]
  dt[, metric_label := metric_labels[metric]]
  dt[, metric_label := factor(metric_label, levels = rev(unname(metric_labels[selected_metrics])))]
  dt[, target := factor(target, levels = c("auc_severe_drawdown", "auc_high_rv14"), labels = c("AUC: severe future drawdown", "AUC: high future volatility"))]
  p <- ggplot2::ggplot(dt, ggplot2::aes(x = score, y = metric_label, fill = target)) +
    ggplot2::geom_col(position = "dodge", width = 0.72) +
    ggplot2::geom_vline(xintercept = 0.5, linetype = "dashed", color = "grey55", linewidth = 0.35) +
    ggplot2::scale_fill_manual(values = c(market_palette[["navy"]], market_palette[["teal"]])) +
    ggplot2::coord_cartesian(xlim = c(0.2, 0.8)) +
    ggplot2::labs(
      title = sprintf("Selected Structural Benchmarks: %s", asset_label),
      subtitle = "GLMY topology versus comparable pairwise and network summaries",
      x = "AUC discrimination score",
      y = NULL,
      fill = NULL
    ) +
    theme_market(16) +
    ggplot2::theme(
      legend.position = "bottom",
      axis.text.y = ggplot2::element_text(size = 15),
      axis.text.x = ggplot2::element_text(size = 15),
      plot.title = ggplot2::element_text(size = 17, face = "plain"),
      plot.subtitle = ggplot2::element_text(size = 14)
    )
  ggplot2::ggsave(file.path(config$figure_dir, "Fig7_benchmark_dominance.png"), p, width = 10.6, height = 4.0, dpi = 360, bg = "white")
  ggplot2::ggsave(file.path(config$figure_dir, "Fig7_benchmark_dominance.pdf"), p, width = 10.6, height = 4.0, bg = "white")
}

plot_null_suite <- function(null_dt, summary_dt, config) {
  statistic_levels <- c("iv_tfi", "flow_tfi", "joint_score", "iv_beta2_tfi", "flow_beta2_tfi", "joint_beta2_score")
  statistic_labels <- c(
    iv_tfi = "Peak IV-TFI",
    flow_tfi = "Peak Flow-TFI",
    joint_score = "Peak joint score",
    iv_beta2_tfi = "Peak IV-beta2 TFI",
    flow_beta2_tfi = "Peak Flow-beta2 TFI",
    joint_beta2_score = "Peak joint beta2 score"
  )
  null_labels <- c(
    block_shuffle = "Block shuffles",
    bucket_label_randomization = "Bucket-label randomization",
    degree_preserving_graph = "Degree-preserving digraph null"
  )

  plot_dt <- data.table::copy(null_dt)
  plot_dt[, statistic_label := factor(statistic, levels = statistic_levels, labels = statistic_labels[statistic_levels])]
  plot_dt[, null_label := factor(null_type, levels = names(null_labels), labels = unname(null_labels))]

  summary_plot_dt <- data.table::copy(summary_dt)
  summary_plot_dt[, statistic_label := factor(statistic, levels = statistic_levels, labels = statistic_labels[statistic_levels])]
  summary_plot_dt[, null_label := factor(null_type, levels = names(null_labels), labels = unname(null_labels))]
  summary_plot_dt[, p_label := sprintf("p=%.2f", p_value_peak)]
  range_dt <- plot_dt[, .(
    facet_xmin = min(null_peak, na.rm = TRUE),
    facet_xmax = max(null_peak, na.rm = TRUE)
  ), by = null_label]
  summary_plot_dt <- merge(summary_plot_dt, range_dt, by = "null_label", all.x = TRUE, sort = FALSE)
  summary_plot_dt[, facet_span := pmax(facet_xmax - facet_xmin, 0.5)]
  summary_plot_dt[, label_x := pmax(observed_peak, null_q95_peak) + 0.14 * facet_span]

  p <- ggplot2::ggplot(plot_dt, ggplot2::aes(x = null_peak, y = statistic_label)) +
    ggplot2::geom_point(
      color = "grey45",
      alpha = 0.62,
      size = 1.7,
      position = ggplot2::position_jitter(height = 0.14, width = 0)
    ) +
    ggplot2::geom_segment(
      data = summary_plot_dt,
      ggplot2::aes(x = null_mean_peak, xend = null_q95_peak, y = statistic_label, yend = statistic_label),
      inherit.aes = FALSE,
      color = market_palette[["navy"]],
      linewidth = 3.2,
      alpha = 0.95
    ) +
    ggplot2::geom_point(
      data = summary_plot_dt,
      ggplot2::aes(x = observed_peak, y = statistic_label),
      inherit.aes = FALSE,
      color = market_palette[["brick"]],
      fill = market_palette[["brick"]],
      size = 3.8,
      shape = 21,
      stroke = 0.35
    ) +
    ggplot2::geom_text(
      data = summary_plot_dt,
      ggplot2::aes(x = label_x, y = statistic_label, label = p_label),
      inherit.aes = FALSE,
      hjust = 0,
      size = 3.6,
      color = market_palette[["slate"]]
    ) +
    ggplot2::facet_wrap(~null_label, scales = "free_x", nrow = 1) +
    ggplot2::scale_x_continuous(expand = ggplot2::expansion(mult = c(0.03, 0.34))) +
    ggplot2::labs(
      x = "Peak statistic value on the null-comparison grid",
      y = NULL
    ) +
    theme_market(16) +
    ggplot2::theme(
      legend.position = "none",
      strip.text = ggplot2::element_text(face = "plain", size = 15),
      panel.grid.minor = ggplot2::element_blank(),
      axis.text.y = ggplot2::element_text(size = 15),
      axis.text.x = ggplot2::element_text(size = 14),
      plot.margin = ggplot2::margin(10, 42, 10, 10)
    ) +
    ggplot2::coord_cartesian(clip = "off")
  ggplot2::ggsave(file.path(config$figure_dir, "Fig8_null_models.png"), p, width = 11.2, height = 7.0, dpi = 360, bg = "white")
  ggplot2::ggsave(file.path(config$figure_dir, "Fig8_null_models.pdf"), p, width = 11.2, height = 7.0, bg = "white")
}

write_benchmark_null_summary <- function(eval_dt, null_summary, config) {
  top_dd <- eval_dt[order(-auc_severe_drawdown)][1:8, .(metric, auc_severe_drawdown, top_decile_mean_future_dd)]
  top_rv <- eval_dt[order(-auc_high_rv14)][1:8, .(metric, auc_high_rv14, top_decile_mean_future_rv14)]
  null_lines <- null_summary[
    order(statistic, null_type),
    sprintf(
      "%s / %s (p=%.3f, null 95%%=%.3f, observed=%.3f, observed date=%s)",
      statistic,
      null_type,
      p_value_peak,
      null_q95_peak,
      observed_peak,
      as.character(observed_date)
    )
  ]

  lines <- c(
    "# Benchmark dominance and falsification",
    "",
    "## Benchmark dominance",
    paste0("- Strongest severe-drawdown discriminators: ", paste(sprintf("%s (AUC=%.3f)", top_dd$metric, top_dd$auc_severe_drawdown), collapse = "; ")),
    paste0("- Strongest high-volatility discriminators: ", paste(sprintf("%s (AUC=%.3f)", top_rv$metric, top_rv$auc_high_rv14), collapse = "; ")),
    "",
    "## Null designs",
    paste0("- Null peak comparisons: ", paste(null_lines, collapse = "; "))
  )
  write_lines_utf8(lines, file.path(config$output_dir, "benchmark_null_summary.md"))
}

write_benchmark_only_summary <- function(eval_dt, config) {
  top_dd <- eval_dt[order(-auc_severe_drawdown)][1:8, .(metric, auc_severe_drawdown, top_decile_mean_future_dd)]
  top_rv <- eval_dt[order(-auc_high_rv14)][1:8, .(metric, auc_high_rv14, top_decile_mean_future_rv14)]

  lines <- c(
    "# Benchmark dominance",
    "",
    paste0("- Strongest severe-drawdown discriminators: ", paste(sprintf("%s (AUC=%.3f)", top_dd$metric, top_dd$auc_severe_drawdown), collapse = "; ")),
    paste0("- Strongest high-volatility discriminators: ", paste(sprintf("%s (AUC=%.3f)", top_rv$metric, top_rv$auc_high_rv14), collapse = "; "))
  )
  write_lines_utf8(lines, file.path(config$output_dir, "benchmark_only_summary.md"))
}

run_benchmark_null_evidence <- function(config, workers = 4L, null_reps = 20L, null_window_stride = 3L, run_null = TRUE) {
  asset_label <- if (!is.null(config$underlier) && nzchar(config$underlier)) tolower(config$underlier) else "btc"
  bundle <- readRDS(config$analysis_bundle_path)
  if (has_end_date(config)) {
    bundle <- trim_bundle_to_end_date(bundle, config$end_date)
  }
  metrics_dt <- compute_benchmark_metrics(bundle, config, workers = workers)
  eval_dt <- evaluate_benchmarks(metrics_dt)

  data.table::fwrite(metrics_dt, file.path(config$output_dir, "benchmark_metrics.csv"))
  data.table::fwrite(metrics_dt, file.path(config$output_dir, sprintf("benchmark_metrics_%s.csv", asset_label)))
  if (identical(asset_label, "btc")) {
    data.table::fwrite(metrics_dt, file.path(config$output_dir, "benchmark_metrics_btc.csv"))
  }
  data.table::fwrite(eval_dt, file.path(config$output_dir, "benchmark_dominance_table.csv"))
  plot_benchmark_rankings(eval_dt, config)
  write_benchmark_only_summary(eval_dt, config)

  if (!isTRUE(run_null)) {
    return(invisible(list(metrics = metrics_dt, evaluation = eval_dt, nulls = NULL)))
  }

  null_obj <- compute_null_suite(bundle, config, reps = null_reps, window_stride = null_window_stride, workers = workers)
  data.table::fwrite(null_obj$raw, file.path(config$output_dir, "null_suite_raw.csv"))
  data.table::fwrite(null_obj$summary, file.path(config$output_dir, "null_suite_summary.csv"))
  plot_null_suite(null_obj$raw, null_obj$summary, config)
  write_benchmark_null_summary(eval_dt, null_obj$summary, config)

  invisible(list(metrics = metrics_dt, evaluation = eval_dt, nulls = null_obj))
}
