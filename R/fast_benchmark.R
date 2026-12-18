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
        A_null <- directed_switch(A)
        beta_vals[kk, ] <- betti_from_adjacency(A_null, max_path_dim, ph)
      }
    }
    beta1_tfi[ii] <- sum(beta_vals[, "beta1"] * strong_w)
    if (max_path_dim >= 2L && "beta2" %in% colnames(beta_vals)) {
      beta2_tfi[ii] <- sum(beta_vals[, "beta2"] * strong_w)
    }
  }
  data.table::data.table(beta1_tfi = beta1_tfi, beta2_tfi = beta2_tfi)
}
