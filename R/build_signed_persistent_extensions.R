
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
  stop("Could not resolve analysis root for build_signed_persistent_extensions.R")
}

.analysis_root_sp <- resolve_local_analysis_root()
source(file.path(.analysis_root_sp, "R", "common.R"))
source(file.path(.analysis_root_sp, "R", "build_topology_monitoring.R"))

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

mask_weights_by_sign <- function(W, S, mode = c("positive", "negative")) {
  mode <- match.arg(mode)
  out <- W
  if (identical(mode, "positive")) {
    out[S <= 0] <- 0
  } else {
    out[S >= 0] <- 0
  }
  diag(out) <- 0
  out
}

cycle_sign_stats <- function(W, S, lambda) {
  W <- as.matrix(W)
  S <- as.matrix(S)
  A <- (W >= lambda)
  diag(A) <- FALSE
  n <- nrow(A)

  total_count <- 0
  positive_count <- 0
  negative_count <- 0
  mixed_count <- 0
  total_weight <- 0
  positive_weight <- 0
  negative_weight <- 0
  mixed_weight <- 0

  for (i in seq_len(n)) {
    for (j in seq_len(n)) {
      if (j == i) next
      for (k in seq_len(n)) {
        if (k == i || k == j) next
        if (!(i < j && i < k)) next
        if (!A[i, j] || !A[j, k] || !A[k, i]) next

        signs <- c(S[i, j], S[j, k], S[k, i])
        weights <- c(W[i, j], W[j, k], W[k, i])
        cycle_weight <- exp(mean(log(pmax(weights, 1e-12))))

        total_count <- total_count + 1L
        total_weight <- total_weight + cycle_weight

        if (all(signs > 0)) {
          positive_count <- positive_count + 1L
          positive_weight <- positive_weight + cycle_weight
        } else if (all(signs < 0)) {
          negative_count <- negative_count + 1L
          negative_weight <- negative_weight + cycle_weight
        } else if (all(signs != 0)) {
          mixed_count <- mixed_count + 1L
          mixed_weight <- mixed_weight + cycle_weight
        }
      }
    }
  }

  c(
    total_cycle_count = total_count,
    positive_cycle_count = positive_count,
    negative_cycle_count = negative_count,
    mixed_cycle_count = mixed_count,
    total_cycle_weight = total_weight,
    positive_cycle_weight = positive_weight,
    negative_cycle_weight = negative_weight,
    mixed_cycle_weight = mixed_weight
  )
}

longest_run <- function(x) {
  x <- as.logical(x)
  if (!length(x) || !any(x)) return(0L)
  r <- rle(x)
  as.integer(max(r$lengths[r$values], 0L))
}

node_expiry_module <- function(node_names) {
  expiry_bucket <- sub("\\|.*$", "", node_names)
  data.table::fcase(
    expiry_bucket %in% c("0-7d", "7-30d"), "short_expiry",
    expiry_bucket %in% c("30-90d"), "mid_expiry",
    default = "long_expiry"
  )
}

module_index_map <- function(node_names) {
  module_labels <- node_expiry_module(node_names)
  split(seq_along(node_names), module_labels)
}

compute_edge_regime_summary <- function(network_obj, strong_lambda, lookback, min_prop) {
  W_list <- network_obj$W_list
  S_list <- network_obj$sign_list
  node_names <- rownames(W_list[[1L]])
  n_windows <- length(W_list)
  n_nodes <- length(node_names)

  rows <- vector("list", n_nodes * n_nodes)
  idx <- 1L

  for (i in seq_len(n_nodes)) {
    for (j in seq_len(n_nodes)) {
      if (i == j) next
      weights <- vapply(W_list, function(W) W[i, j], numeric(1L))
      signs <- vapply(S_list, function(S) S[i, j], numeric(1L))
      present <- weights >= strong_lambda
      positive <- present & signs > 0
      negative <- present & signs < 0

      sign_flip_rate <- {
        idx_present <- which(present & signs != 0)
        if (length(idx_present) <= 1L) {
          0
        } else {
          mean(signs[idx_present[-1L]] != signs[idx_present[-length(idx_present)]])
        }
      }

      window_end <- seq_len(n_windows)
      persistent_presence_windows <- 0L
      persistent_positive_windows <- 0L
      persistent_negative_windows <- 0L
      persistent_absent_windows <- 0L
      reorganizing_windows <- 0L

      for (t in window_end) {
        recent_idx <- max(1L, t - lookback + 1L):t
        pp <- mean(present[recent_idx])
        posp <- mean(positive[recent_idx])
        negp <- mean(negative[recent_idx])
        if (pp >= min_prop) persistent_presence_windows <- persistent_presence_windows + 1L
        if (posp >= min_prop) persistent_positive_windows <- persistent_positive_windows + 1L
        if (negp >= min_prop) persistent_negative_windows <- persistent_negative_windows + 1L
        if (pp <= (1 - min_prop)) persistent_absent_windows <- persistent_absent_windows + 1L
        if (posp > 0.25 && negp > 0.25) reorganizing_windows <- reorganizing_windows + 1L
      }

      presence_rate <- mean(present)
      positive_rate <- mean(positive)
      negative_rate <- mean(negative)
      balanced_sign_index <- if (presence_rate > 0) 1 - abs(positive_rate - negative_rate) / presence_rate else 0

      rows[[idx]] <- data.table::data.table(
        family = network_obj$family,
        from_node = node_names[i],
        to_node = node_names[j],
        edge = paste0(node_names[i], " -> ", node_names[j]),
        presence_rate = presence_rate,
        positive_rate = positive_rate,
        negative_rate = negative_rate,
        mean_weight_when_present = if (any(present)) mean(weights[present]) else 0,
        longest_presence_run = longest_run(present),
        longest_positive_run = longest_run(positive),
        longest_negative_run = longest_run(negative),
        sign_flip_rate = sign_flip_rate,
        balanced_sign_index = balanced_sign_index,
        persistent_presence_share = persistent_presence_windows / n_windows,
        persistent_positive_share = persistent_positive_windows / n_windows,
        persistent_negative_share = persistent_negative_windows / n_windows,
        persistent_absent_share = persistent_absent_windows / n_windows,
        reorganizing_share = reorganizing_windows / n_windows,
        persistence_score = presence_rate * longest_run(present) / max(1, n_windows),
        reorganization_score = presence_rate * sign_flip_rate * balanced_sign_index
      )
      idx <- idx + 1L
    }
  }

  edge_summary <- data.table::rbindlist(rows, use.names = TRUE, fill = TRUE)
  edge_summary[is.na(edge_summary)] <- 0
  edge_summary[order(-persistence_score, -presence_rate, -mean_weight_when_present)]
}

compute_signed_persistent_family <- function(bundle, family, config, lookback = 6L, min_prop = 0.60, workers = 1L) {
  network_obj <- bundle$network_map[[family]]
  topology_obj <- bundle$topology_map[[family]]
  lambda_grid_full <- topology_obj$lambda_grid
  strong_idx_full <- which(lambda_grid_full >= stats::quantile(lambda_grid_full, 0.70, na.rm = TRUE))
  lambda_grid <- lambda_grid_full[strong_idx_full]
  W_list <- network_obj$W_list
  S_list <- network_obj$sign_list
  n_windows <- length(W_list)
  strong_idx <- seq_along(lambda_grid)
  strong_w <- trapz_weights(lambda_grid)
  ext_dim <- max(2L, as.integer(config$max_path_dim))
  module_map <- module_index_map(rownames(W_list[[1L]]))
  module_names <- names(module_map)

  # Use finer chunks so long windows do not leave one worker straggling at the end.
  chunk_size <- max(8L, ceiling(n_windows / max(1L, workers * 10L)))
  window_chunks <- split(seq_len(n_windows), ceiling(seq_len(n_windows) / chunk_size))

  chunk_fun <- function(idx_chunk) {
    source(config$pathhomology_path, local = FALSE)
    ph <- PathHomology()
    lapply(idx_chunk, function(ii) {
      W <- W_list[[ii]]
      S <- S_list[[ii]]

      full_betti <- betti_from_weightmat(W, lambda_grid, max_path_dim = ext_dim, ph = ph)
      pos_betti <- betti_from_weightmat(mask_weights_by_sign(W, S, "positive"), lambda_grid, max_path_dim = ext_dim, ph = ph)
      neg_betti <- betti_from_weightmat(mask_weights_by_sign(W, S, "negative"), lambda_grid, max_path_dim = ext_dim, ph = ph)

      mixed_stats <- matrix(0, nrow = length(lambda_grid), ncol = 8L)
      colnames(mixed_stats) <- c(
        "total_cycle_count", "positive_cycle_count", "negative_cycle_count", "mixed_cycle_count",
        "total_cycle_weight", "positive_cycle_weight", "negative_cycle_weight", "mixed_cycle_weight"
      )
      persistent_betti <- matrix(0, nrow = length(lambda_grid), ncol = ext_dim + 1L)
      colnames(persistent_betti) <- paste0("beta", 0:ext_dim)
      persistent_edge_count <- numeric(length(lambda_grid))
      module_beta2 <- matrix(0, nrow = length(lambda_grid), ncol = length(module_names))
      colnames(module_beta2) <- module_names

      recent_idx <- max(1L, ii - lookback + 1L):ii

      for (kk in seq_along(lambda_grid)) {
        lam <- lambda_grid[kk]
        mixed_stats[kk, ] <- cycle_sign_stats(W, S, lam)

        persistent_presence <- Reduce(
          `+`,
          lapply(recent_idx, function(tt) {
            A <- W_list[[tt]] >= lam
            diag(A) <- FALSE
            A
          })
        ) / length(recent_idx)
        persistent_adj <- persistent_presence >= min_prop
        diag(persistent_adj) <- FALSE
        persistent_edge_count[kk] <- sum(persistent_adj)
        persistent_betti[kk, ] <- betti_from_adjacency(persistent_adj, max_path_dim = ext_dim, ph = ph)

        for (mm in seq_along(module_names)) {
          idx_mod <- module_map[[mm]]
          if (length(idx_mod) <= 2L) {
            module_beta2[kk, mm] <- 0
          } else {
            mod_adj <- (W[idx_mod, idx_mod, drop = FALSE] >= lam)
            diag(mod_adj) <- FALSE
            module_beta2[kk, mm] <- betti_from_adjacency(mod_adj, max_path_dim = ext_dim, ph = ph)[["beta2"]]
          }
        }
      }

      list(
        full_betti = full_betti,
        pos_betti = pos_betti,
        neg_betti = neg_betti,
        mixed_stats = mixed_stats,
        persistent_betti = persistent_betti,
        persistent_edge_count = persistent_edge_count,
        module_beta2 = module_beta2
      )
    })
  }

  append_line_utf8(
    sprintf("[%s] Extension setup (%s): %d windows, %d chunks, chunk_size=%d, workers=%d",
            format(Sys.time(), "%Y-%m-%d %H:%M:%S"), family, n_windows, length(window_chunks), chunk_size, workers),
    config$status_log
  )

  chunk_results <- if (workers > 1L && length(window_chunks) > 1L) {
    parallel::mclapply(
      window_chunks,
      chunk_fun,
      mc.cores = min(workers, length(window_chunks)),
      mc.preschedule = FALSE
    )
  } else {
    lapply(window_chunks, chunk_fun)
  }

  results <- vector("list", n_windows)
  cursor <- 1L
  for (chunk_id in seq_along(chunk_results)) {
    for (obj in chunk_results[[chunk_id]]) {
      results[[cursor]] <- obj
      cursor <- cursor + 1L
    }
    append_line_utf8(
      sprintf("[%s] Extension progress (%s): processed %d/%d windows",
              format(Sys.time(), "%Y-%m-%d %H:%M:%S"), family, min(cursor - 1L, n_windows), n_windows),
      config$status_log
    )
  }

  full_beta0 <- do.call(rbind, lapply(results, function(x) x$full_betti[, "beta0"]))
  full_beta1 <- do.call(rbind, lapply(results, function(x) x$full_betti[, "beta1"]))
  full_beta2 <- do.call(rbind, lapply(results, function(x) x$full_betti[, "beta2"]))
  pos_beta1 <- do.call(rbind, lapply(results, function(x) x$pos_betti[, "beta1"]))
  pos_beta0 <- do.call(rbind, lapply(results, function(x) x$pos_betti[, "beta0"]))
  pos_beta2 <- do.call(rbind, lapply(results, function(x) x$pos_betti[, "beta2"]))
  neg_beta1 <- do.call(rbind, lapply(results, function(x) x$neg_betti[, "beta1"]))
  neg_beta0 <- do.call(rbind, lapply(results, function(x) x$neg_betti[, "beta0"]))
  neg_beta2 <- do.call(rbind, lapply(results, function(x) x$neg_betti[, "beta2"]))
  persistent_beta1 <- do.call(rbind, lapply(results, function(x) x$persistent_betti[, "beta1"]))
  persistent_beta0 <- do.call(rbind, lapply(results, function(x) x$persistent_betti[, "beta0"]))
  persistent_beta2 <- do.call(rbind, lapply(results, function(x) x$persistent_betti[, "beta2"]))
  persistent_edge_count <- do.call(rbind, lapply(results, function(x) x$persistent_edge_count))
  module_beta2_map <- setNames(vector("list", length(module_names)), module_names)
  for (mm in module_names) {
    module_beta2_map[[mm]] <- do.call(rbind, lapply(results, function(x) x$module_beta2[, mm]))
  }
  get_mixed_mat <- function(name) {
    do.call(rbind, lapply(results, function(x) x$mixed_stats[, name]))
  }

  mixed_cycle_count <- get_mixed_mat("mixed_cycle_count")
  mixed_cycle_weight <- get_mixed_mat("mixed_cycle_weight")
  positive_cycle_count <- get_mixed_mat("positive_cycle_count")
  negative_cycle_count <- get_mixed_mat("negative_cycle_count")

  summary_dt <- data.table::data.table(
    date = network_obj$network_dates,
    family = family,
    full_beta1_tfi = as.numeric(full_beta1[, strong_idx, drop = FALSE] %*% strong_w),
    full_beta1_peak = apply(full_beta1, 1, max, na.rm = TRUE),
    full_beta1_auc = as.numeric(full_beta1 %*% trapz_weights(lambda_grid)),
    full_beta2_tfi = as.numeric(full_beta2[, strong_idx, drop = FALSE] %*% strong_w),
    full_beta2_peak = apply(full_beta2, 1, max, na.rm = TRUE),
    full_beta2_auc = as.numeric(full_beta2 %*% trapz_weights(lambda_grid)),
    positive_tfi = as.numeric(pos_beta1[, strong_idx, drop = FALSE] %*% strong_w),
    positive_beta1_peak = apply(pos_beta1, 1, max, na.rm = TRUE),
    positive_beta1_auc_strong = as.numeric(pos_beta1 %*% trapz_weights(lambda_grid)),
    positive_beta2_tfi = as.numeric(pos_beta2[, strong_idx, drop = FALSE] %*% strong_w),
    positive_beta2_peak = apply(pos_beta2, 1, max, na.rm = TRUE),
    positive_beta2_auc = as.numeric(pos_beta2 %*% trapz_weights(lambda_grid)),
    negative_tfi = as.numeric(neg_beta1[, strong_idx, drop = FALSE] %*% strong_w),
    negative_beta1_peak = apply(neg_beta1, 1, max, na.rm = TRUE),
    negative_beta1_auc_strong = as.numeric(neg_beta1 %*% trapz_weights(lambda_grid)),
    negative_beta2_tfi = as.numeric(neg_beta2[, strong_idx, drop = FALSE] %*% strong_w),
    negative_beta2_peak = apply(neg_beta2, 1, max, na.rm = TRUE),
    negative_beta2_auc = as.numeric(neg_beta2 %*% trapz_weights(lambda_grid)),
    mixed_cycle_tfi = as.numeric(mixed_cycle_count[, strong_idx, drop = FALSE] %*% strong_w),
    mixed_cycle_peak = apply(mixed_cycle_count, 1, max, na.rm = TRUE),
    mixed_cycle_weight_tfi = as.numeric(mixed_cycle_weight[, strong_idx, drop = FALSE] %*% strong_w),
    mixed_cycle_weight_peak = apply(mixed_cycle_weight, 1, max, na.rm = TRUE),
    persistent_tfi = as.numeric(persistent_beta1[, strong_idx, drop = FALSE] %*% strong_w),
    persistent_beta1_peak = apply(persistent_beta1, 1, max, na.rm = TRUE),
    persistent_beta1_auc_strong = as.numeric(persistent_beta1 %*% trapz_weights(lambda_grid)),
    persistent_beta2_tfi = as.numeric(persistent_beta2[, strong_idx, drop = FALSE] %*% strong_w),
    persistent_beta2_peak = apply(persistent_beta2, 1, max, na.rm = TRUE),
    persistent_beta2_auc = as.numeric(persistent_beta2 %*% trapz_weights(lambda_grid)),
    persistent_edge_count_strong = rowMeans(persistent_edge_count[, strong_idx, drop = FALSE], na.rm = TRUE)
  )
  for (mm in module_names) {
    summary_dt[, (paste0(mm, "_beta2_tfi")) := as.numeric(module_beta2_map[[mm]][, strong_idx, drop = FALSE] %*% strong_w)]
    summary_dt[, (paste0(mm, "_beta2_peak")) := apply(module_beta2_map[[mm]], 1, max, na.rm = TRUE)]
  }

  strong_lambda <- as.numeric(stats::quantile(lambda_grid, 0.70, na.rm = TRUE))
  edge_summary <- compute_edge_regime_summary(network_obj, strong_lambda = strong_lambda, lookback = lookback, min_prop = min_prop)

  long_dt <- data.table::data.table(
    date = rep(network_obj$network_dates, each = length(lambda_grid)),
    family = family,
    lambda = rep(lambda_grid, times = n_windows),
    full_beta0 = as.vector(t(full_beta0)),
    full_beta1 = as.vector(t(full_beta1)),
    full_beta2 = as.vector(t(full_beta2)),
    positive_beta0 = as.vector(t(pos_beta0)),
    positive_beta1 = as.vector(t(pos_beta1)),
    positive_beta2 = as.vector(t(pos_beta2)),
    negative_beta0 = as.vector(t(neg_beta0)),
    negative_beta1 = as.vector(t(neg_beta1)),
    negative_beta2 = as.vector(t(neg_beta2)),
    mixed_cycle_count = as.vector(t(mixed_cycle_count)),
    positive_cycle_count = as.vector(t(positive_cycle_count)),
    negative_cycle_count = as.vector(t(negative_cycle_count)),
    mixed_cycle_weight = as.vector(t(mixed_cycle_weight)),
    persistent_beta0 = as.vector(t(persistent_beta0)),
    persistent_beta1 = as.vector(t(persistent_beta1)),
    persistent_beta2 = as.vector(t(persistent_beta2)),
    persistent_edge_count = as.vector(t(persistent_edge_count))
  )
  for (mm in module_names) {
    long_dt[, (paste0(mm, "_beta2")) := as.vector(t(module_beta2_map[[mm]]))]
  }

  list(
    family = family,
    lambda_grid = lambda_grid,
    summary = summary_dt,
    long = long_dt,
    edge_summary = edge_summary,
    strong_lambda = strong_lambda,
    lookback = lookback,
    min_prop = min_prop,
    module_names = module_names
  )
}

compute_signed_persistent_family_summary_only <- function(bundle, family, config, lookback = 6L, min_prop = 0.60, workers = 1L) {
  network_obj <- bundle$network_map[[family]]
  topology_obj <- bundle$topology_map[[family]]
  lambda_grid_full <- topology_obj$lambda_grid
  strong_idx_full <- which(lambda_grid_full >= stats::quantile(lambda_grid_full, 0.70, na.rm = TRUE))
  lambda_grid <- lambda_grid_full[strong_idx_full]
  W_list <- network_obj$W_list
  S_list <- network_obj$sign_list
  n_windows <- length(W_list)
  strong_idx <- seq_along(lambda_grid)
  strong_w <- trapz_weights(lambda_grid)

  chunk_size <- max(8L, ceiling(n_windows / max(1L, workers * 10L)))
  window_chunks <- split(seq_len(n_windows), ceiling(seq_len(n_windows) / chunk_size))

  chunk_fun <- function(idx_chunk) {
    source(config$pathhomology_path, local = FALSE)
    ph <- PathHomology()
    lapply(idx_chunk, function(ii) {
      W <- W_list[[ii]]
      S <- S_list[[ii]]
      pos_betti <- betti_from_weightmat(mask_weights_by_sign(W, S, "positive"), lambda_grid, max_path_dim = 1L, ph = ph)
      neg_betti <- betti_from_weightmat(mask_weights_by_sign(W, S, "negative"), lambda_grid, max_path_dim = 1L, ph = ph)

      mixed_stats <- matrix(0, nrow = length(lambda_grid), ncol = 8L)
      colnames(mixed_stats) <- c(
        "total_cycle_count", "positive_cycle_count", "negative_cycle_count", "mixed_cycle_count",
        "total_cycle_weight", "positive_cycle_weight", "negative_cycle_weight", "mixed_cycle_weight"
      )
      persistent_betti <- matrix(0, nrow = length(lambda_grid), ncol = 2L)
      colnames(persistent_betti) <- c("beta0", "beta1")
      persistent_edge_count <- numeric(length(lambda_grid))
      recent_idx <- max(1L, ii - lookback + 1L):ii

      for (kk in seq_along(lambda_grid)) {
        lam <- lambda_grid[kk]
        mixed_stats[kk, ] <- cycle_sign_stats(W, S, lam)

        persistent_presence <- Reduce(
          `+`,
          lapply(recent_idx, function(tt) {
            A <- W_list[[tt]] >= lam
            diag(A) <- FALSE
            A
          })
        ) / length(recent_idx)
        persistent_adj <- persistent_presence >= min_prop
        diag(persistent_adj) <- FALSE
        persistent_edge_count[kk] <- sum(persistent_adj)
        persistent_betti[kk, ] <- betti_from_adjacency(persistent_adj, max_path_dim = 1L, ph = ph)[c("beta0", "beta1")]
      }

      list(
        pos_betti = pos_betti,
        neg_betti = neg_betti,
        mixed_stats = mixed_stats,
        persistent_betti = persistent_betti,
        persistent_edge_count = persistent_edge_count
      )
    })
  }

  append_line_utf8(
    sprintf("[%s] Extension setup (%s, summary-only): %d windows, %d chunks, chunk_size=%d, workers=%d",
            format(Sys.time(), "%Y-%m-%d %H:%M:%S"), family, n_windows, length(window_chunks), chunk_size, workers),
    config$status_log
  )

  chunk_results <- if (workers > 1L && length(window_chunks) > 1L) {
    parallel::mclapply(
      window_chunks,
      chunk_fun,
      mc.cores = min(workers, length(window_chunks)),
      mc.preschedule = FALSE
    )
  } else {
    lapply(window_chunks, chunk_fun)
  }

  results <- vector("list", n_windows)
  cursor <- 1L
  for (chunk_id in seq_along(chunk_results)) {
    for (obj in chunk_results[[chunk_id]]) {
      results[[cursor]] <- obj
      cursor <- cursor + 1L
    }
    append_line_utf8(
      sprintf("[%s] Extension progress (%s, summary-only): processed %d/%d windows",
              format(Sys.time(), "%Y-%m-%d %H:%M:%S"), family, min(cursor - 1L, n_windows), n_windows),
      config$status_log
    )
  }

  pos_beta1 <- do.call(rbind, lapply(results, function(x) x$pos_betti[, "beta1"]))
  neg_beta1 <- do.call(rbind, lapply(results, function(x) x$neg_betti[, "beta1"]))
  persistent_beta1 <- do.call(rbind, lapply(results, function(x) x$persistent_betti[, "beta1"]))
  persistent_edge_count <- do.call(rbind, lapply(results, function(x) x$persistent_edge_count))
  get_mixed_mat <- function(name) {
    do.call(rbind, lapply(results, function(x) x$mixed_stats[, name]))
  }
  mixed_cycle_count <- get_mixed_mat("mixed_cycle_count")
  mixed_cycle_weight <- get_mixed_mat("mixed_cycle_weight")

  summary_dt <- data.table::data.table(
    date = network_obj$network_dates,
    family = family,
    positive_tfi = as.numeric(pos_beta1[, strong_idx, drop = FALSE] %*% strong_w),
    positive_beta1_peak = apply(pos_beta1, 1, max, na.rm = TRUE),
    negative_tfi = as.numeric(neg_beta1[, strong_idx, drop = FALSE] %*% strong_w),
    negative_beta1_peak = apply(neg_beta1, 1, max, na.rm = TRUE),
    mixed_cycle_tfi = as.numeric(mixed_cycle_count[, strong_idx, drop = FALSE] %*% strong_w),
    mixed_cycle_peak = apply(mixed_cycle_count, 1, max, na.rm = TRUE),
    mixed_cycle_weight_tfi = as.numeric(mixed_cycle_weight[, strong_idx, drop = FALSE] %*% strong_w),
    mixed_cycle_weight_peak = apply(mixed_cycle_weight, 1, max, na.rm = TRUE),
    persistent_tfi = as.numeric(persistent_beta1[, strong_idx, drop = FALSE] %*% strong_w),
    persistent_beta1_peak = apply(persistent_beta1, 1, max, na.rm = TRUE),
    persistent_edge_count_strong = rowMeans(persistent_edge_count[, strong_idx, drop = FALSE], na.rm = TRUE)
  )

  long_dt <- data.table::data.table(
    date = rep(network_obj$network_dates, each = length(lambda_grid)),
    family = family,
    lambda = rep(lambda_grid, times = n_windows),
    positive_beta1 = as.vector(t(pos_beta1)),
    negative_beta1 = as.vector(t(neg_beta1)),
    mixed_cycle_count = as.vector(t(mixed_cycle_count)),
    mixed_cycle_weight = as.vector(t(mixed_cycle_weight)),
    persistent_beta1 = as.vector(t(persistent_beta1)),
    persistent_edge_count = as.vector(t(persistent_edge_count))
  )

  list(
    family = family,
    lambda_grid = lambda_grid,
    summary = summary_dt,
    long = long_dt,
    edge_summary = data.table::data.table(),
    strong_lambda = as.numeric(stats::quantile(lambda_grid, 0.70, na.rm = TRUE)),
    lookback = lookback,
    min_prop = min_prop,
    module_names = character()
  )
}

plot_signed_persistent_series <- function(summary_all, config) {
  summary_all <- data.table::copy(summary_all)
  metric_cols <- c("positive_tfi", "negative_tfi", "mixed_cycle_weight_tfi", "persistent_tfi")

  long_series <- data.table::melt(
    summary_all,
    id.vars = c("date", "family"),
    measure.vars = metric_cols,
    variable.name = "metric",
    value.name = "value"
  )
  long_series[, z_value := if (stats::sd(value, na.rm = TRUE) > 0) as.numeric((value - mean(value, na.rm = TRUE)) / stats::sd(value, na.rm = TRUE)) else 0, by = .(family, metric)]
  long_series[, metric_label := factor(metric,
    levels = metric_cols,
    labels = c("Positive-edge beta1 TFI", "Negative-edge beta1 TFI", "Mixed-sign cycle burden", "Persistent-edge beta1 TFI")
  )]

  p <- ggplot2::ggplot(long_series, ggplot2::aes(x = date, y = z_value, color = metric_label)) +
    ggplot2::geom_line(linewidth = 0.75, alpha = 0.9) +
    ggplot2::facet_wrap(~family, ncol = 1, scales = "free_x") +
    ggplot2::scale_color_manual(values = c(
      "Positive-edge beta1 TFI" = market_palette[["teal"]],
      "Negative-edge beta1 TFI" = market_palette[["rust"]],
      "Mixed-sign cycle burden" = market_palette[["gold"]],
      "Persistent-edge beta1 TFI" = market_palette[["navy"]]
    )) +
    ggplot2::labs(
      title = "Signed and Persistence-Aware GLMY Extensions",
      subtitle = "Standardized signed-edge homology, mixed-sign cycle burden, and persistent-edge topology",
      x = NULL,
      y = "Within-family standardized value",
      color = NULL
    ) +
    theme_market(16) +
    ggplot2::theme(legend.position = "bottom")

  ggplot2::ggsave(
    filename = file.path(config$figure_dir, "Fig5_signed_persistent_time_series.png"),
    plot = p, width = 10.6, height = 6.8, dpi = 360, bg = "white"
  )
  ggplot2::ggsave(
    filename = file.path(config$figure_dir, "Fig5_signed_persistent_time_series.pdf"),
    plot = p, width = 10.6, height = 6.8, bg = "white"
  )
}

plot_higher_order_series <- function(summary_all, joint_beta2_dt, config) {
  summary_all <- data.table::copy(summary_all)
  metric_cols <- c("full_beta2_tfi", "positive_beta2_tfi", "negative_beta2_tfi", "persistent_beta2_tfi")
  long_series <- data.table::melt(
    summary_all,
    id.vars = c("date", "family"),
    measure.vars = metric_cols,
    variable.name = "metric",
    value.name = "value"
  )
  long_series[, z_value := if (stats::sd(value, na.rm = TRUE) > 0) as.numeric((value - mean(value, na.rm = TRUE)) / stats::sd(value, na.rm = TRUE)) else 0, by = .(family, metric)]
  long_series[, metric_label := factor(metric,
    levels = metric_cols,
    labels = c("Full-graph beta2 TFI", "Positive-edge beta2 TFI", "Negative-edge beta2 TFI", "Persistent-edge beta2 TFI")
  )]

  p_family <- ggplot2::ggplot(long_series, ggplot2::aes(x = date, y = z_value, color = metric_label)) +
    ggplot2::geom_line(linewidth = 0.75, alpha = 0.9) +
    ggplot2::facet_wrap(~family, ncol = 1, scales = "free_x") +
    ggplot2::scale_color_manual(values = c(
      "Full-graph beta2 TFI" = market_palette[["navy"]],
      "Positive-edge beta2 TFI" = market_palette[["teal"]],
      "Negative-edge beta2 TFI" = market_palette[["rust"]],
      "Persistent-edge beta2 TFI" = market_palette[["gold"]]
    )) +
    ggplot2::labs(
      title = "Higher-Dimensional GLMY Extension",
      subtitle = "Dimension-2 topology across full, signed, and persistent graph variants",
      x = NULL,
      y = "Within-family standardized value",
      color = NULL
    ) +
    theme_market(16) +
    ggplot2::theme(legend.position = "bottom")

  p_joint <- ggplot2::ggplot(joint_beta2_dt, ggplot2::aes(x = date, y = joint_beta2_score)) +
    ggplot2::geom_line(color = market_palette[["brick"]], linewidth = 0.85) +
    ggplot2::geom_hline(
      yintercept = stats::quantile(joint_beta2_dt$joint_beta2_score, 0.90, na.rm = TRUE),
      color = market_palette[["gold"]],
      linetype = "dashed",
      linewidth = 0.5
    ) +
    ggplot2::labs(
      title = "Joint beta2 score across graph families",
      subtitle = "Sum of standardized IV and flow beta2 TFI series",
      x = NULL,
      y = "Joint beta2 score"
    ) +
    theme_market(16)

  p <- (p_family / p_joint) + patchwork::plot_layout(heights = c(3.8, 1.5))

  ggplot2::ggsave(
    filename = file.path(config$figure_dir, "Fig6_higher_order_beta2_time_series.png"),
    plot = p, width = 10.6, height = 6.8, dpi = 360, bg = "white"
  )
  ggplot2::ggsave(
    filename = file.path(config$figure_dir, "Fig6_higher_order_beta2_time_series.pdf"),
    plot = p, width = 10.6, height = 6.8, bg = "white"
  )
}

plot_edge_regime_summary <- function(edge_all, config) {
  edge_all <- data.table::copy(edge_all)
  top_persistent <- edge_all[order(-persistence_score)][, head(.SD, 8), by = family]
  top_persistent[, panel := "Most persistent edges"]
  top_reorg <- edge_all[presence_rate >= 0.10][order(-reorganization_score)][, head(.SD, 8), by = family]
  top_reorg[, panel := "Most reconfigured edges"]
  show_dt <- data.table::rbindlist(list(top_persistent, top_reorg), use.names = TRUE, fill = TRUE)
  show_dt[, score := ifelse(panel == "Most persistent edges", persistence_score, reorganization_score)]
  show_dt[, edge_factor := stats::reorder(edge, score)]

  p <- ggplot2::ggplot(
    show_dt,
    ggplot2::aes(
      x = score,
      y = edge_factor,
      fill = family
    )
  ) +
    ggplot2::geom_col(alpha = 0.9) +
    ggplot2::facet_wrap(~panel, scales = "free_y") +
    ggplot2::scale_fill_manual(values = c(
      iv_spillover = market_palette[["navy"]],
      flow_pressure = market_palette[["teal"]]
    )) +
    ggplot2::labs(
      title = "Persistent and Reconfigured Directed Edges",
      subtitle = "Edge-level summaries at the strong-threshold regime",
      x = "Score",
      y = NULL,
      fill = NULL
    ) +
    theme_market(16) +
    ggplot2::theme(legend.position = "bottom")

  ggplot2::ggsave(
    filename = file.path(config$figure_dir, "Fig6_edge_regime_summary.png"),
    plot = p, width = 12, height = 8, dpi = 300, bg = "white"
  )
  ggplot2::ggsave(
    filename = file.path(config$figure_dir, "Fig6_edge_regime_summary.pdf"),
    plot = p, width = 12, height = 8, bg = "white"
  )
}

write_signed_persistent_summary <- function(summary_all, edge_all, bundle, config, lookback, min_prop) {
  dual_topology <- data.table::as.data.table(bundle$dual_topology)
  lines <- c(
    "# Signed and persistence-aware GLMY extension",
    "",
    sprintf("- Persistent-edge graph uses a lookback of %d windows and requires an edge to appear in at least %.0f%% of recent windows.", lookback, 100 * min_prop),
    "- The signed/persistent extension is evaluated on the strong-threshold segment of the filtration grid, so the resulting beta1 summaries target the persistent backbone rather than weak background edges.",
    "- Positive-edge and negative-edge homology are now computed directly on sign-separated subgraphs.",
    "- Mixed-sign cycle burden is computed from directed 3-cycles that contain both positive and negative edges.",
    ""
  )

  for (family_name in unique(summary_all$family)) {
    dt <- summary_all[family == family_name]
    top_beta2 <- dt[order(-full_beta2_tfi)][1:5, .(date, full_beta2_tfi)]
    top_mixed <- dt[order(-mixed_cycle_weight_tfi)][1:5, .(date, mixed_cycle_weight_tfi)]
    top_persistent <- dt[order(-persistent_tfi)][1:5, .(date, persistent_tfi)]
    top_positive <- dt[order(-positive_tfi)][1:5, .(date, positive_tfi)]
    top_negative <- dt[order(-negative_tfi)][1:5, .(date, negative_tfi)]
    top_module_short <- dt[order(-short_expiry_beta2_tfi)][1:3, .(date, short_expiry_beta2_tfi)]
    top_module_mid <- dt[order(-mid_expiry_beta2_tfi)][1:3, .(date, mid_expiry_beta2_tfi)]
    top_module_long <- dt[order(-long_expiry_beta2_tfi)][1:3, .(date, long_expiry_beta2_tfi)]

    lines <- c(
      lines,
      sprintf("## %s", family_name),
      sprintf("- Top full-graph beta2 dates: %s", paste(sprintf("%s (%.3f)", top_beta2$date, top_beta2$full_beta2_tfi), collapse = "; ")),
      sprintf("- Top mixed-sign cycle-burden dates: %s", paste(sprintf("%s (%.3f)", top_mixed$date, top_mixed$mixed_cycle_weight_tfi), collapse = "; ")),
      sprintf("- Top persistent-edge topology dates: %s", paste(sprintf("%s (%.3f)", top_persistent$date, top_persistent$persistent_tfi), collapse = "; ")),
      sprintf("- Top positive-edge topology dates: %s", paste(sprintf("%s (%.3f)", top_positive$date, top_positive$positive_tfi), collapse = "; ")),
      sprintf("- Top negative-edge topology dates: %s", paste(sprintf("%s (%.3f)", top_negative$date, top_negative$negative_tfi), collapse = "; ")),
      sprintf("- Top short-expiry beta2 dates: %s", paste(sprintf("%s (%.3f)", top_module_short$date, top_module_short$short_expiry_beta2_tfi), collapse = "; ")),
      sprintf("- Top mid-expiry beta2 dates: %s", paste(sprintf("%s (%.3f)", top_module_mid$date, top_module_mid$mid_expiry_beta2_tfi), collapse = "; ")),
      sprintf("- Top long-expiry beta2 dates: %s", paste(sprintf("%s (%.3f)", top_module_long$date, top_module_long$long_expiry_beta2_tfi), collapse = "; ")),
      ""
    )
  }

  top_persistent_edges <- edge_all[order(-persistence_score)][1:10, .(family, edge, persistence_score, presence_rate, positive_rate, negative_rate)]
  top_reorg_edges <- edge_all[presence_rate >= 0.10][order(-reorganization_score)][1:10, .(family, edge, reorganization_score, sign_flip_rate, positive_rate, negative_rate)]

  lines <- c(
    lines,
    "## Edge persistence",
    paste0("- Most persistent directed edges: ", paste(sprintf("%s [%s]", top_persistent_edges$edge, top_persistent_edges$family), collapse = "; ")),
    paste0("- Most reconfigured directed edges: ", paste(sprintf("%s [%s]", top_reorg_edges$edge, top_reorg_edges$family), collapse = "; ")),
    "",
    "## Interpretation",
    "- If mixed-sign cycle burden spikes when ordinary beta1 also rises, that points to a stress regime driven by offsetting and cross-bucket pressure rather than a simple same-direction cascade.",
    "- If persistent-edge beta1 remains elevated after one-off burst dates, that suggests the market has reorganized at the level of repeated structural linkages rather than transient estimated edges.",
    "- If beta2 rises, the market is not only generating more individual directed loops. Those loops are organizing into more complex cavity-like routing structures that tie multiple maturity/moneyness regions together.",
    "- If module-level beta2 concentrates in short- or mid-expiry buckets, the higher-dimensional reorganization is being carried disproportionately by the most liquid options surface segments rather than by the long-dated tail."
  )

  write_lines_utf8(lines, file.path(config$output_dir, "signed_persistent_extension_summary.md"))
}

run_signed_persistent_extensions <- function(config, lookback = 6L, min_prop = 0.60, workers = 1L, summary_only = FALSE) {
  if (!file.exists(config$analysis_bundle_path)) {
    stop("Missing analysis bundle at ", config$analysis_bundle_path, ". Run the main analysis stage first.")
  }
  append_line_utf8(
    sprintf("[%s] Extension start: signed/persistent GLMY diagnostics", format(Sys.time(), "%Y-%m-%d %H:%M:%S")),
    config$status_log
  )

  bundle <- readRDS(config$analysis_bundle_path)
  family_keys <- intersect(names(bundle$network_map), c("iv_spillover", "flow_pressure"))
  extension_map <- setNames(vector("list", length(family_keys)), family_keys)

  for (family in family_keys) {
    extension_map[[family]] <- if (isTRUE(summary_only)) {
      compute_signed_persistent_family_summary_only(
        bundle = bundle,
        family = family,
        config = config,
        lookback = lookback,
        min_prop = min_prop,
        workers = workers
      )
    } else {
      compute_signed_persistent_family(
        bundle = bundle,
        family = family,
        config = config,
        lookback = lookback,
        min_prop = min_prop,
        workers = workers
      )
    }
    data.table::fwrite(
      extension_map[[family]]$summary,
      file.path(config$output_dir, sprintf("signed_persistent_summary_%s.csv", family))
    )
    data.table::fwrite(
      extension_map[[family]]$long,
      file.path(config$output_dir, sprintf("signed_persistent_curves_%s.csv", family))
    )
    if (!isTRUE(summary_only) && nrow(extension_map[[family]]$edge_summary)) {
      data.table::fwrite(
        extension_map[[family]]$edge_summary,
        file.path(config$output_dir, sprintf("signed_persistent_edge_summary_%s.csv", family))
      )
    }
  }

  summary_all <- data.table::rbindlist(lapply(extension_map, `[[`, "summary"), use.names = TRUE, fill = TRUE)
  edge_all <- if (isTRUE(summary_only)) data.table::data.table() else data.table::rbindlist(lapply(extension_map, `[[`, "edge_summary"), use.names = TRUE, fill = TRUE)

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

  joint_beta2 <- data.table::data.table()
  if (!isTRUE(summary_only) && "full_beta2_tfi" %in% names(summary_all)) {
    joint_beta2 <- data.table::dcast(
      summary_all[, .(date, family, full_beta2_tfi)],
      date ~ family,
      value.var = "full_beta2_tfi"
    )
    if (all(c("iv_spillover", "flow_pressure") %in% names(joint_beta2))) {
      joint_beta2[, iv_beta2_tfi_z := safe_zscore(iv_spillover)]
      joint_beta2[, flow_beta2_tfi_z := safe_zscore(flow_pressure)]
      joint_beta2[, joint_beta2_score := iv_beta2_tfi_z + flow_beta2_tfi_z]
      joint_beta2[, joint_beta2_burst := safe_top_decile(joint_beta2_score)]
    }
  }
  data.table::fwrite(summary_all, file.path(config$output_dir, "signed_persistent_summary_all.csv"))
  if (!isTRUE(summary_only) && nrow(edge_all)) {
    data.table::fwrite(edge_all, file.path(config$output_dir, "signed_persistent_edge_summary_all.csv"))
  }
  if (!isTRUE(summary_only) && nrow(joint_beta2)) {
    data.table::fwrite(joint_beta2, file.path(config$output_dir, "higher_order_joint_beta2_summary.csv"))
  }

  plot_signed_persistent_series(summary_all, config)
  if (!isTRUE(summary_only)) {
    plot_higher_order_series(summary_all, joint_beta2, config)
    plot_edge_regime_summary(edge_all, config)
    write_signed_persistent_summary(summary_all, edge_all, bundle, config, lookback = lookback, min_prop = min_prop)
  }

  saveRDS(
    list(
      extension_map = extension_map,
      summary_all = summary_all,
      edge_all = edge_all,
      joint_beta2 = joint_beta2,
      lookback = lookback,
      min_prop = min_prop,
      summary_only = isTRUE(summary_only)
    ),
    file.path(config$cache_dir, "signed_persistent_extension_bundle.rds")
  )

  append_line_utf8(
    sprintf("[%s] Extension done: signed/persistent outputs written%s",
            format(Sys.time(), "%Y-%m-%d %H:%M:%S"),
            if (isTRUE(summary_only)) " (summary-only)" else ""),
    config$status_log
  )

  invisible(list(extension_map = extension_map, summary_all = summary_all, edge_all = edge_all, joint_beta2 = joint_beta2))
}
