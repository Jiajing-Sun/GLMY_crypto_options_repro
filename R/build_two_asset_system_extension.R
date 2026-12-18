
resolve_local_analysis_root_two_asset <- function() {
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
  stop("Could not resolve analysis root for build_two_asset_system_extension.R")
}

.analysis_root_two_asset <- resolve_local_analysis_root_two_asset()
source(file.path(.analysis_root_two_asset, "R", "common.R"))
source(file.path(.analysis_root_two_asset, "R", "build_topology_monitoring.R"))

safe_zscore_two_asset <- function(x) {
  out <- rep(NA_real_, length(x))
  ok <- is.finite(x)
  if (!any(ok)) return(out)
  s <- stats::sd(x[ok], na.rm = TRUE)
  m <- mean(x[ok], na.rm = TRUE)
  if (!is.finite(s) || s <= 0) {
    out[ok] <- 0
    return(out)
  }
  out[ok] <- (x[ok] - m) / s
  out
}

safe_top_decile_two_asset <- function(x, p = 0.90) {
  out <- rep(FALSE, length(x))
  ok <- is.finite(x)
  if (!any(ok)) return(out)
  q <- suppressWarnings(as.numeric(stats::quantile(x[ok], p, na.rm = TRUE, names = FALSE)))
  if (!is.finite(q)) return(out)
  out[ok] <- x[ok] >= q
  out
}

tag_path <- function(analysis_root, top_dir, run_tag = "", file_name) {
  if (nzchar(run_tag)) {
    file.path(analysis_root, top_dir, run_tag, file_name)
  } else {
    file.path(analysis_root, top_dir, file_name)
  }
}

load_asset_inputs <- function(analysis_root, run_tag = "", asset = "BTC", end_date = as.Date(NA)) {
  bundle_path <- tag_path(analysis_root, "cache", run_tag, "analysis_bundle_dual_graphs.rds")
  if (!file.exists(bundle_path)) stop("Missing bundle for ", asset, ": ", bundle_path)

  daily_path <- tag_path(analysis_root, "cache", run_tag, "daily_bucket_aggregate_dual_graphs.csv.gz")
  selected_nodes_path <- tag_path(analysis_root, "outputs", run_tag, "selected_nodes.csv")
  signed_path <- tag_path(analysis_root, "cache", run_tag, "signed_persistent_extension_bundle.rds")
  benchmark_path <- tag_path(analysis_root, "outputs", run_tag, "benchmark_metrics_btc.csv")

  bundle <- readRDS(bundle_path)
  if (!is.na(end_date)) {
    bundle <- trim_bundle_to_end_date(bundle, end_date)
  }
  daily_dt <- data.table::fread(daily_path)
  daily_dt[, date := as.Date(date)]
  if ("underlier" %in% names(daily_dt)) daily_dt <- daily_dt[toupper(underlier) == toupper(asset)]
  if (!is.na(end_date)) {
    daily_dt <- filter_dt_to_end_date(daily_dt, end_date)
  }

  selected_nodes <- if (file.exists(selected_nodes_path)) {
    data.table::fread(selected_nodes_path)
  } else {
    bundle$node_obj$node_meta
  }

  list(
    asset = asset,
    run_tag = run_tag,
    bundle = bundle,
    daily_dt = daily_dt,
    selected_nodes = data.table::as.data.table(selected_nodes),
    signed_path = signed_path,
    benchmark_path = benchmark_path
  )
}

compute_forward_targets_two_asset <- function(market_daily, dates, rv_horizon = 14L, dd_horizon = 30L) {
  md <- data.table::as.data.table(market_daily)
  data.table::setorder(md, date)
  out <- vector("list", length(dates))
  for (i in seq_along(dates)) {
    d <- as.Date(dates[i])
    idx <- match(d, md$date)
    if (is.na(idx) || idx >= nrow(md)) {
      out[[i]] <- data.table::data.table(
        date = d,
        future_rv14 = NA_real_,
        future_min_drawdown30 = NA_real_
      )
      next
    }
    rv_idx <- (idx + 1L):min(nrow(md), idx + rv_horizon)
    dd_idx <- (idx + 1L):min(nrow(md), idx + dd_horizon)
    out[[i]] <- data.table::data.table(
      date = d,
      future_rv14 = if (length(rv_idx) == rv_horizon && all(is.finite(md$log_return[rv_idx]))) sqrt(sum(md$log_return[rv_idx]^2, na.rm = TRUE)) else NA_real_,
      future_min_drawdown30 = if (length(dd_idx) == dd_horizon && all(is.finite(md$drawdown[dd_idx]))) min(md$drawdown[dd_idx], na.rm = TRUE) else NA_real_
    )
  }
  data.table::rbindlist(out)
}

extract_beta2_scores <- function(asset_input) {
  dual <- data.table::as.data.table(asset_input$bundle$dual_topology)
  dual[, date := as.Date(date)]

  if ("joint_beta2_score" %in% names(dual) && any(is.finite(dual$joint_beta2_score))) {
    keep_cols <- intersect(
      c("date", "iv_beta2_tfi", "flow_beta2_tfi", "iv_beta2_tfi_z", "flow_beta2_tfi_z", "joint_beta2_score"),
      names(dual)
    )
    return(unique(dual[, ..keep_cols]))
  }

  signed_path <- asset_input$signed_path
  if (!file.exists(signed_path)) {
    return(data.table::data.table(date = as.Date(character()), joint_beta2_score = numeric()))
  }

  summary_all <- data.table::as.data.table(readRDS(signed_path)$summary_all)
  if (!all(c("family", "date", "full_beta2_tfi") %in% names(summary_all))) {
    return(data.table::data.table(date = as.Date(character()), joint_beta2_score = numeric()))
  }
  iv_dt <- summary_all[family == "iv_spillover", .(date, iv_beta2_tfi = full_beta2_tfi)]
  flow_dt <- summary_all[family == "flow_pressure", .(date, flow_beta2_tfi = full_beta2_tfi)]
  out <- merge(iv_dt, flow_dt, by = "date", all = TRUE, sort = TRUE)
  out[, iv_beta2_tfi_z := safe_zscore_two_asset(iv_beta2_tfi)]
  out[, flow_beta2_tfi_z := safe_zscore_two_asset(flow_beta2_tfi)]
  out[, joint_beta2_score := iv_beta2_tfi_z + flow_beta2_tfi_z]
  out
}

normalize_joint_beta2_column <- function(dt) {
  nm <- names(dt)
  candidates <- intersect(
    c("joint_beta2_score", "joint_beta2_score.main", "joint_beta2_score.alt", "joint_beta2_score.x", "joint_beta2_score.y"),
    nm
  )
  if (!length(candidates)) return(dt)

  vals <- lapply(candidates, function(col) dt[[col]])
  dt[, joint_beta2_score := vals[[1L]]]
  if (length(vals) > 1L) {
    for (k in 2:length(vals)) {
      dt[, joint_beta2_score := data.table::fcoalesce(joint_beta2_score, vals[[k]])]
    }
  }

  drop_cols <- setdiff(candidates, "joint_beta2_score")
  if (length(drop_cols)) dt[, (drop_cols) := NULL]
  dt
}

prepare_asset_state <- function(asset_input) {
  dual <- data.table::copy(data.table::as.data.table(asset_input$bundle$dual_topology))
  dual[, date := as.Date(date)]
  dual[, asset := asset_input$asset]
  dual <- normalize_joint_beta2_column(dual)
  beta2_dt <- extract_beta2_scores(asset_input)
  if (nrow(beta2_dt)) {
    dual <- merge(
      dual,
      beta2_dt[, .(date, joint_beta2_score)],
      by = "date",
      all.x = TRUE,
      sort = TRUE,
      suffixes = c(".main", ".alt")
    )
    dual <- normalize_joint_beta2_column(dual)
  }
  targets <- compute_forward_targets_two_asset(asset_input$bundle$market_daily, dual$date)
  dual <- merge(dual, targets, by = "date", all.x = TRUE, sort = TRUE)
  dual
}

build_fixed_node_panel <- function(daily_dt, selected_nodes, date_range = NULL) {
  selected_nodes <- unique(as.character(selected_nodes))
  if (!length(selected_nodes)) stop("No selected nodes provided.")
  if (is.null(date_range)) {
    date_grid <- seq(min(daily_dt$date), max(daily_dt$date), by = "day")
  } else {
    date_grid <- seq(min(date_range), max(date_range), by = "day")
  }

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
  panel
}

node_meta_from_names <- function(node_names) {
  parts <- data.table::tstrsplit(node_names, "|", fixed = TRUE)
  data.table::data.table(
    node = node_names,
    expiry_bucket = parts[[1L]],
    mny_bucket = parts[[2L]],
    cp_flag = parts[[3L]]
  )
}

make_asset_labeled_panel <- function(asset_input, shared_nodes, common_dates) {
  panel <- build_fixed_node_panel(asset_input$daily_dt, shared_nodes, date_range = common_dates)
  panel[, node_original := node]
  panel[, asset := asset_input$asset]
  panel[, node := paste0(asset_input$asset, "::", node)]

  meta <- node_meta_from_names(shared_nodes)
  meta[, node_original := node]
  meta[, asset := asset_input$asset]
  meta[, node := paste0(asset_input$asset, "::", node)]
  list(panel = panel, meta = meta)
}

count_mixed_asset_cycles <- function(adj, asset_vec) {
  adj <- as.matrix(adj)
  n <- nrow(adj)
  out <- 0L
  for (i in seq_len(n)) {
    for (j in seq_len(n)) {
      if (j == i) next
      for (k in seq_len(n)) {
        if (k == i || k == j) next
        if (!(i < j && i < k)) next
        if (!adj[i, j] || !adj[j, k] || !adj[k, i]) next
        if (length(unique(asset_vec[c(i, j, k)])) >= 2L) out <- out + 1L
      }
    }
  }
  out
}

derive_strong_lambda_from_network <- function(network_obj, config) {
  all_weights <- unlist(lapply(network_obj$W_list, function(W) as.numeric(W[is.finite(W) & W > 0])))
  if (!length(all_weights)) return(0)
  lambda_grid <- as.numeric(stats::quantile(all_weights, probs = config$lambda_probs, na.rm = TRUE))
  lambda_grid <- sort(unique(lambda_grid))
  strong_candidates <- lambda_grid[lambda_grid >= stats::quantile(lambda_grid, 0.70, na.rm = TRUE)]
  if (!length(strong_candidates)) max(lambda_grid) else min(strong_candidates)
}

compute_bridge_metrics_at_lambda <- function(network_obj, strong_lambda) {
  node_names <- rownames(network_obj$W_list[[1L]])
  asset_vec <- ifelse(grepl("^BTC::", node_names), "BTC", "ETH")
  btc_idx <- which(asset_vec == "BTC")
  eth_idx <- which(asset_vec == "ETH")

  rows <- vector("list", length(network_obj$W_list))
  for (i in seq_along(network_obj$W_list)) {
    W <- network_obj$W_list[[i]]
    A <- W >= strong_lambda
    diag(A) <- FALSE

    btc_to_eth <- sum(W[btc_idx, eth_idx] * A[btc_idx, eth_idx], na.rm = TRUE)
    eth_to_btc <- sum(W[eth_idx, btc_idx] * A[eth_idx, btc_idx], na.rm = TRUE)
    bridge_total <- btc_to_eth + eth_to_btc
    bridge_asymmetry <- if (is.finite(bridge_total) && bridge_total > 0) {
      (btc_to_eth - eth_to_btc) / bridge_total
    } else {
      0
    }

    rows[[i]] <- data.table::data.table(
      date = network_obj$network_dates[i],
      strong_lambda = strong_lambda,
      btc_to_eth_weight = btc_to_eth,
      eth_to_btc_weight = eth_to_btc,
      bridge_total_weight = bridge_total,
      bridge_asymmetry = bridge_asymmetry,
      mixed_asset_cycle_count = count_mixed_asset_cycles(A, asset_vec),
      cross_asset_edge_count = sum(A[btc_idx, eth_idx], na.rm = TRUE) + sum(A[eth_idx, btc_idx], na.rm = TRUE)
    )
  }
  data.table::rbindlist(rows)
}

compute_bridge_metrics <- function(network_obj, topology_obj) {
  node_names <- rownames(network_obj$W_list[[1L]])
  asset_vec <- ifelse(grepl("^BTC::", node_names), "BTC", "ETH")
  btc_idx <- which(asset_vec == "BTC")
  eth_idx <- which(asset_vec == "ETH")
  strong_lambda <- min(topology_obj$lambda_grid[topology_obj$lambda_grid >= stats::quantile(topology_obj$lambda_grid, 0.70, na.rm = TRUE)])

  rows <- vector("list", length(network_obj$W_list))
  for (i in seq_along(network_obj$W_list)) {
    W <- network_obj$W_list[[i]]
    A <- W >= strong_lambda
    diag(A) <- FALSE

    btc_to_eth <- sum(W[btc_idx, eth_idx] * A[btc_idx, eth_idx], na.rm = TRUE)
    eth_to_btc <- sum(W[eth_idx, btc_idx] * A[eth_idx, btc_idx], na.rm = TRUE)
    bridge_total <- btc_to_eth + eth_to_btc
    bridge_asymmetry <- if (is.finite(bridge_total) && bridge_total > 0) {
      (btc_to_eth - eth_to_btc) / bridge_total
    } else {
      0
    }

    rows[[i]] <- data.table::data.table(
      date = network_obj$network_dates[i],
      strong_lambda = strong_lambda,
      btc_to_eth_weight = btc_to_eth,
      eth_to_btc_weight = eth_to_btc,
      bridge_total_weight = bridge_total,
      bridge_asymmetry = bridge_asymmetry,
      mixed_asset_cycle_count = count_mixed_asset_cycles(A, asset_vec),
      cross_asset_edge_count = sum(A[btc_idx, eth_idx], na.rm = TRUE) + sum(A[eth_idx, btc_idx], na.rm = TRUE)
    )
  }
  data.table::rbindlist(rows)
}

load_cross_market_panel <- function(project_root, end_date = as.Date(NA)) {
  path <- file.path(project_root, "outputs", "external", "cross_layer_v2_dataset.csv")
  dt <- data.table::fread(path)
  dt[, date := as.Date(date)]
  if (!is.na(end_date)) {
    dt <- filter_dt_to_end_date(dt, end_date)
  }
  dt
}

build_category_summary <- function(dt) {
  dt[, .(
    n_windows = .N,
    mean_btc_future_min_drawdown30 = mean(btc_future_min_drawdown30, na.rm = TRUE),
    mean_eth_future_min_drawdown30 = mean(eth_future_min_drawdown30, na.rm = TRUE),
    mean_btc_future_rv14 = mean(btc_future_rv14, na.rm = TRUE),
    mean_eth_future_rv14 = mean(eth_future_rv14, na.rm = TRUE),
    mean_btc_spot_stress = mean(btc_spot_stress_z, na.rm = TRUE),
    mean_eth_spot_stress = mean(eth_spot_stress_z, na.rm = TRUE),
    mean_btc_funding_stress = mean(btc_funding_stress_z, na.rm = TRUE),
    mean_eth_funding_stress = mean(eth_funding_stress_z, na.rm = TRUE),
    mean_stablecoin_stress = mean(stablecoin_stress_z, na.rm = TRUE),
    mean_market_stress = mean(market_stress_index, na.rm = TRUE),
    mean_stablecoin_fwd14 = mean(stablecoin_fwd14, na.rm = TRUE),
    mean_market_stress_fwd14 = mean(market_stress_fwd14, na.rm = TRUE)
  ), by = category]
}

run_two_asset_system_extension <- function(config, btc_tag = "", eth_tag = "eth", workers = 4L, bridge_only = FALSE) {
  effective_end_date <- if (has_end_date(config)) config$end_date else as.Date(NA)
  btc_input <- load_asset_inputs(config$analysis_root, run_tag = btc_tag, asset = "BTC", end_date = effective_end_date)
  eth_input <- load_asset_inputs(config$analysis_root, run_tag = eth_tag, asset = "ETH", end_date = effective_end_date)

  btc_state <- prepare_asset_state(btc_input)
  eth_state <- prepare_asset_state(eth_input)

  common_panel <- merge(
    btc_state[, .(date, btc_joint_score = joint_score, btc_future_rv14 = future_rv14, btc_future_min_drawdown30 = future_min_drawdown30, btc_joint_beta2_score = joint_beta2_score)],
    eth_state[, .(date, eth_joint_score = joint_score, eth_future_rv14 = future_rv14, eth_future_min_drawdown30 = future_min_drawdown30, eth_joint_beta2_score = joint_beta2_score)],
    by = "date",
    all = FALSE,
    sort = TRUE
  )
  external_panel <- load_cross_market_panel(config$project_root, end_date = effective_end_date)
  common_panel <- merge(
    common_panel,
    external_panel[, .(
      date,
      btc_spot_stress_z,
      btc_funding_stress_z,
      eth_spot_stress_z,
      eth_funding_stress_z,
      stablecoin_stress_z,
      market_stress_index,
      stablecoin_fwd14,
      market_stress_fwd14
    )],
    by = "date",
    all.x = TRUE,
    sort = TRUE
  )

  common_panel[, btc_joint_z_common := safe_zscore_two_asset(btc_joint_score)]
  common_panel[, eth_joint_z_common := safe_zscore_two_asset(eth_joint_score)]
  common_panel[, btc_joint_beta2_z_common := safe_zscore_two_asset(btc_joint_beta2_score)]
  common_panel[, eth_joint_beta2_z_common := safe_zscore_two_asset(eth_joint_beta2_score)]
  common_panel[, btc_burst := safe_top_decile_two_asset(btc_joint_score)]
  common_panel[, eth_burst := safe_top_decile_two_asset(eth_joint_score)]
  common_panel[, btc_beta2_burst := safe_top_decile_two_asset(btc_joint_beta2_score)]
  common_panel[, eth_beta2_burst := safe_top_decile_two_asset(eth_joint_beta2_score)]
  common_panel[, synchronized_burst := btc_burst & eth_burst]
  common_panel[, category := data.table::fcase(
    btc_burst & eth_burst, "synchronized",
    btc_burst & !eth_burst, "BTC-only",
    !btc_burst & eth_burst, "ETH-only",
    default = "quiet"
  )]

  category_summary <- build_category_summary(common_panel)
  top_dates <- common_panel[order(-pmax(btc_joint_z_common, eth_joint_z_common, na.rm = TRUE))][1:min(.N, 20L)]

  shared_nodes <- intersect(as.character(btc_input$selected_nodes$node), as.character(eth_input$selected_nodes$node))
  if (length(shared_nodes) < 6L) {
    stop("Shared BTC/ETH core is too small for a stable multiplex analysis: only ", length(shared_nodes), " nodes.")
  }

  common_dates <- range(common_panel$date, na.rm = TRUE)
  btc_shared <- make_asset_labeled_panel(btc_input, shared_nodes, common_dates)
  eth_shared <- make_asset_labeled_panel(eth_input, shared_nodes, common_dates)
  combined_panel <- data.table::rbindlist(list(btc_shared$panel, eth_shared$panel), use.names = TRUE, fill = TRUE)
  combined_meta <- data.table::rbindlist(list(btc_shared$meta, eth_shared$meta), use.names = TRUE, fill = TRUE)

  multiplex_config <- config
  multiplex_config$max_path_dim <- 2L
  multiplex_config$topology_workers <- workers
  multiplex_network_iv <- build_network_series(combined_panel, combined_meta, multiplex_config, family = "iv_spillover")
  if (isTRUE(bridge_only)) {
    iv_strong_lambda <- derive_strong_lambda_from_network(multiplex_network_iv, multiplex_config)
    multiplex_topology_iv <- NULL
    multiplex_bridge_iv <- compute_bridge_metrics_at_lambda(multiplex_network_iv, iv_strong_lambda)
  } else {
    multiplex_topology_iv <- compute_topology_series(multiplex_network_iv, multiplex_config)
    multiplex_bridge_iv <- compute_bridge_metrics(multiplex_network_iv, multiplex_topology_iv)
  }

  multiplex_network_flow <- build_network_series(combined_panel, combined_meta, multiplex_config, family = "flow_pressure")
  if (isTRUE(bridge_only)) {
    flow_strong_lambda <- derive_strong_lambda_from_network(multiplex_network_flow, multiplex_config)
    multiplex_topology_flow <- NULL
    multiplex_bridge_flow <- compute_bridge_metrics_at_lambda(multiplex_network_flow, flow_strong_lambda)
    multiplex_summary <- merge(
      multiplex_bridge_iv[, .(date)],
      multiplex_bridge_flow[, .(date)],
      by = "date",
      all = TRUE,
      sort = TRUE
    )
    multiplex_summary[, `:=`(
      multiplex_iv_tfi = NA_real_,
      multiplex_iv_beta2_tfi = NA_real_,
      multiplex_flow_tfi = NA_real_,
      multiplex_flow_beta2_tfi = NA_real_,
      multiplex_iv_z = NA_real_,
      multiplex_flow_z = NA_real_,
      multiplex_joint_score = NA_real_,
      multiplex_iv_beta2_z = NA_real_,
      multiplex_flow_beta2_z = NA_real_,
      multiplex_joint_beta2_score = NA_real_
    )]
  } else {
    multiplex_topology_flow <- compute_topology_series(multiplex_network_flow, multiplex_config)
    multiplex_bridge_flow <- compute_bridge_metrics(multiplex_network_flow, multiplex_topology_flow)

    multiplex_summary <- merge(
      multiplex_topology_iv$topology_summary[, .(date, multiplex_iv_tfi = tfi, multiplex_iv_beta2_tfi = beta2_tfi)],
      multiplex_topology_flow$topology_summary[, .(date, multiplex_flow_tfi = tfi, multiplex_flow_beta2_tfi = beta2_tfi)],
      by = "date",
      all = TRUE,
      sort = TRUE
    )
    multiplex_summary[, multiplex_iv_z := safe_zscore_two_asset(multiplex_iv_tfi)]
    multiplex_summary[, multiplex_flow_z := safe_zscore_two_asset(multiplex_flow_tfi)]
    multiplex_summary[, multiplex_joint_score := multiplex_iv_z + multiplex_flow_z]
    multiplex_summary[, multiplex_iv_beta2_z := safe_zscore_two_asset(multiplex_iv_beta2_tfi)]
    multiplex_summary[, multiplex_flow_beta2_z := safe_zscore_two_asset(multiplex_flow_beta2_tfi)]
    multiplex_summary[, multiplex_joint_beta2_score := multiplex_iv_beta2_z + multiplex_flow_beta2_z]
  }

  bridge_summary <- merge(
    multiplex_bridge_iv[, .(
      date,
      iv_bridge_asymmetry = bridge_asymmetry,
      iv_mixed_asset_cycle_count = mixed_asset_cycle_count,
      iv_cross_asset_edge_count = cross_asset_edge_count
    )],
    multiplex_bridge_flow[, .(
      date,
      flow_bridge_asymmetry = bridge_asymmetry,
      flow_mixed_asset_cycle_count = mixed_asset_cycle_count,
      flow_cross_asset_edge_count = cross_asset_edge_count
    )],
    by = "date",
    all = TRUE,
    sort = TRUE
  )

  category_order <- c("quiet", "BTC-only", "ETH-only", "synchronized")
  common_panel[, category := factor(category, levels = category_order)]
  category_summary[, category := factor(category, levels = category_order)]

  p_scores <- ggplot2::ggplot(common_panel, ggplot2::aes(x = date)) +
    ggplot2::geom_line(ggplot2::aes(y = btc_joint_score, color = "BTC"), linewidth = 0.8) +
    ggplot2::geom_line(ggplot2::aes(y = eth_joint_score, color = "ETH"), linewidth = 0.8) +
    ggplot2::geom_vline(
      data = common_panel[category == "synchronized"],
      ggplot2::aes(xintercept = date),
      color = market_palette[["gold"]],
      alpha = 0.18,
      linewidth = 0.5
    ) +
    ggplot2::scale_color_manual(values = c(BTC = market_palette[["rust"]], ETH = market_palette[["teal"]])) +
    ggplot2::labs(
      title = "BTC and ETH options topology show both asset-specific and synchronized bursts",
      subtitle = "Vertical gold markers indicate synchronized top-decile windows on the aligned common sample",
      x = NULL,
      y = "Joint topology score",
      color = NULL
    ) +
    theme_market(base_size = 11)

  drawdown_bar <- data.table::melt(
    category_summary[, .(category, btc = mean_btc_future_min_drawdown30, eth = mean_eth_future_min_drawdown30)],
    id.vars = "category",
    variable.name = "asset",
    value.name = "mean_future_min_drawdown30"
  )
  drawdown_bar[, asset := toupper(asset)]
  p_drawdown <- ggplot2::ggplot(drawdown_bar, ggplot2::aes(x = category, y = mean_future_min_drawdown30, fill = asset)) +
    ggplot2::geom_col(position = "dodge", width = 0.72) +
    ggplot2::scale_fill_manual(values = c(BTC = market_palette[["rust"]], ETH = market_palette[["teal"]])) +
    ggplot2::labs(
      title = "Topology regimes differ in future downside risk",
      subtitle = "Mean future 30-day minimum drawdowns by burst category",
      x = NULL,
      y = "Mean future 30-day minimum drawdown",
      fill = NULL
    ) +
    theme_market(base_size = 11)

  bridge_long <- data.table::rbindlist(list(
    bridge_summary[, .(date, series = "IV bridge asymmetry", value = iv_bridge_asymmetry)],
    bridge_summary[, .(date, series = "Flow bridge asymmetry", value = flow_bridge_asymmetry)]
  ))
  p_bridge <- ggplot2::ggplot(bridge_long, ggplot2::aes(x = date, y = value, color = series)) +
    ggplot2::geom_hline(yintercept = 0, color = "#b0b8c2", linewidth = 0.4) +
    ggplot2::geom_line(linewidth = 0.8) +
    ggplot2::scale_color_manual(values = c(
      "IV bridge asymmetry" = market_palette[["rust"]],
      "Flow bridge asymmetry" = market_palette[["teal"]]
    )) +
    ggplot2::labs(
      title = "Cross-asset bridge asymmetry flips across regimes",
      subtitle = "Positive values indicate stronger BTC-to-ETH routing on the strong-edge multiplex backbone",
      x = NULL,
      y = "Bridge asymmetry",
      color = NULL
    ) +
    theme_market(base_size = 11)

  has_multiplex_beta2 <- nrow(multiplex_summary) > 0L &&
    "multiplex_joint_beta2_score" %in% names(multiplex_summary) &&
    any(is.finite(multiplex_summary$multiplex_joint_beta2_score))
  cycle_parts <- list(
    bridge_summary[, .(date, series = "IV mixed-asset cycles", value = iv_mixed_asset_cycle_count)],
    bridge_summary[, .(date, series = "Flow mixed-asset cycles", value = flow_mixed_asset_cycle_count)]
  )
  if (has_multiplex_beta2) {
    cycle_parts[[length(cycle_parts) + 1L]] <- multiplex_summary[, .(
      date,
      series = "Multiplex joint beta2 score",
      value = multiplex_joint_beta2_score
    )]
  }
  cycle_long <- data.table::rbindlist(cycle_parts, use.names = TRUE, fill = TRUE)
  p_cycle <- ggplot2::ggplot(cycle_long, ggplot2::aes(x = date, y = value, color = series)) +
    ggplot2::geom_line(linewidth = 0.8) +
    ggplot2::scale_color_manual(values = c(
      "IV mixed-asset cycles" = market_palette[["rust"]],
      "Flow mixed-asset cycles" = market_palette[["teal"]],
      "Multiplex joint beta2 score" = market_palette[["gold"]]
    )) +
    ggplot2::labs(
      title = if (has_multiplex_beta2) {
        "Multiplex topology captures cross-asset loop formation and higher-order structure"
      } else {
        "Cross-asset loop formation is visible in both IV and flow families"
      },
      subtitle = if (has_multiplex_beta2) {
        "Mixed-asset cycle counts are shown alongside the joint multiplex beta2 score"
      } else {
        "Mixed-asset cycle counts are measured on the BTC–ETH shared-core multiplex"
      },
      x = NULL,
      y = "Value",
      color = NULL
    ) +
    theme_market(base_size = 11)

  fig_compare <- patchwork::wrap_plots(list(p_scores, p_drawdown), ncol = 1, heights = c(1.4, 1))
  fig_bridge <- patchwork::wrap_plots(list(p_bridge, p_cycle), ncol = 1, heights = c(1, 1))

  ggplot2::ggsave(file.path(config$figure_dir, "Fig9_two_asset_joint_bursts.png"), fig_compare, width = 14, height = 10, dpi = 320, bg = "white")
  ggplot2::ggsave(file.path(config$figure_dir, "Fig9_two_asset_joint_bursts.pdf"), fig_compare, width = 14, height = 10, bg = "white")
  ggplot2::ggsave(file.path(config$figure_dir, "Fig10_two_asset_multiplex_bridge.png"), fig_bridge, width = 14, height = 10, dpi = 320, bg = "white")
  ggplot2::ggsave(file.path(config$figure_dir, "Fig10_two_asset_multiplex_bridge.pdf"), fig_bridge, width = 14, height = 10, bg = "white")

  data.table::fwrite(common_panel, file.path(config$output_dir, "two_asset_category_panel.csv"))
  data.table::fwrite(category_summary, file.path(config$output_dir, "two_asset_category_summary.csv"))
  data.table::fwrite(top_dates, file.path(config$output_dir, "two_asset_top_dates.csv"))
  data.table::fwrite(multiplex_summary, file.path(config$output_dir, "two_asset_multiplex_summary.csv"))
  data.table::fwrite(bridge_summary, file.path(config$output_dir, "two_asset_bridge_summary.csv"))

  saveRDS(
    list(
      btc_state = btc_state,
      eth_state = eth_state,
      common_panel = common_panel,
      category_summary = category_summary,
      multiplex_summary = multiplex_summary,
      bridge_summary = bridge_summary,
      shared_nodes = shared_nodes,
      multiplex_topology_iv = multiplex_topology_iv,
      multiplex_topology_flow = multiplex_topology_flow
    ),
    file.path(config$cache_dir, "two_asset_system_bundle.rds"),
    compress = FALSE
  )

  invisible(list(
    common_panel = common_panel,
    category_summary = category_summary,
    multiplex_summary = multiplex_summary,
    bridge_summary = bridge_summary,
    shared_nodes = shared_nodes
  ))
}
