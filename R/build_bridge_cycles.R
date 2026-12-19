#!/usr/bin/env Rscript
# Recompute the shared-core BTC–ETH rolling networks and cross-asset diagnostics.
suppressPackageStartupMessages({
  library(data.table)
  library(ggplot2)
  library(patchwork)
})
movie_script_dir <- dirname(normalizePath(sub("^--file=", "", grep(
  "^--file=", gsub("~+~", " ", commandArgs(), fixed = TRUE), value = TRUE
))))
args <- commandArgs(trailingOnly = TRUE)
update_root <- if (length(args)) normalizePath(args[[1]], mustWork = TRUE) else dirname(movie_script_dir)
output <- if (length(args) >= 2L) args[[2]] else movie_script_dir
dir.create(output, recursive = TRUE, showWarnings = FALSE)
analysis_root <- file.path(update_root, "topology")
Sys.setenv(TZ = "UTC", DERIBIT_ANALYSIS_ROOT = analysis_root, VECLIB_MAXIMUM_THREADS = "1")
data.table::setDTthreads(1)
source(file.path(analysis_root, "R", "build_two_asset_system_extension.R"))
source(file.path(analysis_root, "R", "refresh_two_asset_figures.R"))
source(file.path(analysis_root, "R", "summarize_btc_eth_system_results.R"))
caption_color <- "#425865"

load_validated_asset <- function(asset) {
  tag <- paste0(tolower(asset), "_validated")
  bundle_path <- file.path(analysis_root, "cache", tag, "analysis_bundle_dual_graphs.rds")
  daily_path <- file.path(analysis_root, "cache", tag, "daily_bucket_aggregate_dual_graphs.csv.gz")
  if (!file.exists(daily_path)) {
    daily_path <- file.path(analysis_root, "cache", tolower(asset), basename(daily_path))
  }
  if (!all(file.exists(c(bundle_path, daily_path)))) {
    stop("Missing validated inputs for ", asset, ": ", bundle_path, " and ", daily_path)
  }
  bundle <- readRDS(bundle_path)
  daily <- fread(daily_path)
  daily[, date := as.Date(date)]
  if ("underlier" %in% names(daily)) daily <- daily[toupper(underlier) == asset]
  list(asset = asset, bundle = bundle, daily_dt = daily)
}

triangle_count_archive <- count_mixed_asset_cycles
count_mixed_asset_cycles <- function(adj, asset_vec) {
  # With a zero diagonal, each directed triangle contributes 3 to trace(A^3).
  # Subtract the two same-asset diagonal blocks to keep mixed directed cycles.
  nodes <- split(seq_len(nrow(adj)), asset_vec)
  closed_walks <- function(a) sum((a %*% a) * t(a))
  difference <- closed_walks(adj) - sum(vapply(nodes, function(idx) {
    closed_walks(adj[idx, idx, drop = FALSE])
  }, numeric(1)))
  stopifnot(difference %% 3 == 0)
  as.integer(difference / 3)
}

build_common_regime_grid <- function(btc, eth, reference_path) {
  panel <- merge(
    as.data.table(btc$bundle$dual_topology)[, .(date = as.Date(date), btc_joint_score = joint_score)],
    as.data.table(eth$bundle$dual_topology)[, .(date = as.Date(date), eth_joint_score = joint_score)],
    by = "date", sort = TRUE
  )
  panel[, btc_joint_z_common := safe_zscore_two_asset(btc_joint_score)]
  panel[, eth_joint_z_common := safe_zscore_two_asset(eth_joint_score)]
  panel[, btc_burst := safe_top_decile_two_asset(btc_joint_score)]
  panel[, eth_burst := safe_top_decile_two_asset(eth_joint_score)]
  panel[, category := fcase(
    btc_burst & eth_burst, "synchronized", btc_burst, "BTC-only", eth_burst, "ETH-only",
    default = "quiet"
  )]
  if (file.exists(reference_path)) {
    reference <- fread(reference_path)
    reference[, date := as.Date(date)]
    stopifnot(
      nrow(panel) == nrow(reference), all(panel$date == reference$date),
      identical(panel$category, reference$category),
      max(abs(panel$btc_joint_score - reference$btc_joint_score)) < 1e-10,
      max(abs(panel$eth_joint_score - reference$eth_joint_score)) < 1e-10
    )
  }
  panel
}

calculate_network_metrics <- function(network, config) {
  weights <- unlist(lapply(network$W_list, function(w) w[is.finite(w) & w > 0]), use.names = FALSE)
  all_lambdas <- sort(unique(as.numeric(stats::quantile(weights, probs = config$lambda_probs))))
  threshold <- derive_strong_lambda_from_network(network, config)
  stopifnot(length(all_lambdas) > 0L, threshold %in% all_lambdas)
  node_assets <- ifelse(grepl("^BTC::", rownames(network$W_list[[1L]])), "BTC", "ETH")
  sample_indices <- unique(round(seq(1L, length(network$W_list), length.out = 12L)))
  for (i in sample_indices) {
    adj <- network$W_list[[i]] >= threshold
    diag(adj) <- FALSE
    stopifnot(identical(count_mixed_asset_cycles(adj, node_assets), triangle_count_archive(adj, node_assets)))
  }
  metrics <- compute_bridge_metrics_at_lambda(network, threshold)
  metrics[, date := as.Date(date)]
  stopifnot(all(is.finite(metrics$bridge_asymmetry)), all(abs(metrics$bridge_asymmetry) <= 1),
            all(metrics$mixed_asset_cycle_count >= 0))
  list(metrics = metrics, all_lambdas = all_lambdas, strong_lambda = threshold)
}

plot_fig10 <- function(available, last_date, directory) {
  family_colors <- c("IV spillover" = market_palette[["rust"]],
                     "Flow pressure" = market_palette[["teal"]])
  bridge_long <- rbindlist(list(
    available[, .(date, series = "IV spillover", value = iv_bridge_asymmetry)],
    available[, .(date, series = "Flow pressure", value = flow_bridge_asymmetry)]
  ))
  cycle_long <- rbindlist(list(
    available[, .(date, series = "IV spillover", value = iv_mixed_asset_cycle_count)],
    available[, .(date, series = "Flow pressure", value = flow_mixed_asset_cycle_count)]
  ))
  base_plot <- function(data, label) {
    ggplot(data, aes(x = date, y = value, color = series)) +
      geom_line(linewidth = 0.8) +
      scale_color_manual(values = family_colors) +
      labs(x = NULL, y = label, color = NULL) +
      theme_pnas_figure(base_size = 16) +
      theme(legend.position = "bottom", axis.title = element_text(color = "black"), axis.text = element_text(color = "black"), legend.text = element_text(color = "black"))
  }
  bridge_plot <- base_plot(bridge_long, "Bridge asymmetry") +
    geom_hline(yintercept = 0, color = "#b0b8c2", linewidth = 0.4)
  cycle_plot <- base_plot(cycle_long, "Mixed-asset cycles")
  fig <- ((bridge_plot / cycle_plot) +
    plot_layout(heights = c(1, 1), guides = "collect") +
    plot_annotation(
      caption = sprintf("Rolling windows through %s UTC", format(last_date, "%d %B %Y")),
      tag_levels = "A",
      theme = theme(plot.caption = element_text(color = "black", family = "sans", size = 10))
    )) & theme(plot.tag = element_text(family = "sans", face = "bold", color = "black", size = 18), legend.position = "bottom")
  ggsave(file.path(directory, "Fig10_two_asset_multiplex_bridge.png"), fig,
         width = 10.6, height = 7, dpi = 360, bg = "white")
  ggsave(file.path(directory, "Fig10_two_asset_multiplex_bridge.pdf"), fig,
         width = 10.6, height = 7, bg = "white", device = grDevices::pdf)
}

if (length(args) >= 3L && args[[3]] == "figure-only") {
  existing <- fread(file.path(output, "two_asset_bridge_summary.csv"))
  existing[, date := as.Date(date)]
  stopifnot(sum(existing$has_shared_core) > 0L)
  plot_fig10(existing[has_shared_core == TRUE], max(existing$date), output)
  quit(save = "no", status = 0L)
}

btc <- load_validated_asset("BTC")
eth <- load_validated_asset("ETH")
common_panel <- build_common_regime_grid(btc, eth, file.path(update_root, "two_asset_regimes_beta1.csv"))
stopifnot(nrow(common_panel) > 0L, !anyDuplicated(common_panel$date))
common_dates <- range(common_panel$date)
shared_nodes <- intersect(btc$bundle$node_obj$node_meta$node, eth$bundle$node_obj$node_meta$node)
stopifnot(length(shared_nodes) >= 6L)

coverage <- rbindlist(lapply(list(btc, eth), function(asset) {
  retained <- asset$bundle$node_obj$node_meta$node
  rbindlist(lapply(list(retained = retained, shared = shared_nodes), function(nodes) {
    cbind(data.table(asset = asset$asset, n_bucket = length(nodes)),
          coverage_stats(asset$daily_dt, nodes))
  }), idcol = "node_set")
}))
dictionary <- node_meta_from_names(union(btc$bundle$node_obj$node_meta$node, eth$bundle$node_obj$node_meta$node))
dictionary[, btc_retained := node %in% btc$bundle$node_obj$node_meta$node]
dictionary[, eth_retained := node %in% eth$bundle$node_obj$node_meta$node]
dictionary[, shared_core := node %in% shared_nodes]
setorder(dictionary, node)
fwrite(coverage[, .(asset, node_set, n_bucket, premium, vol, trades)],
       file.path(output, "two_asset_retained_core_coverage.csv"))
fwrite(dictionary, file.path(output, "two_asset_retained_node_dictionary.csv"))
btc_shared <- make_asset_labeled_panel(btc, shared_nodes, common_dates)
eth_shared <- make_asset_labeled_panel(eth, shared_nodes, common_dates)
combined_panel <- rbindlist(list(btc_shared$panel, eth_shared$panel), use.names = TRUE)
combined_meta <- rbindlist(list(btc_shared$meta, eth_shared$meta), use.names = TRUE)
config <- btc$bundle$config
stopifnot(
  identical(config$roll_days, eth$bundle$config$roll_days),
  identical(config$step_days, eth$bundle$config$step_days),
  identical(config$lambda_probs, eth$bundle$config$lambda_probs)
)
families <- c("iv_spillover", "flow_pressure")
computed <- lapply(families, function(family) {
  message("Building shared-core ", family, " networks")
  network <- build_network_series(combined_panel, combined_meta, config, family = family)
  calculate_network_metrics(network, config)
})
names(computed) <- c("iv", "flow")
family_tables <- Map(function(result, label) {
  dt <- copy(result$metrics)
  prefix_names <- setdiff(names(dt), "date")
  setnames(dt, prefix_names, paste0(label, "_", prefix_names))
  dt
}, computed, names(computed))
bridge_observed <- Reduce(function(x, y) merge(x, y, by = "date", all = TRUE), family_tables)
stopifnot(max(bridge_observed$date) == max(common_panel$date))
bridge_summary <- merge(common_panel[, .(date, category)], bridge_observed, by = "date", all.x = TRUE)
bridge_summary[, has_shared_core := is.finite(iv_bridge_asymmetry) & is.finite(flow_bridge_asymmetry)]
stopifnot(sum(bridge_summary$has_shared_core) == nrow(bridge_observed))
overlap_report <- bridge_summary[, .(
  windows = .N,
  shared_core_windows = sum(has_shared_core),
  mean_iv_bridge_asymmetry = mean(iv_bridge_asymmetry, na.rm = TRUE),
  mean_flow_bridge_asymmetry = mean(flow_bridge_asymmetry, na.rm = TRUE),
  mean_iv_mixed_asset_cycles = mean(iv_mixed_asset_cycle_count, na.rm = TRUE),
  mean_flow_mixed_asset_cycles = mean(flow_mixed_asset_cycle_count, na.rm = TRUE),
  mean_iv_cross_asset_edges = mean(iv_cross_asset_edge_count, na.rm = TRUE),
  mean_flow_cross_asset_edges = mean(flow_cross_asset_edge_count, na.rm = TRUE)
), by = category]
fwrite(bridge_summary, file.path(output, "two_asset_bridge_summary.csv"))
fwrite(overlap_report, file.path(output, "two_asset_bridge_by_regime.csv"))
lambda_table <- rbindlist(lapply(names(computed), function(family) {
  results <- computed[[family]]
  data.table(family = family, lambda = results$all_lambdas,
             selected_strong_lambda = results$all_lambdas == results$strong_lambda)
}))
fwrite(lambda_table, file.path(output, "two_asset_bridge_lambdas.csv"))
bundle <- list(
  common_panel = common_panel,
  bridge_summary = bridge_summary,
  multiplex_summary = bridge_observed[, .(date)],
  shared_nodes = shared_nodes
)
saveRDS(bundle, file.path(output, "two_asset_system_bundle.rds"), compress = "gzip")
metadata <- list(
  align_dates = nrow(common_panel),
  network_windows = nrow(bridge_observed),
  first_aligned_date = as.character(min(common_panel$date)),
  first_shared_core_date = as.character(min(bridge_observed$date)),
  last_date = as.character(max(common_panel$date)),
  roll_days = config$roll_days,
  step_days = config$step_days,
  shared_bucket_count = length(shared_nodes),
  shared_nodes = shared_nodes,
  iv_strong_lambda = computed$iv$strong_lambda,
  flow_strong_lambda = computed$flow$strong_lambda,
  cycle_check_per_family = 12L
)
jsonlite::write_json(metadata, file.path(output, "two_asset_bridge_validation.json"),
                     pretty = TRUE, auto_unbox = TRUE, digits = 16)
plot_fig10(bridge_observed, max(common_panel$date), output)
print(overlap_report)
message("Finished ", nrow(bridge_observed), " shared-core windows on ", nrow(common_panel), " aligned dates.")
