
resolve_summary_root <- function() {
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
  stop("Could not resolve analysis root for summarize_btc_eth_system_results.R")
}

.summary_root <- resolve_summary_root()
source(file.path(.summary_root, "R", "common.R"))

fmt_pct1 <- function(x) sprintf("%.1f%%", 100 * as.numeric(x))
fmt_num1 <- function(x) sprintf("%.3f", as.numeric(x))

coverage_stats <- function(daily_dt, nodes) {
  total <- daily_dt[, .(
    premium = sum(gross_premium_usd, na.rm = TRUE),
    vol = sum(vol, na.rm = TRUE),
    trades = sum(n_trades, na.rm = TRUE)
  )]
  kept <- daily_dt[node %in% nodes, .(
    premium = sum(gross_premium_usd, na.rm = TRUE),
    vol = sum(vol, na.rm = TRUE),
    trades = sum(n_trades, na.rm = TRUE)
  )]
  kept / total
}

load_required_csv <- function(path) {
  if (!file.exists(path)) stop("Missing required file: ", path)
  data.table::fread(path)
}

write_two_asset_system_summary <- function(config, eth_tag = "eth", joint_tag = "two_asset_system") {
  require_local_packages(c("data.table"))
  suppressPackageStartupMessages(library(data.table))

  btc_daily <- load_required_csv(file.path(config$cache_dir, "daily_bucket_aggregate_dual_graphs.csv.gz"))
  btc_nodes <- load_required_csv(file.path(config$output_dir, "selected_nodes.csv"))

  eth_cache_dir <- file.path(config$analysis_root, "cache", eth_tag)
  eth_output_dir <- file.path(config$analysis_root, "outputs", eth_tag)
  joint_output_dir <- file.path(config$analysis_root, "outputs", joint_tag)

  eth_daily <- load_required_csv(file.path(eth_cache_dir, "daily_bucket_aggregate_dual_graphs.csv.gz"))
  eth_nodes <- load_required_csv(file.path(eth_output_dir, "selected_nodes.csv"))
  category_panel <- load_required_csv(file.path(joint_output_dir, "two_asset_category_panel.csv"))
  top_dates <- load_required_csv(file.path(joint_output_dir, "two_asset_top_dates.csv"))
  bridge_summary <- load_required_csv(file.path(joint_output_dir, "two_asset_bridge_summary.csv"))
  multiplex_summary <- load_required_csv(file.path(joint_output_dir, "two_asset_multiplex_summary.csv"))

  btc_daily[, date := as.Date(date)]
  eth_daily[, date := as.Date(date)]
  category_panel[, date := as.Date(date)]
  top_dates[, date := as.Date(date)]
  bridge_summary[, date := as.Date(date)]
  multiplex_summary[, date := as.Date(date)]

  if (has_end_date(config)) {
    btc_daily <- filter_dt_to_end_date(btc_daily, config$end_date)
    eth_daily <- filter_dt_to_end_date(eth_daily, config$end_date)
    category_panel <- filter_dt_to_end_date(category_panel, config$end_date)
    top_dates <- filter_dt_to_end_date(top_dates, config$end_date)
    bridge_summary <- filter_dt_to_end_date(bridge_summary, config$end_date)
    multiplex_summary <- filter_dt_to_end_date(multiplex_summary, config$end_date)
  }

  category_summary <- category_panel[, .(
    n_windows = .N,
    mean_btc_future_min_drawdown30 = mean(btc_future_min_drawdown30, na.rm = TRUE),
    mean_eth_future_min_drawdown30 = mean(eth_future_min_drawdown30, na.rm = TRUE),
    mean_stablecoin_stress = mean(stablecoin_stress_z, na.rm = TRUE),
    mean_market_stress = mean(market_stress_index, na.rm = TRUE)
  ), by = .(category)]
  category_summary[, category := as.character(category)]

  btc_retained <- as.character(btc_nodes$node)
  eth_retained <- as.character(eth_nodes$node)
  shared_nodes <- intersect(btc_retained, eth_retained)

  btc_cov <- coverage_stats(btc_daily, btc_retained)
  eth_cov <- coverage_stats(eth_daily, eth_retained)
  shared_btc_cov <- coverage_stats(btc_daily, shared_nodes)
  shared_eth_cov <- coverage_stats(eth_daily, shared_nodes)

  top_sync <- category_panel[category == "synchronized"][order(-pmax(btc_joint_z_common, eth_joint_z_common, na.rm = TRUE))][1:min(.N, 5L)]
  top_iv_cycles <- bridge_summary[order(-iv_mixed_asset_cycle_count, date)][1:min(.N, 5L), .(date, iv_mixed_asset_cycle_count, iv_bridge_asymmetry)]
  top_flow_cycles <- bridge_summary[order(-flow_mixed_asset_cycle_count, date)][1:min(.N, 5L), .(date, flow_mixed_asset_cycle_count, flow_bridge_asymmetry)]
  has_multiplex_beta2 <- nrow(multiplex_summary) > 0L &&
    "multiplex_joint_beta2_score" %in% names(multiplex_summary) &&
    any(is.finite(multiplex_summary$multiplex_joint_beta2_score))
  top_multiplex <- if (has_multiplex_beta2) {
    multiplex_summary[order(-multiplex_joint_beta2_score, date)][1:min(.N, 5L), .(date, multiplex_joint_beta2_score, multiplex_joint_score)]
  } else {
    multiplex_summary[0]
  }

  lines <- c(
    "# BTC–ETH Two-Asset System Summary",
    "",
    sprintf("- BTC retained-core coverage: premium %s, volume %s, trades %s.", fmt_pct1(btc_cov$premium), fmt_pct1(btc_cov$vol), fmt_pct1(btc_cov$trades)),
    sprintf("- ETH retained-core coverage: premium %s, volume %s, trades %s.", fmt_pct1(eth_cov$premium), fmt_pct1(eth_cov$vol), fmt_pct1(eth_cov$trades)),
    sprintf("- Shared core size: %d nodes.", length(shared_nodes)),
    sprintf("- Shared-core coverage in BTC: premium %s, volume %s, trades %s.", fmt_pct1(shared_btc_cov$premium), fmt_pct1(shared_btc_cov$vol), fmt_pct1(shared_btc_cov$trades)),
    sprintf("- Shared-core coverage in ETH: premium %s, volume %s, trades %s.", fmt_pct1(shared_eth_cov$premium), fmt_pct1(shared_eth_cov$vol), fmt_pct1(shared_eth_cov$trades)),
    sprintf("- Common two-asset topology sample: %s to %s (%d windows).", min(category_panel$date), max(category_panel$date), nrow(category_panel)),
    ""
  )

  lines <- c(lines, "## Burst Categories", "")
  for (i in seq_len(nrow(category_summary))) {
    row <- category_summary[i]
    lines <- c(lines, sprintf(
      "- %s: %d windows; BTC future min drawdown %s; ETH future min drawdown %s; stablecoin stress %s; market stress %s.",
      row$category,
      as.integer(row$n_windows),
      fmt_num1(row$mean_btc_future_min_drawdown30),
      fmt_num1(row$mean_eth_future_min_drawdown30),
      fmt_num1(row$mean_stablecoin_stress),
      fmt_num1(row$mean_market_stress)
    ))
  }

  lines <- c(lines, "", "## Top Windows", "")
  for (i in seq_len(min(nrow(top_dates), 8L))) {
    row <- top_dates[i]
    lines <- c(lines, sprintf(
      "- %s: category=%s, BTC joint z=%s, ETH joint z=%s, BTC beta2 z=%s, ETH beta2 z=%s.",
      row$date,
      as.character(row$category),
      fmt_num1(row$btc_joint_z_common),
      fmt_num1(row$eth_joint_z_common),
      fmt_num1(row$btc_joint_beta2_z_common),
      fmt_num1(row$eth_joint_beta2_z_common)
    ))
  }

  lines <- c(lines, "", "## Synchronized Burst Dates", "")
  if (nrow(top_sync)) {
    for (i in seq_len(nrow(top_sync))) {
      row <- top_sync[i]
      lines <- c(lines, sprintf(
        "- %s: BTC joint z=%s, ETH joint z=%s, BTC future min drawdown=%s, ETH future min drawdown=%s.",
        row$date,
        fmt_num1(row$btc_joint_z_common),
        fmt_num1(row$eth_joint_z_common),
        fmt_num1(row$btc_future_min_drawdown30),
        fmt_num1(row$eth_future_min_drawdown30)
      ))
    }
  } else {
    lines <- c(lines, "- No synchronized windows found.")
  }

  lines <- c(lines, "", "## Cross-Asset Bridge Peaks", "")
  for (i in seq_len(nrow(top_iv_cycles))) {
    row <- top_iv_cycles[i]
    lines <- c(lines, sprintf(
      "- IV mixed-asset cycle peak %d: %s, cycle count=%s, bridge asymmetry=%s.",
      i, row$date, fmt_num1(row$iv_mixed_asset_cycle_count), fmt_num1(row$iv_bridge_asymmetry)
    ))
  }
  for (i in seq_len(nrow(top_flow_cycles))) {
    row <- top_flow_cycles[i]
    lines <- c(lines, sprintf(
      "- Flow mixed-asset cycle peak %d: %s, cycle count=%s, bridge asymmetry=%s.",
      i, row$date, fmt_num1(row$flow_mixed_asset_cycle_count), fmt_num1(row$flow_bridge_asymmetry)
    ))
  }

  if (has_multiplex_beta2) {
    lines <- c(lines, "", "## Multiplex Peaks", "")
    for (i in seq_len(nrow(top_multiplex))) {
      row <- top_multiplex[i]
      lines <- c(lines, sprintf(
        "- Multiplex peak %d: %s, joint beta2 score=%s, joint score=%s.",
        i, row$date, fmt_num1(row$multiplex_joint_beta2_score), fmt_num1(row$multiplex_joint_score)
      ))
    }
  }

  out_path <- file.path(joint_output_dir, "two_asset_system_summary.md")
  write_lines_utf8(lines, out_path)
  invisible(out_path)
}
