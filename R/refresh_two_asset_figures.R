
resolve_two_asset_figure_root <- function() {
  env_root <- Sys.getenv("DERIBIT_ANALYSIS_ROOT", unset = "")
  if (nzchar(env_root) && dir.exists(env_root)) {
    return(normalizePath(env_root, winslash = "/", mustWork = TRUE))
  }
  wd <- normalizePath(getwd(), winslash = "/", mustWork = TRUE)
  if (dir.exists(file.path(wd, "R"))) return(wd)
  stop("Could not resolve analysis root for refresh_two_asset_figures.R")
}

.two_asset_figure_root <- resolve_two_asset_figure_root()
source(file.path(.two_asset_figure_root, "R", "common.R"))

theme_pnas_figure <- function(base_size = 16) {
  theme_market(base_size = base_size) +
    ggplot2::theme(
      text = ggplot2::element_text(family = "sans", color = "#111111"),
      axis.title = ggplot2::element_text(family = "sans", color = "#111111", size = base_size + 1),
      axis.text = ggplot2::element_text(family = "sans", color = "#111111", size = base_size - 1),
      legend.text = ggplot2::element_text(family = "sans", color = "#111111", size = base_size - 2),
      legend.title = ggplot2::element_text(family = "sans", color = "#111111", face = "plain", size = base_size - 1),
      strip.text = ggplot2::element_text(family = "sans", face = "plain", color = "#111111", size = base_size),
      panel.grid.major = ggplot2::element_line(color = "#D7D7D7", linewidth = 0.32),
      axis.line = ggplot2::element_line(color = "#6F6F6F", linewidth = 0.35),
      plot.title = ggplot2::element_text(family = "sans", face = "plain", color = "#111111"),
      plot.subtitle = ggplot2::element_text(family = "sans", color = "#555555")
    )
}

refresh_two_asset_figures <- function(config) {
  require_local_packages(c("data.table", "ggplot2", "patchwork"))
  suppressPackageStartupMessages(library(data.table))
  if (requireNamespace("showtext", quietly = TRUE)) {
    showtext::showtext_auto(TRUE)
  }

  panel_path <- file.path(config$output_dir, "two_asset_category_panel.csv")
  bridge_path <- file.path(config$output_dir, "two_asset_bridge_summary.csv")
  multiplex_path <- file.path(config$output_dir, "two_asset_multiplex_summary.csv")
  if (!file.exists(panel_path) || !file.exists(bridge_path) || !file.exists(multiplex_path)) {
    stop("Missing two-asset outputs. Run run_two_asset_system_extension.R first.")
  }

  common_panel <- data.table::fread(panel_path)
  bridge_summary <- data.table::fread(bridge_path)
  multiplex_summary <- data.table::fread(multiplex_path)

  common_panel[, date := as.Date(date)]
  bridge_summary[, date := as.Date(date)]
  multiplex_summary[, date := as.Date(date)]
  if (has_end_date(config)) {
    common_panel <- filter_dt_to_end_date(common_panel, config$end_date)
    bridge_summary <- filter_dt_to_end_date(bridge_summary, config$end_date)
    multiplex_summary <- filter_dt_to_end_date(multiplex_summary, config$end_date)
  }

  category_order <- c("quiet", "BTC-only", "ETH-only", "synchronized")
  common_panel[, category := factor(as.character(category), levels = category_order)]
  category_summary <- common_panel[, .(
    n_windows = .N,
    mean_btc_future_min_drawdown30 = mean(btc_future_min_drawdown30, na.rm = TRUE),
    mean_eth_future_min_drawdown30 = mean(eth_future_min_drawdown30, na.rm = TRUE)
  ), by = .(category)]
  category_summary[, category := factor(as.character(category), levels = category_order)]

  aligned_panel <- data.table::copy(common_panel[is.finite(stablecoin_stress_z) & is.finite(market_stress_index)])
  aligned_panel[, category := factor(as.character(category), levels = category_order)]
  aligned_summary <- aligned_panel[, .(
    n_windows = .N,
    mean_btc_future_min_drawdown30 = mean(btc_future_min_drawdown30, na.rm = TRUE),
    mean_eth_future_min_drawdown30 = mean(eth_future_min_drawdown30, na.rm = TRUE),
    mean_stablecoin_stress = mean(stablecoin_stress_z, na.rm = TRUE),
    mean_market_stress = mean(market_stress_index, na.rm = TRUE)
  ), by = .(category)]
  aligned_summary[, category := factor(as.character(category), levels = category_order)]

  category_palette <- c(
    "quiet" = "#D9E1EA",
    "BTC-only" = market_palette[["rust"]],
    "ETH-only" = market_palette[["teal"]],
    "synchronized" = market_palette[["gold"]]
  )
  panel_tag_theme <- ggplot2::theme(
    plot.tag = ggplot2::element_text(
      family = "sans",
      face = "plain",
      size = 18,
      color = "#111111"
    ),
    plot.tag.position = c(0.005, 0.995)
  )
  add_panel_title <- function(plot, label) {
    plot +
      ggplot2::labs(title = label) +
      ggplot2::theme(
        plot.title = ggplot2::element_text(
          family = "sans",
          face = "plain",
          size = 20,
          color = "#111111",
          hjust = 0,
          margin = ggplot2::margin(0, 0, 6, 0)
        ),
        plot.title.position = "panel"
      )
  }
  theme_pnas_figure <- function(base_size = 16) {
    theme_market(base_size = base_size) +
      ggplot2::theme(
        text = ggplot2::element_text(family = "sans", color = "#111111"),
        axis.title = ggplot2::element_text(family = "sans", color = "#111111", size = base_size + 1),
        axis.text = ggplot2::element_text(family = "sans", color = "#111111", size = base_size - 1),
        legend.text = ggplot2::element_text(family = "sans", color = "#111111", size = base_size - 2),
        legend.title = ggplot2::element_text(family = "sans", color = "#111111", face = "plain", size = base_size - 1),
        strip.text = ggplot2::element_text(family = "sans", face = "plain", color = "#111111", size = base_size),
        panel.grid.major = ggplot2::element_line(color = "#D7D7D7", linewidth = 0.32),
        axis.line = ggplot2::element_line(color = "#6F6F6F", linewidth = 0.35),
        plot.title = ggplot2::element_text(family = "sans", face = "plain", color = "#111111"),
        plot.subtitle = ggplot2::element_text(family = "sans", color = "#555555")
      )
  }

  score_range <- range(c(common_panel$btc_joint_score, common_panel$eth_joint_score), na.rm = TRUE)
  score_band_y <- score_range[1] - 0.55
  p_scores <- ggplot2::ggplot(common_panel, ggplot2::aes(x = date)) +
    ggplot2::geom_tile(
      ggplot2::aes(y = score_band_y, fill = category),
      height = 0.28,
      width = 2.8,
      alpha = 0.85
    ) +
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
    ggplot2::scale_fill_manual(values = category_palette, drop = FALSE) +
    ggplot2::labs(
      x = NULL,
      y = "Joint topology score",
      color = "Market",
      fill = "Regime"
    ) +
    ggplot2::scale_y_continuous(limits = c(score_band_y - 0.18, score_range[2] + 0.35)) +
    theme_pnas_figure(base_size = 16)

  aligned_range <- range(c(aligned_panel$btc_joint_score, aligned_panel$eth_joint_score), na.rm = TRUE)
  aligned_band_y <- aligned_range[1] - 0.55
  p_external_scores <- ggplot2::ggplot(aligned_panel, ggplot2::aes(x = date)) +
    ggplot2::geom_tile(
      ggplot2::aes(y = aligned_band_y, fill = category),
      height = 0.28,
      width = 2.8,
      alpha = 0.85
    ) +
    ggplot2::geom_line(ggplot2::aes(y = btc_joint_score, color = "BTC"), linewidth = 0.8) +
    ggplot2::geom_line(ggplot2::aes(y = eth_joint_score, color = "ETH"), linewidth = 0.8) +
    ggplot2::geom_vline(
      data = aligned_panel[category == "synchronized"],
      ggplot2::aes(xintercept = date),
      color = market_palette[["gold"]],
      alpha = 0.16,
      linewidth = 0.45
    ) +
    ggplot2::scale_color_manual(values = c(BTC = market_palette[["rust"]], ETH = market_palette[["teal"]])) +
    ggplot2::scale_fill_manual(values = category_palette, drop = FALSE) +
    ggplot2::labs(
      x = NULL,
      y = "Joint topology score",
      color = "Market",
      fill = "Regime"
    ) +
    ggplot2::scale_y_continuous(limits = c(aligned_band_y - 0.18, aligned_range[2] + 0.35)) +
    theme_pnas_figure(base_size = 16)

  aligned_drawdown <- data.table::melt(
    aligned_summary,
    id.vars = "category",
    measure.vars = c("mean_btc_future_min_drawdown30", "mean_eth_future_min_drawdown30"),
    variable.name = "asset",
    value.name = "mean_future_min_drawdown30"
  )
  aligned_drawdown[, asset := data.table::fifelse(
    asset == "mean_btc_future_min_drawdown30", "BTC", "ETH"
  )]
  p_external_drawdown <- ggplot2::ggplot(
    aligned_drawdown,
    ggplot2::aes(x = category, y = mean_future_min_drawdown30, fill = asset)
  ) +
    ggplot2::geom_col(position = "dodge", width = 0.72) +
    ggplot2::scale_x_discrete(labels = c(
      quiet = "quiet",
      `BTC-only` = "BTC-\nonly",
      `ETH-only` = "ETH-\nonly",
      synchronized = "sync."
    )) +
    ggplot2::scale_fill_manual(values = c(BTC = market_palette[["rust"]], ETH = market_palette[["teal"]])) +
    ggplot2::labs(
      x = NULL,
      y = "30-day min. drawdown",
      fill = NULL
    ) +
    ggplot2::scale_y_continuous(limits = c(NA, 0.08)) +
    theme_pnas_figure(base_size = 13) +
    ggplot2::theme(plot.margin = ggplot2::margin(10, 10, 6, 18))

  aligned_external <- data.table::melt(
    aligned_summary,
    id.vars = "category",
    measure.vars = c("mean_stablecoin_stress", "mean_market_stress"),
    variable.name = "series",
    value.name = "mean_value"
  )
  aligned_external[, series := data.table::fifelse(
    series == "mean_stablecoin_stress", "Stablecoin stress", "Broader-market stress"
  )]
  p_external_states <- ggplot2::ggplot(
    aligned_external,
    ggplot2::aes(x = category, y = mean_value, fill = series)
  ) +
    ggplot2::geom_col(position = "dodge", width = 0.72) +
    ggplot2::scale_x_discrete(labels = c(
      quiet = "quiet",
      `BTC-only` = "BTC-\nonly",
      `ETH-only` = "ETH-\nonly",
      synchronized = "sync."
    )) +
    ggplot2::scale_fill_manual(values = c(
      "Stablecoin stress" = market_palette[["gold"]],
      "Broader-market stress" = market_palette[["navy"]]
    )) +
    ggplot2::labs(
      x = NULL,
      y = "Stress z-score",
      fill = NULL
    ) +
    ggplot2::scale_y_continuous(limits = c(NA, 0.14)) +
    theme_pnas_figure(base_size = 13) +
    ggplot2::theme(plot.margin = ggplot2::margin(10, 10, 6, 18))

  fig_external <- (p_external_scores) / (p_external_drawdown + p_external_states + patchwork::plot_layout(guides = "collect")) +
    patchwork::plot_layout(heights = c(1.35, 1))
  fig_external_bars <- ((p_external_drawdown + p_external_states) +
    patchwork::plot_layout(guides = "collect") +
    patchwork::plot_annotation(tag_levels = "A")) &
    ggplot2::theme(
      legend.position = "bottom",
      legend.direction = "horizontal",
      legend.box = "horizontal",
      legend.box.just = "center"
    ) & panel_tag_theme

  drawdown_bar <- data.table::melt(
    category_summary,
    id.vars = "category",
    measure.vars = c("mean_btc_future_min_drawdown30", "mean_eth_future_min_drawdown30"),
    variable.name = "asset",
    value.name = "mean_future_min_drawdown30"
  )
  drawdown_bar[, asset := data.table::fifelse(
    asset == "mean_btc_future_min_drawdown30", "BTC", "ETH"
  )]
  p_drawdown <- ggplot2::ggplot(drawdown_bar, ggplot2::aes(x = category, y = mean_future_min_drawdown30, fill = asset)) +
    ggplot2::geom_col(position = "dodge", width = 0.72) +
    ggplot2::scale_fill_manual(values = c(BTC = market_palette[["rust"]], ETH = market_palette[["teal"]])) +
    ggplot2::labs(
      x = NULL,
      y = "Mean future 30-day min. drawdown",
      fill = NULL
    ) +
    ggplot2::scale_y_continuous(limits = c(NA, 0.08)) +
    theme_pnas_figure(base_size = 16)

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
      x = NULL,
      y = "Bridge asymmetry",
      color = NULL
    ) +
    theme_pnas_figure(base_size = 16)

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
      x = NULL,
      y = "Value",
      color = NULL
    ) +
    theme_pnas_figure(base_size = 16)

  fig_compare <- ((p_scores / p_drawdown) +
    patchwork::plot_layout(heights = c(1.4, 1), guides = "collect") +
    patchwork::plot_annotation(tag_levels = "A")) & panel_tag_theme
  fig_bridge <- ((p_bridge / p_cycle) +
    patchwork::plot_layout(heights = c(1, 1), guides = "collect") +
    patchwork::plot_annotation(tag_levels = "A")) & panel_tag_theme

  ggplot2::ggsave(file.path(config$figure_dir, "Fig9_two_asset_joint_bursts.png"), fig_compare, width = 10.6, height = 7.0, dpi = 360, bg = "white")
  ggplot2::ggsave(file.path(config$figure_dir, "Fig9_two_asset_joint_bursts.pdf"), fig_compare, width = 10.6, height = 7.0, bg = "white")
  ggplot2::ggsave(file.path(config$figure_dir, "Fig10_two_asset_multiplex_bridge.png"), fig_bridge, width = 10.6, height = 7.0, dpi = 360, bg = "white")
  ggplot2::ggsave(file.path(config$figure_dir, "Fig10_two_asset_multiplex_bridge.pdf"), fig_bridge, width = 10.6, height = 7.0, bg = "white")
  ggplot2::ggsave(file.path(config$figure_dir, "Fig11_two_asset_external_validation.png"), fig_external, width = 10.6, height = 7.0, dpi = 360, bg = "white")
  ggplot2::ggsave(file.path(config$figure_dir, "Fig11_two_asset_external_validation.pdf"), fig_external, width = 10.6, height = 7.0, bg = "white")
  ggplot2::ggsave(file.path(config$figure_dir, "Fig11_two_asset_external_validation_bars_only.png"), fig_external_bars, width = 10.6, height = 4.5, dpi = 360, bg = "white")
  ggplot2::ggsave(file.path(config$figure_dir, "Fig11_two_asset_external_validation_bars_only.pdf"), fig_external_bars, width = 10.6, height = 4.5, bg = "white")

  refresh_two_market_beta2_figure(config)

  invisible(list(fig_compare = fig_compare, fig_bridge = fig_bridge, fig_external = fig_external))
}

refresh_two_market_beta2_figure <- function(config) {
  btc_joint_path <- file.path(config$analysis_root, "outputs", "higher_order_joint_beta2_summary.csv")
  eth_joint_path <- file.path(config$analysis_root, "outputs", "eth", "higher_order_joint_beta2_summary.csv")
  needed <- c(btc_joint_path, eth_joint_path)
  if (!all(file.exists(needed))) {
    warning("Skipping two-market beta2 figure because one or more beta2 outputs are missing.")
    return(invisible(NULL))
  }

  read_component_from_joint <- function(path, market) {
    dt <- data.table::fread(path)
    dt[, date := as.Date(date)]
    required <- c("date", "iv_spillover", "flow_pressure")
    missing <- setdiff(required, names(dt))
    if (length(missing)) {
      stop(sprintf("Missing beta2 columns in %s: %s", path, paste(missing, collapse = ", ")))
    }
    out <- data.table::melt(
      dt[, .(date, iv_spillover, flow_pressure)],
      id.vars = "date",
      variable.name = "family",
      value.name = "value"
    )
    out[, market := market]
    out[]
  }
  read_joint <- function(path, market) {
    dt <- data.table::fread(path)
    dt[, date := as.Date(date)]
    dt[, market := market]
    dt
  }

  beta2_components <- data.table::rbindlist(list(
    read_component_from_joint(btc_joint_path, "BTC"),
    read_component_from_joint(eth_joint_path, "ETH")
  ), use.names = TRUE, fill = TRUE)
  joint_all <- data.table::rbindlist(list(
    read_joint(btc_joint_path, "BTC"),
    read_joint(eth_joint_path, "ETH")
  ), use.names = TRUE, fill = TRUE)

  if (has_end_date(config)) {
    beta2_components <- filter_dt_to_end_date(beta2_components, config$end_date)
    joint_all <- filter_dt_to_end_date(joint_all, config$end_date)
  }

  if (!nrow(beta2_components) || !"joint_beta2_score" %in% names(joint_all)) {
    warning("Skipping two-market beta2 figure because beta2 columns are unavailable.")
    return(invisible(NULL))
  }

  beta2_components[, z_value := {
    s <- stats::sd(value, na.rm = TRUE)
    m <- mean(value, na.rm = TRUE)
    if (is.finite(s) && s > 0 && is.finite(m)) as.numeric((value - m) / s) else rep(0, .N)
  }, by = .(market, family)]
  beta2_components[, family_label := factor(
    data.table::fifelse(family == "iv_spillover", "IV-spillover", "Flow-pressure"),
    levels = c("IV-spillover", "Flow-pressure")
  )]

  beta2_panel_header <- function(plot, panel_label, title_label, title_hjust = 0.5, separate_title = FALSE) {
    label_panel <- ggplot2::ggplot() +
      ggplot2::annotate(
        "text",
        x = 0.50,
        y = 0.98,
        label = panel_label,
        hjust = 0.5,
        vjust = 1,
        family = "sans",
        fontface = "plain",
        size = 7.2,
        color = "#111111"
      ) +
      ggplot2::coord_cartesian(xlim = c(0, 1), ylim = c(0, 1), clip = "off") +
      ggplot2::theme_void()
    if (!is.null(title_label) && nzchar(title_label) && isTRUE(separate_title)) {
      title_panel <- ggplot2::ggplot() +
        ggplot2::annotate(
          "text",
          x = 0.50,
          y = 0.50,
          label = title_label,
          hjust = 0.5,
          vjust = 0.5,
          family = "sans",
          fontface = "plain",
          size = 5.7,
          color = "#111111"
        ) +
        ggplot2::coord_cartesian(xlim = c(0, 1), ylim = c(0, 1), clip = "off") +
        ggplot2::theme_void() +
        ggplot2::theme(plot.margin = ggplot2::margin(0, 0, 0, 0))
      body_panel <- patchwork::wrap_plots(label_panel, plot, ncol = 2, widths = c(0.055, 1))
      return(patchwork::wrap_plots(title_panel, body_panel, ncol = 1, heights = c(0.18, 1)))
    }
    titled_plot <- plot
    if (!is.null(title_label) && nzchar(title_label)) {
      titled_plot <- titled_plot +
        ggplot2::labs(title = title_label) +
        ggplot2::theme(
          plot.title = ggplot2::element_text(
          family = "sans",
          face = "plain",
          size = 16,
          color = "#111111",
          hjust = title_hjust,
          margin = ggplot2::margin(0, 0, 4, 0)
        ),
          plot.title.position = "plot"
        )
    }
    patchwork::wrap_plots(label_panel, titled_plot, ncol = 2, widths = c(0.055, 1))
  }

  make_component_panel <- function(market_name) {
    market_dt <- beta2_components[market == market_name]
    ggplot2::ggplot(market_dt, ggplot2::aes(x = date, y = z_value, color = family_label)) +
      ggplot2::geom_hline(yintercept = 0, color = "#b0b8c2", linewidth = 0.35) +
      ggplot2::geom_line(linewidth = 0.72, alpha = 0.9) +
      ggplot2::facet_wrap(~family_label, ncol = 2, scales = "free_y") +
      ggplot2::scale_color_manual(values = c(
        "IV-spillover" = market_palette[["rust"]],
        "Flow-pressure" = market_palette[["teal"]]
      ), drop = FALSE) +
      ggplot2::labs(
        x = NULL,
        y = "Beta2 z-score",
        color = NULL
      ) +
      theme_pnas_figure(16) +
      ggplot2::theme(
        legend.position = "none",
        strip.text = ggplot2::element_text(family = "sans", size = 15, face = "plain", color = "#111111")
      )
  }

  joint_all[, burst_cutoff := stats::quantile(joint_beta2_score, 0.90, na.rm = TRUE), by = market]
  p_joint <- ggplot2::ggplot(joint_all, ggplot2::aes(x = date, y = joint_beta2_score, color = market)) +
    ggplot2::geom_hline(data = unique(joint_all[, .(market, burst_cutoff)]), ggplot2::aes(yintercept = burst_cutoff, color = market), linetype = "dashed", linewidth = 0.55, alpha = 0.75) +
    ggplot2::geom_line(linewidth = 0.82) +
    ggplot2::scale_color_manual(values = c(BTC = market_palette[["rust"]], ETH = market_palette[["teal"]])) +
    ggplot2::labs(
      x = NULL,
      y = "Joint beta2 score",
      color = NULL
    ) +
    theme_pnas_figure(16)

  fig_beta2 <- patchwork::wrap_plots(
    list(
      beta2_panel_header(make_component_panel("BTC"), "A", "BTC"),
      beta2_panel_header(make_component_panel("ETH"), "B", "ETH"),
      patchwork::plot_spacer(),
      beta2_panel_header(p_joint, "C", "Joint BTC and ETH", separate_title = TRUE)
    ),
    ncol = 1,
    heights = c(1.12, 1.12, 0.08, 1.35)
  )
  ggplot2::ggsave(file.path(config$analysis_root, "figures", "Fig6_higher_order_beta2_time_series.png"), fig_beta2, width = 10.6, height = 8.1, dpi = 360, bg = "white")
  ggplot2::ggsave(file.path(config$analysis_root, "figures", "Fig6_higher_order_beta2_time_series.pdf"), fig_beta2, width = 10.6, height = 8.1, bg = "white")

  invisible(fig_beta2)
}
