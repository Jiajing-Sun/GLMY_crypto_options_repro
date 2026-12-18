source(file.path(dirname(normalizePath(sub("^--file=", "", grep("^--file=", gsub("~+~", " ", commandArgs(FALSE), fixed = TRUE), value = TRUE)[1]), winslash = "/", mustWork = TRUE)), "runner_bootstrap.R"))
resolve_analysis_root <- function() {
  args_full <- gsub("~+~", " ", commandArgs(trailingOnly = FALSE), fixed = TRUE)
  file_arg <- grep("^--file=", args_full, value = TRUE)
  if (length(file_arg) >= 1L) {
    return(normalizePath(file.path(dirname(sub("^--file=", "", file_arg[1L])), ".."), winslash = "/", mustWork = TRUE))
  }
  normalizePath(getwd(), winslash = "/", mustWork = TRUE)
}
root <- resolve_analysis_root()
suppressPackageStartupMessages({
  library(data.table)
  library(igraph)
  library(ggplot2)
  library(ggraph)
  library(patchwork)
})
if (requireNamespace("showtext", quietly = TRUE)) {
  showtext::showtext_auto(TRUE)
}
source(file.path(root, "R", "common.R"))
fig_dir <- file.path(root, "figures")
diag_dir <- file.path(root, "outputs", "event_backbone_diagnostics")
dir.create(fig_dir, recursive = TRUE, showWarnings = FALSE)
btc_bundle <- readRDS(file.path(root, "cache", "btc_validated", "analysis_bundle_dual_graphs.rds"))
eth_bundle <- readRDS(file.path(root, "cache", "eth_validated", "analysis_bundle_dual_graphs.rds"))
q75 <- fread(file.path(diag_dir, "event_snapshot_q75_betti_values.csv"))
q75[, event_date := as.Date(event_date)]
family_label <- c(iv_spillover = "IV", flow_pressure = "Flow")
family_long <- c(iv_spillover = "IV-spillover", flow_pressure = "Flow-pressure")
expiry_levels <- c("0-7d", "7-30d", "30-90d", "90-180d", "180-365d", "365d+")
mny_levels <- c("ATM", "Near", "OTM", "Far")
type_levels <- c("C", "P")
expiry_cols <- c(
  "0-7d" = "#8DD3C7", "7-30d" = "#FFFFB3", "30-90d" = "#BEBADA",
  "90-180d" = "#FB8072", "180-365d" = "#80B1D3", "365d+" = "#FDB462"
)
sign_cols <- c(Positive = "#0F766E", Negative = "#B45309")
mny_cols <- c(ATM = "#1B9E77", Near = "#D95F02", OTM = "#7570B3", Far = "#E7298A")
get_network <- function(asset, family) {
  bundle <- if (asset == "BTC") btc_bundle else eth_bundle
  bundle$network_map[[family]]
}
nearest_network_index <- function(date_value, network_dates) {
  which.min(abs(as.numeric(as.Date(network_dates) - as.Date(date_value))))
}
short_node_label <- function(node_meta) {
  expiry_code <- c(
    "0-7d" = "0-7", "7-30d" = "7-30", "30-90d" = "30-90",
    "90-180d" = "90-180", "180-365d" = "180-365", "365d+" = "365+"
  )
  mny_code <- c(ATM = "A", Near = "N", OTM = "O", Far = "F")
  node_meta[, short_label := paste0(
    expiry_code[as.character(expiry_bucket)],
    "/",
    mny_code[as.character(mny_bucket)],
    cp_flag
  )]
  node_meta
}
strong_edges <- function(asset, family, target_date, q = 0.75) {
  net <- get_network(asset, family)
  idx <- nearest_network_index(target_date, net$network_dates)
  W <- net$W_list[[idx]]
  S <- net$sign_list[[idx]]
  vals <- W[row(W) != col(W) & is.finite(W) & W > 0]
  threshold <- if (length(vals)) as.numeric(stats::quantile(vals, q, na.rm = TRUE)) else Inf
  edge_idx <- which(W >= threshold & row(W) != col(W), arr.ind = TRUE)
  meta <- as.data.table(net$node_meta)
  if (!nrow(edge_idx)) {
    return(list(edges = data.table(), meta = meta, window_date = as.Date(net$network_dates[idx]), lambda = threshold))
  }
  ed <- data.table(
    from = rownames(W)[edge_idx[, 1L]],
    to = colnames(W)[edge_idx[, 2L]],
    weight = as.numeric(W[edge_idx]),
    edge_sign = ifelse(S[edge_idx] >= 0, "Positive", "Negative")
  )
  setorder(ed, -weight)
  list(edges = ed, meta = meta, window_date = as.Date(net$network_dates[idx]), lambda = threshold)
}
panels <- data.table(
  event_id = c("E017", "E022", "E024", "E027"),
  date = as.Date(c("2022-11-01", "2024-01-10", "2024-03-01", "2026-05-26")),
  event_title = c(
    "FTX early pressure",
    "Spot Bitcoin ETF approval",
    "BTC post-ETF repricing",
    "BTC–ETH synchronized window"
  ),
  asset = c("BTC", "ETH", "BTC", "ETH"),
  family = c("flow_pressure", "flow_pressure", "iv_spillover", "flow_pressure")
)
plot_event_panel <- function(row, edge_weight_limits = NULL, panel_label = "") {
  item <- strong_edges(row$asset, row$family, row$date, q = 0.75)
  ed_all <- item$edges
  ed <- ed_all[seq_len(min(.N, 34L))]
  meta <- short_node_label(copy(item$meta))
  meta[, expiry_bucket := factor(as.character(expiry_bucket), levels = expiry_levels)]
  meta[, mny_bucket := factor(as.character(mny_bucket), levels = mny_levels)]
  meta[, cp_flag := factor(as.character(cp_flag), levels = type_levels)]
  g <- graph_from_data_frame(
    ed[, .(from, to, weight, edge_sign = factor(edge_sign, levels = c("Negative", "Positive")))],
    directed = TRUE,
    vertices = meta[, .(name = node)]
  )
  meta_lookup <- meta[match(V(g)$name, meta$node)]
  V(g)$expiry_bucket <- meta_lookup$expiry_bucket
  V(g)$mny_bucket <- meta_lookup$mny_bucket
  V(g)$cp_flag <- meta_lookup$cp_flag
  V(g)$short_label <- meta_lookup$short_label
  stats_family <- if (row$family == "iv_spillover") "IV" else "Flow"
  stats <- q75[event_id == row$event_id & asset == row$asset & family == stats_family]
  diag_label_math <- sprintf(
    "paste(lambda, \"=%.2f; E=%d; \", beta, \"=(%d,%d,%d)\")",
    stats$lambda_value, stats$edge_count, stats$beta0, stats$beta1, stats$beta2
  )
  diag_label_text <- sprintf(
    "Neg=%.2f; Jac=%.2f",
    stats$negative_edge_share, stats$jaccard_vs_prior30d
  )
  p <- ggraph(g, layout = "circle") +
    geom_edge_link(
      aes(width = weight, color = edge_sign),
      alpha = 0.76,
      arrow = grid::arrow(length = grid::unit(2.6, "mm"), type = "closed"),
      end_cap = circle(2.1, "mm")
    ) +
    scale_edge_width(
      name = "Weight",
      range = c(0.28, 1.35),
      limits = edge_weight_limits,
      guide = guide_legend(order = 4)
    ) +
    scale_edge_color_manual(
      name = "Edge sign",
      values = c(Positive = market_palette[["teal"]], Negative = market_palette[["rust"]]),
      limits = c("Negative", "Positive"),
      breaks = c("Negative", "Positive"),
      drop = FALSE,
      guide = guide_legend(order = 5)
    ) +
    geom_node_point(
      aes(fill = expiry_bucket, color = mny_bucket, shape = cp_flag),
      size = 3.45,
      stroke = 0.80
    ) +
    geom_node_text(
      aes(label = short_label),
      family = "sans",
      size = 2.35,
      repel = TRUE,
      max.overlaps = Inf,
      point.padding = grid::unit(0.06, "lines"),
      box.padding = grid::unit(0.16, "lines"),
      min.segment.length = 0,
      segment.size = 0.16,
      segment.alpha = 0.30,
      force = 1.35,
      color = market_palette[["navy"]]
    ) +
    annotate(
      "text",
      x = -1.30,
      y = -1.23,
      label = diag_label_math,
      parse = TRUE,
      hjust = 0,
      vjust = 0,
      family = "sans",
      size = 2.45,
      color = "#8B0000"
    ) +
    annotate(
      "text",
      x = -1.30,
      y = 1.24,
      label = panel_label,
      hjust = 0,
      vjust = 1,
      family = "sans",
      fontface = "plain",
      size = 7.2,
      color = "#111111"
    ) +
    annotate(
      "text",
      x = -1.30,
      y = -1.34,
      label = diag_label_text,
      hjust = 0,
      vjust = 0,
      family = "sans",
      size = 2.45,
      color = "#8B0000"
    ) +
    scale_fill_manual(
      name = "Expiry",
      values = expiry_cols,
      limits = expiry_levels,
      drop = FALSE,
      guide = guide_legend(order = 1, override.aes = list(shape = 21, color = "#5B6770"))
    ) +
    scale_color_manual(
      name = "Moneyness",
      values = mny_cols,
      limits = mny_levels,
      drop = FALSE,
      guide = guide_legend(order = 2, override.aes = list(shape = 21, fill = "white"))
    ) +
    scale_shape_manual(
      name = "Type",
      values = c(C = 21, P = 22),
      limits = type_levels,
      labels = c(C = "Call", P = "Put"),
      drop = FALSE,
      guide = guide_legend(order = 3, override.aes = list(fill = "grey85", color = "#333333"))
    ) +
    coord_equal(xlim = c(-1.36, 1.36), ylim = c(-1.42, 1.32), clip = "off") +
    theme_market(base_size = 16) +
    theme(
      axis.text = element_blank(),
      axis.title = element_blank(),
      axis.ticks = element_blank(),
      panel.grid = element_blank(),
      legend.position = "none",
      plot.margin = margin(7, 28, 9, 18)
    )
  p
}
network_snapshot_legend <- function(edge_weight_limits = NULL) {
  label_color <- "#111111"
  heading_dt <- data.table(
    label = c("Expiry", "Moneyness", "Type", "Weight", "Edge sign"),
    y = c(0.975, 0.715, 0.525, 0.405, 0.220)
  )
  expiry_dt <- data.table(
    label = names(expiry_cols),
    y = seq(0.94, by = -0.035, length.out = length(expiry_cols)),
    fill = unname(expiry_cols)
  )
  mny_dt <- data.table(
    label = names(mny_cols),
    y = seq(0.680, by = -0.035, length.out = length(mny_cols)),
    color = unname(mny_cols)
  )
  type_dt <- data.table(label = c("Call", "Put"), y = c(0.490, 0.455), shape = c(21, 22))
  max_weight <- if (!is.null(edge_weight_limits) && length(edge_weight_limits) >= 2L && is.finite(edge_weight_limits[2L])) edge_weight_limits[2L] else 1
  weight_values <- unique(round(seq(0, max_weight, length.out = 4L), 1))
  weight_dt <- data.table(
    label = format(weight_values, trim = TRUE, scientific = FALSE),
    y = seq(0.370, by = -0.035, length.out = length(weight_values)),
    linewidth = scales::rescale(weight_values, to = c(0.28, 1.35), from = c(0, max_weight))
  )
  sign_dt <- data.table(
    label = c("Negative", "Positive"),
    y = c(0.180, 0.145),
    color = c(market_palette[["rust"]], market_palette[["teal"]])
  )
  ggplot() +
    geom_text(data = heading_dt, aes(x = 0.06, y = y, label = label), hjust = 0, family = "sans", fontface = "plain", size = 4.70, color = label_color) +
    geom_point(data = expiry_dt, aes(x = 0.18, y = y), shape = 21, size = 4.0, stroke = 0.8, fill = expiry_dt$fill, color = "#5B6770") +
    geom_text(data = expiry_dt, aes(x = 0.34, y = y, label = label), hjust = 0, family = "sans", size = 3.75, color = label_color) +
    geom_point(data = mny_dt, aes(x = 0.18, y = y), shape = 21, size = 4.0, stroke = 1.0, fill = "white", color = mny_dt$color) +
    geom_text(data = mny_dt, aes(x = 0.34, y = y, label = label), hjust = 0, family = "sans", size = 3.75, color = label_color) +
    geom_point(data = type_dt, aes(x = 0.18, y = y, shape = label), size = 4.0, stroke = 0.95, fill = "grey85", color = "#333333", show.legend = FALSE) +
    scale_shape_manual(values = c(Call = 21, Put = 22)) +
    geom_text(data = type_dt, aes(x = 0.34, y = y, label = label), hjust = 0, family = "sans", size = 3.75, color = label_color) +
    geom_segment(data = weight_dt, aes(x = 0.10, xend = 0.28, y = y, yend = y, linewidth = linewidth), color = "#252525", arrow = grid::arrow(length = grid::unit(2.3, "mm"), type = "closed"), lineend = "round", show.legend = FALSE) +
    geom_text(data = weight_dt, aes(x = 0.42, y = y, label = label), hjust = 0, family = "sans", size = 3.60, color = label_color) +
    geom_segment(data = sign_dt, aes(x = 0.10, xend = 0.28, y = y, yend = y, color = label), linewidth = 1.05, arrow = grid::arrow(length = grid::unit(2.3, "mm"), type = "closed"), lineend = "round", show.legend = FALSE) +
    scale_color_manual(values = c(Negative = market_palette[["rust"]], Positive = market_palette[["teal"]])) +
    geom_text(data = sign_dt, aes(x = 0.34, y = y, label = label), hjust = 0, family = "sans", size = 3.75, color = label_color) +
    scale_linewidth_identity() +
    coord_cartesian(xlim = c(0, 1), ylim = c(0.10, 1), clip = "off") +
    theme_void() +
    theme(plot.margin = margin(4, 4, 4, 4))
}
edge_limits <- {
  vals <- unlist(lapply(seq_len(nrow(panels)), function(i) strong_edges(panels$asset[i], panels$family[i], panels$date[i], q = 0.75)$edges$weight))
  vals <- vals[is.finite(vals) & vals > 0]
  if (length(vals)) c(0, max(vals, na.rm = TRUE)) else c(0, 1)
}
panel_plots <- lapply(seq_len(nrow(panels)), function(i) {
  plot_event_panel(panels[i], edge_weight_limits = edge_limits, panel_label = LETTERS[i])
})
fig_panels <- wrap_plots(panel_plots, ncol = 2)
fig <- wrap_plots(
  list(fig_panels, network_snapshot_legend(edge_limits)),
  ncol = 2,
  widths = c(1, 0.17)
)
ggsave(file.path(fig_dir, "Fig9_event_anatomy.png"), fig, width = 10.8, height = 8.3, dpi = 360, bg = "white")
ggsave(file.path(fig_dir, "Fig9_event_anatomy.pdf"), fig, width = 10.8, height = 8.3, bg = "white")
message("Wrote ", file.path(fig_dir, "Fig9_event_anatomy.png"))
