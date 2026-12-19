# Plotting helpers retained from the archived GLMY analysis.
# The export keeps the original graph geoms, thresholds, plots and frame manifests.
# The movie runner supplies the validated inputs, palette and typography.

short_node_label <- function(node_meta) {
    node_meta[, `:=`(short_label, paste(expiry_bucket, substr(mny_bucket, 1, 1), cp_flag, sep = "-"))]
    node_meta
}

plot_snapshot_graph <- function(W, S, node_meta, title_text, lambda_override = NULL, edge_weight_limits = NULL) {
    expiry_levels <- c("0-7d", "7-30d", "30-90d", "90-180d", "180-365d", "365d+")
    mny_levels <- c("ATM", "Near", "OTM", "Far")
    type_levels <- c("C", "P")
    expiry_palette <- c(`0-7d` = "#8DD3C7", `7-30d` = "#FFFFB3", `30-90d` = "#BEBADA", `90-180d` = "#FB8072",
        `180-365d` = "#80B1D3", `365d+` = "#FDB462")
    mny_palette <- c(ATM = "#1B9E77", Near = "#D95F02", OTM = "#7570B3", Far = "#E7298A")
    node_meta <- data.table::copy(node_meta)
    node_meta <- short_node_label(node_meta)
    node_meta[, `:=`(expiry_bucket, factor(as.character(expiry_bucket), levels = expiry_levels))]
    node_meta[, `:=`(mny_bucket, factor(as.character(mny_bucket), levels = mny_levels))]
    node_meta[, `:=`(cp_flag, factor(as.character(cp_flag), levels = type_levels))]
    lambda_mid <- if (is.null(lambda_override))
        stats::quantile(W[W > 0], 0.75, na.rm = TRUE)
    else lambda_override
    idx <- which(W >= lambda_mid & row(W) != col(W), arr.ind = TRUE)
    has_edges <- nrow(idx) > 0L
    if (!has_edges) {
        g <- igraph::make_empty_graph(n = nrow(W), directed = TRUE)
        igraph::V(g)$name <- node_meta$node
    }
    else {
        edge_dt <- data.table::data.table(from = rownames(W)[idx[, 1L]], to = colnames(W)[idx[, 2L]], weight = W[idx],
            sign = factor(ifelse(S[idx] >= 0, "Positive", "Negative"), levels = c("Negative", "Positive")))
        g <- igraph::graph_from_data_frame(edge_dt, directed = TRUE, vertices = node_meta[, .(node)])
        igraph::E(g)$weight <- edge_dt$weight
        igraph::E(g)$sign <- edge_dt$sign
    }
    meta_lookup <- node_meta[match(igraph::V(g)$name, node_meta$node)]
    igraph::V(g)$expiry_bucket <- meta_lookup$expiry_bucket
    igraph::V(g)$mny_bucket <- meta_lookup$mny_bucket
    igraph::V(g)$cp_flag <- meta_lookup$cp_flag
    igraph::V(g)$short_label <- meta_lookup$short_label
    p <- ggraph::ggraph(g, layout = "circle")
    if (has_edges) {
        p <- p + ggraph::geom_edge_link(ggplot2::aes(width = weight, color = sign), alpha = 0.75, arrow = grid::arrow(length = grid::unit(2.8,
            "mm"), type = "closed"), end_cap = ggraph::circle(2.2, "mm")) + ggraph::scale_edge_width(name = "Weight",
            range = c(0.3, 1.5), limits = edge_weight_limits, guide = ggplot2::guide_legend(order = 4)) +
            ggraph::scale_edge_color_manual(name = "Edge sign", values = c(Positive = market_palette[["teal"]],
                Negative = market_palette[["rust"]]), limits = c("Negative", "Positive"), breaks = c("Negative",
                "Positive"), drop = FALSE, guide = ggplot2::guide_legend(order = 5))
    }
    p <- p + ggraph::geom_node_point(ggplot2::aes(fill = expiry_bucket, color = mny_bucket, shape = cp_flag),
        size = 3.35, stroke = 0.75) + ggplot2::geom_text(
      ggplot2::aes(x = 1.14 * x, y = 1.14 * y, label = short_label,
                   hjust = ifelse(x > 0, 0, 1)),
      family = "sans", size = 2.50, color = "black", show.legend = FALSE
    ) +
    ggplot2::scale_fill_manual(name = "Expiry", values = expiry_palette,
        limits = expiry_levels, drop = FALSE, guide = ggplot2::guide_legend(order = 1, override.aes = list(shape = 21,
            color = "#5B6770"))) + ggplot2::scale_color_manual(name = "Moneyness", values = mny_palette, limits = mny_levels,
        drop = FALSE, guide = ggplot2::guide_legend(order = 2, override.aes = list(shape = 21, fill = "white"))) +
        ggplot2::scale_shape_manual(name = "Type", values = c(C = 21, P = 22), limits = type_levels, labels = c(C = "Call",
            P = "Put"), drop = FALSE, guide = ggplot2::guide_legend(order = 3, override.aes = list(fill = "grey85",
            color = "#333333"))) + ggplot2::labs(title = title_text) + ggplot2::coord_equal(xlim = c(-1.72, 1.72), ylim = c(-1.24, 1.24), expand = FALSE, clip = "off") +
        theme_market(base_size = 10) + ggplot2::theme(axis.text = ggplot2::element_blank(), axis.title = ggplot2::element_blank(),
        axis.ticks = ggplot2::element_blank(), panel.grid.major = ggplot2::element_blank(), panel.grid.minor = ggplot2::element_blank(), legend.position = "right",
        legend.box = "vertical", legend.title = ggplot2::element_text(size = 8.2, face = "plain"), legend.text = ggplot2::element_text(size = 7.2),
        plot.title = ggplot2::element_text(size = 9.2, face = "plain", lineheight = 0.96), plot.margin = ggplot2::margin(10,
            34, 10, 22))
    p
}

network_snapshot_legend <- function(edge_weight_limits = NULL) {
    expiry_palette <- c(`0-7d` = "#8DD3C7", `7-30d` = "#FFFFB3", `30-90d` = "#BEBADA", `90-180d` = "#FB8072",
        `180-365d` = "#80B1D3", `365d+` = "#FDB462")
    mny_palette <- c(ATM = "#1B9E77", Near = "#D95F02", OTM = "#7570B3", Far = "#E7298A")
    label_color <- "black"
    heading_dt <- data.table::data.table(label = c("Expiry", "Moneyness", "Type", "Weight", "Edge sign"),
        y = c(0.975, 0.715, 0.525, 0.405, 0.22))
    expiry_dt <- data.table::data.table(label = names(expiry_palette), y = seq(0.94, by = -0.035, length.out = length(expiry_palette)),
        fill = unname(expiry_palette))
    mny_dt <- data.table::data.table(label = names(mny_palette), y = seq(0.68, by = -0.035, length.out = length(mny_palette)),
        color = unname(mny_palette))
    type_dt <- data.table::data.table(label = c("Call", "Put"), y = c(0.49, 0.455), shape = c(21, 22))
    max_weight <- if (!is.null(edge_weight_limits) && length(edge_weight_limits) >= 2L && is.finite(edge_weight_limits[2L])) {
        edge_weight_limits[2L]
    }
    else {
        1
    }
    weight_values <- unique(round(seq(0, max_weight, length.out = 4L), 1))
    weight_values <- weight_values[is.finite(weight_values)]
    weight_dt <- data.table::data.table(label = format(weight_values, trim = TRUE, scientific = FALSE), y = seq(0.37,
        by = -0.035, length.out = length(weight_values)), linewidth = scales::rescale(weight_values, to = c(0.3,
        1.5), from = c(0, max_weight)))
    sign_dt <- data.table::data.table(label = c("Negative", "Positive"), y = c(0.18, 0.145), color = c(market_palette[["rust"]],
        market_palette[["teal"]]))
    ggplot2::ggplot() + ggplot2::geom_text(data = heading_dt, ggplot2::aes(x = 0.06, y = y, label = label),
        hjust = 0, family = "sans", fontface = "plain", size = 3.2, color = label_color) + ggplot2::geom_point(data = expiry_dt,
        ggplot2::aes(x = 0.18, y = y), shape = 21, size = 3.6, stroke = 0.7, fill = expiry_dt$fill, color = "#5B6770") +
        ggplot2::geom_text(data = expiry_dt, ggplot2::aes(x = 0.34, y = y, label = label), hjust = 0, family = "sans",
            size = 2.7, color = label_color) + ggplot2::geom_point(data = mny_dt, ggplot2::aes(x = 0.18, y = y),
        shape = 21, size = 3.6, stroke = 0.9, fill = "white", color = mny_dt$color) + ggplot2::geom_text(data = mny_dt,
        ggplot2::aes(x = 0.34, y = y, label = label), hjust = 0, family = "sans", size = 2.7, color = label_color) +
        ggplot2::geom_point(data = type_dt, ggplot2::aes(x = 0.18, y = y, shape = label), size = 3.6, stroke = 0.85,
            fill = "grey85", color = "#333333", show.legend = FALSE) + ggplot2::scale_shape_manual(values = c(Call = 21,
        Put = 22)) + ggplot2::geom_text(data = type_dt, ggplot2::aes(x = 0.34, y = y, label = label), hjust = 0,
        family = "sans", size = 2.7, color = label_color) + ggplot2::geom_segment(data = weight_dt, ggplot2::aes(x = 0.1,
        xend = 0.28, y = y, yend = y, linewidth = linewidth), color = "#252525", arrow = grid::arrow(length = grid::unit(2.3,
        "mm"), type = "closed"), lineend = "round", show.legend = FALSE) + ggplot2::geom_text(data = weight_dt,
        ggplot2::aes(x = 0.42, y = y, label = label), hjust = 0, family = "sans", size = 2.55, color = label_color) +
        ggplot2::geom_segment(data = sign_dt, ggplot2::aes(x = 0.1, xend = 0.28, y = y, yend = y, color = label),
            linewidth = 1.05, arrow = grid::arrow(length = grid::unit(2.3, "mm"), type = "closed"), lineend = "round",
            show.legend = FALSE) + ggplot2::scale_color_manual(values = c(Negative = market_palette[["rust"]],
        Positive = market_palette[["teal"]])) + ggplot2::geom_text(data = sign_dt, ggplot2::aes(x = 0.34,
        y = y, label = label), hjust = 0, family = "sans", size = 2.7, color = label_color) + ggplot2::scale_linewidth_identity() +
        ggplot2::coord_cartesian(xlim = c(0, 1), ylim = c(0.1, 1), clip = "off") + ggplot2::theme_void() +
        ggplot2::theme(plot.margin = ggplot2::margin(4, 4, 4, 4))
}

family_label <- function(family) {
    switch(family, iv_spillover = "IV-spillover", flow_pressure = "Flow-pressure", family)
}

family_tfi_column <- function(family) {
    switch(family, iv_spillover = "iv_tfi", flow_pressure = "flow_tfi", stop("Unknown family: ", family))
}

family_beta2_tfi_column <- function(family) {
    switch(family, iv_spillover = "iv_beta2_tfi", flow_pressure = "flow_beta2_tfi", stop("Unknown family: ",
        family))
}

family_topology_key <- function(family) {
    switch(family, iv_spillover = "iv_spillover", flow_pressure = "flow_pressure", stop("Unknown family: ",
        family))
}

choose_lambda_levels <- function(lambda_grid) {
    if (!length(lambda_grid))
        return(numeric())
    idx <- unique(pmax(1L, pmin(length(lambda_grid), round(c(0.2, 0.5, 0.8) * (length(lambda_grid) - 1L) +
        1L))))
    lambda_grid[idx]
}

compute_edge_weight_limits <- function(network_obj) {
    vals <- unlist(lapply(network_obj$W_list, function(W) as.numeric(W[W > 0])), use.names = FALSE)
    vals <- vals[is.finite(vals) & vals > 0]
    if (!length(vals))
        return(c(0, 1))
    c(0, max(vals, na.rm = TRUE))
}

normalise_for_display <- function(x) {
    s <- stats::sd(x, na.rm = TRUE)
    if (!is.finite(s) || s == 0)
        return(rep(0, length(x)))
    as.numeric((x - mean(x, na.rm = TRUE))/s)
}

animation_beta_curve_plot <- function(bundle, family, current_date) {
    topo_key <- family_topology_key(family)
    topology_long <- data.table::copy(bundle$topology_map[[topo_key]]$topology_long)
    topology_long[, `:=`(date, as.Date(date))]
    beta_cols <- intersect(c("beta0", "beta1", "beta2"), names(topology_long))
    curve_dt <- topology_long[date == current_date, c("lambda", beta_cols), with = FALSE]
    if (!nrow(curve_dt) || !length(beta_cols)) {
        return(ggplot2::ggplot() + ggplot2::annotate("text", x = 0.5, y = 0.5, label = "No beta curve available",
            family = "sans") + ggplot2::theme_void())
    }
    curve_long <- data.table::melt(curve_dt, id.vars = "lambda", variable.name = "metric", value.name = "value")
    curve_long[, `:=`(metric, factor(metric, levels = beta_cols, labels = toupper(beta_cols)))]
    ggplot2::ggplot(curve_long, ggplot2::aes(x = lambda, y = value, color = metric)) + ggplot2::geom_line(linewidth = 0.75) +
        ggplot2::geom_point(size = 1.2) + ggplot2::scale_color_manual(values = c(BETA0 = market_palette[["teal"]],
        BETA1 = market_palette[["navy"]], BETA2 = market_palette[["rust"]])) + ggplot2::labs(title = "Current-date GLMY curve",
        subtitle = paste("Betti profile at", format(current_date)), x = expression(lambda), y = "Betti value",
        color = NULL) + theme_market(base_size = 9) + ggplot2::theme(legend.position = "bottom", plot.title = ggplot2::element_text(size = 10.2),
        plot.subtitle = ggplot2::element_text(size = 8.2), plot.margin = ggplot2::margin(0, 10, 2, 10))
}

animation_family_timeline_plot <- function(dual_topology, family, current_date) {
    tfi_col <- family_tfi_column(family)
    beta2_col <- family_beta2_tfi_column(family)
    keep_cols <- c("date", tfi_col, "joint_burst")
    if (beta2_col %in% names(dual_topology)) {
        keep_cols <- c(keep_cols, beta2_col)
    }
    timeline_dt <- data.table::copy(dual_topology)[, ..keep_cols]
    data.table::setnames(timeline_dt, old = tfi_col, new = "beta1_tfi")
    if (beta2_col %in% keep_cols) {
        data.table::setnames(timeline_dt, old = beta2_col, new = "beta2_tfi")
    }
    metric_cols <- intersect(c("beta1_tfi", "beta2_tfi"), names(timeline_dt))
    timeline_long <- data.table::melt(timeline_dt, id.vars = c("date", "joint_burst"), measure.vars = metric_cols,
        variable.name = "metric", value.name = "value")
    timeline_long[, `:=`(metric, factor(metric, levels = metric_cols, labels = c("Beta-1 TFI", if ("beta2_tfi" %in%
        metric_cols) "Beta-2 TFI")))]
    burst_dt <- unique(timeline_dt[joint_burst %in% TRUE, .(date)])
    ggplot2::ggplot(timeline_long, ggplot2::aes(x = date, y = value, color = metric)) + ggplot2::geom_line(linewidth = 0.65) +
        ggplot2::geom_point(data = burst_dt, mapping = ggplot2::aes(x = date, y = 0), inherit.aes = FALSE,
            color = market_palette[["gold"]], size = 1.1, alpha = 0.75) + ggplot2::geom_vline(xintercept = current_date,
        color = "black", linewidth = 0.65, linetype = "dashed") + ggplot2::scale_color_manual(values = c(`Beta-1 TFI` = market_palette[["navy"]],
        `Beta-2 TFI` = market_palette[["rust"]])) + ggplot2::scale_x_date(date_breaks = "1 year", date_labels = "%Y") +
        ggplot2::labs(title = paste(family_label(family), "state through time"), subtitle = "Gold points mark both IV and flow in their top deciles",
            x = NULL, y = "State value", color = NULL) + theme_market(base_size = 9) + ggplot2::theme(legend.position = "bottom",
        plot.title = ggplot2::element_text(size = 10.2), plot.subtitle = ggplot2::element_text(size = 8.2),
        axis.text.x = ggplot2::element_text(size = 7.5), plot.margin = ggplot2::margin(0, 10, 2, 10))
}

animation_network_panel <- function(bundle, family, frame_index, node_meta, lambda_value, lambda_label, edge_weight_limits) {
    network_obj <- bundle$network_map[[family]]
    dual_topology <- data.table::copy(bundle$dual_topology)
    dual_topology[, `:=`(date, as.Date(date))]
    date_value <- as.Date(network_obj$network_dates[frame_index])
    current_row <- dual_topology[date == date_value][1]
    tfi_col <- family_tfi_column(family)
    beta2_col <- family_beta2_tfi_column(family)
    subtitle_bits <- c(sprintf("%s threshold", lambda_label))
    subtitle_bits <- c(subtitle_bits, sprintf("Beta-1 TFI = %.3f", current_row[[tfi_col]]))
    if (beta2_col %in% names(current_row)) {
        subtitle_bits <- c(subtitle_bits, sprintf("Beta-2 TFI = %.3f", current_row[[beta2_col]]))
    }
    subtitle_text <- paste(subtitle_bits, collapse = " | ")
    plot_snapshot_graph(network_obj$W_list[[frame_index]], network_obj$sign_list[[frame_index]], node_meta,
        title_text = sprintf("%s | %s", family_label(family), format(date_value)), lambda_override = lambda_value,
        edge_weight_limits = edge_weight_limits) + ggplot2::labs(subtitle = subtitle_text) + ggplot2::guides(fill = "none",
        colour = "none", shape = "none", edge_width = "none", edge_colour = "none") + ggplot2::theme(legend.position = "none",
        plot.title = ggplot2::element_text(size = 10.5), plot.subtitle = ggplot2::element_text(size = 8.6,
            color = "black"), plot.margin = ggplot2::margin(6, 12, 0, 12))
}

compute_family_manifest <- function(bundle, family, frame_stride = 2L, frames_dir = file.path(".", paste0(family,
    "_frames"))) {
    dual_topology <- data.table::copy(bundle$dual_topology)
    dual_topology[, `:=`(date, as.Date(date))]
    network_obj <- bundle$network_map[[family]]
    network_dates <- as.Date(network_obj$network_dates)
    frame_ids <- seq.int(1L, length(network_dates), by = frame_stride)
    if (tail(frame_ids, 1L) != length(network_dates)) {
        frame_ids <- c(frame_ids, length(network_dates))
    }
    manifest_list <- vector("list", length(frame_ids))
    for (k in seq_along(frame_ids)) {
        idx <- frame_ids[k]
        date_value <- network_dates[idx]
        info_row <- dual_topology[date == date_value][1]
        beta2_col <- family_beta2_tfi_column(family)
        manifest_list[[k]] <- data.table::data.table(frame = k, source_index = idx, date = date_value, file = file.path(basename(frames_dir),
            sprintf("frame_%04d.png", k)), beta1_tfi = info_row[[family_tfi_column(family)]], beta2_tfi = if (beta2_col %in%
            names(info_row))
            info_row[[beta2_col]]
        else NA, joint_score = info_row$joint_score, joint_beta2_score = if ("joint_beta2_score" %in% names(info_row))
            info_row$joint_beta2_score
        else NA, joint_burst = as.logical(info_row$joint_burst), joint_beta2_burst = if ("joint_beta2_burst" %in%
            names(info_row))
            as.logical(info_row$joint_beta2_burst)
        else NA)
    }
    data.table::rbindlist(manifest_list)
}

compute_two_asset_manifest <- function(common_panel, frame_stride = 2L, frames_dir) {
    idx <- seq.int(1L, nrow(common_panel), by = max(1L, as.integer(frame_stride)))
    if (tail(idx, 1L) != nrow(common_panel))
        idx <- c(idx, nrow(common_panel))
    data.table::data.table(frame = seq_along(idx), source_index = idx, date = common_panel$date[idx], category = as.character(common_panel$category[idx]),
        file = file.path(basename(frames_dir), sprintf("frame_%04d.png", seq_along(idx))))
}

category_palette <- c(quiet = "#C9D5E3", `BTC-only` = "#B25538", `ETH-only` = "#1D7874", synchronized = "#C38D2C")

build_category_blocks <- function(common_panel) {
    dt <- data.table::copy(common_panel[, .(date, category = as.character(category))])
    dt[, `:=`(grp, data.table::rleid(category))]
    dt[, .(xmin = min(date) - 1.5, xmax = max(date) + 1.5, category = category[1L]), by = grp]
}

two_asset_score_panel <- function(common_panel, current_date) {
    score_long <- data.table::melt(common_panel[, .(date, BTC = btc_joint_score, ETH = eth_joint_score)],
        id.vars = "date", variable.name = "asset", value.name = "score")
    blocks <- build_category_blocks(common_panel)
    ggplot2::ggplot(score_long, ggplot2::aes(x = date, y = score, color = asset)) + ggplot2::geom_rect(data = blocks,
        ggplot2::aes(xmin = xmin, xmax = xmax, ymin = -Inf, ymax = Inf, fill = category), inherit.aes = FALSE,
        alpha = 0.15, color = NA) + ggplot2::geom_line(linewidth = 0.8) + ggplot2::geom_vline(xintercept = current_date,
        color = market_palette[["navy"]], linewidth = 0.7) + ggplot2::scale_color_manual(values = c(BTC = market_palette[["rust"]],
        ETH = market_palette[["teal"]])) + ggplot2::scale_fill_manual(values = category_palette, drop = FALSE) +
        ggplot2::labs(title = "BTC and ETH options topology across the common sample", subtitle = "Shaded background marks quiet, asset-specific, and synchronized regimes",
            x = NULL, y = "Joint topology score", color = NULL, fill = NULL) + theme_market(base_size = 11) +
        ggplot2::theme(legend.position = "bottom")
}

two_asset_bridge_panel <- function(bridge_summary, current_date) {
    bridge_long <- data.table::rbindlist(list(bridge_summary[, .(date, series = "IV bridge asymmetry", value = iv_bridge_asymmetry)],
        bridge_summary[, .(date, series = "Flow bridge asymmetry", value = flow_bridge_asymmetry)]), use.names = TRUE,
        fill = TRUE)
    ggplot2::ggplot(bridge_long, ggplot2::aes(x = date, y = value, color = series)) + ggplot2::geom_hline(yintercept = 0,
        color = "#b0b8c2", linewidth = 0.45) + ggplot2::geom_line(linewidth = 0.8) + ggplot2::geom_vline(xintercept = current_date,
        color = market_palette[["navy"]], linewidth = 0.7) + ggplot2::scale_color_manual(values = c(`IV bridge asymmetry` = market_palette[["rust"]],
        `Flow bridge asymmetry` = market_palette[["teal"]])) + ggplot2::labs(title = "BTC–ETH bridge asymmetry on the strong-edge backbone",
        subtitle = "Positive values indicate greater total weight from BTC to ETH than from ETH to BTC", x = NULL, y = "Bridge asymmetry",
        color = NULL) + theme_market(base_size = 11) + ggplot2::theme(legend.position = "bottom")
}

two_asset_cycle_panel <- function(bridge_summary, multiplex_summary, current_date) {
    has_multiplex_beta2 <- nrow(multiplex_summary) > 0L && "multiplex_joint_beta2_score" %in% names(multiplex_summary) &&
        any(is.finite(multiplex_summary$multiplex_joint_beta2_score))
    cycle_parts <- list(bridge_summary[, .(date, series = "IV mixed-asset cycles", value = iv_mixed_asset_cycle_count)],
        bridge_summary[, .(date, series = "Flow mixed-asset cycles", value = flow_mixed_asset_cycle_count)])
    if (has_multiplex_beta2) {
        cycle_parts[[length(cycle_parts) + 1L]] <- multiplex_summary[, .(date, series = "Multiplex joint beta2 score",
            value = multiplex_joint_beta2_score)]
    }
    cycle_long <- data.table::rbindlist(cycle_parts, use.names = TRUE, fill = TRUE)
    ggplot2::ggplot(cycle_long, ggplot2::aes(x = date, y = value, color = series)) + ggplot2::geom_line(linewidth = 0.8) +
        ggplot2::geom_vline(xintercept = current_date, color = market_palette[["navy"]], linewidth = 0.7) +
        ggplot2::scale_color_manual(values = c(`IV mixed-asset cycles` = market_palette[["rust"]], `Flow mixed-asset cycles` = market_palette[["teal"]],
            `Multiplex joint beta2 score` = market_palette[["gold"]])) + ggplot2::labs(title = if (has_multiplex_beta2) {
        "Cross-asset loop formation and higher-order structure"
    }
    else {
        "Cross-asset loop formation across IV and flow families"
    }, subtitle = if (has_multiplex_beta2) {
        "Mixed-asset cycle counts are shown alongside the multiplex joint beta2 score"
    }
    else {
        "Directed triangles containing both BTC and ETH option buckets"
    }, x = NULL, y = "Value", color = NULL) + theme_market(base_size = 11) + ggplot2::theme(legend.position = "bottom")
}
