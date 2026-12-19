#!/usr/bin/env Rscript
# Render the five companion films from the calibrated and validated rolling networks.
suppressPackageStartupMessages({
  library(data.table)
  library(ggplot2)
  library(patchwork)
})
args <- commandArgs(trailingOnly = TRUE)
script_path <- sub("^--file=", "", grep(
  "^--file=", gsub("~+~", " ", commandArgs(), fixed = TRUE), value = TRUE
))
script_dir <- dirname(normalizePath(script_path))
arg <- function(i, fallback) if (length(args) >= i) args[[i]] else fallback
input_dir <- normalizePath(arg(1L, file.path(script_dir, "inputs")), mustWork = TRUE)
output_dir <- arg(2L, file.path(script_dir, "output"))
workers <- as.integer(arg(3L, "1"))
selected_films <- strsplit(arg(4L, "1,2,3,4,5"), ",", fixed = TRUE)[[1L]]
mode <- arg(5L, "full")
preview_only <- identical(mode, "preview")
smoke <- identical(mode, "smoke")
stopifnot(mode %in% c("full", "worker", "encode", "preview", "smoke"))
worker_id <- as.integer(arg(6L, "1"))
stopifnot(is.finite(workers), workers >= 1L, worker_id >= 1L, worker_id <= workers, all(selected_films %in% as.character(1:5)))
dir.create(output_dir, recursive = TRUE, showWarnings = FALSE)
work_dir <- file.path(output_dir, ".work", "frames")
preview_dir <- file.path(output_dir, "previews")
dir.create(work_dir, recursive = TRUE, showWarnings = FALSE)
dir.create(preview_dir, recursive = TRUE, showWarnings = FALSE)
Sys.setenv(
  TZ = "UTC",
  VECLIB_MAXIMUM_THREADS = "1", R_DATATABLE_NUM_THREADS = "1", OMP_NUM_THREADS = "1"
)
data.table::setDTthreads(1L)
source(file.path(script_dir, "R", "plot_helpers.R"))

# The vertex layout and visual scales are fixed within a film. Reuse them
# across snapshots and supply each frame's weights to the original edge stat.
archive_snapshot_graph <- plot_snapshot_graph
cached_graphs <- new.env(parent = emptyenv())
plot_snapshot_graph <- function(W, S, node_meta, title_text, lambda_override = NULL, edge_weight_limits = NULL) {
  threshold <- if (is.null(lambda_override)) stats::quantile(W[W > 0], 0.75) else lambda_override
  edges <- which(W >= threshold & row(W) != col(W), arr.ind = TRUE)
  if (!nrow(edges)) {
    return(archive_snapshot_graph(W, S, node_meta, title_text, lambda_override, edge_weight_limits))
  }
  cache_key <- paste(c(node_meta$node, edge_weight_limits), collapse = "/")
  if (!exists(cache_key, envir = cached_graphs, inherits = FALSE)) {
    test_weights <- W
    diag(test_weights) <- 0
    test_weights[1L, 2L] <- max(c(edge_weight_limits[[2L]], test_weights[1L, 2L]))
    plot <- archive_snapshot_graph(test_weights, S, node_meta, title_text, 1e-99, edge_weight_limits)
    coordinates <- plot$data[match(node_meta$node, plot$data$name), c("name", "x", "y")]
    stopifnot(identical(as.character(coordinates$name), node_meta$node))
    assign(cache_key, list(plot = plot, coordinates = coordinates), envir = cached_graphs)
  }
  cached <- get(cache_key, envir = cached_graphs, inherits = FALSE)
  plot <- cached$plot
  coordinates <- cached$coordinates
  left <- match(rownames(W)[edges[, 1L]], coordinates$name)
  right <- match(colnames(W)[edges[, 2L]], coordinates$name)
  edge_data <- data.frame(
    x = coordinates$x[left], y = coordinates$y[left],
    xend = coordinates$x[right], yend = coordinates$y[right],
    group = seq_len(nrow(edges)),
    weight = W[edges],
    sign = factor(ifelse(S[edges] >= 0, "Positive", "Negative"), levels = c("Negative", "Positive"))
  )
  original <- plot$layers[[1]]
  inherited_mapping <- original$mapping
  inherited_mapping$group <- ggplot2::aes(group = group)$group
  plot$layers[[1]] <- ggplot2::ggproto(NULL, original, data = edge_data,
                                       mapping = inherited_mapping)
  plot + labs(title = title_text)
}

# Match the paper's archived movie typography and palette.
market_palette <- list(
  navy = "#16324F", teal = "#1D7874", gold = "#C38D2C", rust = "#B25538",
  brick = "#7F2D1D", slate = "#486074", sand = "#F2E8CF", sage = "#7D8F69"
)
theme_market <- function(base_size = 11) {
  theme_minimal(base_size = base_size, base_family = "serif") +
    theme(
      plot.title = element_text(face = "bold", color = "black", size = base_size + 2),
      plot.subtitle = element_text(color = "black"),
      panel.grid.minor = element_blank(),
      panel.grid.major = element_line(color = "#E4E8ED", linewidth = 0.35),
      axis.title = element_text(color = "#16324F", face = "bold"),
      axis.text = element_text(color = "#334E68"),
      strip.text = element_text(face = "bold", color = "black"),
      legend.title = element_text(face = "bold", color = "black"),
      legend.text = element_text(color = "#334E68"),
      plot.background = element_rect(fill = "#FAFAFA", color = NA),
      panel.background = element_rect(fill = "#FAFAFA", color = NA),
      legend.position = "bottom"
    )
}
update_color <- "black"
snapshot <- jsonlite::read_json(file.path(input_dir, "snapshot.json"), simplifyVector = TRUE)
expected_grid <- fread(file.path(input_dir, "window_grid.csv"))
expected_grid[, date := as.Date(date)]
target_window_end <- as.Date(snapshot$last_window)
fingerprint <- function(asset) {
  payload <- file.path(input_dir, if (is.null(asset)) "joint.rds" else paste0(tolower(asset), ".rds"))
  paths <- c(payload, file.path(input_dir, c("snapshot.json", "window_grid.csv")),
             file.path(script_dir, "render_movies.R"), file.path(script_dir, "R", "plot_helpers.R"))
  stopifnot(all(file.exists(paths)))
  packages <- c("data.table", "ggplot2", "patchwork", "ggraph", "igraph", "ggrepel", "ragg")
  versions <- vapply(packages, function(package) as.character(utils::packageVersion(package)), character(1))
  paste(c(unname(tools::md5sum(paths)), R.version.string, versions), collapse = "/")
}

# Map observed signed metrics by name. Factor codes do not index named palettes.
plot_signed <- function(summary, family_name, current) {
  if (is.null(summary) || !nrow(summary)) {
    stop("Signed/persistent extension data are required for ", family_name, ".")
  }
  candidate_labels <- c(
    positive_beta2_tfi = "Positive beta-2", negative_beta2_tfi = "Negative beta-2",
    persistent_beta2_tfi = "Persistent beta-2", positive_tfi = "Positive beta-1",
    negative_tfi = "Negative beta-1", mixed_cycle_tfi = "Mixed-sign cycles",
    persistent_tfi = "Persistent beta-1"
  )
  summary <- summary[family == family_name]
  beta2_names <- grep("beta2", names(candidate_labels), value = TRUE)
  present <- intersect(names(candidate_labels), names(summary))
  present <- present[vapply(present, function(column) any(is.finite(summary[[column]])), logical(1))]
  beta2_present <- intersect(beta2_names, present)
  show <- if (length(beta2_present)) beta2_present else setdiff(present, beta2_names)
  stopifnot(nrow(summary) > 0L, length(show) > 0L)
  z <- summary[, lapply(.SD, normalise_for_display), .SDcols = show]
  z[, date := summary$date]
  long <- melt(z, id.vars = "date", variable.name = "metric", value.name = "value")
  names_in_plot <- unname(candidate_labels[show])
  long[, series := factor(candidate_labels[as.character(metric)], levels = names_in_plot)]
  palette <- c(
    "Positive beta-2" = market_palette[["teal"]], "Negative beta-2" = market_palette[["rust"]],
    "Persistent beta-2" = market_palette[["navy"]], "Positive beta-1" = market_palette[["teal"]],
    "Negative beta-1" = market_palette[["rust"]], "Mixed-sign cycles" = market_palette[["gold"]],
    "Persistent beta-1" = market_palette[["navy"]]
  )
  ggplot(long, aes(x = date, y = value, color = series)) +
    geom_line(linewidth = 0.6) +
    geom_vline(xintercept = current, color = "black",
               linewidth = 0.65, linetype = "dashed") +
    scale_x_date(date_breaks = "1 year", date_labels = "%Y") +
    scale_color_manual(values = palette) +
    labs(title = "Signed/persistent extension",
         subtitle = "Displayed on standardized scale for comparability",
         x = NULL, y = "Standardized value", color = NULL) +
    theme_market(base_size = 9) +
    theme(
      legend.position = "bottom", plot.title = element_text(size = 10.2),
      plot.subtitle = element_text(size = 8.2), axis.text.x = element_text(size = 7.5),
      plot.margin = margin(0, 10, 2, 10)
    )
}

single_frame_builder <- function(asset, family, frames_dir) {
  animation_data <- readRDS(file.path(input_dir, paste0(tolower(asset), ".rds")))
  bundle <- animation_data$bundle
  signed <- animation_data$signed_summary
  network <- bundle$network_map[[family]]
  dates <- as.Date(network$network_dates)
  dual <- copy(as.data.table(bundle$dual_topology))
  dual[, date := as.Date(date)]
  # Existing all-NA columns mark an unestimated second-order series in beta-1 previews.
  beta2_column <- family_beta2_tfi_column(family)
  has_beta2 <- beta2_column %in% names(dual) && all(is.finite(dual[[beta2_column]]))
  if (!has_beta2 && beta2_column %in% names(dual)) {
    dual[, (beta2_column) := NULL]
    bundle$dual_topology <- dual
  }
  if (!preview_only) {
    signed_dates <- if (is.null(signed)) as.Date(character()) else signed$date[signed$family == family]
    stopifnot(tail(dates, 1L) == target_window_end, has_beta2,
              length(signed_dates) > 0L, max(as.Date(signed_dates)) == target_window_end)
  }
  manifest <- compute_family_manifest(bundle, family, frame_stride = 2L, frames_dir = frames_dir)
  topo <- bundle$topology_map[[family_topology_key(family)]]
  if ("beta2" %in% names(topo$topology_long) && !any(is.finite(topo$topology_long$beta2))) {
    bundle$topology_map[[family_topology_key(family)]]$topology_long[, beta2 := NULL]
  }
  node_meta <- short_node_label(copy(bundle$node_obj$node_meta))
  edge_limits <- compute_edge_weight_limits(network)
  lambda_values <- choose_lambda_levels(topo$lambda_grid)
  lambda_labels <- c("Lower lambda", "Middle lambda", "Higher lambda")[seq_along(lambda_values)]
  legend <- network_snapshot_legend(edge_limits)
  draw <- function(k) {
    d <- manifest$date[[k]]
    network_panels <- Map(function(lambda_value, label) {
      p <- animation_network_panel(
        bundle, family, manifest$source_index[[k]], node_meta, lambda_value, label, edge_limits
      )
      p + labs(title = sprintf("%s %s | %s", asset, family_label(family), format(d))) +
        theme(plot.title = element_text(color = update_color))
    }, lambda_values, lambda_labels)
    top_row_graphs <- wrap_plots(network_panels, ncol = length(network_panels), guides = "keep")
    top_row <- wrap_plots(list(top_row_graphs, legend), ncol = 2, widths = c(1, 0.17))
    betti <- animation_beta_curve_plot(bundle, family, d)
    # Reserve the same axis width when Betti tick labels change between frames.
    betti <- betti + scale_y_continuous(labels = function(y) sprintf("%4.1f", y)) +
      theme(axis.text.y = element_text(family = "mono"),
            plot.subtitle = element_text(color = update_color))
    bottom_row <- wrap_plots(
      list(betti, animation_family_timeline_plot(dual, family, d), plot_signed(signed, family, d)),
      ncol = 3, guides = "collect"
    )
    plot <- (top_row / bottom_row +
      plot_layout(heights = c(3.25, 1.8), guides = "collect")) &
      theme(legend.position = "bottom", legend.box = "horizontal")
    plot + plot_annotation(theme = theme(plot.background = element_rect(fill = "#FAFAFA", color = NA)))
  }
  list(manifest = manifest, draw = draw, width = 15.5, height = 10.5, dpi = 155)
}

draw_joint_card <- function(common, bridge, current) {
  cc <- common[date == current][1]
  bb <- bridge[date == current][1]
  is_ready <- nrow(bb) && isTRUE(bb$has_shared_core)
  extra_lines <- if (is_ready) {
    c(sprintf("IV bridge asymmetry  %.2f", bb$iv_bridge_asymmetry),
      sprintf("Flow bridge asymmetry  %.2f", bb$flow_bridge_asymmetry))
  } else {
    "Shared-core rolling warmup"
  }
  regime <- c(sprintf("Regime  %s", as.character(cc$category)),
              sprintf("BTC score  %.2f", cc$btc_joint_score),
              sprintf("ETH score  %.2f", cc$eth_joint_score),
              extra_lines)
  ggplot() +
    annotate("rect", xmin = 0, xmax = 1, ymin = 0, ymax = 1,
             fill = "#F7FAFC", color = "#D8E1EA") +
    annotate("text", x = 0.03, y = 0.95, hjust = 0, vjust = 1,
             label = sprintf("Date  %s", format(current)), family = "serif",
             size = 4.5, color = update_color) +
    annotate("text", x = 0.03, y = 0.915, hjust = 0, vjust = 1,
             label = paste(regime, collapse = "\n"), family = "serif",
             size = 4.5, color = "black") +
    coord_cartesian(xlim = c(0, 1), ylim = c(0, 1), clip = "off") + theme_void()
}

joint_frame_builder <- function(frames_dir) {
  bridge_path <- file.path(input_dir, "joint.rds")
  bundle <- readRDS(bridge_path)
  common <- as.data.table(bundle$common_panel)
  bridge <- as.data.table(bundle$bridge_summary)
  for (asset in c("btc", "eth")) {
    field <- paste0(asset, "_joint_score")
    if (is.null(common[[field]])) {
      daily <- readRDS(file.path(input_dir, paste0(asset, ".rds")))$bundle$dual_topology
      common[, (field) := daily$joint_score[match(common$date, daily$date)]]
    }
    stopifnot(all(is.finite(common[[field]])))
  }
  sample_end <- max(common$date)
  if (!preview_only) stopifnot(sample_end == target_window_end)
  manifest <- compute_two_asset_manifest(common, frame_stride = 2L, frames_dir = frames_dir)
  manifest <- merge(manifest, bridge[, .(date, has_shared_core)], by = "date", all.x = TRUE)
  setorder(manifest, frame)
  manifest[, `:=`(btc_joint_score = common$btc_joint_score[source_index],
                  eth_joint_score = common$eth_joint_score[source_index])]
  eligible <- bridge[has_shared_core == TRUE]
  draw <- function(k) {
    current <- manifest$date[[k]]
    p1 <- two_asset_score_panel(common, current)
    full_range <- scale_x_date(limits = range(common$date), date_breaks = "2 years", date_labels = "%Y")
    p1 <- p1 + full_range
    p2 <- two_asset_bridge_panel(eligible, current) + full_range
    p3 <- two_asset_cycle_panel(eligible, bundle$multiplex_summary, current) + full_range
    p4 <- draw_joint_card(common, bridge, current)
    ((p1 / p2 / p3) | p4) +
      plot_layout(widths = c(4.8, 1.7), heights = c(1, 1, 1)) +
      plot_annotation(theme = theme(plot.background = element_rect(fill = "#FAFAFA", color = NA)))
  }
  list(manifest = manifest, draw = draw, width = 15, height = 10, dpi = 160)
}

encode_movie <- function(frames_dir, mp4_path, count) {
  ffmpeg <- Sys.which("ffmpeg")
  ffprobe <- Sys.which("ffprobe")
  stopifnot(nzchar(ffmpeg), nzchar(ffprobe))
  staging <- file.path(dirname(mp4_path), paste0(".", basename(mp4_path), ".part.mp4"))
  status <- system2(ffmpeg, c(
    "-hide_banner", "-loglevel", "error", "-y", "-framerate", "8", "-start_number", "1",
    "-i", shQuote(file.path(frames_dir, "frame_%04d.png")),
    "-vf", shQuote("scale=trunc(iw/2)*2:trunc(ih/2)*2,format=yuv420p"),
    "-frames:v", as.character(count), "-c:v", "libx264", "-threads", "2", "-preset", "fast", "-crf", "19",
    "-movflags", "+faststart", shQuote(staging)
  ))
  stopifnot(identical(status, 0L), file.exists(staging))
  result <- system2(ffprobe, c(
    "-v", "error", "-select_streams", "v:0",
    "-show_entries", "stream=codec_name,width,height,nb_frames,r_frame_rate,duration",
    "-of", "json", shQuote(staging)
  ), stdout = TRUE)
  video <- jsonlite::fromJSON(paste(result, collapse = "\n"))$streams
  stopifnot(nrow(video) == 1L, video$codec_name == "h264", video$r_frame_rate == "8/1",
            as.integer(video$nb_frames) == count, file.rename(staging, mp4_path))
  video
}

render_film <- function(stem, asset = NULL, family = NULL) {
  frames_dir <- file.path(work_dir, stem)
  dir.create(frames_dir, recursive = TRUE, showWarnings = FALSE)
  builder <- if (is.null(asset)) joint_frame_builder(frames_dir) else single_frame_builder(asset, family, frames_dir)
  manifest <- builder$manifest
  signature <- fingerprint(asset)
  n <- nrow(manifest)
  stopifnot(n == nrow(expected_grid), all(manifest$source_index == expected_grid$source_index),
            all(manifest$date == expected_grid$date))
  stopifnot(n > 0L, identical(as.integer(manifest$frame), seq_len(n)))
  indices <- if (preview_only || smoke) unique(c(1L, ceiling(n / 2), n)) else seq_len(n)
  if (mode == "worker") indices <- indices[(indices - 1L) %% workers == worker_id - 1L]
  if (mode != "encode") {
    message(stem, " rendering ", length(indices), " frames / ", n)
    pixel_width <- floor(builder$width * builder$dpi)
    pixel_height <- floor(builder$height * builder$dpi)
    for (k in indices) {
      path <- file.path(frames_dir, basename(manifest$file[[k]]))
      temporary <- paste0(path, ".part")
      ragg::agg_png(temporary, width = pixel_width, height = pixel_height, res = builder$dpi,
                    background = "#FAFAFA")
      tryCatch(print(builder$draw(k)), finally = grDevices::dev.off())
      stopifnot(file.rename(temporary, path))
      writeLines(signature, paste0(temporary, ".fingerprint"))
      stopifnot(file.rename(paste0(temporary, ".fingerprint"), paste0(path, ".fingerprint")))
      if (k %% 50L == 0L || k == n) message(stem, " frame ", k, " / ", n)
    }
  }
  if (mode == "worker") return(invisible(TRUE))
  grabs <- setNames(c(1L, ceiling(n / 2), n), c("first", "middle", "last"))
  for (label in names(grabs)) {
    k <- grabs[[label]]
    file.copy(file.path(frames_dir, basename(manifest$file[[k]])),
              file.path(preview_dir, paste0(stem, "_", label, ".png")), overwrite = TRUE)
  }
  if (preview_only) return(invisible(TRUE))
  if (smoke) {
    selected <- manifest[indices]
    smoke_frames <- file.path(work_dir, paste0(stem, "_smoke"))
    dir.create(smoke_frames, recursive = TRUE, showWarnings = FALSE)
    filenames <- sprintf("frame_%04d.png", seq_len(nrow(selected)))
    copied <- file.copy(file.path(frames_dir, basename(selected$file)),
                        file.path(smoke_frames, filenames), overwrite = TRUE)
    stopifnot(all(copied))
    selected[, file := filenames]
    selected[, video_frame := seq_len(.N)]
    fwrite(selected, file.path(output_dir, paste0(stem, "_manifest.csv")))
    metadata <- encode_movie(smoke_frames, file.path(output_dir, paste0(stem, ".mp4")), nrow(selected))
    metadata$first_date <- as.character(selected$date[[1L]])
    metadata$last_date <- as.character(tail(selected$date, 1L))
    metadata$mode <- "smoke"
  } else {
    manifest[, file := basename(file)]
    frame_paths <- file.path(frames_dir, manifest$file)
    markers <- paste0(frame_paths, ".fingerprint")
    if (!all(file.exists(c(frame_paths, markers))) || !all(vapply(markers, function(path) {
      identical(readLines(path, warn = FALSE), signature)
    }, logical(1)))) {
      stop("Stored frames do not match these inputs and rendering code. Render the movie in a fresh output directory.")
    }
    fwrite(manifest, file.path(output_dir, paste0(stem, "_manifest.csv")))
    metadata <- encode_movie(frames_dir, file.path(output_dir, paste0(stem, ".mp4")), n)
    metadata$first_date <- as.character(manifest$date[[1L]])
    metadata$last_date <- as.character(tail(manifest$date, 1L))
    metadata$mode <- "full"
  }
  jsonlite::write_json(metadata, file.path(output_dir, paste0(stem, "_video.json")),
                       pretty = TRUE, auto_unbox = TRUE)
}

films <- list(
  list("btc_iv_animation", "BTC", "iv_spillover"),
  list("btc_flow_animation", "BTC", "flow_pressure"),
  list("eth_iv_animation", "ETH", "iv_spillover"),
  list("eth_flow_animation", "ETH", "flow_pressure"),
  list("btc_eth_joint_animation")
)
for (requested in as.integer(selected_films)) do.call(render_film, films[[requested]])
