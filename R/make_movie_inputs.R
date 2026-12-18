#!/usr/bin/env Rscript
# Extract only the computed fields read by the five companion movie renderers.
suppressPackageStartupMessages(library(data.table))

args <- commandArgs(trailingOnly = TRUE)
if (length(args) != 2L) {
  stop("Pass the validated analysis directory and the destination inputs directory.")
}
analysis_root <- normalizePath(args[[1L]], mustWork = TRUE)
input_dir <- args[[2L]]
dir.create(input_dir, showWarnings = FALSE, recursive = TRUE)

families <- c("iv_spillover", "flow_pressure")
date_fields <- c("date", "joint_score", "joint_burst", "iv_tfi", "flow_tfi",
                 "iv_beta2_tfi", "flow_beta2_tfi", "joint_beta2_score", "joint_beta2_burst")
signed_fields <- c("date", "family", "positive_beta2_tfi", "negative_beta2_tfi",
                   "persistent_beta2_tfi", "positive_tfi", "negative_tfi",
                   "mixed_cycle_tfi", "persistent_tfi")

keep <- function(data, columns) {
  data <- as.data.table(data)
  selected <- intersect(columns, names(data))
  data[, ..selected]
}

extract_asset <- function(asset) {
  tag <- paste0(asset, "_validated")
  cache <- file.path(analysis_root, "topology", "cache", tag)
  outputs <- file.path(analysis_root, "topology", "outputs", tag)
  source <- readRDS(file.path(cache, "analysis_bundle_dual_graphs.rds"))
  beta2 <- fread(file.path(outputs, "higher_order_joint_beta2_summary.csv"))
  signed <- readRDS(file.path(cache, "signed_persistent_extension_bundle.rds"))$summary_all

  dual <- keep(source$dual_topology, date_fields)
  dual[, date := as.Date(date)]
  ordering <- match(dual$date, as.Date(beta2$date))
  stopifnot(!anyNA(ordering), !anyDuplicated(as.Date(beta2$date)))
  beta2_names <- c(iv_beta2_tfi = "iv_spillover", flow_beta2_tfi = "flow_pressure",
                   joint_beta2_score = "joint_beta2_score", joint_beta2_burst = "joint_beta2_burst")
  for (field in names(beta2_names)) {
    from_csv <- beta2[[beta2_names[[field]]]][ordering]
    stopifnot(length(from_csv) == nrow(dual))
    stopifnot(!anyNA(from_csv))
    dual[, (field) := from_csv]
  }
  stopifnot(all(is.finite(dual$iv_beta2_tfi)), all(is.finite(dual$flow_beta2_tfi)))

  # The gold markers in Fig. 1 require two marginal exceedances.
  active <- function(x) x >= stats::quantile(x, .9, names = FALSE)
  stopifnot(all(dual$joint_burst == (active(dual$iv_tfi) & active(dual$flow_tfi))))

  network_map <- lapply(source$network_map[families], function(network) {
    network[c("network_dates", "W_list", "sign_list")]
  })
  topology_map <- lapply(source$topology_map[families], function(topology) {
    list(lambda_grid = topology$lambda_grid,
         topology_long = keep(topology$topology_long, c("date", "lambda", "beta0", "beta1", "beta2")))
  })
  bundle <- list(
    node_obj = list(node_meta = keep(source$node_obj$node_meta,
                                    c("node", "expiry_bucket", "mny_bucket", "cp_flag"))),
    network_map = network_map,
    topology_map = topology_map,
    dual_topology = dual
  )
  signed <- keep(signed, signed_fields)
  signed[, date := as.Date(date)]
  stopifnot(
    nrow(dual) >= 5L, !anyDuplicated(dual$date), !is.unsorted(dual$date),
    all(vapply(network_map, function(x) {
      length(x$network_dates) == nrow(dual) && all(as.Date(x$network_dates) == dual$date)
    }, logical(1))),
    all(vapply(families, function(name) {
      dates <- sort(signed$date[signed$family == name])
      length(dates) == nrow(dual) && all(dates == dual$date)
    }, logical(1)))
  )
  saveRDS(list(bundle = bundle, signed_summary = signed),
          file.path(input_dir, paste0(asset, ".rds")), compress = "xz", version = 3)
  list(dual = dual, daily_cutoff = as.Date(source$config$end_date))
}

btc <- extract_asset("btc")
eth <- extract_asset("eth")

source <- readRDS(file.path(analysis_root, "movies", "two_asset_system_bundle.rds"))
joint <- list(
  common_panel = keep(source$common_panel, c("date", "category", "btc_joint_score", "eth_joint_score")),
  bridge_summary = keep(source$bridge_summary, c(
    "date", "has_shared_core", "iv_bridge_asymmetry", "flow_bridge_asymmetry",
    "iv_mixed_asset_cycle_count", "flow_mixed_asset_cycle_count"
  )),
  multiplex_summary = keep(source$multiplex_summary, c("date", "multiplex_joint_beta2_score"))
)
dates <- as.Date(joint$common_panel$date)
stopifnot(length(dates) == nrow(btc$dual), length(dates) == nrow(eth$dual),
          all(dates == btc$dual$date), all(dates == eth$dual$date),
          all(dates == as.Date(joint$bridge_summary$date)),
          any(joint$bridge_summary$has_shared_core),
          length(btc$daily_cutoff) == 1L, length(eth$daily_cutoff) == 1L,
          btc$daily_cutoff == eth$daily_cutoff, all(dates <= btc$daily_cutoff))
saveRDS(joint, file.path(input_dir, "joint.rds"), compress = "xz", version = 3)

source_index <- unique(c(seq.int(1L, length(dates), by = 2L), length(dates)))
grid <- data.table(frame = seq_along(source_index), source_index = source_index, date = dates[source_index])
fwrite(grid, file.path(input_dir, "window_grid.csv"))
jsonlite::write_json(list(
  daily_cutoff = as.character(btc$daily_cutoff),
  first_window = as.character(min(dates)), last_window = as.character(max(dates)),
  source_windows = length(dates), displayed_frames = nrow(grid)
), file.path(input_dir, "snapshot.json"), pretty = TRUE, auto_unbox = TRUE)

sample_grid <- grid[unique(c(1L, ceiling(.N / 2), .N))]
asset_reference <- function(asset, family, movie) {
  daily <- asset$dual[sample_grid$source_index]
  data.table(
    movie = movie, sample_grid,
    beta1_tfi = daily[[paste0(family, "_tfi")]],
    beta2_tfi = daily[[paste0(family, "_beta2_tfi")]],
    joint_score = daily$joint_score, joint_beta2_score = daily$joint_beta2_score,
    joint_burst = daily$joint_burst, joint_beta2_burst = daily$joint_beta2_burst
  )
}
references <- rbindlist(list(
  asset_reference(btc, "iv", "btc_iv_animation"),
  asset_reference(btc, "flow", "btc_flow_animation"),
  asset_reference(eth, "iv", "eth_iv_animation"),
  asset_reference(eth, "flow", "eth_flow_animation"),
  data.table(movie = "btc_eth_joint_animation", sample_grid,
             category = as.character(joint$common_panel$category[sample_grid$source_index]),
             btc_joint_score = joint$common_panel$btc_joint_score[sample_grid$source_index],
             eth_joint_score = joint$common_panel$eth_joint_score[sample_grid$source_index],
             has_shared_core = joint$bridge_summary$has_shared_core[sample_grid$source_index])
), use.names = TRUE, fill = TRUE)
fwrite(references, file.path(input_dir, "reference_samples.csv"))
