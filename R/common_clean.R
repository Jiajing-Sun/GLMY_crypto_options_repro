
# Shared helpers for the public GLMY crypto-options reproducibility package.

get_script_path2 <- function() {
  args_full <- gsub("~+~", " ", commandArgs(trailingOnly = FALSE), fixed = TRUE)
  file_arg <- grep("^--file=", args_full, value = TRUE)
  if (length(file_arg) >= 1L) {
    return(normalizePath(sub("^--file=", "", file_arg[1L]), winslash = "/", mustWork = FALSE))
  }

  ofiles <- vapply(sys.frames(), function(x) {
    if (!is.null(x$ofile)) x$ofile else ""
  }, character(1L))
  ofiles <- ofiles[nzchar(ofiles)]
  if (length(ofiles) >= 1L) {
    return(normalizePath(ofiles[length(ofiles)], winslash = "/", mustWork = FALSE))
  }

  NULL
}

resolve_analysis_root <- function() {
  helper_candidates <- c(
    file.path(getwd(), "R", "repo_paths.R"),
    file.path(dirname(getwd()), "R", "repo_paths.R")
  )
  script_path <- get_script_path2()
  if (!is.null(script_path)) {
    script_dir <- dirname(script_path)
    helper_candidates <- c(helper_candidates, file.path(script_dir, "repo_paths.R"), file.path(script_dir, "..", "R", "repo_paths.R"))
  }
  helper_candidates <- unique(normalizePath(helper_candidates, winslash = "/", mustWork = FALSE))
  helper_path <- helper_candidates[file.exists(helper_candidates)][1]
  if (!is.na(helper_path)) {
    source(helper_path, local = TRUE)
    return(resolve_repo_root())
  }

  env_root <- Sys.getenv("DERIBIT_ANALYSIS_ROOT", unset = "")
  if (nzchar(env_root)) return(normalizePath(env_root, winslash = "/", mustWork = TRUE))

  wd <- normalizePath(getwd(), winslash = "/", mustWork = TRUE)
  if (file.exists(file.path(wd, "README.md")) && file.exists(file.path(wd, "run_all.R")) && dir.exists(file.path(wd, "R"))) return(wd)
  if (basename(wd) == "R" && file.exists(file.path(dirname(wd), "README.md")) && file.exists(file.path(dirname(wd), "run_all.R"))) return(dirname(wd))

  stop("Could not resolve the analysis root. Run from the repository root or set DERIBIT_ANALYSIS_ROOT.", call. = FALSE)
}

parse_named_args_local <- function(args = gsub("~+~", " ", commandArgs(trailingOnly = TRUE), fixed = TRUE)) {
  out <- list()
  if (length(args) == 0L) return(out)
  named <- grep("^--[A-Za-z0-9_.-]+=", args, value = TRUE)
  if (length(named) == 0L) return(out)
  for (x in named) {
    key <- sub("^--([^=]+)=.*$", "\\1", x)
    val <- sub("^--[^=]+=", "", x)
    out[[key]] <- val
  }
  out
}

as_bool <- function(x, default = FALSE) {
  if (is.null(x) || !length(x)) return(default)
  y <- tolower(trimws(as.character(x)[1L]))
  if (y %in% c("1", "true", "t", "yes", "y")) return(TRUE)
  if (y %in% c("0", "false", "f", "no", "n")) return(FALSE)
  default
}

as_num <- function(x, default = NA_real_) {
  if (is.null(x) || !length(x)) return(default)
  y <- suppressWarnings(as.numeric(x[1L]))
  if (is.na(y)) default else y
}

as_int <- function(x, default = NA_integer_) {
  y <- as_num(x, default = NA_real_)
  if (is.na(y)) return(default)
  as.integer(round(y))
}

as_date_scalar <- function(x, default = as.Date(NA)) {
  if (is.null(x) || !length(x)) return(default)
  y <- suppressWarnings(as.Date(trimws(as.character(x[1L]))))
  if (is.na(y)) default else y
}

ensure_dir2 <- function(path) {
  if (!dir.exists(path)) dir.create(path, recursive = TRUE, showWarnings = FALSE)
  invisible(path)
}

write_lines_utf8 <- function(lines, path) {
  con <- file(path, open = "w", encoding = "UTF-8")
  on.exit(close(con), add = TRUE)
  writeLines(lines, con = con, useBytes = TRUE)
  invisible(path)
}

append_line_utf8 <- function(line, path) {
  ensure_dir2(dirname(path))
  con <- file(path, open = "a", encoding = "UTF-8")
  on.exit(close(con), add = TRUE)
  writeLines(line, con = con, useBytes = TRUE)
  invisible(path)
}

require_local_packages <- function(pkgs) {
  pkgs <- unique(pkgs[nzchar(pkgs)])
  missing <- pkgs[!vapply(pkgs, requireNamespace, logical(1L), quietly = TRUE)]
  if (length(missing) > 0L) {
    stop("Missing required R packages: ", paste(missing, collapse = ", "), ".")
  }
  invisible(pkgs)
}

resolve_binance_data_dir <- function(project_root) {
  env_dir <- Sys.getenv("BINANCE_DATA_DIR", unset = "")
  if (nzchar(env_dir)) return(env_dir)
  local_dir <- file.path(project_root, "data", "raw", "binance")
  has_csv_files <- function(path) {
    dir.exists(path) && length(list.files(path, pattern = "\\.csv$", full.names = FALSE)) > 0L
  }
  if (has_csv_files(local_dir)) return(local_dir)
  local_dir
}

default_data_dir_for_underlier <- function(project_root, underlier = "BTC") {
  underlier <- toupper(trimws(as.character(underlier)[1L]))
  env_name <- sprintf("DERIBIT_%s_DATA_DIR", underlier)
  env_dir <- Sys.getenv(env_name, unset = "")
  if (nzchar(env_dir)) return(env_dir)
  file.path(project_root, "data", "raw", sprintf("deribit_%s", tolower(underlier)))
}

sanitize_run_tag <- function(x) {
  if (is.null(x) || !length(x) || !nzchar(trimws(x[1L]))) return("")
  tag <- tolower(trimws(as.character(x[1L])))
  tag <- gsub("[^a-z0-9_-]+", "_", tag)
  tag <- gsub("_+", "_", tag)
  tag <- gsub("^_|_$", "", tag)
  tag
}

apply_run_tag_paths <- function(config) {
  root_cache <- file.path(config$analysis_root, "cache")
  root_output <- file.path(config$analysis_root, "outputs")
  root_figure <- file.path(config$analysis_root, "figures")
  run_tag <- sanitize_run_tag(config$run_tag)
  config$run_tag <- run_tag

  if (nzchar(run_tag)) {
    config$cache_dir <- file.path(root_cache, run_tag)
    config$output_dir <- file.path(root_output, run_tag)
    config$figure_dir <- file.path(root_figure, run_tag)
  } else {
    config$cache_dir <- root_cache
    config$output_dir <- root_output
    config$figure_dir <- root_figure
  }

  config$stage1_dir <- file.path(config$cache_dir, "stage1_file_aggregates")
  config$daily_aggregate_path <- file.path(config$cache_dir, "daily_bucket_aggregate_dual_graphs.csv.gz")
  config$analysis_bundle_path <- file.path(config$cache_dir, "analysis_bundle_dual_graphs.rds")
  config$status_log <- file.path(config$output_dir, "full_run_status.log")
  config$spot_symbol <- if (!is.null(config$spot_symbol) && nzchar(config$spot_symbol)) {
    toupper(trimws(config$spot_symbol))
  } else {
    paste0(toupper(config$underlier), "USDT")
  }
  config
}

make_default_config <- function() {
  analysis_root <- resolve_analysis_root()
  project_root <- analysis_root
  config <- list(
    analysis_root = analysis_root,
    project_root = project_root,
    data_dir = default_data_dir_for_underlier(project_root, "BTC"),
    binance_data_dir = resolve_binance_data_dir(project_root),
    updated_code_dir = file.path(analysis_root, "R"),
    monitoring_module_dir = file.path(analysis_root, "R"),
    parser_source_path = Sys.getenv("DERIBIT_PRIVATE_PARSER", unset = file.path(analysis_root, "R", "parse_deribit_trades.R")),
    pathhomology_path = file.path(analysis_root, "R", "pathhomology_clean.R"),
    cache_dir = file.path(analysis_root, "cache"),
    stage1_dir = file.path(analysis_root, "cache", "stage1_file_aggregates"),
    stage1_schema_tag = "dual_graphs_v2",
    daily_aggregate_path = file.path(analysis_root, "cache", "daily_bucket_aggregate_dual_graphs.csv.gz"),
    analysis_bundle_path = file.path(analysis_root, "cache", "analysis_bundle_dual_graphs.rds"),
    output_dir = file.path(analysis_root, "outputs"),
    figure_dir = file.path(analysis_root, "figures"),
    status_log = file.path(analysis_root, "outputs", "full_run_status.log"),
    chunk_lines = 100000L,
    max_files = NA_integer_,
    force_recompute = FALSE,
    file_workers = 2L,
    use_binance = TRUE,
    use_vroom_stage1 = FALSE,
    keep_top_nodes = 18L,
    roll_days = 45L,
    step_days = 3L,
    lag_order = 1L,
    max_path_dim = 1L,
    topology_workers = 4L,
    lambda_probs = seq(0.10, 0.95, by = 0.025),
    training_fraction = 0.35,
    q_cap = 6L,
    fve_threshold = 0.90,
    bootstrap_reps = 199L,
    bootstrap_block_length = NA_integer_,
    alpha = 0.05,
    underlier = "BTC",
    spot_symbol = "BTCUSDT",
    end_date = as.Date(Sys.getenv("GLMY_END_DATE", "2026-02-28")),
    run_tag = "",
    network_families = c("iv_spillover", "flow_pressure"),
    seed = 20260406L,
    smoke = FALSE
  )
  apply_run_tag_paths(config)
}

override_config_from_args <- function(config, args = parse_named_args_local()) {
  underlier_arg_provided <- !is.null(args$underlier) && nzchar(args$underlier)
  spot_symbol_arg_provided <- !is.null(args$spot_symbol) && nzchar(args$spot_symbol)
  config$chunk_lines <- as_int(args$chunk_lines, config$chunk_lines)
  config$max_files <- as_int(args$max_files, config$max_files)
  config$force_recompute <- as_bool(args$force_recompute, config$force_recompute)
  config$file_workers <- as_int(args$file_workers, config$file_workers)
  config$use_binance <- as_bool(args$use_binance, config$use_binance)
  config$use_vroom_stage1 <- as_bool(args$use_vroom_stage1, config$use_vroom_stage1)
  config$keep_top_nodes <- as_int(args$keep_top_nodes, config$keep_top_nodes)
  config$roll_days <- as_int(args$roll_days, config$roll_days)
  config$step_days <- as_int(args$step_days, config$step_days)
  config$lag_order <- as_int(args$lag_order, config$lag_order)
  config$max_path_dim <- as_int(args$max_path_dim, config$max_path_dim)
  config$topology_workers <- as_int(args$topology_workers, config$topology_workers)
  config$training_fraction <- as_num(args$training_fraction, config$training_fraction)
  config$q_cap <- as_int(args$q_cap, config$q_cap)
  config$fve_threshold <- as_num(args$fve_threshold, config$fve_threshold)
  config$bootstrap_reps <- as_int(args$bootstrap_reps, config$bootstrap_reps)
  config$bootstrap_block_length <- as_int(args$bootstrap_block_length, config$bootstrap_block_length)
  config$alpha <- as_num(args$alpha, config$alpha)
  config$end_date <- as_date_scalar(args$end_date, config$end_date)
  if (!is.null(args$run_tag)) config$run_tag <- args$run_tag
  config$seed <- as_int(args$seed, config$seed)
  config$smoke <- as_bool(args$smoke, config$smoke)
  if (underlier_arg_provided) {
    config$underlier <- toupper(trimws(args$underlier))
  }
  if (spot_symbol_arg_provided) {
    config$spot_symbol <- toupper(trimws(args$spot_symbol))
  } else if (underlier_arg_provided) {
    config$spot_symbol <- paste0(config$underlier, "USDT")
  }
  if (!is.null(args$data_dir) && nzchar(args$data_dir)) {
    config$data_dir <- normalizePath(args$data_dir, winslash = "/", mustWork = TRUE)
  } else {
    config$data_dir <- default_data_dir_for_underlier(config$project_root, config$underlier)
  }
  if (isTRUE(config$smoke)) {
    config$max_files <- if (is.na(config$max_files)) 2L else min(config$max_files, 2L)
    config$bootstrap_reps <- min(config$bootstrap_reps, 49L)
  }
  apply_run_tag_paths(config)
}

initialize_analysis <- function(config, reset_status_log = TRUE) {
  require_local_packages(c("data.table", "stringi", "ggplot2", "patchwork", "igraph", "ggraph", "tidygraph", "scales"))
  suppressPackageStartupMessages(library(data.table))
  ensure_dir2(config$cache_dir)
  ensure_dir2(config$stage1_dir)
  ensure_dir2(config$output_dir)
  ensure_dir2(config$figure_dir)
  if (isTRUE(reset_status_log) && file.exists(config$status_log)) unlink(config$status_log)
  set.seed(config$seed)
  invisible(config)
}

has_end_date <- function(config) {
  is.list(config) && !is.null(config$end_date) && length(config$end_date) &&
    !is.na(as.Date(config$end_date)[1L])
}

filter_dt_to_end_date <- function(dt, end_date, date_col = "date") {
  if (is.null(dt) || is.na(end_date) || !inherits(end_date, "Date")) return(dt)
  if (!is.data.frame(dt) || !(date_col %in% names(dt))) return(dt)
  out <- data.table::as.data.table(dt)
  out[, (date_col) := as.Date(get(date_col))]
  out[get(date_col) <= end_date]
}

trim_network_object_to_end_date <- function(network_obj, end_date) {
  if (is.null(network_obj) || is.na(end_date) || !inherits(end_date, "Date")) return(network_obj)
  if (is.null(network_obj$network_dates)) return(network_obj)
  keep_idx <- which(as.Date(network_obj$network_dates) <= end_date)
  if (!length(keep_idx)) return(network_obj)
  out <- network_obj
  out$network_dates <- network_obj$network_dates[keep_idx]
  if (!is.null(network_obj$end_idx)) out$end_idx <- network_obj$end_idx[keep_idx]
  if (!is.null(network_obj$W_list)) out$W_list <- network_obj$W_list[keep_idx]
  if (!is.null(network_obj$sign_list)) out$sign_list <- network_obj$sign_list[keep_idx]
  out
}

trim_topology_object_to_end_date <- function(topology_obj, end_date, keep_idx = NULL) {
  if (is.null(topology_obj) || is.na(end_date) || !inherits(end_date, "Date")) return(topology_obj)
  out <- topology_obj
  if (!is.null(out$topology_summary)) {
    out$topology_summary <- filter_dt_to_end_date(out$topology_summary, end_date)
    if (is.null(keep_idx) && is.data.frame(out$topology_summary) && "date" %in% names(out$topology_summary)) {
      keep_idx <- seq_len(nrow(out$topology_summary))
    }
  }
  if (!is.null(out$topology_long)) {
    out$topology_long <- filter_dt_to_end_date(out$topology_long, end_date)
  }
  if (!is.null(keep_idx) && length(keep_idx)) {
    for (nm in c("beta0_mat", "beta1_mat", "beta2_mat")) {
      if (nm %in% names(out) && !is.null(out[[nm]]) && length(dim(out[[nm]])) == 2L && nrow(out[[nm]]) >= max(keep_idx)) {
        out[[nm]] <- out[[nm]][keep_idx, , drop = FALSE]
      }
    }
  }
  out
}

trim_signed_bundle_to_end_date <- function(signed_bundle, end_date) {
  if (is.null(signed_bundle) || is.na(end_date) || !inherits(end_date, "Date")) return(signed_bundle)
  out <- signed_bundle
  if (!is.null(out$summary_all)) out$summary_all <- filter_dt_to_end_date(out$summary_all, end_date)
  if (!is.null(out$edge_all)) out$edge_all <- filter_dt_to_end_date(out$edge_all, end_date)
  if (!is.null(out$joint_beta2)) out$joint_beta2 <- filter_dt_to_end_date(out$joint_beta2, end_date)
  if (!is.null(out$extension_map) && is.list(out$extension_map)) {
    for (family in names(out$extension_map)) {
      family_obj <- out$extension_map[[family]]
      if (is.null(family_obj)) next
      if (!is.null(family_obj$summary)) family_obj$summary <- filter_dt_to_end_date(family_obj$summary, end_date)
      if (!is.null(family_obj$long)) family_obj$long <- filter_dt_to_end_date(family_obj$long, end_date)
      if (!is.null(family_obj$edge_summary)) family_obj$edge_summary <- filter_dt_to_end_date(family_obj$edge_summary, end_date)
      out$extension_map[[family]] <- family_obj
    }
  }
  out
}

trim_bundle_to_end_date <- function(bundle, end_date) {
  if (is.null(bundle) || is.na(end_date) || !inherits(end_date, "Date")) return(bundle)
  out <- bundle
  if (!is.null(out$market_daily)) out$market_daily <- filter_dt_to_end_date(out$market_daily, end_date)
  if (!is.null(out$dual_topology)) out$dual_topology <- filter_dt_to_end_date(out$dual_topology, end_date)
  if (!is.null(out$node_obj$panel)) out$node_obj$panel <- filter_dt_to_end_date(out$node_obj$panel, end_date)

  if (!is.null(out$network_map) && is.list(out$network_map)) {
    for (family in names(out$network_map)) {
      network_obj <- out$network_map[[family]]
      keep_idx <- which(as.Date(network_obj$network_dates) <= end_date)
      out$network_map[[family]] <- trim_network_object_to_end_date(network_obj, end_date)
      if (!is.null(out$topology_map[[family]])) {
        out$topology_map[[family]] <- trim_topology_object_to_end_date(out$topology_map[[family]], end_date, keep_idx = keep_idx)
      }
    }
  }

  if (!is.null(out$monitoring_obj$results)) {
    out$monitoring_obj$results <- filter_dt_to_end_date(out$monitoring_obj$results, end_date, date_col = "first_alarm_date")
  }
  if (!is.null(out$monitoring_obj$paths)) {
    out$monitoring_obj$paths <- filter_dt_to_end_date(out$monitoring_obj$paths, end_date)
  }
  if (!is.null(out$config) && is.list(out$config)) out$config$end_date <- end_date
  out
}

timestamp_to_date_utc <- function(x) {
  as.Date(as.POSIXct(x / 1000, origin = "1970-01-01", tz = "UTC"))
}

trapz_weights <- function(x) {
  x <- as.numeric(x)
  n <- length(x)
  if (n <= 1L) return(rep(1, n))
  w <- numeric(n)
  w[1L] <- (x[2L] - x[1L]) / 2
  w[n] <- (x[n] - x[n - 1L]) / 2
  if (n > 2L) {
    for (j in 2:(n - 1L)) {
      w[j] <- (x[j + 1L] - x[j - 1L]) / 2
    }
  }
  w
}

theme_market <- function(base_size = 11) {
  ggplot2::theme_minimal(base_size = base_size, base_family = "sans") +
    ggplot2::theme(
      plot.title = ggplot2::element_text(face = "plain", color = "#111111", size = base_size + 2),
      plot.subtitle = ggplot2::element_text(color = "#111111"),
      panel.grid.minor = ggplot2::element_blank(),
      panel.grid.major = ggplot2::element_line(color = "#E4E8ED"),
      axis.title = ggplot2::element_text(color = "#111111", face = "plain"),
      axis.text = ggplot2::element_text(color = "#111111"),
      strip.text = ggplot2::element_text(face = "plain", color = "#111111"),
      legend.title = ggplot2::element_text(face = "plain", color = "#111111"),
      legend.text = ggplot2::element_text(color = "#111111"),
      plot.background = ggplot2::element_rect(fill = "white", color = NA),
      panel.background = ggplot2::element_rect(fill = "white", color = NA)
    )
}

market_palette <- c(
  navy = "#16324F",
  teal = "#1D7874",
  gold = "#C38D2C",
  rust = "#B25538",
  brick = "#7F2D1D",
  sand = "#F2E8CF",
  slate = "#486074"
)

load_external_monitoring_modules <- function(config) {
  utils_path <- file.path(config$monitoring_module_dir, "utils.R")
  detectors_path <- file.path(config$monitoring_module_dir, "detectors_main.R")
  if (!file.exists(utils_path) || !file.exists(detectors_path)) {
    stop(
      "External monitoring modules are not included in the public repository. ",
      "Provide a locally permitted private module directory in config$monitoring_module_dir ",
      "only if those modules are needed for your reproduction run.",
      call. = FALSE
    )
  }
  source(utils_path, local = FALSE)
  source(detectors_path, local = FALSE)
  invisible(TRUE)
}
