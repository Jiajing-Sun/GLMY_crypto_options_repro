
get_entry_script_dir <- function() {
  args_full <- gsub("~+~", " ", commandArgs(trailingOnly = FALSE), fixed = TRUE)
  file_arg <- grep("^--file=", args_full, value = TRUE)
  if (length(file_arg) >= 1L) {
    return(normalizePath(dirname(sub("^--file=", "", file_arg[1L])), winslash = "/", mustWork = TRUE))
  }
  wd <- normalizePath(getwd(), winslash = "/", mustWork = TRUE)
  if (file.exists(file.path(wd, "run_full_pipeline.R"))) return(wd)
  stop("Could not resolve run_full_pipeline.R directory.")
}

analysis_root <- get_entry_script_dir()
Sys.setenv(DERIBIT_ANALYSIS_ROOT = analysis_root)
source(file.path(analysis_root, "00_config.R"))
glmy_load_config(analysis_root)

source(file.path(analysis_root, "R", "common.R"))

args <- parse_named_args_local()
config <- make_default_config()
config <- override_config_from_args(config, args)
initialize_analysis(config)

stage <- if (!is.null(args$stage) && nzchar(args$stage)) tolower(args$stage) else "all"

if (stage %in% c("aggregate", "all")) {
  source(file.path(analysis_root, "R", "stream_deribit_daily.R"))
}
source(file.path(analysis_root, "R", "build_topology_monitoring.R"))
if (stage %in% c("figures", "all")) {
  source(file.path(analysis_root, "R", "make_figures_summary.R"))
}

message("Five-year Deribit analysis root: ", config$analysis_root)
message("Data directory: ", config$data_dir)
message("Stage: ", stage)
message("Smoke mode: ", config$smoke)

if (stage %in% c("aggregate", "all")) {
  run_daily_aggregate_stage(config)
}

if (stage %in% c("analysis", "all")) {
  run_topology_monitoring_stage(config)
}

if (stage %in% c("figures", "all")) {
  make_figures_and_summary(config)
}

message("Pipeline finished.")
