args <- commandArgs(trailingOnly = TRUE)
if (length(args) != 1L) stop("Pass the GLMY update directory.")
update_root <- normalizePath(args[[1L]], mustWork = TRUE)
analysis_root <- file.path(update_root, "topology")
Sys.setenv(
  TZ = "UTC", DERIBIT_ANALYSIS_ROOT = analysis_root, GLMY_END_DATE = "2026-12-17",
  VECLIB_MAXIMUM_THREADS = "1", OMP_NUM_THREADS = "1", R_DATATABLE_NUM_THREADS = "1"
)
source(file.path(analysis_root, "00_config.R"))
glmy_load_config(analysis_root)
source(file.path(analysis_root, "R", "common.R"))
source(file.path(analysis_root, "R", "build_topology_monitoring.R"))
original_betti <- betti_from_weightmat
Rcpp::sourceCpp(file.path(update_root, "topology_fast", "betti01.cpp"),
                cacheDir = file.path(update_root, "topology_fast", "rcpp_cache"))
betti_from_weightmat <- function(W, lambda_grid, max_path_dim, ph) {
  if (max_path_dim != 1L) {
    return(original_betti(W, lambda_grid, max_path_dim, ph))
  }
  tryCatch(
    betti01_weights(W, lambda_grid),
    error = function(error) {
      message("Exact rank failed; using the reference calculation: ", conditionMessage(error))
      original_betti(W, lambda_grid, max_path_dim, ph)
    }
  )
}
for (asset in c("BTC", "ETH")) {
  config <- override_config_from_args(make_default_config(), list(
    data_dir = file.path(update_root, "option_sources", asset),
    underlier = asset, run_tag = paste0(tolower(asset), "_validated"),
    topology_workers = Sys.getenv("GLMY_WORKERS", "4"), use_binance = "false"
  ))
  initialize_analysis(config)
  original_daily <- file.path(analysis_root, "cache", tolower(asset),
                              "daily_bucket_aggregate_dual_graphs.csv.gz")
  if (!file.exists(original_daily)) stop("Rebuilt daily input is absent: ", original_daily)
  if (!file.exists(config$daily_aggregate_path)) {
    if (!file.symlink(original_daily, config$daily_aggregate_path) &&
        !file.copy(original_daily, config$daily_aggregate_path)) {
      stop("Could not link the daily input")
    }
  }
  run_topology_monitoring_stage(config)
}
