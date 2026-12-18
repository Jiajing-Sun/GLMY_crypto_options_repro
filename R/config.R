
glmy_paths <- c(
  DERIBIT_BTC_DATA_DIR = "",
  DERIBIT_ETH_DATA_DIR = "",
  BINANCE_DATA_DIR = "",
  GLMY_BINANCE_SPOT_DIR = "",
  GLMY_BINANCE_FUNDING_DIR = "",
  GLMY_ALL_COINS_DIR = "",
  GLMY_STABLECOIN_DIR = "",
  GLMY_EVENT_DICTIONARY_XLSX = ""
)

glmy_load_config <- function(root) {
  local_file <- file.path(root, "00_config_local.R")
  if (file.exists(local_file)) sys.source(local_file, envir = environment())
  for (nm in names(glmy_paths)) {
    if (nzchar(glmy_paths[[nm]])) do.call(Sys.setenv, setNames(list(path.expand(glmy_paths[[nm]])), nm))
  }
  if (!nzchar(Sys.getenv("GLMY_END_DATE"))) Sys.setenv(GLMY_END_DATE = "2026-12-17")
  Sys.setenv(DERIBIT_ANALYSIS_ROOT = normalizePath(root, winslash = "/", mustWork = TRUE))
  invisible(glmy_paths)
}
