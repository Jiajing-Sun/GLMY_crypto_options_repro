
args_full <- gsub("~+~", " ", commandArgs(trailingOnly = FALSE), fixed = TRUE)
file_arg <- grep("^--file=", args_full, value = TRUE)
script_dir <- if (length(file_arg) >= 1L) {
  dirname(normalizePath(sub("^--file=", "", file_arg[1L]), winslash = "/", mustWork = FALSE))
} else {
  getwd()
}
helper_path <- file.path(script_dir, "..", "R", "repo_paths.R")
if (!file.exists(helper_path)) helper_path <- file.path(getwd(), "R", "repo_paths.R")
source(helper_path)
analysis_root <- resolve_repo_root()
Sys.setenv(DERIBIT_ANALYSIS_ROOT = analysis_root)
setwd(analysis_root)
source(file.path(analysis_root, "00_config.R"))
glmy_load_config(analysis_root)
