
# Repository path helpers for the public reproducibility package.

repo_marker_files <- function(path) {
  file.exists(file.path(path, "README.md")) &&
    file.exists(file.path(path, "run_all.R")) &&
    dir.exists(file.path(path, "R"))
}

current_script_path <- function() {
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

resolve_repo_root <- function(start = NULL, use_env = TRUE) {
  if (isTRUE(use_env)) {
    env_root <- Sys.getenv("DERIBIT_ANALYSIS_ROOT", unset = "")
    if (nzchar(env_root) && dir.exists(env_root)) {
      env_root <- normalizePath(env_root, winslash = "/", mustWork = TRUE)
      if (repo_marker_files(env_root)) return(env_root)
    }
  }

  starts <- character()
  if (!is.null(start) && nzchar(start)) starts <- c(starts, start)
  script_path <- current_script_path()
  if (!is.null(script_path)) starts <- c(starts, dirname(script_path))
  starts <- c(starts, getwd())
  starts <- unique(normalizePath(starts, winslash = "/", mustWork = FALSE))

  for (s in starts) {
    cand <- s
    if (file.exists(cand) && !dir.exists(cand)) cand <- dirname(cand)
    repeat {
      if (repo_marker_files(cand)) return(normalizePath(cand, winslash = "/", mustWork = TRUE))
      parent <- dirname(cand)
      if (identical(parent, cand)) break
      cand <- parent
    }
  }

  stop(
    "Could not resolve repository root. Run from the repository, ",
    "or set DERIBIT_ANALYSIS_ROOT to the directory containing README.md, run_all.R, and R/.",
    call. = FALSE
  )
}

require_repo_file <- function(path, label = path) {
  if (!file.exists(path)) {
    stop("Missing required repository file: ", label, " (", path, ")", call. = FALSE)
  }
  normalizePath(path, winslash = "/", mustWork = TRUE)
}
