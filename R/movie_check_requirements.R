packages <- c("data.table", "ggplot2", "patchwork", "ggraph", "igraph", "ggrepel", "ragg", "jsonlite")
missing <- packages[!vapply(packages, requireNamespace, quietly = TRUE, FUN.VALUE = logical(1))]
if (length(missing)) {
  stop("Install missing R packages before rendering: ", paste(missing, collapse = ", "), call. = FALSE)
}
executables <- Sys.which(c("ffmpeg", "ffprobe"))
if (any(!nzchar(executables))) {
  stop("Install FFmpeg and put ffmpeg and ffprobe on PATH.", call. = FALSE)
}
encoders <- system2(executables[["ffmpeg"]], c("-hide_banner", "-encoders"), stdout = TRUE, stderr = TRUE)
if (!any(grepl("\\blibx264\\b", encoders))) {
  stop("FFmpeg must include the libx264 encoder.", call. = FALSE)
}
