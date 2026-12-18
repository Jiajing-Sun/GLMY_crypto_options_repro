
resolve_local_analysis_root <- function() {
  env_root <- Sys.getenv("DERIBIT_ANALYSIS_ROOT", unset = "")
  if (nzchar(env_root) && dir.exists(env_root)) {
    return(normalizePath(env_root, winslash = "/", mustWork = TRUE))
  }
  wd <- normalizePath(getwd(), winslash = "/", mustWork = TRUE)
  if (file.exists(file.path(wd, "run_full_pipeline.R")) && dir.exists(file.path(wd, "R"))) {
    return(wd)
  }
  if (basename(wd) == "R" && file.exists(file.path(dirname(wd), "run_full_pipeline.R"))) {
    return(dirname(wd))
  }
  stop("Could not resolve analysis root for stream_binance_daily.R")
}

.analysis_root_sb <- resolve_local_analysis_root()
source(file.path(.analysis_root_sb, "R", "common_clean.R"))

aggregate_binance_chunk_to_daily <- function(lines, spot_symbol = "BTCUSDT") {
  lines <- lines[nzchar(lines)]
  if (!length(lines)) return(NULL)
  lines <- lines[!grepl("^s,t,trade\\s*$", lines)]
  if (!length(lines)) return(NULL)

  symbol <- stringi::stri_match_first_regex(lines, "^([^,]+),")[, 2]
  timestamp_ms <- suppressWarnings(as.numeric(stringi::stri_match_first_regex(
    lines, "^[^,]*,([0-9]{10,}),"
  )[, 2]))
  trade_json <- stringi::stri_match_first_regex(lines, '^[^,]*,[0-9]{10,},"(.*)"$')[, 2]

  keep <- !is.na(symbol) & symbol == spot_symbol & is.finite(timestamp_ms) & !is.na(trade_json)
  if (!any(keep)) return(NULL)

  trade_json <- gsub('\\"', '"', trade_json[keep], fixed = TRUE)
  timestamp_ms <- timestamp_ms[keep]

  price <- suppressWarnings(as.numeric(stringi::stri_match_first_regex(trade_json, '"p":"([0-9.]+)"')[, 2]))
  qty <- suppressWarnings(as.numeric(stringi::stri_match_first_regex(trade_json, '"q":"([0-9.]+)"')[, 2]))
  ok <- is.finite(price) & price > 0 & is.finite(qty) & qty > 0
  if (!any(ok)) return(NULL)

  dt <- data.table::data.table(
    date = timestamp_to_date_utc(timestamp_ms[ok]),
    price = price[ok],
    qty = qty[ok]
  )
  dt[, .(
    spot_num = sum(price * qty, na.rm = TRUE),
    qty_sum = sum(qty, na.rm = TRUE),
    n_trades = .N
  ), by = date][order(date)]
}

stream_single_binance_file <- function(path, chunk_lines = 150000L, spot_symbol = "BTCUSDT", verbose = TRUE) {
  con <- file(path, open = "r", encoding = "UTF-8")
  on.exit(close(con), add = TRUE)
  readLines(con, n = 1L, warn = FALSE)

  out_parts <- list()
  part_idx <- 1L
  chunk_id <- 0L

  repeat {
    chunk_id <- chunk_id + 1L
    lines <- readLines(con, n = chunk_lines, warn = FALSE)
    if (!length(lines)) break

    chunk_dt <- aggregate_binance_chunk_to_daily(lines, spot_symbol = spot_symbol)
    if (!is.null(chunk_dt) && nrow(chunk_dt)) {
      out_parts[[part_idx]] <- chunk_dt
      part_idx <- part_idx + 1L
    }
    if (isTRUE(verbose) && chunk_id %% 25L == 0L) {
      message(sprintf("  Binance %s :: chunk %d", basename(path), chunk_id))
    }
  }

  if (!length(out_parts)) return(data.table::data.table())
  out <- data.table::rbindlist(out_parts, use.names = TRUE, fill = TRUE)
  out <- out[, .(
    spot_num = sum(spot_num, na.rm = TRUE),
    qty_sum = sum(qty_sum, na.rm = TRUE),
    n_trades = sum(n_trades, na.rm = TRUE)
  ), by = date][order(date)]
  out
}

binance_checkpoint_path <- function(path, config) {
  dir_path <- file.path(config$cache_dir, "binance_file_aggregates")
  ensure_dir2(dir_path)
  file.path(dir_path, paste0(basename(path), ".rds"))
}

load_or_build_binance_daily <- function(config, verbose = TRUE) {
  cache_path <- file.path(config$cache_dir, sprintf("binance_daily_spot_%s.csv.gz", toupper(config$spot_symbol)))
  if (file.exists(cache_path) && !isTRUE(config$force_recompute)) {
    out <- data.table::fread(cache_path)
    out[, date := as.Date(date)]
    return(out[order(date)])
  }

  if (!dir.exists(config$binance_data_dir)) {
    return(data.table::data.table())
  }

  files <- sort(list.files(config$binance_data_dir, pattern = "\\.csv$", full.names = TRUE))
  if (!length(files)) return(data.table::data.table())

  parts <- vector("list", length(files))
  for (i in seq_along(files)) {
    checkpoint_path <- binance_checkpoint_path(files[i], config)
    if (file.exists(checkpoint_path) && !isTRUE(config$force_recompute)) {
      message(sprintf("Reusing Binance spot cache %d/%d: %s", i, length(files), basename(files[i])))
      parts[[i]] <- readRDS(checkpoint_path)
    } else {
      message(sprintf("Parsing Binance spot file %d/%d: %s", i, length(files), basename(files[i])))
      parts[[i]] <- stream_single_binance_file(
        files[i],
        chunk_lines = max(250000L, config$chunk_lines),
        spot_symbol = config$spot_symbol,
        verbose = verbose
      )
      saveRDS(parts[[i]], checkpoint_path)
    }
  }

  out <- data.table::rbindlist(parts, use.names = TRUE, fill = TRUE)
  if (!nrow(out)) return(out)

  out <- out[, .(
    spot_num = sum(spot_num, na.rm = TRUE),
    qty_sum = sum(qty_sum, na.rm = TRUE),
    n_trades = sum(n_trades, na.rm = TRUE)
  ), by = date][order(date)]
  out[, spot_binance := data.table::fifelse(qty_sum > 0, spot_num / qty_sum, NA_real_)]

  data.table::fwrite(out, cache_path)
  out
}
