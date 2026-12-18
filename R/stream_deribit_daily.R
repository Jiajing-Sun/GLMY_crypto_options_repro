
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
  stop("Could not resolve analysis root for stream_deribit_daily.R")
}

.analysis_root_sd <- resolve_local_analysis_root()
source(file.path(.analysis_root_sd, "R", "common_clean.R"))

# chunked streaming so the full five-year raw archive can be processed
# file-by-file without loading entire monthly exports into memory.
parse_instrument_name_vec <- function(instr) {
  m <- stringi::stri_match_first_regex(
    instr,
    "^([A-Z]+)-([0-9]{1,2})([A-Z]{3})([0-9]{2})-([0-9]+(?:\\.[0-9]+)?)-([CP])$"
  )
  mon_map <- c(JAN = 1L, FEB = 2L, MAR = 3L, APR = 4L, MAY = 5L, JUN = 6L,
               JUL = 7L, AUG = 8L, SEP = 9L, OCT = 10L, NOV = 11L, DEC = 12L)
  underlier <- m[, 2]
  day <- suppressWarnings(as.integer(m[, 3]))
  mon <- unname(mon_map[m[, 4]])
  year <- 2000L + suppressWarnings(as.integer(m[, 5]))
  strike <- suppressWarnings(as.numeric(m[, 6]))
  cp_flag <- m[, 7]

  expiry_date <- rep(as.Date(NA), length(instr))
  valid_date <- is.finite(day) & is.finite(mon) & is.finite(year)
  if (any(valid_date)) {
    expiry_chr <- sprintf("%04d-%02d-%02d", year[valid_date], mon[valid_date], day[valid_date])
    expiry_date[valid_date] <- as.Date(expiry_chr, format = "%Y-%m-%d")
  }

  data.table::data.table(
    underlier = underlier,
    expiry_date = expiry_date,
    strike = strike,
    cp_flag = cp_flag
  )
}

stage1_checkpoint_path <- function(path, config) {
  file.path(config$stage1_dir, paste0(basename(path), ".", config$stage1_schema_tag, ".rds"))
}

stage1_output_diagnostics <- function(out, path) {
  source_size <- suppressWarnings(as.numeric(file.info(path)$size))
  audit <- out$audit
  daily <- out$daily

  if (is.null(audit) || !nrow(audit)) {
    return(list(
      invalid = TRUE,
      reason = "missing audit metadata",
      rows_seen = NA_real_,
      rows_parsed = NA_real_,
      rows_bucketed = NA_real_,
      n_daily_rows = if (is.null(daily)) NA_real_ else nrow(daily),
      source_size = source_size
    ))
  }

  rows_seen <- suppressWarnings(as.numeric(audit$rows_seen[1L]))
  rows_parsed <- suppressWarnings(as.numeric(audit$rows_parsed[1L]))
  rows_bucketed <- suppressWarnings(as.numeric(audit$rows_bucketed[1L]))
  n_daily_audit <- suppressWarnings(as.numeric(audit$n_daily_node_rows[1L]))
  n_daily_rows <- if (is.null(daily)) NA_real_ else nrow(daily)

  invalid <- FALSE
  reason <- NULL

  if (is.finite(source_size) && source_size > 0) {
    if ((!is.finite(rows_seen) || rows_seen <= 0) &&
        (!is.finite(rows_parsed) || rows_parsed <= 0) &&
        (!is.finite(rows_bucketed) || rows_bucketed <= 0) &&
        (!is.finite(n_daily_rows) || n_daily_rows <= 0)) {
      invalid <- TRUE
      reason <- "non-empty source file but cached checkpoint contains zero rows throughout"
    } else if (is.finite(rows_seen) && rows_seen > 0 &&
               (!is.finite(rows_parsed) || rows_parsed <= 0) &&
               (!is.finite(rows_bucketed) || rows_bucketed <= 0) &&
               (!is.finite(n_daily_rows) || n_daily_rows <= 0) &&
               (!is.finite(n_daily_audit) || n_daily_audit <= 0)) {
      invalid <- TRUE
      reason <- "stage-1 parser saw rows but failed to extract any usable trades"
    }
  }

  list(
    invalid = invalid,
    reason = reason,
    rows_seen = rows_seen,
    rows_parsed = rows_parsed,
    rows_bucketed = rows_bucketed,
    n_daily_rows = n_daily_rows,
    source_size = source_size
  )
}

read_stage1_checkpoint <- function(path, config, verbose = TRUE) {
  checkpoint_path <- stage1_checkpoint_path(path, config)
  if (!file.exists(checkpoint_path)) return(NULL)

  out <- readRDS(checkpoint_path)
  diag <- stage1_output_diagnostics(out, path)
  if (!isTRUE(diag$invalid)) return(out)

  if (isTRUE(verbose)) {
    message(sprintf(
      "  ignoring invalid stage-1 checkpoint for %s: %s",
      basename(path),
      diag$reason
    ))
  }
  append_line_utf8(
    sprintf("[%s] Stage 1 invalid checkpoint: %s -> %s",
            format(Sys.time(), "%Y-%m-%d %H:%M:%S"),
            basename(path),
            diag$reason),
    config$status_log
  )
  NULL
}

read_trade_file_header <- function(path) {
  con <- file(path, open = "r", encoding = "UTF-8")
  on.exit(close(con), add = TRUE)
  out <- readLines(con, n = 1L, warn = FALSE)
  if (!length(out)) "" else out[1L]
}

is_compact_trade_file <- function(path) {
  grepl("^s,t,trade\\s*$", trimws(read_trade_file_header(path)))
}

is_structured_trade_file <- function(path) {
  header <- strsplit(gsub('"', "", read_trade_file_header(path), fixed = TRUE), ",", fixed = TRUE)[[1L]]
  any(trimws(header) %in% c("trade_instrument_name", "instrument_name"))
}

direction_to_sign <- function(x) {
  x <- tolower(trimws(as.character(x)))
  out <- rep(0, length(x))
  out[x == "buy"] <- 1
  out[x == "sell"] <- -1
  out
}

stream_single_deribit_file_vroom <- function(path, verbose = TRUE) {
  require_local_packages("vroom")

  file_info <- file.info(path)
  if (isTRUE(verbose)) {
    message("  vroom ingest: ", basename(path))
  }

  raw <- vroom::vroom(
    path,
    col_select = c("t", "trade"),
    delim = ",",
    progress = FALSE,
    show_col_types = FALSE,
    altrep = FALSE
  )

  outer_timestamp_ms <- suppressWarnings(as.numeric(raw$t))
  trade_raw <- raw$trade
  pat_chr <- function(key) {
    sprintf(
      '(?:\\\\\\\\\\"%1$s\\\\\\\\\\":\\\\\\\\\\"|\\\\\\\\%1$s\\\\\\\\:\\\\\\\\)([^\\\\\\\\\\",}]+)',
      key
    )
  }
  pat_num <- function(key) {
    sprintf(
      '(?:\\\\\\\\\\"%1$s\\\\\\\\\\":|\\\\\\\\%1$s\\\\\\\\:)([-0-9.]+)',
      key
    )
  }

  instr <- stringi::stri_match_first_regex(trade_raw, pat_chr("instrument_name"))[, 2]
  trade_timestamp_ms <- suppressWarnings(as.numeric(stringi::stri_match_first_regex(trade_raw, pat_num("timestamp"))[, 2]))
  iv <- suppressWarnings(as.numeric(stringi::stri_match_first_regex(trade_raw, pat_num("iv"))[, 2]))
  amount <- suppressWarnings(as.numeric(stringi::stri_match_first_regex(trade_raw, pat_num("amount"))[, 2]))
  index_price <- suppressWarnings(as.numeric(stringi::stri_match_first_regex(trade_raw, pat_num("index_price"))[, 2]))
  price <- suppressWarnings(as.numeric(stringi::stri_match_first_regex(trade_raw, pat_num("price"))[, 2]))
  mark_price <- suppressWarnings(as.numeric(stringi::stri_match_first_regex(trade_raw, pat_num("mark_price"))[, 2]))
  direction <- stringi::stri_match_first_regex(trade_raw, pat_chr("direction"))[, 2]

  timestamp_ms <- ifelse(is.finite(trade_timestamp_ms), trade_timestamp_ms, outer_timestamp_ms)
  parsed <- parse_instrument_name_vec(instr)
  dt <- data.table::data.table(
    timestamp_ms = timestamp_ms,
    datetime_utc = as.POSIXct(timestamp_ms / 1000, origin = "1970-01-01", tz = "UTC"),
    date = timestamp_to_date_utc(timestamp_ms),
    instrument_name = instr,
    iv = iv,
    amount = amount,
    index_price = index_price,
    price = price,
    mark_price = mark_price,
    direction = direction
  )
  dt <- cbind(dt, parsed)
  dt <- dt[!is.na(instrument_name) & !is.na(expiry_date) & is.finite(strike)]
  rows_parsed <- nrow(dt)

  if (!nrow(dt)) {
    audit <- data.table::data.table(
      file_path = normalizePath(path, winslash = "/", mustWork = TRUE),
      file_name = basename(path),
      file_size_gb = as.numeric(file_info$size) / 1024^3,
      rows_seen = nrow(raw),
      rows_parsed = 0L,
      rows_bucketed = 0L,
      min_timestamp = NA_real_,
      max_timestamp = NA_real_,
      min_date = NA_character_,
      max_date = NA_character_,
      n_daily_node_rows = 0L,
      header = "vroom(t,trade)"
    )
    return(list(audit = audit, daily = data.table::data.table()))
  }

  dt <- bucket_deribit_trades(dt)
  min_ts <- if (nrow(dt)) min(dt$timestamp_ms) else NA_real_
  max_ts <- if (nrow(dt)) max(dt$timestamp_ms) else NA_real_

  daily <- if (nrow(dt)) {
    dt[, .(
      iv_num = sum(iv_dec * amount, na.rm = TRUE),
      vol = sum(amount, na.rm = TRUE),
      n_trades = .N,
      spot_num = sum(index_price * amount, na.rm = TRUE),
      gross_premium_usd = sum(premium_usd, na.rm = TRUE),
      signed_premium_usd = sum(signed_premium_usd, na.rm = TRUE),
      gross_mark_gap_usd = sum(gross_mark_gap_usd, na.rm = TRUE),
      signed_mark_gap_usd = sum(signed_mark_gap_usd, na.rm = TRUE),
      buy_premium_usd = sum(buy_premium_usd, na.rm = TRUE),
      sell_premium_usd = sum(sell_premium_usd, na.rm = TRUE)
    ), by = .(date, underlier, node, expiry_bucket, mny_bucket, cp_flag)]
  } else {
    data.table::data.table()
  }
  data.table::setorder(daily, date, node)

  audit <- data.table::data.table(
    file_path = normalizePath(path, winslash = "/", mustWork = TRUE),
    file_name = basename(path),
    file_size_gb = as.numeric(file_info$size) / 1024^3,
    rows_seen = nrow(raw),
    rows_parsed = rows_parsed,
    rows_bucketed = nrow(dt),
    min_timestamp = min_ts,
    max_timestamp = max_ts,
    min_date = if (is.finite(min_ts)) as.character(timestamp_to_date_utc(min_ts)) else NA_character_,
    max_date = if (is.finite(max_ts)) as.character(timestamp_to_date_utc(max_ts)) else NA_character_,
    n_daily_node_rows = nrow(daily),
    header = "vroom(t,trade)"
  )

  rm(raw, trade_raw, instr, iv, amount, index_price, price, mark_price, direction, parsed, dt)
  invisible(gc())

  list(audit = audit, daily = daily)
}

stream_single_deribit_file_structured <- function(path, verbose = TRUE) {
  file_info <- file.info(path)
  header_dt <- data.table::fread(path, nrows = 0L, showProgress = FALSE)
  available_cols <- names(header_dt)
  select_cols <- intersect(
    c(
      "t",
      "trade_timestamp",
      "timestamp",
      "trade_instrument_name",
      "instrument_name",
      "trade_iv",
      "iv",
      "trade_amount",
      "amount",
      "trade_contracts",
      "contracts",
      "trade_index_price",
      "index_price",
      "trade_price",
      "price",
      "trade_mark_price",
      "mark_price",
      "trade_direction",
      "direction"
    ),
    available_cols
  )
  raw <- data.table::fread(path, select = select_cols, showProgress = verbose)

  pick_col <- function(dt, candidates, default = NA_real_) {
    for (nm in candidates) {
      if (nm %in% names(dt)) return(dt[[nm]])
    }
    rep(default, nrow(dt))
  }

  timestamp_ms <- suppressWarnings(as.numeric(pick_col(raw, c("trade_timestamp", "timestamp", "t"))))
  instrument_name <- as.character(pick_col(raw, c("trade_instrument_name", "instrument_name"), default = NA_character_))
  iv <- suppressWarnings(as.numeric(pick_col(raw, c("trade_iv", "iv"))))
  amount <- suppressWarnings(as.numeric(pick_col(raw, c("trade_amount", "amount", "trade_contracts", "contracts"))))
  index_price <- suppressWarnings(as.numeric(pick_col(raw, c("trade_index_price", "index_price"))))
  price <- suppressWarnings(as.numeric(pick_col(raw, c("trade_price", "price"))))
  mark_price <- suppressWarnings(as.numeric(pick_col(raw, c("trade_mark_price", "mark_price"))))
  direction <- as.character(pick_col(raw, c("trade_direction", "direction"), default = NA_character_))

  parsed <- parse_instrument_name_vec(instrument_name)
  dt <- data.table::data.table(
    timestamp_ms = timestamp_ms,
    datetime_utc = as.POSIXct(timestamp_ms / 1000, origin = "1970-01-01", tz = "UTC"),
    date = timestamp_to_date_utc(timestamp_ms),
    instrument_name = instrument_name,
    iv = iv,
    amount = amount,
    index_price = index_price,
    price = price,
    mark_price = mark_price,
    direction = direction
  )
  dt <- cbind(dt, parsed)
  dt <- dt[!is.na(instrument_name) & !is.na(expiry_date) & is.finite(strike)]
  rows_parsed <- nrow(dt)

  if (!nrow(dt)) {
    audit <- data.table::data.table(
      file_path = normalizePath(path, winslash = "/", mustWork = TRUE),
      file_name = basename(path),
      file_size_gb = as.numeric(file_info$size) / 1024^3,
      rows_seen = nrow(raw),
      rows_parsed = 0L,
      rows_bucketed = 0L,
      min_timestamp = NA_real_,
      max_timestamp = NA_real_,
      min_date = NA_character_,
      max_date = NA_character_,
      n_daily_node_rows = 0L,
      header = paste(available_cols, collapse = ",")
    )
    return(list(audit = audit, daily = data.table::data.table()))
  }

  dt <- bucket_deribit_trades(dt)
  min_ts <- if (nrow(dt)) min(dt$timestamp_ms) else NA_real_
  max_ts <- if (nrow(dt)) max(dt$timestamp_ms) else NA_real_

  daily <- if (nrow(dt)) {
    dt[, .(
      iv_num = sum(iv_dec * amount, na.rm = TRUE),
      vol = sum(amount, na.rm = TRUE),
      n_trades = .N,
      spot_num = sum(index_price * amount, na.rm = TRUE),
      gross_premium_usd = sum(premium_usd, na.rm = TRUE),
      signed_premium_usd = sum(signed_premium_usd, na.rm = TRUE),
      gross_mark_gap_usd = sum(gross_mark_gap_usd, na.rm = TRUE),
      signed_mark_gap_usd = sum(signed_mark_gap_usd, na.rm = TRUE),
      buy_premium_usd = sum(buy_premium_usd, na.rm = TRUE),
      sell_premium_usd = sum(sell_premium_usd, na.rm = TRUE)
    ), by = .(date, underlier, node, expiry_bucket, mny_bucket, cp_flag)]
  } else {
    data.table::data.table()
  }
  data.table::setorder(daily, date, node)

  audit <- data.table::data.table(
    file_path = normalizePath(path, winslash = "/", mustWork = TRUE),
    file_name = basename(path),
    file_size_gb = as.numeric(file_info$size) / 1024^3,
    rows_seen = nrow(raw),
    rows_parsed = rows_parsed,
    rows_bucketed = nrow(dt),
    min_timestamp = min_ts,
    max_timestamp = max_ts,
    min_date = if (is.finite(min_ts)) as.character(timestamp_to_date_utc(min_ts)) else NA_character_,
    max_date = if (is.finite(max_ts)) as.character(timestamp_to_date_utc(max_ts)) else NA_character_,
    n_daily_node_rows = nrow(daily),
    header = paste(available_cols, collapse = ",")
  )

  list(audit = audit, daily = daily)
}

process_stage1_file <- function(path, config, verbose = TRUE) {
  checkpoint_path <- stage1_checkpoint_path(path, config)
  if (!isTRUE(config$force_recompute)) {
    cached <- read_stage1_checkpoint(path, config, verbose = verbose)
    if (!is.null(cached)) return(cached)
  }

  if (is_structured_trade_file(path)) {
    out <- stream_single_deribit_file_structured(path, verbose = verbose)
  } else if (isTRUE(config$use_vroom_stage1) && is_compact_trade_file(path)) {
    out <- tryCatch(
      stream_single_deribit_file_vroom(path, verbose = verbose),
      error = function(e) {
        message(sprintf("  vroom path failed for %s; falling back to chunked streaming. Reason: %s", basename(path), conditionMessage(e)))
        stream_single_deribit_file(path, chunk_lines = config$chunk_lines, verbose = verbose)
      }
    )
    diag <- stage1_output_diagnostics(out, path)
    if (isTRUE(diag$invalid)) {
      message(sprintf(
        "  vroom path produced an invalid stage-1 parse for %s; falling back to chunked streaming. Reason: %s",
        basename(path),
        diag$reason
      ))
      append_line_utf8(
        sprintf("[%s] Stage 1 fallback: %s -> %s",
                format(Sys.time(), "%Y-%m-%d %H:%M:%S"),
                basename(path),
                diag$reason),
        config$status_log
      )
      out <- stream_single_deribit_file(path, chunk_lines = config$chunk_lines, verbose = verbose)
    }
  } else {
    out <- stream_single_deribit_file(path, chunk_lines = config$chunk_lines, verbose = verbose)
  }
  saveRDS(out, checkpoint_path)
  out
}

bucket_deribit_trades <- function(dt) {
  expiry_breaks_days <- c(0, 7, 30, 90, 180, 365, Inf)
  expiry_labels <- c("0-7d", "7-30d", "30-90d", "90-180d", "180-365d", "365d+")

  mny_breaks_abslog <- c(0, 0.02, 0.05, 0.10, Inf)
  mny_labels <- c("ATM", "Near", "OTM", "Far")

  dt[, expiry_dt := as.POSIXct(paste(expiry_date, "08:00:00"), tz = "UTC")]
  dt[, tte_days := as.numeric(difftime(expiry_dt, datetime_utc, units = "days"))]
  dt <- dt[is.finite(tte_days) & tte_days >= 0]

  dt[, amount := ifelse(is.finite(amount) & amount > 0, amount, 1)]
  dt[, iv_dec := iv / 100]
  dt <- dt[is.finite(iv_dec) & iv_dec > 0 & iv_dec < 5]
  dt <- dt[is.finite(index_price) & index_price > 0]
  dt[, price := ifelse(is.finite(price) & price > 0, price, NA_real_)]
  dt[, mark_price := ifelse(is.finite(mark_price) & mark_price > 0, mark_price, NA_real_)]
  dt <- dt[is.finite(price)]
  dt[, direction_sign := direction_to_sign(direction)]

  dt[, log_mny := log(strike / index_price)]
  dt <- dt[is.finite(log_mny)]

  dt[, expiry_bucket := cut(tte_days,
                            breaks = expiry_breaks_days,
                            labels = expiry_labels,
                            include.lowest = TRUE,
                            right = TRUE)]
  dt[, mny_bucket := cut(abs(log_mny),
                         breaks = mny_breaks_abslog,
                         labels = mny_labels,
                         include.lowest = TRUE,
                         right = FALSE)]
  dt <- dt[!is.na(expiry_bucket) & !is.na(mny_bucket) & cp_flag %in% c("C", "P")]
  dt[, node := paste(expiry_bucket, mny_bucket, cp_flag, sep = "|")]
  dt[, premium_usd := amount * price * index_price]
  dt[, signed_premium_usd := direction_sign * premium_usd]
  dt[, gross_mark_gap_usd := amount * abs(price - mark_price) * index_price]
  dt[, signed_mark_gap_usd := direction_sign * amount * (price - mark_price) * index_price]
  dt[, buy_premium_usd := ifelse(direction_sign > 0, premium_usd, 0)]
  dt[, sell_premium_usd := ifelse(direction_sign < 0, premium_usd, 0)]

  dt
}

aggregate_chunk_to_daily <- function(lines) {
  lines <- lines[nzchar(lines)]
  if (!length(lines)) return(list(audit = NULL, daily = NULL))
  lines <- lines[!grepl("^s,t,trade\\s*$", lines)]
  if (!length(lines)) return(list(audit = NULL, daily = NULL))

  outer_timestamp_ms <- suppressWarnings(as.numeric(stringi::stri_match_first_regex(
    lines, "^[^,]*,([0-9]{10,}),"
  )[, 2]))
  trade_json <- stringi::stri_match_first_regex(lines, '^[^,]*,[0-9]{10,},"(.*)"$')[, 2]

  keep <- is.finite(outer_timestamp_ms) & !is.na(trade_json)
  if (!any(keep)) return(list(audit = NULL, daily = NULL))
  outer_timestamp_ms <- outer_timestamp_ms[keep]
  trade_json <- trade_json[keep]
  trade_json <- gsub('\\"', '"', trade_json, fixed = TRUE)

  trade_timestamp_ms <- suppressWarnings(as.numeric(stringi::stri_match_first_regex(trade_json, '"timestamp":([0-9]{10,})')[, 2]))
  timestamp_ms <- ifelse(is.finite(trade_timestamp_ms), trade_timestamp_ms, outer_timestamp_ms)
  instr <- stringi::stri_match_first_regex(trade_json, '"instrument_name":"([^"]+)"')[, 2]
  iv <- suppressWarnings(as.numeric(stringi::stri_match_first_regex(trade_json, '"iv":([0-9.]+)')[, 2]))
  amount <- suppressWarnings(as.numeric(stringi::stri_match_first_regex(trade_json, '"amount":([0-9.]+)')[, 2]))
  index_price <- suppressWarnings(as.numeric(stringi::stri_match_first_regex(trade_json, '"index_price":([0-9.]+)')[, 2]))
  price <- suppressWarnings(as.numeric(stringi::stri_match_first_regex(trade_json, '"price":([-0-9.]+)')[, 2]))
  mark_price <- suppressWarnings(as.numeric(stringi::stri_match_first_regex(trade_json, '"mark_price":([-0-9.]+)')[, 2]))
  direction <- stringi::stri_match_first_regex(trade_json, '"direction":"([^"]+)"')[, 2]

  parsed <- parse_instrument_name_vec(instr)
  dt <- data.table::data.table(
    timestamp_ms = timestamp_ms,
    datetime_utc = as.POSIXct(timestamp_ms / 1000, origin = "1970-01-01", tz = "UTC"),
    date = timestamp_to_date_utc(timestamp_ms),
    instrument_name = instr,
    iv = iv,
    amount = amount,
    index_price = index_price,
    price = price,
    mark_price = mark_price,
    direction = direction
  )
  dt <- cbind(dt, parsed)
  dt <- dt[!is.na(instrument_name) & !is.na(expiry_date) & is.finite(strike)]
  if (!nrow(dt)) {
    audit <- data.table::data.table(
      rows_seen = length(lines),
      rows_parsed = 0L,
      rows_bucketed = 0L,
      min_timestamp = NA_real_,
      max_timestamp = NA_real_
    )
    return(list(audit = audit, daily = NULL))
  }

  dt <- bucket_deribit_trades(dt)

  audit <- data.table::data.table(
    rows_seen = length(lines),
    rows_parsed = sum(keep),
    rows_bucketed = nrow(dt),
    min_timestamp = if (nrow(dt)) min(dt$timestamp_ms) else NA_real_,
    max_timestamp = if (nrow(dt)) max(dt$timestamp_ms) else NA_real_
  )

  if (!nrow(dt)) return(list(audit = audit, daily = NULL))

  daily <- dt[, .(
    iv_num = sum(iv_dec * amount, na.rm = TRUE),
    vol = sum(amount, na.rm = TRUE),
    n_trades = .N,
    spot_num = sum(index_price * amount, na.rm = TRUE),
    gross_premium_usd = sum(premium_usd, na.rm = TRUE),
    signed_premium_usd = sum(signed_premium_usd, na.rm = TRUE),
    gross_mark_gap_usd = sum(gross_mark_gap_usd, na.rm = TRUE),
    signed_mark_gap_usd = sum(signed_mark_gap_usd, na.rm = TRUE),
    buy_premium_usd = sum(buy_premium_usd, na.rm = TRUE),
    sell_premium_usd = sum(sell_premium_usd, na.rm = TRUE)
  ), by = .(date, underlier, node, expiry_bucket, mny_bucket, cp_flag)]

  list(audit = audit, daily = daily)
}

stream_single_deribit_file <- function(path, chunk_lines = 100000L, verbose = TRUE) {
  file_info <- file.info(path)
  con <- file(path, open = "r", encoding = "UTF-8")
  on.exit(close(con), add = TRUE)

  header <- readLines(con, n = 1L, warn = FALSE)
  total_rows_seen <- 0L
  total_rows_parsed <- 0L
  total_rows_bucketed <- 0L
  min_ts <- Inf
  max_ts <- -Inf
  daily_parts <- list()
  part_idx <- 1L
  chunk_id <- 0L

  repeat {
    chunk_id <- chunk_id + 1L
    lines <- readLines(con, n = chunk_lines, warn = FALSE)
    if (!length(lines)) break

    chunk_out <- aggregate_chunk_to_daily(lines)
    if (!is.null(chunk_out$audit)) {
      total_rows_seen <- total_rows_seen + chunk_out$audit$rows_seen
      total_rows_parsed <- total_rows_parsed + chunk_out$audit$rows_parsed
      total_rows_bucketed <- total_rows_bucketed + chunk_out$audit$rows_bucketed
      if (is.finite(chunk_out$audit$min_timestamp)) min_ts <- min(min_ts, chunk_out$audit$min_timestamp)
      if (is.finite(chunk_out$audit$max_timestamp)) max_ts <- max(max_ts, chunk_out$audit$max_timestamp)
    }
    if (!is.null(chunk_out$daily) && nrow(chunk_out$daily)) {
      daily_parts[[part_idx]] <- chunk_out$daily
      part_idx <- part_idx + 1L
    }
    if (isTRUE(verbose) && chunk_id %% 25L == 0L) {
      message(sprintf(
        "  %s :: chunk %d, kept %s rows",
        basename(path),
        chunk_id,
        format(total_rows_bucketed, big.mark = ",")
      ))
    }
  }

  daily <- if (length(daily_parts)) {
    out <- data.table::rbindlist(daily_parts, use.names = TRUE)
    out <- out[, .(
      iv_num = sum(iv_num, na.rm = TRUE),
      vol = sum(vol, na.rm = TRUE),
      n_trades = sum(n_trades, na.rm = TRUE),
      spot_num = sum(spot_num, na.rm = TRUE),
      gross_premium_usd = sum(gross_premium_usd, na.rm = TRUE),
      signed_premium_usd = sum(signed_premium_usd, na.rm = TRUE),
      gross_mark_gap_usd = sum(gross_mark_gap_usd, na.rm = TRUE),
      signed_mark_gap_usd = sum(signed_mark_gap_usd, na.rm = TRUE),
      buy_premium_usd = sum(buy_premium_usd, na.rm = TRUE),
      sell_premium_usd = sum(sell_premium_usd, na.rm = TRUE)
    ), by = .(date, underlier, node, expiry_bucket, mny_bucket, cp_flag)]
    data.table::setorder(out, date, node)
    out
  } else {
    data.table::data.table()
  }

  audit <- data.table::data.table(
    file_path = normalizePath(path, winslash = "/", mustWork = TRUE),
    file_name = basename(path),
    file_size_gb = as.numeric(file_info$size) / 1024^3,
    rows_seen = total_rows_seen,
    rows_parsed = total_rows_parsed,
    rows_bucketed = total_rows_bucketed,
    min_timestamp = if (is.finite(min_ts)) min_ts else NA_real_,
    max_timestamp = if (is.finite(max_ts)) max_ts else NA_real_,
    min_date = if (is.finite(min_ts)) as.character(timestamp_to_date_utc(min_ts)) else NA_character_,
    max_date = if (is.finite(max_ts)) as.character(timestamp_to_date_utc(max_ts)) else NA_character_,
    n_daily_node_rows = nrow(daily),
    header = if (length(header)) header[1L] else ""
  )

  list(audit = audit, daily = daily)
}

parse_file_date_range <- function(path) {
  m <- stringi::stri_match_first_regex(basename(path), "^([0-9]{8})-([0-9]{8})\\.csv$")
  if (is.na(m[1L, 2L]) || is.na(m[1L, 3L])) {
    return(list(start = as.Date(NA), end = as.Date(NA)))
  }
  list(
    start = as.Date(m[1L, 2L], format = "%Y%m%d"),
    end = as.Date(m[1L, 3L], format = "%Y%m%d")
  )
}

run_daily_aggregate_stage <- function(config, verbose = TRUE) {
  files <- list.files(config$data_dir, pattern = "\\.csv$", full.names = TRUE)
  files <- sort(files)
  if (!length(files)) stop("No Deribit CSV files found in ", config$data_dir)
  if (!is.na(config$max_files)) files <- files[seq_len(min(length(files), config$max_files))]

  message("Daily aggregation will scan ", length(files), " file(s).")
  append_line_utf8(
    sprintf("[%s] Stage 1 start: scanning %d Deribit files", format(Sys.time(), "%Y-%m-%d %H:%M:%S"), length(files)),
    config$status_log
  )

  audits <- vector("list", length(files))
  daily_parts <- vector("list", length(files))

  cached_idx <- if (isTRUE(config$force_recompute)) {
    integer()
  } else {
    which(vapply(files, function(x) {
      !is.null(read_stage1_checkpoint(x, config, verbose = FALSE))
    }, logical(1L)))
  }
  uncached_idx <- setdiff(seq_along(files), cached_idx)

  for (i in cached_idx) {
    message(sprintf("[%d/%d] Reusing cached stage-1 aggregate for %s", i, length(files), basename(files[i])))
    append_line_utf8(
      sprintf("[%s] Stage 1 progress: file %d/%d -> %s (cached)", format(Sys.time(), "%Y-%m-%d %H:%M:%S"), i, length(files), basename(files[i])),
      config$status_log
    )
    out <- read_stage1_checkpoint(files[i], config, verbose = FALSE)
    audits[[i]] <- data.table::as.data.table(out$audit)
    daily_parts[[i]] <- data.table::as.data.table(out$daily)
  }

  file_workers <- max(1L, as.integer(config$file_workers))
  if (length(uncached_idx)) {
    batches <- split(uncached_idx, ceiling(seq_along(uncached_idx) / file_workers))
    for (batch_id in seq_along(batches)) {
      batch_idx <- batches[[batch_id]]
      batch_paths <- files[batch_idx]
      batch_labels <- paste(basename(batch_paths), collapse = ", ")
      message(sprintf("Stage 1 batch %d/%d: %s", batch_id, length(batches), batch_labels))
      append_line_utf8(
        sprintf("[%s] Stage 1 batch %d/%d start: %s", format(Sys.time(), "%Y-%m-%d %H:%M:%S"), batch_id, length(batches), batch_labels),
        config$status_log
      )

      if (length(batch_paths) == 1L || file_workers == 1L) {
        batch_out <- list(process_stage1_file(batch_paths[1L], config, verbose = verbose))
      } else {
        batch_out <- parallel::mclapply(
          batch_paths,
          FUN = function(path) process_stage1_file(path, config, verbose = FALSE),
          mc.cores = min(file_workers, length(batch_paths))
        )
      }

      for (j in seq_along(batch_idx)) {
        i <- batch_idx[j]
        out <- batch_out[[j]]
        audits[[i]] <- data.table::as.data.table(out$audit)
        daily_parts[[i]] <- data.table::as.data.table(out$daily)
        append_line_utf8(
          sprintf("[%s] Stage 1 progress: file %d/%d -> %s", format(Sys.time(), "%Y-%m-%d %H:%M:%S"), i, length(files), basename(files[i])),
          config$status_log
        )
      }
    }
  }

  range_info <- lapply(files, parse_file_date_range)
  overlap_rows <- vector("list", length(files))
  coverage_end <- as.Date(NA)
  for (i in seq_along(files)) {
    info <- range_info[[i]]
    cutoff_date <- as.Date(NA)
    dropped_rows <- 0L
    dropped_dates <- 0L

    if (!is.na(info$start) && !is.na(coverage_end) && info$start <= coverage_end &&
        !is.null(daily_parts[[i]]) && nrow(daily_parts[[i]])) {
      cutoff_date <- coverage_end
      before_rows <- nrow(daily_parts[[i]])
      before_dates <- data.table::uniqueN(daily_parts[[i]]$date)
      daily_parts[[i]] <- daily_parts[[i]][date > cutoff_date]
      dropped_rows <- before_rows - nrow(daily_parts[[i]])
      dropped_dates <- before_dates - data.table::uniqueN(daily_parts[[i]]$date)
      append_line_utf8(
        sprintf("[%s] Stage 1 overlap trim: %s dropped %d node-day rows on dates <= %s",
                format(Sys.time(), "%Y-%m-%d %H:%M:%S"),
                basename(files[i]),
                dropped_rows,
                as.character(cutoff_date)),
        config$status_log
      )
    }

    kept_rows <- if (is.null(daily_parts[[i]])) 0L else nrow(daily_parts[[i]])
    if (!is.null(audits[[i]]) && nrow(audits[[i]])) {
      audits[[i]][, n_daily_node_rows_kept := kept_rows]
    }

    overlap_rows[[i]] <- data.table::data.table(
      file_name = basename(files[i]),
      range_start = info$start,
      range_end = info$end,
      overlap_cutoff = cutoff_date,
      dropped_node_day_rows = dropped_rows,
      kept_node_day_rows = kept_rows,
      dropped_dates = dropped_dates
    )

    if (!is.na(info$end)) {
      coverage_end <- if (is.na(coverage_end)) info$end else max(coverage_end, info$end)
    }
  }

  audit_dt <- data.table::rbindlist(audits, use.names = TRUE, fill = TRUE)
  daily_dt <- data.table::rbindlist(daily_parts, use.names = TRUE, fill = TRUE)
  overlap_dt <- data.table::rbindlist(overlap_rows, use.names = TRUE, fill = TRUE)
  daily_dt <- daily_dt[, .(
    iv_num = sum(iv_num, na.rm = TRUE),
    vol = sum(vol, na.rm = TRUE),
    n_trades = sum(n_trades, na.rm = TRUE),
    spot_num = sum(spot_num, na.rm = TRUE),
    gross_premium_usd = sum(gross_premium_usd, na.rm = TRUE),
    signed_premium_usd = sum(signed_premium_usd, na.rm = TRUE),
    gross_mark_gap_usd = sum(gross_mark_gap_usd, na.rm = TRUE),
    signed_mark_gap_usd = sum(signed_mark_gap_usd, na.rm = TRUE),
    buy_premium_usd = sum(buy_premium_usd, na.rm = TRUE),
    sell_premium_usd = sum(sell_premium_usd, na.rm = TRUE)
  ), by = .(date, underlier, node, expiry_bucket, mny_bucket, cp_flag)]
  daily_dt[, iv_w := data.table::fifelse(vol > 0, iv_num / vol, NA_real_)]
  daily_dt[, spot_w := data.table::fifelse(vol > 0, spot_num / vol, NA_real_)]
  daily_dt[, flow_pressure := data.table::fifelse(gross_premium_usd > 0, signed_premium_usd / gross_premium_usd, 0)]
  daily_dt[, mark_pressure := data.table::fifelse(gross_premium_usd > 0, signed_mark_gap_usd / gross_premium_usd, 0)]
  data.table::setorder(daily_dt, date, node)

  data.table::fwrite(audit_dt, file.path(config$output_dir, "data_audit.csv"))
  data.table::fwrite(overlap_dt, file.path(config$output_dir, "overlap_cleaning_manifest.csv"))
  data.table::fwrite(daily_dt, config$daily_aggregate_path)

  summary_lines <- c(
    sprintf("Files scanned: %d", nrow(audit_dt)),
    sprintf("Rows seen: %s", format(sum(audit_dt$rows_seen, na.rm = TRUE), big.mark = ",")),
    sprintf("Rows bucketed: %s", format(sum(audit_dt$rows_bucketed, na.rm = TRUE), big.mark = ",")),
    sprintf("Overlap-cleaned node-day rows dropped: %s", format(sum(overlap_dt$dropped_node_day_rows, na.rm = TRUE), big.mark = ",")),
    sprintf("Observed date range: %s to %s",
            min(daily_dt$date, na.rm = TRUE),
            max(daily_dt$date, na.rm = TRUE)),
    sprintf("Unique daily-node rows: %s", format(nrow(daily_dt), big.mark = ","))
  )
  write_lines_utf8(summary_lines, file.path(config$output_dir, "stage1_daily_aggregate_summary.txt"))
  append_line_utf8(
    sprintf("[%s] Stage 1 done: observed %s to %s",
            format(Sys.time(), "%Y-%m-%d %H:%M:%S"),
            min(daily_dt$date, na.rm = TRUE),
            max(daily_dt$date, na.rm = TRUE)),
    config$status_log
  )

  invisible(list(audit = audit_dt, daily = daily_dt))
}
