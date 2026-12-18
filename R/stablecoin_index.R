# Rebuild the published daily index from date-aligned provider components.
library(data.table)
path <- "chain/stablecoin_components.csv"
if (!file.exists(path)) stop("Supply stablecoin_components.csv or a validated stablecoin_daily.csv.")
x <- fread(path)
required <- c("date","uniswap_depeg_bps","curve_imbalance","aave_liquidation_usd")
stopifnot(all(required %in% names(x)), !anyDuplicated(x$date))
x[, date := as.Date(date)]
setorder(x,date)
eligible <- x$date >= as.Date("2022-01-01") & x$date <= as.Date("2026-12-17")
joint <- eligible & complete.cases(x[, ..required])
stopifnot(!any(x[joint,aave_liquidation_usd] < 0))
x[, stablecoin_stress_z := NA_real_]
x[joint, stablecoin_stress_z := as.numeric(scale(uniswap_depeg_bps) +
  scale(curve_imbalance) + scale(log1p(aave_liquidation_usd)))]
fwrite(x,"chain/stablecoin_daily.csv")
