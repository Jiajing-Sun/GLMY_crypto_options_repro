# Calculate daily market pressure from locally selected monthly asset baskets.
suppressPackageStartupMessages(library(data.table))
args <- commandArgs(trailingOnly = TRUE)
if (length(args) != 4L) stop("Usage: Rscript market_pressure.R QUOTES MEMBERSHIP REFERENCE OUTPUT")
setDTthreads(2L)
start <- as.Date("2018-01-01")
end <- as.Date("2026-12-17")
components <- c("down_share","crash_share_10","drawdown20_share","median_abs_return","market_cap_shrink")
keys <- c("method","lagged_median_volume_floor_usd")
members <- fread(args[2L], select = c(keys,"month","slug"))
members[, month := as.Date(month)]
stopifnot(!anyDuplicated(members, by = c(keys,"month","slug")))
quotes <- fread(args[1L], select = c("slug","date","price","market_cap","total_volume"))
quotes[, date := as.Date(date)]
quotes <- quotes[date <= end & slug %in% members$slug]
stopifnot(!anyDuplicated(quotes, by = c("slug","date")))
setorder(quotes,slug,date)
quotes[!is.finite(total_volume) | total_volume <= 0 | !is.finite(price) | price <= 0, price := NA_real_]
quotes[!is.finite(market_cap) | market_cap <= 0, market_cap := NA_real_]
# Carry the valid pre-entry price history and require adjacent UTC dates for returns.
quotes[, c("ret","prev_cap","drawdown") := {
  adjacent <- (date - shift(date)) == 1L
  peak <- cummax(fifelse(is.finite(price),price,-Inf))
  list(fifelse(adjacent, price / shift(price)-1, NA_real_),
       fifelse(adjacent,shift(market_cap),NA_real_),price / peak-1)
}, by=slug]
eligible <- quotes[date >= start & is.finite(ret), .(slug,date,ret,prev_cap,market_cap,drawdown)]
eligible[, month := as.Date(format(date,"%Y-%m-01"))]
sample <- merge(eligible,members,by=c("slug","month"),allow.cartesian=TRUE)
out <- sample[, {
  match_cap <- is.finite(market_cap) & is.finite(prev_cap)
  cap_ratio <- if (any(match_cap)) sum(market_cap[match_cap])/sum(prev_cap[match_cap]) else NA_real_
  .(n_returns=.N,n_cap_pairs=sum(match_cap),down_share=mean(ret<0),
    crash_share_10=mean(ret<=-.10),drawdown20_share=mean(drawdown<=-.20),
    median_abs_return=median(abs(ret)),market_cap_shrink=max(0,1-cap_ratio))
},by=c(keys,"date","month")]
grid <- CJ(method=c("dynamic_top50","dynamic_top100","fixed100_clean"),
           lagged_median_volume_floor_usd=unique(members$lagged_median_volume_floor_usd),
           date=seq(start,end,by="day"))
grid[, month := as.Date(format(date,"%Y-%m-01"))]
counts <- members[, .(n_members=.N),by=c(keys,"month")]
out <- merge(merge(grid,out,by=c(keys,"date","month"),all.x=TRUE),counts,by=c(keys,"month"),all.x=TRUE)
for (field in c("n_returns","n_cap_pairs","n_members")) out[is.na(get(field)), (field) := 0L]
out[, pressure_valid := n_returns>=20 & n_cap_pairs>=20 &
      (method=="fixed100_clean" | (n_members>0 & n_returns/n_members>=.60 & n_cap_pairs/n_members>=.60))]
reference <- fread(args[3L])[scaler=="reference"][match(components,component)]
stopifnot(identical(reference$component,components),all(is.finite(reference$mean)),
          all(is.finite(reference$std)),all(reference$std>0))
zs <- sweep(sweep(as.matrix(out[, ..components]),2,reference$mean,"-"),2,reference$std,"/")
out[, pressure_reference := fifelse(pressure_valid,rowMeans(zs),NA_real_)]
setorderv(out,c(keys,"date"))
fwrite(out,args[4L])
