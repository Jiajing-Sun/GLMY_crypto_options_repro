# Summarize the signs and effect sizes across aligned design variants.
library(data.table)
baseline <- fread("two_asset_regimes_beta1.csv")
paired <- fread("external.csv")
summary <- fread("tables/si_s4_design_sensitivity_stability.csv")
specs <- c("baseline","core12","core24","roll30","roll60","roll90","step1","step7","band20","band40","lag2")
effects <- function(x) {
  gap <- function(category_name, field) {
    x[category == category_name, mean(get(field), na.rm=TRUE)] -
      x[category=="quiet", mean(get(field), na.rm=TRUE)]
  }
  data.table(btc_drawdown=gap("BTC-only","btc_future_min_drawdown30"),
             eth_drawdown=gap("ETH-only","eth_future_min_drawdown30"),
             synchronized_stable=gap("synchronized","stablecoin_stress_z"),
             synchronized_market=gap("synchronized","market_stress_index"))
}
original_effect <- effects(merge(baseline, paired[, .(date,stablecoin_stress_z,market_stress_index)],
                                by = "date", all.x = TRUE))
out <- rbindlist(lapply(specs, function(id) {
  x <- fread(file.path("cache","s4_sensitivity",paste0("aligned_",id,".csv")))
  m <- effects(x)
  values <- as.numeric(m[1])
  target <- as.numeric(original_effect[1])
  known <- is.finite(values) & is.finite(target) & target!=0
  cbind(data.table(spec_id=id),m,
        data.table(external_signs_preserved=paste0(sum(sign(values[known])==sign(target[known])),"/",sum(known))))
}))
summary[, external_signs_preserved := out$external_signs_preserved]
fwrite(cbind(summary,out[, !"external_signs_preserved"]),"tables/design_checked.csv")
