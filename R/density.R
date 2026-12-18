library(data.table)
for (a in c('BTC','ETH')){
 data=readRDS(file.path("topology/cache",paste0(tolower(a),"_validated"),"analysis_bundle_dual_graphs.rds"))
 x=data$network_map[['iv_spillover']]
 corrs=vapply(x$end_idx,function(j){
   m=cor(x$series_matrix[(j-44):j,],use="pairwise.complete.obs")
   abs(m[upper.tri(m)])
 },numeric(153))
 stopifnot(all(is.finite(corrs)),ncol(corrs)==833L)
 threshold=quantile(corrs,.85)
 density=colMeans(corrs>=threshold)
 old=apply(corrs,2,function(v)mean(v>=quantile(v,.85)))
 stopifnot(all(old==23/153),sd(density)>0)
 print(c(a,threshold,range(density)))
 fwrite(data.table(date=x$network_dates,threshold=threshold,backbone_density=density,within_window=old),paste0("tables/fixed_threshold_",a,".csv"))
}
