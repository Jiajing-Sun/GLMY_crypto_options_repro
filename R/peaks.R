args=commandArgs(TRUE);asset=args[1];tag=paste0(tolower(asset),"_validated")
root=getwd();setwd('topology');Sys.setenv(DERIBIT_ANALYSIS_ROOT=getwd(),GLMY_END_DATE="2026-12-17")
source("00_config.R");glmy_load_config(getwd());source("R/common.R")
library(data.table);setDTthreads(1)
source('R/build_benchmark_null_evidence.R');source('R/fast_benchmark.R')
source('../topology_fast/solver.R');source('../topology_fast/lag.R')
config=override_config_from_args(make_default_config(),list(data_dir=file.path(root,'option_sources',asset),underlier=asset,run_tag=tag,topology_workers="3",use_binance="false"))
b=readRDS(config$analysis_bundle_path);out=file.path(config$output_dir,"same_grid");dir.create(out,showWarnings=FALSE)
idx=seq(1L,833L,3);d=b$network_map[[1]]$network_dates[idx]
terms=c('iv_tfi','flow_tfi','joint_score','iv_beta2_tfi','flow_beta2_tfi','joint_beta2_score')
run=function(t,r){
 set.seed(config$seed+1000L*t+r)
 nn=list()
 for(f in c("iv_spillover","flow_pressure")){
  n=b$network_map[[f]];lg=b$topology_map[[f]]$lambda_grid;lg=lg[lg>=quantile(lg,.7)]
  k=if(t==0)compute_tfi_series_from_weight_list(n$W_list[idx],lg,config,2L) else if(t==3)degree_preserving_tfi_null_series(n$W_list[idx],lg,config,2L) else compute_strong_tfi_for_series(if(t==1)block_shuffle_series(n$series_matrix,10) else bucket_label_randomize_series(n$series_matrix),n,config,lg,idx,2L)
  nn[[f]]=k
 }
 v=nn[[1]];w=nn[[2]]
 vals=cbind(v$beta1_tfi,w$beta1_tfi,compute_joint_index(v$beta1_tfi,w$beta1_tfi),v$beta2_tfi,w$beta2_tfi,compute_joint_index(v$beta2_tfi,w$beta2_tfi))
 stopifnot(all(is.finite(vals)))
 data.table(statistic=terms,replicate=r,peak=apply(vals,2,max),date=d[apply(vals,2,which.max)])
}
obs=run(0,0);fwrite(obs,file.path(out,'observed.csv'))
for(t in 1:3){
 ty=c('block_shuffle','bucket_label_randomization','degree_preserving_graph')[t]
 fn=file.path(out,paste0(ty,'.csv'));dt=if(file.exists(fn))fread(fn) else data.table()
 todo=setdiff(1:99,dt$replicate)
 for(g in split(todo,ceiling(seq_along(todo)/9))){
  batch=parallel::mclapply(g,function(i)run(t,i),mc.cores=if (.Platform$OS.type == "windows") 1L else 3L)
  stopifnot(all(sapply(batch,is.data.table)))
  dt=rbindlist(c(list(dt),batch));fwrite(dt,fn)
  message(Sys.time(),' ',ty,' ',max(g))
 }
}
pool=rbindlist(lapply(c('block_shuffle','bucket_label_randomization','degree_preserving_graph'),function(x)fread(file.path(out,paste0(x,'.csv')))[,null_type:=x]))
stopifnot(nrow(pool)==1782,all(is.finite(pool$peak)))
comp=merge(pool,obs[,.(statistic,observed_peak=peak,observed_date=date)],by="statistic")
summary=comp[,.(null_mean_peak=mean(peak),null_q95_peak=quantile(peak,.95),null_sd_peak=sd(peak),observed_peak=observed_peak[1],observed_date=observed_date[1],p_value_peak=(1+sum(peak>=observed_peak))/100),by=.(null_type,statistic)]
fwrite(summary,file.path(out,'summary.csv'))
