Sys.setenv(DERIBIT_ANALYSIS_ROOT=file.path(getwd(),'topology'))
setwd("topology")
source('00_config.R');glmy_load_config(getwd());source('R/common.R');source('R/build_topology_monitoring.R')
source('../topology_fast/solver.R'); library(data.table)
out='outputs/event_backbone_diagnostics/'
dir.create(out, recursive=TRUE, showWarnings=FALSE)
g=fread('../two_asset_regimes_beta1.csv');g[,date:=as.Date(date)];g[,sum_score:=btc_joint_score+eth_joint_score]
ev=fread('../tables/event_dictionary.csv');ev[,event_date:=as.Date(event_date)]
ev=rbind(ev,data.table(event_id='E027',event_date=g[category=='synchronized'][which.max(sum_score),date],label='Synchronized'))
sampling=list();anatomy=list();maxima=list();exposures=list()
for(a in c('BTC','ETH')){
 tag=paste0(tolower(a),'_validated');b=readRDS(file.path('cache',tag,'analysis_bundle_dual_graphs.rds'))
 sx=fread(file.path('outputs',tag,'signed_persistent_summary_all.csv'));sx[,date:=as.Date(date)]
 e=data.table(date=g$date)
 for(k in names(b$network_map)){
  h=b$network_map[[k]];lg=b$topology_map[[k]]$lambda_grid;lg=lg[lg>=quantile(lg,.70)];wt=trapz_weights(lg)
  f=if(k=='iv_spillover')'IV' else 'Flow'
  q=sx[family==k]
  stopifnot(all(g$date==q$date),all(g$date==h$network_dates),max(abs(b$topology_map[[k]]$topology_summary$tfi-q$full_beta1_tfi))<1e-9)
  samples=unique(c(sapply(ev$event_date,function(x)which.min(abs(as.numeric(g$date)-as.numeric(x)))),which.max(q$full_beta2_tfi)))
  ee=numeric(nrow(g));jj=neg=rep(NA_real_,nrow(g));keys=list()
  for(i in 1:nrow(g)){
   w=h$W_list[[i]];sg=h$sign_list[[i]];nm=rownames(w)
   cut=as.numeric(quantile(w[w>0],c(.75,.85,.9)));A=w>=cut[1];diag(A)=FALSE
   keys[[i]]=which(A)
   ee[i]=sum(wt*sapply(lg,function(x)sum(w>=x)))/sum(wt)
   neg[i]=mean(sg[A]<0)
   if(i>10)jj[i]=length(intersect(keys[[i]],keys[[i-10]]))/length(union(keys[[i]],keys[[i-10]]))
   if(i %in% samples){
    be=betti012_weights(w,cut)
    for(j in 1:3){
     ix=which(w>=cut[j],arr.ind=TRUE); ix=ix[order(w[ix],decreasing=TRUE),,drop=FALSE]
     from=nm[ix[,1]];to=nm[ix[,2]]; nd=length(nm);m=nrow(ix);ker=m-nd+be[j,1]
     parts=strsplit(nm,'|',fixed=TRUE);ex=sapply(parts,'[',1);mo=sapply(parts,'[',2);ty=sapply(parts,'[',3)
     active=sort(unique(c(ix)))
     rec=data.table(aligned_date=g$date[i],asset=a,family=f,regime=g$category[i],lambda_prob=c(.75,.85,.9)[j],lambda_value=cut[j],edge_count=m,beta0=be[j,1],beta1=be[j,2],beta2=be[j,3],ker=ker,im=ker-be[j,2],negative_edge_share=mean(sg[ix]<0),jaccard_vs_prior30d=if(j==1)jj[i] else NA_real_,put_incidence=mean(ty[c(ix)]=='P'),top_route=paste(from[1],to[1],sep=' -> '),active_nodes=length(active),expiry=paste(unique(ex[active]),collapse='/'),moneyness=paste(unique(mo[active]),collapse='/'),sides=paste(unique(ty[active]),collapse='/'),cross_expiry=sum(ex[ix[,1]]!=ex[ix[,2]]),cross_moneyness=sum(mo[ix[,1]]!=mo[ix[,2]]),peak2=i==which.max(q$full_beta2_tfi))
     anatomy[[length(anatomy)+1]]=rec
    }
   }
  }
  e[[f]]=ee
  plate=data.table(date=g$date,TFI1=q$full_beta1_tfi,TFI2=q$full_beta2_tfi,turnover=1-jj,neg=neg,persist=q$persistent_tfi)
  for(v in names(plate)[-1]){
   z=as.numeric(scale(plate[[v]]))
   for(j in seq_len(nrow(ev))){
    ix=which(g$date>=ev$event_date[j]-15 & g$date<=ev$event_date[j]+45)
    top=ix[which.max(z[ix])]
    maxima[[length(maxima)+1]]=data.table(event_id=ev$event_id[j],asset=a,family=f,metric=v,local_date=g$date[top],max_z=z[top])
   }
  }
 }
 e[,joint_edgecount_score:=as.numeric(scale(IV)+scale(Flow))];fwrite(e,paste0('../tables/edges_',a,'.csv'))
}
dat=rbindlist(anatomy);fwrite(dat[peak2==TRUE],paste0(out,'witness.csv'));ev[,aligned_date:=g$date[sapply(as.numeric(event_date),function(x)which.min(abs(as.numeric(g$date)-x)))]]
snap=merge(ev,dat,by='aligned_date',allow.cartesian=TRUE)
fwrite(snap,paste0(out,'event_snapshots.csv'));fwrite(snap[lambda_prob==.75],paste0(out,'event_snapshot_q75_betti_values.csv'))
fwrite(rbindlist(maxima),paste0(out,'event_neighborhood_maxima.csv'))
print(snap[event_id%in%c('E007','E017','E022','E024','E027')&asset=='BTC'&lambda_prob!=.9,.(event_id,aligned_date,regime,family,lambda_prob,beta1,beta2,ker,im,negative_edge_share,jaccard_vs_prior30d,top_route)])
