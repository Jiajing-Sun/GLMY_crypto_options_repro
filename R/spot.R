asset_prices <- function(asset){
 md=fread(file.path(Sys.getenv("GLMY_OUTPUT_DIR", unset=if (dir.exists("topology")) getwd() else dirname(getwd())), "binance", "daily", "binance_official_spot_daily.csv"))[symbol==paste0(asset,"USDT"),.(date=as.Date(date),spot_w=close)]
 setorder(md,date);stopifnot(nrow(md)==2543,all(diff(md$date)==1),all(md$spot_w>0))
 md[,log_return:=c(NA_real_,diff(log(spot_w)))]
 md[,drawdown:=spot_w/cummax(spot_w)-1]
 md[,vol_7d:=frollapply(log_return,7,sd,align='right')]
 md
}
