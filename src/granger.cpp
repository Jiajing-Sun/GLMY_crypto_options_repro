#include <Rcpp.h>
// Lag-one partial F via orthogonal projection on the intercept and own lag.
// [[Rcpp::export]]
Rcpp::List granger1(Rcpp::NumericMatrix x){
 int m=x.nrow()-1,n=x.ncol();
 Rcpp::NumericMatrix w(n,n),s(n,n);
 std::vector<double> v(n*m),y(m),vv(n,0);
 for(int j=0;j<n;j++){
  double mu=0;
  for(int l=0;l<m;l++)mu+=x(l,j);
  mu/=m;
  for(int l=0;l<m;l++){double t=x(l,j)-mu;v[j*m+l]=t;vv[j]+=t*t;}
 }
 for(int j=0;j<n;j++){
  double mu=0,xy=0,rss=0;
  for(int l=0;l<m;l++)mu+=x(l+1,j);
  mu/=m;
  for(int l=0;l<m;l++){y[l]=x(l+1,j)-mu;xy+=y[l]*v[j*m+l];}
  if(vv[j]<=1e-22)continue;
  double phi=xy/vv[j];
  for(int l=0;l<m;l++){y[l]-=phi*v[j*m+l];rss+=y[l]*y[l];}
  for(int i=0;i<n;i++)if(i!=j && vv[i]>1e-22){
   double u=0,b=0;
   for(int l=0;l<m;l++){u+=v[j*m+l]*v[i*m+l];b+=y[l]*v[i*m+l];}
   double z=vv[i]-u*u/vv[j];
   if(z<=1e-14*vv[i])continue;
   double gain=b*b/z, den=rss-gain;
   if(den<=0 || gain<=0)continue;
   w(i,j)=-std::log10(std::max(1e-12,R::pf(gain/den*(m-3),1,m-3,false,false)));
   s(i,j)=b>0?1:-1;
  }
 }
 Rcpp::List dims=Rcpp::List::create(Rcpp::colnames(x),Rcpp::colnames(x));w.attr("dimnames")=dims;s.attr("dimnames")=dims;
 return Rcpp::List::create(Rcpp::_["weight"]=w,Rcpp::_["sign"]=s);
}
