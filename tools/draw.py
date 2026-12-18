from pathlib import Path
import pandas as pd,numpy as np
import matplotlib as mpl
mpl.use('Agg')
import matplotlib.pyplot as plt
import matplotlib.dates as md
from matplotlib.patches import Patch
from matplotlib.lines import Line2D
from matplotlib.ticker import MaxNLocator,PercentFormatter,StrMethodFormatter
import shutil,sys
p=Path("paper/figures");s=Path("supplement/figures");o=Path('topology/outputs')
orange,teal,navy,gold,gray='#BC5032','#0F877B','#1E344D','#D59A39','#DCE1E7'
cc=[orange,teal];cats=['quiet','BTC-only','ETH-only','synchronized'];catsc=[gray,orange,teal,gold];assets=['BTC','ETH']
mpl.rcParams.update({'pdf.fonttype':42,'font.family':'DejaVu Sans','axes.labelcolor':'#122B42','xtick.color':'#2E4053','ytick.color':'#2E4053','text.color':'#172B3F','axes.spines.top':False,'axes.spines.right':False,'axes.spines.bottom':False,'axes.spines.left':False,'axes.grid':True,'axes.axisbelow':True,'grid.color':'#DCE3E7','grid.linewidth':.55,'xtick.major.size':0,'ytick.major.size':0,'font.size':10.5,'axes.titlesize':11,'legend.frameon':False,'axes.labelsize':10,'xtick.labelsize':9.2,'ytick.labelsize':9.2})
def save(fig,path):
 fig.savefig(path,bbox_inches='tight',pad_inches=.06,facecolor='white')
 plt.close(fig)
def txt(a,letter,x=-.08,y=1.05):a.text(x,y,letter,fontweight='bold',fontsize=13,transform=a.transAxes,ha='left',va='bottom')
def ts(a,show=True):
 a.set_xlim(pd.Timestamp('2020-01-01'),pd.Timestamp('2027-01-01'))
 a.set_xticks(pd.date_range('2020-01-01','2026-01-01',freq='YS'))
 a.xaxis.set_major_formatter(md.DateFormatter('%Y'))
 a.tick_params(labelbottom=show)
 a.yaxis.set_major_locator(MaxNLocator(4))
def read(path):return pd.read_csv(path,parse_dates=['date']).set_index('date')
def folder(a):return o/(a.lower()+'_validated')
def source(a,what):return read(folder(a)/(what+'.csv'))
g=read('two_asset_regimes_beta1.csv')
b=[source(a,'topology_summary_dual') for a in assets]
b2=[source(a,'higher_order_joint_beta2_summary') for a in assets]
sums=pd.read_csv('tables/regimes.csv')
def bars(ax,d,cols,labels,colors,metric,percent=False,short=False):
 u=np.arange(4)
 for i,c in enumerate(cols):ax.bar(u-.18+.36*i,d[c],width=.35,color=colors[i],label=labels[i])
 ax.axhline(0,color='#627383',lw=.65)
 ax.set_xticks(u,['Quiet','BTC-only','ETH-only','Sync.' if short else 'Synchronized'])
 ax.grid(False,axis='x');ax.set_ylabel(metric)
 if percent:ax.yaxis.set_major_formatter(PercentFormatter(xmax=1,decimals=0))
 ax.margins(y=.12);ax.legend(loc='upper center',bbox_to_anchor=(.5,-.15),ncol=2,fontsize=9)
fig,ax=plt.subplots(3,2,figsize=(11,5.2),gridspec_kw=dict(hspace=.26,wspace=.14))
for j,a in enumerate(assets):
 data=b[j];marks=data[data.joint_burst].index
 for i,series in enumerate([data.iv_tfi_z,data.flow_tfi_z,source(a,'market_daily_summary').spot_deribit]):
  q=ax[i,j];ts(q,i==2)
  if i<2 and j==1:q.sharey(ax[i,0]);q.tick_params(labelleft=False)
  if i==2 and j==1:q.yaxis.tick_right()
  if i==0:q.set_title(a,fontweight='bold',pad=7,fontsize=12)
  if j==0:q.set_ylabel(['IV-TFI (z)','Flow-TFI (z)','Index (USD)'][i])
  for d in marks:q.axvline(d,color=gold,lw=.9,alpha=.48)
  q.plot(series.index,series,color=[orange,teal,navy][i],lw=.78)
  q.scatter(marks,series.loc[marks],color=gold,s=12,zorder=8,edgecolors='white',linewidths=.3)
  if i==2:q.yaxis.set_major_formatter(StrMethodFormatter('{x:,.0f}'))
save(fig,p/'Fig1_topology_market_overview.pdf')
fig,ax=plt.subplots(2,1,figsize=(10.7,6.0),gridspec_kw=dict(height_ratios=[1.23,1],hspace=.65))
q=ax[0];ts(q);txt(q,'A',-.064);q.set_ylabel('Joint score')
for j,a in enumerate(assets):
 v=b[j].joint_score;q.plot(v.index,v,color=cc[j],lw=.84,label=a)
 pts=v[g.category.eq('synchronized')];q.scatter(pts.index,pts,color=gold,s=20,zorder=5,edgecolors='white',linewidths=.4)
q.axhline(0,c='#8092A1',lw=.45)
strip=q.inset_axes([0,-.19,1,.042])
strip.imshow(np.array([[cats.index(x) for x in g.category]]),aspect='auto',cmap=mpl.colors.ListedColormap(catsc),vmin=0,vmax=3,interpolation='nearest',extent=[md.date2num(g.index[0])-1.5,md.date2num(g.index[-1])+1.5,0,1]);strip.set_xlim(q.get_xlim());strip.set_axis_off()
for d in g.index[g.category.eq('synchronized')]:strip.axvline(d,lw=1.6,c=gold)
q.legend(handles=q.get_lines()[:2]+[Patch(color=c,label=k) for k,c in zip(['Quiet','BTC-only','ETH-only','Synchronized'],catsc)],ncol=6,loc='upper center',bbox_to_anchor=(.5,-.20),handlelength=1.4,fontsize=9.3)
txt(ax[1],'B',-.064);bars(ax[1],sums.query("sample=='overall'"),['btc_dd','eth_dd'],assets,cc,'Minimum drawdown',True)
save(fig,p/'Fig9_two_asset_joint_bursts.pdf')
fig,ax=plt.subplots(1,2,figsize=(11,3.3),gridspec_kw=dict(wspace=.32))
d=sums.query("sample=='paired'")
bars(ax[0],d,['btc_dd','eth_dd'],assets,cc,'Minimum drawdown',True,True)
bars(ax[1],d,['market','stable'],['Broader market','Stablecoins'],[navy,gold],'Stress index',False,True)
for q,l in zip(ax,'AB'):txt(q,l,-.12)
save(fig,p/'Fig11_two_asset_external_validation_bars_only.pdf')
if '--external' in sys.argv:sys.exit()
fig=plt.figure(figsize=(10.7,6.5));grid=fig.add_gridspec(3,2,hspace=.66,wspace=.17)
for j,a in enumerate(assets):
 for i,term in enumerate(['iv_beta2_tfi_z','flow_beta2_tfi_z']):
  q=fig.add_subplot(grid[j,i]);ts(q)
  if i==0:txt(q,'AB'[j],-.12);q.set_ylabel(r'$\beta_2$ TFI (z)')
  q.plot(b2[j].index,b2[j][term],color=cc[i],lw=.8)
  q.set_title(a+'   /   '+['IV spillover','Flow pressure'][i],loc='left')
q=fig.add_subplot(grid[2,:]);ts(q);txt(q,'C',-.057);q.set_ylabel(r'Joint $\beta_2$ score')
for j,a in enumerate(assets):
 v=b2[j].joint_beta2_score;q.plot(v.index,v,color=cc[j],lw=.83,label=a);q.axhline(v.quantile(.9),color=cc[j],ls='--',lw=.85)
q.legend(ncol=2,loc='upper center',bbox_to_anchor=(.5,-.16))
save(fig,p/'Fig6_higher_order_beta2_time_series.pdf')
fig,axes=plt.subplots(2,2,figsize=(11,5.5),gridspec_kw=dict(hspace=.36,wspace=.16))
for j,a in enumerate(assets):
 df=source(a,'signed_persistent_summary_all')
 for i,k in enumerate(['flow_pressure','iv_spillover']):
  q=axes[i,j];ts(q,i==1);q.set_title(a+'   /   '+['Flow pressure','IV spillover'][i],loc='left')
  if j==0:q.set_ylabel('Standardized value')
  for m,c,l in zip(['positive_tfi','negative_tfi','mixed_cycle_tfi','persistent_tfi'],[teal,orange,gold,navy],['Positive edges','Negative edges','Mixed-sign cycles','Persistent edges']):
   v=df[df.family==k][m];q.plot(v.index,(v-v.mean())/v.std(),color=c,lw=.66,alpha=.94,label=l)
fig.legend(*q.get_legend_handles_labels(),loc='lower center',ncol=4,bbox_to_anchor=(.51,-.035),fontsize=9.5)
save(fig,s/'Fig5_signed_persistent_time_series.pdf')
for a in assets:
 d=pd.read_csv('tables/benchmark_'+a+'.csv',index_col=0)
 fig,q=plt.subplots(figsize=(10.8,3.18));y=np.arange(len(d))
 for i,(metric,c,l) in enumerate([('dd',navy,'Severe 30-day drawdown'),('rv',teal,'High 14-day volatility')]):
  q.barh(y+(i-.5)*.38,d[metric],height=.35,label=l,color=c)
 q.set_yticks(y,['IV-TFI','Flow-TFI','Joint topology score','DY connectedness','Mean absolute correlation','MST mean absolute correlation','Correlation-backbone density','Forman curvature'])
 q.invert_yaxis();q.set_xlim(0,.81);q.set_xlabel('Area under the ROC curve');q.axvline(.5,ls='--',lw=.95,c='#888C8E');q.grid(False,axis='y')
 q.legend(loc='upper center',bbox_to_anchor=(.5,-.16),ncol=2,fontsize=9.5)
 save(fig,p/('Fig7_benchmark_dominance'+('_ETH' if a=='ETH' else '')+'.pdf'))
shutil.copy2('movies/Fig10_two_asset_multiplex_bridge.pdf',p)
shutil.copy2('topology/figures/Fig9_event_anatomy.pdf',p)
for v in Path('topology/figures/event_backbone_diagnostics').glob('SI*.pdf'):shutil.copy2(v,s)
