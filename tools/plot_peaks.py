import csv
import math

B = 4999

terms = ("iv_tfi", "flow_tfi", "joint_score", "iv_beta2_tfi", "flow_beta2_tfi", "joint_beta2_score")
nulltypes = ("block_shuffle", "bucket_label_randomization", "degree_preserving_graph")

def nullpath(asset):
    return Path("topology/outputs") / (asset.lower() + "_validated") / "same_grid"

def read(path):
    with path.open(newline="", encoding="utf-8") as stream:
        return list(csv.DictReader(stream))

def one(rows, **fields):
    matches = [row for row in rows if all(row[key] == value for key, value in fields.items())]
    if len(matches) != 1:
        raise ValueError(f"Expected one row for {fields}, received {len(matches)}")
    return matches[0]

from pathlib import Path
import matplotlib
matplotlib.use('Agg')
import matplotlib.pyplot as plt
from matplotlib.patches import Rectangle
import numpy as np
plt.rcParams.update({'pdf.fonttype':42,'font.size':10.5,'font.family':'DejaVu Sans','axes.linewidth':.6,'axes.edgecolor':'#aabbc5','axes.spines.left':False,'axes.spines.top':False,'axes.spines.right':False})
for asset in ('BTC','ETH'):
 root=nullpath(asset)
 obs=read(root/'observed.csv')
 sims=[read(root/(t+'.csv')) for t in nulltypes]
 if len(obs) != 6 or any(len(r) != len(terms)*B for r in sims):
  raise ValueError('Incomplete peak data')
 summary=read(root/'summary.csv')
 fig,axes=plt.subplots(2,3,figsize=(10.7,4.45))
 fig.subplots_adjust(wspace=.18,hspace=.66,left=.112,bottom=.10,right=.982,top=.90)
 names=['IV-TFI','Flow-TFI','Joint score']
 for j,(ax,k) in enumerate(zip(axes.flat,terms)):
  ax.set_title(names[j%3]+'  '+r'($\beta_'+str(1+j//3)+'$)',fontsize=12,pad=6,color='#000000')
  xobs=float(one(obs,statistic=k)['peak'])
  ax.axvline(xobs,color='black',ls=(0,(4,2)),lw=1.65,zorder=5)
  nums=[xobs]
  for i,records in enumerate(sims):
   rows = [x for x in records if x['statistic'] == k]
   v = [float(x['peak']) for x in rows]
   if len(v) != B or {int(x['replicate']) for x in rows} != set(range(1,B+1)) or not all(map(math.isfinite,v)):
    raise ValueError(f'Invalid simulations for {asset} {k}')
   key=one(summary,statistic=k,null_type=nulltypes[i])
   exceed = sum(x >= xobs for x in v)
   if int(key['replicates']) != B or int(key['at_or_above']) != exceed or abs(float(key['p_value_peak']) - (1+exceed)/(B+1)) > 1e-12:
    raise ValueError(f'Tail count mismatch for {asset} {k}')
   x1,a,m,b,x2=np.quantile(v,[.05,.25,.5,.75,.95])
   nums.extend([x1,x2])
   y=2-i
   c='#294f67'
   ax.hlines(y,x1,x2,color=c,lw=1.1)
   ax.vlines([x1,x2],y-.11,y+.11,color=c,lw=1)
   ax.add_patch(Rectangle((a,y-.245),b-a,.49,ec=c,fc=['#cadee8','#a9cfd2','#cdd3e5'][i],lw=1,zorder=3))
   ax.vlines(m,y-.245,y+.245,lw=1.45,color=c,zorder=4)
  ax.set_ylim(-.48,2.48)
  r=(max(nums)-min(nums))*.08
  ax.set_xlim(min(nums)-r,max(nums)+r)
  ax.set_yticks([2,1,0],['Block','Bucket','Degree'] if not j%3 else ['']*3)
  ax.tick_params(axis='y',length=0,pad=5)
  ax.tick_params(axis='x',length=3,width=.7,labelsize=10)
  ax.locator_params(axis='x',nbins=5)
  ax.grid(axis='x',lw=.65,color='#e4e9ee')
  ax.set_axisbelow(True)
 fig.savefig('supplement/figures/FigS1_null_models_B4999_'+asset+'.pdf',bbox_inches='tight',pad_inches=.055)
 plt.close(fig)
