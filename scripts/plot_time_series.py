from pathlib import Path
import pandas as pd
import matplotlib.pyplot as plt
import matplotlib.dates as mdates
import numpy as np
root=Path(__file__).resolve().parents[1]
out=root/"reproduced_figures"; out.mkdir(exist_ok=True)
r=root/"results"
ink="#19354B"; blue="#2166AC"; red="#B2182B"; shade="#E8EFF4"
plt.rcParams.update({"font.size":11,"axes.spines.top":False,"axes.spines.right":False})
fig,ax=plt.subplots(3,1,figsize=(10,8),sharex=True,layout="constrained")
f=pd.read_csv(r/"AOD_1782_1785.csv")
dates=pd.to_datetime(f.YR.astype(str)+"-07-01")
ax[0].vlines(dates,0,f["VOLC[AOD]"],color=ink); ax[0].scatter(dates,f["VOLC[AOD]"],color=ink)
ax[0].set(title="(a) Annual volcanic aerosol optical depth",ylabel="AOD")
for a,region,name in zip(ax[1:],["NH","CE"],["Northern Hemisphere","Central Europe"]):
 d=pd.read_csv(r/f"{region}_monthly.csv").query("1782 <= year <= 1785")
 t=pd.to_datetime(dict(year=d.year,month=d.month,day=15))
 a.plot(t,d.anomaly,color=ink); a.scatter(t,d.anomaly,c=np.where(d.anomaly>0,red,blue),s=12)
 a.axhline(0,color="gray",lw=.7); a.set(title=name,ylabel="Anomaly (°C)")
for a in ax:
 a.axvspan(pd.Timestamp("1783-06-08"),pd.Timestamp("1784-02-07"),color=shade,zorder=-1)
 a.set_xlim(pd.Timestamp("1782-01-01"),pd.Timestamp("1786-01-01"))
ax[-1].xaxis.set_major_locator(mdates.YearLocator()); ax[-1].xaxis.set_major_formatter(mdates.DateFormatter("%Y"))
for ext in ["png","pdf"]: fig.savefig(out/f"forcing.{ext}",dpi=330)
plt.close(fig)
d=pd.read_csv(r/"CE_seasonal.csv")
fig,ax=plt.subplots(2,1,figsize=(10,6),sharex=True,layout="constrained")
for a,k in zip(ax,["JJA","DJF"]):
 s=d.query("season == @k and year >= 1753"); sd=s.query("year <= 1782").temperature.std()
 a.axvspan(1752.5,1782.5,color=shade,label="1753–1782 reference")
 a.axhline(0,color="gray",lw=.7)
 for v in [-2*sd,2*sd]: a.axhline(v,color="gray",ls="--",lw=.8)
 a.plot(s.year,s.anomaly,color=ink,marker=".",ms=4)
 for y in ([1783,1784] if k=="JJA" else [1784]):
  v=s.loc[s.year==y,"anomaly"].iloc[0]; a.scatter(y,v,color=red if v>0 else blue,zorder=3)
 a.set(title=f"Central Europe | {k}",ylabel="Anomaly (°C)")
ax[0].legend(loc="upper left",frameon=False); ax[-1].set_xlabel("Season year (DJF: January/February year)")
for ext in ["png","pdf"]: fig.savefig(out/f"seasonal.{ext}",dpi=330)
plt.close(fig)
