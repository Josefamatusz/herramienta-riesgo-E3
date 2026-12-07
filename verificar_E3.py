# Verificación independiente (Python) de las 30 métricas de herramienta_E3.R.
# Uso: python verificar_E3.py <carpeta_datos> <RUT> <csv_python_salida> [<resultados_E3.csv de la herramienta>]
# Reimplementa las reglas del D4, D5 y D6 sin mirar el código en R; si se da el 4.º argumento, compara.
import sys, numpy as np, pandas as pd
from scipy.stats import norm, chi2
from scipy.optimize import brentq
D, RUT = sys.argv[1], sys.argv[2]
cart = pd.read_csv(f"{D}/carteras_E3.csv", dtype=str); cart = cart[cart.rut == RUT]; w = dict(zip(cart.id, cart.peso.astype(float)))
ma = pd.read_csv(f"{D}/maestro_emisores.csv", dtype=str); ma["desde"]=pd.to_datetime(ma.desde); ma["hasta"]=pd.to_datetime(ma.hasta.replace("9999-12-31","2262-01-01"))
s = pd.read_csv(f"{D}/precios_SCL.csv", sep=";", decimal=",", dtype={"ticker":str}, keep_default_na=False); s["fecha"]=pd.to_datetime(s.fecha, format="%d/%m/%Y"); s["bolsa"]="SCL"
n = pd.read_csv(f"{D}/precios_NYC.csv", dtype={"ticker":str}, keep_default_na=False).rename(columns={"date":"fecha","close":"cierre"}); n["fecha"]=pd.to_datetime(n.fecha); n["bolsa"]="NYC"
p = pd.concat([s[["fecha","ticker","cierre","version","bolsa"]], n[["fecha","ticker","cierre","version","bolsa"]]])
dias = np.sort(p.fecha.unique())
p = p.sort_values("version").drop_duplicates(["fecha","ticker"], keep="last")
def asigna(df):
    m = df.merge(ma[["id","ticker","desde","hasta"]], on="ticker", how="left")
    m = m[(m.fecha>=m.desde)&(m.fecha<=m.hasta)]; return m.drop(columns=["desde","hasta"])
p = asigna(p)
sal = pd.read_csv(f"{D}/salidas_de_bolsa.csv", sep=";", decimal=","); sal["ultimo_dia"]=pd.to_datetime(sal.ultimo_dia)
p = p.merge(sal[["id","ultimo_dia"]], on="id", how="left"); p = p[~(p.fecha > p.ultimo_dia)]
tc = pd.read_csv(f"{D}/tipo_cambio.csv", sep=";", decimal=","); tc["fecha"]=pd.to_datetime(tc.fecha, format="%d-%m-%Y")
tcs = tc.set_index("fecha").clp_por_usd.reindex(pd.DatetimeIndex(sorted(set(dias)|set(tc.fecha)))).ffill()
p["X"] = np.where(p.bolsa=="SCL", tcs.reindex(p.fecha).values, 1.0)
ev = pd.read_csv(f"{D}/eventos_corporativos.csv", dtype={"ticker":str}, keep_default_na=False); ev["fecha"]=pd.to_datetime(ev.fecha); ev = asigna(ev)
k = ev[ev.tipo=="SPLIT"].groupby(["id","fecha"]).valor.prod().rename("k"); dv = ev[ev.tipo=="DIVIDENDO"].groupby(["id","fecha"]).valor.sum().rename("D")
p = p.join(k, on=["id","fecha"]).join(dv, on=["id","fecha"]).fillna({"k":1.0,"D":0.0}).sort_values(["id","fecha"])
prev = p.groupby("id").apply(lambda g: (g.cierre/g.X).shift()).reset_index(level=0, drop=True)
p["rt"] = ((p.cierre*p.k+p.D)/p.X)/prev - 1; p["rp"] = ((p.cierre*p.k)/p.X)/prev - 1
R = p.dropna(subset=["rt"])[["id","fecha","rt","rp"]]
di = pd.DatetimeIndex(dias); pos = np.searchsorted(di.values, sal.ultimo_dia.values, side="right")
ex = sal[pos < len(di)].copy(); ex["fecha"] = di.values[pos[pos < len(di)]]; ex["rt"]=ex.retorno_final; ex["rp"]=ex.retorno_final
R = pd.concat([R, ex[["id","fecha","rt","rp"]]])
mkt = R.groupby("fecha").rt.mean().reindex(di).fillna(0)
Rc = R[R.id.isin(w)].copy(); Rc["w"]=Rc.id.map(w)
rpt = (Rc.rt*Rc.w).groupby(Rc.fecha).sum().reindex(di).fillna(0); rpp = (Rc.rp*Rc.w).groupby(Rc.fecha).sum().reindex(di).fillna(0)
out = {}
# ---- D4
P4 = pd.read_csv(f"{D}/parametros_riesgo.csv"); a4=P4.alfa[0]; v=int(P4.ventana[0])
r = rpt[di>=P4.inicio[0]].values; L=-r; N=len(L); z=norm.ppf(a4)
out["N_DIAS"]=N; out["RET_ACUM"]=np.prod(1+r)-1
out["VAR_HIST"]=np.quantile(L,a4); out["ES_HIST"]=L[L>=out["VAR_HIST"]].mean()
out["VAR_NORMAL"]=-r.mean()+r.std(ddof=1)*z; out["ES_NORMAL"]=-r.mean()+r.std(ddof=1)*norm.pdf(z)/(1-a4)
I = np.array([L[t] > np.quantile(L[t-v:t], a4) for t in range(v, N)])
def xl(x,q): return 0.0 if x==0 else x*np.log(q)
def kup(I,a):
    T=len(I); x=I.sum(); pi=x/T; lr=-2*((xl(T-x,a)+xl(x,1-a))-(xl(T-x,1-pi)+xl(x,pi))); return lr, chi2.sf(lr,1)
lr,pk = kup(I,a4); a_,b_=I[:-1],I[1:]
n00=np.sum(~a_&~b_);n01=np.sum(~a_&b_);n10=np.sum(a_&~b_);n11=np.sum(a_&b_)
p01=n01/(n00+n01); p11=n11/(n10+n11) if n10+n11>0 else 0; p1=(n01+n11)/(n00+n01+n10+n11)
lind=-2*((xl(n00+n10,1-p1)+xl(n01+n11,p1))-(xl(n00,1-p01)+xl(n01,p01)+xl(n10,1-p11)+xl(n11,p11)))
out["BT_INCUMPL_HIST"]=I.sum(); out["KUPIEC_PVALOR"]=pk; out["CHRIST_PVALOR_CC"]=chi2.sf(lr+lind,2)
m = mkt[di>=P4.inicio[0]].values; out["BETA_MERCADO"]=np.cov(r,m)[0,1]/m.var(ddof=1)
# ---- D5
P5 = pd.read_csv(f"{D}/parametros_D5.csv"); P5=P5.iloc[0]
t = pd.read_csv(f"{D}/tasas_mercado.csv", comment="#")
t = t.sort_values("version").drop_duplicates("instrumento", keep="last"); t=t[t.estado.str.strip()=="ok"]
Rr = np.where(t.tasa>0.25, t.tasa/100, t.tasa); mm = np.where(t.unidad=="dias", t.plazo/365, np.where(t.unidad=="meses", t.plazo/12, t.plazo))
zz = np.where(t.convencion=="continua", Rr, np.where(t.convencion=="nominal_semestral", 2*np.log1p(Rr/2), np.log1p(Rr)))
f1=lambda m,ta:(1-np.exp(-m/ta))/(m/ta); X=lambda m,t1,t2: np.column_stack([np.ones_like(m),f1(m,t1),f1(m,t1)-np.exp(-m/t1),f1(m,t2)-np.exp(-m/t2)])
best=(np.inf,)
for t1 in np.arange(1,21)*0.25:
    for t2 in np.arange(11,41)*0.5:
        b=np.linalg.lstsq(X(mm,t1,t2),zz,rcond=None)[0]; e=((zz-X(mm,t1,t2)@b)**2).sum()
        if e<best[0]-1e-18: best=(e,b,t1,t2)
cu=lambda m: X(np.atleast_1d(np.asarray(m,float)),best[2],best[3])@best[1]
rT=cu(P5["T"])[0]; out["R_T"]=rT
u = (di>=P5.inicio)&(di<=P5.fecha_valoracion); x=rpp[u].values; dd=(rpt[u]-rpp[u]).values; nn=len(x)
q=np.log1p(dd[-252:].sum()); out["Q_DIVIDENDOS"]=q; out["SIGMA_HIST"]=x[-int(P5.ventana):].std(ddof=1)*np.sqrt(252)
vv=int(P5.ventana); s0=x[:vv].var(ddof=1); om=(1-P5.garch_alfa-P5.garch_beta)*s0; h=s0
for i in range(vv+1, nn): h=om+P5.garch_alfa*x[i-1]**2+P5.garch_beta*h
h1=om+P5.garch_alfa*x[-1]**2+P5.garch_beta*h; ph=P5.garch_alfa+P5.garch_beta; VL=om/(1-ph)
sg=np.sqrt(252*np.mean([VL+ph**j*(h1-VL) for j in range(int(P5.horizonte_dias))]))
S0=P5.S0; K=P5.k_put*S0; T=P5["T"]
def bsm(K,s,put):
    d1=(np.log(S0/K)+(rT-q+s*s/2)*T)/(s*np.sqrt(T)); d2=d1-s*np.sqrt(T)
    return (K*np.exp(-rT*T)*norm.cdf(-d2)-S0*np.exp(-q*T)*norm.cdf(-d1)) if put else (S0*np.exp(-q*T)*norm.cdf(d1)-K*np.exp(-rT*T)*norm.cdf(d2)), d1
put,d1=bsm(K,sg,True); out["BS_PUT"]=put; out["PUT_DELTA"]=-np.exp(-q*T)*norm.cdf(-d1)
out["COLLAR_K_CALL"]=brentq(lambda Kc: bsm(Kc,sg,False)[0]-put, S0, 10*S0, xtol=1e-12)
bo=pd.read_csv(f"{D}/bonos_fondo.csv"); bo["vencimiento"]=pd.to_datetime(bo.vencimiento); FV=pd.Timestamp(P5.fecha_valoracion); bo=bo[bo.vencimiento>FV]
cfs=[]
for _,b in bo.iterrows():
    k_=0
    while True:
        f=b.vencimiento-pd.DateOffset(months=int(k_*12/b.frecuencia))
        if f<=FV: break
        cfs.append(((f-FV).days/365, b.nominal_usd_mm*b.cupon_anual_pct/100/b.frecuencia + (b.nominal_usd_mm if k_==0 else 0))); k_+=1
tt_=np.array([c[0] for c in cfs]); cc=np.array([c[1] for c in cfs])
V=lambda hh:(cc*np.exp(-(cu(tt_)+hh)*tt_)).sum(); V0=V(0); hb=1e-4
out["VALOR_BONOS"]=V0; out["DURACION_MOD"]=(V(-hb)-V(hb))/(2*V0*hb); out["CONVEXIDAD"]=(V(hb)+V(-hb)-2*V0)/(V0*hb*hb); out["CAMBIO_SHOCK_REAL"]=V(P5.shock_pb/1e4)/V0-1
# ---- D6
P6=pd.read_csv(f"{D}/parametros_D6.csv").iloc[0]
tb=pd.read_csv(f"{D}/tbill_3m.csv", dtype=str); tb["f"]=pd.to_datetime(tb.DATE, format="%m/%d/%Y"); tb["v"]=pd.to_numeric(tb.DTB3, errors="coerce"); tb=tb.dropna(subset=["v"]).sort_values("f")
u6=di>=P6.inicio; f6=di[u6]; r6=rpt[u6].values; m6=mkt[u6].values
rf=tb.set_index("f").v.reindex(pd.DatetimeIndex(sorted(set(f6)|set(tb.f)))).ffill().reindex(f6).values/100/252
dm=f6<=P6.fin_estimacion; e=(r6-rf)[dm]; em=(m6-rf)[dm]; nI=len(e); Lg=int(np.floor(4*(nI/100)**(2/9)))
out["T_CLASICO"]=e.mean()/(e.std(ddof=1)/np.sqrt(nI))
ec=e-e.mean(); g=[np.sum(ec[j:]*ec[:nI-j])/nI for j in range(Lg+1)]
out["T_NW"]=e.mean()/np.sqrt((g[0]+2*sum((1-j/(Lg+1))*g[j] for j in range(1,Lg+1)))/nI)
import statsmodels.api as sm
fit=sm.OLS(e, sm.add_constant(em)).fit(cov_type="HAC", cov_kwds={"maxlags":Lg,"use_correction":False})
out["ALFA_ANUAL"]=252*fit.params[0]; out["T_ALFA_NW"]=fit.tvalues[0]
rD=r6[dm]; s0=rD.var(ddof=1)
def rec(xx,a,b,lam=None):
    h=np.empty(len(xx)); h[0]=s0
    for i in range(1,len(xx)): h[i]= lam*h[i-1]+(1-lam)*xx[i-1]**2 if lam is not None else (1-a-b)*s0+a*xx[i-1]**2+b*h[i-1]
    return h
ll=lambda xx,h: -0.5*np.sum(np.log(2*np.pi)+np.log(h)+xx**2/h)
bg=(-np.inf,)
for ai in range(1,31):
    for bi in range(50,99):
        if ai+bi>=99.5: continue
        l=ll(rD,rec(rD,ai/100,bi/100))
        if l>bg[0]: bg=(l,ai/100,bi/100)
out["GARCH_ALFA"],out["GARCH_BETA"]=bg[1],bg[2]
hg=rec(r6,bg[1],bg[2]); hr=rec(r6,0,0,P6["lambda"]); oo=np.where(~dm)[0]; W=int(P6.ventana)
hh=np.array([r6[i-W:i].var(ddof=1) for i in oo]); ro=r6[oo]
Q=lambda h: np.mean(np.log(h)+ro**2/h)
out["QLIKE_HIST"],out["QLIKE_EWMA"],out["QLIKE_GARCH"]=Q(hh),Q(hr[oo]),Q(hg[oo]); out["MEJOR_MODELO"]=1+int(np.argmin([out["QLIKE_HIST"],out["QLIKE_EWMA"],out["QLIKE_GARCH"]]))
pd.Series(out).to_csv(sys.argv[3], header=["valor"], index_label="metrica")
print("listo")
if len(sys.argv) > 4:
    a = pd.read_csv(sys.argv[4], index_col=0).valor; b = pd.Series(out).reindex(a.index).astype(float)
    d = (a - b).abs() / b.abs().clip(lower=1e-12)
    print(pd.DataFrame({"herramienta": a, "python": b, "dif_rel": d}).to_string())
    print("Máxima diferencia relativa:", d.max(), "->", "OK" if d.max() < 1e-4 else "REVISAR")
