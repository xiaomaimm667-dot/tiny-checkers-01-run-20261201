import json,os
from urllib.request import*
U=os.environ["MAKEFUN_ENV_URL"]
S=[[-1]*4 for _ in range(32)];J=[[None]*4 for _ in range(32)]
FB=[0]*32;FW=[0]*32;KM=[0]*32
for i in range(32):
 r,k=divmod(i,4);f=2*k+(r&1)
 for d in range(4):
  dr,df=(1 if d<2 else -1),1-d%2*2
  r1,f1=r+dr,f+df
  if 0<=r1<8 and 0<=f1<8:
   j=r1*4+(f1-(r1&1))//2;S[i][d]=j;KM[i]|=1<<j
   if d<2:FB[i]|=1<<j
   else:FW[i]|=1<<j
for i in range(32):
 for d in range(4):
  j=S[i][d]
  if j>=0 and S[j][d]>=0:J[i][d]=(j,S[j][d])
DM=((0,1),(2,3))
def GC(s,o,i,k,oc,em,ek,out,cp,pa):
 for d in (range(4) if k else DM[s]):
  j=J[i][d]
  if j:
   m,l=j;mb=1<<m
   if (em|ek)&mb and not oc>>l&1:
    nc=cp|mb;np=pa+(l,)if pa else None
    if not k and l//4==(7 if s==0 else 0):out.append((o,l,nc,True)+((np,)if pa else ()))
    else:
     b=len(out);GC(s,o,l,k,oc&~mb|(1<<l),em&~mb,ek&~mb,out,nc,np)
     if len(out)==b:out.append((o,l,nc,False)+((np,)if pa else ()))
def GM(a,b,c,d,s,rt=False):
 m,K,e,E=(a,b,c,d)if s==0 else(c,d,a,b)
 oc=a|b|c|d;out=[]
 x=m|K
 while x:
  l=x&-x;i=l.bit_length()-1;x^=l;GC(s,i,i,bool((K>>i)&1),oc,e,E,out,0,(i,) if rt else None)
 if out:return out
 x=m|K
 while x:
  l=x&-x;i=l.bit_length()-1;x^=l;k=(K>>i)&1
  for dd in (range(4) if k else DM[s]):
   t=S[i][dd]
   if t>=0 and not oc>>t&1:
    w=(i,t,0,not k and t//4==(7 if s==0 else 0))
    out.append(w+(((i,t),) if rt else ()))
 return out
def AP(a,b,c,d,s,mv):
 L=[a,b,c,d];f,t,cp,cw=mv[0],mv[1],mv[2],mv[3];fb,tb=1<<f,1<<t
 mi=2*s;ki=mi+1;oi=2-mi
 if L[ki]>>f&1:L[ki]=L[ki]&~fb|tb
 elif cw:L[mi],L[ki]=L[mi]&~fb,L[ki]|tb
 else:L[mi]=L[mi]&~fb|tb
 L[oi]&=~cp;L[oi+1]&=~cp
 return tuple(L)
PM=(6,6,6,6,3,3,3,3,6,9,9,6,10,13,13,10,15,18,18,15,22,25,25,22,30,30,30,30,0,0,0,0)
PK=(0,0,0,0,0,0,0,0,0,10,10,0,0,10,10,0,0,10,10,0,0,10,10,0,0,0,0,0,0,0,0,0)
def EV(a,b,c,d):
 no=~(a|b|c|d);v=100*(a.bit_count()-c.bit_count())+175*(b.bit_count()-d.bit_count());mo=0
 for x,tb,mk,mir,sg in ((a,PM,FB,0,1),(c,PM,FW,1,-1),(b,PK,KM,0,1),(d,PK,KM,1,-1)):
  while x:
   l=x&-x;i=l.bit_length()-1;v+=sg*(tb[31-i] if mir else tb[i]);mo+=sg*(mk[i]&no).bit_count();x^=l
 return v+2*mo
MA=100000;T={};N=0;CU=0;LM=15e3
class X(Exception):pass
def SE(a,b,c,d,s,dp,al,be,pl,nc,ps):
 global N
 N+=1
 if N>LM:raise X
 if nc>=40 or ps>=400:return 0
 ky=a|b<<32|c<<64|d<<96|s<<128
 en=T.get(ky) if dp>0 else None;tm=None
 if en is not None:
  d0,v0,fl,tm=en
  if d0>=dp:
   if fl==0:return v0
   if fl==1:al=max(al,v0)
   else:be=min(be,v0)
   if al>=be:return v0
 mv=GM(a,b,c,d,s)
 if not mv:return -MA+pl
 if dp<=0 and mv[0][2]==0:
  v=EV(a,b,c,d)
  return v if s==0 else -v
 mv.sort(key=lambda z:(z!=tm,-(z[2].bit_count())if z[2] else 0))
 a0=al;bs=-MA;bm=None
 for m in mv:
  nb=AP(a,b,c,d,s,m);nn=0 if m[2] else nc+1;nd=dp-1
  sc=-SE(*nb,1-s,nd,-be,-al,pl+1,nn,ps+1)
  if sc>bs:bs,bm=sc,m
  if sc>al:al=sc
  if al>=be:break
 if dp>0:
  if len(T)>4e5:T.clear()
  T[ky]=(dp,bs,0 if a0<bs<be else (1 if bs>a0 else 2),bm)
 return bs
def NM(i):
 r,k=divmod(i,4)
 return "abcdefgh"[2*k+(r&1)]+str(r+1)
def PA(pos):
 p=pos.split();L=[0,0,0,0]
 for i,ch in enumerate(p[0]):
  if ch!=".":L["bBwW".index(ch)]|=1<<i
 return (*L,0 if p[1]<"w" else 1,int(p[2]))
LP={}
def CH(a,b,c,d,s,nc,ps):
 global N,CU,LM
 rm=GM(a,b,c,d,s,True)
 LP.update({m[:4]:m[4] for m in rm})
 mv=[m[:4] for m in rm]
 if len(mv)==1:return mv[0]
 bs=mv[0];dp=1
 while dp<=40:
  N=0
  LM=15e3 if CU<12e6 else 12e3 if CU<20e6 else 8e3 if CU<28e6 else 5e3
  try:
   al=-MA;cu=bs
   for m in mv:
    sc=-SE(*AP(a,b,c,d,s,m),1-s,dp-1,-MA,-al,1,0 if m[2] else nc+1,ps+1)
    if sc>al:al,cu=sc,m
   bs=cu
  except X:
   CU+=N;break
  CU+=N;dp+=1
 return bs
def CG(g):
 a,b,c,d,s,nc=PA(g["position"])
 m=CH(a,b,c,d,s,nc,g["plies"])
 v="".join(NM(x) for x in LP[m])
 return v if v in (L:=g["legal_moves"]) else L[0]
def PO(p,bo):
 q=Request(U+p,data=json.dumps(bo).encode())
 with urlopen(q) as r:return json.load(r)
while True:
 g=PO("/game",{})
 if g.get("status")=="done":break
 while g.get("status")=="your_move":
  g=PO("/move",{"game":g["game"],"move":CG(g)})
