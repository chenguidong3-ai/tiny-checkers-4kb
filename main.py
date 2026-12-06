import json,os,urllib.request
D={1:(0,1),3:(2,3),2:(0,1,2,3),4:(0,1,2,3)}
N1=[];N2=[]
for i in range(32):
 r,f=i>>2,2*(i&3)+((i>>2)&1);a=[];b=[]
 for dr,df in((1,1),(1,-1),(-1,1),(-1,-1)):
  r1,f1=r+dr,f+df;j=k=-1
  if 0<=r1<8 and 0<=f1<8:
   j=4*r1+(f1-(r1&1))//2;r2,f2=r+2*dr,f+2*df
   if 0<=r2<8 and 0<=f2<8:k=4*r2+(f2-(r2&1))//2
  a.append(j);b.append(k)
 N1.append(a);N2.append(b)
PM=[2,4,4,2,3,5,5,3,4,7,7,4,6,10,10,6,8,12,12,8,11,15,15,11,16,20,20,16,0,0,0,0]
PK=[0,1,1,0,1,3,3,1,2,4,4,2,3,5,5,3,3,5,5,3,2,4,4,2,1,3,3,1,0,1,1,0]
KV=290
EV=[None,[100+p for p in PM],[KV+p for p in PK],[-100-PM[31-i] for i in range(32)],[-KV-PK[31-i] for i in range(32)]]
MT=[0,100,KV,-100,-KV]
def caps(bd,i,path,out):
 v=bd[i];ext=0
 for d in D[v]:
  m=N1[i][d];l=N2[i][d]
  if l>=0 and not bd[l] and bd[m] and (bd[m]<3)!=(v<3):
   ext=1;e=bd[m];bd[m]=0;bd[i]=0;bd[l]=v;path.append(l)
   if v==1 and l>27 or v==3 and l<4:out.append(tuple(path))
   else:caps(bd,l,path,out)
   path.pop();bd[m]=e;bd[i]=v;bd[l]=0
 if not ext and len(path)>1:out.append(tuple(path))
def genc(bd,s):
 mine=(1,2) if s==0 else (3,4);out=[]
 for i in range(32):
  v=bd[i]
  if v in mine:
   for d in D[v]:
    m=N1[i][d];l=N2[i][d]
    if l>=0 and not bd[l] and bd[m] and (bd[m]<3)!=(v<3):caps(bd,i,[i],out);break
 return out
def gen(bd,s):
 out=genc(bd,s)
 if out:return out,1
 mine=(1,2) if s==0 else (3,4)
 for i in range(32):
  v=bd[i]
  if v in mine:
   for d in D[v]:
    j=N1[i][d]
    if j>=0 and not bd[j]:out.append((i,j))
 return out,0
def apply(bd,p):
 v=bd[p[0]];cap=[];bd[p[0]]=0
 for a,b in zip(p,p[1:]):
  if abs((a>>2)-(b>>2))==2:
   for d in range(4):
    if N2[a][d]==b:m=N1[a][d];break
   cap.append((m,bd[m]));bd[m]=0
 cr=0
 if v==1 and p[-1]>27:v=2;cr=1
 elif v==3 and p[-1]<4:v=4;cr=1
 bd[p[-1]]=v
 return cap,cr
def undo(bd,p,cap,cr):
 v=bd[p[-1]]
 if cr:v=1 if v==2 else 3
 bd[p[-1]]=0;bd[p[0]]=v
 for m,e in cap:bd[m]=e
def ev(bd):
 s=0;mt=0;t=0
 for i,v in enumerate(bd):
  if v:s+=EV[v][i];mt+=MT[v];t+=1
 return s+mt*(24-t)//24
TT={};ND=[0];BUD=[11000]
class Ab(Exception):pass
def neg(bd,s,dep,a,b,ply,ncp,pl):
 ND[0]+=1
 if ND[0]>BUD[0]:raise Ab
 if ncp>=40 or pl>=400:return 0
 mv,cap=gen(bd,s)
 if not mv:return -99999+ply
 if dep<=0 and not cap:
  e=ev(bd)
  if e>0:e-=ncp
  elif e<0:e+=ncp
  return e if s==0 else -e
 key=(bytes(bd),s);tt=TT.get(key);tm=None
 if tt:
  if tt[0]>=dep:
   if tt[2]==0:return tt[1]
   if tt[2]==1:a=max(a,tt[1])
   else:b=min(b,tt[1])
   if a>=b:return tt[1]
  tm=tt[3]
 a0=a;b0=b;best=-10**9
 if tm in mv:mv.remove(tm);mv.insert(0,tm)
 if cap:mv.sort(key=len,reverse=True)
 for m in mv:
  cp,cr=apply(bd,m)
  sc=-neg(bd,1-s,dep-1,-b,-a,ply+1,0 if cp else ncp+1,pl+1)
  undo(bd,m,cp,cr)
  if sc>best:best=sc;bm=m
  if sc>a:a=sc
  if a>=b:break
 TT[key]=(dep,best,2 if best<=a0 else 1 if best>=b0 else 0,bm)
 return best
def root(bd,s,ncp,pl):
 mv,_=gen(bd,s)
 if len(mv)==1:return mv[0]
 if len(TT)>150000:TT.clear()
 BUD[0]=9000 if ncp<16 else 5500
 bm=mv[0];dep=1;ND[0]=0
 while dep<50:
  a=-10**9;cbm=bm
  try:
   for m in sorted(mv,key=lambda m:m!=bm):
    cp,cr=apply(bd,m)
    sc=-neg(bd,1-s,dep-1,-10**9,-a,1,0 if cp else ncp+1,pl+1)
    undo(bd,m,cp,cr)
    if sc>a:a=sc;cbm=m
  except Ab:break
  bm=cbm;dep+=1
 return bm
def nm(i):return "abcdefgh"[2*(i&3)+((i>>2)&1)]+str((i>>2)+1)
def choose(g):
 f=g["position"].split();bd=[".bBwW".index(c) for c in f[0]]
 s=0 if f[1]=="b" else 1
 ms="".join(nm(x) for x in root(bd,s,int(f[2]),g["plies"]))
 if ms in g["legal_moves"]:return ms
 return max(g["legal_moves"],key=len)
if "MAKEFUN_ENV_URL" in os.environ:
 U=os.environ["MAKEFUN_ENV_URL"]
 def post(p,b):
  r=urllib.request.Request(U+p,data=json.dumps(b).encode(),headers={"content-type":"application/json"})
  return json.load(urllib.request.urlopen(r))
 while True:
  g=post("/game",{})
  if g["status"]=="done":break
  while g["status"]=="your_move":
   g=post("/move",{"game":g["game"],"move":choose(g)})
