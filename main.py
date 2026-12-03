import json,os,urllib.request
F="abcdefgh"
def sq(r,f):return r*4+(f-(r&1))//2
def nm(s):return F[2*(s%4)+((s//4)&1)]+str(s//4+1)
ST=[];JP=[]
for s in range(32):
 r,f=s//4,2*(s%4)+((s//4)&1);a=[];b=[]
 for i,(dr,df)in enumerate(((1,1),(1,-1),(-1,1),(-1,-1))):
  r1,f1=r+dr,f+df;r2,f2=r+2*dr,f+2*df
  if 0<=r1<8 and 0<=f1<8:a.append((i,sq(r1,f1)))
  if 0<=r2<8 and 0<=f2<8:b.append((i,sq(r1,f1),sq(r2,f2)))
 ST.append(a);JP.append(b)
def drs(p):return range(4)if p%2==0 else((0,1)if p==1 else(2,3))
def caps(B,sd,s,path,out):
 p=B[s];en=(3,4)if sd==0 else(1,2);fd=0
 for i,m,l in JP[s]:
  if i in drs(p)and B[m]in en and B[l]==0:
   fd=1;cp=B[m];B[s]=0;B[m]=0;B[l]=p
   if p%2==1 and((l//4==7)if sd==0 else(l//4==0)):out.append(path+(l,))
   else:caps(B,sd,l,path+(l,),out)
   B[s]=p;B[m]=cp;B[l]=0
 if not fd and len(path)>1:out.append(path)
def gen(B,sd):
 out=[];own=(1,2)if sd==0 else(3,4)
 for s in range(32):
  if B[s]in own:caps(B,sd,s,(s,),out)
 if out:return out
 for s in range(32):
  p=B[s]
  if p in own:
   for i,t in ST[s]:
    if i in drs(p)and B[t]==0:out.append((s,t))
 return out
V=[[0]*32 for _ in range(5)]
for s in range(32):
 r,f=s//4,2*(s%4)+((s//4)&1);c=6-abs(2*f-7)-abs(2*r-7)
 V[1][s]=100+r*7+c;V[3][s]=100+(7-r)*7+c;V[2][s]=V[4][s]=300+c*2
def mk(B,mv,sd):
 s=mv[0];p=B[s];cap=[];sc=-V[p][s];B[s]=0
 for i in range(len(mv)-1):
  a,b=mv[i],mv[i+1]
  if abs(a//4-b//4)==2:
   m=sq((a//4+b//4)//2,(2*(a%4)+((a//4)&1)+2*(b%4)+((b//4)&1))//2)
   cap.append((m,B[m]));sc+=V[B[m]][m];B[m]=0
 q=2 if p==1 and mv[-1]//4==7 else 4 if p==3 and mv[-1]//4==0 else p
 B[mv[-1]]=q;sc+=V[q][mv[-1]]
 return cap,(sc if sd==0 else -sc),p
def um(B,mv,cap,p):
 B[mv[-1]]=0;B[mv[0]]=p
 for m,c in cap:B[m]=c
TT={};N=[0];BUD=[9000]
class TO(Exception):pass
def qs(B,sd,a,b,nc,sc):
 N[0]+=1
 if N[0]>BUD[0]:raise TO
 if nc>=40:return 0
 ms=gen(B,sd)
 if not ms:return-100000
 if abs(ms[0][0]//4-ms[0][1]//4)!=2:return sc if sd==0 else-sc
 ms.sort(key=len,reverse=True)
 best=-10**9
 for mv in ms:
  cap,d,p=mk(B,mv,sd);v=-qs(B,1-sd,-b,-a,0,sc+d);um(B,mv,cap,p)
  if v>best:best=v
  if v>a:a=v
  if a>=b:break
 return best
def ab(B,sd,d,a,b,nc,sc):
 N[0]+=1
 if N[0]>BUD[0]:raise TO
 if nc>=40:return 0
 if d==0:return qs(B,sd,a,b,nc,sc)
 k=(bytes(B),sd);t=TT.get(k)
 if t and t[0]>=d:
  if t[2]==0:return t[1]
  if t[2]==1:a=max(a,t[1])
  else:b=min(b,t[1])
  if a>=b:return t[1]
 ms=gen(B,sd)
 if not ms:return-100000-d
 ms.sort(key=lambda m:abs(m[0]//4-m[1]//4),reverse=True)
 if t and t[3]in ms:ms.remove(t[3]);ms.insert(0,t[3])
 best=-10**9;bm=ms[0];fl=2
 for mv in ms:
  cap,dd,p=mk(B,mv,sd);v=-ab(B,1-sd,d-1,-b,-a,0 if cap else nc+1,sc+dd);um(B,mv,cap,p)
  if v>best:best,bm=v,mv
  if v>a:a,fl=v,0
  if a>=b:fl=1;break
 TT[k]=(d,best,fl,bm)
 return best
def choose(pos,legal):
 f=pos.split();sd=0 if f[1]=='b' else 1;nc=int(f[2])
 B=[0]*32;sc=0;mp={'.':0,'b':1,'B':2,'w':3,'W':4}
 for i,ch in enumerate(f[0]):
  B[i]=mp[ch]
  if B[i]:sc+=V[B[i]][i]if B[i]<3 else-V[B[i]][i]
 ms=gen(B,sd);lm={''.join(nm(x)for x in mv):mv for mv in ms}
 cand=[lm[x]for x in legal if x in lm]or ms
 if len(cand)==1:return''.join(nm(x)for x in cand[0])
 pc=sum(1 for x in B if x)
 BUD[0]=32000 if pc<=8 else 16000 if pc<=14 else 9000
 TT.clear();best=cand[0]
 for d in range(1,15):
  N[0]=0;a=-10**9;bb=best
  try:
   for mv in cand:
    cap,dd,p=mk(B,mv,sd);v=-ab(B,1-sd,d-1,-10**9,-a,0 if cap else nc+1,sc+dd);um(B,mv,cap,p)
    if v>a:a,bb=v,mv
  except TO:break
  best=bb;cand=[best]+[x for x in cand if x!=best]
 return''.join(nm(x)for x in best)
U=os.environ.get("MAKEFUN_ENV_URL")
if U:
 def post(p,b):
  q=urllib.request.Request(U+p,data=json.dumps(b).encode(),headers={"content-type":"application/json"})
  with urllib.request.urlopen(q)as r:return json.load(r)
 while True:
  g=post("/game",{})
  if g["status"]=="done":break
  while g["status"]=="your_move":
   g=post("/move",{"game":g["game"],"move":choose(g["position"],g["legal_moves"])})
