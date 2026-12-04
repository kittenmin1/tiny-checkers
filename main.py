import json,os,urllib.request as U
S=[[-1]*4 for _ in range(32)]
J=[[-1]*4 for _ in range(32)]
N=[];PM=[0]*32;PK=[0]*32
for s in range(32):
 r,f=s>>2,((s&3)<<1)|((s>>2)&1)
 N.append("abcdefgh"[f]+str(r+1))
 for d in range(4):
  dr=1-d//2*2;df=d%2*2-1
  a,b=r+dr,f+df
  if 0<=a<8 and 0<=b<8:
   S[s][d]=a*4+(b>>1)
   c,e=a+dr,b+df
   if 0<=c<8 and 0<=e<8:J[s][d]=c*4+(e>>1)
 m=(0,0,2,4,7,11,16,0)[r]+(3 if 2<=r<=5 and 2<=f<=5 else 0)-(1 if f in(0,7) else 0)
 if r==0:m+=8 if f in(2,6) else 4 if f==4 else 0
 PM[s]=m;PK[s]=3*(min(f,7-f)+min(r,7-r))-6
D={1:(0,1),2:(0,1,2,3),-1:(2,3),-2:(0,1,2,3)}
MATE=100000
def ev(b):
 mt=ps=pc=mb=0
 for s in range(32):
  p=b[s]
  if p:
   pc+=1;sg=2*(p>0)-1
   mt+=sg*(290 if abs(p)==2 else 100)
   ps+=sg*((PK if abs(p)==2 else PM)[s if sg>0 else 31-s])
   for d in D[p]:
    t=S[s][d]
    if t>=0:
     v=b[t]
     if v==0:mb+=sg
     elif (v>0)!=(p>0):
      l=J[s][d]
      if l>=0 and b[l]==0:mb+=2*sg
 return mt+ps+mt*(24-pc)//96+3*mb
def caps(b,s,p,out):
 def rec(bd,cur,path,cp):
  grew=False
  for d in D[p]:
   m=S[cur][d];l=J[cur][d]
   if l<0:continue
   v=bd[m]
   if v and (v>0)!=(p>0) and bd[l]==0:
    grew=True
    nb=bd[:];nb[cur]=0;nb[m]=0
    if abs(p)==1 and (l>=28 if p>0 else l<4):out.append((path+(l,),cp+(m,)))
    else:nb[l]=p;rec(nb,l,path+(l,),cp+(m,))
  if not grew and cp:out.append((path,cp))
 rec(b,s,(s,),())
def gm(b,side):
 cp=[];q=[]
 for s in range(32):
  p=b[s]
  if p and (p>0)==(side>0):
   caps(b,s,p,cp)
   for d in D[p]:
    t=S[s][d]
    if t>=0 and b[t]==0:q.append(((s,t),()))
 return (cp,1) if cp else (q,0)
def am(b,mv):
 path,cp=mv
 nb=b[:];p=nb[path[0]];nb[path[0]]=0
 for c in cp:nb[c]=0
 l=path[-1]
 if abs(p)==1 and (l>=28 if p>0 else l<4):p=2*p
 nb[l]=p
 return nb
TT={};KILL={};HIST={}
ND=[0];BUD=[0]
class Abort(Exception):pass
def se(b,side,depth,al,be,ply,ncap):
 ND[0]+=1
 if ND[0]>BUD[0]:raise Abort
 if ncap>=40:return 0
 key=None;tm=None
 if depth>0:
  key=(tuple(b),side,ncap)
  if (h:=TT.get(key)) and h[0]>=depth:
   v,fl,tm=h[1],h[2],h[3]
   if fl==0:return v
   if fl==1:al=max(al,v)
   else:be=min(be,v)
   if al>=be:return v
 mvs,ic=gm(b,side)
 if not mvs:return -MATE+ply
 if depth<=0 and not ic:return ev(b) if side>0 else -ev(b)
 mvs.sort(key=lambda mv:(3,0) if mv==tm else (2,sum(3 if abs(b[c])==2 else 1 for c in mv[1])) if ic else (1,0) if mv in KILL.get(ply,()) else (0,HIST.get((side,mv),0)),reverse=True)
 a0=al;best=-10**9;bm=mvs[0]
 nc2=0 if ic else ncap+1
 nd=depth-1 if depth>0 else 0
 for idx,mv in enumerate(mvs):
  nb=am(b,mv)
  if idx==0:
   v=-se(nb,-side,nd,-be,-al,ply+1,nc2)
  else:
   rd=nd-1 if nd>=2 and not ic and idx>2 and ply>0 else nd
   v=-se(nb,-side,rd,-al-1,-al,ply+1,nc2)
   if al<v<be:
    if rd!=nd:v=-se(nb,-side,nd,-al-1,-al,ply+1,nc2)
    if al<v<be:v=-se(nb,-side,nd,-be,-al,ply+1,nc2)
  if v>best:best,bm=v,mv
  if v>al:al=v
  if al>=be:
   if not ic:
    if mv not in KILL.get(ply,()):KILL[ply]=[mv]+KILL.get(ply,[])[:1]
    HIST[side,mv]=HIST.get((side,mv),0)+depth*depth
   break
 if depth>0:
  fl=0 if a0<best<be else 2 if best<=a0 else 1
  TT[key]=(depth,best,fl,bm)
 return best
def ch(b,side,ncap,gp):
 mvs,_=gm(b,side)
 if len(mvs)==1:return mvs[0]
 pc=sum(1 for p in b if p)
 base=3200+11*pc*pc
 if pc<=8:base+=(9-pc)*450
 base=base*(2 if gp>110 else 5)//5
 base=base*(8 if ncap>=20 else 11 if ncap>=12 else 20)//20
 BUD[0]=base
 best=mvs[0]
 for depth in range(1,61):
  ND[0]=0
  try:se(b,side,depth,-MATE-1,MATE+1,0,ncap)
  except Abort:break
  if (h:=TT.get((tuple(b),side,ncap))):best=h[3]
 return best
url=os.environ["MAKEFUN_ENV_URL"]
def post(path,body):
 req=U.Request(url+path,data=json.dumps(body).encode())
 with U.urlopen(req) as res:return json.load(res)
while True:
 g=post("/game",{})
 if g["status"]=="done":break
 while g["status"]=="your_move":
  w=g["position"].split()
  b=[(0,1,2,-1,-2)[".bBwW".index(c)] for c in w[0]]
  mv=ch(b,(1,-1)[w[1]=="w"],int(w[2]),g["plies"])
  tx="".join(N[s] for s in mv[0])
  lm=g["legal_moves"]
  if tx not in lm:tx=lm[0]
  g=post("/move",{"game":g["game"],"move":tx})
