import json,os,sys,urllib.request as u
E=os.environ.get("MAKEFUN_ENV_URL")or sys.exit("MAKEFUN_ENV_URL is not set")
F="abcdefgh"
M=100000
N=20000
def I(r,f):return r*4+(f-r%2)//2
def R(i):
 r=i>>2
 return r,(i&3)*2+r%2
S=[[] for _ in range(32)]
J=[[] for _ in range(32)]
for i in range(32):
 r,f=R(i)
 for d in(1,-1):
  for g in(1,-1):
   a,b=r+d,f+g
   if 0<=a<8 and 0<=b<8:
    S[i].append((I(a,b),d))
    c,h=r+2*d,f+2*g
    if 0<=c<8 and 0<=h<8:J[i].append((I(a,b),I(c,h),d))
W=[I(7-R(i)[0],R(i)[1])for i in range(32)]
A=tuple(6*(i>>2)+(3 if 2<=R(i)[1]<=5 else 0)+(4 if i>>2==0 else 0)for i in range(32))
K=tuple(3 if 2<=R(i)[1]<=5 else 0 for i in range(32))
def n(i):
 r,f=R(i)
 return F[f]+str(r+1)
def j(b,s,i,p,P,C,o):
 for v,t,d in J[i]:
  e=b[v]
  if e*s<0 and not b[t] and(abs(p)==2 or d==s):
   b[t]=p;b[i]=0;b[v]=0;r=t>>2
   if abs(p)==1 and((s>0 and r==7)or(s<0 and r==0)):o.append((P+(t,),C+(v,)))
   else:
    k=len(o);j(b,s,t,p,P+(t,),C+(v,),o)
    if len(o)==k:o.append((P+(t,),C+(v,)))
   b[t]=0;b[i]=p;b[v]=e
def g(b,s):
 c=[]
 for i,p in enumerate(b):
  if p*s>0:j(b,s,i,p,(i,),(),c)
 if c:return c
 m=[]
 for i,p in enumerate(b):
  if p*s>0:
   for t,d in S[i]:
    if not b[t] and(abs(p)==2 or d==s):m.append(((i,t),()))
 return m
def y(b,m,s):
 P,C=m;p=b[P[0]];b[P[0]]=0;v=[b[c]for c in C]
 for c in C:b[c]=0
 r=P[-1]>>2;b[P[-1]]=2*s if abs(p)==1 and((s>0 and r==7)or(s<0 and r==0))else p
 return p,v
def z(b,m,s,p,v):
 P,C=m;b[P[-1]]=0
 for c,w in zip(C,v):b[c]=w
 b[P[0]]=p
def e(b):
 t=0;n=0
 for i,p in enumerate(b):
  if p==1:t+=100+A[i];n+=1
  elif p==2:t+=130+K[i];n+=1
  elif p==-1:t-=100+A[W[i]];n+=1
  elif p==-2:t-=130+K[W[i]];n+=1
 return t+t*(24-n)//24
class B(Exception):pass
T={}
C=[0]
def q(b,s,d,a,be,l,nc,to):
 C[0]+=1
 if C[0]>N:raise B()
 if nc>=40 or to>=400:return 0
 k=(tuple(b),s);h=T.get(k);ao=a;f=None
 if h and h[0]>=d:
  v,fl=h[1],h[2];f=h[3]
  if fl==0:return v
  if fl==1 and v>=be:return v
  if fl==2 and v<=ao:return v
 if d<=0:
  ms=g(b,s)
  if not ms:return -M+l
  if not ms[0][1]:return e(b)*s
  x=-M;a2=a
  for mv in o(b,s,ms,f):
   p,v=y(b,mv,s)
   try:v2=-q(b,-s,0,-be,-a2,l+1,0,to+1)
   except B:z(b,mv,s,p,v);raise
   z(b,mv,s,p,v)
   if v2>x:
    x=v2
    if x>=be:break
    if x>a2:a2=x
  return x
 ms=g(b,s)
 if not ms:return -M+l
 x=-M;bm=None;a2=a
 for mv in o(b,s,ms,f):
  p,v=y(b,mv,s)
  try:v2=-q(b,-s,d-1,-be,-a2,l+1,0 if mv[1]else nc+1,to+1)
  except B:z(b,mv,s,p,v);raise
  z(b,mv,s,p,v)
  if v2>x:
   x=v2;bm=mv
   if x>=be:break
   if x>a2:a2=x
 fl=1 if x>=be else(2 if x<=ao else 0)
 if len(T)>60000:T.clear()
 T[k]=(d,x,fl,bm)
 return x
def o(b,s,ms,f=None):
 def k(mv):
  P,C=mv;p=b[P[0]];r=P[-1]>>2
  return -(len(C)*10+(1 if abs(p)==1 and((s>0 and r==7)or(s<0 and r==0))else 0))
 ms=sorted(ms,key=k)
 if f is not None and f in ms:ms.remove(f);ms.insert(0,f)
 return ms
def h(b,s,nc,to):
 global N
 ms=g(b,s)
 if len(ms)==1:return ms[0]
 ms=o(b,s,ms);be=ms[0];C[0]=0
 N=20000 if sum(1 for p in b if p)>=14 else 10000
 for d in range(1,13):
  try:
   cu=None;a=-M
   for mv in ms:
    p,v=y(b,mv,s)
    try:v2=-q(b,-s,d-1,-M,-a,1,0 if mv[1]else nc+1,to+1)
    except B:z(b,mv,s,p,v);raise
    z(b,mv,s,p,v)
    if cu is None or v2>a:cu=mv;a=v2
   be=cu;ms.remove(be);ms.insert(0,be)
  except B:break
 return be
def P(p,bo):
 r=u.Request(E+p,data=json.dumps(bo).encode(),headers={"content-type":"application/json"})
 with u.urlopen(r) as x:return json.load(x)
while 1:
 G=P("/game",{})
 if G["status"]=="done":break
 while G["status"]=="your_move":
  w=G["position"].split();b=[0]*32;D={".":0,"b":1,"B":2,"w":-1,"W":-2}
  for i,ch in enumerate(w[0]):b[i]=D[ch]
  s=1 if w[1]=="b" else-1
  mv=h(b,s,int(w[2]),G["plies"])
  G=P("/move",{"game":G["game"],"move":"".join(n(i)for i in mv[0])})
 print("game",G["game"],G["outcome"],file=sys.stderr)
