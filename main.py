import json,os,urllib.request
U=os.environ["MAKEFUN_ENV_URL"]
XY=[((i%4)*2+(i//4)%2,i//4) for i in range(32)]
IX={p:i for i,p in enumerate(XY)}
NB=[];JP=[];MD={}
for x,y in XY:
 n=[];j=[]
 for dx,dy in((-1,1),(1,1),(-1,-1),(1,-1)):
  a=IX.get((x+dx,y+dy));b=IX.get((x+2*dx,y+2*dy))
  n.append(a);j.append((a,b) if a is not None and b is not None else None)
  if b is not None:MD[(IX[(x,y)],b)]=a
 NB.append(n);JP.append(j)
MIR=[IX[(7-x,7-y)] for x,y in XY]
PM=[ord(c)-48 for c in "48846::68<<8:@@:>DD>DJJDRXXR0000"]
PK=[ord(c)-48 for c in "0220266228822::22::2288226620220"]
D={'b':(0,1),'w':(2,3)}
TT={};N=0;BUD=12000;TO=TimeoutError
def jumps(B,i,p,sd,path,out):
 for d in D.get(p,(0,1,2,3)):
  j=JP[i][d]
  if not j:continue
  m,l=j;q=B[m]
  if q=='.' or q.lower()==sd or B[l]!='.':continue
  B[i]='.';B[m]='.';B[l]=p
  if (p=='b' and l>=28) or (p=='w' and l<4):out.append(path+(l,))
  else:
   k=len(out);jumps(B,l,p,sd,path+(l,),out)
   if len(out)==k:out.append(path+(l,))
  B[i]=p;B[m]=q;B[l]='.'
def caps(B,sd):
 out=[]
 for i in range(32):
  p=B[i]
  if p!='.' and p.lower()==sd:jumps(B,i,p,sd,(i,),out)
 return out
def gen(B,sd):
 out=caps(B,sd)
 if out:return out
 mv=[]
 for i in range(32):
  p=B[i]
  if p=='.' or p.lower()!=sd:continue
  for d in D.get(p,(0,1,2,3)):
   t=NB[i][d]
   if t is not None and B[t]=='.':mv.append((i,t))
 return mv
def apply(B,path):
 p=B[path[0]];cp=[]
 B[path[0]]='.'
 for a,b in zip(path,path[1:]):
  if abs(XY[a][0]-XY[b][0])==2:
   m=MD[(a,b)];cp.append((m,B[m]));B[m]='.'
 e=path[-1]
 if p=='b' and e>=28:p='B'
 elif p=='w' and e<4:p='W'
 B[e]=p
 return cp
def undo(B,path,cp,p0):
 B[path[-1]]='.';B[path[0]]=p0
 for m,q in cp:B[m]=q
def ev(B):
 s=0
 for i,p in enumerate(B):
  if p=='b':s+=100+PM[i]
  elif p=='B':s+=215+PK[i]
  elif p=='w':s-=100+PM[MIR[i]]
  elif p=='W':s-=215+PK[MIR[i]]
 return s
def qs(B,sd,a,b):
 global N;N+=1
 if N>=BUD:raise TO
 cp=caps(B,sd)
 if not cp:
  v=ev(B)
  return v if sd=='b' else -v
 od='w' if sd=='b' else 'b';best=-10**9
 for path in cp:
  p0=B[path[0]];u=apply(B,path)
  v=-qs(B,od,-b,-a)
  undo(B,path,u,p0)
  if v>best:best=v
  if v>a:a=v
  if a>=b:break
 return best
def search(B,sd,depth,a,b,ply,ncp):
 global N;N+=1
 if N>=BUD:raise TO
 if ncp>=40:return 0
 if depth<=0:return qs(B,sd,a,b)
 key=(''.join(B),sd);tt=TT.get(key);tm=None
 if tt:
  if tt[0]>=depth:
   if tt[2]==0:return tt[1]
   if tt[2]==1:a=max(a,tt[1])
   else:b=min(b,tt[1])
   if a>=b:return tt[1]
  tm=tt[3]
 mv=gen(B,sd)
 if not mv:return -100000+ply
 def score(m):
  s=10**7 if m==tm else 0
  for x,y in zip(m,m[1:]):
   if abs(XY[x][0]-XY[y][0])==2:s+=1000+(300 if B[MD[(x,y)]].isupper() else 100)
  return s
 mv.sort(key=score,reverse=True)
 od='w' if sd=='b' else 'b';best=-10**9;bm=None;a0=a
 for path in mv:
  p0=B[path[0]];u=apply(B,path)
  v=-search(B,od,depth-1,-b,-a,ply+1,0 if len(u) else ncp+1)
  undo(B,path,u,p0)
  if v>best:best=v;bm=path
  if v>a:a=v
  if a>=b:break
 TT[key]=(depth,best,0 if a0<best<b else 2 if best<=a0 else 1,bm)
 return best
def nm(i):
 x,y=XY[i];return "abcdefgh"[x]+str(y+1)
def choose(pos,legal):
 global N
 B,sd,ncp=pos.split();B=list(B);ncp=int(ncp)
 root=[tuple(IX[(ord(s[k])-97,int(s[k+1])-1)] for k in range(0,len(s),2)) for s in legal]
 if len(root)==1:return legal[0]
 od='w' if sd=='b' else 'b';best=root[0];depth=3
 while depth<=30:
  N=0;cb=None;cv=-10**9
  try:
   for path in [best]+[m for m in root if m!=best]:
    p0=B[path[0]];u=apply(B,path)
    v=-search(B,od,depth-1,-10**9,-cv if cv>-10**9 else 10**9,1,0 if len(u) else ncp+1)
    undo(B,path,u,p0)
    if v>cv:cv=v;cb=path
  except TO:break
  if cb:best=cb
  depth+=1
 s=''.join(nm(i) for i in best)
 return s if s in legal else legal[0]
def post(path,body):
 r=urllib.request.Request(U+path,data=json.dumps(body).encode(),headers={"content-type":"application/json"})
 with urllib.request.urlopen(r) as x:return json.load(x)
while True:
 g=post("/game",{})
 if g["status"]=="done":break
 while g["status"]=="your_move":
  g=post("/move",{"game":g["game"],"move":choose(g["position"],g["legal_moves"])})
