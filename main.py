import json,os,sys,urllib.request
F="abcdefgh";X=[];Y=[];SQ=[];NB=[]
for i in range(32):
 y=i//4;x=(i%4)*2+y%2;X.append(x);Y.append(y);SQ.append(F[x]+str(y+1))
D=((1,1),(-1,1),(1,-1),(-1,-1))
for i in range(32):
 r=[]
 for dx,dy in D:
  x=X[i]+dx;y=Y[i]+dy;r.append(y*4+x//2 if 0<=x<8 and 0<=y<8 else -1)
 NB.append(r)
C=[3-abs(2*x-7)//2 for x in X]
MATE=100000;LIM=36000;TT={};N=0
class Abort(Exception):pass
def dirs(p,s):return range(4) if abs(p)==2 else (0,1) if s>0 else (2,3)
def jumps(b,i,p,s,path,caps):
 r=[]
 for d in dirs(p,s):
  m=NB[i][d]
  if m<0 or b[m]*s>=0:continue
  j=NB[m][d]
  if j<0 or b[j]:continue
  nb=b[:];nb[i]=0;nb[m]=0;np=p;cr=abs(p)==1 and Y[j]==(7 if s>0 else 0)
  if cr:np=2*s
  nb[j]=np
  if cr:r.append((path+(j,),caps+(m,)))
  else:
   more=jumps(nb,j,np,s,path+(j,),caps+(m,))
   r+=more or [(path+(j,),caps+(m,))]
 return r
def moves(b,s):
 r=[]
 for i,p in enumerate(b):
  if p*s>0:r+=jumps(b,i,p,s,(i,),())
 if r:return r
 for i,p in enumerate(b):
  if p*s>0:
   for d in dirs(p,s):
    j=NB[i][d]
    if j>=0 and not b[j]:r.append(((i,j),()))
 return r
def apply(b,mv,s):
 path,caps=mv;nb=b[:];p=nb[path[0]];nb[path[0]]=0
 for c in caps:nb[c]=0
 j=path[-1]
 if abs(p)==1 and Y[j]==(7 if s>0 else 0):p=2*s
 nb[j]=p;return nb
def ev(b,s):
 sc=np=0
 for i,p in enumerate(b):
  if not p:continue
  np+=1;c=C[i];y=Y[i]
  if abs(p)==1:
   g=y if p>0 else 7-y;v=100+g*7+c*3+(6 if g==0 else 0)+(10 if g>=5 else 0)
  else:v=300+c*4
  mob=0
  for d in dirs(p,1 if p>0 else -1):
   j=NB[i][d]
   if j>=0 and not b[j]:mob+=1
  v+=mob*2;sc+=v if p>0 else -v
 if np<24:sc+=sc*(24-np)//96
 return sc*s
def oscore(b,mv,s,ttm):
 if mv==ttm:return 100000
 path,caps=mv;sc=sum(300 if abs(b[c])==2 else 100 for c in caps)+len(caps)*10
 if abs(b[path[0]])==1 and Y[path[-1]]==(7 if s>0 else 0):sc+=80
 return sc
def qs(b,s,nc,a,be,ply,ms=None):
 global N
 if ms is None:
  N+=1
  if N>LIM:raise Abort
  if nc>=40:return 0
  ms=moves(b,s)
  if not ms:return -MATE+ply
 if not ms[0][1]:return ev(b,s)
 ms.sort(key=lambda mv:-oscore(b,mv,s,None));best=-10**9
 for mv in ms:
  v=-qs(apply(b,mv,s),-s,0,-be,-a,ply+1)
  if v>best:best=v
  if v>a:a=v
  if a>=be:break
 return best
def search(b,s,nc,depth,a,be,ply):
 global N;N+=1
 if N>LIM:raise Abort
 if nc>=40:return 0
 ms=moves(b,s)
 if not ms:return -MATE+ply
 if depth<=0:return qs(b,s,nc,a,be,ply,ms)
 key=(tuple(b),s,nc);ent=TT.get(key);ttm=None
 if ent:
  ttm=ent[3]
  if ent[0]>=depth:
   if ent[2]==0:return ent[1]
   if ent[2]==1:a=max(a,ent[1])
   else:be=min(be,ent[1])
   if a>=be:return ent[1]
 ms.sort(key=lambda mv:-oscore(b,mv,s,ttm));best=-10**9;bm=ms[0];a0=a
 for mv in ms:
  v=-search(apply(b,mv,s),-s,0 if mv[1] else nc+1,depth-1,-be,-a,ply+1)
  if v>best:best=v;bm=mv
  if v>a:a=v
  if a>=be:break
 TT[key]=(depth,best,2 if best<=a0 else 1 if best>=be else 0,bm);return best
def parse_mv(m):
 path=tuple(SQ.index(m[i:i+2]) for i in range(0,len(m),2))
 return path,tuple(((Y[a]+Y[c])//2)*4+((X[a]+X[c])//2)//2 for a,c in zip(path,path[1:]) if abs(Y[c]-Y[a])==2)
def choose(pos,legal):
 global N,TT
 f=pos.split();mp={'.':0,'b':1,'B':2,'w':-1,'W':-2};b=[mp[ch] for ch in f[0]];s=1 if f[1]=='b' else -1;nc=int(f[2]) if len(f)>2 else 0
 if len(legal)==1:return legal[0]
 rms=[(m,parse_mv(m)) for m in legal];best=legal[0];TT={};N=0
 for depth in range(1,15):
  try:
   a=-10**9;be=10**9;cur=best;bs=-10**9
   rms.sort(key=lambda t:-(100000 if t[0]==best else oscore(b,t[1],s,None)))
   for m,mv in rms:
    v=-search(apply(b,mv,s),-s,0 if mv[1] else nc+1,depth-1,-be,-a,1)
    if v>bs:bs=v;cur=m
    if v>a:a=v
   best=cur
  except Abort:break
 return best
def post(u,p,b):
 r=urllib.request.Request(u+p,data=json.dumps(b).encode(),headers={"content-type":"application/json"})
 with urllib.request.urlopen(r) as x:return json.load(x)
def main():
 u=os.environ.get("MAKEFUN_ENV_URL") or sys.exit(1)
 while True:
  g=post(u,"/game",{})
  if g["status"]=="done":break
  while g["status"]=="your_move":g=post(u,"/move",{"game":g["game"],"move":choose(g["position"],g["legal_moves"])})
if __name__=="__main__":main()
