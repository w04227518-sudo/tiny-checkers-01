import os,sys,json,urllib.request as u
INF=99999
DR=((1,-1),(1,1),(-1,-1),(-1,1))
STEP=[-1]*128;JUMP=[-1]*128
def _sq(r,f):
 return r*4+((f-(r&1))>>1) if 0<=r<8 and 0<=f<8 else -1
for i in range(32):
 r=i>>2;f=(i&3)*2+(r&1)
 for d,(dr,df) in enumerate(DR):
  STEP[i*4+d]=_sq(r+dr,f+df);JUMP[i*4+d]=_sq(r+2*dr,f+2*df)
NM="abcdefgh"
def nm(i):
 r=i>>2;return NM[(i&3)*2+(r&1)]+str(r+1)
def ds(p):return range(4) if abs(p)==2 else (0,1) if p==1 else (2,3)
def caps(b,i,p,path,taken,out):
 anyj=False
 for d in ds(p):
  m=STEP[i*4+d]
  if m>=0 and b[m]*p<0:
   j=JUMP[i*4+d]
   if j>=0 and b[j]==0:
    anyj=True;q=b[m];b[m]=0;b[i]=0;b[j]=p
    if (p==1 and j>=28) or (p==-1 and j<4):out.append((path+(j,),taken+(m,)))
    else:caps(b,j,p,path+(j,),taken+(m,),out)
    b[j]=0;b[i]=p;b[m]=q
 if not anyj and len(path)>1:out.append((path,taken))
def moves(b,s):
 out=[]
 for i,p in enumerate(b):
  if p*s>0:caps(b,i,p,(i,),(),out)
 if out:return out
 for i,p in enumerate(b):
  if p*s>0:
   for d in ds(p):
    j=STEP[i*4+d]
    if j>=0 and b[j]==0:out.append(((i,j),()))
 return out
def do(b,mv):
 path,taken=mv;p=b[path[0]];cap=[b[t] for t in taken]
 for t in taken:b[t]=0
 b[path[0]]=0;b[path[-1]]=p
 if (p==1 and path[-1]>=28) or (p==-1 and path[-1]<4):b[path[-1]]=2 if p>0 else -2
 return p,cap
def undo(b,mv,o,cap):
 path,taken=mv;b[path[-1]]=0;b[path[0]]=o
 for t,v in zip(taken,cap):b[t]=v
def ev(b):
 n=sum(map(bool,b));kv=140+(24-n)*6;v=0
 for i,p in enumerate(b):
  if not p:continue
  r=i>>2;f=(i&3)*2+(r&1);c=4 if 2<=f<=5 else 0;k=3 if 2<=f<=5 and 2<=r<=5 else 0
  if p==1:v+=100+3*r+c+(6 if r==0 else 0)+(8 if r>=5 else 0)
  elif p==2:v+=kv+k
  elif p==-1:v-=100+3*(7-r)+c+(6 if r==7 else 0)+(8 if r<=2 else 0)
  else:v-=kv+k
 return v
TT={};N=[0];NB=20000
class Abort(Exception):pass
def q(b,s,a,be,ply):
 N[0]+=1
 if N[0]>=NB:raise Abort
 ms=moves(b,s)
 if not ms:return -INF+ply
 cs=[m for m in ms if m[1]]
 if not cs:return ev(b)*s
 cs.sort(key=lambda m:-len(m[1]));best=-INF
 for mv in cs:
  o,cap=do(b,mv)
  try:v=-q(b,-s,-be,-a,ply+1)
  finally:undo(b,mv,o,cap)
  if v>best:best=v
  if v>a:a=v
  if a>=be:break
 return best
def sr(b,s,a,be,d,ply):
 N[0]+=1
 if N[0]>=NB:raise Abort
 if d<=0:return q(b,s,a,be,ply)
 ms=moves(b,s)
 if not ms:return -INF+ply
 key=(bytes(x+2 for x in b),s);e=TT.get(key);bm=None
 if e and e[0]>=d:
  if e[2]==0:return e[1]
  if e[2]==1 and e[1]>a:a=e[1]
  if e[2]==2 and e[1]<be:be=e[1]
  if a>=be:return e[1]
  bm=e[3]
 a0=a
 ms.sort(key=lambda m:(m==bm)*10000+(1000+10*len(m[1]) if m[1] else 0),reverse=True)
 best=-INF;bmv=None
 for mv in ms:
  o,cap=do(b,mv)
  try:v=-sr(b,-s,-be,-a,d-1,ply+1)
  finally:undo(b,mv,o,cap)
  if v>best:best=v;bmv=mv
  if v>a:a=v
  if a>=be:break
 TT[key]=(d,best,2 if best<=a0 else 1 if best>=be else 0,bmv)
 return best
def choose(b,s):
 ms=moves(b,s)
 if len(ms)<=1:return (ms[0] if ms else None),0
 if len(TT)>200000:TT.clear()
 best=ms[0];bs=0
 for d in range(1,11):
  N[0]=0;a=-INF;bm=ms[0];bv=-INF
  try:
   for mv in ms:
    o,cap=do(b,mv)
    try:v=-sr(b,-s,-INF,-a,d-1,1)
    finally:undo(b,mv,o,cap)
    if v>bv:bv=v;bm=mv
    if v>a:a=v
  except Abort:break
  best,bs=bm,bv
  if bs>9000:break
 return best,bs
CM={".":0,"b":1,"B":2,"w":-1,"W":-2}
def post(url,path,body):
 rq=u.Request(url+path,data=json.dumps(body).encode(),headers={"Content-Type":"application/json"},method="POST")
 try:
  with u.urlopen(rq) as r:return json.loads(r.read())
 except Exception as e:print("refused",getattr(e,"code",500),file=sys.stderr);sys.exit(1)
def main():
 url=os.getenv("MAKEFUN_ENV_URL")
 if not url:sys.exit("no env url")
 while True:
  g=post(url,"/game",{})
  if g.get("status")=="done":return 0
  if g.get("status")!="your_move":sys.exit(g)
  sq,sd,_=g["position"].split()
  b=[CM[c] for c in sq];s=1 if sd=="b" else -1
  mv,sc=choose(b,s)
  if mv is None or sc<-500:post(url,"/resign",{"game":g["game"]});continue
  tx="".join(nm(i) for i in mv[0])
  if tx not in g["legal_moves"]:tx=g["legal_moves"][0]
  post(url,"/move",{"game":g["game"],"move":tx})
if __name__=="__main__":sys.exit(main())
