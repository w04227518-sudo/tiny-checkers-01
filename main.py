import json,os,sys,urllib.request
U=os.environ.get("MAKEFUN_ENV_URL") or sys.exit("no env")
F="abcdefgh"
def nm(i):return F[(i&3)*2+((i>>2)&1)]+str((i>>2)+1)
S=[-1]*128;J=[-1]*128
for i in range(32):
 r=i>>2;f=(i&3)*2+(r&1)
 for d,(dr,df) in enumerate(((1,-1),(1,1),(-1,-1),(-1,1))):
  a=r+dr;b=f+df
  if 0<=a<8 and 0<=b<8:S[i*4+d]=a*4+(b>>1)
  a=r+2*dr;b=f+2*df
  if 0<=a<8 and 0<=b<8:J[i*4+d]=a*4+(b>>1)
def ds(p):return (0,1,2,3) if p*p==4 else ((0,1) if p>0 else (2,3))
def caps(b,i,p,pa,tk,out):
 f=0
 for d in ds(p):
  m=S[i*4+d];j=J[i*4+d]
  if m>=0 and j>=0 and b[m]*p<0 and b[j]==0:
   q=b[m];b[m]=0;b[i]=0;b[j]=p
   if p==1 and j>=28 or p==-1 and j<4:out.append((pa+(j,),tk+(m,)))
   else:caps(b,j,p,pa+(j,),tk+(m,),out)
   b[j]=0;b[i]=p;b[m]=q;f=1
 if not f and len(pa)>1:out.append((pa,tk))
def moves(b,s):
 o=[]
 for i,p in enumerate(b):
  if p*s>0:caps(b,i,p,(i,),(),o)
 if o:return o
 for i,p in enumerate(b):
  if p*s>0:
   for d in ds(p):
    j=S[i*4+d]
    if j>=0 and b[j]==0:o.append(((i,j),()))
 return o
def do(b,mv):
 pa,tk=mv;p=b[pa[0]];cp=[]
 for t in tk:cp.append((t,b[t]));b[t]=0
 b[pa[0]]=0;cr=(p==1 and pa[-1]>=28) or (p==-1 and pa[-1]<4)
 b[pa[-1]]=(2 if p>0 else -2) if cr else p
 return p,cp,cr
def undo(b,mv,p,cp,cr):
 pa,tk=mv;b[pa[-1]]=0;b[pa[0]]=p
 for t,q in cp:b[t]=q
def ev(b):
 n=sum(1 for p in b if p);s=0;kv=140+(24-n)*6
 for i,p in enumerate(b):
  if not p:continue
  r=i>>2;f=(i&3)*2+(r&1);c=4 if 2<=f<=5 else 0
  if p==1:s+=100+3*r+c+(6 if r==0 else 0)+(8 if r>=5 else 0)
  elif p==2:s+=kv+(3 if 2<=f<=5 and 2<=r<=5 else 0)
  elif p==-1:s-=100+3*(7-r)+c+(6 if r==7 else 0)+(8 if r<=2 else 0)
  else:s-=kv+(3 if 2<=f<=5 and 2<=r<=5 else 0)
 return s
TT={};N=[0];NB=20000;INF=99999
class AB(Exception):pass
def qs(b,s,a,be,pl):
 N[0]+=1
 if N[0]>=NB:raise AB
 mv=moves(b,s)
 if not mv:return -INF+pl
 cp=[m for m in mv if m[1]]
 if not cp:return ev(b)*s
 best=-INF
 for m in sorted(cp,key=lambda m:-len(m[1])):
  p,c,cr=do(b,m);v=-qs(b,-s,-be,-a,pl+1);undo(b,m,p,c,cr)
  if v>best:best=v
  if v>a:a=v
  if a>=be:break
 return best
def sr(b,s,a,be,d,pl):
 N[0]+=1
 if N[0]>=NB:raise AB
 if d<=0:return qs(b,s,a,be,pl)
 mv=moves(b,s)
 if not mv:return -INF+pl
 k=(bytes([p+2 for p in b]),s);e=TT.get(k)
 if e and e[0]>=d:
  if e[2]==0:return e[1]
  if e[2]==1 and e[1]>a:a=e[1]
  elif e[2]==2 and e[1]<be:be=e[1]
  if a>=be:return e[1]
 best=-INF;bm=None;ao=a
 for m in order(b,s,mv,e[3] if e else None):
  p,c,cr=do(b,m);v=-sr(b,-s,-be,-a,d-1,pl+1);undo(b,m,p,c,cr)
  if v>best:best=v;bm=m
  if v>a:a=v
  if a>=be:break
 fl=0
 if best<=ao:fl=2
 elif best>=be:fl=1
 TT[k]=(d,best,fl,bm)
 return best
def order(b,s,mv,tm):
 return sorted(mv,key=lambda m:-(10000*(m==tm)+1000*bool(m[1])+10*len(m[1])))
def post(p,body):
 q=urllib.request.Request(U+p,data=json.dumps(body).encode(),headers={"content-type":"application/json"})
 try:
  with urllib.request.urlopen(q) as r:return json.load(r)
 except urllib.error.HTTPError as e:sys.exit(f"{p}: HTTP {e.code}")
def board(pos):
 t=pos.split()[0];m={".":0,"b":1,"B":2,"w":-1,"W":-2}
 return [m[c] for c in t]
def choose(b,s,legal):
 mv=moves(b,s)
 if len(mv)<=1:return (mv[0],0) if mv else None
 if len(TT)>200000:TT.clear()
 N[0]=0;best=mv[0];bs=-INF
 for d in range(1,11):
  try:
   N[0]=0;cur=None;cb=-INF;a=-INF
   for m in order(b,s,mv,None):
    p,c,cr=do(b,m);v=-sr(b,-s,-INF,-a,d-1,1);undo(b,m,p,c,cr)
    if v>cb:cb=v;cur=m
    if v>a:a=v
   best=cur;bs=cb
   if cb>9000:break
  except AB:break
 return best,bs
while True:
 g=post("/game",{})
 if g["status"]=="done":break
 while g["status"]=="your_move":
  b=board(g["position"]);s=1 if g["position"].split()[1]=="b" else -1
  r=choose(b,s,g["legal_moves"])
  if r is None:sys.exit("no move")
  mv,sc=r
  if sc<-500:
   g=post("/resign",{"game":g["game"]});break
  tx="".join(nm(i) for i in mv[0])
  if tx not in g["legal_moves"]:tx=g["legal_moves"][0]
  g=post("/move",{"game":g["game"],"move":tx})
