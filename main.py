import json,os,urllib.request
U=os.environ.get("MAKEFUN_ENV_URL")
S,J=[-1]*128,[-1]*128
for i in range(32):
 r=i>>2;f=(i&3)*2|r&1
 for d,(df,dr) in enumerate(((-1,1),(1,1),(-1,-1),(1,-1))):
  a,b=f+df,r+dr
  if 0<=a<8 and 0<=b<8:
   S[i*4+d]=b*4+a//2;c,e=a+df,b+dr
   if 0<=c<8 and 0<=e<8:J[i*4+d]=e*4+c//2
MATE,TT=100000,{}
N=L=0;AB=0;CAP=400
def sp(k,s):return (0 if k or s==0 else 2),3 if k or s else 1
def ev(B,W,K,s):
 bk,wk=B&K,W&K;bm,wm=B^bk,W^wk;pc=(B|W).bit_count()
 if not pc:return 0
 kv=170+(24-pc)*4;mt=(bm.bit_count()-wm.bit_count())*100+(bk.bit_count()-wk.bit_count())*kv;p=0
 for m,sg in (bm,1),(wm,-1),(bk,1),(wk,-1):
  while m:
   b=m&-m;m^=b;q=b.bit_length()-1;r=q>>2;adv=r if sg>0 else 7-r
   p+=sg*(adv*4+(8 if not adv and not K&b else 0)+2*(2<=r<=5))
 if wk==0 and bm and (wm==0 or wm.bit_length()-1>>2<bm.bit_length()-1>>2):p+=48
 if bk==0 and wm and (bm==0 or (bm&-bm).bit_length()-1>>2>(wm&-wm).bit_length()-1>>2):p-=48
 z=mt+p+mt*(24-pc)//64
 return (z if s==0 else -z)+5
def jp(st,q,k,o,th,s,c,out):
 a,z=sp(k,s);any=0
 for d in range(a,z+1):
  ld=J[q*4+d]
  if ld<0:continue
  md=S[q*4+d];mb=1<<md
  if not th&mb or o&1<<ld:continue
  any=1;nc=c|mb
  if not k and (ld>=28 if s==0 else ld<4):out.append((st,ld,1,nc))
  else:jp(st,ld,k,o^mb,th^mb,s,nc,out)
 if not any and c:out.append((st,q,0,c))
def gn(B,W,K,s):
 us,th=(B,W) if s==0 else (W,B);o=B|W;out=[];p=us
 while p:
  b=p&-p;p^=b;q=b.bit_length()-1;jp(q,q,K&b,o^1<<q,th,s,0,out)
 if out:return out
 p=us
 while p:
  b=p&-p;p^=b;q=b.bit_length()-1;k=K&b;a,z=sp(k,s)
  for d in range(a,z+1):
   t=S[q*4+d]
   if t>=0 and not o&1<<t:out.append((q,t,0 if k or not (t>=28 if s==0 else t<4) else 1,0))
 return out
def mk(B,W,K,s,q,fr,to,cr,c):
 fb,tb=1<<fr,1<<to
 if s:W=(W^fb)|tb;B&=~c
 else:B=(B^fb)|tb;W&=~c
 if K&fb:K=K^fb|tb
 elif cr:K|=tb
 return B,W,K&~c,s^1,0 if c else q+1
def ng(B,W,K,s,q,g,d,a,b,p):
 global N,AB
 N+=1
 if N>L:AB=1;return 0
 if q>=40:return 0
 key=(B,W,K,s,q,g);e=TT.get(key);tm=None
 if e:
  tm=e[3]
  if e[0]>=d:
   sc=e[1]
   if abs(sc)>MATE-500:sc+=p if sc<0 else -p
   if e[2]==1 or e[2]==2 and sc>=b or e[2]==3 and sc<=a:return sc
 mv=gn(B,W,K,s)
 if not mv:return -MATE+p
 if g>=CAP:return 0
 if d<=0 and not mv[0][3]:return ev(B,W,K,s)
 mv.sort(key=lambda m:(m!=tm,-m[3].bit_count(),-m[2]))
 best=-MATE*2;bm=mv[0];a0=a
 for i,m in enumerate(mv):
  ch=mk(B,W,K,s,q,*m);e=d-1 if d>0 else 0
  scv=-ng(*ch,g+1,e,-b if i<1 or d<1 else -a-1,-a,p+1)
  if i and not AB and a<scv<b:scv=-ng(*ch,g+1,e,-b,-a,p+1)
  if AB:return 0
  if scv>best:best,bm=scv,m
  if scv>a:a=scv
  if a>=b:break
 st=best+(p if best>MATE-500 else -p if best<-MATE+500 else 0)
 TT[key]=(d if d>0 else 0,st,1 if a0<best<b else 2 if best>=b else 3,bm)
 return best
def think(B,W,K,s,q,g,cap):
 global N,AB,L,CAP
 CAP=cap;mv=gn(B,W,K,s)
 if len(mv)<2:return mv[0] if mv else None
 L=20000 if (B|W).bit_count()>10 else 32000
 best=mv[0];last=0
 for d in range(1,20):
  if d>3 and last*2>L:break
  N=AB=0;a=-MATE;bm=best
  for m in mv:
   sc=-ng(*mk(B,W,K,s,q,*m),g+1,d-1,-MATE,-a,1)
   if AB:break
   if sc>a:a,bm=sc,m
  if AB:break
  last=N;best=bm;mv=[bm]+[x for x in mv if x!=bm]
  if a>MATE-80:break
 return best
def parse(pos):
 sq,sd,q=pos.split();B=W=K=0
 for i,ch in enumerate(sq):
  if ch!=".":
   bit=1<<i;B|=bit*(ch in "bB");W|=bit*(ch in "wW");K|=bit*(ch in "BW")
 return B,W,K,sd>"b",int(q)
def choose(g):
 leg=g["legal_moves"]
 if len(leg)<2:return leg[0]
 B,W,K,s,q=parse(g["position"]);m=think(B,W,K,s,q,g["plies"],g["max_plies"])
 for t in leg:
  p=[(ord(t[i])-97>>1)+(ord(t[i+1])-49<<2) for i in range(0,len(t),2)];c=0
  for x,y in zip(p,p[1:]):
   for d in range(4):
    if J[x*4+d]==y:c|=1<<S[x*4+d]
  if (p[0],p[-1],c)==(m[0],m[1],m[3]):return t
 return leg[0]
def post(path,body):
 return json.loads(urllib.request.urlopen(U+path,json.dumps(body).encode(),timeout=120).read())
def main():
 if not U:exit(2)
 while 1:
  g=post("/game",{})
  if g["status"]=="done":break
  while g["status"]=="your_move":g=post("/move",{"game":g["game"],"move":choose(g)})
if __name__=="__main__":main()
