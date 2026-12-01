import json,os,sys
from urllib import request as R,error as E
U=os.environ.get("MAKEFUN_ENV_URL") or sys.exit("no env")
F="abcdefgh"
M=(1<<64)-1
A=0x0101010101010101
H=0x8080808080808080
JN=[tuple((s+d,s+2*d) if c else None for d,c in ((7,s%8 and s<56),(9,s%8<7 and s<56),(-7,s%8<7 and s>7),(-9,s%8 and s>7))) for s in range(64)]
BM=[100+(s//8)*4+(5 if s//8==0 else 0) for s in range(64)]
BK=[300+6-abs(s%8-3)-abs(s//8-3) for s in range(64)]
class Ab(Exception):pass
N=[0]
BUD=[0]
TT={}
HS={}
def post(p,d):
 q=R.Request(U+p,data=json.dumps(d).encode())
 try:
  with R.urlopen(q) as r:return json.load(r)
 except E.HTTPError as e:sys.exit(e.code)
def nm(s):return F[s%8]+str(s//8+1)
def parse(t):
 b=w=k=0;p=t.split()
 for i,c in enumerate(p[0]):
  r=i//4;s=r*8+(i%4)*2+r%2
  if c=="b":b|=1<<s
  elif c=="B":b|=1<<s;k|=1<<s
  elif c=="w":w|=1<<s
  elif c=="W":w|=1<<s;k|=1<<s
 return b,w,k,p[1]=="b",int(p[2])
def hc(b,w,k,sd):
 oc=b|w;op=w if sd else b;me=b if sd else w;mn=me&~k;kg=me&k
 for d in (7,9,-7,-9):
  mk=M^H if d in(7,-9) else M^A
  pc=kg|(mn if (d>0)==sd else 0)
  md=(pc<<d if d>0 else pc>>-d)&op&mk
  if md and ((md<<d if d>0 else md>>-d)&~oc&mk):return 1
 return 0
def jp(b,w,k,s,sd,pa,cp):
 o=[]
 kg=(k>>s)&1
 for d in range(4):
  t=JN[s][d]
  if not t or not(kg or (d<2)==sd):continue
  m,l=t
  if l<0 or l>63 or abs(l%8-m%8)!=1:continue
  if not(((w if sd else b)>>m)&1):continue
  if ((b|w)>>l)&1:continue
  if (not kg) and ((sd and l//8==7) or ((not sd) and l//8==0)):
   o.append((pa+(l,),cp|(1<<m)));continue
  if sd:nb=(b&~(1<<s))|(1<<l);nw=w&~(1<<m)
  else:nw=(w&~(1<<s))|(1<<l);nb=b&~(1<<m)
  nk=((k&~(1<<s))|(1<<l)) if kg else k&~(1<<s)
  x=jp(nb,nw,nk,l,sd,pa+(l,),cp|(1<<m))
  o+=x if x else [(pa+(l,),cp|(1<<m))]
 return o
def gen(b,w,k,sd):
 me=b if sd else w
 x=me;s=0
 if hc(b,w,k,sd):
  j=[]
  while x:
   if x&1:j+=jp(b,w,k,s,sd,(s,),0)
   s+=1;x>>=1
  return j
 o=[]
 while x:
  if x&1:
   kg=(k>>s)&1
   for d in range(4):
    t=JN[s][d]
    if t and (kg or (d<2)==sd) and not((b|w)>>t[0])&1:o.append(((s,t[0]),0))
  s+=1;x>>=1
 return o
def apply(b,w,k,sd,mv):
 pa,cp=mv;s=pa[0];e=pa[-1]
 if sd:nb=(b&~(1<<s))|(1<<e);nw=w&~cp
 else:nw=(w&~(1<<s))|(1<<e);nb=b&~cp
 nk=k&~(1<<s)&~cp
 if (k>>s)&1 or (sd and e//8==7) or ((not sd) and e//8==0):nk|=1<<e
 return nb,nw,nk
def ev(b,w,k,sd):
 v=0;m=b|w
 while m:
  l=m&-m;s=l.bit_length()-1;m^=l
  if (b>>s)&1:v+=BK[s] if (k>>s)&1 else BM[s]
  else:v-=BK[63-s] if (k>>s)&1 else BM[63-s]
 return v if sd else -v
def sr(b,w,k,sd,d,a,be,pl,nc):
 N[0]+=1
 if N[0]>BUD[0]:raise Ab()
 if nc>=40:return 0
 e=TT.get((b,w,k,sd))
 if e and e[0]>=d:
  if e[1]==0:return e[2]
  if e[1]==1:a=max(a,e[2])
  elif e[1]==2:be=min(be,e[2])
  if a>=be:return e[2]
 ms=gen(b,w,k,sd)
 if not ms:return -(99999-pl)
 v=-10**9
 if d<=0:
  v=ev(b,w,k,sd)
  if not ms[0][1]:return v
  if v>=be:return v
  a=max(a,v)
 ms.sort(key=lambda m:(bool(e) and m==e[3],m[1].bit_count(),HS.get(m,0)),reverse=True)
 a0=a;bm=None
 for m in ms:
  nb,nw,nk=apply(b,w,k,sd,m)
  x=-sr(nb,nw,nk,not sd,d-1,-be,-a,pl+1,0 if m[1] else nc+1)
  if x>v:v=x;bm=m
  if x>a:a=x
  if a>=be:
   HS[m]=HS.get(m,0)+d*d
   break
 TT[(b,w,k,sd)]=(d,2 if v<=a0 else 1 if v>=be else 0,v,bm)
 return v
def best(b,w,k,sd,ms,nc):
 if len(ms)==1:return ms[0]
 TT.clear();HS.clear()
 BUD[0]=8000 if (b|w).bit_count()>10 else 16000
 bm=ms[0]
 for d in (2,4,6,8,10):
  N[0]=0
  try:
   t=TT.get((b,w,k,sd))
   if t:ms.sort(key=lambda m:m==t[3],reverse=True)
   bv=-10**9;cb=None;a=-10**9
   for m in ms:
    nb,nw,nk=apply(b,w,k,sd,m)
    x=-sr(nb,nw,nk,not sd,d-1,-10**9,-a,1,0 if m[1] else nc+1)
    if x>bv:bv=x;cb=m
    if x>a:a=x
   bm=cb
  except Ab:break
 return bm
def choose(t,legal):
 b,w,k,sd,nc=parse(t)
 ms=gen(b,w,k,sd)
 if not ms:return legal[0]
 m=best(b,w,k,sd,ms,nc)
 s="".join(nm(x) for x in m[0])
 return s if s in legal else legal[0]
if __name__=="__main__":
 while True:
  g=post("/game",{})
  if g["status"]=="done":break
  while g["status"]=="your_move":g=post("/move",{"game":g["game"],"move":choose(g["position"],g["legal_moves"])})
