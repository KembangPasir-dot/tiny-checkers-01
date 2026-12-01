import json,os,sys,urllib.request as r
E=os.environ["MAKEFUN_ENV_URL"]
F="abcdefgh"
S=[];J=[]
for i in range(32):
 a=i//4;b=(i%4)*2+a%2;s=[];j=[]
 for x,y in((1,1),(-1,1),(1,-1),(-1,-1)):
  c=b+x;d=a+y;v=d*4+(c-d%2)//2 if 0<=c<8 and 0<=d<8 else -1;s.append(v)
  e=b+2*x;g=a+2*y;j.append((v,g*4+(e-g%2)//2) if 0<=e<8 and 0<=g<8 else None)
 S.append(tuple(s));J.append(tuple(j))
def gn(b,s):
 o=s*2;f=2-o;oc=b[0]|b[1]|b[2]|b[3];R=[]
 def jp(b2,i,k,p,c):
  q=b2[0]|b2[1]|b2[2]|b2[3];w=b2[f]|b2[f+1];z=False
  for d in((0,1,2,3) if k else((0,1) if s==0 else(2,3))):
   t=J[i][d]
   if t and(w>>t[0])&1 and not(q>>t[1])&1:
    z=True;u=list(b2);u[f if(b2[f]>>t[0])&1 else f+1]&=~(1<<t[0])
    u[o]&=~(1<<i);u[o+1]&=~(1<<i)
    if k:u[o+1]|=1<<t[1]
    elif t[1]//4==(7 if s==0 else 0):u[o+1]|=1<<t[1];R.append((p+(t[1],),c|(1<<t[0])));continue
    else:u[o]|=1<<t[1]
    jp(tuple(u),t[1],k,p+(t[1],),c|(1<<t[0]))
  if not z and len(p)>1:R.append((p,c))
 pc=b[o]|b[o+1]
 while pc:
  y=pc&-pc;pc^=y;i=y.bit_length()-1;jp(b,i,(b[o+1]>>i)&1,(i,),0)
 if R:return R
 Q=[]
 pc=b[o]|b[o+1]
 while pc:
  y=pc&-pc;pc^=y;i=y.bit_length()-1
  for d in((0,1,2,3) if(b[o+1]>>i)&1 else((0,1) if s==0 else(2,3))):
   t=S[i][d]
   if t>=0 and not(oc>>t)&1:Q.append(((i,t),0))
 return Q
def mk(b,s,m):
 p,c=m;a=p[0];z=p[-1];o=s*2;f=2-o;u=list(b);k=(b[o+1]>>a)&1
 u[o]&=~(1<<a);u[o+1]&=~(1<<a);u[f]&=~c;u[f+1]&=~c
 u[o+1 if(k or z//4==(7 if s==0 else 0)) else o]|=1<<z
 return tuple(u)
def ev(b,s):
 t=0;n=0
 for w in range(4):
  x=b[w]
  while x:
   y=x&-x;x^=y;i=y.bit_length()-1;r=i//4;f=(i%4)*2+r%2;n+=1
   if w==0:t+=100+5*r+(5 if r==0 else 0)
   elif w==2:t-=100+5*(7-r)+(5 if r==7 else 0)
   else:t+=(1 if w==1 else-1)*(135+6-abs(2*f-7)-abs(2*r-7))
 if n<12:t+=t*(12-n)//24
 return t if s==0 else-t
TT={};N=[0];C=20000;D=8
class X(Exception):pass
def sr(b,s,d,a,be,pl):
 N[0]+=1
 if N[0]>C:raise X
 k=(b[0],b[1],b[2],b[3],s);e=TT.get(k)
 if e and e[0]>=d:
  if e[2]==0:return e[1]
  if e[2]==1:a=max(a,e[1])
  else:be=min(be,e[1])
  if a>=be:return e[1]
 ms=gn(b,s)
 if not ms:return-100000+pl
 if d==0:return q(b,s,a,be,pl)
 ms.sort(key=lambda m:(-m[1].bit_count(),-(m[0][-1]//4 if s==0 else 7-m[0][-1]//4)))
 if e and e[3] in ms:ms.remove(e[3]);ms.insert(0,e[3])
 a0=a;v=-10**9;bm=ms[0]
 for m in ms:
  w=-sr(mk(b,s,m),1-s,d-1,-be,-a,pl+1)
  if w>v:v=w;bm=m
  if v>a:a=v
  if a>=be:break
 TT[k]=(d,v,2 if v<=a0 else 1 if v>=be else 0,bm)
 return v
def q(b,s,a,be,pl):
 N[0]+=1
 if N[0]>C:raise X
 ms=gn(b,s)
 if not ms:return-100000+pl
 v=ev(b,s)
 if v>=be:return be
 if v>a:a=v
 if pl>26:return a
 cs=[m for m in ms if m[1]]
 cs.sort(key=lambda m:-m[1].bit_count())
 for m in cs:
  v=-q(mk(b,s,m),1-s,-be,-a,pl+1)
  if v>=be:return be
  if v>a:a=v
 return a
def nm(i):return F[(i%4)*2+(i//4)%2]+str(i//4+1)
def sq(x):r=int(x[1])-1;return r*4+(F.index(x[0])-r%2)//2
def md(a,z):
 ra=a//4;fa=(a%4)*2+ra%2;rz=z//4;fz=(z%4)*2+rz%2;rm=(ra+rz)//2;fm=(fa+fz)//2
 return rm*4+(fm-rm%2)//2
def rt(b,s,lg):
 ms=[]
 for mv in lg:
  p=tuple(sq(mv[i:i+2]) for i in range(0,len(mv),2));c=0
  for j in range(len(p)-1):c|=1<<md(p[j],p[j+1])
  ms.append((p,c))
 if len(ms)==1:return lg[0]
 ms.sort(key=lambda m:(-m[1].bit_count(),-(m[0][-1]//4 if s==0 else 7-m[0][-1]//4)))
 N[0]=0;bm=ms[0];bv=-10**9;a=-10**9
 try:
  for m in ms:
   v=-sr(mk(b,s,m),1-s,D-1,-10**9,-a,1)
   if v>bv:bv=v;bm=m
   if v>a:a=v
 except X:pass
 return"".join(nm(i) for i in bm[0])
def post(p,y):
 q=r.Request(E+p,data=json.dumps(y).encode(),headers={"content-type":"application/json"})
 with r.urlopen(q) as z:return json.load(z)
def ps(t):
 b=[0,0,0,0]
 for i,ch in enumerate(t.split()[0]):
  if ch!='.':b["bBwW".index(ch)]|=1<<i
 return tuple(b)
while True:
 g=post("/game",{})
 if g["status"]=="done":break
 while g["status"]=="your_move":
  b=ps(g["position"]);s=0 if g["position"].split()[1]=="b" else 1
  g=post("/move",{"game":g["game"],"move":rt(b,s,g["legal_moves"])})
 print("game",g["game"],g.get("outcome"),file=sys.stderr)
print("done",g.get("wins"),g.get("draws"),g.get("losses"),file=sys.stderr)
