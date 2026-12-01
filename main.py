import os,json,urllib.request
F="abcdefgh"
A=[1,1,2,2,3,4,5,6]
B=[0,2,5,8,8,5,2,0]
C=40000
D=8
X=0
TT={}
K={}
H={}
U=os.environ.get("MAKEFUN_ENV_URL","")
class E(Exception):pass
def nm(i):
 r=i//4
 return F[(i%4)*2+r%2]+str(r+1)
def ds(s,k):
 return((1,1),(1,-1),(-1,1),(-1,-1)) if k else((1,1),(1,-1)) if s==0 else((-1,1),(-1,-1))
def gn(b,s):
 o=b[0]|b[1]|b[2]|b[3]
 om=b[s*2];ok=b[s*2+1]
 ms=[]
 def jp(i,bb,p,c,k):
  r=i//4;f=(i%4)*2+r%2
  oo=bb[0]|bb[1]|bb[2]|bb[3]
  em=bb[2-s*2]|bb[3-s*2]
  z=[]
  for dr,df in ds(s,k):
   nr=r+dr;nf=f+df;lr=r+2*dr;lf=f+2*df
   if 0<=nr<8 and 0<=nf<8 and 0<=lr<8 and 0<=lf<8:
    j=nr*4+(nf-nr%2)//2;q=lr*4+(lf-lr%2)//2
    if em>>j&1 and not oo>>q&1:
     nb=list(bb)
     nb[2-s*2]&=~(1<<j);nb[3-s*2]&=~(1<<j)
     if k:nb[s*2+1]&=~(1<<i);nb[s*2+1]|=1<<q
     else:nb[s*2]&=~(1<<i);nb[s*2]|=1<<q
     if not k and((s==0 and lr==7)or(s==1 and lr==0)):z.append((p+(q,),c+(j,)))
     else:
      w=jp(q,nb,p+(q,),c+(j,),k)
      z+=w if w else[(p+(q,),c+(j,))]
  return z
 for i in range(32):
  if om>>i&1:
   for p,c in jp(i,b,(),(),0):ms.append((i,p,c))
  elif ok>>i&1:
   for p,c in jp(i,b,(),(),1):ms.append((i,p,c))
 if ms:return ms
 for i in range(32):
  if(om|ok)>>i&1:
   k=ok>>i&1;r=i//4;f=(i%4)*2+r%2
   for dr,df in ds(s,k):
    nr=r+dr;nf=f+df
    if 0<=nr<8 and 0<=nf<8:
     j=nr*4+(nf-nr%2)//2
     if not o>>j&1:ms.append((i,(j,),()))
 return ms
def mk(b,s,m):
 f,p,c=m;nb=list(b)
 if nb[s*2]>>f&1:
  nb[s*2]&=~(1<<f);t=p[-1];r=t//4
  if(s==0 and r==7)or(s==1 and r==0):nb[s*2+1]|=1<<t
  else:nb[s*2]|=1<<t
 else:nb[s*2+1]&=~(1<<f);nb[s*2+1]|=1<<p[-1]
 for j in c:nb[2-s*2]&=~(1<<j);nb[3-s*2]&=~(1<<j)
 return nb
def ev(b,s):
 t=0;n=0
 for i in range(32):
  r=i//4;f=(i%4)*2+r%2
  if b[0]>>i&1:t+=100+5*A[r]+B[f];n+=1
  if b[1]>>i&1:t+=135+6-abs(2*f-7)-abs(2*r-7);n+=1
  if b[2]>>i&1:t-=100+5*A[7-r]+B[f];n+=1
  if b[3]>>i&1:t-=135+6-abs(2*f-7)-abs(2*r-7);n+=1
 if n<12:t+=t*(12-n)//24
 return t if s==0 else -t
def q(b,s,a,be,pl):
 if pl>26:return ev(b,s)
 ms=gn(b,s)
 if not ms:return -99999+pl
 st=ev(b,s)
 if st>=be:return be
 if st>a:a=st
 for m in ms:
  if not m[2]:continue
  sc=-q(mk(b,s,m),1-s,-be,-a,pl+1)
  if sc>=be:return be
  if sc>a:a=sc
 return a
def sr(b,s,d,a,be,pl):
 global X
 X+=1
 if X>C:raise E
 if d<=0 or pl>26:return q(b,s,a,be,pl)
 ms=gn(b,s)
 if not ms:return -99999+pl
 ky=(b[0],b[1],b[2],b[3],s)
 e=TT.get(ky)
 if e and e[0]>=d:
  if e[2]==0:return e[1]
  if e[2]==1 and e[1]>=be:return e[1]
  if e[2]==2 and e[1]<=a:return e[1]
 tm=e[3] if e else None
 ms.sort(key=lambda m:(m==tm,m in K.get(pl,()),H.get(m,0)),reverse=True)
 bs=-999999;bm=ms[0];al=a
 for m in ms:
  sc=-sr(mk(b,s,m),1-s,d-1,-be,-al,pl+1)
  if sc>bs:bs=sc;bm=m
  if sc>al:al=sc
  if al>=be:
   L=K.get(pl,[])
   if m not in L:L.insert(0,m);K[pl]=L[:2]
   H[m]=H.get(m,0)+d*d
   break
 TT[ky]=(d,bs,0 if bs>a and bs<be else(1 if bs>=be else 2),bm)
 return bs
def rt(b,s):
 global X
 X=0
 if len(TT)>200000:TT.clear()
 ms=gn(b,s)
 if not ms:return None
 ms.sort(key=lambda m:H.get(m,0),reverse=True)
 bv=-999999;bm=ms[0];al=-999999
 for m in ms:
  try:sc=-sr(mk(b,s,m),1-s,D-1,-999999,-al,1)
  except E:break
  if sc>bv:bv=sc;bm=m
  if sc>al:al=sc
 return bm
def ps(p):
 w=p.split();b=[0,0,0,0]
 for i,ch in enumerate(w[0]):
  if ch=='b':b[0]|=1<<i
  elif ch=='B':b[1]|=1<<i
  elif ch=='w':b[2]|=1<<i
  elif ch=='W':b[3]|=1<<i
 return b,0 if w[1]=='b' else 1
def post(p,d):
 q=urllib.request.Request(U+p,data=json.dumps(d).encode(),headers={"Content-Type":"application/json"})
 return json.load(urllib.request.urlopen(q))
def main():
 while 1:
  g=post("/game",{})
  if g.get("status")=="done":return
  while g.get("status")=="your_move":
   b,s=ps(g["position"])
   m=rt(b,s)
   if m is None:g=post("/resign",{"game":g["game"]})
   else:
    f,p,c=m
    g=post("/move",{"game":g["game"],"move":nm(f)+"".join(nm(x) for x in p)})
if __name__=="__main__":main()
