import json,os,sys,urllib.request as q
U=os.environ.get("MAKEFUN_ENV_URL")
N=25000;W=100000
T=[-1]*128;P=[-1]*128;A=[0]*32;G=[0]*32;K=[0]*32
for s in range(32):
 r=s//4;f=s%4*2+r%2
 A[s]=r*6+6*(r==0)+3*(2<=f<=5)+4*(r>=5)
 G[s]=(7-r)*6+6*(r==7)+3*(2<=f<=5)+4*(r<=2)
 K[s]=10-(abs(3.5-r)+abs(1.5-f//2))*2
 for d,(a,b) in enumerate(((1,-1),(1,1),(-1,-1),(-1,1))):
  x,y=r+a,f+b
  if 0<=x<8 and 0<=y<8:T[s*4+d]=x*4+y//2
  x,y=r+2*a,f+2*b
  if 0<=x<8 and 0<=y<8:P[s*4+d]=x*4+y//2
def C(k,u,t):return k==0 and (t>=28 if u==0 else t<4)
def S(x,t,v):
 s=0
 while x:
  y=x&-x;s+=v+t[y.bit_length()-1];x^=y
 return s
def E(a,b,c,d,f):
 s=S(a,A,100)+S(b,K,175)-S(c,G,100)-S(d,K,175)
 n=(a|b|c|d).bit_count()
 s+=s*(24-n)//32
 return s if f==0 else -s
def dfs(s,k,u,V,e,o,p,r,R):
 h=0
 for d in r:
  m=T[s*4+d];t=P[s*4+d]
  if m>=0 and t>=0 and (e>>m)&1 and not (o>>t)&1:
   h=1
   Y=list(V)
   if (V[2-2*u]>>m)&1:Y[2-2*u]&=~(1<<m)
   else:Y[3-2*u]&=~(1<<m)
   j=2*u+1 if k else 2*u
   Y[j]&=~(1<<s);Y[j]|=1<<t
   if C(k,u,t):R.append((p+(t,),1000))
   else:dfs(t,k,u,Y,Y[2-2*u]|Y[3-2*u],Y[0]|Y[1]|Y[2]|Y[3],p+(t,),r,R)
 if not h and len(p)>1:R.append((p,100*(len(p)-1)))
def gen(V,u):
 a=V[2*u];b=V[2*u+1];c=V[2-2*u];d=V[3-2*u];e=c|d;o=a|b|c|d;w=a|b;R=[];Q=[]
 x=w
 while x:
  y=x&-x;s=y.bit_length()-1;x^=y
  k=(b>>s)&1;r=range(4) if k else range(2*u,2*u+2)
  dfs(s,k,u,V,e,o,(s,),r,R)
  for z in r:
   t=T[s*4+z]
   if t>=0 and not (o>>t)&1:Q.append(((s,t),30 if C(k,u,t) else 0))
 return (R,1) if R else (Q,0)
def app(V,u,p):
 Y=list(V);s=p[0];k=(Y[2*u+1]>>s)&1
 Y[2*u+1 if k else 2*u]&=~(1<<s)
 for j in range(len(p)-1):
  a,b=p[j],p[j+1]
  if abs(a//4-b//4)==2:
   ra=a//4;rb=b//4;fa=a%4*2+ra%2;fb=b%4*2+rb%2;m=(ra+rb)//2*4+(fa+fb)//4
   for z in range(4):
    if (Y[z]>>m)&1:Y[z]&=~(1<<m)
 t=p[-1];c=C(k,u,t)
 Y[2*u+1 if (k or c) else 2*u]|=1<<t
 return Y
TT={};KL={};ND=[0];AB=[0]
def qs(V,u,a,b,p):
 ND[0]+=1
 if ND[0]>=N:AB[0]=1;return 0
 s=E(V[0],V[1],V[2],V[3],u)
 if s>=b:return b
 if s>a:a=s
 g,c=gen(V,u)
 if not g:return -W+p
 if not c:return a
 for pa,sc in sorted(g,key=lambda m:-m[1]):
  v=-qs(app(V,u,pa),1-u,-b,-a,p+1)
  if AB[0]:return 0
  if v>a:
   a=v
   if a>=b:break
 return a
def srch(V,u,d,a,b,p):
 ND[0]+=1
 if ND[0]>=N:AB[0]=1;return 0
 if d<=0:return qs(V,u,a,b,p)
 k=tuple(V)+(u,)
 z=TT.get(k);t=None;a0=a;b0=b
 if z and z[0]>=d:
  if z[1]==0:return z[2]
  if z[1]==1:a=max(a,z[2])
  if z[1]==2:b=min(b,z[2])
  if a>=b:return z[2]
  t=z[3]
 g,c=gen(V,u)
 if not g:return -W+p
 g.sort(key=lambda m:-(m[1]+(W if m[0]==t else 0)+(500 if m[0] in KL.get(p,()) else 0)))
 bs=-W-1;bm=None
 for pa,sc in g:
  v=-srch(app(V,u,pa),1-u,d-1,-b,-a,p+1)
  if AB[0]:return 0
  if v>bs:bs=v;bm=pa
  if v>a:
   a=v
   if a>=b:
    l=KL.setdefault(p,[])
    if pa not in l:l.insert(0,pa);del l[2:]
    break
 if not AB[0]:TT[k]=(d,1 if bs>=b0 else 2 if bs<=a0 else 0,bs,bm)
 return bs
def rt(V,u,L):
 if len(L)==1:return L[0][0]
 ND[0]=0;AB[0]=0;bs=L[0][0];cur=sorted(L,key=lambda m:-m[1])
 for d in range(1,41):
  AB[0]=0;a=-W-1;b=W+1;ib=None;iv=-W-1
  for pa,sc in cur:
   v=-srch(app(V,u,pa),1-u,d-1,-b,-a,1)
   if AB[0]:break
   if v>iv:iv=v;ib=pa
   if v>a:a=v
  if AB[0] or ib is None:break
  bs=ib;cur=[(bs,9999)]+[m for m in cur if m[0]!=bs]
  if abs(iv)>W-100:break
 return bs
def post(y,j):
 r=q.Request(U+y,data=json.dumps(j).encode())
 with q.urlopen(r) as s:return json.load(s)
def nm(i):return "abcdefgh"[(i%4)*2+(i//4)%2]+str(i//4+1)
def ix(n):return (int(n[1])-1)*4+(ord(n[0])-97)//2
def ch(p,L):
 f,t,_=p.split();V=[0,0,0,0]
 for i,h in enumerate(f):
  if h!='.':V['bBwW'.index(h)]|=1<<i
 u=0 if t=='b' else 1
 M=[(tuple(ix(m[j:j+2]) for j in range(0,len(m),2)),0) for m in L]
 g,c=gen(V,u)
 if {x[0] for x in g}!={x[0] for x in M}:g=[(pa,0) for pa,_ in M]
 S={x[0]:x[1] for x in g}
 return "".join(nm(s) for s in rt(V,u,[(pa,S.get(pa,0)) for pa,_ in M]))
def main():
 U or sys.exit(1)
 while True:
  g=post("/game",{})
  if g["status"]=="done":break
  while g["status"]=="your_move":
   g=post("/move",{"game":g["game"],"move":ch(g["position"],g["legal_moves"])})
main()
