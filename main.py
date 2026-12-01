import json,os,urllib.request as u
E=os.getenv("MAKEFUN_ENV_URL")or exit()
S=[];J=[];P=[];Q=[];A=[];R=range(4);U=range(32)
for s in U:
 r=s//4;f=s%4*2+r%2;a=[];j=[]
 for d in R:
  x=r+1-d//2*2;y=f-1+d%2*2
  if 0<=x<8 and 0<=y<8:
   t=x*4+(y-x%2)//2;a.append(t);X=r+2-d//2*4;Y=f-2+d%2*4;j.append((t,X*4+(Y-X%2)//2)if 0<=X<8 and 0<=Y<8 else(-1,-1))
  else:a.append(-1);j.append((-1,-1))
 S.append(a);J.append(j);A.append(sum(1<<t for t in a if t>=0))
 P.append((0,1,3,6,10,15,22,0)[r]+4*(2<=r<=5 and 2<=f<=5)+5*(r==0)-2*(f%7==0))
 Q.append(4*(min(f,7-f)+min(r,7-r))-8)
C=(15<<28,15)
def j(f,c,k,y,o,t,p,v):
 n=0
 for d in R:
  if not k and d//2!=y:continue
  m,l=J[c][d]
  if l<0 or o>>l&1 or not t>>m&1:continue
  n=1;w=p|1<<m
  if not k and C[y]>>l&1:v.append(f|l<<5|w<<10|1<<42)
  else:j(f,l,k,y,o&~(1<<m),t&~(1<<m),w,v)
 if not n and p:v.append(f|c<<5|p<<10)
def g(B,W,K,y):
 u,t=(B,W)if y==0 else(W,B);o=B|W;v=[];q=[];m=u
 while m:
  l=m&-m;s=l.bit_length()-1;m^=l;k=K>>s&1
  if t&A[s]:j(s,s,k,y,o^l,t,0,v)
  for d in R:
   if not k and d//2!=y:continue
   x=S[s][d]
   if x>=0 and not o>>x&1:q.append(s|x<<5|(1<<42 if not k and C[y]>>x&1 else 0))
 return v or q
def d(B,W,K,y,m):
 f=m&31;t=m>>5&31;c=m>>10&0xFFFFFFFF
 if y==0:B=(B^1<<f)|1<<t;W&=~c
 else:W=(W^1<<f)|1<<t;B&=~c
 K&=~c
 if K>>f&1:K^=1<<f|1<<t
 elif m>>42&1:K|=1<<t
 return B,W,K,1-y
def e(B,W,K,y):
 a=p=0;n=(B|W).bit_count()
 for m,g in((B,1),(W,-1)):
  while m:
   l=m&-m;v=l.bit_length()-1;m^=l;x=v if g>0 else v^31
   if K>>v&1:a+=130*g;p+=Q[x]*g
   else:a+=100*g;p+=P[x]*g
 s=a+p+a*(24-n)//96
 return s if y==0 else-s
T={};H=[0]*1024;L=[0]*64;N=[0];F=[0]
def a(B,W,K,y,q,h,al,be,py):
 N[0]+=1
 if N[0]>=30000:F[0]=1;return 0
 if q>=40:return 0
 ms=g(B,W,K,y)
 if not ms:return-100000+py
 if h<=0 and not ms[0]>>10:return e(B,W,K,y)
 k=(B,W,K,y,q);v=T.get(k);t=v[3]if v else-1
 if v:
  z,s,o,w=v
  if z>=h:
   s-=py*(s>99800)-py*(s<-99800)
   if o==1 or o==2 and s>=be or o==3 and s<=al:return s
  t=w
 def o(m):
  if m==t:return 1<<30
  if m==L[py&63]:return 1<<29
  c=m>>10&0xFFFFFFFF
  if c:return 100000+c.bit_count()*16+(m>>42&1)
  return H[m&1023]
 ms.sort(key=o,reverse=True);a0=al;b=-100001;w=ms[0]
 for i,m in enumerate(ms):
  B2,W2,K2,n=d(B,W,K,y,m);u=0 if m>>10 else q+1
  if i==0:s=-a(B2,W2,K2,n,u,h-1,-be,-al,py+1)
  else:
   s=-a(B2,W2,K2,n,u,h-1,-al-1,-al,py+1)
   if al<s<be:s=-a(B2,W2,K2,n,u,h-1,-be,-al,py+1)
  if F[0]:return 0
  if s>b:b=s;w=m
  if s>al:al=s
  if al>=be:
   if not m>>10 and not m>>42&1:H[m&1023]+=h*h+1;L[py&63]=m
   break
 s=b
 s+=py*(s>99800)-py*(s<-99800)
 if len(T)>262144:T.clear()
 T[k]=(h,s,3 if b<=a0 else 2 if b>=be else 1,w)
 return b
def s(B,W,K,y,q):
 ms=g(B,W,K,y)
 if len(ms)==1:return ms[0]
 N[0]=0;F[0]=0;b=ms[0];o=list(ms)
 for h in range(1,16):
  al=-100001;r=[]
  for i,m in enumerate(o):
   B2,W2,K2,n=d(B,W,K,y,m);u=0 if m>>10 else q+1
   if i==0:v=-a(B2,W2,K2,n,u,h-1,-100001,-al,1)
   else:
    v=-a(B2,W2,K2,n,u,h-1,-al-1,-al,1)
    if al<v<100000:v=-a(B2,W2,K2,n,u,h-1,-100001,-al,1)
   if F[0]:break
   r.append((v,m))
   if v>al:al=v
  else:
   r.sort(key=lambda x:-x[0]);o=[m for _,m in r];b=o[0]
   if r[0][0]>=99800:break
   continue
  break
 return b
V=["abcdefgh"[(s%4)*2+(s//4)%2]+str(s//4+1) for s in U]
def h(x):
 z=x.split();B=W=K=0
 for i,c in enumerate(z[0]):
  if c in"bB":B|=1<<i
  if c in"wW":W|=1<<i
  if c.isupper():K|=1<<i
 return B,W,K,0 if z[1]=="b" else 1,int(z[2])
def t(x,l):
 B,W,K,y,q=h(x);m=s(B,W,K,y,q);f=m&31;w=m>>5&31;c=m>>10&0xFFFFFFFF
 for r in l:
  z=[V.index(r[i:i+2])for i in range(0,len(r),2)]
  if z[0]!=f or z[-1]!=w:continue
  v=0
  for a,b in zip(z,z[1:]):
   if abs(a//4-b//4)==2:v|=1<<next(m for m,l in J[a] if l==b)
  if v==c:return r
 return l[0]
def q(a,b):
 try:
  with u.urlopen(u.Request(E+a,json.dumps(b).encode(),{"content-type":"application/json"}))as v:return json.load(v)
 except Exception as x:exit(a+str(x))
while 1:
 G=q("/game",{})
 if G["status"]=="done":break
 while G["status"]=="your_move":
  G=q("/move",{"game":G["game"],"move":t(G["position"],G["legal_moves"])})
