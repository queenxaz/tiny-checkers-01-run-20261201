import json,os,urllib.request as u
E=os.environ["MAKEFUN_ENV_URL"]
def P(p,b):
 try:
  r=u.Request(E+p,data=json.dumps(b).encode())
  with u.urlopen(r) as x:return json.load(x)
 except Exception:return None
S=[-1]*128;J=[-1]*128
for s in range(32):
 r=s>>2;f=(s&3)*2+(r&1)
 for d in range(4):
  a=1 if d<2 else -1;b=-1 if d%2==0 else 1
  x=r+a;y=f+b
  if 0<=x<8 and 0<=y<8:S[s*4+d]=x*4+(y>>1)
  x=r+2*a;y=f+2*b
  if 0<=x<8 and 0<=y<8:J[s*4+d]=x*4+(y>>1)
A=[ord(c)-49 for c in "09591110266358847;;8<??;@AAA1110"]
Y=[ord(c)-55 for c in "17:47=:47=@:=C@::@C=:@=74:=74:71"]
def G(B,W,K,z):
 U=B if z==0 else W;T=W if z==0 else B;O=B|W;M=[];N=[]
 def j(a,s,k,d0,d1,O,T,t):
  n=0
  for d in range(d0,d1+1):
   l=J[s*4+d]
   if l<0 or O>>l&1:continue
   e=S[s*4+d]
   if not T>>e&1:continue
   n=1;q=t|1<<e
   if not k and (l>=28 if z==0 else l<4):M.append(a|l<<5|q<<11|1<<10)
   else:j(a,l,k,d0,d1,O&~(1<<e),T&~(1<<e),q)
  if not n and t:M.append(a|s<<5|t<<11)
 m=U
 while m:
  b=m&-m;s=b.bit_length()-1;m^=b;k=K>>s&1;d=0 if k or z==0 else 2;e=3 if k else d+1
  j(s,s,k,d,e,O^b,T,0)
  for q in range(d,e+1):
   t=S[s*4+q]
   if t>=0 and not O>>t&1:N.append(s|t<<5|(1<<10 if not k and (t>=28 if z==0 else t<4) else 0))
 return M or N
def V(B,W,K,z):
 U=B if z==0 else W;T=W if z==0 else B;O=B|W;m=U;f=0
 while m:
  b=m&-m;s=b.bit_length()-1;m^=b;k=K>>s&1;d=0 if k or z==0 else 2;e=3 if k else d+1
  for q in range(d,e+1):
   l=J[s*4+q]
   if l>=0 and not O>>l&1 and T>>S[s*4+q]&1:return 2
   t=S[s*4+q]
   if t>=0 and not O>>t&1:f=1
 return f
def F(B,W,K):
 t=0;p=0
 for M,g in((B,1),(W,-1)):
  m=M
  while m:
   b=m&-m;s=b.bit_length()-1;m^=b;q=s if g>0 else 31-s;k=K>>s&1
   t+=g*(100+75*k);p+=g*(Y[q] if k else A[q])
 n=(B|W).bit_count()
 return t+p+t*(24-n)//96
def D(B,W,K,z,m):
 f=m&31;t=m>>5&31;c=m>>11;v=(1<<f)|(1<<t)
 if z==0:B^=v;W&=~c
 else:W^=v;B&=~c
 K&=~c
 if m>>10&1:K|=1<<t
 elif K>>f&1:K^=(1<<f)|(1<<t)
 return B,W,K
Q={};H=[0]*2048;L=[0]*256;N=[0];X=[0];O=[0];LM=20000
def R(B,W,K,z,d,a,b,p,q,g):
 N[0]+=1
 if N[0]>=LM and not O[0]:X[0]=1;return 0
 if q>=40 or g+p>=400:return 0
 if d<=0:
  v=V(B,W,K,z)
  if v==0:return -99999+p
  if v==1:
   e=F(B,W,K);return e if z==0 else -e
 M=G(B,W,K,z)
 if not M:return -99999+p
 c=M[0]>>11!=0
 h=B|W<<32|K<<64|z<<96|q<<97
 e=Q.get(h);t=-1
 if e and e[0]>=d:
  s=e[2]+p*((e[2]<-99800)-(e[2]>99800))
  if e[1]==1:return s
  if e[1]==2 and s>=b:return s
  if e[1]==3 and s<=a:return s
  t=e[3]
 M.sort(key=lambda m:(m!=t,-((m>>11).bit_count()) if c else 0,-(L[p*2]==m)-(L[p*2+1]==m),-H[z*1024+(m&1023)]))
 a0=a;w=-100001;y=M[0]
 for m in M:
  nb,nw,nk=D(B,W,K,z,m)
  s=-R(nb,nw,nk,1-z,d-1,-b,-a,p+1,0 if m>>11 else q+1,g)
  if X[0]:return 0
  if s>w:w=s;y=m
  if s>a:a=s
  if a>=b:
   if not m>>11 and not m>>10&1:
    if L[p*2]!=m:L[p*2+1]=L[p*2];L[p*2]=m
    H[z*1024+(m&1023)]+=d*d+1
   break
 f=3 if w<=a0 else 2 if w>=b else 1
 w+=p*((w<-99800)-(w>99800))
 Q[h]=(d,f,w,y)
 return w
def C(x):
 q=[(int(x[i+1])-1)*4+(ord(x[i])-97)//2 for i in range(0,len(x),2)];c=0
 for i in range(len(q)-1):
  a=q[i];z=q[i+1]
  if abs(z//4-a//4)==2:c|=1<<((a+z)//2+(a>>2&1))
 return q[0]|q[-1]<<5|c<<11
def T(p,lg,g):
 if len(lg)==1:return lg[0]
 t,z,q=p.split();B=W=K=0
 for i,v in enumerate(t):
  if v=='b':B|=1<<i
  elif v=='B':B|=1<<i;K|=1<<i
  elif v=='w':W|=1<<i
  elif v=='W':W|=1<<i;K|=1<<i
 z=0 if z=='b' else 1;q=int(q)
 M=[[C(x),0] for x in lg]
 if len(Q)>3e5:Q.clear()
 N[0]=0;w=M[0][0]
 for d in range(1,65):
  O[0]=1 if d==1 else 0;X[0]=0;a=-100001
  for r in M:
   nb,nw,nk=D(B,W,K,z,r[0])
   r[1]=-R(nb,nw,nk,1-z,d-1,-100001,-a,1,0 if r[0]>>11 else q+1,g)
   if X[0]:break
   if r[1]>a:a=r[1]
  if X[0]:break
  M.sort(key=lambda r:-r[1]);w=M[0][0]
  if M[0][1]>=99800:break
 for x in lg:
  if C(x)==w:return x
 return lg[0]
while 1:
 g=P("/game",{})
 if not g or g["status"]=="done":break
 while g["status"]=="your_move":
  m=T(g["position"],g["legal_moves"],g["plies"])
  h=P("/move",{"game":g["game"],"move":m})or P("/move",{"game":g["game"],"move":g["legal_moves"][0]})
  if not h:break
  g=h
