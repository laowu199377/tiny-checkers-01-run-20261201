import json,os,urllib.request as u
U=os.environ["MAKEFUN_ENV_URL"]
M=100000
D=(1,1,-1,-1);F=(-1,1,-1,1);S=[-1]*128;J=[-1]*128;G=[]
for q in range(32):
 r=q//4;f=(q&3)*2+(r&1);G.append(3*(min(f,7-f)+min(r,7-r))-6)
 for d in range(4):
  a=r+D[d];b=f+F[d]
  if 0<=a<8 and 0<=b<8:S[q*4+d]=a*4+(b>>1)
  a+=D[d];b+=F[d]
  if 0<=a<8 and 0<=b<8:J[q*4+d]=a*4+(b>>1)
C=(15<<28,15);B=[1<<i for i in range(32)]
A=["abcdefgh"[(q&3)*2+((q//4)&1)]+str(q//4+1) for q in range(32)]
P=[-1,8,4,8,0,0,0,-1,1,5,5,2,4,7,7,3,6,10,10,7,11,14,14,10,15,16,16,16,0,0,0,-1]
def V(b,w,k,s):
 t=0;p=0;m=b
 while m:
  q=(m&-m).bit_length()-1;m&=m-1
  if k&B[q]:t+=130;p+=G[q]
  else:t+=100;p+=P[q]
 m=w
 while m:
  q=(m&-m).bit_length()-1;m&=m-1
  if k&B[q]:t-=130;p-=G[31-q]
  else:t-=100;p-=P[31-q]
 n=(b|w).bit_count();x=t+p+t*(24-n)//96
 return x if s==0 else -x
def j(q,a,n,K,f,l,o,t,T,c,O):
 y=0
 for d in range(f,l+1):
  e=J[q*4+d]
  if e<0 or o&B[e]:continue
  h=S[q*4+d]
  if not t&B[h]:continue
  y=1;v=T|B[h];w=a|e<<5*n
  if not K and c&B[e]:O.append(w|(n+1)<<65|v<<69|1<<101)
  else:j(e,w,n+1,K,f,l,o&~B[h],t&~B[h],v,c,O)
 if not y and T:O.append(a|n<<65|T<<69)
def g(b,w,k,s):
 u=b if s==0 else w;t=w if s==0 else b;o=b|w;c=C[s];f=0 if s==0 else 2;X=[];p=u
 while p:
  q=(p&-p).bit_length()-1;p&=p-1;K=bool(k&B[q])
  j(q,q,1,K,0 if K else f,3 if K else f+1,o&~B[q],t,0,c,X)
 if X:return X
 O=[];p=u
 while p:
  q=(p&-p).bit_length()-1;p&=p-1;K=bool(k&B[q])
  for d in (range(4) if K else range(f,f+2)):
   e=S[q*4+d]
   if e>=0 and not o&B[e]:O.append(q|e<<5|2<<65|(1<<101 if not K and c&B[e] else 0))
 return O
def E(m):return (m>>(5*((m>>65&15)-1)))&31
def y(b,w,k,s,m):
 f=m&31;e=E(m);v=(m>>69)&0xFFFFFFFF
 if s==0:b=b^B[f]|B[e];w&=~v
 else:w=w^B[f]|B[e];b&=~v
 if k&B[f]:k=(k^B[f]^B[e])&~v
 else:
  k&=~v
  if m>>101:k|=B[e]
 return b,w,k
T={};L=[[0,0] for _ in range(128)];H=[0]*2048;N=[0,0];Z=12000
def o(m,k,t,p,s):
 w=L[p];x=[]
 for v in m:
  c=(v>>69)&0xFFFFFFFF
  if t is not None and v==t:x.append(1<<30)
  elif c:x.append((1<<29)+c.bit_count()*8+(c&k).bit_count()*4+(2 if v>>101 else 0))
  elif v>>101:x.append(1<<28)
  elif v==w[0]:x.append((1<<27)+1)
  elif v==w[1]:x.append(1<<27)
  else:x.append(H[s*1024+(v&31|E(v)<<5)])
 return [v for _,v in sorted(zip(x,m),reverse=True)]
def n(b,w,k,s,d,a,e,p,q,Y):
 N[0]+=1
 if N[0]>=Z:N[1]=1;return 0
 if q>=40:return 0
 m=g(b,w,k,s)
 if not m:return p-M
 if Y>=400:return 0
 if d<=0 and not m[0]>>69:return V(b,w,k,s)
 K=(b,w,k,s,q);v=None
 if (t:=T.get(K)) is not None and t[1]>=d:
  x=t[0];x=x-p if x>M-200 else x+p if x<-M+200 else x
  if t[2]==1 or(t[2]==2 and x>=e)or(t[2]==3 and x<=a):return x
  v=t[3]
 m=o(m,k,v,p,s);B0=-M-1;W=m[0];a0=a
 for mv in m:
  b2,w2,k2=y(b,w,k,s,mv);z=-n(b2,w2,k2,s^1,d-1,-e,-a,p+1,0 if mv>>69 else q+1,Y+1)
  if N[1]:return 0
  if z>B0:B0=z;W=mv
  if z>a:a=z
  if a>=e:
   if not mv>>69 and not mv>>101:
    u=L[p]
    if u[0]!=mv:u[1]=u[0];u[0]=mv
    H[s*1024+(mv&31|E(mv)<<5)]+=d*d+1
   break
 if len(T)>300000:T.clear()
 f=3 if B0<=a0 else 2 if B0>=e else 1
 x=B0+p if B0>M-200 else B0-p if B0<-M+200 else B0
 T[K]=(x,d,f,W)
 return B0
def c(b,w,k,s,q,Y):
 m=g(b,w,k,s)
 if len(m)==1:return m[0]
 R=[[v,0] for v in m];B0=R[0][0];N[0]=N[1]=0
 for d in range(1,65):
  a=-M-1
  for x in R:
   v=x[0];b2,w2,k2=y(b,w,k,s,v);x[1]=-n(b2,w2,k2,s^1,d-1,-M-1,-a,1,0 if v>>69 else q+1,Y+1)
   if N[1]:break
   if x[1]>a:a=x[1]
  if N[1]:break
  R.sort(key=lambda x:-x[1]);B0=R[0][0]
  if R[0][1]>=M-200:break
 return B0
def p(t,y):
 r=u.Request(U+t,data=json.dumps(y).encode())
 with u.urlopen(r) as s:return json.load(s)
def d(z):
 v=z.split();b=w=k=0
 for i,ch in enumerate(v[0]):
  r=i//4;f=(i%4)*2+(i//4)%2;q=r*4+(f>>1);x="bBwW".find(ch)
  if x>=0:
   if x<2:b|=B[q]
   else:w|=B[q]
   if x%2:k|=B[q]
 return b,w,k,0 if v[1]=="b" else 1,int(v[2])
# driver
if __name__=="__main__":
 while 1:
  Q=p("/game",{})
  if Q["status"]=="done":break
  while Q["status"]=="your_move":
   b,w,k,s,q=d(Q["position"]);m=c(b,w,k,s,q,Q["plies"])
   Q=p("/move",{"game":Q["game"],"move":"".join(A[(m>>(5*i))&31] for i in range(m>>65&15))})
