import os,json,urllib.request as u
R=range(32)
RK=[s>>2 for s in R]
FL=[(s&3)*2+(RK[s]&1) for s in R]
ST=[-1]*128
JP=[-1]*128
DS=((0,1),(2,3),(0,1,2,3))
M=10**9
RB=[0,0,2,4,7,11,16,20]
MN=[0]*32
KG=[0]*32
SQ={}
for s in R:
 r=RK[s];f=FL[s];v=RB[r]
 SQ[chr(97+f)+str(r+1)]=s
 if 2<=r<=5 and 2<=f<=5:v+=3
 if f in(0,7):v-=1
 if r==0:v+=8 if f in(2,6) else 4*(f==4)
 MN[s]=v
 KG[s]=3*(min(f,7-f)+min(r,7-r))-6
 for d in R[:4]:
  a=1 if d<2 else -1;b=-1 if d%2==0 else 1
  if 0<=r+a<8 and 0<=f+b<8:
   ST[s*4+d]=(r+a)*4+(f+b)//2
   if 0<=r+2*a<8 and 0<=f+2*b<8:JP[s*4+d]=(r+2*a)*4+(f+2*b)//2
TT={}
ND=[0]
GP=[0]
class BO(Exception):pass
def nd():
 ND[0]+=1
 if ND[0]>8000:raise BO
def cv(m,K):
 c=0;x=m[2]
 while x:
  y=x&-x;i=y.bit_length()-1;x^=y;c+=150 if K>>i&1 else 100
 return c
def cs(A,B,K,q,g,c,o,sd,z):
 n=0
 for d in DS[2 if g else sd]:
  m=ST[q*4+d];l=JP[q*4+d]
  if m<0 or l<0:continue
  if not(B>>m&1)or(A|B)>>l&1:continue
  n=1
  a=A&~(1<<q)|1<<l;b=B&~(1<<m);k=K&~(1<<m)
  if g:k&=~(1<<q);k|=1<<l
  w=c|(1<<m)
  if not g and RK[l]==7-7*sd:z.append((o,l,w,1))
  else:cs(a,b,k,l,g,w,o,sd,z)
 if not n and c:z.append((o,q,c,0))
def gen(B,W,K,sd):
 e=B if sd==0 else W
 p=[];q=[]
 for s in R:
  if not e>>s&1:continue
  g=K>>s&1
  cs(e,W if sd==0 else B,K,s,g,0,s,sd,p)
  for d in DS[2 if g else sd]:
   t=ST[s*4+d]
   if t>=0 and not(B|W)>>t&1:q.append((s,t,0,1 if not g and RK[t]==7-7*sd else 0))
 return p or q
def G(S):return gen(S[0],S[1],S[2],S[3])
def mk(S,m):
 v=tuple(S);f,t,c,r=m;o=S[3]
 S[o]^=(1<<f)|(1<<t);S[1-o]&=~c;S[2]&=~c
 if S[2]>>f&1:S[2]^=(1<<f)|(1<<t)
 elif r:S[2]|=1<<t
 S[4]=0 if c else S[4]+1
 S[3]^=1
 return v
def un(S,m,v):S[:]=v
def ev(B,W,K,sd):
 s=0;n=0
 for x,g in((B,1),(W,-1)):
  while x:
   y=x&-x;i=y.bit_length()-1;x^=y;n+=1;j=i if g>0 else 31-i
   s+=g*(150+KG[j] if K>>i&1 else 100+MN[j])
 s+=s*(24-n)//96
 return s if sd==0 else -s
def ok(v,b,S):
 return sorted(v,key=lambda m:M-1 if m==b else 10000+cv(m,S[2]) if m[2] else 500+(KG[m[1]] if S[2]>>m[0]&1 else MN[m[1]] if S[3]==0 else MN[31-m[1]]),reverse=True)
def qs(S,a,b,p):
 if S[4]>=40 or p+GP[0]>=400:return 0
 nd()
 v=G(S)
 if not v:return -100000+p
 e=ev(S[0],S[1],S[2],S[3])
 if e>=b:return e
 a=max(a,e)
 c=[m for m in v if m[2]or m[3]]
 if not c:return a
 for m in sorted(c,key=lambda m:-cv(m,S[2])):
  w=mk(S,m);x=-qs(S,-b,-a,p+1);un(S,m,w)
  if x>=b:return x
  if x>a:a=x
 return a
def sr(S,d,a,b,p):
 if S[4]>=40 or p+GP[0]>=400:return 0
 nd()
 if d<=0:return qs(S,a,b,p)
 k=(S[0],S[1],S[2],S[3],S[4])
 e=TT.get(k);g=None
 A=a;D=b
 if e:
  g=e[3]
  if e[0]>=d:
   if e[2]==0:return e[1]
   if e[2]==1:a=max(a,e[1])
   else:b=min(b,e[1])
   if a>=b:return e[1]
 v=G(S)
 if not v:return -100000+p
 z=-M;y=None
 for m in ok(v,g,S):
  w=mk(S,m);x=-sr(S,d-1,-b,-a,p+1);un(S,m,w)
  if x>z:z=x;y=m
  if z>a:a=z
  if a>=b:break
 TT[k]=(d,z,2 if z<=A else 1 if z>=D else 0,y)
 return z
def choose(S,pl):
 GP[0]=pl
 if len(TT)>500000:TT.clear()
 v=tuple(S)
 try:
  m=G(S)
  if not m:return None
  if len(m)==1:return m[0]
  b=m[0]
  for d in range(1,61):
   ND[0]=0
   try:
    a=-M;y=None
    for n in ok(m,b,S):
     w=mk(S,n);x=-sr(S,d-1,-M,-a,1);un(S,n,w)
     if x>a:a=x;y=n
    b=y
    if a>90000:break
   except BO:break
  return b
 finally:S[:]=v
def main():
 U=os.environ["MAKEFUN_ENV_URL"]
 def P(p,b):
  r=u.Request(U+p,data=json.dumps(b).encode())
  return json.load(u.urlopen(r))
 g=P("/game",{});gp=0;i=None
 while g["status"]!="done":
  if g["status"]!="your_move":g=P("/game",{});continue
  if g["game"]!=i:i=g["game"];gp=0
  f=g["position"].split();B=W=K=0
  for s,h in enumerate(f[0]):
   if h==".":continue
   if h in"bB":B|=1<<s
   else:W|=1<<s
   if h.isupper():K|=1<<s
  S=[B,W,K,0 if f[1]=="b" else 1,int(f[2])]
  m=choose(S,gp);t=None
  if m:
   for x in g["legal_moves"]:
    q=[SQ[x[j:j+2]]for j in R[::2]if j<len(x)];c=0
    for a,y in zip(q,q[1:]):
     if abs(RK[a]-RK[y])==2:
      for d in R[:4]:
       if JP[a*4+d]==y:c|=1<<ST[a*4+d]
    if(q[0],q[-1],c)==m[:3]:t=x;break
  g=P("/move",{"game":g["game"],"move":t or g["legal_moves"][0]})
  gp+=2
main()
