import json,urllib.request as q
from os import environ
U=environ["MAKEFUN_ENV_URL"]
def post(p,b):
 r=q.Request(U+p,data=json.dumps(b).encode())
 with q.urlopen(r) as x:return json.load(x)
ST=[];JP=[];PM=[];PK=[];SQ={}
for s in range(32):
 r=s>>2;f=((s&3)<<1)|(r&1)
 for dr,df in((1,-1),(1,1),(-1,-1),(-1,1)):
  a,b=r+dr,f+df;c,d=a+dr,b+df
  ST.append(a*4+(b>>1)if 0<=a<8 and 0<=b<8 else -1)
  JP.append(c*4+(d>>1)if 0<=c<8 and 0<=d<8 else -1)
 v=[0,0,2,4,7,11,16,20][r]
 if 2<=r<=5 and 2<=f<=5:v+=3
 if f<1 or f>6:v-=1
 if r==0:v+=8 if f in(2,6)else 4 if f==4 else 0
 PM.append(v);PK.append(3*(min(f,7-f)+min(r,7-r))-6)
 SQ[chr(97+f)+str(r+1)]=s
def jmp(st,sq,kg,d0,d1,occ,th,tk,cr,out):
 any=0
 for d in range(d0,d1+1):
  ln=JP[sq*4+d]
  if ln<0 or occ>>ln&1:continue
  md=ST[sq*4+d]
  if not th>>md&1:continue
  any=1;t=tk|1<<md
  if not kg and cr>>ln&1:out.append((st,ln,t,1))
  else:jmp(st,ln,kg,d0,d1,occ&~(1<<md),th&~(1<<md),t,cr,out)
 if not any and tk:out.append((st,sq,tk,0))
def gen(B,W,K,sd):
 us,th=(B,W)if sd==0 else(W,B);cr=0xF0000000 if sd==0 else 15;caps=[];steps=[];m=us
 while m:
  l=m&-m;s=l.bit_length()-1;m^=l;kg=1 if K>>s&1 else 0
  d0=0 if kg or sd==0 else 2;d1=3 if kg or sd==1 else 1
  jmp(s,s,kg,d0,d1,(us|th)&~l,th,0,cr,caps)
  for d in range(d0,d1+1):
   t=ST[s*4+d]
   if t>=0 and not(us|th)>>t&1:steps.append((s,t,0,1 if not kg and cr>>t&1 else 0))
 return caps or steps
def mk(S,mv):
 fr,to,cp,cr=mv;u=(S[0],S[1],S[2],S[4]);mb=(1<<fr)|(1<<to)
 if S[3]==0:S[0]^=mb;S[1]&=~cp
 else:S[1]^=mb;S[0]&=~cp
 K=S[2]&~cp
 if K>>fr&1:K^=mb
 elif cr:K|=1<<to
 S[2]=K;S[4]=0 if cp else S[4]+1;S[3]^=1
 return u
def un(S,mv,u):
 S[0],S[1],S[2],S[4]=u;S[3]^=1
def cv(S,cp):
 v=0
 while cp:
  l=cp&-cp;cp^=l;v+=150 if S[2]>>(l.bit_length()-1)&1 else 100
 return v
def ev(S):
 m=0;p=0
 for x,sg in((S[0],1),(S[1],-1)):
  while x:
   l=x&-x;s=l.bit_length()-1;x^=l;i=s if sg>0 else 31-s
   if S[2]>>s&1:m+=sg*150;p+=sg*PK[i]
   else:m+=sg*100;p+=sg*PM[i]
 sc=m+p+int(m*(24-S[0].bit_count()-S[1].bit_count())/96)
 return sc if S[3]==0 else -sc
TT={};ND=[0];CAPN=4000
class TO(Exception):pass
def scf(S,mv,tm):
 if mv==tm:return 1<<30
 if mv[2]:return 10000+cv(S,mv[2])
 s,t,_,_=mv
 return PK[t]if S[2]>>s&1 else PM[t if S[3]==0 else 31-t]
def srch(S,d,a,b,ply,gp):
 if S[4]>=40:return 0
 ms=gen(S[0],S[1],S[2],S[3])
 if not ms:return -100000+ply
 if gp>=400:return 0
 cp=ms[0][2]!=0
 if d<=0 and not cp:return ev(S)
 ND[0]+=1
 if ND[0]>CAPN:raise TO
 key=(S[0],S[1],S[2],S[3],S[4]);e=TT.get(key);tm=None;a0=a
 if e:
  tm=e[3]
  if e[0]>=d:
   v=e[1]
   if e[2]==0:return v
   if e[2]==1:a=max(a,v)
   else:b=min(b,v)
   if a>=b:return v
 ms.sort(key=lambda z:scf(S,z,tm),reverse=True)
 best=-200000;bm=None
 for mv in ms:
  u=mk(S,mv);v=-srch(S,d-1,-b,-a,ply+1,gp+1);un(S,mv,u)
  if v>best:best,bm=v,mv
  if v>a:a=v
  if a>=b:break
 fl=2 if best<=a0 else 1 if best>=b else 0
 TT[key]=(d,best,fl,bm)
 return best
def choose(S,gp):
 if len(TT)>500000:TT.clear()
 ms=gen(S[0],S[1],S[2],S[3])
 if len(ms)==1:return ms[0]
 best=ms[0];d=1
 while d<60:
  ND[0]=0;a=-200000;bv=-200000;bm=None
  try:
   for mv in sorted(ms,key=lambda z:scf(S,z,best),reverse=True):
    u=mk(S,mv);v=-srch(S,d-1,-200000,-a,1,gp+1);un(S,mv,u)
    if v>bv:bv,bm=v,mv
    if v>a:a=v
  except TO:break
  best=bm
  if bv>90000:break
  d+=1
 return best
def totext(mv,legal):
 fr,to,cp=mv[0],mv[1],mv[2];fb=legal[0]
 for t in legal:
  sq=[SQ[t[i:i+2]]for i in range(0,len(t),2)]
  if sq[0]!=fr or sq[-1]!=to:continue
  fb=t;cm=0
  for x,y in zip(sq,sq[1:]):
   if abs((x>>2)-(y>>2))==2:cm|=1<<[ST[x*4+d]for d in range(4)if JP[x*4+d]==y][0]
  if cm==cp:return t
 return fb
def main():
 while True:
  g=post("/game",{})
  if g["status"]=="done":break
  while g["status"]=="your_move":
   f=g["position"].split();B=W=K=0
   for s,ch in enumerate(f[0]):
    if ch==".":continue
    if ch in"bB":B|=1<<s
    else:W|=1<<s
    if ch.isupper():K|=1<<s
   S=[B,W,K,0 if f[1]=="b" else 1,int(f[2])]
   g=post("/move",{"game":g["game"],"move":totext(choose(S,g["plies"]),g["legal_moves"])})
main()
