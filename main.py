import os,json,urllib.request as q
NM=[];ST=[];JP=[];VM=[];VW=[];VK=[]
I=lambda f,r:r*4+(f-(r&1))//2
for i in range(32):
 r=i//4;f=2*(i%4)+(r&1);NM.append(chr(97+f)+str(r+1))
 c=4*(2<f<5)
 VM.append(100+r*7+c+5*(r==0));VW.append(100+(7-r)*7+c+5*(r==7));VK.append(300+2*(2<f<5))
 s=[];j=[]
 for d in range(4):
  df=-1+d%2*2;dr=-1+d//2*2
  af=f+df;ar=r+dr;lf=f+2*df;lr=r+2*dr
  if 0<=af<8 and 0<=ar<8:
   ai=I(af,ar);s.append((d,ai))
   if 0<=lf<8 and 0<=lr<8:j.append((ai,I(lf,lr)))
 ST.append(s);JP.append(j)
BUD=24000;TT={};KL=[[0,0]for _ in range(512)];ND=[0]
def cap(B,s,p,k,fr,ld,cp,out):
 om=2*s;ok=om+1;em=2-2*s;oc=B[0]|B[1]|B[2]|B[3];an=False
 for a,l in JP[p]:
  if((B[em]>>a)&1 or(B[em+1]>>a)&1)and not(oc>>l)&1:
   C=B[:];C[em+1-((C[em]>>a)&1)]&=~(1<<a)
   if k:C[ok]&=~(1<<p);C[ok]|=1<<l
   else:
    C[om]&=~(1<<p)
    if l//4==7-7*s:
     C[ok]|=1<<l;out.append((fr,ld+(l,),cp+(a,)));an=True;continue
    C[om]|=1<<l
   cap(C,s,l,k,fr,ld+(l,),cp+(a,),out);an=True
 if not an and ld:out.append((fr,ld,cp))
def cp(B,s):
 om=2*s;out=[]
 for kg,bb in enumerate((B[om],B[om+1])):
  x=bb
  while x:
   b=x&-x;p=b.bit_length()-1;x^=b;cap(B,s,p,kg,p,(),(),out)
 return out
def qm(B,s,out,lim=99):
 om=2*s;oc=B[0]|B[1]|B[2]|B[3]
 for kg,bb in enumerate((B[om],B[om+1])):
  x=bb
  while x:
   b=x&-x;p=b.bit_length()-1;x^=b
   for d,a in ST[p]:
    if(kg or(s==0 and d>1)or(s==1 and d<2))and not(oc>>a)&1:
     out.append((p,(a,),()))
     if len(out)>=lim:return out
 return out
def ap(B,s,m):
 om=2*s;ok=om+1;em=2-2*s;C=B[:];f=m[0];t=m[1][-1];k=(C[ok]>>f)&1
 C[ok if k else om]&=~(1<<f);C[ok if k or t//4==7-7*s else om]|=1<<t
 for a in m[2]:C[em+1-((C[em]>>a)&1)]&=~(1<<a)
 return C
def ev(B,s):
 S=[0,0];n=0;T=(VM,VK,VW,VK)
 for k in range(4):
  b=B[k]
  while b:
   x=b&-b;i=x.bit_length()-1;b^=x;n+=1;S[k>1]+=T[k][i]
 c=(S[0]-S[1])*(88-n)//64
 return c*(1-2*s)
def sr(B,s,d,al,be,pl):
 ND[0]+=1
 if ND[0]>=BUD:raise EOFError
 key=(B[0],B[1],B[2],B[3],s);e=TT.get(key)
 if e and e[0]>=d and(e[1]==0 or(e[1]==1 and e[2]>=be)or(e[1]==2 and e[2]<=al)):return e[2]
 ttm=e[3]if e and e[0]>=d else None;K=B[3-2*s]
 if d<=0:
  ms=cp(B,s)
  if not ms:
   if not qm(B,s,[],1):return -9999+pl
   return ev(B,s)
  st=ev(B,s)
  if st>=be:return st
  if st>al:al=st
  ms.sort(key=lambda m:-((K>>m[2][0])&1))
  for m in ms:
   v=-sr(ap(B,s,m),1-s,0,-be,-al,pl+1)
   if v>=be:return v
   if v>al:al=v
  return al
 ms=cp(B,s)or qm(B,s,[])
 if not ms:return -9999+pl
 ms.sort(key=lambda m:(m!=ttm,-(sum(1+2*((K>>a)&1)for a in m[2])if m[2] else 0),-((m[0],m[1][-1])in KL[pl])))
 be2=-10**9;bm=ms[0];ao=al
 for i,m in enumerate(ms):
  C=ap(B,s,m)
  if i==0:v=-sr(C,1-s,d-1,-be,-al,pl+1)
  else:
   rd=d-2 if d>2 and i>2 and not m[2] else d-1
   v=-sr(C,1-s,rd,-al-1,-al,pl+1)
   if v>al:v=-sr(C,1-s,d-1,-be,-al,pl+1)
  if v>be2:be2=v;bm=m
  if v>al:al=v
  if al>=be:
   if not m[2]:
    z=(m[0],m[1][-1])
    if KL[pl][0]!=z:KL[pl][1]=KL[pl][0];KL[pl][0]=z
   break
 fl=(be2>=be)+2*(be2<=ao)
 if len(TT)<20000:TT[key]=(d,fl,be2,bm)
 return be2
def think(B,s):
 ND[0]=0
 ms=cp(B,s)or qm(B,s,[])
 if len(ms)==1:return ms[0]
 sc={};best=ms[0];d=1
 while True:
  try:
   ms.sort(key=lambda m:-sc.get(m,0))
   a=-10**9;cur=None
   for i,m in enumerate(ms):
    C=ap(B,s,m)
    if i==0:v=-sr(C,1-s,d-1,-10**9,-a,1)
    else:
     v=-sr(C,1-s,d-1,-a-1,-a,1)
     if v>a:v=-sr(C,1-s,d-1,-10**9,-a,1)
    sc[m]=v
    if v>a:a=v;cur=m
   best=cur;d+=1
  except EOFError:break
 return best
def post(p,b):
 r=q.Request(os.getenv('MAKEFUN_ENV_URL')+p,data=json.dumps(b).encode(),headers={'Content-Type':'application/json'})
 return json.load(q.urlopen(r))
while True:
 g=post('/game',{})
 if g['status']=='done':break
 n=g['game']
 while g['status']=='your_move':
  p=g['position'].split();B=[0,0,0,0]
  for i,ch in enumerate(p[0]):
   if ch!='.':B['bBwW'.index(ch)]|=1<<i
  s=p[1]!='b'
  try:m=think(B,s)
  except:m=None
  if m is None:mv=g['legal_moves'][0]
  else:mv=''.join(NM[x] for x in m[0:1]+m[1])
  try:g=post('/move',{'game':n,'move':mv})
  except:g=post('/move',{'game':n,'move':g['legal_moves'][0]})
