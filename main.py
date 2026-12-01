import os,json
from urllib.request import Request,urlopen
U=os.environ['MAKEFUN_ENV_URL']
def P(p,d):
 q=Request(U+p,json.dumps(d).encode(),{'Content-Type':'application/json'})
 with urlopen(q)as r:return json.load(r)
W=[chr(97+(i%4)*2+(i//4&1))+str(i//4+1)for i in range(32)]
def q(r,c):return r*4+(c-(r&1))//2 if 0<=r<8 and 0<=c<8 and(r+c)&1==0 else-1
A,B,C,D=[],[],[],[]
for i in range(32):
 r,c=i//4,(i%4)*2+(i//4&1);a=[];b=[];e=[];f=[]
 for g,h in((1,-1),(1,1),(-1,-1),(-1,1)):
  j=q(r+g,c+h);k=q(r+2*g,c+2*h)
  if g>0:
   if j>=0:a.append(j)
   if j>=0 and k>=0:e.append((k,j))
  else:
   if j>=0:b.append(j)
   if j>=0 and k>=0:f.append((k,j))
 A.append(a);B.append(b);C.append(e);D.append(f)
M=[];O=[];T=[[0]*32 for _ in range(5)]
for i in range(32):
 r=i//4;c=(i%4)*2+(r&1);v=(0,2,5,9,14,20,28,0)[r]
 if 3<=r<=4 and 2<=c<=5:v+=4
 if r==0:v+=6
 M.append(v);O.append(4 if 3<=r<=4 else 0)
for i in range(32):
 T[1][i]=100+M[i];T[2][i]=300+O[i];T[3][i]=-100-M[31-i];T[4][i]=-300-O[31-i]
def E(b,s):
 t=0
 for i,p in enumerate(b):t+=T[p][i]
 return t if s==0 else-t
def F(b,s,i,p):
 r=[]
 d=(C[i]+D[i])if p in(2,4)else(C[i]if s==0 else D[i])
 for j,m in d:
  x=b[m]
  if x and((x>2)if s==0 else(x<3))and b[j]==0:
   b[i]=0;b[j]=p;b[m]=0;v=100 if x in(1,3)else 300
   if(p==1 and j>=28)or(p==3 and j<4):r.append(((i,j),(m,),v))
   else:
    z=F(b,s,j,p)
    if z:
     for a,t,w in z:r.append(((i,)+a,(m,)+t,v+w))
    else:r.append(((i,j),(m,),v))
   b[i]=p;b[j]=0;b[m]=x
 return r
def G(b,s):
 c=[];m=[]
 for i,p in enumerate(b):
  if p and((s==0 and p<3)or(s==1 and p>2)):
   c+=F(b,s,i,p)
   d=(A[i]+B[i])if p in(2,4)else(A[i]if s==0 else B[i])
   for j in d:
    if b[j]==0:m.append(((i,j),(),0))
 return c if c else m
def Y(b,v):
 a,t=v[0],v[1];p=b[a[0]];n=b[:];n[a[0]]=0
 for k in t:n[k]=0
 if p==1 and a[-1]>=28:p=2
 if p==3 and a[-1]<4:p=4
 n[a[-1]]=p
 return n
I=10**6;Z={};L=[0]*40;n=0;V=40000
class X(Exception):pass
def Q(b,s,a,e,h):
 global n
 n+=1
 if n>V:raise X
 t=E(b,s)
 if t>=e:return e
 if t>a:a=t
 if h>12:return a
 c=[]
 for i,p in enumerate(b):
  if p and((s==0 and p<3)or(s==1 and p>2)):c+=F(b,s,i,p)
 c.sort(key=lambda v:-v[2])
 for v in c:
  z=-Q(Y(b,v),1-s,-e,-a,h+1)
  if z>a:a=z
  if a>=e:break
 return a
def S(b,s,d,a,e,h):
 global n
 n+=1
 if n>V:raise X
 if d<=0:return Q(b,s,a,e,h)
 k=(bytes(b),s);y=Z.get(k);t=None
 if y and y[0]>=d:
  z,f,t=y[1],y[2],y[3]
  if f==0:return z
  if f==1 and z>=e:return z
  if f==2 and z<=a:return z
 m=G(b,s)
 if not m:return-I+h
 m.sort(key=lambda v:-v[2])
 if t is not None and t in m:m.remove(t);m.insert(0,t)
 g=L[h]if h<40 else 0
 if g and g in m:m.remove(g);m.insert(0,g)
 w=-I;u=None;f=2
 for v in m:
  z=-S(Y(b,v),1-s,d-1,-e,-a,h+1)
  if z>w:w=z;u=v
  if w>a:a=w;f=0
  if a>=e:
   f=1
   if not v[1]and h<40:L[h]=v
   break
 Z[k]=(d,w,f,u)
 return w
def H(b,s):
 global n
 m=G(b,s)
 if not m:return None
 if len(m)==1:return m[0]
 p=sum(1 for e in b if e)
 x=9 if p>=20 else(10 if p>=13 else 14)
 m.sort(key=lambda v:-v[2]);w=m[0]
 if len(Z)>150000:Z.clear()
 for d in range(1,x+1):
  n=0
  try:
   o=-I;u=None
   for v in m:
    z=-S(Y(b,v),1-s,d-1,-I,I,1)
    if z>o:o=z;u=v
   if u is not None:w=u;m.remove(u);m.insert(0,u)
   if n>20000:break
  except X:break
 return w
def main():
 while 1:
  g=P('/game',{})
  if g.get('status')=='done':return
  while g.get('status')=='your_move':
   z=g['position'].split();b=[".bBwW".index(c)for c in z[0]];s=0 if z[1]=='b'else 1;l=sorted(g.get('legal_moves')or[])
   try:
    v=H(b,s);m=''.join(W[i]for i in v[0])if v else None
   except Exception:m=None
   if not m or(l and m not in l):m=l[0]if l else None
   if m is None:return
   try:g=P('/move',{'game':g['game'],'move':m})
   except Exception:g=P('/game',{})
main()
