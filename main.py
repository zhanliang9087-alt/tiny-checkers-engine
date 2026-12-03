import json,os
from urllib.request import*
U=os.environ["MAKEFUN_ENV_URL"]
def W(p,b):
 try:return json.load(urlopen(U+p,json.dumps(b).encode()))
 except Exception:return{"status":"err"}
S=[]
for s in range(32):
 r=s>>2;S.append(tuple(s+o if 0<=s+o<32 and(s+o>>2)-r in(1,-1)else -1 for o in((4,3,-4,-5)if r%2==0 else(5,4,-3,-4))))
M=tuple(3*(s>>2)+4-6*((s&3)%3==0)+6*(s<4)for s in range(32))
V=tuple(4*((s&3)%3>0)+3*(2<s>>2<5)for s in range(32))
class X(Exception):pass
N=0;B=10000;T={};H=[0]*1024;L=[]
def E(b):
 s=0
 for j in range(4):
  x=b[j]
  while x:
   q=(x&-x).bit_length()-1;x&=x-1
   s+=100+M[q]if j==0 else 180+V[q]if j==1 else-100-M[31-q]if j==2 else-180-V[31-q]
 return s+(s*(24-(b[0]|b[1]|b[2]|b[3]).bit_count())>>7)
def G(b,s):
 if s==0:me=b[0]|b[1];op=b[2]|b[3];kb=b[1]
 else:me=b[2]|b[3];op=b[0]|b[1];kb=b[3]
 oc=me|op;C=[];Q=[];x=me
 while x:
  q=(x&-x).bit_length()-1;x&=x-1;k=kb>>q&1;Dd=range(4)if k else range(2*s,2*s+2);st=[(q,0)]
  while st:
   u,t=st.pop();a=0
   for d in Dd:
    n=S[u][d]
    if n>=0 and op>>n&1 and not t>>n&1:
     v=S[n][d]
     if v>=0 and(not(oc&~t)>>v&1 or v==q):
      y=t|(1<<n);a=1
      if not k and(v>27 if s==0 else v<4):C.append(q|(v<<5)|(y<<10))
      else:st.append((v,y))
   if not a and t:C.append(q|(u<<5)|(t<<10))
  for d in Dd:
   v=S[q][d]
   if v>=0 and not oc>>v&1:Q.append(q|(v<<5))
 return C or Q
def D(b,s,m):
 b=list(b);f=m&31;t=m>>5&31;g=m>>10;o=s*2;p=(1-s)*2
 if b[o]>>f&1:
  b[o]^=1<<f
  if t>27 if s==0 else t<4:b[o+1]|=1<<t
  else:b[o]|=1<<t
 else:b[o+1]^=1<<f;b[o+1]|=1<<t
 b[p]&=~g;b[p+1]&=~g
 return tuple(b)
def R(b,s,d,a,be,pl,q):
 global N;N+=1
 if N>B:raise X
 if q>39:return 0
 mv=G(b,s)
 if not mv:return -99999+pl
 if d<=0:
  st=E(b);st=st+4 if s==0 else 4-st
  if st>=be:return st
  if st>a:a=st
  if not mv[0]>>10:return a
  for m in mv:
   v=-R(D(b,s,m),1-s,-1,-be,-a,pl+1,0)
   if v>a:a=v
   if a>=be:break
  return a
 k=b[0]|b[1]<<32|b[2]<<64|b[3]<<96|s<<128
 e=T.get(k);tm=e[3]if e else 0
 if e and e[0]>=d and(e[1]==0 or e[1]==1 and e[2]>=be or e[1]==2 and e[2]<=a):return e[2]
 a0=a;mv.sort(key=lambda m:(m==tm,(m>>10).bit_count(),m in L[pl],H[m&1023]),reverse=True)
 bt=-999999;bs=0
 for i,m in enumerate(mv):
  nb=D(b,s,m);q2=0 if m>>10 else q+1
  if i:v=-R(nb,1-s,d-1,-a-1,-a,pl+1,q2)
  else:v=-R(nb,1-s,d-1,-be,-a,pl+1,q2)
  if i and v>a and v<be:v=-R(nb,1-s,d-1,-be,-a,pl+1,q2)
  if v>bt:bt=v;bs=m
  if bt>a:a=bt
  if a>=be:
   if not m>>10:H[m&1023]+=d*d;L[pl][1]=L[pl][0];L[pl][0]=m
   break
 if len(T)>2e5:T.clear()
 T[k]=(d,2 if bt<=a0 else 1 if bt>=be else 0,bt,bs)
 return bt
def A(b,s,q):
 global N,L
 mv=G(b,s)
 if len(mv)==1:return mv[0]
 mv.sort(key=lambda m:-(m>>10).bit_count())
 L=[[0,0]for _ in range(64)];bm=mv[0]
 for d in range(1,13):
  N=0
  try:
   a=-999999;cv=-999999;cur=mv[0]
   for m in mv:
    v=-R(D(b,s,m),1-s,d-1,-999999,-a,1,0 if m>>10 else q+1)
    if v>cv:cv=v;cur=m
    if v>a:a=v
   bm=cur;mv.remove(cur);mv.insert(0,cur)
  except X:break
 return bm
def Y(b,s,m):
 f=m&31;t=m>>5&31;c=m>>10
 if not c:return[f,t]
 o=b[0]|b[1]|b[2]|b[3];k=(b[1]if s==0 else b[3])>>f&1;Dd=range(4)if k else range(2*s,2*s+2);st=[(f,0,[f])]
 while st:
  u,g,p=st.pop()
  if u==t and g==c:return p
  if g==c:continue
  for d in Dd:
   n=S[u][d]
   if n>=0 and c>>n&1 and not g>>n&1:
    v=S[n][d]
    if v>=0 and(not(o&~g)>>v&1 or v==f):
     y=g|(1<<n)
     if not k and(v>27 if s==0 else v<4):
      if v==t and y==c:return p+[v]
     else:st.append((v,y,p+[v]))
 return[f,t]
def F(q):return"abcdefgh"[2*(q&3)+(q>>2&1)]+str((q>>2)+1)
def Z(p):
 t=p.split();b=[0]*4
 for i,ch in enumerate(t[0]):
  if ch!='.':b["bBwW".index(ch)]|=1<<i
 return b,0 if t[1]=='b' else 1,int(t[2])
if __name__=="__main__":
 while True:
  g=W("/game",{})
  if g["status"]=="done":break
  T.clear();H=[0]*1024
  while g["status"]=="your_move":
   try:
    b,s,q=Z(g["position"]);m=A(b,s,q);v="".join(F(x)for x in Y(b,s,m))
   except Exception:v=g["legal_moves"][0]
   h=W("/move",{"game":g["game"],"move":v})
   if h["status"]=="err":h=W("/move",{"game":g["game"],"move":g["legal_moves"][0]})
   g=h
