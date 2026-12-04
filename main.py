import json,os,urllib.request as u
U=os.environ["MAKEFUN_ENV_URL"]
N=21000
S=[[(q+d)*4+((f+e)>>1)if 0<=q+d<8 and 0<=f+e<8 else -1 for d,e in((1,-1),(1,1),(-1,-1),(-1,1))]for s in range(32)for q,f in[(s>>2,(s&3)*2+(s>>2&1))]]
J=[[S[S[s][k]][k]if S[s][k]>=0 else -1 for k in range(4)]for s in range(32)]
K=[0]*400;Y=[0]*1024
A=[ord(c)-50 for c in"0:6:222039957;;59??;?CC=CEEE2220"]
B=[ord(c)-50 for c in"*26.2:6.2:>6:B>66>B:6>:2.6:2.62*"]
H=((0,1),(2,3),(0,1,2,3))
class G:
 def ev(s):
  m=v=0
  for b,d in((s.P[0],1),(s.P[1],-1)):
   x=b
   while x:
    y=x&-x;t=y.bit_length()-1;x^=y;z=t if d>0 else t^31
    if s.k>>t&1:m+=170*d;v+=B[z]*d
    else:m+=100*d;v+=A[z]*d
  n=(s.P[0]|s.P[1]).bit_count();m+=int(m*(24-n)/96)
  return (m+v)*(1-2*s.sd)
 def jp(s,a,b,g,d,e,f,h,i,j):
  n=False
  for k in d:
   l=J[b][k]
   if l<0 or e>>l&1:continue
   o=S[b][k]
   if not f>>o&1:continue
   n=True;t=h|(1<<o)
   if not g and l>>2==7-7*s.sd:i.append(a|l<<5|1024);j.append(t)
   else:s.jp(a,l,g,d,e&~(1<<o),f&~(1<<o),t,i,j)
  if not n and h:i.append(a|b<<5);j.append(h)
 def gn(s):
  us=s.P[s.sd];th=s.P[1-s.sd];oc=us|th;mv=[];cp=[];u=us
  while u:
   x=u&-u;q=x.bit_length()-1;u^=x;kg=s.k>>q&1
   s.jp(q,q,kg,H[2 if kg else s.sd],oc&~x,th,0,mv,cp)
  if mv:return mv,cp
  u=us
  while u:
   x=u&-u;q=x.bit_length()-1;u^=x;kg=s.k>>q&1
   for i in H[2 if kg else s.sd]:
    t=S[q][i]
    if t>=0 and not oc>>t&1:mv.append(q|t<<5|(1024 if not kg and t>>2==7-7*s.sd else 0));cp.append(0)
  return mv,cp
 def mk(s,m,c):
  s.sk.append((s.P[:],s.k,s.sd,s.q))
  f=m&31;t=m>>5&31;r=m&1024;u=s.sd;w=s.k>>f&1
  s.P[u]^=1<<f|1<<t
  if c:s.P[1-u]&=~c;s.k&=~c
  if w:s.k^=1<<f|1<<t
  elif r:s.k|=1<<t
  s.q=0 if c else s.q+1;s.sd^=1;s.p+=1
 def um(s):
  s.P,s.k,s.sd,s.q=s.sk.pop();s.p-=1
 def sr(s,d,a,be,pl):
  s.nd+=1
  if s.lm and s.nd>=s.lm:s.ab=1;return 0
  if s.q>=40 or s.rp+pl>=400:return 0
  mv,cp=s.gn()
  if not mv:return -100000+pl
  if d<=0 and not cp[0]:return s.ev()
  k=(s.P[0],s.P[1],s.k,s.sd,s.q)
  e=s.tt.get(k);tm=-1;tc=0
  if e:
   tm=e[3];tc=e[4]
   if e[0]>=d:
    v=e[2]-pl if e[2]>99872 else(e[2]+pl if e[2]<-99872 else e[2])
    if e[1]==1 or(e[1]==2 and v>=be)or(e[1]==3 and v<=a):return v
  n=len(mv);ky=[0]*n
  for i in range(n):
   m=mv[i];c=cp[i]
   ky[i]=999999 if m==tm and c==tc else 5000+c.bit_count()*40+(3 if m&1024 else 0) if c else 4000 if m&1024 else Y[m&1023]+(3000 if m==K[pl] else 0)
  ix=sorted(range(n),key=ky.__getitem__,reverse=True)
  a0=a;bs=-100001;bm=mv[0];bc=cp[0]
  for j,i in enumerate(ix):
   m=mv[i];c=cp[i];s.mk(m,c)
   if j==0:v=-s.sr(d-1,-be,-a,pl+1)
   else:
    r=d-2 if j>2<d and not(c or m&1024) else d-1
    v=-s.sr(r,-a-1,-a,pl+1)
    if a<v<be:v=-s.sr(d-1,-be,-a,pl+1)
   s.um()
   if s.ab:return 0
   if v>bs:bs=v;bm=m;bc=c
   if v>a:a=v
   if a>=be:
    if not c:K[pl]=m;Y[m&1023]+=1
    break
  if pl==0:s.bm=bm;s.bc=bc
  s.tt[k]=(d,1+(bs>=be)+(bs<=a0)*2,bs+pl if bs>99872 else(bs-pl if bs<-99872 else bs),bm,bc)
  return bs
 def rt(s):
  mv,cp=s.gn()
  if len(mv)==1:return mv[0],cp[0]
  s.bm=mv[0];s.bc=cp[0]
  for d in range(1,65):
   s.lm=0 if d==1 else N;s.ab=0
   v=s.sr(d,-100001,100001,0)
   if s.ab or v>=99872:break
  return s.bm,s.bc
 def ch(s,pos,lg,rp=0):
  t=pos[:32];s.sd=pos[33]!='b';s.q=int(pos[35:]);s.rp=rp
  s.P=[0,0];s.k=0
  for i,c in enumerate(t):
   if c!='.':
    o='bBwW'.index(c);s.P[o//2]|=1<<i
    if o%2:s.k|=1<<i
  s.p=0;s.tt={};s.nd=0;s.sk=[]
  m,c=s.rt();f=m&31;e=m>>5&31
  for v in lg:
   o=[(int(v[i+1])-1)*4+((ord(v[i])-97)>>1)for i in range(0,len(v),2)]
   if o[0]==f and o[-1]==e:
    z=0
    for a,b in zip(o,o[1:]):
     if abs((a>>2)-(b>>2))==2:z|=1<<S[a][J[a].index(b)]
    if z==c:return v
  return lg[0]
def P(p,b):
 q=u.Request(U+p,data=json.dumps(b).encode())
 with u.urlopen(q)as r:return json.load(r)
if __name__=="__main__":
 E=G()
 while 1:
  g=P("/game",{})
  if g["status"]=="done":break
  while g["status"]=="your_move":
   g=P("/move",{"game":g["game"],"move":E.ch(g["position"],g["legal_moves"],g["plies"])})
 print(g.get("wins"),g.get("draws"),g.get("losses"))
