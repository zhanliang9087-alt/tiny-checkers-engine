import json,os,urllib.request as u
E=os.environ["MAKEFUN_ENV_URL"]
S=[[(q+(4,3,-4,-5)[d]+(r&1)) if 0<=r+(1 if d<2 else -1)<8 and 0<=f+(1 if d%2==0 else -1)<8 else -1 for d in range(4)] for q in range(32) for r,f in [(q>>2,((q&3)<<1)|((q>>2)&1))]]
P=[c-40 for c in b"&.+.)))')//+.22,06627;;5;===(((&"]
Q=[c-40 for c in b'"(+%(.+%(.1+.41++14.+1.(%+.(%+("']
K=175
V=[(100+P[s],K+Q[s],-100-P[31-s],-K-Q[31-s]) for s in range(32)]
M=100000;N=7000;T={};C=[0];O=[];SE=[]
def L(m):return (m&-m).bit_length()-1
def p(q):
 a=q.split();s=a[0];b=[0]*4
 for i,c in enumerate(s):
  if c!='.':b["bBwW".index(c)]|=1<<i
 return (*b,0 if a[1]=='b' else 1,int(a[2]))
def j(sq,kg,fi,la,oc,th,tk,cr):
 a=False
 for d in range(fi,la+1):
  md=S[sq][d]
  if md<0 or not th>>md&1:continue
  ld=S[md][d]
  if ld<0 or oc>>ld&1:continue
  a=True;t=tk|1<<md;z=(ld,t)
  if not kg and cr>>ld&1:
   if z not in SE:SE.append(z);O.append(z)
  else:j(ld,kg,fi,la,oc&~(1<<md),th&~(1<<md),t,cr)
 if not a and tk:
  z=(sq,tk)
  if z not in SE:SE.append(z);O.append(z)
def g(b,sd):
 bm,bk,wm,wk=b
 if sd==0:um,uk,th,cr,fw=bm,bk,wm|wk,0xF0000000,(0,1)
 else:um,uk,th,cr,fw=wm,wk,bm|bk,15,(2,3)
 oc=bm|bk|wm|wk;cp=[];ps=um|uk;pp=ps
 while pp:
  sq=L(pp);pp&=pp-1;kg=uk>>sq&1;fi,la=(0,3) if kg else fw
  O.clear();SE.clear();j(sq,kg,fi,la,oc&~(1<<sq),th,0,cr)
  for t,tk in O:cp.append((sq,t,tk))
 if cp:return cp
 mv=[];pp=ps
 while pp:
  sq=L(pp);pp&=pp-1;kg=uk>>sq&1;fi,la=(0,3) if kg else fw
  for d in range(fi,la+1):
   t=S[sq][d]
   if t>=0 and not oc>>t&1:mv.append((sq,t,0))
 return mv
def mk(b,sd,mv,sc,mt):
 fr,to,cp=mv;fb,tb=1<<fr,1<<to;sg=1-2*sd
 u0,u1,t0,t1=b if sd==0 else b[2:]+b[:2]
 kg=u1>>fr&1;u0&=~fb;u1&=~fb;c=cp;cn=not kg and(15,0xF0000000)[1-sd]>>to&1
 while c:
  s=L(c);c&=c-1;x=1<<s
  if t0&x:t0&=~x;mt+=sg*100;sc-=V[s][2-2*sd]
  else:t1&=~x;mt+=sg*K;sc-=V[s][3-2*sd]
 sc-=V[fr][2*sd+kg]
 if kg or cn:u1|=tb;sc+=V[to][2*sd+1];mt+=sg*(K-100) if cn else 0
 else:u0|=tb;sc+=V[to][2*sd]
 return (u0,u1,t0,t1) if sd==0 else (t0,t1,u0,u1),sc,mt
def e(b,sd,sc,mt):
 v=sc+mt*(24-bin(b[0]|b[1]|b[2]|b[3]).count("1"))//96
 return v if sd==0 else -v
def o(tm):return lambda m:(m!=tm,-bin(m[2]).count("1"))
class Ab(Exception):pass
def F(b,sd,dp,al,be,pl,qu,sc,mt):
 C[0]+=1
 if C[0]>N:raise Ab()
 if qu>=40:return 0
 mv=g(b,sd)
 if not mv:return -M+pl
 if dp<=0:
  cp=[m for m in mv if m[2]]
  if not cp:return e(b,sd,sc,mt)
  mv=cp;dp=0
 ky=(b,sd,qu)
 tm=(y:=T.get(ky)) and y[3]
 if y and y[0]>=dp:
  if y[1]==0:return y[2]
  if y[1]==1 and y[2]>al:al=y[2]
  elif y[1]==2 and y[2]<be:be=y[2]
  if al>=be:return y[2]
 mv.sort(key=o(tm));bs=-M-1;bmv=mv[0];a=al
 for m in mv:
  nb,ns,nm=mk(b,sd,m,sc,mt)
  v=-F(nb,1-sd,dp-1,-be,-a,pl+1,0 if m[2] else qu+1,ns,nm)
  if v>bs:bs=v;bmv=m
  if v>a:a=v
  if a>=be:break
 fl=2 if bs<=al else 1 if bs>=be else 0
 if len(T)>200000:T.clear()
 T[ky]=(dp,fl,bs,bmv)
 return bs
MT=(100,K,-100,-K)
def G(b,sd,qu):
 sc=mt=0
 for jj in range(4):
  x=b[jj]
  while x:
   q=L(x);x&=x-1;sc+=V[q][jj];mt+=MT[jj]
 mv=g(b,sd)
 if not mv:return None
 if len(mv)==1:return mv[0]
 mv.sort(key=o(None));bs=mv[0]
 for dp in range(1,15):
  C[0]=0;cb=bs;cv=-M-1;a=-M-1
  try:
   for m in mv:
    nb,ns,nm=mk(b,sd,m,sc,mt)
    v=-F(nb,1-sd,dp-1,-M-1,-a,1,0 if m[2] else qu+1,ns,nm)
    if v>cv:cv=v;cb=m
    if v>a:a=v
  except Ab:break
  bs=cb;mv.remove(bs);mv.insert(0,bs)
 return bs
def k(m):
 q=[(ord(m[i])-97,int(m[i+1])-1)for i in range(0,len(m),2)]
 f=q[0][0]//2+q[0][1]*4;t=q[-1][0]//2+q[-1][1]*4;c=0
 for (a,b),(d,e) in zip(q,q[1:]):
  if abs(e-b)==2:c|=1<<((b+e)//2*4+((a+d)//2)//2)
 return f,t,c
def R(p,bo):
 try:return json.load(u.urlopen(u.Request(E+p,json.dumps(bo).encode(),{"content-type":"application/json"})))
 except Exception:return None
while True:
 h=R("/game",{})
 if not h or h.get("status")=="done":break
 while h.get("status")=="your_move":
  b=p(h["position"]);lm=h["legal_moves"];mv=G(b[:4],b[4],b[5]);ch=next((x for x in lm if k(x)==mv),lm[0])
  n=R("/move",{"game":h["game"],"move":ch})
  h=n if n else R("/game",{})
  if not h:break
