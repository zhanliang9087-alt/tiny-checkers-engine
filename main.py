import json,os,urllib.request as u
S=[[(r+a)*4+(f+b)//2 if 0<=r+a<8 and 0<=f+b<8 else -1 for a in(1,-1)for b in(1,-1)] for q in range(32) for r,f in [(q//4,q%4*2+q//4%2)]]
CB=0xF0000000;CW=15
PM=(-2,6,3,6,1,1,1,-1,1,7,7,3,6,10,10,4,8,14,14,10,15,19,19,13,19,21,21,21,0,0,0,-2)
PK=(-6,0,3,-3,0,6,3,-3,0,6,9,3,6,12,9,3,3,9,12,6,3,9,6,0,-3,3,6,0,-3,3,0,-6)
V=[[100+PM[s],175+PK[s],-100-PM[31-s],-175-PK[31-s]] for s in range(32)]
C=lambda x:x.bit_count()
M=10**5;N=0;BD=18000;K=[0]*81;TT={}
Ab=StopIteration
def p(s):
 b,w,q=s.split()
 R=[0]*4
 for i,c in enumerate(b):
  if c>'.':R['bBwW'.index(c)]|=1<<i
 return(*R,w>'b',int(q))
def J(sq,kg,f,l,oc,th,tk,cr,o):
 a=False
 for d in range(f,l+1):
  m=S[sq][d]
  if m<0 or th&1<<m==0:continue
  t=S[m][d]
  if t<0 or oc&1<<t:continue
  a=True
  y=tk|1<<m
  if not kg and cr&1<<t:
   if (t,y) not in o:o.append((t,y))
  else:J(t,kg,f,l,oc&~(1<<m),th&~(1<<m),y,cr,o)
 if not a and tk and (sq,tk) not in o:o.append((sq,tk))
def g(B,sd):
 o=sd*2;e=2-o
 um,uk=B[o],B[o+1]
 th=B[e]|B[e+1]
 cr=(CB,CW)[sd]
 fw=((0,1),(2,3))[sd]
 oc=B[0]|B[1]|B[2]|B[3]
 cp=[]
 ms=[]
 pp=um|uk
 while pp:
  sq=(pp&-pp).bit_length()-1;pp&=pp-1
  kg=bool(uk&1<<sq)
  f,l=(0,3) if kg else fw
  o=[]
  J(sq,kg,f,l,oc&~(1<<sq),th,0,cr,o)
  cp+=[(sq,t,tk) for t,tk in o]
  ms+=[(sq,t,0) for d in range(f,l+1) for t in[S[sq][d]] if t>=0 and oc&1<<t==0]
 return cp or ms
def mk(B,sd,mv,s,m):
 f,t,c=mv
 o=sd*2;e=2-o
 w=1-sd*2
 um,uk=B[o],B[o+1]
 em,ek=B[e],B[e+1]
 kg=bool(uk&1<<f)
 nm,nk=um&~(1<<f),uk&~(1<<f)
 x=c
 E=[em,ek]
 while x:
  q=(x&-x).bit_length()-1;x&=x-1
  h=E[0]&1<<q==0
  E[h]&=~(1<<q)
  m+=(100+75*h)*w;s-=V[q][e+h]
 em,ek=E
 s-=V[f][o+kg]
 z=kg or (CB,CW)[sd]&1<<t!=0
 if z:nk|=1<<t
 else:nm|=1<<t
 s+=V[t][o+z]
 if z and not kg:m+=75*w
 return (nm,nk,em,ek) if sd==0 else (em,ek,nm,nk),s,m
def ev(B,sd,s,m):
 v=s+m*(24-sum(map(C,B)))//64
 return v*(1-sd*2)
def sr(B,sd,dep,a,be,pl,q,s,m):
 global N
 N+=1
 if N>BD:raise Ab()
 if q>=40:return 0
 ms=g(B,sd)
 if not ms:return -M+pl
 if dep<=0:
  cp=[x for x in ms if x[2] or (CB,CW)[sd]&1<<x[1]]
  if not cp or pl>80:return ev(B,sd,s,m)+2*len(ms)
  ms=cp
 ky=B+(sd,q)
 z=TT.get(ky)
 tm=None
 if z and z[0]>=dep:
  _,fl,v,tm=z
  if fl==0:return v
  if fl==1:a=max(a,v)
  elif fl==2:be=min(be,v)
  if a>=be:return v
 oa,ob=a,be
 ms.sort(key=lambda x:((tm!=x)*(1+(K[pl]!=x)),-x[2].bit_count()))
 bs=-M-1
 bm=ms[0]
 for mv in ms:
  nb,ns,nm=mk(B,sd,mv,s,m)
  nq=0 if mv[2] else q+1
  w=(-be,-a)if mv is bm else(-a-1,-a)
  v=-sr(nb,1-sd,dep-1,*w,pl+1,nq,ns,nm)
  if a<v<be and mv is not bm:v=-sr(nb,1-sd,dep-1,-be,-a,pl+1,nq,ns,nm)
  if v>bs:bs=v;bm=mv
  a=max(a,v)
  if a>=be:
   if not mv[2]:K[pl]=mv
   break
 fl=2 if bs<=oa else 1 if bs>=ob else 0
 TT[ky]=(dep,fl,bs,bm)
 return bs
def G(B,sd,q):
 global N
 s=sum(V[x][j] for j in range(4)for x in range(32)if B[j]>>x&1)
 m=100*(C(B[0])-C(B[2]))+175*(C(B[1])-C(B[3]))
 ms=g(B,sd)
 if not ms:return None
 if len(ms)==1:return ms[0]
 ms.sort(key=lambda x:-x[2].bit_count())
 bs=ms[0]
 N=0
 for dep in range(14):
  cb=bs
  cw=A=-M-1
  try:
   for mv in ms:
    nb,ns,nm=mk(B,sd,mv,s,m)
    nq=0 if mv[2] else q+1
    v=-sr(nb,1-sd,dep,-M-1,-A,1,nq,ns,nm)
    if v>cw:cw=v;cb=mv
    if v>A:A=v
  except Ab:break
  bs=cb
  ms.remove(bs)
  ms.insert(0,bs)
 return bs
def k(s):
 f=4*int(s[1])-4+(ord(s[0])-97)//2
 t=4*int(s[-1])-4+(ord(s[-2])-97)//2
 c=0
 for i in range(0,len(s)-2,2):
  a,b=s[i:i+2],s[i+2:i+4]
  ra,fa=int(a[1])-1,ord(a[0])-97
  rb,fb=int(b[1])-1,ord(b[0])-97
  if abs(rb-ra)>1:c|=1<<(2*(ra+rb)+(fa+fb)//4)
 return f,t,c
def post(pa,bo):
 return json.load(u.urlopen(u.Request(os.environ["MAKEFUN_ENV_URL"]+pa,json.dumps(bo).encode(),{"content-type":"application/json"})))
if __name__=="__main__":
 while (gm:=post("/game",{}))["status"]!="done":
  while gm["status"]=="your_move":
   B=p(gm["position"])
   mv=G(B[:4],B[4],B[5])
   L=gm["legal_moves"]
   s=next((m for m in L if mv and k(m)==mv),L[0])
   gm=post("/move",{"game":gm["game"],"move":s})