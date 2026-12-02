import json,os,urllib.request as u
S=[[(r+a)*4+(f+b)//2 if 0<=r+a<8 and 0<=f+b<8 else -1 for a in(1,-1)for b in(1,-1)] for q in range(32) for r,f in [(q//4,q%4*2+q//4%2)]]
CB=0xF0000000;CW=15
Q=[1<<i for i in range(32)]
PM=[0]*32;PK=[0]*32
for s in range(32):
 r,f=s//4,s%4*2+s//4%2
 PM[s]=r*(r+1)//2*(r<7)+4*(1<r<6 and 1<f<6)-2*(f in(0,7))+(r<1)*(6*(f in(2,6))+3*(f==4))
 PK[s]=3*(min(f,7-f)+min(r,7-r))-6
V=[[100+PM[s],175+PK[s],-100-PM[31-s],-175-PK[31-s]] for s in range(32)]
MT=[100,175,100,175]
C=lambda x:x.bit_count()
MATE=10**5
N=0;BD=7000
TT={}
class Ab(Exception):pass
def p(s):
 a=s.split()
 R=[0]*4
 for i,c in enumerate(a[0]):
  if c>'.':R['bBwW'.index(c)]|=1<<i
 return(*R,a[1]!='b',int(a[2]))
def J(sq,kg,f,l,oc,th,tk,cr,out):
 a=False
 for d in range(f,l+1):
  m=S[sq][d]
  if m<0 or th&Q[m]==0:continue
  t=S[m][d]
  if t<0 or oc&Q[t]:continue
  a=True
  y=tk|Q[m]
  if not kg and cr&Q[t]:
   if (t,y) not in out:out.append((t,y))
  else:J(t,kg,f,l,oc&~Q[m],th&~Q[m],y,cr,out)
 if not a and tk and (sq,tk) not in out:out.append((sq,tk))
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
  kg=bool(uk&Q[sq])
  f,l=(0,3) if kg else fw
  out=[]
  J(sq,kg,f,l,oc&~Q[sq],th,0,cr,out)
  cp+=[(sq,t,tk) for t,tk in out]
  ms+=[(sq,t,0) for d in range(f,l+1) for t in[S[sq][d]] if t>=0 and oc&Q[t]==0]
 return cp or ms
def mk(B,sd,mv,s,m):
 f,t,c=mv
 o=sd*2;e=2-o
 w=1-sd*2
 um,uk=B[o],B[o+1]
 em,ek=B[e],B[e+1]
 kg=bool(uk&Q[f])
 nm,nk=um&~Q[f],uk&~Q[f]
 x=c
 E=[em,ek]
 while x:
  q=(x&-x).bit_length()-1;x&=x-1
  h=E[0]&Q[q]==0
  E[h]&=~Q[q]
  m+=(100+75*h)*w;s-=V[q][e+h]
 em,ek=E
 s-=V[f][o+kg]
 z=kg or (CB,CW)[sd]&Q[t]!=0
 if z:nk|=Q[t]
 else:nm|=Q[t]
 s+=V[t][o+z]
 if z and not kg:m+=75*w
 return (nm,nk,em,ek) if sd==0 else (em,ek,nm,nk),s,m
def ev(B,sd,s,m):
 v=s+m*(24-sum(map(int.bit_count,B)))//96
 return v*(1-sd*2)
def cv(B,mv):
 v=0
 c=mv[2]
 while c:
  q=(c&-c).bit_length()-1;c&=c-1
  v+=100+75*((B[1]|B[3])>>q&1)
 return v
def sr(B,sd,dep,a,be,pl,q,s,m):
 global N
 N+=1
 if N>BD:raise Ab()
 if q>=40:return 0
 ms=g(B,sd)
 if not ms:return -MATE+pl
 if dep<=0:
  cp=[x for x in ms if x[2]]
  if not cp or pl>80:return ev(B,sd,s,m)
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
 ms.sort(key=lambda x:(0 if tm==x else 1,-cv(B,x)))
 bs=-MATE-1
 bm=ms[0]
 for mv in ms:
  nb,ns,nm=mk(B,sd,mv,s,m)
  nq=0 if mv[2] else q+1
  v=-sr(nb,1-sd,dep-1,-be,-a,pl+1,nq,ns,nm)
  if v>bs:bs=v;bm=mv
  if v>a:a=v
  if a>=be:break
 fl=2 if bs<=oa else 1 if bs>=ob else 0
 TT[ky]=(dep,fl,bs,bm)
 return bs
def G(B,sd,q):
 global N,BD
 BD=7000
 s=sum(V[x][j] for j,y in enumerate(B) for x in range(32) if y>>x&1)
 m=100*(C(B[0])-C(B[2]))+175*(C(B[1])-C(B[3]))
 ms=g(B,sd)
 if not ms:return None
 if len(ms)==1:return ms[0]
 ms.sort(key=lambda x:-cv(B,x))
 bs=ms[0]
 for dep in range(1,15):
  N=0
  cb=bs
  cw=A=-MATE-1
  try:
   for mv in ms:
    nb,ns,nm=mk(B,sd,mv,s,m)
    nq=0 if mv[2] else q+1
    v=-sr(nb,1-sd,dep-1,-MATE-1,-A,1,nq,ns,nm)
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
   s=L[0]
   if mv:
    for m in L:
     if k(m)==mv:s=m;break
   gm=post("/move",{"game":gm["game"],"move":s})
