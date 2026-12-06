import os,json,urllib.request as U
NB=[];PA=[];PK=[]
for s in range(32):
 r=s//4;f=(s%4)*2+(r&1);d=[]
 for df,dr in((-1,1),(1,1),(-1,-1),(1,-1)):
  a,b=f+df,r+dr;c,e=a+df,b+dr
  d.append((b*4+a//2 if 0<=a<8 and 0<=b<8 else-1,e*4+c//2 if 0<=c<8 and 0<=e<8 else-1))
 NB.append(d)
 PA.append((0,1,3,6,10,15,21,0)[r]+(0,0,1,2,2,1,0,0)[f]+2*(r==0))
 PK.append(int(8-abs(f-3.5)-abs(r-3.5)))
LR=(7,0);DS=((0,1),(2,3));D={"b":0,"B":1,"w":2,"W":3};I=10**9
def bits(x):
 while x:b=x&-x;yield b.bit_length()-1;x^=b
def pc(P):return(P[0]|P[1]|P[2]|P[3]).bit_count()
def caps(P,sd):
 me=P[sd*2]|P[sd*2+1];en=P[2-2*sd]|P[3-2*sd];oc=me|en;out=[]
 for s in bits(me):
  kg=P[sd*2+1]>>s&1;ds=range(4)if kg else DS[sd]
  st=[(s,oc,en,(s,),(),kg)]
  while st:
   cur,o2,e2,pa,cp,k2=st.pop();fd=0
   for di in ds:
    m,j=NB[cur][di]
    if j>=0 and e2>>m&1 and not o2>>j&1:
     fd=1;o3=o2^(1<<cur)^(1<<m)|(1<<j);e3=e2^(1<<m)
     if not k2 and j//4==LR[sd]:out.append((pa+(j,),cp+(m,),1,k2))
     else:st.append((j,o3,e3,pa+(j,),cp+(m,),k2))
   if not fd and cp:out.append((pa,cp,0,k2))
 return out
def gen(P,sd):
 c=caps(P,sd)
 if c:return c
 me=P[sd*2]|P[sd*2+1];oc=P[0]|P[1]|P[2]|P[3];out=[]
 for s in bits(me):
  kg=P[sd*2+1]>>s&1;ds=range(4)if kg else DS[sd]
  for di in ds:
   m=NB[s][di][0]
   if m>=0 and not oc>>m&1:out.append(((s,m),(),not kg and m//4==LR[sd],kg))
 return out
def apply(P,sd,mv):
 Q=P[:];pa,cp,pr,kg=mv;a=pa[0];z=pa[-1];mi=sd*2;oi=2-2*sd
 if kg:Q[mi+1]^=1<<a|1<<z
 elif pr:Q[mi]^=1<<a;Q[mi+1]|=1<<z
 else:Q[mi]^=1<<a|1<<z
 for c in cp:Q[oi]&=~(1<<c);Q[oi+1]&=~(1<<c)
 return Q
def ev(P,sd,nc):
 s=0
 for i in bits(P[0]):s+=100+PA[i]
 for i in bits(P[2]):s-=100+PA[(7-i//4)*4+i%4]
 for i in bits(P[1]):s+=130+PK[i]
 for i in bits(P[3]):s-=130+PK[i]
 s+=(24-pc(P))*2*((s>0)-(s<0))
 if nc>=28:s=s*(40-nc)//12
 return s*(1-2*sd)
TT={};ND=BUD=0
A=StopIteration
def qs(P,sd,nc,al,be,pl):
 global ND;ND+=1
 if ND>BUD:raise A
 if nc>=40:return 0
 ms=gen(P,sd)
 if not ms:return-10**5+pl
 if not ms[0][1]:return ev(P,sd,nc)
 bs=-I
 for mv in ms:
  v=-qs(apply(P,sd,mv),1-sd,0,-be,-al,pl+1)
  if v>bs:bs=v
  if v>al:al=v
  if al>=be:break
 return bs
def sc(P,sd,nc,dp,al,be,pl):
 global ND;ND+=1
 if ND>BUD:raise A
 if nc>=40:return 0
 if dp<=0:return qs(P,sd,nc,al,be,pl)
 ky=(*P,sd,nc);tt=TT.get(ky);tm=tt[3]if tt else None
 if tt and tt[0]>=dp:
  if tt[1]==0:return tt[2]
  if tt[1]==1:al=max(al,tt[2])
  else:be=min(be,tt[2])
  if al>=be:return tt[2]
 ms=gen(P,sd)
 if not ms:return-10**5+pl
 ms.sort(key=lambda m:-(m==tm)*10**5-sum(100+200*(P[3-2*sd]>>c&1)for c in m[1]))
 bs=-I;bm=ms[0];a0=al
 for i,mv in enumerate(ms):
  Q=apply(P,sd,mv);n3=0 if mv[1]else nc+1
  if i==0:v=-sc(Q,1-sd,n3,dp-1,-be,-al,pl+1)
  else:
   rd=dp>=3 and i>=3 and not mv[1]
   v=-sc(Q,1-sd,n3,dp-1-rd,-al-1,-al,pl+1)
   if v>al and(rd or v<be):v=-sc(Q,1-sd,n3,dp-1,-be,-al,pl+1)
  if v>bs:bs=v;bm=mv
  if v>al:al=v
  if al>=be:break
 TT[ky]=(dp,0 if a0<bs<be else 1 if bs>=be else 2,bs,bm)
 return bs
def choose(po,lg):
 global ND,BUD
 p=po.split();sd=p[1]=="w";nc=int(p[2]);P=[0,0,0,0]
 for i,ch in enumerate(p[0]):
  if ch in D:P[D[ch]]|=1<<i
 t=pc(P);BUD=12000 if t>8 else 18000 if t>5 else 24000
 ms=gen(P,sd);bt=ms[0]
 if ms[1:]:
  ND=0;TT.clear()
  try:
   for dp in range(1,64):
    cu=None;bv=-I;al=-I
    for mv in ms:
     v=-sc(apply(P,sd,mv),1-sd,0 if mv[1]else nc+1,dp-1,-I,-al if cu else I,1)
     if v>bv:bv=v;cu=mv
     if v>al:al=v
    bt=cu;ms.remove(cu);ms.insert(0,cu)
  except A:pass
 def nm(i):
  r=i//4+1;return"abcdefgh"[(i%4)*2+(r%2==0)]+str(r)
 s="".join(map(nm,bt[0]))
 if s in lg:return s
 return next((L for L in lg if L[:2]==s[:2]and L[-2:]==s[-2:]),lg[0])
B=os.getenv("MAKEFUN_ENV_URL")
def post(p,b):
 r=U.Request(B+p,json.dumps(b).encode(),{"content-type":"application/json"})
 return json.load(U.urlopen(r))
while True:
 g=post("/game",{})
 if g["status"]=="done":break
 while g["status"]=="your_move":
  gm=g["game"];mv=choose(g["position"],g["legal_moves"])
  try:g=post("/move",{"game":gm,"move":mv})
  except:g=post("/move",{"game":gm,"move":g["legal_moves"][0]})
