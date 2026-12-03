import json,os,sys,urllib.request as U
E=os.environ.get("MAKEFUN_ENV_URL")or sys.exit(1)
XY=[((i%4)*2+(i//4)%2,i//4)for i in range(32)]
NM=["abcdefgh"[x]+str(y+1)for x,y in XY]
IX={p:i for i,p in enumerate(XY)}
ST=[];JU=[]
for x,y in XY:
 a=[];b=[]
 for dx in(-1,1):
  for dy in(-1,1):
   if(x+dx,y+dy)in IX:
    a.append((IX[(x+dx,y+dy)],dy))
    if(x+2*dx,y+2*dy)in IX:b.append((IX[(x+dx,y+dy)],IX[(x+2*dx,y+2*dy)],dy))
 ST.append(a);JU.append(b)
MP=[6,2,4,6,9,13,18];MT=100000;BG=[12000];ND=[0];TT={};HS={}
def GC(b,s,i,p,c,o):
 v=b[i];k=abs(v)==2;f=1 if s>0 else-1;fr=7 if s>0 else 0
 for j,l,dy in JU[i]:
  if b[j]*s<0 and b[l]==0 and(k or dy==f):
   n=b[:];n[i]=0;n[j]=0;cr=not k and XY[l][1]==fr;n[l]=2*s if cr else v
   if cr:o.append((p+(l,),c+(j,),1))
   else:
    t=len(o);GC(n,s,l,p+(l,),c+(j,),o)
    if len(o)==t:o.append((p+(l,),c+(j,),0))
def GN(b,s):
 o=[]
 for i in range(32):
  if b[i]*s>0:GC(b,s,i,(i,),(),o)
 if o:return o
 f=1 if s>0 else-1;fr=7 if s>0 else 0
 for i in range(32):
  v=b[i]
  if v*s>0:
   k=abs(v)==2
   for j,dy in ST[i]:
    if b[j]==0 and(k or dy==f):o.append(((i,j),(),1 if not k and XY[j][1]==fr else 0))
 return o
def AP(b,m,s):
 p,c,cr=m;n=b[:];v=n[p[0]];n[p[0]]=0
 for x in c:n[x]=0
 n[p[-1]]=2*s if cr else v;return n
def EV(b,s):
 mt=ps=tt=mb=0
 for i in range(32):
  v=b[i]
  if not v:continue
  tt+=1;g=1 if v>0 else-1;x,y=XY[i]
  if abs(v)==1:
   mt+=g*100;ps+=g*(MP[y if v>0 else 7-y]+(3 if 2<=x<=5 else 0))
  else:
   mt+=g*275;ps+=g*((7-abs(2*x-7))+(7-abs(2*y-7)))
  f=1 if v>0 else-1;k=abs(v)==2
  for j,dy in ST[i]:
   if b[j]==0 and(k or dy==f):mb+=g
 return s*(mt*(48-tt)//24+ps+3*mb)
def OD(ms,b,tm):
 def ky(m):
  p,c,cr=m;v=sum(300 if abs(b[x])==2 else 100 for x in c)+250*cr+min(HS.get((p[0],p[-1]),0),80)
  return-(v+1000000*(m==tm))
 return sorted(ms,key=ky)
class AB(Exception):pass
def QS(b,s,a,be,nc,pl):
 ND[0]+=1
 if ND[0]>BG[0]:raise AB
 if nc>=40:return 0
 ms=GN(b,s)
 if not ms:return-MT+pl
 if not ms[0][1]:return EV(b,s)
 bs=-MT-1
 for m in OD(ms,b,None):
  v=-QS(AP(b,m,s),-s,-be,-a,0,pl+1)
  if v>bs:
   bs=v
   if v>a:
    a=v
    if a>=be:break
 return bs
def SR(b,s,d,a,be,nc,pl):
 ND[0]+=1
 if ND[0]>BG[0]:raise AB
 if nc>=40:return 0
 if d<=0:return QS(b,s,a,be,nc,pl)
 ky=(bytes(v+2 for v in b),s);en=TT.get(ky);tm=None
 if en:
  ed,ev,ef,tm=en
  if ed>=d:
   if ef==0:return ev
   if ef==1 and ev>a:a=ev
   elif ef==2 and ev<be:be=ev
   if a>=be:return ev
 ms=GN(b,s)
 if not ms:return-MT+pl
 a0=a;bs=-MT-1;bm=ms[0]
 for m in OD(ms,b,tm):
  v=-SR(AP(b,m,s),-s,d-1,-be,-a,0 if m[1] else nc+1,pl+1)
  if v>bs:
   bs=v;bm=m
   if v>a:
    a=v
    if a>=be:
     HS[(m[0][0],m[0][-1])]=HS.get((m[0][0],m[0][-1]),0)+d*d;break
 TT[ky]=(d,bs,2 if bs<=a0 else 1 if bs>=be else 0,bm)
 return bs
def CH(b,s,nc,lg,pl):
 ms=GN(b,s);ls=set(lg)
 ms=[m for m in ms if"".join(NM[i]for i in m[0])in ls]or ms
 if len(ms)==1:return ms[0]
 BG[0]=12000*(2 if sum(1 for v in b if v)<=10 else 1)//(2 if pl>120 else 1)
 ND[0]=0;bs=ms[0]
 for d in range(1,40):
  try:
   a=-MT-1;cu=bs
   for m in OD(ms,b,bs):
    v=-SR(AP(b,m,s),-s,d-1,-MT-1,-a,0 if m[1]else nc+1,1)
    if v>a:a=v;cu=m
   bs=cu
  except AB:break
 return bs
def PO(p,body):
 r=U.Request(E+p,data=json.dumps(body).encode(),headers={"content-type":"application/json"})
 with U.urlopen(r)as q:return json.load(q)
VL={".":0,"b":1,"B":2,"w":-1,"W":-2}
while 1:
 g=PO("/game",{})
 if g["status"]=="done":break
 TT.clear();HS.clear()
 while g["status"]=="your_move":
  t=g["position"].split();b=[VL[c]for c in t[0]];s=1 if t[1]=="b"else-1
  m=CH(b,s,int(t[2]),g["legal_moves"],g["plies"])
  g=PO("/move",{"game":g["game"],"move":"".join(NM[i]for i in m[0])})
 print(f"game {g['game']} {g.get('level')}: {g.get('outcome')} {g.get('reason')}",file=sys.stderr)
print(f"done: {g.get('wins')}W {g.get('draws')}D {g.get('losses')}L",file=sys.stderr)
