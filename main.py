import os,json,urllib.request as rq,urllib.error as er
F=0xFFFFFFFF;E=0x0F0F0F0F;O=0xF0F0F0F0;C0=0xEEEEEEEE;C3=0x77777777
def a(b):return(((b&E&C0)<<3)|((b&O)<<4))&F
def b(b):return(((b&E)<<4)|((b&O&C3)<<5))&F
def c(b):return((b&E&C0)>>5)|((b&O)>>4)
def d(b):return((b&E)>>4)|((b&O&C3)>>3)
H=[a,b,c,d];I=[d,c,b,a]
def q(x):return x.bit_length()-1
N=["abcdefgh"[2*(s&3)+(s>>2&1)]+"12345678"[s>>2]for s in range(32)]
X=[-1,6,3,6,1,1,1,0,1,5,5,2,4,7,7,3,6,10,10,7,11,14,14,10,16,17,17,17,0,0,0,-1];Xw=X[::-1]
Y=[-5,1,4,-2,1,7,4,-2,1,7,10,4,7,13,10,4,4,10,13,7,4,10,7,1,-2,4,7,1,-2,4,1,-5]
MT=100000;Q={};R={}
def M(bd,sd,mv):
 B=list(bd);fr,to,cp,cr,_=mv;fb=1<<fr;tb=1<<to;om=sd*2;ok=om+1;fm=2-om;fk=fm+1
 B[fm]&=~cp;B[fk]&=~cp
 if B[ok]&fb:B[ok]^=fb|tb
 elif cr:B[om]^=fb;B[ok]|=tb
 else:B[om]^=fb|tb
 return tuple(B)
def J(bd,sd,sq,kg,pa,cp,out,md):
 fo=bd[2]|bd[3]if sd==0 else bd[0]|bd[1];oc=bd[0]|bd[1]|bd[2]|bd[3];ex=0;sb=1<<sq
 for k2 in((0,1,2,3)if kg else md):
  mb=H[k2](sb)
  if not mb or not fo&mb:continue
  lb=H[k2](mb)
  if not lb or oc&lb:continue
  ex=1;la=q(lb)
  if not kg and(la>=28 if sd==0 else la<4):out.append((pa[0],la,cp|mb,1,pa+(la,)))
  elif not J(M(bd,sd,(sq,la,mb,0,0)),sd,la,kg,pa+(la,),cp|mb,out,md):out.append((pa[0],la,cp|mb,0,pa+(la,)))
 return ex
def G(bd,sd):
 Bm,Bk,Wm,Wk=bd
 if sd==0:om,ok,fo,md=Bm,Bk,Wm|Wk,(0,1)
 else:om,ok,fo,md=Wm,Wk,Bm|Bk,(2,3)
 em=F^Bm^Bk^Wm^Wk;out=[];cs=0
 for pc,ds in((om,md),(ok,range(4))):
  for k2 in ds:
   t=H[k2](pc)&fo;cs|=I[k2](t&I[k2](em))&pc
 if cs:
  while cs:
   lb=cs&-cs;cs^=lb;sq=q(lb);J(bd,sd,sq,ok&lb,(sq,),0,out,md)
  return out
 for pc,ds,ism in((om,md,1),(ok,range(4),0)):
  for k2 in ds:
   t=H[k2](pc)&em
   while t:
    lb=t&-t;t^=lb;to=q(lb);fr=q(I[k2](lb))
    out.append((fr,to,0,1 if ism and(to>=28 if sd==0 else to<4)else 0,(fr,to)))
 return out
def ps(m,T):
 s=0
 while m:lb=m&-m;s+=T[q(lb)];m^=lb
 return s
def EV(bd):
 if bd in R:return R[bd]
 Bm,Bk,Wm,Wk=bd
 mt=100*(Bm.bit_count()-Wm.bit_count())+140*(Bk.bit_count()-Wk.bit_count());s=mt+mt*(24-(Bm|Bk|Wm|Wk).bit_count())//96+ps(Bm,X)-ps(Wm,Xw)+ps(Bk,Y)-ps(Wk,Y)
 R[bd]=s;return s
def S(bd,sd,dep,al,be,ply,nc):
 global Z;Z+=1
 if Z>12000:raise EOFError
 if nc>=40:return 0
 key=(bd,sd);hit=Q.get(key)
 if hit and hit[0]>=dep:
  vv,fl=hit[1],hit[2]
  if fl==0:return vv
  if fl==1:al=max(al,vv)
  else:be=min(be,vv)
  if al>=be:return vv
 mv=G(bd,sd)
 if not mv:return-MT+ply
 if dep<=0 and not mv[0][2]:
  e=EV(bd);return e if sd==0 else-e
 if hit:
  t=hit[3]
  if t in mv:mv.remove(t);mv.insert(0,t)
 bs=-MT*2;bm=mv[0];a0=al
 for i,m in enumerate(mv):
  nb=M(bd,sd,m);nn=0 if m[2]else nc+1
  if i==0:vv=-S(nb,1-sd,dep-1,-be,-al,ply+1,nn)
  else:
   rd=dep-2 if dep>=3 and i>=3 and not(m[2]or m[3])else dep-1
   vv=-S(nb,1-sd,rd,-al-1,-al,ply+1,nn)
   if al<vv<be:vv=-S(nb,1-sd,dep-1,-be,-al,ply+1,nn)
  if vv>bs:bs,bm=vv,m
  if vv>al:al=vv
  if al>=be:break
 if dep>0:
  if len(Q)>400000:Q.clear()
  Q[key]=(dep,bs,0 if a0<bs<be else(1 if bs>=be else 2),bm)
 return bs
def C(pos,legal):
 global Z
 sd=pos[33]=='w';nc=int(pos[35:]);B=[sum(1<<i for i,ch in enumerate(pos[:32])if ch==c)for c in'bBwW']
 bd=tuple(B);mv=G(bd,sd)
 if len(mv)==1:return''.join(N[s]for s in mv[0][4])
 bs=mv[0];Z=0
 try:
  for dep in range(1,60):
   al=-MT*2;cur=bs;mv.sort(key=lambda m:0 if m==bs else 1)
   for m in mv:
    vv=-S(M(bd,sd,m),1-sd,dep-1,-MT*2,-al,1,0 if m[2]else nc+1)
    if vv>al:al,cur=vv,m
   bs=cur
   if al>MT-1000 or Z>12000:break
 except EOFError:pass
 s=''.join(N[x]for x in bs[4]);return s if s in legal else legal[0]
def P(p,o):return json.loads(rq.urlopen(rq.Request(os.environ['MAKEFUN_ENV_URL']+p,data=json.dumps(o).encode(),headers={'Content-Type':'application/json'})).read())
g=P('/game',{})
while g['status']!='done':
 st=g['status']
 if st=='your_move':
  legal=g['legal_moves'];mv=C(g['position'],legal)
  try:g=P('/move',{'game':g['game'],'move':mv})
  except er.HTTPError:
   try:g=P('/move',{'game':g['game'],'move':legal[0]})
   except er.HTTPError:g=P('/resign',{'game':g['game']})
 elif st=='over':g=P('/game',{})
 else:break
