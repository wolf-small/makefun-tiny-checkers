import json,os,urllib.request as U
E=os.getenv("MAKEFUN_ENV_URL")or exit(1)
def R(i):r=i//4;return r,i%4*2+r%2
def I(r,f):return r*4+(f-r%2)//2 if-1<r<8 and-1<f<8 and(f-r)%2==0 else-1
S=[];J=[];Q=[];P=[];K=[]
C=[0,1,2,3,3,2,1,0]
for i in range(32):
 r,f=R(i);s=[];j=[]
 for d in(1,-1):
  for e in(1,-1):
   m=I(r+d,f+e);s.append(m);j.append((m,I(r+2*d,f+2*e))if m>=0 else(-1,-1))
 S.append(s);J.append(j);Q.append("abcdefgh"[f]+str(r+1))
 P.append((0,2,4,7,11,17,26,0)[r]+2*C[f]+5*(r==0));K.append(3*C[f]+3*C[r])
def G(bm,bk,wm,wk,sd):
 if sd==0:mn,kg,em,ek=bm,bk,wm,wk;ds=(0,1)
 else:mn,kg,em,ek=wm,wk,bm,bk;ds=(2,3)
 oc=bm|bk|wm|wk;en=em|ek;cp=[]
 def D(p,pa,cm,ik,o2,e2):
  x=0
  for d in((0,1,2,3)if ik else ds):
   m,l=J[p][d]
   if l>=0 and e2>>m&1 and not o2>>l&1:x=1;D(l,pa+[l],cm|(1<<m),ik,o2^(1<<p|1<<m|1<<l),e2^(1<<m))
  if not x and cm:cp.append((pa,cm))
 for bb,ik in((mn,0),(kg,1)):
  m=bb
  while m:b=m&-m;i=b.bit_length()-1;D(i,[i],0,ik,oc,en);m^=b
 if cp:return cp,1
 mv=[];m=mn|kg
 while m:
  b=m&-m;i=b.bit_length()-1;m^=b;ik=(kg>>i)&1
  for d in((0,1,2,3)if ik else ds):
   t=S[i][d]
   if t>=0 and not oc>>t&1:mv.append(([i,t],0))
 return mv,0
def AP(bm,bk,wm,wk,sd,mv):
 pa,cm=mv;a,b=pa[0],pa[-1]
 if sd==0:mn,kg,em,ek=bm,bk,wm,wk;cr=b>=28
 else:mn,kg,em,ek=wm,wk,bm,bk;cr=b<4
 ik=(kg>>a)&1;mn&=~(1<<a);kg&=~(1<<a)
 if ik or cr:kg|=1<<b
 else:mn|=1<<b
 em&=~cm;ek&=~cm
 return(em,ek,mn,kg)if sd else(mn,kg,em,ek)
def EV(bm,bk,wm,wk):
 s=0;oc=bm|bk|wm|wk
 for bb,sg,kg in((bm,1,0),(bk,1,1),(wm,-1,0),(wk,-1,1)):
  m=bb
  while m:
   b=m&-m;i=b.bit_length()-1;m^=b
   if kg:s+=sg*(160+K[i]);ds=range(4)
   else:s+=sg*(100+(P[i]if sg>0 else P[31-i]));ds=(0,1)if sg>0 else(2,3)
   for d in ds:
    t=S[i][d]
    if t>=0 and not oc>>t&1:s+=sg*(2+kg)
 mt=100*(bm.bit_count()-wm.bit_count())+160*(bk.bit_count()-wk.bit_count())
 return s+mt*(24-oc.bit_count())//10
TT={};HI={};ND=0;BG=28000;IF=10**9
class Z(Exception):pass
def OR(mvs,sd,ek,tm):
 def sc(mv):
  pa,cm=mv;s=0
  if mv==tm:s+=10**7
  if cm:
   v=0;m=cm
   while m:b=m&-m;v+=160 if ek>>(b.bit_length()-1)&1 else 100;m^=b
   s+=10**6+v*10
  else:s+=HI.get((sd,pa[0],pa[-1]),0)
  return s
 return sorted(mvs,key=sc,reverse=True)
def SR(bm,bk,wm,wk,sd,dp,al,be,pl,nc):
 global ND;ND+=1
 if ND>BG:raise Z
 if nc>=40:return 0,None
 mvs,ic=G(bm,bk,wm,wk,sd)
 if not mvs:return-IF+pl,None
 if dp<=0 and not ic:
  s=EV(bm,bk,wm,wk);return(s if sd==0 else-s),None
 ky=bm|bk<<32|wm<<64|wk<<96|sd<<128
 en=TT.get(ky);tm=en and en[3]
 if en and en[0]>=dp:
  if en[1]==1:al=max(al,en[2])
  elif en[1]==2:be=min(be,en[2])
  if en[1]==0 or al>=be:return en[2],tm
 ek=(bk,wk)[not sd];mvs=OR(mvs,sd,ek,tm)
 bs=-IF;bv=None;a=al;nd=dp-(len(mvs)>1)
 for i,mv in enumerate(mvs):
  n=AP(bm,bk,wm,wk,sd,mv);nc2=(nc+1)*(not ic)
  if i==0:sc=-SR(*n,1-sd,nd,-be,-a,pl+1,nc2)[0]
  else:
   rd=nd-(i>=4 and dp>=3 and not ic)
   sc=-SR(*n,1-sd,rd,-a-1,-a,pl+1,nc2)[0]
   if sc>a and rd<nd:sc=-SR(*n,1-sd,nd,-a-1,-a,pl+1,nc2)[0]
   if a<sc<be:sc=-SR(*n,1-sd,nd,-be,-a,pl+1,nc2)[0]
  if sc>bs:bs,bv=sc,mv
  if sc>a:a=sc
  if a>=be:
   if not ic:
    k=(sd,mv[0][0],mv[0][-1]);HI[k]=HI.get(k,0)+dp*dp
   break
 if dp>0:TT[ky]=(dp,(bs>=be)+2*(bs<=al),bs,bv)
 return bs,bv
def CH(pos,legal):
 if len(legal)==1:return legal[0]
 p=pos.split();bb=[0]*4;mp=dict(b=0,B=1,w=2,W=3)
 for i,ch in enumerate(p[0]):
  if ch in mp:bb[mp[ch]]|=1<<i
 sd=p[1]!="b";nc=int(p[2])
 global ND;ND=0;TT.clear();HI.clear();bv=None
 try:
  for dp in range(1,40):
   mv=SR(*bb,sd,dp,-IF,IF,0,nc)[1]
   if mv:bv=mv
   if ND>BG//3:break
 except Z:pass
 if bv:
  s="".join(Q[i]for i in bv[0])
  if s in legal:return s
 return legal[0]
def PO(pa,bd):
 try:return json.load(U.urlopen(U.Request(E+pa,data=json.dumps(bd).encode(),headers={"content-type":"application/json"})))
 except Exception:return None
while True:
 g=PO("/game",{})
 if not g or g["status"]=="done":break
 while g["status"]=="your_move":
  L=g["legal_moves"]
  h=PO("/move",{"game":g["game"],"move":CH(g["position"],L)})
  if h is None:
   h=PO("/move",{"game":g["game"],"move":L[0]})
   if h is None:break
  g=h
