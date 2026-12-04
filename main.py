import json,os,urllib.request as U
DK=0xAA55AA55AA55AA55;NA=0xFEFEFEFEFEFEFEFE;NH=0x7F7F7F7F7F7F7F7F
MD=[[(7,NA),(9,NH)],[(-9,NA),(-7,NH)]];KD=MD[0]+MD[1];KV=130
MPB=[(0,0,2,4,7,11,16,0)[s>>3]+(3 if 2<=s>>3<=5 and 2<=s&7<=5 else 0)-(s&7 in(0,7))+(8 if s in(2,6)else 4 if s==4 else 0)for s in range(64)]
MPW=[MPB[63-s]for s in range(64)]
KP=[3*(min(s&7,7-(s&7))+min(s>>3,7-(s>>3)))-6 for s in range(64)]
def bits(x):
 while x:b=x&-x;yield b.bit_length()-1;x^=b
def mk(bd,m,sd):
 B=list(bd);f,t,c,w=m;fb=1<<f;j=2*sd;i=j+(0 if B[j]&fb else 1)
 B[i]^=fb;B[j+1 if w else i]|=1<<t;B[2-j]&=~c;B[3-j]&=~c
 return tuple(B)
def dfs(bd,sd,f,sq,cp,isk,out):
 o=bd[0]|bd[1]|bd[2]|bd[3];ene=bd[0]|bd[1]if sd else bd[2]|bd[3];emp=~o&DK;more=0
 for d,ms in(KD if isk else MD[sd]):
  m=sq+d;l=sq+2*d
  if 0<=l<64 and(1<<sq)&ms and(1<<m)&ms and ene>>m&1 and emp>>l&1:
   more=1;nb=mk(bd,(sq,l,1<<m,0),sd)
   if not isk and l>>3==7-7*sd:out.append((f,l,cp|(1<<m),1))
   else:dfs(nb,sd,f,l,cp|(1<<m),isk,out)
 if not more and cp:out.append((f,sq,cp,0))
def gen(bd,sd):
 men,kng=bd[2*sd],bd[2*sd+1];emp=~(bd[0]|bd[1]|bd[2]|bd[3])&DK;caps=[];PK=(men,0),(kng,1)
 for p,isk in PK:
  for sq in bits(p):dfs(bd,sd,sq,sq,0,isk,caps)
 if caps:return caps,1
 steps=[]
 for p,isk in PK:
  for d,ms in(KD if isk else MD[sd]):
   for l in bits(((p&ms)<<d if d>0 else(p&ms)>>-d)&emp):steps.append((l-d,l,0,not isk and l>>3==7-7*sd))
 return steps,0
def ev(bd):
 bm,bk,wm,wk=bd;mat=(bm.bit_count()-wm.bit_count())*100+(bk.bit_count()-wk.bit_count())*KV;s=mat
 for b,t,v in((bm,MPB,1),(bk,KP,1),(wm,MPW,-1),(wk,KP,-1)):
  for i in bits(b):s+=v*t[i]
 return s+mat*(24-(bm|bk|wm|wk).bit_count())//96
INF=9**9;TT={};ND=0;BUD=15000
def srch(bd,sd,d,al,be,ply,nc):
 global ND;ND+=1
 if ND>BUD:raise Exception
 if nc>=40:return 0
 key=bd+(sd,);ttm=None;e=TT.get(key)
 if e:
  ttm=e[3]
  if e[0]>=d:
   if e[1]==0:return e[2]
   if e[1]==1:al=max(al,e[2])
   else:be=min(be,e[2])
   if al>=be:return e[2]
 M,ic=gen(bd,sd)
 if not M:return ply-10**5
 if d<=0 and not ic:return ev(bd)*(1-2*sd)
 ek=bd[3]if sd==0 else bd[1]
 M.sort(key=lambda m:-(m==ttm)*9**9-((m[2]).bit_count()*100+(m[2]&ek).bit_count()*30+10000 if m[2]else 0)-m[3]*5000)
 best=-INF;bm_=None;a=al
 for i,m in enumerate(M):
  nb=mk(bd,m,sd);nnc=0 if m[2]else nc+1
  nd=d-2 if(i>=3 and d>=3 and not m[2]and not ic)else d-1
  if i==0:sc=-srch(nb,sd^1,nd,-be,-a,ply+1,nnc)
  else:
   sc=-srch(nb,sd^1,nd,-a-1,-a,ply+1,nnc)
   if a<sc<be:sc=-srch(nb,sd^1,d-1,-be,-a,ply+1,nnc)
  if sc>best:
   best=sc;bm_=m
   if sc>a:
    a=sc
    if a>=be:break
 if len(TT)>4e5:TT.clear()
 TT[key]=(d,0 if al<best<be else(1 if best>=be else 2),best,bm_)
 return best
def root(bd,sd,M,nc):
 global ND;ND=0;M=M[:];best=M[0]
 for d in range(1,65):
  try:
   a=-INF;cur=None;cb=-INF
   if d>1:M.sort(key=lambda m:m!=best)
   for i,m in enumerate(M):
    nb=mk(bd,m,sd);nnc=0 if m[2]else nc+1
    if i==0:sc=-srch(nb,sd^1,d-1,-INF,-a,1,nnc)
    else:
     sc=-srch(nb,sd^1,d-1,-a-1,-a,1,nnc)
     if a<sc<INF:sc=-srch(nb,sd^1,d-1,-INF,-a,1,nnc)
    if sc>cb:cb=sc;cur=m
    if sc>a:a=sc
   best=cur
  except Exception:break
 return best
def choose(g):
 L=g["legal_moves"]
 if len(L)==1:return L[0]
 ps=g["position"].split();B=[0,0,0,0]
 for i,ch in enumerate(ps[0]):
  if ch!=".":B["bBwW".index(ch)]|=1<<(i//4*8+i%4*2+(i//4&1))
 bd=tuple(B);sd=0 if ps[1]=="b"else 1
 M=[]
 for s in L:
  sqs=[(int(s[i+1])-1)*8+ord(s[i])-97 for i in range(0,len(s),2)];cp=0
  for j in range(len(sqs)-1):
   if abs(sqs[j+1]-sqs[j])>9:cp|=1<<(sqs[j]+sqs[j+1])//2
  f,t=sqs[0],sqs[-1]
  M.append((f,t,cp,B[2*sd]>>f&1 and t>>3==7-7*sd))
 return L[M.index(root(bd,sd,M,g["no_capture_plies"]))]
def post(p,b):
 r=U.Request(os.getenv("MAKEFUN_ENV_URL")+p,data=json.dumps(b).encode(),headers={"content-type":"application/json"})
 with U.urlopen(r)as x:return json.load(x)
while True:
 g=post("/game",{})
 if g["status"]=="done":break
 while g["status"]=="your_move":
  try:g=post("/move",{"game":g["game"],"move":choose(g)})
  except Exception:g=post("/move",{"game":g["game"],"move":g["legal_moves"][0]})
