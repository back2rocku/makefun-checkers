import http.client as H,json,os
D=0xAA55AA55AA55AA55;A=0xFEFEFEFEFEFEFEFE;N=0x7F7F7F7F7F7F7F7F
DR=[(9,N),(7,A),(-7,N),(-9,A)];BD=DR[:2];WD=DR[2:]
def sh(x,d,m):return(x&m)<<d if d>0 else(x&m)>>-d
def B(x):
 while x:b=x&-x;x^=b;yield b.bit_length()-1
def G(bm,bk,wm,wk,sd):
 mm,mk,em,ek,fw,cr=(bm,bk,wm,wk,BD,7)if not sd else(wm,wk,bm,bk,WD,0)
 M=[]
 def dfs(sq,mm,mk,em,ek,cap,path,k):
  en=em|ek;mt=D&~(mm|mk|en);fd=0;bit=1<<sq
  for d,m in(DR if k else fw):
   mid=sh(bit,d,m)&en
   if mid:
    ld=sh(mid,d,m)&mt
    if ld:
     fd=1;lq=ld.bit_length()-1
     nmm,nmk=(mm,mk&~bit|ld)if k else(mm&~bit|ld,mk)
     if not k and lq//8==cr:M.append((path[0],lq,cap|mid,1,path+[lq]))
     else:dfs(lq,nmm,nmk,em&~mid,ek&~mid,cap|mid,path+[lq],k)
  if not fd and cap:M.append((path[0],sq,cap,0,path))
 for sq in B(mm|mk):dfs(sq,mm,mk,em,ek,0,[sq],mk>>sq&1)
 if M:return M
 mt=D&~(bm|bk|wm|wk)
 for sq in B(mm|mk):
  k=mk>>sq&1
  for d,m in(DR if k else fw):
   for tq in B(sh(1<<sq,d,m)&mt):M.append((sq,tq,0,not k and tq//8==cr,[sq,tq]))
 return M
def AP(bm,bk,wm,wk,sd,mv):
 f,t,c,cr,_=mv;fb=1<<f;tb=1<<t;k=(bk if not sd else wk)&fb or cr
 bm&=~fb;bk&=~fb;wm&=~fb;wk&=~fb
 if sd:bm&=~c;bk&=~c
 else:wm&=~c;wk&=~c
 if sd:
  if k:wk|=tb
  else:wm|=tb
 elif k:bk|=tb
 else:bm|=tb
 return bm,bk,wm,wk
CN=[0,1,2,3,3,2,1,0]
def EV(bm,bk,wm,wk):
 pc=(bm|bk|wm|wk).bit_count();mt=100*(bm.bit_count()-wm.bit_count())+175*(bk.bit_count()-wk.bit_count())
 e=D&~(bm|bk|wm|wk);mo=0
 for d,m in BD:mo+=(sh(bm,d,m)&e).bit_count()
 for d,m in WD:mo-=(sh(wm,d,m)&e).bit_count()
 for d,m in DR:mo+=(sh(bk,d,m)&e).bit_count()-(sh(wk,d,m)&e).bit_count()
 return mt+sum(q//8*(q//8+4)//2+CN[q%8]for q in B(bm))-sum((7-q//8)*(11-q//8)//2+CN[q%8]for q in B(wm))+3*mo+mt*(24-pc)//14
TT={};nd=cp=BM=0;I=10**9
def OD(M,tm,ek):
 return sorted(M,key=lambda mv:-(mv[2]and 100000+100*mv[2].bit_count()+80*(mv[2]&ek).bit_count())-4000*mv[3]-(10**7 if mv[:3]==tm else 0))
def S(bm,bk,wm,wk,sd,d,a,b,ply,nc):
 global nd,BM;nd+=1
 if nd>cp:raise Exception
 if nc>=40:return 0
 M=G(bm,bk,wm,wk,sd)
 if not M:return ply-100000
 if d<=0 and M[0][2]==0:
  e=EV(bm,bk,wm,wk);return-e if sd else e
 ek=bk if sd else wk;tm=0
 if d>0:
  key=(bm,bk,wm,wk,sd,nc//8);e=TT.get(key)
  if e:
   tm=e[3]
   if e[0]>=d and(e[2]==0 or e[2]==1 and e[1]>=b or e[2]==2 and e[1]<=a):return e[1]
 a0=a;bs=-I;bv=0;ndp=d-(len(M)>1 or ply>39)if d>0 else 0
 for mv in OD(M,tm,ek):
  v=-S(*AP(bm,bk,wm,wk,sd,mv),sd^1,ndp,-b,-a,ply+1,0 if mv[2]else nc+1)
  if v>bs:
   bs=v;bv=mv
   if ply==0:BM=mv
  if v>a:a=v
  if a>=b:break
 if d>0:TT[key]=(d,bs,0 if a0<bs<b else 1 if bs>=b else 2,bv[:3]if bv else 0)
 return bs
US=0
def CH(bm,bk,wm,wk,sd,nc):
 global nd,cp,US,BM
 M=G(bm,bk,wm,wk,sd)
 if len(M)==1:return M[0]
 pc=(bm|bk|wm|wk).bit_count()
 cp=[130000,75000,36000,22000,15000][min(pc,17)//4]
 if US>9000000:cp=min(cp,5000)
 nd=0;BM=OD(M,0,bk if sd else wk)[0]
 for d in range(48):
  try:v=S(bm,bk,wm,wk,sd,d+1,-I,I,0,nc)
  except Exception:break
  if nd>cp//2:break
 US+=nd;return BM
def PS(p):
 q=p.split();B4=[0,0,0,0]
 for i,ch in enumerate(q[0]):
  r=i//4;j="bBwW".find(ch)
  if j>=0:B4[j]|=1<<(r*8+(i%4)*2+r%2)
 return*B4,q[1]=="w",int(q[2])
def PK(g):
 L=g["legal_moves"]
 try:
  mv=CH(*PS(g["position"]))
  s="".join(chr(97+x%8)+str(x//8+1)for x in mv[4])
  return s if s in L else max(L,key=len)
 except Exception:return max(L,key=len)
def MN():
 ho,po=os.environ["MAKEFUN_ENV_URL"][7:].split(":")
 C=[H.HTTPConnection(ho,int(po))]
 def post(pth,bd):
  for _ in range(8):
   try:
    C[0].request("POST",pth,json.dumps(bd),{"content-type":"application/json"});r=C[0].getresponse();return r.status,json.loads(r.read())
   except Exception:C[0]=H.HTTPConnection(ho,int(po))
  raise Exception
 while 1:
  _,g=post("/game",{})
  if g["status"]=="done":break
  while g["status"]=="your_move":
   st,g2=post("/move",{"game":g["game"],"move":PK(g)})
   if st!=200:
    _,g=post("/game",{});st,g2=post("/move",{"game":g["game"],"move":max(g["legal_moves"],key=len)})if g["status"]=="your_move"else(0,g)
    if st!=200:break
   g=g2
MN()
