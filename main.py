import http.client as H,json,os
D=0xAA55AA55AA55AA55;A=0xFEFEFEFEFEFEFEFE;N=0x7F7F7F7F7F7F7F7F
DR=[(9,N),(7,A),(-7,N),(-9,A)];BD=DR[:2];WD=DR[2:]
CN=[0,1,2,3,3,2,1,0]
PB=[s//8*(s//8+4)//2+CN[s%8]+4*(s<8)for s in range(64)];PW=PB[::-1]
def sh(x,d,m):return(x&m)<<d if d>0 else(x&m)>>-d
def G(bm,bk,wm,wk,sd):
 mm,mk,em,ek,fw,cr,PT=(bm,bk,wm,wk,BD,7,PB)if not sd else(wm,wk,bm,bk,WD,0,PW)
 en=em|ek;mt=D&~(mm|mk|en);M=[]
 def dfs(sq,mm,mk,em,ek,cap,path,k):
  en=em|ek;mt=D&~(mm|mk|en);fd=0;bit=1<<sq
  for d,m in(DR if k else fw):
   mid=sh(bit,d,m)&en
   if mid:
    ld=sh(mid,d,m)&mt
    if ld:
     fd=1;lq=ld.bit_length()-1;cm=cap|mid
     nmm,nmk=(mm,mk&~bit|ld)if k else(mm&~bit|ld,mk)
     if not k and lq//8==cr:M.append((104000+180*cm.bit_count(),path[0],lq,cm,1,path+[lq]))
     else:dfs(lq,nmm,nmk,em&~mid,ek&~mid,cap|mid,path+[lq],k)
  if not fd and cap:M.append((100000+180*cap.bit_count(),path[0],sq,cap,0,path))
 st=[]
 for ps,ds in((mm,fw),(mk,DR)):
  for d,m in ds:
   x=sh(sh(ps,d,m)&en,d,m)&mt
   while x:
    b=x&-x;s=b.bit_length()-1-2*d
    if s not in st:st.append(s)
    x^=b
 for sq in st:dfs(sq,mm,mk,em,ek,0,[sq],mk>>sq&1)
 if M:return M
 for ps,ds,k in((mm,fw,0),(mk,DR,1)):
  for d,m in ds:
   x=sh(ps,d,m)&mt
   while x:
    b=x&-x;tq=b.bit_length()-1;fq=tq-d;cw=not k and tq//8==cr;M.append((4000*cw+PT[tq],fq,tq,0,cw,[fq,tq]));x^=b
 return M
def AP(bm,bk,wm,wk,sd,mv):
 _,f,t,c,cr,_=mv;fb=1<<f;tb=1<<t;k=cr or(bk if not sd else wk)&fb>0;B4=[bm&~fb,bk&~fb,wm&~fb,wk&~fb];B4[2-2*sd]&=~c;B4[3-2*sd]&=~c
 B4[k+2*sd]|=tb;return B4
def EV(bm,bk,wm,wk):
 mt=100*(bm.bit_count()-wm.bit_count())+190*(bk.bit_count()-wk.bit_count())
 s=mt;x=bm
 while x:b=x&-x;s+=PB[b.bit_length()-1];x^=b
 x=wm
 while x:b=x&-x;s-=PW[b.bit_length()-1];x^=b
 e=D&~(bm|bk|wm|wk);mo=0
 for d,m in DR:
  mo+=(sh(bk,d,m)&e).bit_count()-(sh(wk,d,m)&e).bit_count()
  mo+=(sh(bm,d,m)&e).bit_count()if d>0 else-(sh(wm,d,m)&e).bit_count()
 return s+3*mo
TT={};nd=cp=BM=0;I=10**9;K=[0]*512;K2=K[:]
def S(bm,bk,wm,wk,sd,d,a,b,ply,nc):
 global nd,BM;nd+=1
 if nd>cp:raise X
 if nc>=40:return 0
 tm=0
 if d:
  key=(bm,bk,wm,wk,sd,nc//8);e=TT.get(key)
  if e:
   tm=e[3]
   if e[0]>=d and(e[2]==0 or(e[1]>=b if e[2]==1 else e[1]<=a)):return e[1]
 M=G(bm,bk,wm,wk,sd)
 if not M:return ply-100000
 if d<=0 and M[0][3]==0:
  v=EV(bm,bk,wm,wk)*(1-2*sd);return v+5-(nc//2 if v>60 else -nc//2 if v<-60 else 0)
 M.sort(reverse=True)
 for i,mv in enumerate(M):
  if mv[1:4]in(tm,K[ply],K2[ply]):M[0],M[i]=M[i],M[0];break
 a0=a;bs=-I;bv=M[0];ndp=d-(len(M)>1)if d else 0
 for i,mv in enumerate(M):
  cb=AP(bm,bk,wm,wk,sd,mv);n2=0 if mv[3]else nc+1
  v=-S(*cb,sd^1,ndp,-b if not i else -a-1,-a,ply+1,n2)
  if i and a<v<b:v=-S(*cb,sd^1,ndp,-b,-a,ply+1,n2)
  if v>bs:
   bs=v;bv=mv
   if ply==0:BM=mv
  if v>a:a=v
  if a>=b:K[ply],K2[ply]=mv[1:4],K[ply];break
 if d:TT[key]=(d,bs,0 if a0<bs<b else 1 if bs>=b else 2,bv[1:4])
 return bs
US=0
def CH(bm,bk,wm,wk,sd,nc):
 global nd,cp,US,BM
 M=G(bm,bk,wm,wk,sd)
 if len(M)==1:return M[0]
 pc=(bm|bk|wm|wk).bit_count()
 cp=1000*[16,13,11,9,7][min(pc,17)//4]
 cp=max(1800,cp-cp*US//12000000)
 nd=0;BM=M[0]
 for d in range(48):
  try:v=S(bm,bk,wm,wk,sd,d+1,-I,I,0,nc)
  except:break
  if nd>cp:break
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
  s="".join(chr(97+x%8)+str(x//8+1)for x in mv[5])
  return s if s in L else max(L,key=len)
 except:return max(L,key=len)
def MN():
 ho,po=os.environ["MAKEFUN_ENV_URL"][7:].split(":")
 C=[H.HTTPConnection(ho,int(po))]
 def post(pth,bd):
  for _ in range(8):
   try:
    C[0].request("POST",pth,json.dumps(bd));r=C[0].getresponse();return r.status,json.loads(r.read())
   except:C[0]=H.HTTPConnection(ho,int(po))
  return 0,{}
 while 1:
  _,g=post("/game",{})
  if g["status"]=="done":break
  while g["status"]=="your_move":
   st,g2=post("/move",{"game":g["game"],"move":PK(g)})
   if st!=200:break
   g=g2
MN()
