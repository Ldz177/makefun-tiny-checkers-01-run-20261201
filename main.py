import json,os,urllib.request as R
E=os.environ["MAKEFUN_ENV_URL"]
G=range(32)
ST=[[-1]*4 for _ in range(32)];JU=[[-1]*4 for _ in range(32)]
PM=[0]*32;PK=[0]*32;C=[0,1,3,4,4,3,1,0];RK=[5,1,3,6,9,14,20,0];KK=[0,2,4,7,7,4,2,0]
V=lambda x,y:x*4+y//2 if 0<=x<8 and 0<=y<8 else-1
for q in G:
 r=q//4;f=(q%4)*2+r%2
 PM[q]=RK[r]+C[f];PK[q]=KK[r]+C[f]
 for d in range(4):
  a=1-d//2*2;b=d%2*2-1;ST[q][d]=V(r+a,f+b);JU[q][d]=V(r+2*a,f+2*b)
TT={};N=0;TO=0;BD=30000;Z=EOFError;H=[0]*2048
def gen(b,w,k,s):
 u=b if s==0 else w;t=w if s==0 else b;o=u|t;c=15<<28*(1-s);m=2*s;mv=[];D=(range(m,m+2),range(4))
 def jp(st,q,g,pa,tk,oc,th,sc):
  an=0
  for d in D[g]:
   l=JU[q][d]
   if l<0 or oc>>l&1:continue
   n=ST[q][d]
   if th>>n&1:
    an=1;v=tk|1<<n;z=sc+100+30*(k>>n&1)
    if not g and c>>l&1:mv.append((st,l,v,1,pa*32+l,z+30))
    else:jp(st,l,g,pa*32+l,v,oc&~(1<<n),th&~(1<<n),z)
  if not an and tk:mv.append((st,q,tk,0,pa,sc))
 for q in G:
  if u>>q&1:jp(q,q,k>>q&1,32+q,0,o&~(1<<q),t,10000)
 if mv:return mv
 for q in G:
  if u>>q&1:
   g=k>>q&1
   for d in D[g]:
    l=ST[q][d]
    if l>=0 and not o>>l&1:
     cr=0 if g else c>>l&1
     mv.append((q,l,0,cr,(32+q)*32+l,30*cr))
 return mv
def ev(b,w,k,s):
 sc=0;mt=0;pc=0
 for z,sg in ((b,1),(w,-1)):
  x=z
  while x:
   l=x&-x;q=l.bit_length()-1;x-=l;pc+=1
   if k>>q&1:mt+=sg*130;sc+=sg*(130+PK[q if sg>0 else 31-q])
   else:mt+=sg*100;sc+=sg*(100+PM[q if sg>0 else 31-q])
 sc+=(mt*(24-pc))//96
 return sc if s==0 else -sc
def mk(b,w,k,s,v):
 f,t,c,cr,_,_=v;g=1<<f|1<<t
 if s==0:nb=b^g;nw=w&~c
 else:nw=w^g;nb=b&~c
 nk=k&~c
 if k>>f&1:nk^=g
 elif cr:nk|=1<<t
 return nb,nw,nk,1-s
def qs(b,w,k,s,a,be,q,pl,mv):
 global N
 N+=1
 if N>BD:raise Z
 if q>=40:return 0
 if not mv:return -99900+pl
 st=ev(b,w,k,s)
 if st>=be:return be
 if st>a:a=st
 if not mv[0][2]:return a
 for v in mv:
  nb,nw,nk,ns=mk(b,w,k,s,v)
  x=-qs(nb,nw,nk,ns,-be,-a,0,pl+1,gen(nb,nw,nk,ns))
  if x>=be:return be
  if x>a:a=x
 return a
def sr(b,w,k,s,d,a,be,q,pl):
 global N
 N+=1
 if N>BD:raise Z
 if q>=40:return 0
 mv=gen(b,w,k,s)
 if not mv:return -99900+pl
 key=b|w<<32|k<<64|s<<96|q<<97
 e=TT.get(key)
 if e and e[0]>=d:
  sc=e[2]
  if e[1]==1:return sc
  if e[1]==2 and sc>=be:return sc
  if e[1]==3 and sc<=a:return sc
 bm=e[3] if e else -1
 if len(mv)>1:mv.sort(key=lambda v:(v[0]*32+v[1]!=bm,-v[5],-H[s*1024+v[0]*32+v[1]]))
 if d<=0:return qs(b,w,k,s,a,be,q,pl,mv)
 ao=a;bs=-99999;bmv=0
 for v in mv:
  nb,nw,nk,ns=mk(b,w,k,s,v)
  x=-sr(nb,nw,nk,ns,d-1,-be,-a,0 if v[2] else q+1,pl+1)
  if x>bs:bs=x;bmv=v[0]*32+v[1]
  if x>a:a=x
  if a>=be:
   if not v[2]:H[s*1024+v[0]*32+v[1]]+=d*d
   break
 TT[key]=(d,3 if bs<=ao else 2 if bs>=be else 1,bs,bmv)
 return bs
def think(b,w,k,s,q,lg):
 if len(lg)==1:return lg[0]
 global N,BD,TO
 N=0;best=lg[0]
 BD=30000 if TO<4000000 else 16000 if TO<8000000 else 8000 if TO<12000000 else 4000
 if len(TT)>99999:TT.clear()
 for d in range(1,15):
  try:
   bs=-99999;bb=best
   lg.sort(key=lambda v:v is not best)
   for v in lg:
    nb,nw,nk,ns=mk(b,w,k,s,v)
    x=-sr(nb,nw,nk,ns,d-1,-99999,-bs,0 if v[2] else q+1,1)
    if x>bs:bs=x;bb=v
   best=bb
  except Z:break
 TO+=N
 return best
def post(p,y):
 r=R.Request(E+p,json.dumps(y).encode(),{"content-type":"application/json"})
 try:
  with R.urlopen(r) as z:return json.load(z)
 except:raise SystemExit(1)
while True:
 g=post("/game",{})
 if g["status"]=="done":break
 while g["status"]=="your_move":
  t=g["position"].split();b=w=k=0
  for i,ch in enumerate(t[0]):
   if ch=='b':b|=1<<i
   elif ch=='B':b|=1<<i;k|=1<<i
   elif ch=='w':w|=1<<i
   elif ch=='W':w|=1<<i;k|=1<<i
  s=0 if t[1]=='b' else 1;q=int(t[2])
  lg=[]
  for ms in g["legal_moves"]:
   pa=1;c=0;fs=-1;ls=0
   for j in range(0,len(ms),2):
    u=(int(ms[j+1])-1)*4+(ord(ms[j])-97)//2
    if fs<0:fs=u
    else:c|=1<<(ls+u)//2
    ls=u;pa=pa*32+u
   cr=0 if k>>fs&1 else (ls>=28 if s==0 else ls<4)
   lg.append((fs,ls,c,cr,pa,0))
  m=think(b,w,k,s,q,lg);t="";p=m[4]
  while p>1:
   a=p&31;t=chr(97+a%4*2+a//4%2)+str(a//4+1)+t;p>>=5
  g=post("/move",{"game":g["game"],"move":t})
