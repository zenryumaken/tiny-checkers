import json,os,sys,urllib.request as U,urllib.error as W
H=os.environ.get("MAKEFUN_ENV_URL") or sys.exit()
F="abcdefgh"
N=[F[(i%4)*2+(i//4)%2]+str(i//4+1) for i in range(32)]
def B(i,a,b):
 r=i//4+a;f=(i%4)*2+(i//4)%2+b
 return r*4+(f-r%2)//2 if 0<=r<8 and 0<=f<8 and (f-r%2)%2==0 else -1
UL,UR,DL,DR=[[B(i,a,b) for i in range(32)] for a,b in[(1,-1),(1,1),(-1,-1),(-1,1)]]
JL,JR,JD,JE=[[B(i,a,b) for i in range(32)] for a,b in[(2,-2),(2,2),(-2,-2),(-2,2)]]
A=[(UL,JL),(UR,JR)];D=[(DL,JD),(DR,JE)];DS=[0,A,A+D,D,A+D]
U2=[UL,UR];D2=[DL,DR];NS=[0,U2,U2+D2,D2,U2+D2]
AV=[0,2,5,9,14,22,34,52];CT=0xFF000;EG=0xF181818F
T={};KL=[[0,0] for _ in range(64)];HS=[[0]*32 for _ in range(32)];NN=[0];BG=30000
class X(Exception):pass
def J(b,i,p,pa,cm,o):
 for A,C in DS[p]:
  m=A[i]
  if m<0:continue
  q=b[m]
  if not q or (q<3)==(p<3):continue
  l=C[i]
  if l<0 or b[l]:continue
  d=b[:];d[i]=0;d[m]=0
  c=(p==1 and l>27)or(p==3 and l<4)
  d[l]=p+1 if c else p
  v=cm+(300 if q>2 else 100)
  if c:o.append((d,pa+(l,),v))
  else:
   n=len(o);J(d,l,p,pa+(l,),v,o)
   if len(o)==n:o.append((d,pa+(l,),v))
def G(b,t,cap=0):
 c=[]
 for i,p in enumerate(b):
  if p and (p<3)==(t==0):J(b,i,p,(i,),0,c)
 if c or cap:return c
 o=[]
 for i,p in enumerate(b):
  if p and (p<3)==(t==0):
   for A in NS[p]:
    l=A[i]
    if l>=0 and not b[l]:
     d=b[:];d[i]=0;e=(p==1 and l>27)or(p==3 and l<4);d[l]=p+1 if e else p;o.append((d,(i,l),0))
 return o
def V(b,t):
 s=0;k=0;K=0
 for i,p in enumerate(b):
  if p==1:s+=100+AV[i//4]+(8 if i<4 else 0)+(6 if i==3 else 0)
  elif p==2:s+=300+(6 if CT>>i&1 else 0);k+=EG>>i&1
  elif p==3:s-=100+AV[7-i//4]+(8 if i>27 else 0)+(6 if i==28 else 0)
  elif p==4:s-=300+(6 if CT>>i&1 else 0);K+=EG>>i&1
 if b.count(0)>23:
  if s>50:s+=20*K
  elif s<-50:s-=20*k
 return s if t==0 else -s
def Q(b,t,a,be,pl,nc):
 NN[0]+=1
 if NN[0]>BG:raise X
 s=V(b,t)
 if s>=be:return be
 if s>a:a=s
 if pl>24:return a
 c=G(b,t,1)
 c.sort(key=lambda m:-m[2])
 for d,pa,cv in c:
  v=-Q(d,1-t,-be,-a,pl+1,0)
  if v>=be:return be
  if v>a:a=v
 return a
def S(b,t,dp,a,be,pl,nc):
 NN[0]+=1
 if NN[0]>BG:raise X
 if nc>=40:return 0
 ky=None;e=None
 if nc<32:
  ky=(tuple(b),t);e=T.get(ky)
  if e and e[0]>=dp:
   if e[1]==0:return e[2]
   if e[1]==1 and e[2]>=be:return e[2]
   if e[1]==2 and e[2]<=a:return e[2]
 if dp<=0:return Q(b,t,a,be,pl,nc)
 mv=G(b,t)
 if not mv:return -99999+pl
 mv.sort(key=lambda m:(0 if e and e[3]==m[1] else 1,-m[2],0 if m[1]==KL[pl][0] or m[1]==KL[pl][1] else 1,-HS[m[1][0]][m[1][1]]))
 a0=a;bs=-99999;bp=None
 for j,(d,pa,cv) in enumerate(mv):
  r=1 if j>2 and not cv and dp>2 else 0
  if j:v=-S(d,1-t,dp-1-r,-a-1,-a,pl+1,0 if cv else nc+1)
  else:v=-S(d,1-t,dp-1,-be,-a,pl+1,0 if cv else nc+1)
  if j and a<v<be:v=-S(d,1-t,dp-1,-be,-a,pl+1,0 if cv else nc+1)
  if v>bs:bs=v;bp=pa
  if v>=be:
   if not cv:KL[pl][1]=KL[pl][0];KL[pl][0]=pa;HS[pa[0]][pa[1]]+=dp*dp
   break
  if v>a:a=v
 if ky:
  if len(T)>2e5:T.clear()
  T[ky]=(dp,0 if a0<bs<be else 1 if bs>=be else 2,bs,bp)
 return bs
def C(b,t,nc,lg):
 mv=G(b,t)
 if len(lg)==1:return lg[0]
 if len(mv)==1:return "".join(N[x] for x in mv[0][1])
 mv.sort(key=lambda m:-m[2])
 bp=None;NN[0]=0
 for dp in range(1,17):
  try:
   a=-99999;be=99999;bb=None
   for j,(d,pa,cv) in enumerate(mv):
    if j:v=-S(d,1-t,dp-1,-a-1,-a,1,0 if cv else nc+1)
    else:v=-S(d,1-t,dp-1,-be,-a,1,0 if cv else nc+1)
    if j and a<v<be:v=-S(d,1-t,dp-1,-be,-a,1,0 if cv else nc+1)
    if v>a:a=v;bb=pa
    if v>=be:break
   bp=bb
  except X:break
 s="".join(N[x] for x in bp) if bp else lg[0]
 return s if s in lg else lg[0]
def P(p,bo):
 q=U.Request(H+p,data=json.dumps(bo).encode())
 try:
  with U.urlopen(q) as r:return json.load(r)
 except W.HTTPError:sys.exit(1)
while 1:
 g=P("/game",{})
 if g["status"]=="done":break
 while g["status"]=="your_move":
  z=g["position"].split();bd=[".bBwW".index(c) for c in z[0]];t=0 if z[1]=="b" else 1
  m=C(bd,t,int(z[2]),g["legal_moves"])
  g=P("/move",{"game":g["game"],"move":m})
 print(g["game"],g["outcome"],file=sys.stderr)
print("done",g.get("wins"),g.get("draws"),g.get("losses"),file=sys.stderr)
