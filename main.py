import json,os,sys,urllib.request as u
E=os.environ.get("MAKEFUN_ENV_URL") or sys.exit(1)
F="abcdefgh"
def P(p,b):
 r=u.Request(E+p,data=json.dumps(b).encode(),headers={"content-type":"application/json"})
 try:
  with u.urlopen(r) as x:return json.load(x)
 except Exception as e:sys.exit(e)
S=[]
for q in range(32):
 r=q//4;f=q%4*2+r%2
 S.append(tuple((r+d)*4+(f+g)//2 if 0<=r+d<8 and 0<=f+g<8 else-1 for d,g in((1,1),(1,-1),(-1,1),(-1,-1))))
J=[tuple((S[S[q][z]][z],S[q][z]) if S[q][z]>=0 and S[S[q][z]][z]>=0 else(-1,-1) for z in range(4)) for q in range(32)]
def nm(n):return F[n%4*2+(n//4)%2]+str(n//4+1)
def B(x):
 while x:
  b=x&-x;yield b.bit_length()-1;x^=b
A=(0,5,9,14,20,27,36,0);C=(0,1,3,4,4,3,1,0);D=(0,1,2,3,3,2,1,0)
PM=tuple(A[q//4]+(6 if q//4==0 else 0)+C[q%4*2+(q//4)%2] for q in range(32))
PK=tuple(D[q%4*2+(q//4)%2]+D[q//4] for q in range(32))
def ev(a,b,c,d):
 s=0
 for q in B(a):s+=100+PM[q]
 for q in B(b):s+=200+PK[q]
 for q in B(c):s-=100+PM[(7-q//4)*4+q%4]
 for q in B(d):s-=200+PK[(7-q//4)*4+q%4]
 return s+s//100*(24-(a|b|c|d).bit_count())
def gen(a,b,c,d,t):
 if t==0:om,ok,em,ek=a,b,c,d;fw=(0,1);hm=7
 else:om,ok,em,ek=c,d,a,b;fw=(2,3);hm=0
 o=[]
 def R(q,om,ok,em,ek,p,cp,kg):
  oc=om|ok|em|ek;en=em|ek;fd=0
  for z in((0,1,2,3) if kg else fw):
   l,md=J[q][z]
   if l>=0 and not(oc>>l)&1 and(en>>md)&1:
    fd=1
    if kg:x=om;y=(ok&~(1<<q))|(1<<l)
    else:
     x=(om&~(1<<q))|(1<<l);y=ok
     if l//4==hm:o.append((p[0],l,cp|(1<<md),p+(l,),1));continue
    R(l,x,y,em&~(1<<md),ek&~(1<<md),p+(l,),cp|(1<<md),kg)
  if not fd and len(p)>1:o.append((p[0],q,cp,p,0))
 for q in B(om|ok):R(q,om,ok,em,ek,(q,),0,(ok>>q)&1)
 if o:return o
 oc=a|b|c|d
 for q in B(om|ok):
  kg=(ok>>q)&1
  for z in((0,1,2,3) if kg else fw):
   w=S[q][z]
   if w>=0 and not(oc>>w)&1:o.append((q,w,0,(q,w),1 if not kg and w//4==hm else 0))
 return o
def ap(a,b,c,d,t,m):
 x,y,cp,p,cr=m
 if t==0:
  if(b>>x)&1:b=(b&~(1<<x))|(1<<y)
  else:
   a&=~(1<<x)
   if cr:b|=1<<y
   else:a|=1<<y
  c&=~cp;d&=~cp
 else:
  if(d>>x)&1:d=(d&~(1<<x))|(1<<y)
  else:
   c&=~(1<<x)
   if cr:d|=1<<y
   else:c|=1<<y
  a&=~cp;b&=~cp
 return a,b,c,d
TT={};ND=[0];BD=12000;K=[0]*64;H={}
class TO(Exception):pass
def qs(a,b,c,d,t,x,y,pl):
 ND[0]+=1
 if ND[0]>BD:raise TO
 v=ev(a,b,c,d)
 if t:v=-v
 if v>=y:return y
 if v>x:x=v
 m=gen(a,b,c,d,t)
 if not m:return -99999+pl
 if not m[0][2]:return x
 m.sort(key=lambda z:-z[2].bit_count())
 for z in m:
  v=-qs(*ap(a,b,c,d,t,z),1-t,-y,-x,pl+1)
  if v>=y:return y
  if v>x:x=v
 return x
def sr(a,b,c,d,t,dp,x,y,pl):
 ND[0]+=1
 if ND[0]>BD:raise TO
 k=(a,b,c,d,t);e=TT.get(k)
 if e and e[0]>=dp:
  _,fl,v,bm=e
  if fl==0:return v
  if fl==1 and v>x:x=v
  if fl==2 and v<y:y=v
  if x>=y:return v
 m=gen(a,b,c,d,t)
 if not m:return -99999+pl
 if dp<=0:return qs(a,b,c,d,t,x,y,pl)
 tm=e[3] if e else 0;kl=K[pl]
 m.sort(key=lambda z:(z!=tm,z!=kl,-z[2].bit_count(),-z[4],-H.get((z[0],z[1]),0)))
 be=-10**9;bv=m[0];ao=x
 for z in m:
  v=-sr(*ap(a,b,c,d,t,z),1-t,dp-1,-y,-x,pl+1)
  if v>be:be=v;bv=z
  if v>x:x=v
  if x>=y:
   if not z[2]:K[pl]=z;H[(z[0],z[1])]=H.get((z[0],z[1]),0)+dp*dp
   break
 TT[k]=(dp,2 if be<=ao else(1 if be>=y else 0),be,bv)
 return be
def ch(pos,legal):
 if len(legal)==1:return legal[0]
 p=pos.split();bd=p[0];t=0 if p[1]=="b" else 1
 a=b=c=d=0
 for i,s in enumerate(bd):
  if s=="b":a|=1<<i
  elif s=="B":b|=1<<i
  elif s=="w":c|=1<<i
  elif s=="W":d|=1<<i
 m=gen(a,b,c,d,t);ND[0]=0;be=None
 mm=sorted(m,key=lambda z:(-z[2].bit_count(),-z[4]))
 for dp in(2,4,6,8,10,12,14):
  try:
   if be is not None and be in mm:mm.remove(be);mm.insert(0,be)
   bb=-10**9;bv=None;al=-10**9
   for z in mm:
    v=-sr(*ap(a,b,c,d,t,z),1-t,dp-1,-10**9,-al,1)
    if v>bb:bb=v;bv=z
    if v>al:al=v
   be=bv
  except TO:break
 if be is None:be=m[0]
 s="".join(nm(q) for q in be[3])
 return s if s in legal else legal[0]
while 1:
 g=P("/game",{})
 if g.get("status")=="done":break
 while g.get("status")=="your_move":
  g=P("/move",{"game":g["game"],"move":ch(g["position"],g["legal_moves"])})
print("done",g.get("wins"),g.get("draws"),g.get("losses"))
