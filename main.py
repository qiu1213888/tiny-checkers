import json,os,urllib.request as u
U=os.environ["MAKEFUN_ENV_URL"]
N=[];J=[];W=[];K=[0]*32
for i in range(32):
 r=i//4;f=(i&3)*2+r%2
 W.append("abcdefgh"[f]+str(r+1));K[i]=(7-abs(2*r-7)-abs(2*f-7))*2
 N.append([a*4+(b-a%2)//2 if 0<=a<8 and 0<=b<8 and(b&1)==(a&1) else-1 for a,b in((r+1,f-1),(r+1,f+1),(r-1,f-1),(r-1,f+1))])
for i in range(32):J.append([(N[N[i][d]][d],N[i][d])if N[i][d]>=0 and N[N[i][d]][d]>=0 else None for d in range(4)])
class A(Exception):pass
ND=0;LIM=9;TT={};H=[]
def F(x):return "".join(W[c]for c in x[0])
def D(p):return(0,1)if p==1 else(2,3)if p==3 else(0,1,2,3)
def cap(b,s,i,pa,ca,l,ju,p):
 v=b[ju];b[ju]=0;b[i]=0;b[l]=p
 r=l//4
 if(p==1 and r==7)or(p==3 and r==0):o=[(pa+(l,),ca+(ju,))]
 else:
  o=[]
  for k in D(p):
   x=J[l][k]
   if x and b[x[1]] and(b[x[1]]<3)!=(s==1) and b[x[0]]==0:o+=cap(b,s,l,pa+(l,),ca+(ju,),x[0],x[1],p)
  if not o:o=[(pa+(l,),ca+(ju,))]
 b[l]=0;b[ju]=v;b[i]=p
 return o
def gen(b,s):
 c=[];q=[]
 for i,p in enumerate(b):
  if p==0 or(p<3)!=(s==1):continue
  for k in D(p):
   x=J[i][k]
   if x and b[x[1]] and(b[x[1]]<3)!=(s==1) and b[x[0]]==0:c+=cap(b,s,i,(i,),(),x[0],x[1],p)
   t=N[i][k]
   if t>=0 and b[t]==0:q.append(((i,t),()))
 return c or q
def do(b,m):
 p=b[m[0][0]];b[m[0][0]]=0;v=[]
 for c in m[1]:v.append(b[c]);b[c]=0
 e=m[0][-1];b[e]=p
 if p==1 and e//4==7:b[e]=2
 elif p==3 and e//4==0:b[e]=4
 return p,v
def un(b,m,p,v):
 e=m[0][-1];b[e]=0
 for c,x in zip(m[1],v):b[c]=x
 b[m[0][0]]=p
def ev(b,s):
 t=0;n=0
 for i,p in enumerate(b):
  if p==1:t+=100+(i//4)*4+(i<4)*4;n+=1
  elif p==2:t+=300+K[i];n+=1
  elif p==3:t-=100+(7-i//4)*4+(i>27)*4;n+=1
  elif p==4:t-=300+K[i];n+=1
 if n<=10:t=t*6//5
 return t*s+4
def qs(b,s,a,be,pl):
 global ND
 ND+=1
 if ND>LIM:raise A
 st=ev(b,s)
 if st>=be:return be
 if st>a:a=st
 m=gen(b,s)
 if not m:return -9999+pl
 if not m[0][1]:return a
 m.sort(key=lambda x:-len(x[1]))
 for x in m:
  p,v=do(b,x);y=-qs(b,-s,-be,-a,pl+1);un(b,x,p,v)
  if y>=be:return be
  if y>a:a=y
 return a
def ab(b,s,d,a,be,pl,nc):
 global ND
 ND+=1
 if ND>LIM:raise A
 if d<=0:return qs(b,s,a,be,pl)
 k=(bytes(b),s,nc);e=TT.get(k)
 if e and e[0]>=d:
  if e[2]==0:return e[1]
  if e[2]==1 and e[1]>=be:return e[1]
  if e[2]==2 and e[1]<=a:return e[1]
 m=gen(b,s)
 if not m:return -9999+pl
 t=e[3]if e else None
 m.sort(key=lambda x:99999 if x==t else len(x[1])*100,reverse=True)
 ao=a;best=-99999;bm=m[0]
 for x in m:
  p,v=do(b,x);z=0 if x[1] else nc+1;y=0 if z>=40 else -ab(b,-s,d-1,-be,-a,pl+1,z);un(b,x,p,v)
  if y>best:best=y;bm=x
  if y>a:a=y
  if a>=be:TT[k]=(d,best,1,bm);return best
 TT[k]=(d,best,0 if best>ao else 2,bm)
 return best
def root(b,s,d,m,best,nc):
 a=-99999;r=[]
 m.sort(key=lambda x:99999 if x==best else len(x[1])*100,reverse=True)
 for x in m:
  p,v=do(b,x);z=0 if x[1] else nc+1;y=0 if z>=40 else -ab(b,-s,d-1,-99999,-a,1,z);un(b,x,p,v);r.append((y,x))
  if y>a:a=y
 r.sort(key=lambda t:-t[0]);return r
def choose(b,s,legal,nc):
 if len(legal)<2:return legal[0]
 m=gen(b,s)
 if len(m)<2:return F(m[0])
 global ND,LIM
 n=sum(p!=0 for p in b)
 LIM=16000 if n>=20 else 26000 if n>=12 else 50000
 if abs(ev(b,1))>350:LIM//=3
 best=m[0];r=[(0,m[0])];ND=0;c0=b[:]
 if len(TT)>99999:TT.clear()
 for d in range(1,14):
  try:r=root(b,s,d,m,best,nc);best=r[0][1]
  except A:break
 b[:]=c0
 ms=0
 for y,x in r:
  if x[1]:ms=F(x);break
  p,v=do(b,x);k=bytes(b)in H;un(b,x,p,v)
  if not k:ms=F(x);break
 if not ms:ms=F(r[0][1])
 if ms not in legal:return legal[0]
 return ms
def post(p,body):
 q=u.Request(U+p,data=json.dumps(body).encode(),headers={"content-type":"application/json"})
 with u.urlopen(q) as r:return json.load(r)
if __name__=="__main__":
 n=0
 while True:
  g=post("/game",{})
  if g["status"]=="done":break
  if g["game"]!=n:H=[];n=g["game"]
  while g["status"]=="your_move":
   q=g["position"].split();b=[".bBwW".index(c)for c in q[0]];s=1 if q[1]=="b"else-1;nc=int(q[2])
   H.append(bytes(b));mv=choose(b,s,g["legal_moves"],nc)
   try:g=post("/move",{"game":g["game"],"move":mv})
   except Exception:g=post("/move",{"game":g["game"],"move":g["legal_moves"][0]})
