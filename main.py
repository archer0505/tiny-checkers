import json,os,urllib.request as U
E=os.environ.get("MAKEFUN_ENV_URL","")
N=[]
for i in range(32):
 r,c=i//4,i%4;f=2*c+r%2;w=[]
 for dr,df in((1,-1),(1,1),(-1,-1),(-1,1)):
  rr,ff=r+dr,f+df
  w.append(4*rr+(ff-rr%2)//2 if 0<=rr<8 and 0<=ff<8 else-1)
 N.append(w)
MP=[];KP=[]
for i in range(32):
 r,c=i//4,i%4;f=2*c+r%2
 MP.append(100+(0,3,6,10,15,22,32,0)[r]+(6 if 2<=f<=5 else 0)+(5 if r==0 else 0))
 KP.append(165+(8 if 2<=f<=5 and 2<=r<=5 else 0))
EV={1:MP,2:KP,-1:[-MP[31-i]for i in range(32)],-2:[-KP[31-i]for i in range(32)]}
def jumps(b,s,i,p,path,cp,out):
 found=0
 for d in(0,1,2,3)if p*p==4 else(0,1)if s>0 else(2,3):
  j=N[i][d]
  if j<0:continue
  k=N[j][d]
  if k>=0 and b[j]*s<0 and b[k]==0:
   found=1;q=b[j];b[i]=0;b[j]=0;b[k]=p
   if abs(p)==1 and k//4==(7 if s>0 else 0):out.append((path[0],k,tuple(cp+[j]),tuple(path+[k])))
   else:jumps(b,s,k,p,path+[k],cp+[j],out)
   b[i]=p;b[j]=q;b[k]=0
 if not found and cp:out.append((path[0],i,tuple(cp),tuple(path)))
def moves(b,s,own):
 caps=[];quiet=[]
 for i in own:
  p=b[i];jumped=0
  for d in(0,1,2,3)if p*p==4 else(0,1)if s>0 else(2,3):
   j=N[i][d]
   if j<0:continue
   if b[j]*s<0:
    k=N[j][d]
    if k>=0 and b[k]==0 and not jumped:jumped=1;jumps(b,s,i,p,[i],[],caps)
   elif b[j]==0 and not caps:quiet.append((i,j,(),(i,j)))
 return caps or quiet
def apply(b,m,s,own,opp,t,n):
 b=b[:];src,dst,cp,path=m;p=b[src];b[src]=0;t-=EV[p][src]
 for j in cp:t-=EV[b[j]][j];b[j]=0
 if abs(p)==1 and dst//4==(7 if s>0 else 0):p=2*s
 b[dst]=p;t+=EV[p][dst]
 return b,[i for i in opp if i not in cp],[dst if i==src else i for i in own],t,n-len(cp)
TT={};KILL=[None]*64;nodes=0;B=38000
class Out(Exception):pass
def search(b,s,own,opp,t,n,depth,alpha,beta,nc,ply):
 global nodes;nodes+=1
 if nodes>B:raise Out
 if nc>=40:return 0
 ms=moves(b,s,own)
 if not ms:return-100000+ply
 if depth<=0 and not ms[0][2]:return s*t*(56-n)//32
 key=None;ttm=None
 if depth>=2:
  key=(tuple(b),s,nc>=30)
  e=TT.get(key)
  if e and e[0]>=depth:
   if e[2]==0:return e[1]
   if e[2]==1:alpha=max(alpha,e[1])
   else:beta=min(beta,e[1])
   if alpha>=beta:return e[1]
  if e:ttm=e[3]
 def score(m):
  v=sum(165 if abs(b[j])==2 else 100 for j in m[2])
  if abs(b[m[0]])==1 and m[1]//4==(7 if s>0 else 0):v+=60
  return v+(10000 if m==ttm else 6000 if m==KILL[ply] else 0)
 ms.sort(key=score,reverse=True)
 best=-10**9;bm=ms[0];a0=alpha
 for ix,m in enumerate(ms):
  b2,o2,p2,t2,n2=apply(b,m,s,own,opp,t,n);q=0 if m[2]else nc+1
  if ix and depth>1:
   v=-search(b2,-s,o2,p2,t2,n2,depth-1,-alpha-1,-alpha,q,ply+1)
   if alpha<v<beta:v=-search(b2,-s,o2,p2,t2,n2,depth-1,-beta,-alpha,q,ply+1)
  else:v=-search(b2,-s,o2,p2,t2,n2,depth-1,-beta,-alpha,q,ply+1)
  if v>best:best,bm=v,m
  if v>alpha:alpha=v
  if alpha>=beta:
   if not m[2]:KILL[ply]=m
   break
 if key is not None:
  TT[key]=(depth,best,0 if a0<best<beta else 1 if best>=beta else 2,bm)
 return best
def choose(b,s,nc):
 own=[i for i,p in enumerate(b)if p*s>0];opp=[i for i,p in enumerate(b)if p*s<0]
 ms=moves(b,s,own)
 if len(ms)==1:return ms[0]
 t=sum(EV[p][i]for i,p in enumerate(b)if p);n=len(own)+len(opp)
 global nodes,KILL;nodes=0;TT.clear();KILL=[None]*64
 best=ms[0]
 for depth in range(1,16):
  try:
   alpha=-10**9;cur=best
   for m in ms:
    b2,o2,p2,t2,n2=apply(b,m,s,own,opp,t,n)
    v=-search(b2,-s,o2,p2,t2,n2,depth-1,-10**9,-alpha,0 if m[2]else nc+1,1)
    if v>alpha:alpha,cur=v,m
   best=cur
   ms.sort(key=lambda m:m!=best)
  except Out:break
 return best
def name(i):
 r=i//4;return"abcdefgh"[2*(i%4)+r%2]+str(r+1)
def post(p,d):
 q=U.Request(E+p,data=json.dumps(d).encode(),headers={"content-type":"application/json"})
 with U.urlopen(q)as r:return json.load(r)
if __name__=="__main__":
 while True:
  g=post("/game",{})
  if g["status"]=="done":break
  while g["status"]=="your_move":
   pos=g["position"].split();b=[{".":0,"b":1,"B":2,"w":-1,"W":-2}[c]for c in pos[0]]
   s=1 if pos[1]=="b"else-1
   m=choose(b,s,int(pos[2]))
   mv="".join(name(i)for i in m[3])
   if mv not in g["legal_moves"]:mv=g["legal_moves"][0]
   g=post("/move",{"game":g["game"],"move":mv})
