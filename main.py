import os,json,time
from urllib.request import*
R=[(s//4,2*(s%4)+1-(s//4)%2) for s in range(32)]
I={rc:s for s,rc in enumerate(R)}
J=[[(I[r+dr,c+dc],I[r+2*dr,c+2*dc])for dr in(1,-1)for dc in(1,-1)if(r+2*dr,c+2*dc)in I]for r,c in R]
MD={(s,l):a for s in range(32)for a,l in J[s]}
def _st(ds):return[[I[(r+d,c+e)]for d in ds for e in(1,-1)if(r+d,c+e)in I]for r,c in R]
W1,W2,W3=_st((1,)),_st((-1,)),_st((1,-1))
M=1e7;BUD=26000;N=[0];TT={};TB=[0];CB=[0,0,3,6,6,3,0,0]
def pv(v,s):
 r,c=R[s];t=7-abs(2*r-7)-abs(2*c-7)
 if v==1:return 100+7*r+CB[c]+12*(r==0)+(r>4)*(r-4)*6
 if v==3:return -100-7*(7-r)-CB[c]-12*(r==7)-(r<3)*(3-r)*6
 return 300+2*t if v==2 else -300-2*t
PV=[[pv(v,s)for s in range(32)]for v in range(5)]
def ev(B):
 s=sum(PV[v][i] for i,v in enumerate(B) if v)
 for i,v in enumerate(B):
  if v%2 and any(B[n]and(B[n]-v)%4>1 and any(m==i and not B[a] for m,a in J[n])for n in W3[i]):s+=(v-2)*14
 return s+s*(B.count(0)-8)//48
def caps(B,s,v,path,out):
 for a,l in J[s]:
  if B[l]==0 and B[a]and(B[a]<3)!=(v<3)and(v%2==0 or(l>s)==(v==1)):
   w=B[a];cr=v%2 and R[l][0]==7*(v==1)
   B[a]=0;B[s]=0;B[l]=v+1 if cr else v;path.append(l)
   if cr:out.append(tuple(path))
   else:
    n=len(out);caps(B,l,B[l],path,out)
    if len(out)==n:out.append(tuple(path))
   path.pop();B[s]=v;B[a]=w;B[l]=0
def gen(B,sd):
 out=[];q=[]
 for s in range(32):
  v=B[s]
  if v and (v<3)==(sd==0):
   caps(B,s,v,[s],out)
   for t in(W1 if v==1 else W2 if v==3 else W3)[s]:
    if B[t]==0:q.append((s,t))
 return(out,True)if out else(q,False)
def ap(B,mv):
 B=B[:];s=mv[0];v=B[s];B[s]=0;cp=False
 for t in mv[1:]:
  r0,c0=R[s];r1,c1=R[t]
  if abs(r1-r0)==2:B[I[((r0+r1)//2,(c0+c1)//2)]]=0;cp=True
  s=t
 if v%2 and R[s][0]==7*(v==1):v+=1
 B[s]=v;return B,cp
def ok_(B,m):
 s=0
 for x,y in zip(m,m[1:]):
  a=MD.get((x,y))
  if a is not None:s+=abs(PV[B[a]][a])
 return s
def Q(B,sd,hc,a,b,p):
 if hc>=40:return 0
 N[0]+=1
 ms,ic=gen(B,sd)
 if not ms:return -M+p
 if not ic or N[0]>2*BUD:return ev(B)*(1-2*sd)
 ms.sort(key=lambda m:-ok_(B,m))
 best=-M
 for m in ms:
  B2,cp=ap(B,m);v=-Q(B2,1-sd,0,-b,-a,p+1)
  if v>best:best=v
  if v>a:a=v
  if a>=b:break
 return best
def S(B,sd,d,hc,a,b,p):
 if hc>=40:return 0
 N[0]+=1
 if d<=0 or N[0]>BUD:return Q(B,sd,hc,a,b,p)
 k=(bytes(B),sd);e=TT.get(k)
 if e and e[0]>=d:
  if e[2]==0:return e[1]
  if e[2]==1:a=max(a,e[1])
  else:b=min(b,e[1])
  if a>=b:return e[1]
 ms,ic=gen(B,sd)
 if not ms:return -M+p
 tm=e[3]if e and len(e)>3 else None
 ms.sort(key=lambda m:(m!=tm,-ok_(B,m)))
 ao=a;best=-M;bm=None;f=1
 for m in ms:
  B2,cp=ap(B,m);h=0 if cp else hc+1
  if f:v=-S(B2,1-sd,d-1,h,-b,-a,p+1)
  else:
   v=-S(B2,1-sd,d-1,h,-a-1,-a,p+1)
   if a<v<b:v=-S(B2,1-sd,d-1,h,-b,-a,p+1)
  f=0
  if v>best:best=v;bm=m
  if v>a:a=v
  if a>=b:break
 TT[k]=(d,best,2 if best<=ao else 1 if best>=b else 0,bm)
 return best
def root(B,sd,hc=0):
 global BUD
 ms,ic=gen(B,sd)
 if len(ms)<=1:return ms[0]if ms else None
 BUD=26000-(TB[0]>1.3e7)*15000-(TB[0]>2e7)*6000
 N[0]=0;bm=ms[0]
 for d in range(1,32):
  a=-M;cb=bm;done=True
  ms.sort(key=lambda m:m!=bm)
  for m in ms:
   B2,cp=ap(B,m);v=-S(B2,1-sd,d-1,0 if cp else hc+1,-M,-a,1)
   if N[0]>BUD:done=False;break
   if v>a:a=v;cb=m
  if done:bm=cb
  if N[0]>BUD:break
 TB[0]+=N[0]
 return bm
def mstr(m):return "".join(chr(103-2*(s%4)+(s//4&1))+str(s//4+1)for s in m)
def rq(u,o=None):
 try:
  q=Request(u,data=json.dumps(o).encode(),headers={"Content-Type":"application/json"})
  with urlopen(q,timeout=30)as f:return json.loads(f.read()or b"0")
 except Exception:return None
def play(env):
 while True:
  st=rq(env+"/game",{})
  if not st:time.sleep(.3);continue
  if st.get("status")=="done":return
  while st and st.get("status")=="your_move":
   p=st["position"].split();B=[0]*32
   for o,ch in enumerate(p[0]):B[o-2*(o%4)+3]=".bBwW".find(ch)
   m=root(B,p[1]!="b",int(p[2]))
   ms=mstr(m)if m else""
   lm=st["legal_moves"]
   if ms not in lm:ms=lm[0]
   st=rq(env+"/move",{"game":st["game"],"move":ms})
   if not st:st=rq(env+"/game",{})
if __name__=="__main__":
 env=os.getenv("MAKEFUN_ENV_URL","")
 if env:play(env)
