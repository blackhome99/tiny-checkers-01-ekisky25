import json,os,sys,urllib.request as u
E=os.environ.get("MAKEFUN_ENV_URL") or sys.exit("no env")
D=((1,-1),(1,1),(-1,-1),(-1,1));LIM=9;N=0;T={};K=[0]*13;H=[0]*1024
def S(r,f):return r*4+(f>>1) if 0<=r<8 and 0<=f<8 and (r+f)%2==0 else -1
def O(m,d):m.sort(key=lambda x:(-len(x[1]),x!=K[d],-H[x[0][0]*32+x[0][-1]]))
def G(m,x):m.remove(x);m.insert(0,x)
MV=[[] for _ in range(32)];JP=[[] for _ in range(32)]
for s in range(32):
 r=s>>2;f=(s&3)*2+(r&1)
 for d,(dr,df) in enumerate(D):
  t=S(r+dr,f+df)
  if t>=0:MV[s].append((t,d))
  m=t;l=S(r+2*dr,f+2*df)
  if m>=0 and l>=0:JP[s].append((m,l,d))
BM=[0]*32;BK=[0]*32
for s in range(32):
 r=s>>2;f=(s&3)*2+(r&1);c=3-abs(f-3)
 BM[s]=100+6*r+2*c+6*(r==0)
 BK[s]=200+2*c+6-2*abs(r-3)
class AB(Exception):pass
def _j(w,s,p,path,caps,out,sd):
 en=(3,4) if sd==0 else (1,2);mv=0
 for m,l,d in JP[s]:
  if w[m] in en and w[l]==0 and (p%2==0 or D[d][0]==(1 if p<3 else -1)):
   q=w[m];w[m]=0;w[s]=0;w[l]=p;r=l>>2
   if p%2 and r==(7 if p==1 else 0):out.append((path+(l,),caps+(m,)))
   else:_j(w,l,p,path+(l,),caps+(m,),out,sd)
   w[m]=q;w[s]=p;w[l]=0;mv=1
 if not mv and len(path)>1:out.append((path,caps))
def jumps(b,sd):
 w=bytearray(b);out=[]
 for s in range(32):
  p=w[s]
  if p and (p-1)//2==sd:_j(w,s,p,(s,),(),out,sd)
 return out
def steps(b,sd):
 out=[]
 for s in range(32):
  p=b[s]
  if p and (p-1)//2==sd:
   for t,d in MV[s]:
    if b[t]==0 and (p%2==0 or D[d][0]==(1 if p<3 else -1)):out.append(((s,t),()))
 return out
def gen(b,sd):
 c=jumps(b,sd)
 return c if c else steps(b,sd)
def apply(b,mv):
 w=bytearray(b);path,caps=mv;p=w[path[0]];w[path[0]]=0
 for c in caps:w[c]=0
 r=path[-1]>>2
 if p==1 and r==7:p=2
 elif p==3 and r==0:p=4
 w[path[-1]]=p
 return bytes(w)
def ev(b,sd,nc):
 s=0;n=0
 for i,p in enumerate(b):
  if p:
   n+=1;j=i if p<3 else (7-(i>>2))*4+3-(i&3);v=BM[j] if p%2 else BK[j];s+=v if p<3 else -v
 if sd:s=-s
 if n<=10 and s:s+=(12-n)*2*s//abs(s)
 if nc>24 and s:s-=(nc-24)*2*s//abs(s)
 return s
def C(nc):
 global N;N+=1
 if N>LIM:raise AB
 return nc>=40
def qs(b,sd,al,be,pl,nc):
 if C(nc):return 0
 c=jumps(b,sd)
 if not c:
  if not steps(b,sd):return -9000+pl
  s=ev(b,sd,nc)
  return be if s>=be else max(al,s)
 s=ev(b,sd,nc)
 if s>=be:return be
 if s>al:al=s
 for mv in c:
  v=-qs(apply(b,mv),1-sd,-be,-al,pl+1,0)
  if v>=be:return be
  if v>al:al=v
 return al
def sr(b,sd,d,al,be,pl,nc):
 if C(nc):return 0
 if d<=0:return qs(b,sd,al,be,pl,nc)
 mv=gen(b,sd)
 if not mv:return -9000+pl
 k=(b,sd,nc);e=T.get(k)
 if e and e[0]>=d:
  _,v,fl,bm=e
  if fl==0:return v
  if fl==1 and v>al:al=v
  elif fl==2 and v<be:be=v
  if al>=be:return v
 O(mv,d)
 if e and e[3] in mv:G(mv,e[3])
 best=-99999;bm=mv[0];fl=2
 for m in mv:
  v=-sr(apply(b,m),1-sd,d-1,-be,-al,pl+1,0 if m[1] else nc+1)
  if v>best:best=v;bm=m
  if v>al:al=v;fl=0
  if al>=be:
   if not m[1]:K[d]=m;H[m[0][0]*32+m[0][-1]]+=d*d
   fl=1;break
 T[k]=(d,best,fl,bm)
 if len(T)>2e5:T.clear()
 return best
def root(b,sd,nc):
 global N
 mv=gen(b,sd)
 if len(mv)==1:return mv[0]
 O(mv,0)
 best=mv[0];N=0;H[:]=[0]*1024
 for d in range(1,13):
  try:
   cur=None;bv=al=-99999
   for m in mv:
    v=-sr(apply(b,m),1-sd,d-1,-99999,-al,1,0 if m[1] else nc+1)
    if v>bv:bv=v;cur=m
    if v>al:al=v
   best=cur;G(mv,cur)
  except AB:break
 return best
def post(p,body):
 req=u.Request(E+p,data=json.dumps(body).encode(),headers={"content-type":"application/json"})
 try:
  with u.urlopen(req) as r:return json.load(r)
 except Exception as e:sys.exit(p+":"+str(e))
def parse(p):
 f=p.split();return bytes(map('.bBwW'.index,f[0])),int(f[2])
def ms(mv):return "".join(chr(97+(s&3)*2+((s>>2)&1))+str((s>>2)+1) for s in mv[0])
def main():
 global LIM
 while True:
  g=post("/game",{})
  if g["status"]=="done":break
  while g["status"]=="your_move":
   sd=0 if g["colour"]=="black" else 1
   p=g["plies"];LIM=36000 if p<120 else 22000 if p<220 else 11000
   b,nc=parse(g["position"])
   m=root(b,sd,nc)
   g=post("/move",{"game":g["game"],"move":ms(m)})
  print(g['game'],g['outcome'],file=sys.stderr)
 print("done",file=sys.stderr)
if __name__=="__main__":main()
