import json,os,sys,urllib.request as u
E=os.getenv("MAKEFUN_ENV_URL") or sys.exit()
D=((1,-1),(1,1),(-1,-1),(-1,1));LIM=9;N=0;T={};K=[0]*13;H=[0]*1024
def S(r,f):return r*4+(f>>1) if 0<=r<8 and 0<=f<8 and (r+f)%2==0 else -1
def O(m,d):m.sort(key=lambda x:(-len(x[1]),x!=K[d],-H[x[0][0]<<5|x[0][-1]]))
def G(m,x):m.remove(x);m.insert(0,x)
MV=[[] for _ in range(32)];JP=[[] for _ in range(32)]
for s in range(32):
 r=s>>2;f=(s&3)*2+(r&1)
 for d,(dr,df) in enumerate(D):
  t=S(r+dr,f+df)
  if t>=0:MV[s].append((t,d))
  m=t;l=S(r+2*dr,f+2*df)
  if m>=0 and l>=0:JP[s].append((m,l,d))
W=bytes((95,107,128,118,100,107,100,108,111,95,92,85,82,92,86,94,151,163,179,187,143,192,215,190,161,192,199,190,169,160,185,190,111,224,138,170,255,209,197,159,116,180,176,91,255,121,103,214,201,183,199,239,163,212,255,255,181,212,255,255,207,241,255,210))
MR=[31-4*(s>>2)-(s&3)for s in range(32)]
class AB(Exception):pass
def _j(w,s,p,path,caps,out,sd):
 en=(3-2*sd,4-2*sd);mv=0
 for m,l,d in JP[s]:
  if w[m] in en and w[l]==0 and (p%2==0 or D[d][0]==1-2*(p>2)):
   q=w[m];w[m]=0;w[s]=0;w[l]=p;r=l>>2
   if p%2 and r==7*(p==1):out.append((path+(l,),caps+(m,)))
   else:_j(w,l,p,path+(l,),caps+(m,),out,sd)
   w[m]=q;w[s]=p;w[l]=0;mv=1
 if not mv and len(path)>1:out.append((path,caps))
def gen(b,sd):
 w=bytearray(b);out=[];st=[]
 for s in range(32):
  p=w[s]
  if p and (p-1)//2==sd:
   _j(w,s,p,(s,),(),out,sd)
   for t,d in MV[s]:
    if w[t]==0 and (p%2==0 or D[d][0]==1-2*(p>2)):st.append(((s,t),()))
 return out if out else st
def apply(b,mv):
 w=bytearray(b);path,caps=mv;p=w[path[0]];w[path[0]]=0
 for c in caps:w[c]=0
 r=path[-1]>>2
 if p%2 and r==7*(p==1):p+=1
 w[path[-1]]=p
 return bytes(w)
def ev(b,sd,nc):
 m=0;e=0;n=0
 for i,p in enumerate(b):
  if p:
   n+=1;c=min(i,MR[i]);k=(1-p%2)<<5;q=1-2*(p>2);m+=q*W[c+k];e+=q*W[c+16+k]
 if sd:m,e=-m,-e
 w=max(0,min(8,14-n))*2
 s=(m*(16-w)+e*w)>>4
 if s:
  g=s//abs(s)
  if n<=10:s+=(12-n)*2*g
  if nc>24:s-=(nc-24)*2*g
 return s
def C(nc):
 global N;N+=1
 if N>LIM:raise AB
 return nc>=40
def qs(b,sd,al,be,pl,nc):
 if C(nc):return 0
 c=gen(b,sd)
 if not c:return -9000+pl
 s=ev(b,sd,nc)
 if not c[0][1]:return be if s>=be else max(al,s)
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
 for i,m in enumerate(mv):
  a=-al-1 if i else -be;z=-al
  v=-sr(apply(b,m),1-sd,d-1,a,z,pl+1,0 if m[1] else nc+1)
  if i and al<v<be:v=-sr(apply(b,m),1-sd,d-1,-be,-al,pl+1,0 if m[1] else nc+1)
  if v>best:best=v;bm=m
  if v>al:al=v;fl=0
  if al>=be:
   if not m[1]:K[d]=m;H[m[0][0]<<5|m[0][-1]]+=d*d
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
def ms(mv):return "".join(chr(97+(s&3)*2+((s>>2)&1))+str(s//4+1) for s in mv[0])
def main():
 global LIM
 while True:
  g=post("/game",{})
  if g["status"]=="done":break
  while g["status"]=="your_move":
   sd=0 if g["colour"]=="black" else 1
   p=g["plies"];LIM=30000 if p<120 else 18000 if p<220 else 9000
   b,nc=parse(g["position"])
   m=root(b,sd,nc)
   g=post("/move",{"game":g["game"],"move":ms(m)})
if __name__=="__main__":main()
