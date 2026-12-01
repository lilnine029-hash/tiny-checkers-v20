import os,json,urllib.request as u
def cr(i):r=i//4;return (i%4)*2+(r&1),r
SP=[[] for _ in range(32)];JP=[[] for _ in SP]
for i in range(32):
 x,y=cr(i)
 for dx,dy in ((-1,-1),(1,-1),(-1,1),(1,1)):
  nx,ny=x+dx,y+dy
  if 0<=nx<8 and 0<=ny<8:SP[i].append(ny*4+nx//2)
  nx,ny=x+2*dx,y+2*dy
  if 0<=nx<8 and 0<=ny<8:JP[i].append((ny*4+nx//2,(y+dy)*4+(x+dx)//2))
QM={};JM={}
for v in (1,2,-1,-2):
 QM[v]=[[j for j in SP[i] if abs(v)==2 or (j-i)*v>0] for i in range(32)]
 JM[v]=[[(k,m) for k,m in JP[i] if abs(v)==2 or (k-i)*v>0] for i in range(32)]
def cp(b,i,d,pth,tk,out):
 v=b[i];hit=0
 for k,m in JM[v][i]:
  w=b[m]
  if w*d<0 and not b[k]:
   hit=1;b[m]=b[i]=0;b[k]=v
   q=pth+(k,);s=tk+(m,)
   if v==d and k//4==7*(d>0):out.append((q,s))
   else:cp(b,k,d,q,s,out)
   b[k]=0;b[i]=v;b[m]=w
 if not hit and tk:out.append((pth,tk))
def gn(b,d,leaf=False):
 out=[];own=[]
 for i,v in enumerate(b):
  if v*d>0:
   own.append((i,v));cp(b,i,d,(i,),(),out)
 if out:return out
 for i,v in own:
  for j in QM[v][i]:
   if not b[j]:
    if leaf:return True
    out.append(((i,j),()))
 return out
def ap(b,m):
 p,t=m;n=b[:];v=n[p[0]];n[p[0]]=0
 for c in t:n[c]=0
 r=p[-1]//4
 n[p[-1]]=v+(v==1 and r==7)-(v==-1 and r==0)
 return n
PS=[]
for i in range(32):
 x,y=cr(i);c=min(x,7-x,y,7-y);k=290+5*c
 PS.append((0,100+4*y+3*c+7*(y==0),k,-k,-128+4*y-3*c-7*(y==7)))
def ev(b):return sum(p[v] for p,v in zip(PS,b))
DS=[[max(abs(cr(i)[0]-cr(j)[0]),abs(cr(i)[1]-cr(j)[1])) for j in range(32)] for i in range(32)]
def eg(b,e):
 if abs(e)<90:return e
 a=[i for i,v in enumerate(b) if v*e>0];c=[i for i,v in enumerate(b) if v*e<0]
 if len(a)+len(c)>8 or not c:return e
 q=sum(min(DS[i][j] for i in a) for j in c)+sum(min(DS[i][j] for j in c) for i in a)
 return e-3*q*(e>0 or -1)
TT={};HS={};KL={};NN=0
class X(Exception):pass
def sc(b,d,h,al,be,ply,e=None):
 global NN
 if e is None:e=ev(b)
 NN+=1
 if NN>LIM:raise X
 h=max(h,0)
 k=(tuple(b),d);t=TT.get(k);old=al
 if t and t[0]>=h and ply:
  _,v,f,_=t
  if f==0 or f==1 and v>=be or f==2 and v<=al:return v
 m=gn(b,d,not h)
 if not m:return -10000
 if m is True:return d*eg(b,e)
 cap=bool(m[0][1])
 if not h and not cap:return d*eg(b,e)
 kl=KL.get(ply);tm=t[3] if t else None
 def rank(x):
  if x==tm:return 10000000
  if cap:return 10000+sum(100+190*(abs(b[i])==2) for i in x[1])
  return (100000 if x==kl else 0)+HS.get((d,x),0)
 if len(m)>1:m.sort(key=rank,reverse=True)
 v=-20000;bm=m[0]
 for i,x in enumerate(m):
  n=ap(b,x);j=h-1
  p,t2=x;u,z=p[0],p[-1];ee=e-PS[u][b[u]]+PS[z][n[z]]
  for y in t2:ee-=PS[y][b[y]]
  if not i:s=-sc(n,-d,j,-be,-al,ply+1,ee)
  else:
   r=int(h>=3 and i>=3 and not cap and x!=kl and b[u]==n[z])
   s=-sc(n,-d,j-r,-al-1,-al,ply+1,ee)
   if r and s>al:s=-sc(n,-d,j,-al-1,-al,ply+1,ee)
   if al<s<be:s=-sc(n,-d,j,-be,-al,ply+1,ee)
  if s>v:v=s;bm=x
  if s>al:al=s
  if al>=be:
   if not cap:
    KL[ply]=x;q=min(128,h*h)
    for mv in m[:i+1]:
     y=(d,mv);v0=HS.get(y,0);b0=q if mv==x else -q
     HS[y]=v0+b0-abs(b0)*v0//1024
   break
 if not t or h>=t[0]:TT[k]=(h,v,1 if v>=be else 2 if v<=old else 0,bm)
 return v
def pk(b,d):
 global NN,DP,LIM
 NN=DP=0;TT.clear();HS.clear();KL.clear()
 m=gn(b,d)
 if len(m)<2:return m[0] if m else None
 LIM=(8000,12000,16000,18000)[sum(len(m)>=x for x in (4,7,10))]
 bm=m[0];k=(tuple(b),d)
 try:
  for h in range(1,20):
   v=sc(b,d,h,-20000,20000,0);bm=TT[k][3];DP=h
   if abs(v)>=10000:break
 except X:pass
 return bm
def sn(i):x,y=cr(i);return chr(97+x)+str(y+1)
def parse(s):p={'b':1,'B':2,'w':-1,'W':-2,'.':0};return [p[c] for c in s[:32]],1 if s[33]=='b' else -1
def main():
 U=os.getenv('MAKEFUN_ENV_URL').rstrip('/')
 def post(p,o):q=u.Request(U+p,data=json.dumps(o).encode(),headers={'Content-Type':'application/json'});return json.load(u.urlopen(q,timeout=8))
 while True:
  g=post('/game',{})
  if g.get('status')=='done':break
  while g.get('status')=='your_move':
   b,d=parse(g['position']);m=pk(b,d)
   if not m:g=post('/resign',{'game':g['game']});break
   g=post('/move',{'game':g['game'],'move':''.join(sn(i) for i in m[0])})
if __name__=='__main__':main()
