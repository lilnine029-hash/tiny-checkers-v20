import os,json,urllib.request as u
from functools import lru_cache
SQ=[4*(i//4)+i%4+(i//4+1)//2 for i in range(32)]
BT=[1<<s for s in SQ]
BD=sum(BT)
pc=int.bit_count
def sh(x,d):return x<<d if d>0 else x>>-d
CN=0x3198c00
IN=0x73b9dce0
Y2=BD&~0x1ff;Y4=BD&~0x3ffff;Y6=BD&~0x7ffffff
L2=BD&0x1ff;L4=BD&0x3ffff;L6=BD&0x7ffffff
H0=0xf;H7=0xf00000000
D=(4,5,-4,-5)
def pr(h,e):
 r=h
 for j in range(1,7):
  r|=((r<<4)|(r<<5)|(r>>4)|(r>>5))&BD
  if r&e:return 24-4*j
 return 0
@lru_cache(32768)
def ev(a,b,k,s):
 if s<0:a,b=b,a
 am=a&~k;bm=b&~k;ak=a&k;bk=b&k
 mn=pc(am)-pc(bm);kg=pc(ak)-pc(bk);t=pc(a|b)
 mt=100*mn+164*kg
 ps=6*(pc(a&CN)-pc(b&CN))+8*(pc(ak&IN)-pc(bk&IN))
 ps+=2*(pc(am&Y2)-pc(bm&L6))+6*(pc(am&Y4)-pc(bm&L4))+14*(pc(am&Y6)-pc(bm&L2))
 ps+=7*(pc(am&H0)-pc(bm&H7))+mt*5//(t+2)
 if t<=10:
  ps+=5*(pc(ak&CN)-pc(bk&CN))
  if mt>70 and ak:ps+=pr(ak,b)
  elif mt<-70 and bk:ps-=pr(bk,a)
 return s*(mt+ps)
def ex(a,b,k,s):
 e=BD^(a|b);c=0
 for d in D:
  p=a if d*s>0 else a&k
  q=sh(p,d)
  if q&b&sh(e,-d):return 2
  if q&e:c=1
 return c
@lru_cache(8192)
def gen(a,b,k,s):
 e=BD^(a|b);o=[]
 for d in D:
  p=a if d*s>0 else a&k
  m=sh(p,d)&b&sh(e,-d)
  while m:
   w=m&-m;m-=w
   u=sh(w,-d);v=sh(w,d)
   dfs(a^u^v,b^w,(k&~(u|w))|(v if u&k else 0),v,s,(u,v),o)
 if o:return o
 for d in D:
  p=a if d*s>0 else a&k
  t=sh(p,d)&e
  while t:
   v=t&-t;t-=v
   u=sh(v,-d);w=H7 if s>0 else H0
   o.append((b,a^u^v,(k&~u)|(v if u&k or v&w else 0),(u,v)))
 return o
def dfs(a,b,k,p,s,rt,o):
 f=0
 if p&k or not p&(H7 if s>0 else H0):
  e=BD^(a|b)
  for d in D:
   if not p&k and d*s<0:continue
   w=sh(p,d)&b;v=sh(w,d)
   if w and v&e:
    f=1
    dfs(a^p^v,b^w,(k&~(p|w))|(v if p&k else 0),v,s,rt+(v,),o)
 if not f:o.append((b,a,k|(p&(H7 if s>0 else H0)),rt))
TT={};KL={}
NN=[0];LM=[0];DP=[0];BG=[12000,18000]
class O(Exception):pass
def sr(a,b,k,s,q,h,lo,hi,p):
 NN[0]+=1
 if NN[0]>LM[0]:raise O
 if q>=40:return 0
 if h<=0:
  c=ex(a,b,k,s)
  if c==0:return -20000+p
  if c==1:return ev(a,b,k,s)
 y=(a,b,k,s,q);e=TT.get(y)
 if e and e[0]>=h and p:
  _,v,f,_=e
  if v>19000:v-=p
  elif v<-19000:v+=p
  if f==0 or (f==1 and v>=hi) or (f==-1 and v<=lo):return v
 m=gen(a,b,k,s)
 if not m:return -20000+p
 kl=KL.get(p);t=e[3] if e else None
 if len(m)>1:
  m=sorted(m,key=lambda z:(z[3]==t,z[3]==kl,b!=z[0],len(z[3])),reverse=True)
 l0=lo;bs=-30000;br=m[0][3]
 for i,z in enumerate(m):
  nb,na,nk,rt=z;cp=b!=nb;nq=0 if cp else q+1
  dh=h-1+(1 if h>0 and cp and len(m)==1 else 0)
  pm=(nk>>rt[-1])&1 and not (k>>rt[0])&1
  if i==0:v=-sr(nb,na,nk,-s,nq,dh,-hi,-lo,p+1)
  else:
   rd=1 if h>=3 and i>=3 and not cp and not pm and rt!=kl else 0
   v=-sr(nb,na,nk,-s,nq,dh-rd,-lo-1,-lo,p+1)
   if v>lo and (rd or v<hi):v=-sr(nb,na,nk,-s,nq,dh,-hi,-lo,p+1)
  if v>bs:bs,br=v,rt
  if v>lo:lo=v
  if lo>=hi:
   if not cp:KL[p]=rt
   break
 TT[y]=(h,bs+(p if bs>19000 else -p if bs<-19000 else 0),1 if bs>=hi else -1 if bs<=l0 else 0,br)
 return bs
def pick(a,b,k,s,q=0):
 if len(TT)>60000:TT.clear()
 m=gen(a,b,k,s)
 if len(m)<2:return m[0][3] if m else ()
 LM[0]=BG[0] if len(m)<4 else BG[1]
 NN[0]=0;DP[0]=0;ch=m[0][3]
 try:
  for h in range(1,36):
   v=sr(a,b,k,s,q,h,-30000,30000,0)
   g=TT.get((a,b,k,s,q))
   if g:ch=g[3]
   DP[0]=h
   if abs(v)>19000:break
 except O:pass
 return ch
NM={v:chr(97+2*(i%4)+(i//4&1))+str(i//4+1) for i,v in enumerate(BT)}
def main():
 U=os.environ['MAKEFUN_ENV_URL'].rstrip('/')
 def post(p,o):
  r=u.Request(U+p,data=json.dumps(o).encode(),headers={'Content-Type':'application/json'})
  with u.urlopen(r,timeout=8) as w:return json.load(w)
 while True:
  g=post('/game',{})
  if g.get('status')=='done':break
  TT.clear();KL.clear()
  while g.get('status')=='your_move':
   z=g['position']
   bl,wh,kk=[sum(v for c,v in zip(z,BT) if c in t) for t in ('bB','wW','BW')]
   s=1 if z[33]=='b' else -1
   a,b=(bl,wh) if s>0 else (wh,bl)
   rt=pick(a,b,kk,s,g['no_capture_plies'])
   d={'game':g['game']}
   if rt:
    d['move']=''.join(NM[v] for v in rt);g=post('/move',d)
   else:g=post('/resign',d)
if __name__=='__main__':main()
