import json,os,urllib.request as u
E=os.environ.get("MAKEFUN_ENV_URL") or exit()
R=[i//4 for i in range(32)]
C=[(i%4)*2+R[i]%2 for i in range(32)]
I={(R[i],C[i]):i for i in range(32)}
M=[[I.get((R[s]+a,C[s]+b),-1)for a in(1,-1)for b in(-1,1)]for s in range(32)]
A=[100+6*R[s]+4*(s%4%3>0)+6*(s in(0,3))+6*(s>=20)for s in range(32)]
B=[175+6*(s%4%3>0)-4*(C[s] in(0,7)or R[s] in(0,7))for s in range(32)]
D=A[::-1]
N=[0];T={};BD=20000;K=[0]*64;H={}
def jp(st,sd,s,k,cp,pa,out):
 oc=sum(st);op=st[2-2*sd]|st[3-2*sd]
 f=False
 for d in((0,1,2,3)if k else(0,1)if sd==0 else(2,3)):
  m=M[s][d];t=M[m][d] if m>=0 else-1
  if m<0 or t<0 or not(op>>m)&1 or(oc>>t)&1:continue
  if not k and R[t]==7-7*sd:out.append((pa+(s,t),cp|(1<<m)));f=True;continue
  q=ap(st,sd,((s,t),1<<m));n=len(out)
  jp(q,sd,t,k,cp|(1<<m),pa+(s,),out)
  if len(out)>n:f=True
 if not f and cp:out.append((pa+(s,),cp))
def gc(st,sd):
 m,n=st[2*sd:2*sd+2]
 out=[];w=m|n
 while w:
  l=w&-w;w^=l;s=l.bit_length()-1;jp(st,sd,s,(n>>s)&1,0,(),out)
 return out
def gm(st,sd):
 o=gc(st,sd)
 if o:return o
 oc=sum(st);out=[];m,n=st[2*sd:2*sd+2]
 w=m|n
 while w:
  l=w&-w;w^=l;s=l.bit_length()-1
  for d in((0,1,2,3)if(n>>s)&1 else(0,1)if sd==0 else(2,3)):
   t=M[s][d]
   if t>=0 and not(oc>>t)&1:out.append(((s,t),0))
 return out
def ap(st,sd,mv):
 pa,cp=mv;s,t=pa[0],pa[-1];L=list(st);o=2*sd
 if(L[o+1]>>s)&1:L[o+1]=L[o+1]^1<<s|1<<t
 else:
  L[o]^=1<<s
  if R[t]==7-7*sd:L[o+1]|=1<<t
  else:L[o]|=1<<t
 L[2-o]&=~cp;L[3-o]&=~cp
 return tuple(L)
def eg(x,s):
 d=99
 while x:
  l=x&-x;x^=l;q=l.bit_length()-1;d=min(d,abs(R[q]-R[s])+abs(C[q]-C[s]))
 return(14-d)*4+12*(R[s] in(0,7)or C[s] in(0,7))
def ev(st,sd):
 v=0;n=0;Y=0;K=[0]*4;S=[0]*4;oc=sum(st)
 for j,(x,t,g) in enumerate(zip(st,(A,B,D,B),(1,1,-1,-1))):
  while x:
   l=x&-x;x^=l;s=l.bit_length()-1;v+=g*t[s];n+=1;K[j]+=1;S[j]=s
   if j%2:
    for d in range(4):
     q=M[s][d]
     if q>=0 and not(oc>>q)&1:Y+=g
 v+=v//8 if n<=12 else v//16 if n<=18 else 0
 v+=Y*3
 if n<=10 and K[0]+K[2]==0:
  if K[3]==1 and K[1]>1:v+=eg(st[1],S[3])
  if K[1]==1 and K[3]>1:v-=eg(st[3],S[1])
 return v if sd==0 else -v
def sr(st,sd,dp,al,be,pl):
 N[0]+=1
 if N[0]>=BD:return 0
 en=T.get((st,sd,dp))if dp>0 else 0;tm=0
 if en:
  s,fl,tm=en
  if fl==0 or(fl==1 and s>=be)or(fl==2 and s<=al):return s
 if dp<=0:
  v=ev(st,sd)
  if v>=be:return be
  if v>al:al=v
  mv=gc(st,sd)
  if not mv:return al
  bs=al
 else:
  mv=gm(st,sd)
  if not mv:return-100000+pl
  bs=-10**9
 mv.sort(key=lambda m:-(m==tm)*10000-m[1].bit_count()*100-(K[pl]==(k:=m[0][0]*32+m[0][-1]))*500-min(H.get(k,0),500))
 bm=None;x=al
 for i,m in enumerate(mv):
  s=-sr(ap(st,sd,m),1-sd,dp-1,-x-1 if i else-be,-x,pl+1)
  if i and x<s<be:s=-sr(ap(st,sd,m),1-sd,dp-1,-be,-x,pl+1)
  if N[0]>=BD:return 0
  if s>bs:bs=s;bm=m
  if s>x:x=s
  if x>=be:
   if not m[1]:K[pl]=k=m[0][0]*32+m[0][-1];H[k]=H.get(k,0)+dp*dp
   break
 if dp>0 and len(T)<99999:T[(st,sd,dp)]=(bs,(bs>=be)+2*(bs<=al),bm)
 return bs
def ch(pos,legal):
 lm=[]
 for m in legal:
  q=[I[(int(d)-1,ord(c)-97)] for c,d in zip(m[::2],m[1::2])];cp=0
  for a,b in zip(q,q[1:]):
   if abs(R[b]-R[a])==2:cp|=1<<I[((R[a]+R[b])//2,(C[a]+C[b])//2)]
  lm.append((tuple(q),cp))
 if len(lm)==1:return legal[0]
 L=[0]*4;p=pos.split()
 for i,v in enumerate(p[0]):
  if v!='.':L['bBwW'.index(v)]|=1<<i
 st=tuple(L);sd=0 if p[1]=='b' else 1;N[0]=0;K[:]=[0]*64;T.clear();H.clear();best=lm[0]
 for dp in range(1,13):
  z=None;x=-10**9;mv=list(lm);mv.sort(key=lambda m:m!=best)
  for m in mv:
   s=-sr(ap(st,sd,m),1-sd,dp-1,-10**9,-x,1)
   if N[0]>=BD:break
   if s>x:x=s;z=m
  if N[0]>=BD or z is None:break
  best=z
 return ''.join(chr(97+C[s])+str(R[s]+1) for s in best[0])
def post(p,b):
 try:return json.load(u.urlopen(u.Request(E+p,data=json.dumps(b).encode())))
 except Exception:return{"_err":1}
g={}
while g.get("status")!="done":
 g=post("/game",{})
 while g.get("status")=="your_move":
  h=post("/move",{"game":g["game"],"move":ch(g["position"],g["legal_moves"])})
  if "_err" in h:h=post("/move",{"game":g["game"],"move":g["legal_moves"][0]})
  g=h
