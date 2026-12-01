import json,os,sys,urllib.request as u
E=os.environ.get("MAKEFUN_ENV_URL") or sys.exit("no env")
F="abcdefgh"
S=[-1]*128;J=[-1]*128
for q in range(32):
 r=q//4;f=q%4*2+r%2
 for d in range(4):
  dr=1 if d<2 else -1;df=-1 if d%2==0 else 1;a=r+dr;b=f+df
  if 0<=a<8 and 0<=b<8:S[q*4+d]=a*4+b//2
  a+=dr;b+=df
  if 0<=a<8 and 0<=b<8:J[q*4+d]=a*4+b//2
A=[0,0,2,4,7,11,16,0];MN=[0]*32;KG=[0]*32
for q in range(32):
 r=q//4;f=q%4*2+r%2;m=A[r]
 if 2<=r<=5 and 2<=f<=5:m+=3
 if f in(0,7):m-=1
 if r==0:m+=8 if f in(2,6) else 4 if f==4 else 0
 MN[q]=m;c=min(f,7-f)+min(r,7-r);KG[q]=3*c-6
TT={};KI=[0]*256;HI=[0]*2048;N=0;L=0;AB=False;NL=10000;O={'b':'w','w':'b'}
DR={'b':(0,1),'B':(0,1,2,3),'w':(2,3),'W':(0,1,2,3)};PS={'b':'bB','w':'wW'}
def cw(p,t):return (p=='b' and t>=28) or (p=='w' and t<4)
def post(p,y):
 q=u.Request(E+p,json.dumps(y).encode(),{"content-type":"application/json"})
 with u.urlopen(q) as r:return json.load(r)
def gen(b,us):
 o=[];ps=PS[us]
 for s in range(32):
  p=b[s]
  if p not in ps:continue
  b[s]='.';jp(b,s,p,(s,),0,o,us);b[s]=p
 if o:return o
 for s in range(32):
  p=b[s]
  if p not in ps:continue
  for d in DR[p]:
   t=S[s*4+d]
   if t>=0 and b[t]=='.':o.append(((s,t),0))
 return o
def jp(b,sq,p,pa,cp,o,us):
 a=False;ps=PS[us]
 for d in DR[p]:
  l=J[sq*4+d]
  if l<0 or b[l]!='.':continue
  m=S[sq*4+d];q=b[m]
  if q=='.' or q in ps:continue
  a=True;b[m]='.';np=pa+(l,);nc=cp|(1<<m)
  if cw(p,l):o.append((np,nc))
  else:jp(b,l,p,np,nc,o,us)
  b[m]=q
 if not a and cp:o.append((pa,cp))
def ev(b,us):
 m=p=n=0
 for q,c in enumerate(b):
  if c=='.':continue
  n+=1;s=1 if c in 'bB' else -1;t=q if s>0 else 31-q;v=100 if c in 'bw' else 130;w=MN[t] if c in 'bw' else KG[t];m+=s*v;p+=s*w
 s=m+p+m*(24-n)//96
 return s if us=='b' else -s
def do(b,mv):
 pa,cp=mv;f,t=pa[0],pa[-1];pc=b[f];b[f]='.';tk=[];x=cp
 while x:
  s=(x&-x).bit_length()-1;tk.append((s,b[s]));b[s]='.';x&=x-1
 b[t]=pc.upper() if cw(pc,t) else pc
 return (f,t,pc,tk)
def un(b,z):
 f,t,pc,tk=z;b[f]=pc;b[t]='.'
 for s,p in tk:b[s]=p
def ms(b,mv,us,tm,pl):
 pa,cp=mv;f,t=pa[0],pa[-1]
 if tm and f==tm[0] and t==tm[1] and cp==tm[2]:return 1000000
 if cp:
  s=10000+100*bin(cp).count('1')
  if cw(b[f],t):s+=50
  return s
 if (f,t)==KI[pl*2] or (f,t)==KI[pl*2+1]:return 5000
 return HI[(0 if us=='b' else 1024)+f*32+t]
def sr(b,us,d,al,be,pl,qu,gp):
 global N,AB
 N+=1
 if L and N>=L:AB=True;return 0
 if qu>=40 or pl>=128:return 0
 mv=gen(b,us)
 if not mv:return -100000+pl
 if gp>=400:return 0
 cp=mv[0][1]!=0
 if d<=0 and not cp:return ev(b,us)
 k=(tuple(b),us);e=TT.get(k);tm=None
 if e:
  tm=e[3]
  if e[1]>=d:
   s=e[0]
   if e[2]==0:return s
   if e[2]==1 and s>=be:return s
   if e[2]==2 and s<=al:return s
 mv.sort(key=lambda m:-ms(b,m,us,tm,pl))
 a0=al;bs=-100001;bm=mv[0]
 for m in mv:
  z=do(b,m);sc=-sr(b,O[us],d-1,-be,-al,pl+1,0 if m[1] else qu+1,gp+1);un(b,z)
  if AB:return 0
  if sc>bs:bs=sc;bm=m
  if sc>al:al=sc
  if al>=be:
   if not m[1]:
    f,t=m[0][0],m[0][-1]
    if KI[pl*2]!=(f,t):KI[pl*2+1]=KI[pl*2];KI[pl*2]=(f,t)
    HI[(0 if us=='b' else 1024)+f*32+t]+=d*d+1
   break
 TT[k]=(bs,d,2 if bs<=a0 else 1 if bs>=be else 0,(bm[0][0],bm[0][-1],bm[1]))
 return bs
def rt(b,us,qu,gp):
 global N,L,AB
 mv=gen(b,us)
 if len(mv)==1:return mv[0]
 om=[[m,0] for m in mv];bs=mv[0]
 for d in range(1,65):
  N=0;L=0 if d==1 else NL;AB=False;al=-100001
  for r in om:
   z=do(b,r[0]);r[1]=-sr(b,O[us],d-1,-100001,-al,1,0 if r[0][1] else qu+1,gp+1);un(b,z)
   if AB:break
   if r[1]>al:al=r[1]
  if AB:break
  om.sort(key=lambda r:-r[1]);bs=om[0][0]
  if om[0][1]>99000:break
 return bs
def nm(q):return F[q%4*2+q//4%2]+str(q//4+1)
while True:
 g=post("/game",{})
 if g["status"]=="done":break
 while g["status"]=="your_move":
  s,sd,qu=g["position"].split();b=list(s);mv=rt(b,sd,int(qu),g["plies"]);t=''.join(nm(q) for q in mv[0])
  if t not in g["legal_moves"]:t=g["legal_moves"][0]
  g=post("/move",{"game":g["game"],"move":t})
print(f"done: {g.get('wins')} won, {g.get('draws')} drawn, {g.get('losses')} lost",file=sys.stderr)
