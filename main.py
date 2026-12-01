import json,os,sys,urllib.request
U=os.environ["MAKEFUN_ENV_URL"]
ST=[];JP=[];NM=[]
for s in range(32):
 r,f=s>>2,(s&3)*2+(s>>2&1);NM.append("abcdefgh"[f]+str(r+1));st=[];jp=[]
 for dr,df in((1,-1),(1,1),(-1,-1),(-1,1)):
  o=0<=r+dr<8 and 0<=f+df<8
  st.append((r+dr)*4+((f+df)>>1)if o else-1)
  jp.append((r+2*dr)*4+((f+2*df)>>1)if 0<=r+2*dr<8 and 0<=f+2*df<8 else-1)
 ST.append(st);JP.append(jp)
PM=[];PK=[]
for s in range(32):
 r,f=s>>2,(s&3)*2+(s>>2&1)
 v=[0,0,2,4,7,11,16,0][r]-(f in(0,7))+(3 if 2<=r<=5 and 2<=f<=5 else 0)
 if r==0:v+=8 if f in(2,6)else 4 if f==4 else 0
 PM.append(v);PK.append(3*(min(f,7-f)+min(r,7-r))-6)
KV=175;MATE=10**5;BUD=20000;CR=(7,0);TT={};ND=[0]
D=lambda s,k:range(4)if k else(0,1)if s==0 else(2,3)
def jmp(s,q,king,oc,th,tk,ph,want,fr,res):
 any=False
 for d in D(s,king):
  land=JP[q][d];mid=ST[q][d]
  if land<0 or oc>>land&1 or not th>>mid&1:continue
  any=True;t=tk|1<<mid
  if not king and land>>2==CR[s]:res.append((fr,land,t,True,ph+[land]if want else ph))
  else:jmp(s,land,king,oc&~(1<<mid),th&~(1<<mid),t,ph+[land]if want else ph,want,fr,res)
 if not any and tk:res.append((fr,q,tk,False,ph))
def gen(b,s,want):
 us=b[2*s]|b[2*s+1];them=b[2-2*s]|b[3-2*s];occ=us|them;mv=[];m=us
 while m:
  l=m&-m;sq=l.bit_length()-1;m^=l;king=b[2*s+1]>>sq&1
  for d in D(s,king):
   land=JP[sq][d];mid=ST[sq][d]
   if land>=0 and not occ>>land&1 and them>>mid&1:
    jmp(s,sq,king,occ&~l,them,0,[sq],want,sq,mv);break
 if mv:return mv
 m=us
 while m:
  l=m&-m;sq=l.bit_length()-1;m^=l;king=b[2*s+1]>>sq&1
  for d in D(s,king):
   to=ST[sq][d]
   if to>=0 and not occ>>to&1:mv.append((sq,to,0,not king and to>>2==CR[s],[sq,to]))
 return mv
def do(b,s,mv):
 fr,to,tk,cr=mv[:4];nb=b[:];oi=2*s;oj=2-2*s
 king=nb[oi+1]>>fr&1;nb[oi]&=~(1<<fr);nb[oi+1]&=~(1<<fr)
 if tk:nb[oj]&=~tk;nb[oj+1]&=~tk
 if cr or king:nb[oi+1]|=1<<to
 else:nb[oi]|=1<<to
 return nb
def ev(b):
 sc=0;mt=0;n=0
 for idx,sg in((0,1),(2,-1)):
  for m,vl,tb in((b[idx],100,PM),(b[idx+1],KV,PK)):
   while m:
    l=m&-m;q=l.bit_length()-1;m^=l;n+=1;mt+=sg*vl
    sc+=sg*(vl+tb[q if sg>0 else 31-q])
 return sc+mt*(24-n)//96
def order(b,s,mv,tm):
 oj=2-2*s
 def key(m):
  sc=90000*(m[:4]==tm)
  if m[2]:sc+=10*((m[2]&b[oj+1]).bit_count()*KV+(m[2]&b[oj]).bit_count()*100)
  return-(sc+400*m[3])
 mv.sort(key=key)
def sr(b,s,d,al,be,ply,nc):
 ND[0]+=1
 if ND[0]>80000:raise ValueError
 if nc>=40:return 0
 key=(*b,s);tm=None
 e=TT.get(key)if d>0 else None
 if e:
  tm=e[3]
  if e[0]>=d and(e[2]==0 or e[2]==1 and e[1]<=al or e[2]==2 and e[1]>=be):return e[1]
 mv=gen(b,s,0)
 if not mv:return-MATE+ply
 if d<=0 and not mv[0][2]:
  v=ev(b);return v if s==0 else-v
 order(b,s,mv,tm);best=-MATE;bm=None;a0=al
 for m in mv:
  v=-sr(do(b,s,m),1-s,d-1,-be,-al,ply+1,0 if m[2]else nc+1)
  if v>best:best=v;bm=m[:4]
  if v>al:al=v
  if al>=be:break
 if d>0:TT[key]=(d,best,0 if a0<best<be else 1 if best<=a0 else 2,bm)
 return best
def choose(pos,legal):
 p=pos.split();b=[0,0,0,0]
 for i,ch in enumerate(p[0]):
  if ch!=".":b["bBwW".index(ch)]|=1<<i
 s=p[1]!="b";nc=int(p[2]);mv=gen(b,s,True)
 if len(mv)==1:return"".join(NM[q]for q in mv[0][4])
 best=None;ND[0]=0;d=1
 while d<=40:
  cur=None;bv=al=-MATE;order(b,s,mv,best)
  try:
   for m in mv:
    v=-sr(do(b,s,m),1-s,d-1,-MATE-1,-al,1,0 if m[2]else nc+1)
    if v>bv:bv=v;cur=m[:4]
    if v>al:al=v
  except ValueError:break
  if cur:best=cur
  if ND[0]>BUD:break
  d+=1
 w="".join(NM[q]for q in[m for m in mv if m[:4]==best][0][4])
 if w in legal:return w
 for x in legal:
  if x[:2]==w[:2]and x[-2:]==w[-2:]:return x
 return legal[0]
def post(p,body):
 rq=urllib.request.Request(U+p,json.dumps(body).encode(),{"content-type":"application/json"})
 try:
  with urllib.request.urlopen(rq)as r:return json.load(r)
 except Exception:return None
while True:
 g=post("/game",{})
 if not g or g["status"]=="done":break
 TT.clear()
 while g["status"]=="your_move":
  g2=post("/move",{"game":g["game"],"move":choose(g["position"],g["legal_moves"])})
  if g2 is None:g2=post("/move",{"game":g["game"],"move":g["legal_moves"][0]})
  if g2 is None:sys.exit(1)
  g=g2
