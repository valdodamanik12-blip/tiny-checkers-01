import os,json
from urllib.request import*
U=os.environ['MAKEFUN_ENV_URL']
A,B,G,H,F,R,FULL=0x0101010101010101,0x0202020202020202,0x4040404040404040,0x8080808080808080,0xFF00000000000000,0xFF,(1<<64)-1
MB=tuple(100+(q>>3)*7+min(q&7,7-(q&7))*2 for q in range(64))
KB=tuple(175+min(q&7,7-(q&7))*3+min(q>>3,7-(q>>3))*2 for q in range(64))
N=[0];BUD=12000;TT={};X=Exception
S=lambda v,d:(v<<d)&FULL if d>0 else v>>-d
def parse(p):
 t,side,_=p.split();bm=bk=wm=wk=0
 for i,c in enumerate(t):
  if c!='.':
   r=i>>2;q=2*i+((i>>2)&1);b=1<<q
   if c=='b':bm|=b
   elif c=='B':bk|=b
   elif c=='w':wm|=b
   else:wk|=b
 return bm,bk,wm,wk,side=='b'
def ev(bm,bk,wm,wk):
 s=0
 for x,t,g in ((bm,MB,1),(bk,KB,1),(wm,MB,-1),(wk,KB,-1)):
  while x:
   y=x&-x;q=y.bit_length()-1;x^=y;s+=g*t[q if g>0 else 63-q]
 return s
def jumps(s,om,ok,em,ek,king,path,out,black):
 occ=om|ok|em|ek;en=em|ek;got=0
 for d in ((7,9,-7,-9) if king else ((7,9) if black else (-7,-9))):
  m=(A|B) if d in (7,-9) else (G|H)
  mid=S(s&~m,d);land=S(s&~m,d*2)
  if mid&en and land and not land&occ:
   got=1;q=land.bit_length()-1;a=em&~mid;b=ek&~mid
   if king:jumps(land,om,(ok&~s)|land,a,b,1,path+[q],out,black)
   elif land&(F if black else R):out.append((path+[q],om&~s,ok|land,a,b))
   else:jumps(land,(om&~s)|land,ok,a,b,0,path+[q],out,black)
 if not got and len(path)>1:out.append((path,om,ok,em,ek))
def DS(b,d,m,occ):
 D=S(b&~m,d)&~occ;r=[]
 while D:
  y=D&-D;D^=y;r.append((y,y>>d if d>0 else y<<-d))
 return r
def gen(bm,bk,wm,wk,black):
 om,ok,em,ek=(bm,bk,wm,wk) if black else (wm,wk,bm,bk)
 out=[];x=om|ok
 while x:
  y=x&-x;s=y.bit_length()-1;x^=y
  jumps(y,om,ok,em,ek,1 if y&ok else 0,[s],out,black)
 if out:r=[(1000+100*(len(p)-1),p,mm,kk,a,b) for p,mm,kk,a,b in out]
 else:
  occ=om|ok|em|ek;r=[]
  for d,m in (((7,A),(9,H)) if black else ((-7,H),(-9,A))):
   for y,z in DS(om,d,m,occ):
    q=y.bit_length()-1
    if y&(F if black else R):r.append((60,[z.bit_length()-1,q],om&~z,ok|y,em,ek))
    else:r.append((10+((q>>3) if black else 7-(q>>3))*2,[z.bit_length()-1,q],(om&~z)|y,ok,em,ek))
  for d,m in ((7,A),(9,H),(-7,H),(-9,A)):
   for y,z in DS(ok,d,m,occ):
    r.append((20,[z.bit_length()-1,y.bit_length()-1],om,(ok&~z)|y,em,ek))
 r.sort(key=lambda z:-z[0])
 if black:return r
 return [(k,p,a,b,mm,kk) for k,p,mm,kk,a,b in r]
def sr(bm,bk,wm,wk,black,d,al,be):
 N[0]+=1
 if N[0]>BUD:raise X
 k=(bm,bk,wm,wk,black);e=TT.get(k);oa=al
 if e and e[0]>=d:
  if e[2]==0:return e[1]
  if e[2]==1 and e[1]>=be:return e[1]
  if e[2]==2 and e[1]<=al:return e[1]
 ms=gen(bm,bk,wm,wk,black)
 if not ms:return -99999
 if d<=0:
  v=ev(bm,bk,wm,wk)
  if not black:v=-v
  if d<-24:return v
  if v>=be:return v
  if v>al:al=v
  ms=[m for m in ms if len(m[1])>1]
  if not ms:return v
 if e and e[3]:
  for i,m in enumerate(ms):
   if m[1]==e[3]:ms.insert(0,ms.pop(i));break
 bv=-999999;bp=None;a=al
 for m in ms:
  v=-sr(m[2],m[3],m[4],m[5],not black,d-1,-be,-a)
  if v>bv:bv=v;bp=m[1]
  if v>a:a=v
  if a>=be:break
 TT[k]=[d,bv,0 if oa<bv<be else (1 if bv>=be else 2),bp]
 if len(TT)>200000:TT.clear()
 return bv
def best(bm,bk,wm,wk,black):
 ms=gen(bm,bk,wm,wk,black)
 if not ms:return None
 if len(ms)==1:return ms[0][1]
 mv=ms[0][1]
 for d in range(1,11):
  N[0]=0
  try:
   a=-999999;bv=-999999;c=ms[0][1]
   for m in ms:
    v=-sr(m[2],m[3],m[4],m[5],not black,d-1,-999999,-a)
    if v>bv:bv=v;c=m[1]
    if v>a:a=v
   mv=c
  except X:break
 return mv
def post(p,o):
 r=Request(U+p,json.dumps(o).encode(),{'Content-Type':'application/json'})
 with urlopen(r,timeout=30) as f:return json.load(f)
def main():
 while True:
  try:g=post('/game',{})
  except Exception:continue
  if g.get('status')=='done':break
  while g.get('status')=='your_move':
   try:
    bm,bk,wm,wk,black=parse(g['position'])
    mv=best(bm,bk,wm,wk,black)
    if mv is None:g=post('/resign',{'game':g['game']});continue
    g=post('/move',{'game':g['game'],'move':''.join(chr(97+(s&7))+str((s>>3)+1) for s in mv)})
   except Exception:
    try:g=post('/game',{})
    except Exception:break
    if g.get('status')!='your_move':break
main()
