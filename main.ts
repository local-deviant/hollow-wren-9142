import*as fs from'node:fs';
const{MAKEFUN_INPUT_DIR:I='/input',MAKEFUN_OUTPUT_DIR:O='/output'}=process.env;
const[V,D,R,N,A,U,C]='#VALUE! #DIV/0! #REF! #NAME? #N/A #NUM! #CIRC!'.split(' ').map(e=>({e})),isE=v=>typeof v?.e=='string',F=Math.floor,T=Math.trunc,fin=x=>isFinite(x)?x:U;
const NT=/^\s*([+-]?(?:\d+\.?\d*|\.\d+)(?:[eE][+-]?\d+)?)\s*(%?)\s*$/;
const toN=v=>v==null?0:v===+v?v:isE(v)?v:typeof v=='boolean'?+v:(m=>m?+m[1]/(m[2]?100:1):V)(NT.exec(v));
const nTx=n=>+n.toPrecision(15)+'';
const toT=v=>v===+v?nTx(v):v==null?'':isE(v)?v:v===v+''?v:v?'TRUE':'FALSE';
const toB=v=>typeof v=='boolean'?v:isE(v)?v:v==null?false:v===+v?v!=0:(v=v.toUpperCase())=='TRUE'||v=='FALSE'?v=='TRUE':V;
const rk=v=>v===+v?0:v===v+''?1:2;
const nz=(x,y)=>x==null?[0,'',false][rk(y)]:x;
const ord=(x,y)=>{x=nz(x,y);y=nz(y,x);const p=rk(x),q=rk(y);if(p!=q)return p<q?-1:1;if(p==1){x=x.toLowerCase();y=y.toLowerCase();}const[u,w]=p==1?[x,y]:[+x,+y];return u<w?-1:u>w?1:0;};
const sameT=(x,y)=>x!=null&&y!=null&&!isE(x)&&!isE(y)&&rk(x)==rk(y);
const civil=z=>new Date((z-25569)*864e5).toJSON().slice(0,10).split('-').map(Number);
const RX=/\s*(?:(\d+(?:\.\d+)?)|("(?:[^"]|"")*")|(\$?[A-Z]\$?[1-9]\d{0,2}(?::\$?[A-Z]\$?[1-9]\d{0,2})?)(?![A-Za-z0-9_.(])|([A-Za-z_][A-Za-z0-9_.]*)|(<>|<=|>=|[-+*/^&=<>%(),]))/y;
const rc=s=>[s.charCodeAt(0)-64,+s.slice(1)];
function parse(s){
 const t=[],G=[];let m;RX.lastIndex=0;
 while(RX.lastIndex<s.length&&s.slice(RX.lastIndex).trim()){
  if(!(m=RX.exec(s)))throw 0;
  const k=m[3]?2:m[4]?3:m[5]?4:0;
  t.push([k,m[3]?m[3].replaceAll('$',''):m[4]?m[4].toUpperCase():m[5]||(m[1]?+m[1]:m[2].slice(1,-1).replaceAll('""','"'))]);
 }
 let i=0;const PR={'=':0,'<>':0,'<':0,'>':0,'<=':0,'>=':0,'&':1,'+':2,'-':2,'*':3,'/':3,'^':4};
 const op=v=>t[i]?.[0]==4&&t[i][1]==v;
 const prim=()=>{
  const x=t[i++];
  if(!x)throw 0;
  if(x[0]==0)return x;
  if(x[0]==2){
   const q=x[1].split(':'),p=rc(q[0]),w=rc(q[1]||q[0]),n=q[1]?[2,Math.min(p[0],w[0]),Math.min(p[1],w[1]),Math.max(p[0],w[0]),Math.max(p[1],w[1])]:[1,p[0],p[1]];
   G.push(n);return n;
  }
  if(x[0]==3){
   if(op('(')){i++;const a=[];if(!op(')')){a.push(pr(0));while(op(',')){i++;a.push(pr(0));}}if(!op(')'))throw 0;i++;return[4,x[1],a];}
   return x[1]=='TRUE'?[0,true]:x[1]=='FALSE'?[0,false]:[3,x[1]];
  }
  if(x[1]=='('){const e=pr(0);if(op(')'))return i++,e;throw 0;}
  throw 0;
 };
 const pr=m=>{let x;
  if(op('-')){i++;x=[5,pr(5)];}else if(op('+')){i++;x=pr(5);}
  else x=prim();
  for(;;){
   const y=t[i];
   if(!y||y[0]!=4)break;
   if(y[1]=='%'){i++;x=[6,x];continue;}
   const p=PR[y[1]];
   if(p==null||p<m)break;
   i++;x=[7,y[1],x,pr(p+1)];
  }
  return x;
 };
 const e=pr(0);if(t[i])throw 0;
 return[e,G];
}
const cOf=c=>c[0]=="'"?c.slice(1):c=='TRUE'?true:c=='FALSE'?false:/^-?\d+(\.\d+)?$/.test(c)?+c:c;
function sheet(cells){
 const at=[];
 for(const x of cells){
  const f=x.content[0]=='=';let q=null,g=[];
  if(f)try{[q,g]=parse(x.content.slice(1));}catch{q=[0,V];}
  at[x.r*32+x.c]={f,a:q,g,v:f?void 0:cOf(x.content)};
 }
 const cir=new Set();
 for(const f of at.filter(x=>x.f)){
  const s=new Set([f]),q=[...f.g];
  while(q.length){
   const n=q.pop();
   if(n[0]!=1)for(let r=n[2];r<=n[4];r++)for(let c=n[1];c<=n[3];c++)q.push([1,c,r]);
   else{const x=at[n[2]*32+n[1]];if(x===f){cir.add(f);break;}if(x&&x.f&&!s.has(x)){s.add(x);q.push(...x.g);}}
  }
 }
 const val=(c,r)=>{const x=at[r*32+c];return!x?null:!x.f?x.v:cir.has(x)?C:(x.v??=ev(x.a)??0);};
 const rect=n=>n[0]==2?n:n[0]==1?[2,n[1],n[2],n[1],n[2]]:null;
 const cellsOf=q=>{const o=[];for(let r=q[2],c;r<=q[4];r++)for(c=q[1];c<=q[3];c++)o.push(val(c,r));return o;};
 const nums=x=>{const o=[];for(const n of x){const q=rect(n);if(q){for(const v of cellsOf(q)){if(isE(v))return v;v===+v&&o.push(v);}}else{const v=toN(ev(n));if(isE(v))return v;o.push(v);}}return o;};
 const look=(v,l,t)=>{let f=-1;for(let k=0;k<l.length;k++){const x=l[k];if(!sameT(x,v))continue;const o=ord(x,v);if(t==0&&o==0)return k;if(t!=0){if(t==1?o<=0:o>=0)f=k;else break;}}return f;};
 const wn=x=>(v=>isE(v)?v:T(v))(toN(ev(x)));
 const cnt=(x,l,h)=>x.length>=l&&x.length<=h;
 const side=(x,l)=>{if(!cnt(x,1,2))return V;const t=toT(ev(x[0]));if(isE(t))return t;const n=x[1]?wn(x[1]):1;if(isE(n))return n;if(n<0)return V;return l?t.slice(0,n):!n?'':t.slice(-n);};
 const part=(x,k)=>{if(x.length!=1)return V;const n=wn(x[0]);if(isE(n))return n;if(n<61|n>2958465)return U;return civil(n)[k];};
 const sm=(x,d)=>{const y=nums(x);if(isE(y))return y;if(d&&!y.length)return D;let s=0;for(const z of y)s+=z;return fin(d?s/y.length:s);};
 const ex=(x,h)=>{const y=nums(x);if(isE(y))return y;return y.length?Math[h?'max':'min'](...y):0;};
 const FN={
  SUM:x=>sm(x,0),
  AVERAGE:x=>sm(x,1),
  MIN:x=>ex(x,0),
  MAX:x=>ex(x,1),
  COUNT:x=>{let n=0;for(const y of x){const q=rect(y);if(q){for(const v of cellsOf(q))v===+v&&n++;continue;}const v=ev(y);if(v===+v||typeof v=='boolean')n++;else if(v===v+''&&!isE(toN(v)))n++;}return n;},
  IF:x=>{if(!cnt(x,2,3))return V;const c=toB(ev(x[0]));if(isE(c))return c;return c?ev(x[1]):x[2]?ev(x[2]):false;},
  VLOOKUP:x=>{if(!cnt(x,3,4))return V;const v=ev(x[0]);if(isE(v))return v;if(v==null)return A;const q=rect(x[1]);if(!q)return V;const col=wn(x[2]);if(isE(col))return col;const ap=x[3]?toB(ev(x[3])):true;if(isE(ap))return ap;if(col<1|col>q[3]-q[1]+1)return col<1?V:R;const k=look(v,cellsOf((q[3]=q[1],q)),ap?1:0);if(k<0)return A;return val(q[1]+col-1,q[2]+k);},
  INDEX:x=>{if(!cnt(x,2,3))return V;const q=rect(x[0]);if(!q)return V;let row=wn(x[1]),col=1;if(isE(row))return row;if(x[2]){col=wn(x[2]);if(isE(col))return col;}else if(q[2]==q[4]&&q[3]>q[1]){col=row;row=1;}if(row<1|col<1)return V;if(row>q[4]-q[2]+1|col>q[3]-q[1]+1)return R;return val(q[1]+col-1,q[2]+row-1);},
  MATCH:x=>{if(!cnt(x,2,3))return V;const v=ev(x[0]);if(isE(v))return v;if(v==null)return A;const q=rect(x[1]);if(!q)return V;let t=x[2]?wn(x[2]):1;if(isE(t))return t;t=Math.sign(t);if(q[4]-q[2]&&q[3]-q[1])return A;const k=look(v,cellsOf(q),t);return k<0?A:k+1;},
  CONCAT:x=>{let s='';for(const y of x){const q=rect(y);for(const v of q?cellsOf(q):[ev(y)]){const t=toT(v);if(isE(t))return t;s+=t;}}return s;},
  LEFT:x=>side(x,1),
  RIGHT:x=>side(x,0),
  LEN:x=>{if(x.length!=1)return V;const t=toT(ev(x[0]));return isE(t)?t:t.length;},
  DATE:x=>{if(x.length!=3)return V;const p=x.map(wn);if(p.some(isE))return p.find(isE);const[y,m,dd]=p;if(y<1900|y>9999)return U;const mo=y*12+m-1,yy=F(mo/12),s=Date.UTC(yy,mo%12,1)/864e5+dd-1+25569;if(s<61|s>2958465)return U;return s;},
  YEAR:x=>part(x,0),
  MONTH:x=>part(x,1),
  DAY:x=>part(x,2),
 };
 function ev(n){
  switch(n[0]){
   case 0:return n[1];case 1:return val(n[1],n[2]);
   case 2:return V;case 3:return N;
   case 5:{const x=toN(ev(n[1]));return isE(x)?x:-x;}
   case 6:{const x=toN(ev(n[1]));return isE(x)?x:x/100;}case 4:{const f=FN[n[1]];return f?f(n[2]):N;}case 7:return bn(n[1],ev(n[2]),ev(n[3]));
  }
 }
 function bn(op,x,y){
  if(op=='&'){const s=toT(x),t=toT(y);if(isE(s))return s;return isE(t)?t:s+t;}
  if('=<><><=>='.includes(op)){
   if(isE(x))return x;if(isE(y))return y;
   const o=ord(x,y);
   return{'=':o==0,'<>':o!=0,'<':o<0,'>':o>0,'<=':o<=0,'>=':o>=0}[op];
  }
  const p=toN(x),q=toN(y);if(isE(p))return p;if(isE(q))return q;
  if(op=='/')return q==0?D:fin(p/q);
  if(op=='^'){if(p==0){if(q==0)return U;if(q<0)return D;}const r=p**q;return r!=r?U:fin(r);}
  return fin(op=='+'?p+q:op=='-'?p-q:p*q);
 }
 const fmt=v=>isE(v)?v.e:typeof v=='boolean'?v?'TRUE':'FALSE':v===v+''?JSON.stringify(v):v==null?'0':String(v||0);
 const vOf=x=>val(x.c,x.r);
 return x=>fmt(vOf(x));
}
for(const id of fs.readdirSync(I).sort()){
 let o='';try{
  const ls=fs.readFileSync(I+'/'+id+'/workbook.txt','utf8').split('\n');
  const cs=[];
  for(const l of ls){
   const t=l.indexOf('\t');if(!l||t<0)continue;
   const r=l.slice(0,t),[c,rr]=rc(r);
   cs.push({ref:r,c,r:rr,content:l.slice(t+1)});
  }
  const s=sheet(cs);
  o=cs.filter(x=>x.content[0]=='=').map(x=>x.ref+'\t'+s(x)+'\n').join``;
 }catch{o='';}
 fs.mkdirSync(O+'/'+id,{recursive:true});
 fs.writeFileSync(O+'/'+id+'/values.txt',o);
}
