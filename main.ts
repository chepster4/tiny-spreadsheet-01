import{mkdirSync,readdirSync,readFileSync,writeFileSync}from'node:fs';
const I=process.env.MAKEFUN_INPUT_DIR??'/input',O=process.env.MAKEFUN_OUTPUT_DIR??'/output';
const err=c=>{throw{e:c}};
const J=v=>v!==null&&typeof v=='object';
const fin=x=>Number.isFinite(x)?x:err('#NUM!');
const DT=new Date(0),EP=Date.UTC(1899,11,30);
const days=(y,m,d)=>{DT.setUTCFullYear(y,m-1,d);return(DT.getTime()-EP)/864e5};
const civil=n=>{DT.setTime(EP+n*864e5);return[DT.getUTCFullYear(),DT.getUTCMonth()+1,DT.getUTCDate()]};
const NT=/^\s*([+-]?(?:\d+(?:\.\d*)?|\.\d+)(?:[eE][+-]?\d+)?)\s*(%?)\s*$/;
const th=e=>{throw e};
const N=v=>typeof v=='number'?v:v===null?0:J(v)?th(v):typeof v=='boolean'?v?1:0:(m=>m?m[2]=='%'?+m[1]/100:+m[1]:err('#VALUE!'))(NT.exec(v));
const T=v=>typeof v=='string'?v:v===null?'':J(v)?th(v):typeof v=='boolean'?v?'TRUE':'FALSE':v===0?'0':String(Number(v.toPrecision(15)));
const B=v=>typeof v=='boolean'?v:J(v)?th(v):v===null?false:typeof v=='number'?v!==0:(u=>u=='TRUE'?true:u=='FALSE'?false:err('#VALUE!'))(v.toUpperCase());
const rk=v=>typeof v=='number'?0:typeof v=='string'?1:2;
const ord=(a,b)=>{a??=typeof b=='number'?0:typeof b=='string'?'':false;b??=typeof a=='number'?0:typeof a=='string'?'':false;const x=rk(a),y=rk(b);if(x!==y)return x<y?-1:1;if(x==1){const s=a.toLowerCase(),t=b.toLowerCase();return s<t?-1:s>t?1:0}const p=Number(a),q=Number(b);return p<q?-1:p>q?1:0};
let E=1;
const RX=/\s*(?:(\d+(?:\.\d+)?)|("(?:[^"]|"")*")|(\$?[A-Z]\$?[1-9]\d{0,2}(?::\$?[A-Z]\$?[1-9]\d{0,2})?)(?![\w.(])|([A-Za-z_][\w.]*)|(<>|<=|>=|[-+*/^&=<>%(),]))/y;
const rc=s=>[s.charCodeAt(0)-64,+s.slice(1)];
function toks(s){const o=[];let m;RX.lastIndex=0;while(RX.lastIndex<s.length&&(m=RX.exec(s)))o.push([...m]);return o}
const refOf=s=>{const[a,b]=s.replaceAll('$','').split(':');const p=rc(a);if(b===undefined)return[p[0],p[1],p[0],p[1]];const q=rc(b);return[Math.min(p[0],q[0]),Math.min(p[1],q[1]),Math.max(p[0],q[0]),Math.max(p[1],q[1])]};
function sheet(text){
const cells=new Map(),order=[];
for(const ln of text.split('\n')){
if(!ln)continue;
const[ref,s]=ln.split('\t'),[c,r]=rc(ref),x={c,r};
if(s[0]=='='){x.f=1;x.src=s.slice(1);order.push([ref,c,r])}
else x.v=s[0]=="'"?s.slice(1):s=='TRUE'?true:s=='FALSE'?false:/^-?\d+(\.\d+)?$/.test(s)?+s:s;
cells.set(r*32+c,x)}
const val=(c,r)=>{
const x=cells.get(r*32+c);
if(x===undefined)return null;
if(!x.f)return x.v;
if(x.b)return{e:'#CIRC!'};
if(x.v===undefined){x.b=1;try{x.v=parse(x.src)??0}catch(e){x.v=e}x.b=0}
return x.v};
function parse(s){
const t=toks(s);
let i=0;
const RA={SUM:1,AVERAGE:1,MIN:1,MAX:1,COUNT:1,CONCAT:1};
const isRA=(f,j)=>RA[f]||(f=='VLOOKUP'&&j==1)||(f=='INDEX'&&j==0)||(f=='MATCH'&&j==1);
const op=v=>t[i]?.[5]==v;
const exp=v=>{if(!op(v))throw 0;i++};
const arg=(w,j)=>{
if(isRA(w,j)&&t[i]?.[3]!==undefined&&(t[i+1]?.[5]==','||t[i+1]?.[5]==')')){const g=refOf(t[i++][3]);return[0,g]}
return[cmp(),null]};
const prim=()=>{
const x=t[i++];
if(x===undefined)throw 0;
if(x[1]!==undefined)return+x[1];
if(x[2]!==undefined)return x[2].slice(1,-1).replaceAll('""','"');
if(x[3]!==undefined){
const g=refOf(x[3]);
if(!E)return 0;
if(g[0]==g[2]&&g[1]==g[3])return val(g[0],g[1]);
err('#VALUE!')}
if(x[4]!==undefined){
const w=x[4].toUpperCase();
if(op('(')){
i++;
if(w=='IF'&&E){
const c=B(cmp());
exp(',');
let v;
if(c){v=cmp();if(op(',')){i++;E=0;cmp();E=1}}
else{E=0;cmp();E=1;if(op(',')){i++;v=cmp()}else v=false}
exp(')');
return v}
const a=[];
if(!op(')')){
if(E&&F[w]===undefined){E=0;cmp();while(op(',')){i++;cmp()}E=1}
else{a.push(arg(w,0));while(op(',')){i++;a.push(arg(w,a.length))}}}
exp(')');
if(!E)return 0;
if(F[w]===undefined)err('#NAME?');
return F[w](a)}
if(w=='TRUE'||w=='FALSE')return w=='TRUE';
if(!E)return 0;
err('#NAME?')}
if(x[5]=='('){const e=cmp();exp(')');return e}
throw 0};
const un=()=>{
if(op('-')||op('+')){
const o=t[i++][5],v=un();
return E?(o=='+'?v:-N(v)||0):0}
return prim()};
const pc=()=>{
let a=un();
while(op('%')){i++;if(E)a=N(a)/100}
return a};
const bin=(nx,ops)=>()=>{
let a=nx();
while(ops.includes(t[i]?.[5])){
const o=t[i++][5],b=nx();
if(E)a=C(o,a,b)}
return a};
const cmp=bin(bin(bin(bin(bin(pc,['^']),['*','/']),['+','-']),['&']),['=','<>','<','>','<=','>=']);
return cmp()}
const L=q=>{
const o=[];
for(let r=q[1];r<=q[3];r++)for(let c=q[0];c<=q[2];c++)o.push(val(c,r));
return o};
const A=a=>{
const o=[];
for(const[v,g]of a){
if(g){for(const w of L(g)){if(J(w))throw w;if(typeof w=='number')o.push(w)}}
else o.push(N(v))}
return o};
const K=(v,l,t)=>{
let f=-1;
for(let k=0;k<l.length;k++){
const x=l[k];
if(x===null||J(x)||rk(x)!==rk(v))continue;
const o=ord(x,v);
if(t==0){if(o==0)return k}
else if(t==1?o<=0:o>=0)f=k;
else break}
return f};
const G=a=>Math.trunc(N(a[0]));
const X=(a,h)=>{
let m=0,f=0;
for(const v of A(a))if(!f||(h?v>m:v<m)){m=v;f=1}
return m};
const S=(a,l)=>{
const t=T(a[0][0]),n=a.length==2?G(a[1]):1;
if(n<0)err('#VALUE!');
return l?t.slice(0,n):n==0?'':t.slice(-n)};
const D=(a,k)=>{
const n=Math.floor(N(a[0][0]));
if(n<61||n>2958465)err('#NUM!');
return civil(n)[k]};
const F={
SUM:a=>{let s=0;for(const v of A(a))s+=v;return fin(s)},
AVERAGE:a=>{let s=0,n=0;for(const v of A(a)){s+=v;n++}if(!n)err('#DIV/0!');return fin(s/n)},
MIN:a=>X(a,0),
MAX:a=>X(a,1),
COUNT:a=>{let n=0;for(const[v,g]of a){if(g){for(const w of L(g))if(typeof w=='number')n++;continue}if(v===+v||typeof v=='boolean'||(typeof v=='string'&&NT.test(v)))n++}return n},
VLOOKUP:a=>{const v=a[0][0];if(J(v))return v;if(v===null)err('#N/A');const q=a[1][1];if(!q)err('#VALUE!');const c=G(a[2]),p=a.length==4?B(a[3][0]):true;if(c<1)err('#VALUE!');if(c>q[2]-q[0]+1)err('#REF!');const k=K(v,L([q[0],q[1],q[0],q[3]]),p?1:0);if(k<0)err('#N/A');return val(q[0]+c-1,q[1]+k)},
INDEX:a=>{const q=a[0][1];if(!q)err('#VALUE!');let r=G(a[1]),c=1;if(a.length==3)c=G(a[2]);else if(q[1]==q[3]&&q[2]>q[0]){c=r;r=1}if(r<1||c<1)err('#VALUE!');if(r>q[3]-q[1]+1||c>q[2]-q[0]+1)err('#REF!');return val(q[0]+c-1,q[1]+r-1)},
MATCH:a=>{const v=a[0][0];if(J(v))return v;if(v===null)err('#N/A');const q=a[1][1];if(!q)err('#VALUE!');let t=1;if(a.length==3)t=Math.sign(G(a[2]));if(q[1]!=q[3]&&q[0]!=q[2])err('#N/A');const k=K(v,L(q),t);if(k<0)err('#N/A');return k+1},
CONCAT:a=>{let s='';for(const[v,g]of a)for(const w of g?L(g):[v])s+=T(w);return s},
LEFT:a=>S(a,1),
RIGHT:a=>S(a,0),
LEN:a=>T(a[0][0]).length,
DATE:a=>{const y=G(a[0]),m=G(a[1]),d=G(a[2]);if(y<1900||y>9999)err('#NUM!');const mo=y*12+m-1,yy=Math.floor(mo/12),s=days(yy,mo-yy*12+1,1)+d-1;if(s!==s||s<61||s>2958465)err('#NUM!');return s},
YEAR:a=>D(a,0),
MONTH:a=>D(a,1),
DAY:a=>D(a,2)};
function C(op,a,b){
if(op=='&')return T(a)+T(b);
if(op[0]=='='||op[0]=='<'||op[0]=='>'){
if(J(a))throw a;
if(J(b))throw b;
const o=ord(a,b);
return{'=':o==0,'<>':o!=0,'<':o<0,'>':o>0,'<=':o<=0,'>=':o>=0}[op]}
const x=N(a),y=N(b);
if(op=='+')return fin(x+y);
if(op=='-')return fin(x-y);
if(op=='*')return fin(x*y);
if(op=='/'){
if(y==0)err('#DIV/0!');
return fin(x/y)}
if(x==0&&y==0)err('#NUM!');
if(x==0&&y<0)err('#DIV/0!');
const p=Math.pow(x,y);
if(Number.isNaN(p))err('#NUM!');
return fin(p)}
const fmt=v=>J(v)?v.e:typeof v=='boolean'?v?'TRUE':'FALSE':typeof v=='string'?JSON.stringify(v):String(v);
return order.map(([f,c,r])=>f+'\t'+fmt(val(c,r))+'\n').join('');
}
for(const id of readdirSync(I).sort()){
const d=O+'/'+id;
mkdirSync(d,{recursive:true});
writeFileSync(d+'/values.txt',sheet(readFileSync(I+'/'+id+'/workbook.txt','utf8')))}
