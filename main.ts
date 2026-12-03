// Tiny spreadsheet: an evaluator for make.fun's formula subset (SPEC v1).
import{mkdirSync,readdirSync,readFileSync,writeFileSync}from'node:fs';
const E=c=>({e:c}),ie=v=>v!==null&&typeof v=='object',AI=Array.isArray;
const EV=E('#VALUE!'),EN=E('#N/A'),EM=E('#NUM!'),ER=E('#REF!'),ED=E('#DIV/0!'),EC=E('#CIRC!');
function tn(v){if(typeof v=='number')return v;if(typeof v=='boolean')return v?1:0;if(v==null)return 0;if(ie(v))return v;
let s=v.trim(),p=0;if(s.endsWith('%')){p=1;s=s.slice(0,-1)}
return /^[+-]?(\d+(\.\d+)?|\.\d+)([eE][+-]?\d+)?$/.test(s)?(p?+s/100:+s):EV}
function tt(v){if(typeof v=='string')return v;if(v==null)return'';if(typeof v=='boolean')return v?'TRUE':'FALSE';
return ie(v)?v:String(Number(v.toPrecision(15)))}
function tb(v){if(typeof v=='boolean')return v;if(typeof v=='number')return v!==0;if(v==null)return false;
if(ie(v))return v;v=v.toLowerCase();return v=='true'?true:v=='false'?false:EV}
function cmp(a,b){if(a===null&&b===null)return 0;
const D=y=>typeof y=='number'?0:typeof y=='string'?'':false;
if(a===null)a=D(b);if(b===null)b=D(a);
const r=x=>typeof x=='number'?0:typeof x=='string'?1:2,ra=r(a),rb=r(b);
if(ra!=rb)return ra-rb;if(ra==1){a=a.toLowerCase();b=b.toLowerCase()}return a<b?-1:a>b?1:0}
const PR={'=':1,'<>':1,'<':1,'>':1,'<=':1,'>=':1,'&':2,'+':3,'-':3,'*':4,'/':4,'^':5};
function uw(x){return AI(x)?(x.s?x[0]:EV):x}
function solve(text){
const C=new Map();
for(const line of text.split('\n')){const i=line.indexOf('\t');if(i<0)continue;
const k=(line.charCodeAt(0)-65)*1000+ +line.slice(1,i)-1,c=line.slice(i+1);
C.set(k,c[0]=='='?{f:c.slice(1)}:{v:c[0]=="'"?c.slice(1):c=='TRUE'?true:c=='FALSE'?false:/^-?\d+(\.\d+)?$/.test(c)?+c:c})}
const memo=new Map(),circ=new Set(),stack=[];
function cv(c,r){const k=c*1000+r,cl=C.get(k);
if(!cl)return null;if(cl.f===undefined)return cl.v;
if(memo.has(k))return memo.get(k);
const ix=stack.indexOf(k);
if(ix>=0){for(let i=ix;i<stack.length;)circ.add(stack[i++]);return EC}
stack.push(k);const v=uw(run(cl.f));stack.pop();
const w=circ.has(k)?EC:v;memo.set(k,w);return w}
function lk(list,v,ty,st){let cd=-1;
for(let i=0;i<list.length;i+=st){const c=list[i];
if(ie(c))continue;const d=cmp(c,v);
if(d==0&&ty==0)return i;if(ty==1&&d>0||ty==-1&&d<0)break;if(ty)cd=i}
return ty==0?-1:cd}
function iv(a){a=tn(uw(a));return ie(a)?a:Math.trunc(a)}
function fold(A,f){for(const a of A)for(const v of AI(a)?a:[uw(a)]){const r=f(v,AI(a)?1:0);if(r)return r}}
function ng(x,p){x=tn(uw(x));if(ie(x))return x;const y=p?x/100:-x;return isFinite(y)?y:EM}
function fc(f,A){
const a0=A[0],a1=A[1];let v;
if('IF,VLOOKUP,MATCH,LEFT,RIGHT,LEN,YEAR,MONTH,DAY'.split(',').includes(f)){v=uw(a0);if(ie(v))return v}
switch(f){
case'IF':{const b=tb(v);if(ie(b))return b;return b?A.length>1?uw(A[1]):EV:A.length>2?uw(A[2]):false}
case'SUM':case'AVERAGE':case'MIN':case'MAX':case'COUNT':case'CONCAT':{
if(!A.length)return EV;
let o=f=='CONCAT'?'':0;const ns=[];
const er=fold(A,(q,ref)=>{
if(f=='CONCAT'){if(ie(q))return q;o+=tt(q)}
else if(f=='COUNT'){if(ref&&typeof q=='number')o++;
else if(!ref&&!ie(q)&&(typeof q=='number'||typeof q=='boolean'||(typeof q=='string'&&!ie(tn(q)))))o++}
else{if(ie(q))return q;
if(ref){if(typeof q=='number')ns.push(q)}else{const n=tn(q);if(ie(n))return n;ns.push(n)}}});
if(er)return er;
if(f=='CONCAT'||f=='COUNT')return o;
if(f=='MIN'||f=='MAX')return ns.length?Math[f=='MIN'?'min':'max'](...ns):0;
let s=0;for(const n of ns)s+=n;if(!isFinite(s))return EM;
return f=='SUM'?s:ns.length?s/ns.length:ED}
case'VLOOKUP':case'MATCH':{
const t=a1;if(!AI(t))return EV;
if(f=='MATCH'){let ty=1;
if(A.length>2){const tv=iv(A[2]);if(ie(tv))return tv;ty=Math.sign(tv)}
if(t.length/t.w>1&&t.w>1)return EN;const p=lk(t,v,ty,1);return p<0?EN:p+1}
const cn=iv(A[2]);if(ie(cn))return cn;let ap=true;
if(A.length>3){const b=tb(uw(A[3]));if(ie(b))return b;ap=b}
if(cn<1)return EV;if(cn>t.w)return ER;
const p=lk(t,v,ap?1:0,t.w);return p<0?EN:t[p+cn-1]}
case'INDEX':{const t=a0;if(!AI(t))return EV;
const n1=iv(a1);if(ie(n1))return n1;const w=t.w,h=t.length/w;
if(A.length==2){if(h>1&&w>1)return EV;
if(h==1)return n1<1?EV:n1>w?ER:t[n1-1];
return n1<1?EV:n1>h?ER:t[(n1-1)*w]}
const n2=iv(A[2]);if(ie(n2))return n2;
if(n1<1||n2<1)return EV;if(n1>h||n2>w)return ER;return t[(n1-1)*w+n2-1]}
case'LEFT':case'RIGHT':case'LEN':{const s=tt(v);if(f=='LEN')return s.length;
let n=1;if(A.length>1){n=iv(a1);if(ie(n))return n;if(n<0)return EV}
return f=='LEFT'?s.slice(0,n):n?s.slice(-n):''}
case'DATE':{if(A.length!=3)return EV;const d=[];
for(const a of A){const n=iv(a);if(ie(n))return n;d.push(n)}
if(d[0]<1900||d[0]>9999)return EM;
const t=new Date(0);t.setUTCFullYear(d[0],d[1]-1,1);
const s=t/864e5+25569+d[2]-1;
return s<61||s>2958465?EM:s}
case'YEAR':case'MONTH':case'DAY':{const n=tn(v);if(ie(n))return n;const s=Math.floor(n);
if(s<61||s>2958465)return EM;const d=new Date((s-25569)*864e5);
return f=='YEAR'?d.getUTCFullYear():f=='MONTH'?d.getUTCMonth()+1:d.getUTCDate()}
default:return E('#NAME?')}}
function run(s){let P=0;
const ws=()=>{while(s[P]==' ')P++};
function prim(){ws();const c=s[P];let x;
if(c=='-'||c=='+'){P++;x=prim();if(c=='-')x=ng(x,0)}
else if(c=='"'){const m=/^"((?:[^"]|"")*)"/.exec(s.slice(P));P+=m[0].length;x=m[1].replace(/""/g,'"')}
else if(c>='0'&&c<='9'){const m=/^\d+(\.\d+)?/.exec(s.slice(P));P+=m[0].length;x=+m[0]}
else if(c=='('){P++;x=ex(1);ws();P++}
else{const m=/^[A-Za-z$][A-Za-z0-9$]*/.exec(s.slice(P));P+=m[0].length;const w=m[0].toUpperCase();
if(/^\$?[A-Z]\$?\d+$/.test(w)){const R=z=>{const t=z.replace(/\$/g,'');return[t.charCodeAt(0)-65,+t.slice(1)-1]},a=R(w);ws();
if(s[P]==':'){P++;ws();
const m2=/^[A-Za-z$][A-Za-z0-9$]*/.exec(s.slice(P));P+=m2[0].length;const b=R(m2[0].toUpperCase());
if(a[0]>b[0])[a[0],b[0]]=[b[0],a[0]];if(a[1]>b[1])[a[1],b[1]]=[b[1],a[1]];
const o=[];
for(let r=a[1];r<=b[1];r++)for(let q=a[0];q<=b[0];q++)o.push(cv(q,r));
o.s=0;o.w=b[0]-a[0]+1;x=o}
else{const o=[cv(a[0],a[1])];o.s=1;o.w=1;x=o}}
else{ws();
if(s[P]=='('){P++;const A=[];ws();
while(s[P]!=')'){A.push(ex(1));ws();if(s[P]==',')P++;else break}
P++;x=fc(w,A)}
else x=w=='TRUE'?true:w=='FALSE'?false:E('#NAME?')}}
for(;;){ws();if(s[P]=='%'){P++;x=ng(x,1)}else return x}}
function ex(mn){let x=prim();
for(;;){ws();let o=s.slice(P,P+2);if(!(o in PR))o=s[P];
if(!(o in PR)||PR[o]<mn)break;P+=o.length;
let l=x,r=ex(PR[o]+1);
l=uw(l);if(ie(l))return l;r=uw(r);if(ie(r))return r;
if(o=='&'){x=tt(l)+tt(r);continue}
if(PR[o]==1){const c=cmp(l,r);x={'=':c==0,'<>':c!=0,'<':c<0,'>':c>0,'<=':c<=0,'>=':c>=0}[o];continue}
const a=tn(l);if(ie(a))return a;const b=tn(r);if(ie(b))return b;let y;
if(o=='+')y=a+b;else if(o=='-')y=a-b;else if(o=='*')y=a*b;
else if(o=='/'){if(b==0)return ED;y=a/b}
else{if(a==0&&b==0)return EM;if(a==0&&b<0)return ED;y=Math.pow(a,b)}
if(!isFinite(y))return EM;x=y}return x}
return ex(1)}
let out='';
for(const[k,cl]of C)if(cl.f!==undefined){const c=k/1000|0,r=k%1000,v=cv(c,r);
out+=String.fromCharCode(65+c)+(r+1)+'\t'+(v===null?'0':typeof v=='number'?String(v):typeof v=='string'?JSON.stringify(v):typeof v=='boolean'?(v?'TRUE':'FALSE'):v.e)+'\n'}
return out}
const I=process.env.MAKEFUN_INPUT_DIR??'/input',O=process.env.MAKEFUN_OUTPUT_DIR??'/output';
for(const id of readdirSync(I)){mkdirSync(O+'/'+id,{recursive:true});
writeFileSync(O+'/'+id+'/values.txt',solve(readFileSync(I+'/'+id+'/workbook.txt','utf8')))}
