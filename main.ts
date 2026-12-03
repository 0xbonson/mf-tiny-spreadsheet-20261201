import{mkdirSync,readdirSync,readFileSync,writeFileSync}from'node:fs';
const[V,D,R,N,A,M,C]=['#VALUE!','#DIV/0!','#REF!','#NAME?','#N/A','#NUM!','#CIRC!'].map(e=>({e}));
const NR=/^\s*([+-]?(?:\d+(?:\.\d*)?|\.\d+)(?:[eE][+-]?\d+)?)\s*(%?)\s*$/;
const RR=/^\$?([A-Z])\$?([1-9]\d{0,2})(?![A-Za-z0-9_.(])/;
const EP=Date.UTC(1899,11,30),MS=864e5,AC=new Map(),{min:mn,max:mx,trunc:tr,floor:fl,sign:sg}=Math;

function parse(s){
let res=AC.get(s);if(res)return res;
let i=0;const refs=[];
const sk=()=>{while(s[i]<=' ')i++;};
const eat=x=>(sk(),s.startsWith(x,i)?(i+=x.length,1):0);
const bin=(nx,op)=>()=>{
let a=nx(),ps=op.split(' ');
for(;;){sk();const o=ps.find(x=>s.startsWith(x,i));if(!o)return a;i+=o.length;a=['b',o,a,nx()];}
};
const prim=()=>{
sk();const c=s[i];
if(c==='('){i++;const e=cmp();eat(')');return e;}
if(c==='"'){let v='';i++;while(i<s.length)if(s[i]==='"'){if(s[i+1]==='"'){v+='"';i+=2;}else{i++;break;}}else v+=s[i++];return['v',v];}
const tl=s.slice(i);let m;
if(c>='0'&&c<='9'){m=/^\d+(?:\.\d+)?/.exec(tl);i+=m[0].length;return['v',+m[0]];}
if((m=RR.exec(tl))){
i+=m[0].length;const c1=m[1].charCodeAt(0)-64,r1=+m[2];
if(eat(':')){const q=RR.exec((sk(),s.slice(i)));i+=q[0].length;const c2=q[1].charCodeAt(0)-64,r2=+q[2],g=[mn(c1,c2),mn(r1,r2),mx(c1,c2),mx(r1,r2)];refs.push(g);return['g',...g];}
refs.push([c1,r1,c1,r1]);return['r',c1,r1];
}
m=/^[A-Za-z_][A-Za-z0-9_.]*/.exec(tl);i+=m[0].length;const w=m[0].toUpperCase();
if(eat('(')){const a=[];if(!eat(')')){do a.push(cmp());while(eat(','));eat(')');}return['f',w,a];}
return['v',w==='TRUE'?true:w==='FALSE'?false:N];
};
const un=()=>(sk(),s[i]==='+'||s[i]==='-'?['u',s[i++],un()]:prim());
const pct=()=>{let a=un();while(eat('%'))a=['p',0,a];return a;};
const cmp=bin(bin(bin(bin(bin(pct,'^'),'* /'),'+ -'),'&'),'<> <= >= = < >');
res={a:cmp(),refs};AC.set(s,res);return res;
}

function run(txt){
const G=new Map(),F=[];
for(const l of txt.split(/\r?\n/)){
if(!l)continue;
const tb=l.indexOf('\t'),ref=l.slice(0,tb),s=l.slice(tb+1),c=ref.charCodeAt(0)-64,r=+ref.slice(1),F0=s[0]==='=';
const cell=F0?{l:ref,c,r,F:1,p:parse(s.slice(1))}:{v:s[0]==="'"?s.slice(1):s==='TRUE'?true:s==='FALSE'?false:/^-?\d+(?:\.\d+)?$/.test(s)?+s:s};
G.set(r*32+c,cell);if(F0)F.push(cell);
}
for(const f of F)f.d=F.filter(t=>f.p.refs.some(([a,b,c,d])=>t.c>=a&&t.c<=c&&t.r>=b&&t.r<=d));
for(const f of F){
const sn=new Set(),q=[...f.d];
for(let i=0;i<q.length;i++){const u=q[i];if(u===f){f.o=1;break;}if(!sn.has(u)){sn.add(u);q.push(...u.d);}}
}
const T=v=>v===null?'z':v?.e?'e':(typeof v)[0];
const fin=x=>isFinite(x)?x:M;
const toN=v=>{const k=T(v);return k==='n'||k==='e'?v:k==='z'?0:k==='b'?+v:(m=>m?m[2]?+m[1]/100:+m[1]:V)(NR.exec(v));};
const toS=v=>{const k=T(v);return k==='s'||k==='e'?v:k==='z'?'':k==='b'?(v?'TRUE':'FALSE'):v===0?'0':''+Number(v.toPrecision(15));};
const toB=v=>{const k=T(v);return k==='b'||k==='e'?v:k==='z'?false:k==='n'?v!==0:(u=>u==='TRUE'?true:u==='FALSE'?false:V)(v.toUpperCase());};
const cmpV=(a,b)=>{
let ka=T(a),kb=T(b);
if(ka==='z'&&kb==='z')return 0;
if(ka==='z'){a=kb==='n'?0:kb==='s'?'':false;ka=kb;}
else if(kb==='z'){b=ka==='n'?0:ka==='s'?'':false;kb=ka;}
const ra='nsb'.indexOf(ka),rb='nsb'.indexOf(kb);
if(ra!==rb)return ra<rb?-1:1;
if(ra===1){const x=a.toLowerCase(),y=b.toLowerCase();return x<y?-1:x>y?1:0;}
return+a<+b?-1:+a>+b?1:0;
};
const evN=x=>toN(ev(x)),evS=x=>toS(ev(x)),evB=x=>toB(ev(x)),evI=x=>{const v=evN(x);return v?.e?v:tr(v);};
const cv=(c,r)=>{
const x=G.get(r*32+c);
if(!x)return null;if(!x.F)return x.v;if(x.o)return C;
if(x.v===undefined){const v=ev(x.p.a);x.v=v===null?0:v;}
return x.v;
};
const rq=n=>n[0]==='g'?n.slice(1):n[0]==='r'?[n[1],n[2],n[1],n[2]]:0;
const cs=q=>{const o=[];for(let r=q[1];r<=q[3];r++)for(let c=q[0];c<=q[2];c++)o.push(cv(c,r));return o;};
const ag=(a,fn)=>{
const o=[];
for(const x of a){const q=rq(x);if(q){for(const v of cs(q)){if(v?.e)return v;if(T(v)==='n')o.push(v);}}else{const v=evN(x);if(v?.e)return v;o.push(v);}}
return fn(o);
};
const sum=xs=>xs.reduce((p,x)=>p+x,0),mm=(a,k)=>ag(a,xs=>xs.length?xs.reduce((m,x)=>(k?x>m:x<m)?x:m,xs[0]):0);
const bad=(a,l,h=l)=>a.length<l||a.length>h;
const lkp=(v,ls,t)=>{
const kv=T(v);let b=-1;
for(let k=0;k<ls.length;k++){
const x=ls[k];if(T(x)!==kv)continue;
const o=cmpV(x,v);if(t===0){if(o===0)return k;}else if(t===1?o<=0:o>=0)b=k;else break;
}
return b;
};
const side=(a,l)=>{
if(bad(a,1,2))return V;
const t=evS(a[0]);if(t?.e)return t;
const n=a.length===2?evI(a[1]):1;if(n?.e)return n;
return n<0?V:l?t.slice(0,n):n===0?'':t.slice(-n);
};
const dp=(a,k)=>{
if(bad(a,1))return V;
let n=evN(a[0]);if(n?.e)return n;n=fl(n);
if(!isFinite(n)||n<61||n>2958465)return M;
const dt=new Date(EP+n*MS);
return[dt.getUTCFullYear(),dt.getUTCMonth()+1,dt.getUTCDate()][k];
};
const fns={
SUM:a=>ag(a,xs=>fin(sum(xs))),
AVERAGE:a=>ag(a,xs=>xs.length?fin(sum(xs)/xs.length):D),
MIN:a=>mm(a,0),MAX:a=>mm(a,1),
COUNT:a=>{
let n=0;
for(const x of a){const q=rq(x);if(q){for(const v of cs(q))if(T(v)==='n')n++;}else{const v=ev(x),k=T(v);if(k==='n'||k==='b'||(k==='s'&&!toN(v)?.e))n++;}}
return n;
},
IF:a=>bad(a,2,3)?V:(c=>c?.e?c:c?ev(a[1]):a.length===3?ev(a[2]):false)(evB(a[0])),
VLOOKUP:a=>{
if(bad(a,3,4))return V;
const v=ev(a[0]);if(v?.e)return v;if(v===null)return A;
const q=rq(a[1]);if(!q)return V;
const col=evI(a[2]);if(col?.e)return col;
const ap=a.length===4?evB(a[3]):true;if(ap?.e)return ap;
if(col<1)return V;if(col>q[2]-q[0]+1)return R;
const k=lkp(v,cs([q[0],q[1],q[0],q[3]]),ap?1:0);
return k<0?A:cv(q[0]+col-1,q[1]+k);
},
INDEX:a=>{
if(bad(a,2,3))return V;
const q=rq(a[0]);if(!q)return V;
let rw=evI(a[1]);if(rw?.e)return rw;let cl=1;
if(a.length===3){cl=evI(a[2]);if(cl?.e)return cl;}else if(q[1]===q[3]&&q[2]>q[0]){cl=rw;rw=1;}
if(rw<1||cl<1)return V;if(rw>q[3]-q[1]+1||cl>q[2]-q[0]+1)return R;
return cv(q[0]+cl-1,q[1]+rw-1);
},
MATCH:a=>{
if(bad(a,2,3))return V;
const v=ev(a[0]);if(v?.e)return v;if(v===null)return A;
const q=rq(a[1]);if(!q)return V;
let t=1;if(a.length===3){t=evI(a[2]);if(t?.e)return t;t=sg(t);}
if(q[1]!==q[3]&&q[0]!==q[2])return A;
const k=lkp(v,cs(q),t);return k<0?A:k+1;
},
CONCAT:a=>{let s='';for(const x of a){const q=rq(x);for(const v of q?cs(q):[ev(x)]){const t=toS(v);if(t?.e)return t;s+=t;}}return s;},
LEFT:a=>side(a,1),RIGHT:a=>side(a,0),
LEN:a=>bad(a,1)?V:(t=>t?.e?t:t.length)(evS(a[0])),
DATE:a=>{
if(bad(a,3))return V;
const p=[];for(const x of a){const n=evI(x);if(n?.e)return n;p.push(n);}
const[y,m,d]=p;if(y<1900||y>9999)return M;
const s=fl((Date.UTC(y,m-1,d)-EP)/MS);
return isFinite(s)&&s>=61&&s<=2958465?s:M;
},
YEAR:a=>dp(a,0),MONTH:a=>dp(a,1),DAY:a=>dp(a,2)
};
function ev(n){
const k=n[0];
if(k==='v')return n[1];
if(k==='r')return cv(n[1],n[2]);
if(k==='g')return V;
if(k==='u'){const v=ev(n[2]);if(n[1]==='+')return v;const x=toN(v);return x?.e?x:x===0?0:-x;}
if(k==='p'){const x=evN(n[2]);return x?.e?x:x/100;}
if(k==='f')return Object.hasOwn(fns,n[1])?fns[n[1]](n[2]):N;
const a=ev(n[2]),b=ev(n[3]),o=n[1];
if(o==='&'){const s=toS(a);if(s?.e)return s;const t=toS(b);return t?.e?t:s+t;}
if('=<>'.includes(o[0])){
if(a?.e)return a;if(b?.e)return b;
const c=cmpV(a,b);
return o==='='?c===0:o==='<>'?c!==0:o==='<'?c<0:o==='>'?c>0:o==='<='?c<=0:c>=0;
}
const x=toN(a);if(x?.e)return x;
const y=toN(b);if(y?.e)return y;
if(o==='+')return fin(x+y);
if(o==='-')return fin(x-y);
if(o==='*')return fin(x*y);
if(o==='/')return y===0?D:fin(x/y);
if(x===0&&y===0)return M;
if(x===0&&y<0)return D;
const p=x**y;return Number.isNaN(p)?M:fin(p);
}
return F.map(f=>{
const v=cv(f.c,f.r),k=T(v);
return`${f.l}\t${k==='e'?v.e:k==='b'?(v?'TRUE':'FALSE'):k==='s'?JSON.stringify(v):String(v===0?0:v)}\n`;
}).join('');
}

const I=process.env.MAKEFUN_INPUT_DIR??'/input',O=process.env.MAKEFUN_OUTPUT_DIR??'/output';
for(const d of readdirSync(I,{withFileTypes:true}))if(d.isDirectory()){
mkdirSync(`${O}/${d.name}`,{recursive:true});
writeFileSync(`${O}/${d.name}/values.txt`,run(readFileSync(`${I}/${d.name}/workbook.txt`,'utf8')));
}
