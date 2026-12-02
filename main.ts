import fs from"fs";
const eV={e:"#VALUE!"},eN={e:"#N/A"},eR={e:"#REF!"},eD={e:"#DIV/0!"},eU={e:"#NUM!"},eC={e:"#CIRC!"},eM={e:"#NAME?"};
const I=v=>v&&v.e!==undefined,th=v=>{if(I(v))throw v;return v;},Y=x=>isFinite(x)?x:eU,NR=/^\s*([+-]?(?:\d+(?:\.\d*)?|\.\d+)(?:[eE][+-]?\d+)?)\s*(%?)\s*$/;
const N=v=>{
if(typeof v=="number")return v;
if(v==null)return 0;
if(typeof v=="boolean")return+v;
const m=NR.exec(v);
if(!m)throw eV;
return +m[1]/(m[2]?100:1);
},T=v=>{
if(typeof v=="string")return v;
if(v==null)return"";
th(v);
if(typeof v=="boolean")return v?"TRUE":"FALSE";
return""+(+v.toPrecision(15));
},B=v=>{
if(typeof v=="boolean")return v;
if(v==null)return false;
if(typeof v=="number")return v!=0;
const u=v.toUpperCase();
if(u!="TRUE"&&u!="FALSE")throw eV;
return u=="TRUE";
};
const R=v=>typeof v=="number"?0:typeof v=="string"?1:2,O=(a,b)=>{
const z=(v,o)=>v??(typeof o=="number"?0:typeof o=="string"?"":false);
a=z(a,b);
b=z(b,a);
const x=R(a),y=R(b);
if(x!=y)return(x>y)-(x<y);
if(x==1)a=a.toLowerCase(),b=b.toLowerCase();
return(a>b)-(a<b);
},C=s=>s[0]=="'"?s.slice(1):s=="TRUE"?true:s=="FALSE"?false:/^-?\d+(\.\d+)?$/.test(s)?+s:s;
const cl=s=>[s.charCodeAt(0)-64,+s.slice(1)],G=s=>{
let i=0;
const dp=new Set();
const P={"=":1,"<>":1,"<":1,">":1,"<=":1,">=":1,"&":2,"+":3,"-":3,"*":4,"/":4,"^":5};
const sp=()=>{while(s[i]==" ")i++;return s[i];};
const ex=p=>{
let l;
const c=sp();
if(/\d/.test(c)){
const m=/^\d+(?:\.\d+)?/.exec(s.slice(i));
i+=m[0].length;
l=["l",+m[0]];
}else if(c=='"'){
const m=/^"(?:[^"]|"")*"/.exec(s.slice(i));
if(!m)throw 0;
l=["l",m[0].slice(1,-1).replaceAll('""','"')];
i+=m[0].length;
}else if(c&&/[A-Za-z_$]/.test(c)){
const m=/^[A-Za-z_$][A-Za-z0-9_.$:]*/.exec(s.slice(i));
const w=m[0];
i+=w.length;
const u=w.toUpperCase();
const z=w.replaceAll("$","").split(":");
const q=z.length<3&&z.every(p=>/^[A-Z][1-9]\d?\d?$/.test(p));
if(q&&s[i]!="("){
const a=cl(z[0]),b=cl(z[1]||z[0]);
l=["g",Math.min(a[0],b[0]),Math.min(a[1],b[1]),Math.max(a[0],b[0]),Math.max(a[1],b[1])];
for(let rr=l[2];rr<=l[4];rr++)for(let cc=l[1];cc<=l[3];cc++)dp.add(rr*32+cc);
}else{
if(w.includes("$"))throw 0;
if(s[i]=="("){
i++;
const as=[];
if(sp()!=")"){do{as.push(ex(0));}while(sp()==","&&i++);}
if(sp()!=")")throw 0;
i++;
l=["f",u,as];
}else if(u=="TRUE"||u=="FALSE")l=["l",u=="TRUE"];
else l=["m",u];
}
}else if(c=="("){
i++;
l=ex(0);
if(sp()!=")")throw 0;
i++;
}else if(c=="-"||c=="+"){
i++;
l=["u",ex(6),c];
}else throw 0;
while(sp()=="%"){i++;l=["p",l];}
for(;;){
const o2=s[i]+s[i+1];
const o=P[o2]?o2:s[i];
const b=P[o];
if(!b||b<=p)break;
i+=o.length;
l=["b",o,l,ex(b)];
}
return l;
};
const a=ex(0);
sp();
if(i<s.length)throw 0;
return[a,dp];
};
const S=cells=>{
const at=[],fl=[];
for(const c of cells){
const f=c.content[0]=="=";
if(f){const[a,d]=G(c.content.slice(1));c.ast=a;c.dp=d;}else{c.ast=null;c.value=C(c.content);}
at[c.r*32+c.c]=c;
if(f)fl.push(c);
}
for(const f of fl)f.deps=[...f.dp].map(k=>at[k]).filter(x=>x&&x.ast);
const circ=[];
for(const f of fl){
const v=[];
const d=w=>w===f||!v.includes(w)&&v.push(w)&&w.deps.some(d);
if(f.deps.some(d))circ.push(f);
}
const V=(c,r)=>{
const x=at[r*32+c];
if(!x||!x.ast)return x?x.value:null;
if(circ.includes(x))return eC;
if(x.value===undefined)try{x.value=e(x.ast)??0;}catch(z){x.value=z;}
return x.value;
};
const A=n=>n[0]=="g"?n:null;
const D=q=>{
const o=[];
for(let r=q[2];r<=q[4];r++)for(let c=q[1];c<=q[3];c++)o.push(V(c,r));
return o;
};
const U=as=>{
const o=[];
for(const a of as){
const q=A(a);
if(q)for(const v of D(q)){th(v);if(typeof v=="number")o.push(v);}
else o.push(N(e(a)));
}
return o;
};
const L=(v,ls,t)=>{
let f=-1,k=-1;
for(const x of ls){
k++;
if(x==null||I(x)||R(x)!=R(v))continue;
const o=O(x,v);
if(t==0){if(o==0)return k;}
else{if(o*t<=0)f=k;else break;}
}
if(f<0)throw eN;
return f;
};
const W=v=>Math.trunc(v);
const ck=(a,l,h)=>{if(a.length<l||a.length>h)throw eV;};
const FN={
SUM:a=>Y(U(a).reduce((s,n)=>s+n,0)),
AVERAGE:a=>{const x=U(a);if(!x.length)throw eD;return Y(x.reduce((s,n)=>s+n,0)/x.length);},
MIN:a=>(x=>x.length?Math.min(...x):0)(U(a)),
MAX:a=>(x=>x.length?Math.max(...x):0)(U(a)),
COUNT:a=>{let n=0;for(const x of a){const q=A(x);if(q){n+=D(q).filter(v=>typeof v=="number").length;continue;}try{const v=e(x);if(v!=null){N(v);n++;}}catch{}}return n;},
IF:a=>{ck(a,2,3);return B(e(a[0]))?e(a[1]):a.length==3?e(a[2]):false;},
VLOOKUP:a=>{ck(a,3,4);const v=e(a[0]);if(v==null)throw eN;const q=A(a[1]);if(!q)throw eV;const c=W(N(e(a[2])));const p=a.length<4||B(e(a[3]));if(c<1)throw eV;if(c>q[3]-q[1]+1)throw eR;const k=L(v,D(["g",q[1],q[2],q[1],q[4]]),p?1:0);return th(V(q[1]+c-1,q[2]+k));},
INDEX:a=>{ck(a,2,3);const q=A(a[0]);if(!q)throw eV;let r=W(N(e(a[1]))),c=1;if(a.length==3)c=W(N(e(a[2])));else if(q[2]==q[4]&&q[3]>q[1]){c=r;r=1;}if(r<1||c<1)throw eV;if(r>q[4]-q[2]+1||c>q[3]-q[1]+1)throw eR;return th(V(q[1]+c-1,q[2]+r-1));},
MATCH:a=>{ck(a,2,3);const v=e(a[0]);if(v==null)throw eN;const q=A(a[1]);if(!q)throw eV;let t=1;if(a.length==3)t=Math.sign(W(N(e(a[2]))));if(q[2]!=q[4]&&q[1]!=q[3])throw eN;return L(v,D(q),t)+1;},
CONCAT:a=>a.flatMap(x=>{const q=A(x);return q?D(q).map(T):[T(e(x))];}).join(""),
LEFT:a=>s(a,1),
RIGHT:a=>s(a,0),
LEN:a=>{ck(a,1,1);return T(e(a[0])).length;},
DATE:a=>{ck(a,3,3);const[y,m,d]=a.map(x=>W(N(e(x))));if(y<1900||y>9999)throw eU;const s=(Date.UTC(y,m-1,d)+2209161600000)/864e5;if(s<61||s>2958465)throw eU;return s;},
YEAR:a=>p(a,0),
MONTH:a=>p(a,1),
DAY:a=>p(a,2),
};
function s(a,l){
ck(a,1,2);
const t=T(e(a[0]));
const n=a.length==2?W(N(e(a[1]))):1;
if(n<0)throw eV;
return l?t.slice(0,n):n==0?"":t.slice(-n);
}
function p(a,k){
ck(a,1,1);
let n=W(N(e(a[0])));
if(n<61||n>2958465)throw eU;
const d=new Date(n*864e5-2209161600000);
return[d.getUTCFullYear(),d.getUTCMonth()+1,d.getUTCDate()][k];
}
const e=n=>{
const k=n[0];
if(k=="l")return n[1];
if(k=="g"){
if(n[1]==n[3]&&n[2]==n[4])return th(V(n[1],n[2]));
throw eV;
}
if(k=="m")throw eM;
if(k=="u")return n[2]=="+"?e(n[1]):-N(e(n[1]))||0;
if(k=="p")return N(e(n[1]))/100;
if(k=="f"){if(!Object.hasOwn(FN,n[1]))throw eM;return FN[n[1]](n[2]);}
const o=n[1],a=e(n[2]),b=e(n[3]);
if(o=="&")return T(a)+T(b);
if("=<>".includes(o[0])){
const r=O(a,b);
return o=="="?r==0:o=="<>"?r!=0:o=="<"?r<0:o==">"?r>0:o=="<="?r<=0:r>=0;
}
const x=N(a);
const y=N(b);
if(o!="^"&&o!="/")return Y(o=="+"?x+y:o=="-"?x-y:x*y);
if(o=="/"){if(y==0)throw eD;return Y(x/y);}
if(x==0){if(y==0)throw eU;if(y<0)throw eD;}
if(isNaN(x**y))throw eU;
return Y(x**y);
};
return[V,fl];
},F=v=>I(v)?v.e:typeof v=="boolean"?v?"TRUE":"FALSE":typeof v=="string"?JSON.stringify(v):v==null?"0":""+(v||0);
const{MAKEFUN_INPUT_DIR:IN="/input",MAKEFUN_OUTPUT_DIR:OU="/output"}=process.env;
for(const id of fs.readdirSync(IN)){
const t=fs.readFileSync(IN+"/"+id+"/workbook.txt","utf8");
const cs=[];
for(const l of t.split("\n")){
if(!l)continue;
const i=l.indexOf("\t");
cs.push({ref:l.slice(0,i),c:l.charCodeAt(0)-64,r:+l.slice(1,i),content:l.slice(i+1)});
}
const[V,fm]=S(cs);
fs.mkdirSync(OU+"/"+id,{recursive:true});
let o="";
for(const x of fm)o+=x.ref+"\t"+F(V(x.c,x.r))+"\n";
fs.writeFileSync(OU+"/"+id+"/values.txt",o);
}
