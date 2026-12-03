import*as F from'node:fs';
const{MAKEFUN_INPUT_DIR:I='/input',MAKEFUN_OUTPUT_DIR:O='/output'}=process.env,E=s=>({e:s}),isE=v=>v instanceof Object;
const[ED,EV,ER,EA,EN,EU,EC]='#DIV/0! #VALUE! #REF! #NAME? #N/A #NUM! #CIRC!'.split(' ').map(E);
const T=/\s*(?:(\d+(?:\.\d+)?)|("(?:[^"]|"")*")|(\$?[A-Z]\$?\d+(?::\$?[A-Z]\$?\d+)?)(?![\w.(])|([A-Za-z_][\w.]*)|(<>|<=|>=|[-+*/^&=<>%(),]))/y;
function parse(s){const t=[];let m;T.lastIndex=0;while(T.lastIndex<s.length&&(m=T.exec(s)))t.push(m);let i=0;const op=v=>t[i]?.[5]==v,bin=(n,o)=>()=>{let a=n();while(t[i]&&o.includes(t[i][5]))a=['b',t[i++][5],a,n()];return a;};const prim=()=>{const x=t[i++];if(x[1])return['l',+x[1]];if(x[2])return['l',x[2].slice(1,-1).replaceAll('""','"')];if(x[3]){const[p,q=p]=x[3].replaceAll('$','').split(':').map(s=>[s.charCodeAt(0)-64,+s.slice(1)]);return['g',Math.min(p[0],q[0]),Math.min(p[1],q[1]),Math.max(p[0],q[0]),Math.max(p[1],q[1]),p==q];}if(x[4]){const w=x[4].toUpperCase();if(!op('('))return w=='TRUE'?['l',!0]:w=='FALSE'?['l',!1]:['name'];const a=[];for(i++;!op(')');op(',')&&i++)a.push(cmp());i++;return['f',w,a];}const e=cmp();i++;return e;};const un=()=>op('-')||op('+')?['n',t[i++][5],un()]:prim(),pct=()=>{let a=un();for(;op('%');i++)a=['p',a];return a;};let cmp=pct;for(const o of[['^'],['*','/'],['+','-'],['&'],['=','<>','<','>','<=','>=']])cmp=bin(cmp,o);return cmp();}
const NT=/^[+-]?(\d+(\.\d*)?|\.\d+)([eE][+-]?\d+)?(%?)$/;
function toNum(v){if(typeof v=='number')return v;if(typeof v=='boolean')return v?1:0;if(v===null)return 0;const s=v.trim();if(!NT.test(s))throw EV;return s.endsWith('%')?Number(s.slice(0,-1))/100:Number(s);}
const toText=v=>typeof v=='string'?v:v===null?'':typeof v=='boolean'?v?'TRUE':'FALSE':String(Number(v.toPrecision(15)));
function toBool(v){if(typeof v=='boolean')return v;if(typeof v=='number')return v!==0;if(v===null)return!1;const s=v.toLowerCase();if(s=='true')return!0;if(s=='false')return!1;throw EV;}
const toInt=v=>Math.trunc(toNum(v)),rk=v=>typeof v=='number'?0:typeof v=='string'?1:2,z=(v,o)=>v===null?o===null?0:typeof o=='number'?0:typeof o=='string'?'':!1:v;
function compare(a,b){a=z(a,b);b=z(b,a);const x=rk(a),y=rk(b);if(x!=y)return x-y;if(!x)return a<b?-1:a>b?1:0;if(x==1){const s=a.toLowerCase(),t=b.toLowerCase();return s<t?-1:s>t?1:0;}return a==b?0:a?1:-1;}
const CM={'=':c=>c==0,'<>':c=>c!=0,'<':c=>c<0,'>':c=>c>0,'<=':c=>c<=0,'>=':c=>c>=0};
function workbook(text){const C=new Map(),FS=new Set(),nm=(c,r)=>String.fromCharCode(64+c)+r;
for(const line of text.split('\n')){if(!line)continue;const[ref,s]=line.split('\t');if(s[0]=='='){C.set(ref,parse(s.slice(1)));FS.add(ref);}else C.set(ref,s[0]=="'"?s.slice(1):s=='TRUE'?true:s=='FALSE'?false:/^-?\d+(\.\d+)?$/.test(s)?+s:s);}
const edges=new Map(),col=(nd,st)=>{if(!Array.isArray(nd))return;if(nd[0]=='g'){for(let r=nd[2];r<=nd[4];r++)for(let c=nd[1];c<=nd[3];c++){const f=nm(c,r);if(FS.has(f))st.add(f);}return;}for(const p of nd)col(p,st);};
for(const ref of FS){const st=new Set();col(C.get(ref),st);edges.set(ref,st);}
const circ=new Set();for(const ref of FS){const seen=new Set(),st=[...edges.get(ref)];while(st.length){const n=st.pop();if(n==ref){circ.add(ref);break;}if(seen.has(n))continue;seen.add(n);for(const x of edges.get(n)??[])st.push(x);}}
const memo=new Map(),soft=nd=>{try{return ev(nd)}catch(e){return e}},cv=ref=>{if(memo.has(ref))return memo.get(ref);let v;if(circ.has(ref))v=EC;else v=C.has(ref)?FS.has(ref)?soft(C.get(ref)):C.get(ref):null;memo.set(ref,v);return v;};
const rc=nd=>{const o=[];for(let r=nd[2];r<=nd[4];r++)for(let c=nd[1];c<=nd[3];c++)o.push(cv(nm(c,r)));return o;},cell=(c,r)=>{const v=cv(nm(c,r));if(isE(v))throw v;return v;},G=a=>{if(a[0]!='g')throw EV;return a;},SR=s=>{if(s<61||s>2958465)throw EU;return s;};
const lookup=(L,v,t)=>{let last=-1;for(let i=0;i<L.length;i++){const c=L[i];if(c===null||isE(c)||rk(c)!=rk(v))continue;const d=compare(c,v);if(!t){if(!d)return i;}else if(t>0){if(d>0)break;last=i;}else{if(d<0)break;last=i;}}return t?last:-1;};
const it=(A,f,s)=>{for(const a of A)if(a[0]=='g')for(const v of rc(a))f(v,1);else f(s?soft(a):ev(a),0);};
function ev(nd){switch(nd[0]){case'l':return nd[1];case'name':throw EA;case'g':if(!nd[5])throw EV;return cell(nd[1],nd[2]);case'n':{const v=ev(nd[2]);return nd[1]=='+'?v:-toNum(v);}case'p':return toNum(ev(nd[1]))/100;case'b':return evBin(nd);case'f':return evFn(nd);}}
function evBin(nd){const o=nd[1],a=ev(nd[2]),b=ev(nd[3]);if(o=='&')return toText(a)+toText(b);if(CM[o])return CM[o](compare(a,b));const x=toNum(a),y=toNum(b);let r;if(o=='/'){if(!y)throw ED;r=x/y;}else if(o=='^'){if(!x&&!y)throw EU;if(!x&&y<0)throw ED;r=Math.pow(x,y);if(r!==r)throw EU;}else r=o=='+'?x+y:o=='-'?x-y:x*y;if(!isFinite(r))throw EU;return r;}
const MM={SUM:[1,999],AVERAGE:[1,999],MIN:[1,999],MAX:[1,999],CONCAT:[1,999],IF:[2,3],LEFT:[1,2],RIGHT:[1,2],LEN:[1,1],VLOOKUP:[3,4],INDEX:[2,3],MATCH:[2,3],DATE:[3,3],YEAR:[1,1],MONTH:[1,1],DAY:[1,1]};
function evFn(nd){const fn=nd[1],A=nd[2],n=A.length,mm=MM[fn];if(mm&&(n<mm[0]||n>mm[1]))throw EV;
if(['SUM','AVERAGE','MIN','MAX'].includes(fn)){const ns=[];it(A,(v,r)=>{if(r){if(isE(v))throw v;if(typeof v=='number')ns.push(v);}else ns.push(toNum(v));});if(fn=='MIN'||fn=='MAX')return ns.length?(fn=='MIN'?Math.min(...ns):Math.max(...ns)):0;const s=ns.reduce((p,v)=>p+v,0);if(!isFinite(s))throw EU;if(fn=='SUM')return s;if(!ns.length)throw ED;return s/ns.length;}
if(fn=='COUNT'){let k=0;it(A,(v,r)=>{if(r){if(typeof v=='number')k++;}else if(!isE(v)&&(typeof v=='number'||typeof v=='boolean'||typeof v=='string'&&NT.test(v.trim())))k++;},1);return k;}
if(fn=='IF')return toBool(ev(A[0]))?ev(A[1]):n==3?ev(A[2]):false;
if(fn=='CONCAT'){let o='';it(A,(v,r)=>{if(r&&isE(v))throw v;o+=toText(v);});return o;}
if(fn=='LEFT'||fn=='RIGHT'){const s=toText(ev(A[0]));let k=1;if(n==2)k=toInt(ev(A[1]));if(k<0)throw EV;return fn=='LEFT'?s.slice(0,k):k?s.slice(-k):'';}
if(fn=='LEN')return toText(ev(A[0])).length;
if(fn=='VLOOKUP'){const v=ev(A[0]);if(v===null)throw EN;const g=G(A[1]),col=toInt(ev(A[2]));let ap=true;if(n==4)ap=toBool(ev(A[3]));const w=g[3]-g[1]+1;if(col<1)throw EV;if(col>w)throw ER;const all=rc(g),fc=all.filter((_,i)=>i%w==0),h=lookup(fc,v,ap?1:0);if(h<0)throw EN;const o=all[h*w+col-1];if(isE(o))throw o;return o;}
if(fn=='INDEX'){const g=G(A[0]),h=g[4]-g[2]+1,w=g[3]-g[1]+1,a=toInt(ev(A[1]));let r,c;if(n==2){if(h==1&&w>1){r=1;c=a;}else{r=a;c=1;}}else{r=a;c=toInt(ev(A[2]));}if(r<1||c<1)throw EV;if(r>h||c>w)throw ER;return cell(g[1]+c-1,g[2]+r-1);}
if(fn=='MATCH'){const v=ev(A[0]);if(v===null)throw EN;const g=G(A[1]);let t=1;if(n==3)t=Math.sign(toInt(ev(A[2])));if(g[4]-g[2]+1>1&&g[3]-g[1]+1>1)throw EN;const h=lookup(rc(g),v,t);if(h<0)throw EN;return h+1;}
if(fn=='DATE'){const y=toInt(ev(A[0])),m=toInt(ev(A[1])),d=toInt(ev(A[2]));if(y<1900||y>9999)throw EU;return SR(Date.UTC(y,m-1,d)/864e5+25569);}
if(['YEAR','MONTH','DAY'].includes(fn)){const s=SR(Math.floor(toNum(ev(A[0])))),d=new Date((s-25569)*864e5);return fn=='YEAR'?d.getUTCFullYear():fn=='MONTH'?d.getUTCMonth()+1:d.getUTCDate();}
throw EA;}
return{f:FS,c:cv};}
const fmt=v=>isE(v)?v.e:v===null?'0':typeof v=='number'?String(v):typeof v=='string'?JSON.stringify(v):v?'TRUE':'FALSE';
for(const id of F.readdirSync(I).sort()){const W=workbook(F.readFileSync(I+'/'+id+'/workbook.txt','utf8'));let o='';for(const r of W.f)o+=r+'\t'+fmt(W.c(r))+'\n';F.mkdirSync(O+'/'+id,{recursive:true});F.writeFileSync(O+'/'+id+'/values.txt',o||'\n');}
