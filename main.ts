import * as fs from 'node:fs';
const [V,D,R,U,A,N,C]='#VALUE! #DIV/0! #REF! #NAME? #N/A #NUM! #CIRC!'.split(' ').map(Symbol);
const {floor:f,trunc:t,min,max,pow}=Math,rank={number:0,string:1,boolean:2},T=x=>rank[typeof x];
const tf={__proto__:null,TRUE:true,FALSE:false},zero=[0,'',false],up=x=>String(x).toUpperCase();
const err=x=>typeof x==='symbol',ok=x=>{if(err(x))throw x;return x},fin=x=>ok(isFinite(x)?x:N);
function safe(fn,x){try{return fn(x)}catch(e){if(err(e))return e;throw e}}
function num(x){
 if(T(x)!==1)return +ok(x);
 const m=/^([+-]?(?:\d+\.?\d*|\.\d+)(?:e[+-]?\d+)?)\s*(%?)$/i.exec(x.trim());
 return m?+m[1]/(m[2]?100:1):ok(V);
}
const bool=x=>T(x)===1?ok(tf[up(x)]??V):x!==null&&x!==false&&x!==0;
const str=(x,o)=>T(x)===2?up(x):o?T(x)===1?JSON.stringify(x):x.description??x:T(x)===0?String(+x.toPrecision(15)):x??'';
function cmp(a,b){
 a??=zero[T(b)];b??=zero[T(a)];const i=T(a),j=T(b);
 if(i===1&&j===1){a=a.toLowerCase();b=b.toLowerCase()}
 return i-j||+(a>b)-(a<b);
}
const id=s=>s.charCodeAt(0)-65+32*s.slice(1),col=i=>i&31,ref=x=>x[0]>=32;
const op='= <> < > <= >= & + - * / ^ % SUM AVERAGE MIN MAX COUNT CONCAT IF INDEX MATCH VLOOKUP LEFT RIGHT LEN DATE YEAR MONTH DAY'.split(' '),p='1111112334456',ar=[24,24,24,48,12,12,4,16,4,4,4];
function parse(s,rs){
 const a=s.match(/"[^"]*(?:""[^"]*)*"|[\w.$]+(?::[\w.$]+)?|<>|[<>]=|\S/g);let i=0;
 function e(k=0){
  const x=a[i++];let v,o;
  if(x==='('){v=e();i++}else if(x==='+'||x==='-')v=[x==='+'?7:8,e(6)];
  else if(a[i]==='('){v=[op.indexOf(up(x))];if(a[++i]!==')')do{v.push(e())}while(a[i++]===',');else i++}
  else if(/^\$?[A-Z]\$?[1-9]\d{0,2}(?::|$)/.test(x)){
   const [l,h]=x.replaceAll('$','').split(':').map(id);
   v=h?[(min(l,h)&~31)+min(col(l),col(h)),(max(l,h)&~31)+max(col(l),col(h))]:[l];rs.push(v);
  }else v=x[0]==='"'?x.slice(1,-1).replaceAll('""','"'):/^\d/.test(x)?+x:tf[up(x)]??U;
  while(p[o=op.indexOf(a[i])]>k){i++;v=o===12?[o,v]:[o,v,e(+p[o])]}
  return v;
 }return e();
}
function* cells([a,b=a]){for(let w=col(b-a);a<=b;a+=32)for(let i=0;i<=w;i++)yield a+i}
function serial(y,m,d){
 if(y<1900||y>9999)throw N;
 const n=y*12+(m-1);y=f(n/12);m=n-y*12+1;y-=m<=2;
 const e=f(y/400);y-=400*e;
 return e*146097+(365*y+f(y/4)-f(y/100)+(f((153*(m+(m>2?-3:9))+2)/5)+1-1))-719468+(d-1)+25569;
}
function book(s){
 const v=[],a=[],r=[],ids=[],seen=[];
 for(const [,b,x] of s.matchAll(/^([A-Z]\d+)\t([^\n]*)/gm)){
  const i=id(b);if(x[0]==='='){ids.push(i);a[i]=parse(x.slice(1),r[i]=[])}
  else v[i]=tf[x]??(/^-?\d+(\.\d+)?$/.test(x)?+x:x.replace(/^'/,''));
 }
 for(const i of ids)r[i]=ids.filter(j=>r[i].some(([a,b=a])=>j>=a&&j<=b&&col(j-a)<=col(b-a)));
 for(const i of ids){const dfs=j=>seen[j]!==i&&(seen[j]=i,r[j].some(k=>k===i||dfs(k)));if(dfs(i))v[i]=C}
 const get=i=>v[i]??(i in a?v[i]=safe(run,a[i])??0:null);
 function run(a){
  if(!Array.isArray(a))return ok(a);
  const [o,b,c,d]=a,x=(i=1,v)=>run(a[i]??v),n=i=>num(x(i)),k=i=>t(num(x(i,1)));
  if(o>=32)return ok(b===undefined?get(o):V);
  if(o<0)throw U;
  if(o<6){const q=cmp(x(),x(2));return [!q,!!q,q<0,q>0,q<=0,q>=0][o]}
  if(o<13){
   if(o===6)return str(x())+str(x(2));
   if(c===undefined)return o===7?x():o===8?-n():n()/100;
   const u=n(),v=n(2);if(o===10&&v===0)throw D;if(o===11&&u===0&&v<=0)throw v?D:N;
   return fin(o===11?pow(u,v):[u+v,u-v,u*v,u/v][o-7]);
  }
  if(o<19){
   let r=o===18?'':0,l=0;
   for(const p of a.slice(1))for(let v of ref(p)?Array.from(cells(p),get):[safe(run,p)]){
    if(o===17)r+=ref(p)?T(v)===0:v!==null&&!err(safe(num,v));
    else if(o===18)r+=str(ok(v));
    else if(T(ok(v))===0||!ref(p)){v=num(v);if(o<15)r+=v;else if(!l||(o===15?v<r:v>r))r=v;l++}
   }return o===13?fin(r):o===14?l?fin(r/l):ok(D):r;
  }
  if(a.length>5||!(ar[o-19]>>a.length&1))throw V;
  if(o===19)return bool(x())?x(2):x(3,false);
  if(o<=22){
   const ix=o===20,mt=o===21,key=ix?0:x(),p=ix?b:c;if(key===null)throw A;if(!ref(p))throw V;
   const [lo,hi=lo]=p,h=(hi-lo)>>5,w=col(hi-lo);let r=ix?k(2)-1:0,j=mt?0:k(3)-1;
   if(ix&&d===undefined&&!h&&w){j=r;r=0}
   const m=ix?0:mt?k(3):+bool(x(4,true));if(mt&&h&&w)throw A;ok(r<0||j<0?V:r>h||j>w?R:0);
   if(ix)return ok(get(lo+32*r+j));
   const step=mt&&!h?1:32;let hit=-1;
   for(let i=lo;i<=hi;i+=step){const v=get(i);if(T(v)!==T(key))continue;const q=cmp(v,key);if(m===0){if(q)continue;hit=i;break}if(m>0?q>0:q<0)break;hit=i}
   return hit<0?ok(A):mt?(hit-lo)/step+1:ok(get(hit+j));
  }
  if(o<26){const s=str(x());if(o===25)return s.length;const j=k(2);return ok(j<0?V:o===23?s.slice(0,j):s.slice(j===0?s.length:-j))}
  const z=o===26?serial(k(1),k(2),k(3)):f(n());if(z<61||z>2958465)throw N;
  return o===26?z:new Date((z-25569)*864e5)['getUTC'+['FullYear','Month','Date'][o-27]]()+ +(o===28);
 }
 return ids.map(i=>String.fromCharCode(65+col(i))+(i>>5)+'\t'+str(get(i),1)+'\n').join('');
}
const {MAKEFUN_INPUT_DIR:I='/input',MAKEFUN_OUTPUT_DIR:O='/output'}=process.env;
for(const i of fs.readdirSync(I)){const o=O+'/'+i;fs.mkdirSync(o,{recursive:true});fs.writeFileSync(o+'/values.txt',book(fs.readFileSync(I+'/'+i+'/workbook.txt','utf8')))}
