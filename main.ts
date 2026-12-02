import * as fs from 'node:fs';
const [V,D,N,R,A,U,C]='#VALUE! #DIV/0! #NUM! #REF! #N/A #NAME? #CIRC!'.split(' ').map(code=>Symbol(code));
const bad=x=>typeof x==='symbol';
function ok(x){if(bad(x))throw x;return x}
function attempt(f,x){try{return f(x)}catch(e){if(bad(e))return e;throw e}}
const finite=x=>ok(Number.isFinite(x)?x:N);
const tf={__proto__:null,TRUE:true,FALSE:false};
const S='string',B='boolean',F='number';
const str=x=>typeof x===F?String(+x.toPrecision(15)):typeof x===B?String(x).toUpperCase():x??'';
const bool=x=>typeof x===S?ok(tf[x.toUpperCase()]??V):x!==null&&x!==false&&x!==0;
function num(x){
 if(typeof x!==S)return +ok(x);
 const m=/^([+-]?(?:\d+\.?\d*|\.\d+)(?:e[+-]?\d+)?)\s*(%?)$/i.exec(x.trim());
 return m?+m[1]/(m[2]?100:1):ok(V);
}
const {floor:fl,trunc:tr,min,max,pow}=Math,zero={number:0,string:'',boolean:false};
function order(a,b){
 a??=zero[typeof b];b??=zero[typeof a];
 if(typeof a!==typeof b)return typeof a===F||typeof b===B?-1:1;
 if(typeof a===S){a=a.toLowerCase();b=b.toLowerCase()}
 return +(a>b)-(a<b);
}
const addr=s=>+s.slice(1)*32+s.charCodeAt(0)-65;
const row=n=>n>>5;
const col=n=>n&31;
// Operators, variadic calls, fixed-arity calls.
const ops='= <> < <= > >= & + - * / ^ % SUM AVERAGE MIN MAX COUNT CONCAT IF INDEX MATCH VLOOKUP LEFT RIGHT LEN DATE YEAR MONTH DAY'.split(' ');
const prec=[1,1,1,1,1,1,2,3,3,4,4,5,6], arity=[23,23,23,34,12,12,11,33,11,11,11];
function parse(src,refs){
 const ts=src.match(/"(?:[^"]|"")*"|[a-z_$][\w.$]*(?::[a-z_$][\w.$]*)?|\d+(?:\.\d+)?|<>|[<>]=|\S/gi);
 let i=0;
 function expr(p=0){
  const t=ts[i++];
  let a;
  if(t==='+'||t==='-')a=[t==='+'?7:8,expr(6)];
  else if(t==='('){a=expr();i++}
  else if(t[0]==='"')a=t.slice(1,-1).replaceAll('""','"');
  else if(/^\d/.test(t))a=+t;
  else if(ts[i]==='('){
   a=[ops.indexOf(t.toUpperCase())];
   if(ts[++i]!==')')do{a.push(expr())}while(ts[i++]===',');
   else i++;
  }else if(/^\$?[A-Z]\$?[1-9]\d{0,2}(?::|$)/.test(t)){
   const [x,y]=t.replaceAll('$','').split(':').map(addr);
   a=y===undefined?[x]:[32*min(row(x),row(y))+min(col(x),col(y)),32*max(row(x),row(y))+max(col(x),col(y))];
   refs.push(a);
  }else a=tf[t.toUpperCase()]??U;
  let op;
  while(prec[op=ops.indexOf(ts[i])]>p){i++;a=op===12?[op,a]:[op,a,expr(prec[op])]}
  return a;
 }
 return expr();
}

const box=n=>n[0]>=32;
function* cells(a,b=a){for(let i=a;i<=b;i+=col(i)===col(b)?32-col(b)+col(a):1)yield i}
function dateSerial(y,m,d){
 if(y<1900||y>9999)throw N;
 const months=y*12+(m-1);
 y=fl(months/12);
 m=months-y*12+1;
 if(m<=2)y--;
 const era=fl(y/400);
 y-=era*400;
 // March-based years put leap day last.
 const md=fl((153*(m+(m>2?-3:9))+2)/5)+1-1;
 return 146097*era+(365*y+fl(y/4)-fl(y/100)+md)-719468+(d-1)+25569;
}
function workbook(src){
 const val=[],ast=[],edge=[],ids=[];
 for(const line of src.split('\n'))if(line){
  const [ref,x]=line.split('\t'), i=addr(ref);
  if(x[0]==='='){ids.push(i);ast[i]=parse(x.slice(1),edge[i]=[])}
  else val[i]=tf[x]??(/^-?\d+(?:\.\d+)?$/.test(x)?+x:x.replace(/^'/,''));
 }
 // All branches contribute dependency edges.
 for(const i of ids)edge[i]=ids.filter(j=>edge[i].some(([a,b=a])=>j>=a&&j<=b&&col(j-a)<=col(b-a)));
 const seen=[];
 for(const i of ids){
  const reaches=j=>seen[j]!==i&&(seen[j]=i,edge[j].some(k=>k===i||reaches(k)));
  if(reaches(i))val[i]=C;
 }
 const read=i=>val[i]??(ast[i]===undefined?null:val[i]=attempt(run,ast[i])??0);
 const int=(x=1)=>tr(num(run(x)));
 function run(node){
  if(!Array.isArray(node))return ok(node);
  const [op,a,b,c,d]=node;
  if(op>=32)return ok(a===undefined?read(op):V);
  if(op<0)throw U;
  if(op<13){
   if(op<6){
    const x=order(run(a),run(b));
    return [!x,!!x,x<0,x<=0,x>0,x>=0][op];
   }
   if(op===6)return str(run(a))+str(run(b));
   const v=run(a);
   if(b===undefined)return op===7?v:op===8?-num(v):num(v)/100;
   const x=num(v),y=num(run(b));
   if(op===10&&y===0)throw D;
   if(op===11&&x===0&&y<=0)throw y?D:N;
   return finite(op===7?x+y:op===8?x-y:op===9?x*y:op===10?x/y:pow(x,y));
  }
  if(op<19){
   const g=op-13;
   let total=g===5?'':0,n=0;
   for(const arg of node.slice(1)){
    const ref=box(arg);
    for(let v of ref?Array.from(cells(...arg),read):[attempt(run,arg)]){
     if(g===4)total+=ref?typeof v===F:v!==null&&!bad(attempt(num,v));
     else if(g===5)total+=str(ok(v));
     else if(typeof ok(v)===F||!ref){
      v=num(v);
      if(g<2)total+=v;
      else if(!n||(g===2?v<total:v>total))total=v;
      n++;
     }
    }
   }
   if(g===1)return n?finite(total/n):ok(D);
   return g===0?finite(total):total;
  }
  const limit=arity[op-19],n=node.length-1;
  if(n<tr(limit/10)||n>limit%10)throw V;
  if(op===19)return bool(run(a))?run(b):run(c??false);
  if(op<=22){
   const ix=op===20,match=op===21;
   const key=ix?0:run(a),ref=ix?a:b;
   if(key===null)throw A;
   if(!box(ref))throw V;
   const [lo,hi=lo]=ref,h=row(hi-lo),w=col(hi-lo);
   let r=ix?int(b)-1:0,k=match?0:int(c)-1;
   if(ix&&c===undefined&&!h&&w){k=r;r=0}
   const mode=ix?0:match?int(c):+bool(run(d??true));
   if(match&&h&&w)throw A;
   if(k<0||r<0)throw V;
   if(k>w||r>h)throw R;
   if(ix)return ok(read(lo+32*r+k));
   const step=match&&!h?1:32;
   let found=-1;
   for(let j=lo;j<=hi;j+=step){
    const v=read(j);
    if(typeof v!==typeof key)continue;
    const cmp=order(v,key);
    if(mode===0){if(cmp)continue}
    else if(mode>0?cmp>0:cmp<0)break;
    found=j;
    if(mode===0)break;
   }
   if(found<0)throw A;
   return match?(found-lo)/step+1:ok(read(found+k));
  }
  if(op<=25){
   const s=str(run(a));
   if(op===25)return s.length;
   const k=int(b);
   return ok(k<0?V:op===23?s.slice(0,k):s.slice(k===0?s.length:-k));
  }
  const serial=op===26?dateSerial(int(a),int(b),int(c)):fl(num(run(a)));
  if(serial<61||serial>2958465)throw N;
  if(op===26)return serial;
  return new Date((serial-25569)*864e5)['getUTC'+['FullYear','Month','Date'][op-27]]()+ +(op===28);
 }
 return ids.map(i=>{
  const v=read(i),text=bad(v)?v.description:typeof v===B?str(v):typeof v===S?JSON.stringify(v):v;
  return String.fromCharCode(65+col(i))+row(i)+'\t'+text+'\n';
 }).join('');
}
const {MAKEFUN_INPUT_DIR:input='/input',MAKEFUN_OUTPUT_DIR:output='/output'}=process.env;
for(const id of fs.readdirSync(input)){
 const dir=output+'/'+id;
 fs.mkdirSync(dir,{recursive:true});
 fs.writeFileSync(dir+'/values.txt',workbook(fs.readFileSync(input+'/'+id+'/workbook.txt','utf8')));
}
