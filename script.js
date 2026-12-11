'use strict';
/* ===== 1-2. Safe tokenizer + recursive-descent parser (no eval) ===== */
function tokenize(s){s=s.replace(/−/g,'-').replace(/[×·]/g,'*').replace(/²/g,'^2').replace(/³/g,'^3');
 const T=[],re=/\s*(?:(\d+\.?\d*)|([a-zA-Z])|([-+*^()]))/y;let i=0,m;
 while(i<s.length){re.lastIndex=i;m=re.exec(s);if(!m){if(!s.slice(i).trim())break;throw Error('I do not understand "'+s.slice(i).trim()[0]+'"')}
  T.push(m[1]?{t:'n',v:+m[1]}:m[2]?{t:'v',v:m[2]}:{t:'o',v:m[3]});i=re.lastIndex}
 return T}
function parse(s){const T=tokenize(s);let p=0;const isO=v=>T[p]&&T[p].t==='o'&&T[p].v===v;
 function expr(){const it=[];let sg=1;if(isO('-')){sg=-1;p++}else if(isO('+'))p++;
  it.push({s:sg,n:prod()});
  while(isO('+')||isO('-')){sg=T[p++].v==='-'?-1:1;it.push({s:sg,n:prod()})}
  return{k:'sum',it}}
 function prod(){const f=[pow()];
  for(;;){if(isO('*')){p++;f.push(pow())}else if(T[p]&&(T[p].t==='v'||isO('(')))f.push(pow());else break}
  return f.length>1?{k:'mul',f}:f[0]}
 function pow(){if(isO('-')){p++;return{k:'sum',it:[{s:-1,n:pow()}]}}
  let a=atom();if(isO('^')){p++;if(!T[p]||T[p].t!=='n'||T[p].v>8)throw Error('Exponent must be a whole number up to 8');a={k:'pow',a,e:T[p++].v}}return a}
 function atom(){const t=T[p++];if(!t)throw Error('The expression ended too early');
  if(t.t==='n')return{k:'num',v:t.v};if(t.t==='v')return{k:'var',v:t.v};
  if(t.v==='('){const e=expr();if(!isO(')'))throw Error('A bracket is not closed');p++;return{k:'grp',e}}
  throw Error('Unexpected "'+t.v+'"')}
 if(!T.length)throw Error('Type an expression first');
 const e=expr();if(p<T.length)throw Error('Unexpected "'+T[p].v+'"');return e}

/* ===== 3. Terms: {c: coefficient (signed), v: {variable: exponent}} ===== */
const mono=(c,v={})=>({c,v});
const mulM=(a,b)=>{const v={...a.v};for(const k in b.v)v[k]=(v[k]||0)+b.v[k];return{c:a.c*b.c,v}};
const mulT=(A,B)=>A.flatMap(a=>B.map(b=>mulM(a,b)));
function ev(n){switch(n.k){case'num':return[mono(n.v)];case'var':return[mono(1,{[n.v]:1})];case'grp':return ev(n.e);
 case'sum':return n.it.flatMap(i=>ev(i.n).map(t=>({c:t.c*i.s,v:t.v})));
 case'mul':return n.f.map(ev).reduce(mulT);
 case'pow':{let r=[mono(1)];for(let i=0;i<n.e;i++)r=mulT(r,ev(n.a));return r}}}
/* ===== 4. Like terms ===== */
const key=t=>Object.keys(t.v).filter(k=>t.v[k]).sort().map(k=>k+(t.v[k]>1?'^'+t.v[k]:'')).join('');
const groups=fl=>{const m=new Map();fl.forEach((t,i)=>{const k=key(t);if(!m.has(k))m.set(k,{k,i:[]});m.get(k).i.push(i)});return[...m.values()]};
const deg=t=>Object.values(t.v).reduce((a,b)=>a+b,0);
const collect=fl=>groups(fl).map(g=>({c:g.i.reduce((s,i)=>s+fl[i].c,0),v:fl[g.i[0]].v})).filter(t=>Math.abs(t.c)>1e-9).sort((a,b)=>deg(b)-deg(a));
/* ===== formatting ===== */
const num=c=>(+c.toFixed(6)).toString().replace('-','−');
const vstr=t=>Object.keys(t.v).sort().filter(k=>t.v[k]).map(k=>k+(t.v[k]>1?`<sup>${t.v[k]}</sup>`:'')).join('');
const ts=(t,h)=>{const a=Math.abs(t.c),v=Object.keys(t.v).sort().filter(k=>t.v[k]).map(k=>k+(t.v[k]>1?(h?`<sup>${t.v[k]}</sup>`:'^'+t.v[k]):'')).join('');return(t.c<0?'−':'')+(v?(a===1?'':num(a))+v:num(a))};
const fmt=a=>(a.length?a.map((t,i)=>i?(t.c<0?' − ':' + ')+ts({...t,c:Math.abs(t.c)}):ts(t)).join(''):'0').replace(/−/g,'-');
const canon=s=>fmt(collect(ev(parse(s))));
/* ===== 9. Colours: same like-term class = same colour for the whole solution ===== */
const PAL=['#2563eb','#7c3aed','#ea580c','#0d9488','#db2777','#65a30d','#b45309','#0891b2'];
function colorer(){const m={'':'#ea580c',x:'#2563eb',y:'#7c3aed'},ex=PAL.slice(3);let n=0;return t=>{const k=key(t);return m[k]||(m[k]=ex[n++%5])}}
/* ===== HTML pieces for steps ===== */
const OP=s=>`<i class="op">${s}</i>`;
function tm(t,id,c,cls=''){const a=Math.abs(t.c),v=vstr(t);
 const inner=v?(a===1?'':`<b class="co">${num(a)}</b>`)+v:num(a);
 return`<span class="t ${cls}" ${id?`id="${id}"`:''} style="--c:${c}">${inner}</span>`}
function row(ts_,idf,colf,cls){let h='';ts_.forEach((t,i)=>{h+=i?OP(t.c<0?'−':'+'):(t.c<0?OP('−'):'');h+=tm(t,idf(i),colf(t,i),cls?cls(t,i):'')});return h||'0'}
const inl=(t,col)=>(t.c<0?'−':'')+tm(t,'',col(t));
const sg=c=>c<0?'−':'+';

/* ===== 5-8. Engines: each returns {steps,res,mod}; a step is pure data ===== */
function likeSteps(flat,col,rows,idf){
 const G=groups(flat),M=G.filter(g=>g.i.length>1);if(!M.length)return[];
 const I=i=>inl(flat[i],col),hi=M.flatMap(g=>g.i.map(idf));
 return[{title:'Spot the like terms',rows,hi,
  text:'Like terms are terms that have the same variable raised to the same power. '+M.map(g=>g.i.map(I).join(' and ')+' are like terms.').join(' ')+(G.length>1?` But ${G.map(g=>I(g.i[0])).join(' and ')} are <b>unlike</b> terms, so they cannot be combined with each other.`:'')},
  {title:'Join each pair of like terms',rows,hi,text:'Each arrow joins like terms that will be combined. Only like terms can be combined.',
   arrows:M.flatMap(g=>g.i.slice(1).map((_,k)=>({f:idf(g.i[k]),t:idf(g.i[k+1]),l:k?'':'like terms'})))}]}

function combine(flat,col,mm){
 const G=groups(flat),M=G.filter(g=>g.i.length>1),S=[],fin=collect(flat);
 const res=g=>g.i.reduce((s,i)=>s+flat[i].c,0),cc=g=>col(flat[g.i[0]]),gi=g=>G.indexOf(g);
 const sumTxt=g=>g.i.map((i,k)=>k&&flat[i].c<0?`(${num(flat[i].c)})`:num(flat[i].c)).join(' + ');
 const gr=(g,r)=>row(g.i.map(i=>flat[i]),k=>`g${gi(g)}_${k}`,()=>cc(g))+(r?OP('=')+(res(g)?row([{c:res(g),v:flat[g.i[0]].v}],()=>'r'+gi(g),()=>cc(g)):'0'):'');
 if(M.length){
  S.push({title:'Group the like terms',rows:M.map(g=>gr(g)),text:'Put the like terms next to each other. Each term keeps its own sign.'});
  S.push({title:'Add the coefficients',rows:M.map(g=>gr(g,1)),
   arrows:M.flatMap(g=>res(g)?g.i.map((_,k)=>({f:`g${gi(g)}_${k}`,t:'r'+gi(g),l:k?'':sumTxt(g)+' = '+num(res(g))})):[]),
   text:M.map(g=>`Look at ${g.i.map(i=>inl(flat[i],col)).join(' and ')}. They are like terms, so we add their coefficients: ${sumTxt(g)} = ${num(res(g))}. `+(res(g)?`Therefore the result is ${inl({c:res(g),v:flat[g.i[0]].v},col)}.`:'They cancel out, so the result is 0.')).join('<br>')});
 }
 S.push({title:'Final answer',rows:[row(fin,i=>'z'+i,col)],hi:fin.map((_,i)=>'z'+i),
  text:(M.length?'Put the results together. '+(G.length>M.length?'Terms without a partner stay as they are. ':''):mm?'Write the results of the multiplications together. ':'There are no like terms to combine. ')+'The answer is '+row(fin,()=>'',col)+'.'});
 return S}

function addSub(ops){const col=colorer(),S=[],neg=ops.some(o=>o.s<0),multi=ops.length>1,flat=[],oid=[],oi_=[];
 ops.forEach((o,oi)=>o.t.forEach((t,ti)=>{flat.push({c:t.c*o.s,v:t.v});oid.push(`o${oi}_${ti}`);oi_.push(oi)}));
 const rowsO=()=>ops.map((o,oi)=>(oi||o.s<0?OP(sg(o.s)):'')+(multi?OP('('):'')+row(o.t,i=>`o${oi}_${i}`,col)+(multi?OP(')'):''));
 S.push({title:'Look at the expressions',rows:rowsO(),text:(multi?'Each expression sits in its own bracket. ':'')+'Terms with the same colour are like terms, so they can be combined.'});
 if(neg){const ni=flat.map((_,i)=>i).filter(i=>ops[oi_[i]].s<0);
  S.push({title:'The minus sign outside the bracket',rows:rowsO(),hi:ni.map(i=>oid[i]),
   text:'A minus sign in front of a bracket means "take away everything inside". So <b>every sign inside that bracket must change</b>: + becomes −, and − becomes +.'});
  S.push({title:'Change every sign inside the bracket',rows:[...rowsO(),row(flat,i=>'f'+i,col,(t,i)=>ni.includes(i)?'flip':'')],
   hi:ni.flatMap(i=>[oid[i],'f'+i]),arrows:ni.map(i=>({f:oid[i],t:'f'+i,l:sg(flat[i].c*-1)+' → '+sg(flat[i].c)})),
   text:ni.map(i=>`${sg(-flat[i].c)}${tm(flat[i],'',col(flat[i]))} becomes ${sg(flat[i].c)}${tm(flat[i],'',col(flat[i]))}`).join('; ')+'. The first bracket does not change.'})}
 const rows=neg?[row(flat,i=>'f'+i,col)]:rowsO(),idf=neg?i=>'f'+i:i=>oid[i];
 S.push(...likeSteps(flat,col,rows,idf),...combine(flat,col,0));
 return{steps:S,res:collect(flat),mod:neg||flat.some(t=>t.c<0)?'sub':'add'}}

function mulSteps(A,B){const col=colorer(),S=[],nA=A.length,nB=B.length,P=[],cA=i=>PAL[i%8],cB=j=>PAL[(nA+j)%8];
 const br=(T,n,id,cf)=>(n>1?OP('('):'')+row(T,id,cf)+(n>1?OP(')'):'');
 const base=()=>br(A,nA,i=>'a'+i,(t,i)=>cA(i))+OP('×')+br(B,nB,j=>'b'+j,(t,j)=>cB(j));
 const foil=nA===2&&nB===2,N=['First','Outer','Inner','Last'],pa=(t,c)=>t.c<0?OP('(')+row([t],()=>'',()=>c)+OP(')'):row([t],()=>'',()=>c);
 const ina=row(A,()=>'',(t,i)=>cA(i)),inb=row(B,()=>'',(t,j)=>cB(j));
 S.push({title:'Look at the expression',rows:[base()],text:`We want to multiply ${nA>1?'('+ina+')':ina} by ${nB>1?'('+inb+')':inb}. Every term has its own colour so you can follow it.`});
 const one=nA===1?A:nB===1?B:null;
 S.push({title:'The distributive property',rows:[base()],text:one?`${one===A?ina:inb} stands outside a bracket. <b>When a term is multiplied by a bracket, it must multiply every term inside the bracket</b>, so it multiplies ${(one===A?B:A).map((t,k)=>tm(t,'',(one===A?cB(k):cA(k)))).join(' and ')}.`
  :`<b>Every term in the first bracket must multiply every term in the second bracket.</b> That is ${nA} × ${nB} = ${nA*nB} multiplications`+(foil?' (the FOIL method: First, Outer, Inner, Last).':'.')});
 const pairs=[];A.forEach((a,i)=>B.forEach((b,j)=>pairs.push([i,j])));
 S.push({title:'Draw an arrow for each multiplication',rows:[base()],arrows:pairs.map(([i,j],k)=>({f:'a'+i,t:'b'+j,l:foil?N[k]:'×'})),text:`${pairs.length} arrow${pairs.length>1?'s':''}, so ${pairs.length} multiplication${pairs.length>1?'s':''}. Nothing inside the bracket is left out.`});
 pairs.forEach(([i,j],k)=>{const a=A[i],b=B[j],p=mulM(a,b);P.push(p);
  const keys=[...new Set([...Object.keys(a.v),...Object.keys(b.v)])].sort(),pw=(t,x)=>t.v[x]?x+(t.v[x]>1?`<sup>${t.v[x]}</sup>`:''):'1';
  const vt=keys.length?keys.map(x=>`${pw(a,x)} × ${pw(b,x)} = ${x}${(a.v[x]||0)+(b.v[x]||0)>1?`<sup>${(a.v[x]||0)+(b.v[x]||0)}</sup>`:''}`).join('; ')+' (when we multiply the same letter, we add the powers)':'there are no letters, so only the numbers are multiplied';
  S.push({title:`${foil?N[k]+': ':''}${ts(a,1)} × ${ts(b,1)}`,hi:['a'+i,'b'+j],
   rows:[base(),pa(a,cA(i))+OP('×')+pa(b,cB(j))+OP('=')+row([p],()=>'pr',()=>col(p))],arrows:[{f:'a'+i,t:'pr',l:''},{f:'b'+j,t:'pr',l:''}],
   text:`<div>Coefficients: ${num(a.c)} × ${b.c<0?'('+num(b.c)+')':num(b.c)} = ${num(p.c)}</div><div>Letters: ${vt}</div><div>Therefore ${ts(a,1)} × ${ts(b,1)} = <b>${ts(p,1)}</b></div>`})});
 S.push(...likeSteps(P,col,[row(P,i=>'f'+i,col)],i=>'f'+i),...combine(P,col,1));
 return{steps:S,res:collect(P)}}

function mergeF(f){const out=[];let b=[];const fl=()=>{if(b.length)out.push(ev({k:'mul',f:b}));b=[]};f.forEach(z=>z.k==='grp'?(fl(),out.push(ev(z))):b.push(z));fl();return out}
const factors=x=>x.k==='mul'?x.f.flatMap(f=>f.k==='pow'&&f.a.k==='grp'?Array(f.e).fill(f.a):[f]):x.k==='pow'&&x.a.k==='grp'?Array(x.e).fill(x.a):null;
function plan(e){const it=e.it;
 if(it.length===1&&it[0].s===1){const x=it[0].n;if(x.k==='grp')return plan(x.e);const f=factors(x);
  if(f&&f.some(z=>z.k==='grp')){const m=mergeF(f);if(m.length>1)return{type:'mul',f:m}}}
 const ops=[];let plain=[];const flush=()=>{if(plain.length){ops.push({s:1,t:plain.flatMap(([s,n])=>ev(n).map(t=>({c:t.c*s,v:t.v})))});plain=[]}};
 it.forEach(i=>i.n.k==='grp'?(flush(),ops.push({s:i.s,t:ev(i.n)})):plain.push([i.s,i.n]));flush();return{type:'add',ops}}
function solve(str){const p=plan(parse(str));
 if(p.type==='mul'){let acc=p.f[0],steps=[];for(let k=1;k<p.f.length;k++){const r=mulSteps(acc,p.f[k]);steps.push(...r.steps);acc=r.res}return{steps,res:acc,mod:'mul'}}
 return addSub(p.ops)}

/* ===== tests ===== */
const TESTS=[['3x + 2x','5x'],['4x + 3y + 2x + 5y','6x + 8y'],['(2x + 3) + (4x + 5)','6x + 8'],['(3x + 2y + 5) + (2x + 4y + 3)','5x + 6y + 8'],
['5x - 2x','3x'],['(5x + 4) - (2x + 3)','3x + 1'],['(3x + 2y) - (x + 4y)','2x - 2y'],['(5x + 4y + 8) - (2x + 3y + 5)','3x + y + 3'],['x - x + 4','4'],
['3x(2x + 4)','6x^2 + 12x'],['2x(3x + 5)','6x^2 + 10x'],['(x + 2)(x + 3)','x^2 + 5x + 6'],['(2x + 3)(x + 4)','2x^2 + 11x + 12'],['(x - 2)(x + 3)','x^2 + x - 6'],['(2x - 3)(3x + 4)','6x^2 - x - 12'],['(x + 4)(x + 5)','x^2 + 9x + 20']];
const runTests=()=>TESTS.filter(([a,b])=>{try{return canon(a)===b&&solve(a).steps.length>0}catch(e){return false}}).length;
if(typeof module!=='undefined')module.exports={solve,canon,runTests,TESTS};

/* ===== 10-12. Arrow engine, animation controller, UI ===== */
if(typeof document!=='undefined'){
const $=id=>document.getElementById(id);
const EX={add:['(3x + 2y + 5) + (2x + 4y + 3)','3x + 2x','4x + 3y + 2x + 5y','(2x + 3) + (4x + 5)'],sub:['(5x + 4y + 8) - (2x + 3y + 5)','(5x + 4) - (2x + 3)','(3x + 2y) - (x + 4y)','5x - 2x'],
 mul:['3x(2x + 4)','(x + 2)(x + 3)','(2x + 3)(x + 4)','(x - 2)(x + 3)','(2x - 3)(3x + 4)']};
const R=(a,b)=>a+Math.floor(Math.random()*(b-a+1));
const GEN={add:()=>`(${R(1,5)}x + ${R(1,5)}y + ${R(1,9)}) + (${R(1,5)}x + ${R(1,5)}y + ${R(1,9)})`,sub:()=>`(${R(4,9)}x + ${R(3,7)}y + ${R(5,9)}) - (${R(1,3)}x + ${R(1,3)}y + ${R(1,4)})`,
 mul:()=>R(0,1)?`${R(2,5)}x(${R(1,4)}x + ${R(1,9)})`:`(x + ${R(1,6)})(x + ${R(1,6)})`};
let steps=[],cur=0,mode='step',timer=null,mod='add',question='';
function card(s,i,n){const d=document.createElement('section');d.className='card';
 d.innerHTML=`<h3><span class="n">Step ${i+1} of ${n}</span>${s.title}</h3><div class="work${s.hi&&s.hi.length?' focus':''}">${s.rows.map(r=>`<div class="expr">${r}</div>`).join('')}<svg class="ar"></svg></div><p class="say">${s.text}</p>`;return d}
function draw(d,s){const w=d.querySelector('.work'),sv=w.querySelector('svg'),Rt=w.getBoundingClientRect(),q=id=>w.querySelector(`[id="${id}"]`);
 (s.hi||[]).forEach(id=>q(id)&&q(id).classList.add('hl'));
 let h='<defs><marker id="ah" viewBox="0 0 10 10" refX="8" refY="5" markerWidth="6" markerHeight="6" orient="auto"><path d="M0 0L10 5L0 10z" fill="context-stroke"/></marker></defs>';
 (s.arrows||[]).forEach((a,k)=>{const f=q(a.f),t=q(a.t);if(!f||!t)return;const A=f.getBoundingClientRect(),B=t.getBoundingClientRect(),L=Rt.left,T=Rt.top;
  const ax=A.left+A.width/2-L,bx=B.left+B.width/2-L;let ay,by,cx=(ax+bx)/2,cy;
  if(Math.abs(A.top-B.top)<10){ay=A.top-T-2;by=B.top-T-4;cy=ay-34-Math.abs(ax-bx)*.35}
  else if(B.top>A.top){ay=A.bottom-T;by=B.top-T-4;cy=(ay+by)/2;cx+=(k%2?1:-1)*24}
  else{ay=A.top-T;by=B.bottom-T+4;cy=(ay+by)/2;cx+=(k%2?1:-1)*24}
  const c=f.style.getPropertyValue('--c')||'#475569',mx=.25*ax+.5*cx+.25*bx,my=.25*ay+.5*cy+.25*by,dl=(k*.3).toFixed(2)+'s';
  h+=`<path d="M${ax} ${ay} Q${cx} ${cy} ${bx} ${by}" pathLength="1" stroke="${c}" marker-end="url(#ah)" style="--d:${dl}"/>`+(a.l?`<text x="${mx}" y="${my-4}" style="--d:${dl}">${a.l}</text>`:'')});
 sv.setAttribute('width',w.scrollWidth);sv.setAttribute('height',w.scrollHeight);sv.innerHTML=h}
function paint(){const W=$('stage');W.innerHTML='';if(!steps.length)return;
 (mode==='all'?steps.map((_,i)=>i):[cur]).forEach(i=>{const d=card(steps[i],i,steps.length);W.appendChild(d);requestAnimationFrame(()=>draw(d,steps[i]))});
 $('prev').disabled=mode==='step'&&cur===0;$('next').disabled=mode==='step'&&cur>=steps.length-1;
 $('prog').textContent=mode==='all'?'Complete solution':`Step ${cur+1} of ${steps.length}`}
const stop=()=>{clearInterval(timer);timer=null;$('play').textContent='Auto Play'};
const go=i=>{mode='step';cur=Math.max(0,Math.min(i,steps.length-1));paint()};
function setMod(m){mod=m;document.querySelectorAll('#tabs button').forEach(b=>b.classList.toggle('on',b.dataset.m===m));
 $('chips').innerHTML='';EX[m].forEach(e=>{const b=document.createElement('button');b.textContent=e;b.onclick=()=>{$('inp').value=e;start()};$('chips').appendChild(b)})}
function start(){stop();try{const r=solve($('inp').value);steps=r.steps;$('err').textContent='';setMod(r.mod);mode='step';cur=0;paint()}catch(e){$('err').textContent='Check your expression: '+e.message}}
$('go').onclick=start;$('inp').onkeydown=e=>{if(e.key==='Enter')start()};
$('next').onclick=()=>{stop();go(mode==='all'?0:cur+1)};$('prev').onclick=()=>{stop();go(cur-1)};
$('rst').onclick=()=>{stop();go(0)};$('all').onclick=()=>{stop();mode='all';paint()};
$('play').onclick=()=>{if(timer)return stop();if(!steps.length)start();if(cur>=steps.length-1)cur=0;mode='step';paint();$('play').textContent='Pause';
 timer=setInterval(()=>{if(cur<steps.length-1){cur++;paint()}else stop()},4200)};
document.querySelectorAll('#tabs button').forEach(b=>b.onclick=()=>{setMod(b.dataset.m);$('inp').value=EX[b.dataset.m][0];start()});
function newQ(){question=GEN[mod]();$('q').textContent=question;$('ans').value='';$('fb').textContent=''}
$('prb').onclick=()=>{const p=$('prac');p.hidden=!p.hidden;if(!p.hidden)newQ()};$('nq').onclick=newQ;
$('chk').onclick=()=>{try{const ok=canon($('ans').value)===canon(question);$('fb').textContent=ok?'Correct! Well done.':'Not yet. Check each like term, or press "Show me the steps".'}catch(e){$('fb').textContent='Check your answer: '+e.message}};
$('shw').onclick=()=>{$('inp').value=question;start()};
let rz;addEventListener('resize',()=>{clearTimeout(rz);rz=setTimeout(paint,200)});
$('inp').value=EX.add[0];setMod('add');start();
$('test').textContent=`Self-test: ${runTests()} of ${TESTS.length} worked examples give the correct answer.`;
}
