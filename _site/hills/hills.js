// What differs between the hill lists
const META={munros:{one:'Munro',many:'Munros',audio:1,lo:914,seed:282},corbetts:{one:'Corbett',many:'Corbetts',audio:1,lo:762,seed:222},fionas:{one:'Fiona',many:'Fionas',audio:1,lo:610,seed:219},donalds:{one:'Donald',many:'Donalds',audio:0,lo:610,seed:89}};
// The definition at the top of each list, with the page it comes from
const DOBIH=['Database of British and Irish Hills','https://www.hill-bagging.co.uk/dobih/database-notes/'];
const DEF={
  munros:['A Munro','is a Scottish mountain at least 3,000 ft (914.4 m) high that the Scottish Mountaineering Club counts as separate from its neighbours. Sir Hugh Munro published the first list in 1891.',DOBIH],
  corbetts:['A Corbett','is a Scottish hill at least 2,500 ft (762 m) but under 3,000 ft (914.4 m) high, with a drop of at least 500 ft (152.4 m) on all sides.',DOBIH],
  fionas:['A Fiona','is a Scottish hill at least 2,000 ft (609.6 m) but under 2,500 ft (762 m) high, with a drop of at least 150 m between it and any higher ground. Fionas are also known as Grahams, though the Graham list now starts at 600 m.',['Fiona Outdoors','https://fionaoutdoors.co.uk/2025/05/scottish-mountain-lists-defined-munros-munro-tops-corbetts-grahams-fionas-donalds']],
  donalds:['A Donald','is a hill in the Scottish Lowlands at least 2,000 ft (609.6 m) high. A formula based on distance and drop decides which summits count as separate hills. Some Donalds are also Corbetts or Fionas.',DOBIH]};
let M,T,ARTS,N,L,LK,perm,KEY,FIND,RANK,TIE,DOTS;
const $=id=>document.getElementById(id);
const SQ={NB:[1,9],NC:[2,9],ND:[3,9],NF:[0,8],NG:[1,8],NH:[2,8],NJ:[3,8],NK:[4,8],NL:[0,7],NM:[1,7],NN:[2,7],NO:[3,7],NR:[1,6],NS:[2,6],NT:[3,6],NU:[4,6],NW:[1,5],NX:[2,5],NY:[3,5]};
const en=g=>{const s=SQ[g.slice(0,2)];return [s[0]*100+ +g.slice(2,5)/10+.05,s[1]*100+ +g.slice(5,8)/10+.05]};
Object.values(DATA).forEach(d=>{d.T=d.T||[];d.M.forEach(m=>{[m.e,m.n]=en(m[4])});d.T.forEach(t=>{[t.e,t.n]=en(t[2])})});
// Walkhighlands keeps one page for a Donald that is also a Corbett or a Fiona, under that list's address
const HOME={};for(const k of ['fionas','corbetts'])DATA[k].M.forEach(m=>{HOME[m[0]+m[4]]=k});
const LINK=location.origin+location.pathname;
const esc=s=>s.replace(/[&<>"]/g,c=>({'&':'&amp;','<':'&lt;','>':'&gt;','"':'&quot;'}[c]));
const plain=s=>s.normalize('NFD').replace(/[\u0300-\u036f]/g,'').replace(/[^a-z0-9]+/gi,' ').trim().toLowerCase();

// OSGB36 easting/northing (km) to WGS84 latitude/longitude
function latlon(Ekm,Nkm){
  const E=Ekm*1000,Nn=Nkm*1000,a=6377563.396,b=6356256.909,F0=.9996012717,la0=49*Math.PI/180,lo0=-2*Math.PI/180,N0=-100000,E0=400000;
  const e2=1-b*b/(a*a),n=(a-b)/(a+b);let la=la0,Mm=0;
  do{la=(Nn-N0-Mm)/(a*F0)+la;
    const d=la-la0,s=la+la0;
    Mm=b*F0*((1+n+1.25*n*n+1.25*n**3)*d-(3*n+3*n*n+21/8*n**3)*Math.sin(d)*Math.cos(s)+(15/8*n*n+15/8*n**3)*Math.sin(2*d)*Math.cos(2*s)-35/24*n**3*Math.sin(3*d)*Math.cos(3*s));
  }while(Math.abs(Nn-N0-Mm)>=.001);
  const sl=Math.sin(la),cl=Math.cos(la),tl=Math.tan(la),nu=a*F0/Math.sqrt(1-e2*sl*sl),rho=a*F0*(1-e2)/Math.pow(1-e2*sl*sl,1.5),eta2=nu/rho-1,dE=E-E0;
  const VII=tl/(2*rho*nu),VIII=tl/(24*rho*nu**3)*(5+3*tl*tl+eta2-9*tl*tl*eta2),IX=tl/(720*rho*nu**5)*(61+90*tl*tl+45*tl**4);
  const X=1/(cl*nu),XI=1/(cl*6*nu**3)*(nu/rho+2*tl*tl),XII=1/(cl*120*nu**5)*(5+28*tl*tl+24*tl**4);
  const p=la-VII*dE*dE+VIII*dE**4-IX*dE**6,l=lo0+X*dE-XI*dE**3+XII*dE**5;
  // Helmert shift to WGS84
  const nu1=a/Math.sqrt(1-e2*Math.sin(p)**2),x=nu1*Math.cos(p)*Math.cos(l),y=nu1*Math.cos(p)*Math.sin(l),z=nu1*(1-e2)*Math.sin(p);
  const sc=1-20.4894e-6,as=Math.PI/648000,rx=.1502*as,ry=.2470*as,rz=.8421*as;
  const x2=446.448+sc*x-rz*y+ry*z,y2=-125.157+rz*x+sc*y-rx*z,z2=542.060-ry*x+rx*y+sc*z;
  const a2=6378137,b2=6356752.3142,f2=1-b2*b2/(a2*a2),pp=Math.hypot(x2,y2);let ph=Math.atan2(z2,pp*(1-f2));
  for(let i=0;i<6;i++){const v=a2/Math.sqrt(1-f2*Math.sin(ph)**2);ph=Math.atan2(z2+f2*v*Math.sin(ph),pp)}
  return [ph*180/Math.PI,Math.atan2(y2,x2)*180/Math.PI];
}

// A fixed shuffle for each list, so each cycle visits every hill once
function shuffle(n,seed){const p=Array.from({length:n},(_,i)=>i);let s=seed;const r=()=>{s|=0;s=s+0x6D2B79F5|0;let t=Math.imul(s^s>>>15,1|s);t=t+Math.imul(t^t>>>7,61|t)^t;return((t^t>>>14)>>>0)/4294967296};
 for(let i=n-1;i>0;i--){const j=Math.floor(r()*(i+1));[p[i],p[j]]=[p[j],p[i]]}return p}
const dayNow=()=>{const now=new Date();return Math.round((Date.UTC(now.getFullYear(),now.getMonth(),now.getDate())-Date.UTC(2026,0,1))/864e5)};
let today=dayNow();
const pick=d=>perm[((d%N)+N)%N];
const dateOf=d=>new Date(2026,0,1+d);
const fmt=(d,o)=>dateOf(d).toLocaleDateString('en-GB',o);
let state={day:today,random:null,label:''},shown=0;

// Outline of Scotland in OS grid kilometres (schematic)
const LAND=[[[332,567],[366,588],[398,657],[391,669],[368,679],[355,685],[327,677],[300,683],[328,691],[349,700],[364,710],[351,717],[346,729],[325,724],[340,731],[364,741],[372,757],[388,786],[395,806],[413,846],[400,867],[369,864],[324,871],[311,869],[288,857],[266,846],[255,846],[273,857],[279,867],[258,859],[271,868],[281,869],[295,888],[278,882],[261,891],[280,890],[283,900],[303,915],[337,951],[340,973],[320,977],[312,968],[283,969],[259,960],[239,968],[226,975],[222,956],[214,948],[202,935],[209,922],[198,918],[203,908],[218,888],[196,897],[186,898],[174,892],[180,877],[173,869],[182,856],[169,855],[171,837],[183,838],[176,827],[194,819],[181,819],[186,808],[171,800],[168,797],[165,786],[142,767],[149,764],[181,761],[155,754],[168,745],[190,756],[210,774],[202,763],[208,759],[190,745],[186,730],[177,717],[179,694],[170,680],[185,668],[163,620],[159,607],[170,608],[172,620],[182,638],[190,657],[187,669],[186,688],[210,708],[219,712],[210,701],[193,684],[199,664],[198,673],[213,667],[217,677],[230,704],[230,682],[240,675],[255,666],[228,676],[219,668],[220,659],[223,642],[232,631],[233,622],[218,598],[208,582],[198,573],[200,554],[215,530],[220,556],[245,534],[244,555],[268,548],[297,554],[300,566],[319,565]],
 [[175,826],[170,812],[156,799],[158,810],[152,814],[149,820],[138,816],[132,830],[113,847],[118,857],[123,867],[138,863],[141,877],[149,868],[148,843],[152,832],[164,823]],
 [[175,735],[161,722],[154,721],[130,723],[142,728],[155,740],[134,738],[134,748],[137,753],[150,755],[157,743],[172,737]],
 [[193,651],[202,646],[202,636],[205,625],[203,620],[195,621],[189,628],[187,644]],
 [[171,700],[160,680],[153,667],[145,663],[143,672],[152,686],[163,697]],
 [[143,669],[136,645],[127,641],[117,652],[129,673],[142,679]],
 [[152,966],[157,937],[143,933],[140,915],[115,900],[105,883],[101,886],[99,912],[105,939],[135,950]]];
LAND.push([[72,880],[95,878],[97,868],[88,860],[86,848],[84,830],[82,815],[74,813],[72,830],[76,848],[72,862]],[[65,808],[72,806],[70,797],[64,799]]);
const TOWNS=[['Glasgow',259,665],['Edinburgh',325,673],['Inverness',266,845],['Fort William',210,774],['Aberdeen',394,806]];
const X=e=>(e-60).toFixed(1),Y=n=>(985-n).toFixed(1);
const BASE='<rect class="sea" width="365" height="460"/>'+LAND.map(p=>'<polygon class="land" points="'+p.map(c=>X(c[0])+','+Y(c[1])).join(' ')+'"/>').join('')
 +TOWNS.map(t=>`<circle cx="${X(t[1])}" cy="${Y(t[2])}" r="1.3" fill="currentColor"/><text x="${+X(t[1])+(t[1]>380?-4:4)}" y="${+Y(t[2])+3}" text-anchor="${t[1]>380?'end':'start'}">${t[0]}</text>`).join('');


// Close-up plan of one Munro, its Tops and any neighbouring hills in view
function closeup(i,mine){
  $('close-wrap').hidden=!mine.length;
  if(!mine.length)return;
  const m=M[i],W=320,H=240,pad=34,pts=[m,...mine];
  let e0=Math.min(...pts.map(p=>p.e)),e1=Math.max(...pts.map(p=>p.e)),n0=Math.min(...pts.map(p=>p.n)),n1=Math.max(...pts.map(p=>p.n));
  const k=Math.min((W-2*pad-60)/Math.max(e1-e0,1.5),(H-2*pad)/Math.max(n1-n0,1.5));
  const ce=(e0+e1)/2,cn=(n0+n1)/2,px=e=>W/2+(e-ce)*k,py=n=>H/2-(n-cn)*k;
  const tri=(x,y,r,c)=>`<path class="${c}" d="M${x.toFixed(1)},${(y-r).toFixed(1)} l${r},${(r*1.7).toFixed(1)} h${-2*r} z"/>`;
  const items=[{x:px(m.e),y:py(m.n),s:m[1].replace(/ \(.*/,''),c:'lm',g:tri(px(m.e),py(m.n),6,'m')},
    ...mine.map(t=>({x:px(t.e),y:py(t.n),s:t[0],c:'',g:tri(px(t.e),py(t.n),4.5,'t')})),
    ...M.filter((o,j)=>j!==i&&px(o.e)>8&&px(o.e)<W-8&&py(o.n)>8&&py(o.n)<H-8&&!(px(o.e)<84&&py(o.n)>H-38)).map(o=>({x:px(o.e),y:py(o.n),s:o[1].replace(/ \(.*/,''),c:'lo',g:`<circle class="o" cx="${px(o.e).toFixed(1)}" cy="${py(o.n).toFixed(1)}" r="3.5"/>`}))];
  // each label takes the first free spot around its mark; a neighbour's label is left out if none is free
  const svg=$('close'),NS='http://www.w3.org/2000/svg',hit=(a,b)=>a[0]<b[2]&&b[0]<a[2]&&a[1]<b[3]&&b[1]<a[3];
  svg.innerHTML=items.map(p=>p.g).join('');
  const marks=items.map(p=>[p.x-6,p.y-7,p.x+6,p.y+8]),placed=[[0,H-30,72,H]];
  const spots=[[9,3,'start'],[-9,3,'end'],[0,-10,'middle'],[0,19,'middle'],[9,-8,'start'],[-9,-8,'end'],[9,14,'start'],[-9,14,'end'],[0,-21,'middle'],[0,30,'middle'],[9,-19,'start'],[-9,-19,'end'],[9,25,'start'],[-9,25,'end']];
  items.forEach((p,pi)=>{
    const t=document.createElementNS(NS,'text');if(p.c)t.setAttribute('class',p.c);t.textContent=p.s;svg.append(t);
    let w=0;try{w=t.getComputedTextLength()}catch(_){}if(!w)w=p.s.length*5.8;
    let best=null;
    spots.forEach((o,k)=>{const x=p.x+o[0],y=p.y+o[1],x0=o[2]==='start'?x:o[2]==='end'?x-w:x-w/2,box=[x0-1,y-9,x0+w+1,y+3];
      let cost=k*.5+(p.x<W/2?(o[2]==='end'?2:0):(o[2]==='start'?2:0));
      if(box[0]<2||box[2]>W-2||box[1]<2||box[3]>H-2)cost+=1000;
      placed.forEach(q=>{if(hit(box,q))cost+=300});
      marks.forEach((q,j)=>{if(j!==pi&&hit(box,q))cost+=120});
      if(!best||cost<best.cost)best={cost,x,y,a:o[2],box}});
    if(p.c==='lo'&&best.cost>=120){t.remove();return}
    let x=best.x;if(best.box[0]<2)x+=2-best.box[0];if(best.box[2]>W-2)x-=best.box[2]-(W-2);
    t.setAttribute('x',x.toFixed(1));t.setAttribute('y',Math.max(11,Math.min(H-4,best.y)).toFixed(1));t.setAttribute('text-anchor',best.a);placed.push(best.box)});
  const bar=k>60?[.5,'500 m']:k>12?[1,'1 km']:[5,'5 km'];
  svg.insertAdjacentHTML('beforeend',`<line class="bar" x1="10" x2="${(10+bar[0]*k).toFixed(1)}" y1="${H-10}" y2="${H-10}"/><text class="lo" x="10" y="${H-15}">${bar[1]}</text>`);
}

function show(i){
  shown=i;$('shared').textContent='';$('sharetext').hidden=true;
  const m=M[i],[slug,name,h,region,grid,wk]=m,home=HOME[slug+grid],wh='https://www.walkhighlands.co.uk/'+(LK==='donalds'&&home||LK)+'/'+slug;
  $('name').textContent=name;
  const y=72-(h-L.lo)/(L.hi-L.lo)*62;
  $('fillr').setAttribute('y',y);['y1','y2'].forEach(a=>$('lvl').setAttribute(a,y));
  $('lvlt').setAttribute('y',Math.max(22,y-4));$('lvlt').textContent=h.toLocaleString('en-GB')+' m';
  $('height').textContent=h.toLocaleString('en-GB')+' m ('+Math.round(h*3.28084).toLocaleString('en-GB')+' ft)';
  $('rank').textContent=(TIE[i]?'Joint ':'')+RANK[i]+' of '+N;
  $('region').textContent=region;
  $('grid').textContent=grid.slice(0,2)+' '+grid.slice(2,5)+' '+grid.slice(5);
  const near=M.map((o,j)=>[Math.hypot(o.e-m.e,o.n-m.n),j]).filter(x=>x[1]!==i).sort((a,b)=>a[0]-b[0]).slice(0,3);
  $('near').innerHTML=near.map(x=>`<button type="button" data-i="${x[1]}">${M[x[1]][1]}</button> ${x[0].toFixed(1)} km`).join('<br>');
  const ar=ARTS[slug]||[];
  $('arts-sec').hidden=!ar.length;
  $('arts').replaceChildren(...ar.map(a=>{const e=document.createElement('a');e.className='src';e.href=a[2];e.target='_blank';e.rel='noopener';
    const b=document.createElement('b');b.textContent=a[0];const s=document.createElement('span');s.textContent=a[1];e.append(b,s);return e}));
  const mine=T.filter(t=>t[3]===i);
  $('tops-sec').hidden=!T.length;
  closeup(i,mine);
  $('topsnote').innerHTML=mine.length?'Subsidiary summits over 3,000 ft that the Scottish Mountaineering Club lists under this Munro. They are plotted on the close-up under the map below. Each grid reference opens Geograph.':'No Munro Tops are listed under this hill.';
  $('tops').innerHTML=mine.map(t=>`<li><span>${t[0]}</span><span>${Math.round(t[1]).toLocaleString('en-GB')} m · <a href="https://www.geograph.org.uk/gridref/${t[2]}" target="_blank" rel="noopener">${t[2].slice(0,2)} ${t[2].slice(2,5)} ${t[2].slice(5)}</a></span></li>`).join('');
  $('l-wh').href=wh; $('l-audio').href=wh+'.mp3'; $('l-audio').hidden=!L.audio&&!home; $('l-wiki').hidden=!wk;
  $('l-wiki').href=wk?'https://en.wikipedia.org/wiki/'+wk:'https://en.wikipedia.org/w/index.php?title=Special:Search&search='+encodeURIComponent(name.replace(/[()]/g,'')+' Munro');
  $('l-wiki-t').textContent=wk?'Wikipedia':'Search Wikipedia';
  $('l-wiki-s').textContent=wk?'Article on this hill, or on the massif or range it belongs to':'No Wikipedia article was found for this hill';
  $('l-geo').href='https://www.geograph.org.uk/gridref/'+grid;
  const [la,lo]=latlon(m.e,m.n);
  $('l-osm').href=`https://www.openstreetmap.org/?mlat=${la.toFixed(5)}&mlon=${lo.toFixed(5)}#map=13/${la.toFixed(5)}/${lo.toFixed(5)}`;
  $('map').innerHTML=BASE+DOTS+`<circle class="ring" cx="${X(m.e)}" cy="${Y(m.n)}" r="9"/><circle class="here" cx="${X(m.e)}" cy="${Y(m.n)}" r="4"/>`;
}
function render(){
  const r=state.random!==null, d=state.day;
  show(r?state.random:pick(d));
  $('when').textContent=r?(state.label||'A random pick'):(d===today?'Today, ':'')+fmt(d,{weekday:'long',day:'numeric',month:'long',year:'numeric'});
  $('next').disabled=!r&&d>=today;
  $('next').textContent=r?'Back to today':'Next day →';
  $('recent').innerHTML=Array.from({length:7},(_,k)=>today-1-k).map(x=>`<li><button type="button" data-d="${x}"><span>${M[pick(x)][1]}</span><span>${fmt(x,{weekday:'short',day:'numeric',month:'short'})}</span></button></li>`).join('');
}
const go=s=>{Object.assign(state,{label:''},s);render();scrollTo({top:0})};
$('prev').onclick=()=>go({day:(state.random!==null?today:state.day)-1,random:null});
$('next').onclick=()=>go(state.random!==null?{day:today,random:null}:{day:Math.min(today,state.day+1)});
$('rand').onclick=()=>go({random:Math.floor(Math.random()*N)});
$('recent').onclick=e=>{const b=e.target.closest('button');if(b)go({day:+b.dataset.d,random:null})};
$('near').onclick=e=>{const b=e.target.closest('button');if(b)go({random:+b.dataset.i,label:'A neighbouring '+L.one})};

// Switch to one of the hill lists: its hills, daily order, ranks, search index and labels
function use(k,quiet){
  if(!DATA[k])k='munros';
  LK=k;L=META[k];({M,T,A:ARTS}=DATA[k]);N=M.length;perm=shuffle(N,L.seed);
  const top=M.reduce((a,b)=>b[2]>a[2]?b:a);L.hi=top[2];
  KEY=M.map(m=>plain(m[1]));
  FIND=M.map((m,j)=>plain(m[1]+' '+m[3]+' '+(m[6]||'')+' '+T.filter(t=>t[3]===j).map(t=>t[0]).join(' ')));
  // Rank from the heights shown: one more than the number of higher hills, so equal heights share a rank
  RANK=M.map(m=>1+M.filter(o=>o[2]>m[2]).length);TIE=M.map(m=>M.filter(o=>o[2]===m[2]).length>1);
  DOTS=M.map(m=>`<circle class="hill" cx="${X(m.e)}" cy="${Y(m.n)}" r="1.5"/>`).join('');
  Object.assign(state,{day:today,random:null,label:''});
  const reg=$('reg');while(reg.options.length>1)reg.remove(1);reg.value='';$('q').value='';
  [...new Set(M.map(m=>m[3]))].sort().forEach(r=>{const o=document.createElement('option');o.value=o.textContent=r;reg.append(o)});
  const df=DEF[k];if($('def'))$('def').innerHTML=`<b>${df[0]}</b> ${df[1]} Source: <a href="${df[2][1]}" target="_blank" rel="noopener">${df[2][0]}</a>.`;
  if($('kind'))$('kind').textContent=L.one+':';
  $('rand').textContent='Random '+L.one;$('browse-h').textContent=`Browse all ${N} ${L.many}`;$('near-h').textContent='Nearest '+L.many;
  $('lo-t').textContent=`${L.lo} m, the ${L.one} threshold`;$('hi-t').textContent=`${top[1].replace(/ \(.*/,'')} ${top[2].toLocaleString('en-GB')} m`;
  document.querySelectorAll('#tabs button').forEach(b=>b.setAttribute('aria-pressed',b.dataset.k===k));
  try{localStorage.setItem('hill-list',k)}catch(_){}
  if(!quiet){list();render();scrollTo({top:0})}
}
$('tabs').innerHTML=Object.keys(DATA).map(k=>`<button type="button" data-k="${k}">${META[k].many}</button>`).join('');
$('tabs').onclick=e=>{const b=e.target.closest('button');if(b&&b.dataset.k!==LK)use(b.dataset.k)};
function list(){
  const q=plain($('q').value),reg=$('reg').value,hi=$('sort').value==='hi';
  const idx=M.map((_,j)=>j).filter(j=>(!reg||M[j][3]===reg)&&(!q||FIND[j].includes(q)));
  if(hi)idx.sort((a,b)=>M[b][2]-M[a][2]||a-b);else idx.sort((a,b)=>KEY[a].localeCompare(KEY[b]));
  $('count').textContent=idx.length===N?`Showing all ${N}.`:idx.length?`Showing ${idx.length} of ${N}.`:`No ${L.one} matches. Try fewer letters, or another region.`;
  $('all').innerHTML=idx.map(j=>`<li><button type="button" data-i="${j}"><span>${esc(M[j][1])}</span><span>${M[j][2].toLocaleString('en-GB')} m · ${esc(M[j][3])}</span></button></li>`).join('');
}
['q','reg','sort'].forEach(id=>$(id).addEventListener(id==='q'?'input':'change',list));
$('all').onclick=e=>{const b=e.target.closest('button');if(b)go({random:+b.dataset.i,label:'Chosen from the list'})};

// Share a link that opens the hill on show: the device's own share sheet, or a copied link where there is none
const hillLink=()=>`${LINK}#${LK==='munros'?'':LK+'-'}${M[shown][0]}`;
const hillText=()=>`${M[shown][1]}, ${M[shown][2].toLocaleString('en-GB')} m. ${L.one} of the day`;
async function copy(){
  const text=`${hillText()}: ${hillLink()}`;
  try{await navigator.clipboard.writeText(text);$('shared').textContent='Link copied. Paste it into a message.'}
  catch(_){const b=$('sharetext');b.value=text;b.hidden=false;b.focus();b.select();$('shared').textContent='Copying was blocked. Select the text below and copy it.'}
}
$('share').onclick=async()=>{
  if(!navigator.share)return copy();
  try{await navigator.share({title:M[shown][1],text:hillText(),url:hillLink()})}
  catch(e){if(e.name!=='AbortError')copy()}
};
// A link ending in #slug opens that Munro
function fromHash(){let h=location.hash.slice(1),k='munros';
  for(const x of Object.keys(DATA))if(x!=='munros'&&h.startsWith(x+'-')){k=x;h=h.slice(x.length+1)}
  const j=DATA[k].M.findIndex(m=>m[0]===h);if(j<0)return false;
  if(k!==LK){use(k,true);list()}
  Object.assign(state,{random:j,label:'Opened from a link'});return true}
addEventListener('hashchange',()=>{if(fromHash()){render();scrollTo({top:0})}});
// If the page is left open overnight, move on to the new day when it is next looked at
function fresh(){const t=dayNow();if(t===today)return;const onToday=state.random===null&&state.day===today;today=t;if(onToday)state.day=t;render()}
document.addEventListener('visibilitychange',()=>{if(!document.hidden)fresh()});addEventListener('focus',fresh);addEventListener('pageshow',fresh);
{let k='munros';try{k=localStorage.getItem('hill-list')||k}catch(_){}use(k,true)}
fromHash();list();
document.querySelectorAll('.src,.about a').forEach(a=>{a.target='_blank';a.rel='noopener'});
render();
