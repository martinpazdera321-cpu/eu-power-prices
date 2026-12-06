const tip=document.getElementById('tip'),NS='http://www.w3.org/2000/svg';
const fmt=v=>v.toLocaleString('en-US',{maximumFractionDigits:1});
function place(e){const r=tip.getBoundingClientRect();let x=e.clientX+14,y=e.clientY+14;
if(x+r.width>innerWidth-8)x=e.clientX-r.width-14;if(y+r.height>innerHeight-8)y=e.clientY-r.height-14;
tip.style.left=x+'px';tip.style.top=y+'px'}
function show(node,e){tip.replaceChildren(node);tip.hidden=false;place(e)}
function el(tag,text){const n=document.createElement(tag);if(text!==undefined)n.textContent=text;return n}
function rows(title,list){const f=document.createDocumentFragment();f.append(el('b',title));const t=el('table');
list.forEach(([c,name,val])=>{const tr=el('tr'),a=el('td'),b=el('td',val);if(c){const i=el('i');i.style.background=c;a.append(i)}
a.append(name);tr.append(a,b);t.append(tr)});f.append(t);return f}
document.querySelectorAll('.chart').forEach(box=>{
const d=JSON.parse(box.querySelector('script').textContent),svg=box.querySelector('svg'),
cross=svg.querySelector('.cross'),dots=svg.querySelector('.dots');
const local=e=>{const p=svg.createSVGPoint();p.x=e.clientX;p.y=e.clientY;return p.matrixTransform(svg.getScreenCTM().inverse())};
const clear=()=>{cross.style.display='none';dots.replaceChildren();tip.hidden=true};
const dot=(x,y,c)=>{const k=document.createElementNS(NS,'circle');k.setAttribute('cx',x);k.setAttribute('cy',y);k.setAttribute('r',4);k.style.fill=c;dots.append(k)};
svg.addEventListener('mouseleave',clear);
svg.addEventListener('mousemove',e=>{const p=local(e);
if(p.x<d.l-6||p.x>d.l+d.w+6||p.y<d.t-6||p.y>d.t+d.h+6)return clear();
dots.replaceChildren();
if(d.kind==='line'){const n=d.labels.length,i=Math.max(0,Math.min(n-1,Math.round((p.x-d.l)/d.w*(n-1))));
const x=d.l+(n>1?i*d.w/(n-1):0);cross.setAttribute('x1',x);cross.setAttribute('x2',x);cross.style.display='';
const list=[];d.series.forEach(s=>{const v=s.values[i];if(v===null)return;
dot(x,d.t+d.h-(v-d.y0)/(d.y1-d.y0)*d.h,s.color);list.push([s.color,s.name,fmt(v)+' '+d.unit])});
show(rows(d.labels[i],list),e)}
else{let best=-1,bd=Infinity;for(let k=0;k<d.px.length;k++){const dx=d.px[k]-p.x,dy=d.py[k]-p.y,q=dx*dx+dy*dy;if(q<bd){bd=q;best=k}}
if(best<0||bd>225)return clear();dot(d.px[best],d.py[best],d.color);
show(rows(d.labels[best],[[null,d.xName,fmt(d.xs[best])+' '+d.xUnit],[null,'price',fmt(d.ys[best])+' '+d.yUnit]]),e)}})});
document.querySelectorAll('[data-tip]').forEach(b=>{b.addEventListener('mousemove',e=>show(el('span',b.dataset.tip),e));
b.addEventListener('mouseleave',()=>tip.hidden=true)});
