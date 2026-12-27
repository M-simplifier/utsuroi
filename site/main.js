(() => {
'use strict';
const $ = s => document.querySelector(s), all = s => [...document.querySelectorAll(s)];
const U = globalThis.Utsuroi;
const {sin, cos, PI, hypot} = Math, tau = PI*2;
const url = new URL(location.href);
let ja = (url.searchParams.get('lang') || navigator.language).startsWith('ja');
let score = U.preset('bloom'), name = 'scaleWake';
const reduced = matchMedia('(prefers-reduced-motion: reduce)').matches;
const awake = !reduced;
const hero = {c:$('#sculpture'),p:$('#toggle'),t:.28,playing:awake,range:$('#scrub'),out:$('#beat'),speed:.40};
const dive = {c:$('#dive'),p:$('#divePlay'),t:.74,playing:awake,speed:.66};
const fish = {c:$('#shoal'),p:$('#fishPlay'),t:3.38,playing:awake,range:$('#fishBeat'),out:$('#fishRead'),speed:.77};
const stages = [hero,dive,fish];
let azimuth = -.16, elevation = 1.42, phase = .28;
const texts = all('[data-ja]').map(el => [el,el.textContent,el.dataset.ja]);
function playLabel(s){
  const action = s.playing ? (ja?'一時停止':'Pause') : (ja?'再生':'Play');
  s.p.setAttribute('aria-label',action);
  s.p.title=action;
  s.p.textContent=s.playing ? 'Ⅱ' : '▶';
}
function syncForm() {
  $('#petals').href='studio/index.html?study=petals&lang='+(ja?'ja':'en');
  for(const link of all('.open')) link.href='studio/index.html?lang='+(ja?'ja':'en')+'&form='+score.form;
  for(const b of all('[data-form]')) b.setAttribute('aria-pressed',String(score.form===b.dataset.form));
}
function localize(){
  document.documentElement.lang=ja?'ja':'en';
  document.title=ja?'うつろい · 光の動きをつくる':'Utsuroi · Sculpt motion in space and time';
  for(const [el,en,jp] of texts) el.textContent=ja?jp:en;
  for(const el of all('[data-ja-label]')) {
    if(!el.dataset.enLabel) el.dataset.enLabel=el.getAttribute('aria-label');
    el.setAttribute('aria-label',ja?el.dataset.jaLabel:el.dataset.enLabel);
  }
  $('#lang').textContent=ja?'English':'日本語';
  syncForm(); stages.forEach(playLabel); setPhase(phase);sceneName();
}
$('#lang').onclick=()=>{
  ja=!ja;url.searchParams.set('lang',ja?'ja':'en');url.hash=location.hash;
  if(location.protocol.startsWith('http')) history.replaceState(null,'',url);
  localize();
};
for(const s of stages){
  s.dirty=true;
  s.p.onclick=()=>{s.playing=!s.playing;playLabel(s)};
  if (s.range) s.range.oninput=()=>{
    s.t=+s.range.value;s.playing=false;s.dirty=true;playLabel(s)
  };
}
for(const el of all('[data-form]')) el.onclick=()=>{
  score=U.preset(el.dataset.form);
  hero.range.max=score.period;hero.t=.28;hero.dirty=true;
  azimuth=-.16;elevation=({helix:.3,bloom:1.42,torus:.82,orbit:.57})[score.form];syncForm();
};
const blockNames={Clear:['Clear','通過'],Blocked:['Contact','接触'],Unresolved:['Uncertain','未確定']};
const bands=globalThis.plates.windows;
for(const [a,b,label] of bands){
  const e=document.createElement('i');e.style.width=(b-a)*100+'%';e.className=label;
  e.title=a+' – '+b;$('#bands').append(e);
}
function setPhase(p){
  phase=p;$('#phase').value=p;dive.dirty=true;
  $('#edit-dive').href='studio/index.html?study=dive&lang='+(ja?'ja':'en')+'&entry='+phase;
  const labels=bands.filter(([a,b])=>p>=a&&p<=b).map(row=>row[2]);
  const label=labels.includes('Unresolved')?'Unresolved':labels[0];
  const out=$('#result');out.className=label;
  out.textContent=p.toFixed(3)+'  ·  '+blockNames[label][+ja];
  $('#phase').setAttribute('aria-valuetext',out.textContent);
}
$('#phase').oninput=e=>setPhase(+e.target.value);
for (const el of all('[data-at]')) el.onclick=()=>{
  setPhase(+el.dataset.at);dive.t=.68;dive.playing=true;playLabel(dive)
};
function sceneName(){
  for(const el of all('[data-scene]')) el.setAttribute('aria-pressed',String(el.dataset.scene===name));
  fish.range.max=globalThis.plates.scenes[name].duration;
  const tide=name==='tideThreads';
  $('#wakeSource').href='https://github.com/M-simplifier/utsuroi/blob/main/'+(tide?'examples/Flow.hs':'src/Utsuroi/Phenomena/Examples.hs');
  if(tide){
    $('#wakeHeading').textContent=ja?'潮の糸をたどる。':'Follow a thread of water.';
    $('#wakeCopy').textContent=ja?'水色の糸がうねり、折り返します。そこへ珊瑚色の火の粉をひとつまみ。二つの渦が、粒を違う高さまで運びます。':'A turquoise thread bends back on itself. Into it falls a pinch of coral. Two vortices lift the grains to different heights.';
    $('#wakeNote').textContent=ja?'流れの中の小さな水の塊は、引き伸ばされても体積を保ちます。そんな速度の場を、ベクトルポテンシャルの回転からつくりました。':'A small parcel of water stretches but keeps its volume. Taking the curl of a vector potential gives the velocity field this property.';
    return;
  }
  for(const id of ['wakeHeading','wakeCopy','wakeNote']){
    const [el,en,jp]=texts.find(([elem])=>elem.id===id);
    el.textContent=name==='scaleWake'||id==='wakeNote'?(ja?jp:en):id==='wakeHeading'?
      (ja?'種が空にほどける。':'A lantern comes apart.'):
      (ja?'小さな灯りが上昇し、先端から種が順に離れます。時間を戻すと、ひと粒ずつ親に帰っていきます。':'As the lantern rises, its tips cast off their seeds. Scrub back to see each one find its parent.');
  }
}
for(const el of all('[data-scene]')) el.onclick=()=>{
  name=el.dataset.scene;fish.t=({scaleWake:3.38,seedLanterns:2.5,tideThreads:3.75})[name];fish.dirty=true;sceneName()
};
let drag;
hero.c.onpointerdown=e=>{drag=[e.clientX,e.clientY,azimuth,elevation];hero.c.setPointerCapture(e.pointerId)};
hero.c.onpointermove=e=>{
  if(!drag) return;
  azimuth=drag[2]+(e.clientX-drag[0])*.009;
  elevation=drag[3]+(e.clientY-drag[1])*.009;hero.dirty=true;
};
hero.c.onlostpointercapture=()=>{drag=null};
const sprites=new Map();
function flare(ctx,x,y,rad,rgb){
  let s=sprites.get(rgb);
  if(!s){
    s=document.createElement('canvas');s.width=s.height=64;
    const c=s.getContext('2d'),g=c.createRadialGradient(32,32,0,32,32,32);
    for(const [k,a] of [[0,.92],[.11,.66],[.3,.22],[.62,.046],[1,0]])g.addColorStop(k,'rgba('+rgb+','+a+')');
    c.fillStyle=g;c.fillRect(0,0,64,64);
    if(sprites.size<64) sprites.set(rgb,s);
  }
  ctx.drawImage(s,x-rad,y-rad,rad*2,rad*2);
}
function dot(c,x,y,r,col){
  c.fillStyle=col;c.beginPath();c.arc(x,y,r,0,tau);c.fill()
}
function line(c,pts,col,width=1,close=false){
  if(!pts.length)return;
  c.beginPath(); c.moveTo(pts[0][0],pts[0][1]);
  for(let i=1;i<pts.length;i++)c.lineTo(pts[i][0],pts[i][1]);
  if(close)c.closePath();c.strokeStyle=col;c.lineWidth=width;c.stroke()
}
function frame(s) {
  const w=s.c.clientWidth,h=s.c.clientHeight;
  if(w===0||h===0)return;
  const d=Math.min(2,devicePixelRatio||1),ctx=s.c.getContext('2d');
  if(s.c.width!==Math.round(w*d)||s.c.height!==Math.round(h*d)){
    s.c.width=Math.round(w*d);s.c.height=Math.round(h*d);
  }
  ctx.setTransform(d,0,0,d,0,0);ctx.clearRect(0,0,w,h);
  if(s.range) {
    s.range.value=s.t;s.out.textContent=s.t.toFixed(2);
    s.range.style.setProperty('--t',100*s.t/+s.range.max+'%');
  }
  ctx.save();
  s.draw(ctx,w,h,s.t);
  ctx.restore();
}
function project(w,h,scale,a,e){
  const ca=cos(a),sa=sin(a),ce=cos(e),se=sin(e);
  return ([x,y,z])=>{
    const l=sa*x+ca*z,dep=y*se+l*ce,zoom=28/(28-dep);
    return [w*.5+scale*zoom*(ca*x-sa*z),h*.5-scale*zoom*(y*ce-l*se),zoom,dep];
  }
}
function specks(ctx,w,h,t){
  for(let i=1;i<=160;i++){
    const r=.4+.65*(.5+.5*sin(i*57)),v=(i*.75487766625)%1;
    const y=(i*.56984029)%1;
    ctx.globalAlpha=.23+.15*cos(i*2+t*1.5);
    dot(ctx,v*w+3*sin(t+i),y*h+3*cos(t*.5+i),r,i%7?'#a0d5da':'#ffcf83')
  }
  ctx.globalAlpha=1;
}
const shades=['255,189,113','100,239,213','94,180,222','181,226,193'];
hero.draw=(ctx,w,h,t)=>{
  const factor={bloom:.079,helix:.049,torus:.076,orbit:.088}[score.form];
  const unit=Math.min(w,h)*factor;
  const proj=project(w,h,unit,azimuth,elevation);
  const middle=U.sample(score,t).map(b=>proj(b.center));
  const stride=score.beads;
  specks(ctx,w,h,t);
  ctx.save();ctx.translate(w*.5,h*.5);
  const r=Math.min(w,h)*.435;
  ctx.strokeStyle='#44727845';ctx.lineWidth=.75;
  for(let i=0;i<120;i++){
    const theta=i*tau/120, l=i%5?2:6;
    ctx.beginPath();ctx.moveTo(r*cos(theta),r*sin(theta));ctx.lineTo((r+l)*cos(theta),(r+l)*sin(theta));ctx.stroke();
  }
  ctx.restore();
  ctx.globalCompositeOperation='lighter';
  if(score.form==='bloom'){
    // Inner whorls of the same flower. These are an ornamental layer.
    const inner={...score,height:2.5,turns:2,phase:.53};
    const close=U.sample(inner,-t*.48);
    for(let i=0;i<inner.strands;++i){
      const petal=close.slice(i*stride,(i+1)*stride);
      for(let j=0;j<22;++j){
        const k=j/21, twist=k*.31, r=.28+.41*k;
        const pts=petal.map(({center:[x,y,z]})=>proj([r*(x*cos(twist)-z*sin(twist)),r*y,r*(z*cos(twist)+x*sin(twist))]));
        line(ctx,pts,j===21?'#ffbc768c':'rgba(249,159,89,'+(.042+.05*k)+')',j===21?.95:.65,true);
        if(j%3===0)dot(ctx,pts[24][0],pts[24][1],1.4,'#edb365aa');
      }
    }
    flare(ctx,w/2,h/2,unit*1.7,'230,130,45');
    for(let j=0;j<133;++j){
      const f=j/132, theta=j*2.39996+t*.56, radius=unit*(.12+.78*Math.sqrt(f));
      dot(ctx,w/2+radius*cos(theta),h/2+radius*sin(theta),.65+.8*f,'#ffe9a6c0');
    }
  }
  // A sheet swept by the same strands at successively earlier beats.
  const count=w<450?18:27;
  let previous;
  for(let n=count;n>=0;n--){
    const f=n/count;
    const points=n===0?middle:U.sample(score,t-f*score.period*.102).map(b=>proj(b.center));
    for(let i=0;i<score.strands;i++){
      const col=shades[(i+1)%4],g=points.slice(i*stride,i*stride+stride);
      const bright=n===0?.76:(.052+.19*(1-f)**2);
      line(ctx,g,'rgba('+col+','+bright+')',n===0?1.3:.65,score.form!=='helix');
      if(previous && n%2===0) {
        ctx.strokeStyle='rgba('+col+','+(.055*(1-f))+')';
        ctx.beginPath();
        for(let k=i*stride;k<(i+1)*stride;k+=3){
          ctx.moveTo(...points[k].slice(0,2));ctx.lineTo(...previous[k].slice(0,2))
        }
        ctx.stroke();
      }
    }
    previous=points;
  }
  const size=Math.max(.68,Math.min(1.2,w/640));
  middle.forEach(([x,y,z],k)=>{
    const col=shades[(1+Math.floor(k/stride))%4],l=size*z;
    ctx.globalAlpha=.5;
    flare(ctx,x,y,l*11,col);ctx.globalAlpha=1;
    dot(ctx,x,y,l*(k%6?.96:2.35),'rgb('+col+')');
    if(k%12===0){flare(ctx,x,y,l*19,col);dot(ctx,x,y,1.26*l,'#fffae8')}
  });
};

dive.draw=(ctx,w,h,t)=>{
  const unit=Math.min(w/13,h/10.9),proj=project(w,h,unit,.56,.27);
  const progress=Math.min(1,t/1.5);
  const now=progress*1.5,runner=[3.65,4-8*progress,.1],pos=proj(runner);
  const beads=U.sample(U.preset('bloom'),now+phase);
  const pts=beads.map(b=>proj(b.center));
  ctx.globalAlpha=.76;
  for(let i=0;i<8;++i)line(ctx,pts.slice(i*48,(i+1)*48),i%2?'#659aa8':'#94b3a3',.85,true);
  ctx.setLineDash([4,5]);line(ctx,[proj([3.65,4,.1]),proj([3.65,-4,.1])],'#e0d2ac');ctx.setLineDash([]);
  let overlaps=false;
  const marks=pts.map(([x,y,z,d],i)=>{
    const [a,b,c]=beads[i].center;
    const hit=hypot(a-runner[0],b-runner[1],c-runner[2])<=.585;
    overlaps=overlaps||hit;
    return [x,y,z,d,hit?'#ff875c':i%96<48?'#86ddc2':'#8dc4dc',.115];
  });
  marks.push([...pos,overlaps?'#ff8c76':'#fff0be',.47]);
  marks.sort((a,b)=>a[3]-b[3]);
  for (const [x,y,z,,col,r] of marks) {
    ctx.globalAlpha=r>.4?1:.8;
    if(r>.4)flare(ctx,x,y,unit*z*1.75,overlaps?'255,98,53':'255,211,134');
    dot(ctx,x,y,r*unit*z,col)
  }
};
const streams=globalThis.plates.scenes.tideThreads.frames.map(row=>new Map(row.map(b=>[b[0],b])));
function thread(ctx,w,h,live,ix,f){
  const unit=Math.min(w/12.75,h/6.25);
  const point=b=>[w*.5+(b[1]-.55)*unit,h*.5-(b[2]-.95)*unit];
  ctx.lineCap='round';
  for(const grain of live){
    const [id,,,,r,g,b,rad,alpha,glow]=grain,col=[r,g,b].map(Math.round).join(',');
    const size=Math.max(.8,rad*unit),spot=point(grain);
    let last=spot;
    for(let j=0;j<13&&ix>=j;j++){
      const prev=streams[ix-j].get(id);
      if(!prev)break;
      const xy=point(prev),strength=1-(j+f)/13;
      ctx.globalAlpha=strength*strength*.77*prev[8]*alpha;
      line(ctx,[last,xy],'rgb('+col+')',Math.max(.5,size*(.26+.65*strength)));
      last=xy;
    }
    ctx.globalAlpha=Math.min(1,glow*.78)*alpha;
    flare(ctx,...spot,6*size,r>b?'255,119,72':'58,221,224');
    ctx.globalAlpha=alpha;
    dot(ctx,...spot,size,'rgb('+col+')');
    dot(ctx,...spot,.38*size,'#fff6d8');
  }
}
fish.draw=(ctx,w,h,t)=>{
  const scene=globalThis.plates.scenes[name],fi=t/scene.duration*(scene.frames.length-1);
  const ix=Math.floor(fi),f=fi-ix,cur=scene.frames[ix],later=new Map((scene.frames[ix+1]||cur).map(v=>[v[0],v]));
  const swimming=name==='scaleWake',unit=swimming?w/14.35:Math.min(w/5.7,h/5);
  specks(ctx,w,h,t);
  if(swimming){
    for(let j=-3;j<=3;j++){
      let stream=[];
      for(let i=0;i<=50;i++)stream.push([i*w/50,h*.5+j*unit*.85+unit*.19*sin(i*.22+t+j*.37)]);
      line(ctx,stream,'#52859b26',.65)
    }
  }
  const live=cur.map(a=>{const b=later.get(a[0])||a;return a.map((x,i)=>x+(b[i]-x)*f)});
  live.sort((a,b)=>a[3]-b[3]);
  if(name==='tideThreads')return thread(ctx,w,h,live,ix,f);
  for(const [id,px,py,,r,g,b,rad,alpha,glow] of live) {
    const x=w*.5+(px+(swimming?.35:0))*unit,y=h*.5-(py-(swimming?.4:0))*unit;
    const col=[r,g,b].map(Math.round).join(','),size=rad*unit;
    ctx.globalAlpha=.64*glow*alpha;
    flare(ctx,x,y,5*size,swimming?(id>=72?'81,143,255':'75,229,210'):'255,161,101');
    ctx.globalAlpha=alpha;
    dot(ctx,x,y,size,'rgb('+col+')');
    if(glow>.36){
      ctx.globalAlpha=alpha*.5;
      dot(ctx,x-.17*size,y-.23*size,.39*size,'#fffbd6');
    }
  }
};
localize();
const view = new IntersectionObserver(entries=>{
  for(const e of entries) {
    const s=stages.find(v=>v.c===e.target);s.visible=e.isIntersecting;s.dirty=true;
  }
});
const resize=new ResizeObserver(()=>stages.forEach(s=>s.dirty=true));
for(const s of stages){view.observe(s.c);resize.observe(s.c);frame(s)}
let last=performance.now();
function animate(now){
  const d=now-last;
  if(d>=30){
    for(const s of stages){
      if(!s.visible)continue;
      if(s.playing)s.t=(s.t+Math.min(100,d)*.001*s.speed)%(s.range?+s.range.max:1.95);
      if(s.playing||s.dirty){frame(s);s.dirty=false}
    }
    last=now;
  }
  requestAnimationFrame(animate);
}
requestAnimationFrame(animate);
})();
