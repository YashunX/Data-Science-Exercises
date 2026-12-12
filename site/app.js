const $=s=>document.querySelector(s), all=s=>[...document.querySelectorAll(s)];
const search=$('input');
function filter(){
  const group=$('[aria-pressed=true]').dataset.filter;
  let count=0;
  for(const row of all('.row')){
    row.hidden=(group!=='0' && row.dataset.group!==group)||!row.textContent.toLowerCase().includes(search.value.trim().toLowerCase());
    if(!row.hidden)count++;
  }
  $('em').textContent=count;
  $('#empty').hidden=!!count;
}
for(const button of all('.filters button'))button.onclick=()=>{
  for(const b of all('.filters button'))b.setAttribute('aria-pressed',b===button);
  filter();
};
if(search){search.oninput=filter;window.addEventListener('pageshow',filter)}
const mobile=matchMedia('(max-width:800px)'),toc=$('.toc'),toggle=$('#toggle'),blocks=all('.code');
if(toc){
  const adapt=()=>toc.open=!mobile.matches;
  adapt();mobile.addEventListener('change',adapt);
  toc.onclick=e=>{if(mobile.matches&&e.target.closest('a,button'))toc.open=false};
}
if(toggle){
  const expanded=()=>blocks.every(c=>c.open);
  toggle.onclick=()=>{const open=!expanded();blocks.forEach(c=>c.open=open)};
  blocks.forEach(c=>c.ontoggle=()=>toggle.textContent=expanded()?'コードをすべて閉じる':'コードをすべて開く');
}
const dialog=$('dialog'),img=$('dialog img');
for(const button of all('.zoom'))button.onclick=()=>{
  img.src=button.firstElementChild.src;
  img.alt=button.firstElementChild.alt;
  dialog.classList.remove('enlarged');dialog.showModal();
  dialog.scrollTo(0,0);
};
dialog.onclick=e=>e.target===img?dialog.classList.toggle('enlarged'):dialog.close();
window.addEventListener('scroll',()=>$('.up').classList.toggle('show',scrollY>600),{passive:true});

// Track the section crossing the reading line below the sticky header.
if(toc){
  const aside=toc.parentElement;
  const entries=all('.toc a[href^="#"]').map(link=>({
    link, heading:document.getElementById(link.hash.slice(1))
  })).filter(entry=>entry.heading);
  const summary=toc.querySelector('summary');
  const week=Number(location.pathname.match(/week-(\d+)/)?.[1]);
  summary.innerHTML='<span class="toc-title">第'+week+'回　目次</span><span class="here"></span>';
  const label=summary.querySelector('.here');
  const meter=document.createElement('div');
  meter.className='reading-meter';
  meter.setAttribute('aria-hidden','true');
  aside.prepend(meter);
  const article=$('article');
  const headings=all('article :is(h2,h3,h4,h5,h6)[id]');
  let last, frame;
  function track(){
    frame=0;
    const line=mobile.matches?132:106;
    const bounds=article.getBoundingClientRect();
    const end=scrollY>0 && scrollY+innerHeight>=document.documentElement.scrollHeight-2;
    const progress=Math.max(0,Math.min(1,(line-bounds.top)/Math.max(1,bounds.height-innerHeight+line)));
    meter.style.setProperty('--read', (end?100:progress*100)+'%');
    if(!entries.length)return;
    let current=entries[0];
    for(const item of entries){
      if(!end&&item.heading.getBoundingClientRect().top>line)break;
      current=item;
    }
    let detail=current.heading;
    for(const h of headings){
      if(h.getBoundingClientRect().top>line)break;
      detail=h;
    }
    const sub=detail!==current.heading&&!end&&detail.textContent.trim()?' / '+detail.textContent.trim():'';
    const text=current.link.textContent+sub;
    if(label.textContent!==text){label.textContent=text;label.title=text}
    if(last===current)return;
    last?.link.removeAttribute('aria-current');
    current.link.setAttribute('aria-current','location');
    last=current;
    if(toc.open&&!mobile.matches){
      const link=current.link.getBoundingClientRect(),panel=aside.getBoundingClientRect();
      if(link.bottom>panel.bottom||link.top<panel.top+summary.offsetHeight)
        aside.scrollTop+=link.top-panel.top-panel.height/2;
    }
  }
  function schedule(){if(!frame)frame=requestAnimationFrame(track)}
  for(const event of ['scroll','resize','pageshow','hashchange'])window.addEventListener(event,schedule,{passive:true});
  new ResizeObserver(schedule).observe(article);
  toc.addEventListener('toggle',()=>{
    if(toc.open&&mobile.matches&&last)aside.scrollTop=Math.max(0,last.link.offsetTop-summary.offsetHeight-10);
    if(!toc.open)aside.scrollTop=0;
    schedule();
  });
  track();
}
