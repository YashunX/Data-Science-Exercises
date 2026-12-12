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
