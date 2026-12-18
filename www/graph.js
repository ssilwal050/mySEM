// Draw nodes from fitted parameters only. All data labels use textContent.
function draw(root) {
  const {lv,edges}=JSON.parse(root.dataset.spec);
  const find=id=>document.getElementById(id), s=find('structure'),m=find('measure');
  const paths=edges.filter(e=>e.op!=='=~'),loads=edges.filter(e=>e.op==='=~');
  s.disabled=!paths.length;m.disabled=!loads.length;
  function render(measure) {
    root.replaceChildren();
    find('insight').textContent='';
    m.classList.toggle('on',measure);s.classList.toggle('on',!measure);
    const list=measure?loads:paths;
    if(!list.length){root.textContent='No non-variance paths to draw.';return;}
    const pairs=list.map(e=>e.op==='~'?[e.rhs,e.lhs]:[e.lhs,e.rhs]);
    const names=[...new Set(pairs.flat())],actors=[...new Set(pairs.map(p=>p[0]))];
    const width=780, triangle=!measure&&names.length===3&&pairs.length===3;
    const height=triangle?266:Math.max(230,(measure?actors.length:1)*96+24,list.length*60+24);
    const add=(tag,attrs={},value='',parent=root)=>{
      const el=document.createElementNS('http://www.w3.org/2000/svg',tag);
      for(const [k,v] of Object.entries(attrs))el.setAttribute(k,v);
      if(value!=='')el.textContent=value;
      parent.append(el);return el;
    };
    const svg=add('svg',{viewBox:'0 0 '+width+' '+height,'aria-label':'Fitted paths','role':'group'});
    const node=(name,x,y)=>{
      const latent=lv.includes(name);
      const i=names.indexOf(name)%3;
      const fill=latent?['#e5ebff','#eae4ff','#ffe6dc'][i]:'#fff';
      const stroke=latent?['#526ae3','#865ad5','#dc6742'][i]:'#73879a';
      const shape=latent?add('ellipse',{cx:x,cy:y,rx:95,ry:32,stroke,fill,'stroke-width':1.6},'',svg):
       add('rect',{x:x-95,y:y-20,rx:6,width:190,height:40,stroke,fill},'',svg);
      add('title',{},name,shape);
      add('text',{x,y:y+5,fill:'#25294b','font-size':name.length>17?12:16,'font-weight':600,'text-anchor':'middle'},name.length>24?name.slice(0,21)+'…':name,svg);
    };
    const marker=add('marker',{id:'head',viewBox:'0 0 10 10',refX:9,refY:5,markerWidth:6,markerHeight:6,orient:'auto-start-reverse'},'',svg);
    add('path',{d:'M0 0L10 5L0 10Z',fill:'#687397'},'',marker);
    function connect(e,a,b){
      const dx=b[0]-a[0],dy=b[1]-a[1];
      const line=add('path',{d:'M'+a.join(' ')+' L'+b.join(' '),stroke:'#687397','stroke-width':2,'marker-end':'url(#head)'},'',svg);
      if(e.op==='~~')line.setAttribute('marker-start','url(#head)');
      const x=a[0]+dx/2,y=a[1]+dy/2;
      const val=Number.isFinite(e['std.all'])?e['std.all'].toFixed(3):'—';
      const g=add('g',{transform:'translate('+x+','+y+')',class:'beta',tabindex:0,role:'button','aria-label':e.display+' '+val},'',svg);
      add('rect',{x:-33,y:-15,width:66,height:30,rx:8},'',g);
      add('text',{'text-anchor':'middle',y:5,'font-size':15,'font-weight':600},val,g);
      const pick=()=>{
        svg.querySelectorAll('.beta').forEach(k=>k.classList.toggle('picked',k===g));
        find('insight').textContent=e.display+'   ·   '+e.note;
      };
      g.onclick=pick;
      g.onkeydown=event=>{if(['Enter',' '].includes(event.key)){event.preventDefault();pick();}};
      if(e===list[0])pick();
    }
    if(triangle && new Set(pairs.map(p=>[...p].sort().join(':'))).size===3){
      const coords=[[130,212],[390,54],[650,212]];
      names.forEach((name,i)=>node(name,...coords[i]));
      pairs.forEach(([x,y],i)=>{
        const a=coords[names.indexOf(x)],b=coords[names.indexOf(y)];
        const boundary=(from,to,name)=>{
          const dx=to[0]-from[0],dy=to[1]-from[1];
          const k=lv.includes(name)?1/Math.hypot(dx/98,dy/35):1/Math.max(Math.abs(dx/98),Math.abs(dy/23));
          return [from[0]+dx*k,from[1]+dy*k];
        };
        connect(list[i],boundary(a,b,x),boundary(b,a,y));
      });
    } else if(measure){
      let row=0;
      for(const name of actors){
        const items=list.filter(e=>e.lhs===name);
        const h=Math.max(96,60*items.length),y=row+12+h/2;
        node(name,150,y);
        items.forEach((e,j)=>{
          const dest=y+(j-(items.length-1)/2)*60;
          node(e.rhs,630,dest);
          connect(e,[247,y],[532,dest]);
        });row+=h;
      }
      svg.setAttribute('viewBox','0 0 780 '+(row+24));
    } else {
      pairs.forEach(([a,b],i)=>{
        const y=50+i*82;
        node(a,150,y);node(b,630,y);connect(list[i],[248,y],[532,y]);
      });
      svg.setAttribute('viewBox','0 0 780 '+(82*pairs.length+20));
    }
  }
  s.onclick=()=>render(false);m.onclick=()=>render(true);
  render(!paths.length);
}
document.addEventListener('DOMContentLoaded',()=>{
 new MutationObserver(()=>{
  const g=document.getElementById('graph');
  if(g&&!g.dataset.ready){g.dataset.ready='yes';draw(g);}
 }).observe(document.body,{childList:true,subtree:true});
});
document.addEventListener('DOMContentLoaded',()=>{
  Shiny.addCustomMessageHandler('ready',ready=>{
    for(const el of document.querySelectorAll('.shiny-download-link')){
      el.classList.toggle('unavailable',!ready);
      el.setAttribute('aria-disabled',String(!ready));
      el.tabIndex=ready?0:-1;
    }
  });
});
