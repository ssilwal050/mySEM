// Local draft only. User labels are always written as text nodes.
function editModel({columns,syntax}) {
  const dialog = document.createElement('dialog');
  dialog.id='draft';
  dialog.innerHTML=`
    <div class="rowhead"><h3>Visual model builder</h3><button id="closeDraft">Cancel</button></div>
    <p>Drag variables onto the canvas or select them by name. Choose a relationship, then select two nodes in order. Drag nodes to rearrange them.</p>
    <div class="editGrid">
      <section><strong>Factors</strong>
        <div class="newFactor"><input aria-label="New factor" placeholder="Factor name" maxlength="40"><button id="addFactor" aria-label="Add factor">+</button></div>
        <strong>Data columns</strong><div class="palette"></div>
      </section>
      <section><div class="tools">
        <select aria-label="Connection type">
          <option value="~">Predictor → Outcome</option>
          <option value="=~">Factor → Indicator</option>
          <option value="~~">Covariance ↔</option>
        </select><button id="backDraft">Undo</button><button id="clearDraft">Start fresh</button>
      </div>
      <div class="scroll"><div class="stage"><svg xmlns="http://www.w3.org/2000/svg" aria-hidden="true">
      <defs><marker id="draftHead" viewBox="0 0 10 10" refX="9" refY="5" markerWidth="6" markerHeight="6" orient="auto-start-reverse"><path d="M0 0L10 5L0 10Z" fill="#5456b7"/></marker></defs></svg></div></div>
      <div class="notice" role="status">Select a starting node.</div>
      </section>
    </div>
    <div class="rowhead"><strong>Draft syntax</strong><button id="applyDraft" class="primary">Apply syntax</button></div>
    <pre></pre><div class="removeLine"><select aria-label="Line to remove"></select><button id="removeDraft">Remove line</button></div><small>Applying replaces the editor text. Only relationships are saved. Run the model to fit the new specification.</small>`;
  document.body.append(dialog);
  const q=s=>dialog.querySelector(s);
  const stage=q('.stage'),svg=q('svg'),notice=q('.notice'),operation=q('select');
  const valid=name=>/^[a-zA-Z][a-zA-Z0-9_.]{0,39}$/.test(name);
  let selected=null,edges=[],nodes=[],lines=syntax.split('\n').filter(Boolean);
  const history=[];
  const save=()=>history.push(JSON.stringify({nodes,edges,lines}));
  function add(name,latent=false,position){
    if(nodes.some(n=>n.name===name))return;
    const i=nodes.length;
    nodes.push({name,latent,x:position?.x??(108+207*(i%3)),y:position?.y??(48+91*Math.floor(i/3))});
  }
  function readDraft(){
  nodes=[];edges=[];
  for(const line of lines){
    const found=line.match(/^\s*([A-Za-z][\w.]*)\s*=~/);
    if(found)add(found[1],true);
  }
  for(const line of lines){
    const match=line.split('#')[0].match(/^\s*([A-Za-z][\w.]*)\s*(=~|~~|~)\s*(.+)$/);
    if(!match)continue;
    const [,left,op,terms]=match;
    for(const term of terms.split('+')){
      const right=term.split('*').pop().trim();
      if(!valid(right))continue;
      add(left);add(right);
      edges.push({a:op==='~'?right:left,b:op==='~'?left:right,op});
    }
  }
  const factors=nodes.filter(n=>n.latent);
  // Group items below their factors. Clearance at the top routes long paths.
  if(factors.length<=3 && factors.length>0){
    const placed=new Set();let maxRow=0;
    factors.forEach((n,i)=>{
      n.x=320+(i-(factors.length-1)/2)*216;n.y=83;
      const items=edges.filter(e=>e.op==='=~'&&e.a===n.name);
      items.forEach((edge,j)=>{
        const item=nodes.find(x=>x.name===edge.b);
        if(!item||item.latent||placed.has(item))return;
        placed.add(item);item.x=n.x;item.y=164+68*j;maxRow=Math.max(maxRow,item.y);
      });
    });
    nodes.filter(n=>!n.latent&&!placed.has(n)).forEach((n,j)=>{
      n.x=108+207*(j%3);n.y=maxRow+68+68*Math.floor(j/3);
    });
  }
  }
  function connect(n){
    if(!selected){
      selected=n;
      notice.textContent='From '+n.name+' · select a second node.';
      render();return;
    }
    let a=selected.name,b=n.name,op=operation.value;
    if(a===b){selected=null;notice.textContent='Selection cleared.';render();return;}
    if(op==='=~' && !selected.latent){notice.textContent='Select a factor first.';selected=null;render();return;}
    if(edges.some(e=>e.op===op&&((e.a===a&&e.b===b)||(op==='~~'&&e.a===b&&e.b===a)))){
      notice.textContent='That relationship already exists.';selected=null;render();return;
    }
    save();edges.push({a,b,op});lines.push(op==='~'?b+' ~ '+a:a+' '+op+' '+b);
    selected=null;notice.textContent='Added '+lines.at(-1);render();
  }
  readDraft();
  function arrows(){
    svg.querySelectorAll('.draftArrow').forEach(l=>l.remove());
    for(const e of edges){
      const a=nodes.find(n=>n.name===e.a),b=nodes.find(n=>n.name===e.b);
      if(!a||!b||a===b)continue;
      const dx=b.x-a.x,dy=b.y-a.y;
      const cut=n=>1/Math.max(2.1,n.latent?Math.hypot(dx/78,dy/23):Math.max(Math.abs(dx/78),Math.abs(dy/23)));
      const l=document.createElementNS(svg.namespaceURI,'path');
      const attrs={x1:a.x+cut(a)*dx,y1:a.y+cut(a)*dy,x2:b.x-cut(b)*dx,y2:b.y-cut(b)*dy,stroke:'#5456b7','stroke-width':2,'marker-end':'url(#draftHead)'};
      let path='M'+attrs.x1+' '+attrs.y1+' L'+attrs.x2+' '+attrs.y2;
      if(e.op==='=~' && dy>105 && Math.abs(dx)<45){
        const side=a.x>400?-1:1,off=side*(77+Math.min(11,dy/24));
        path='M'+(a.x+side*60)+' '+(a.y+12)+' C'+(a.x+off*1.27)+' '+(a.y+32)+' '+(b.x+off*1.17)+' '+b.y+' '+(b.x+side*78)+' '+b.y;
      }else if(Math.abs(dx)>300 && Math.abs(dy)<42){
        const sign=dy===0||a.y>68?-1:1;
        path='M'+a.x+' '+(a.y+sign*23)+' Q'+((a.x+b.x)/2)+' '+(Math.min(a.y,b.y)+sign*120)+' '+b.x+' '+(b.y+sign*23);
      }
      attrs.d=path;attrs.class='draftArrow';attrs.fill='none';
      if(e.op==='~~')attrs['marker-start']='url(#draftHead)';
      if(e.op==='=~')attrs['stroke-dasharray']='5 3';
      Object.entries(attrs).forEach(([k,v])=>l.setAttribute(k,v));
      svg.append(l);
    }
  }
  function render(){
    q('pre').textContent=lines.join('\n')||'No relationships yet';
    const row=q('.removeLine select');
    row.replaceChildren(...lines.map((line,i)=>new Option(line,String(i))));
    q('#removeDraft').disabled=!lines.length;
    q('#backDraft').disabled=!history.length;
    stage.querySelectorAll('button').forEach(b=>b.remove());
    stage.style.height=Math.max(320,...nodes.map(n=>n.y+46))+'px';
    for(const n of nodes){
      const btn=document.createElement('button');
      btn.textContent=n.name;btn.title=n.name;
      btn.className=(n.latent?'latent ':'')+(n===selected?'selected':'');
      stage.append(btn);
      const position=()=>{btn.style.left=n.x+'px';btn.style.top=n.y+'px';};
      position();
      let offset=null,moved=false;
      btn.onpointerdown=e=>{
        offset=[e.clientX-n.x,e.clientY-n.y];moved=false;btn.setPointerCapture(e.pointerId);
      };
      btn.onpointermove=e=>{
        if(!offset)return;
        const x=e.clientX-offset[0],y=e.clientY-offset[1];
        if(!moved && Math.hypot(x-n.x,y-n.y)<4)return;
        moved=true;
        n.x=Math.min(stage.clientWidth-80,Math.max(80,x));n.y=Math.min(stage.clientHeight-25,Math.max(25,y));
        position();arrows();
      };
      btn.onpointercancel=btn.onpointerup=()=>{offset=null;};
      btn.onclick=e=>{if(!moved||!e.detail)connect(n);};
    }
    arrows();
  }
  function place(name,position){
    if(!columns.includes(name)||!valid(name)){notice.textContent='Use column names starting with a letter.';return;}
    if(nodes.some(n=>n.name===name)){notice.textContent=name+' is already on the canvas.';return;}
    save();add(name,false,position);render();
  }
  for(const name of columns){
    const b=document.createElement('button');
    b.draggable=true;b.textContent=name;
    b.onclick=()=>place(name);b.ondragstart=e=>e.dataTransfer.setData('text/plain',name);
    q('.palette').append(b);
  }
  stage.ondragover=e=>e.preventDefault();
  stage.ondrop=e=>{
    e.preventDefault();const r=stage.getBoundingClientRect();
    place(e.dataTransfer.getData('text/plain'),{x:Math.max(80,Math.min(r.width-80,e.clientX-r.left)),y:Math.max(25,e.clientY-r.top)});
  };
  q('#addFactor').onclick=()=>{
    const name=q('input').value.trim();
    if(!valid(name)||columns.includes(name)||nodes.some(n=>n.name===name)){notice.textContent='Use a unique factor name starting with a letter.';return;}
    save();add(name,true);q('input').value='';render();
  };
  q('#removeDraft').onclick=()=>{
    const i=q('.removeLine select').selectedIndex;
    if(i<0)return;
    save();lines.splice(i,1);selected=null;readDraft();render();
    notice.textContent='Line removed. Check any dependent labels in your syntax.';
  };
  q('#backDraft').onclick=()=>{
    if(!history.length)return;
    ({nodes,edges,lines}=JSON.parse(history.pop()));selected=null;notice.textContent='Last edit undone.';render();
  };
  q('#clearDraft').onclick=()=>{
    save();nodes=[];edges=[];lines=[];selected=null;notice.textContent='Choose variables or add a factor.';render();
  };
  q('#applyDraft').onclick=()=>{
    const input=document.getElementById('syntax');
    input.value=lines.join('\n');
    input.dispatchEvent(new Event('input',{bubbles:true}));
    input.dispatchEvent(new Event('change',{bubbles:true}));
    dialog.close();
  };
  q('#closeDraft').onclick=()=>dialog.close();
  dialog.onclose=()=>dialog.remove();
  dialog.showModal();render();
}
function downloadGraphic(png){
  const svg=document.querySelector('#graph svg')?.cloneNode(true);
  if(!svg)return;
  const {width,height}=svg.viewBox.baseVal;
  svg.setAttribute('xmlns','http://www.w3.org/2000/svg');
  svg.setAttribute('width',width);svg.setAttribute('height',height);
  svg.setAttribute('font-family','Arial, sans-serif');
  svg.querySelectorAll('.beta').forEach(g=>{
    g.querySelector('rect').setAttribute('fill','white');
    g.querySelector('rect').setAttribute('stroke','#7995a1');
    g.querySelector('text').setAttribute('fill','#171c39');
  });
  const source=URL.createObjectURL(new Blob([new XMLSerializer().serializeToString(svg)],{type:'image/svg+xml;charset=utf-8'}));
  function save(url,ext){
    const a=document.createElement('a');a.href=url;
    a.download='SEM-'+(document.getElementById('measure').classList.contains('on')?'loadings':'paths')+'.'+ext;
    a.click();setTimeout(()=>URL.revokeObjectURL(url),5000);
  }
  if(!png)return save(source,'svg');
  const img=new Image();
  img.onload=()=>{
    const c=document.createElement('canvas'),scale=Math.min(4,8000/height);
    c.width=width*scale;c.height=height*scale;
    const ctx=c.getContext('2d');ctx.fillStyle='#fff';ctx.fillRect(0,0,c.width,c.height);
    ctx.drawImage(img,0,0,c.width,c.height);URL.revokeObjectURL(source);
    c.toBlob(blob=>save(URL.createObjectURL(blob),'png'));
  };
  img.src=source;
}
document.addEventListener('DOMContentLoaded',()=>{
  Shiny.addCustomMessageHandler('editor',editModel);
  document.addEventListener('click',e=>{
    if(['saveSVG','savePNG'].includes(e.target.id))downloadGraphic(e.target.id==='savePNG');
    const menu=document.querySelector('.exports details');
    if(menu && (e.target.closest('a')||!menu.contains(e.target)))menu.open=false;
  });
});
