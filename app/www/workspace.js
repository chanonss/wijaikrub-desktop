/* The workspace stores only column width locally, never uploaded data. */
(() => {
  const key = 'wijaikrub-workspace-layout-v1';
  const defaults = {columns:50};
  let layout = {...defaults};
  let method = '';
  let availability = {data:false,method:false,result:false};
  let drag = null;
  let saveTimer;
  const root = () => document.getElementById('analysis-workspace');
  const clamp = (n,min,max) => Math.min(max,Math.max(min,n));
  try {
    const saved = JSON.parse(localStorage.getItem(key));
    for (const name of Object.keys(defaults)) {
      if (saved && Number.isFinite(saved[name])) layout[name] = clamp(saved[name],30,70);
    }
  } catch (_) { /* Private browsing may disable storage. */ }
  function limits() {
    const panel = document.getElementById('workspace-panes');
    if (!panel) return [30,70];
    const lower = Math.min(48, Math.max(30, 100*280/Math.max(panel.clientWidth,1)));
    return [lower,100-lower];
  }
  function updateTables() {
    if (window.jQuery && jQuery.fn.dataTable) jQuery.fn.dataTable.tables({visible:true,api:true}).columns.adjust();
    window.dispatchEvent(new Event('resize'));
  }
  function apply(save=false) {
    const workspace = root(); if (!workspace) return;
    for (const name of Object.keys(layout)) {
      const [min,max]=limits();
      const value=clamp(layout[name],min,max);
      workspace.style.setProperty(`--${name}-first`,`${value}fr`);
      workspace.style.setProperty(`--${name}-second`,`${100-value}fr`);
      const handle=workspace.querySelector(`[data-split="${name}"]`);
      if(handle){handle.setAttribute('aria-valuenow',Math.round(value));handle.setAttribute('aria-valuemin',Math.ceil(min));handle.setAttribute('aria-valuemax',Math.floor(max));}
    }
    if(save){try{localStorage.setItem(key,JSON.stringify(layout));}catch(_){} clearTimeout(saveTimer);saveTimer=setTimeout(updateTables,100);}
  }
  const menuItems = panel => [...panel.children].flatMap(child => child.classList.contains('menu-sub') ? [child.querySelector(':scope > .menu-item')] :
    child.matches('.menu-item') ? [child] : []).filter(item => item && !item.disabled && item.getAttribute('aria-disabled') !== 'true');
  function setSub(sub, open) {
    const trigger = sub.querySelector(':scope > .menu-item'); const panel = sub.querySelector(':scope > .menu-panel');
    sub.classList.toggle('is-open', open); panel.hidden = !open; trigger.setAttribute('aria-expanded', String(open));
    if (open) {
      panel.classList.remove('is-flipped');
      if (panel.getBoundingClientRect().right > window.innerWidth - 8) panel.classList.add('is-flipped');
    } else sub.querySelectorAll('.menu-sub.is-open').forEach(inner => setSub(inner, false));
  }
  function setMenu(menu, open) {
    const trigger = menu.querySelector(':scope > .menu-trigger'); const panel = menu.querySelector(':scope > .menu-panel');
    menu.classList.toggle('is-open', open); panel.hidden = !open; trigger.setAttribute('aria-expanded', String(open));
    if (!open) menu.querySelectorAll('.menu-sub.is-open').forEach(sub => setSub(sub, false));
  }
  function closeMenus(except) {
    document.querySelectorAll('.menu.is-open').forEach(menu => { if (menu !== except) setMenu(menu, false); });
  }
  const anyMenuOpen = () => !!document.querySelector('.menu.is-open');
  function openMenu(menu, focusFirst = false) {
    closeMenus(menu); setMenu(menu, true);
    if (focusFirst) menuItems(menu.querySelector(':scope > .menu-panel'))[0]?.focus();
  }
  document.addEventListener('click', event => {
    const trigger = event.target.closest('.menu-trigger');
    if (trigger) { const menu = trigger.parentElement; menu.classList.contains('is-open') ? setMenu(menu, false) : openMenu(menu); return; }
    const sub = event.target.closest('.menu-has-sub');
    if (sub) { const parent = sub.parentElement; setSub(parent, !parent.classList.contains('is-open')); return; }
    if (event.target.closest('.menu-item')) { setTimeout(() => closeMenus(), 0); return; }
    if (!event.target.closest('.menu-panel')) closeMenus();
  });
  document.addEventListener('mouseover', event => {
    if (!anyMenuOpen()) return;
    const trigger = event.target.closest('.menu-trigger');
    if (trigger && !trigger.parentElement.classList.contains('is-open')) { openMenu(trigger.parentElement); return; }
    const row = event.target.closest('.menu-panel > .menu-item, .menu-panel > .menu-sub');
    if (!row) return;
    const panel = row.parentElement;
    panel.querySelectorAll(':scope > .menu-sub.is-open').forEach(sub => { if (sub !== row) setSub(sub, false); });
    if (row.classList.contains('menu-sub')) setSub(row, true);
  });
  document.addEventListener('keydown', event => {
    const inMenu = event.target.closest('.menubar'); if (!inMenu) return;
    const key = event.key;
    const panel = event.target.closest('.menu-panel');
    const menu = event.target.closest('.menu');
    if (key === 'Escape') {
      if (!anyMenuOpen()) return;
      const sub = event.target.closest('.menu-submenu');
      if (sub) { const parentSub = sub.parentElement; setSub(parentSub, false); parentSub.querySelector(':scope > .menu-item').focus(); }
      else { closeMenus(); menu?.querySelector(':scope > .menu-trigger').focus(); }
      event.preventDefault(); return;
    }
    const topTriggers = [...document.querySelectorAll('.menu-trigger')];
    if (event.target.classList.contains('menu-trigger')) {
      if (key === 'ArrowDown' || key === 'Enter' || key === ' ') { event.preventDefault(); openMenu(menu, true); }
      else if (key === 'ArrowRight' || key === 'ArrowLeft') {
        event.preventDefault();
        const next = topTriggers[(topTriggers.indexOf(event.target) + (key === 'ArrowRight' ? 1 : -1) + topTriggers.length) % topTriggers.length];
        if (anyMenuOpen()) openMenu(next.parentElement, true); next.focus();
      }
      return;
    }
    if (!panel) return;
    const items = menuItems(panel); const index = items.indexOf(event.target.closest('.menu-item'));
    if (key === 'ArrowDown' || key === 'ArrowUp') { event.preventDefault(); items[(index + (key === 'ArrowDown' ? 1 : -1) + items.length) % items.length]?.focus(); }
    else if (key === 'Home') { event.preventDefault(); items[0]?.focus(); }
    else if (key === 'End') { event.preventDefault(); items[items.length - 1]?.focus(); }
    else if (key === 'ArrowRight') {
      const sub = event.target.closest('.menu-sub');
      if (sub && event.target.classList.contains('menu-has-sub')) { event.preventDefault(); setSub(sub, true); menuItems(sub.querySelector(':scope > .menu-panel'))[0]?.focus(); }
      else { event.preventDefault(); const next = topTriggers[(topTriggers.indexOf(menu.querySelector(':scope > .menu-trigger')) + 1) % topTriggers.length]; openMenu(next.parentElement, true); }
    } else if (key === 'ArrowLeft') {
      event.preventDefault();
      const subPanel = event.target.closest('.menu-submenu');
      if (subPanel) { const parentSub = subPanel.parentElement; setSub(parentSub, false); parentSub.querySelector(':scope > .menu-item').focus(); }
      else { const prev = topTriggers[(topTriggers.indexOf(menu.querySelector(':scope > .menu-trigger')) - 1 + topTriggers.length) % topTriggers.length]; openMenu(prev.parentElement, true); }
    }
  });
  function selectPanel(side, name, focus = false) {
    const workspace = root(); if (!workspace) return;
    workspace.querySelectorAll(`[data-workspace-side="${side}"]`).forEach(tab => {
      const selected = tab.dataset.workspaceTab === name;
      tab.classList.toggle('is-active', selected);
      tab.setAttribute('aria-selected', String(selected));
      const panel = document.getElementById(tab.getAttribute('aria-controls'));
      if (panel) panel.hidden = !selected;
      if (selected && focus) tab.focus();
    });
    if (side === 'left' && name === 'preview') requestAnimationFrame(updateTables);
  }
  function applyMethod() {
    const workspace=root();if(!workspace)return;
    workspace.querySelectorAll('[data-method]').forEach(button=>{
      const selected=button.dataset.method===method;
      button.classList.toggle('is-selected',selected);button.setAttribute('aria-pressed',String(selected));
    });
    workspace.querySelectorAll('.krub-drop').forEach(drop=>{
      const hasSelected=!!drop.querySelector('[data-method].is-selected');
      const trigger=drop.querySelector(':scope > .menu-trigger');
      if(trigger) trigger.classList.toggle('is-selected', hasSelected);
    });
  }
  function applyAvailability() {
    const workspace=root();if(!workspace)return;
    const needs={download_docx:'result',download_bundle:'result',download_pdf:'result',download_data:'data',download_project:'data',download_template:'method',
      open_var_setup:'data',open_var_compute:'data',open_var_transform:'data',open_row_filter:'data'};
    for(const id of Object.keys(needs)){
      const available=!!availability[needs[id]];
      const button=document.getElementById(id);
      if(button){
        button.classList.toggle('workspace-disabled',!available);
        button.setAttribute('aria-disabled',String(!available));
        if(button.tagName==='BUTTON') button.disabled=!available;
      }
      workspace.querySelectorAll(`[data-quick-click="${id}"]`).forEach(q => {
        q.classList.toggle('workspace-disabled', !available);
        q.setAttribute('aria-disabled', String(!available));
        q.disabled = !available;
      });
    }
  }
  const prefsKey = 'wijaikrub-preferences-v1';
  const prefs = {autoPreview:true};
  try {
    const saved = JSON.parse(localStorage.getItem(prefsKey));
    if (saved && typeof saved.autoPreview === 'boolean') prefs.autoPreview = saved.autoPreview;
  } catch (_) { /* Storage may be unavailable. */ }
  function showPrefs() {
    document.querySelectorAll('[data-pref]').forEach(item => {
      const on = !!prefs[item.dataset.pref];
      item.classList.toggle('is-selected', on); item.setAttribute('aria-checked', String(on));
    });
  }
  function setPref(name, value) {
    prefs[name] = value; showPrefs();
    try { localStorage.setItem(prefsKey, JSON.stringify(prefs)); } catch (_) { /* Not persisted. */ }
  }
  // Focus mode: one panel takes the whole window ('left' | 'right'); '' shows both. Not persisted.
  let focused = '';
  function setFocus(side) {
    focused = side;
    const workspace = root(); if (!workspace) return;
    workspace.classList.toggle('focus-left', side === 'left');
    workspace.classList.toggle('focus-right', side === 'right');
    for (const name of ['left', 'right']) {
      const column = document.getElementById('workspace-' + name);
      if (column) column.inert = side !== '' && side !== name;
      const on = side === name;
      workspace.querySelectorAll('.pane-focus[data-focus="' + name + '"]').forEach(button => {
        const label = on ? 'คืนขนาดแผง' : 'ขยายแผงนี้เต็มพื้นที่';
        button.setAttribute('aria-pressed', String(on)); button.setAttribute('aria-label', label); button.title = label;
        button.classList.toggle('is-on', on);
      });
    }
    clearTimeout(saveTimer); saveTimer = setTimeout(updateTables, 80);
    requestAnimationFrame(updateTables);
  }
  // Apply saved settings to the visible inputs. The controls are drawn by the server after the data
  // and method arrive, so keep trying (about 8 s) until every id exists.
  function setOne(id, raw) {
    const values = (Array.isArray(raw) ? raw : [raw]).map(String);
    const element = document.getElementById(id);
    if (element && element.closest('.variable-binding')) {
      return typeof window.wijaikrubSetVariables === 'function' && window.wijaikrubSetVariables(id, values);
    }
    const fire = el => { el.dispatchEvent(new Event('input', {bubbles:true})); el.dispatchEvent(new Event('change', {bubbles:true})); };
    const radios = document.querySelectorAll('input[type="radio"][name="' + id + '"]');
    if (radios.length) { radios.forEach(r => { r.checked = values.includes(r.value); }); fire([...radios].find(r => r.checked) || radios[0]); return true; }
    const boxes = document.querySelectorAll('input[type="checkbox"][name="' + id + '"]');
    if (boxes.length) { boxes.forEach(b => { b.checked = values.includes(b.value); }); fire(boxes[0]); return true; }
    if (!element) return false;
    if (element.type === 'checkbox') element.checked = ['true', '1'].includes(values[0]);
    else element.value = values[0];
    fire(element);
    return true;
  }
  // The settings are only drawn while their tab is showing, so new data must not switch to the data tab meanwhile.
  let restoringSince = -Infinity;
  function restoreInputs(inputs, instance) {
    const pending = new Map(Object.entries(inputs));
    restoringSince = Date.now();
    selectPanel('left', 'settings');
    let attempts = 0;
    const timer = setInterval(() => {
      attempts += 1;
      const drawn = instance === undefined || document.querySelector(`[data-controls-instance="${instance}"]`);
      if (!drawn && attempts <= 80) return;
      // Apply the pickers first: label inputs only exist after their JAR columns are assigned.
      for (const [id, value] of [...pending]) { if (setOne(id, value)) pending.delete(id); }
      if (!pending.size || attempts > 80) clearInterval(timer);
    }, 100);
  }
  function init() {
    const workspace=root();if(!workspace||workspace.dataset.initialized)return;
    workspace.dataset.initialized='true';
    apply();applyMethod();applyAvailability();showPrefs();selectPanel('left','settings');selectPanel('right','report');
    if(window.Shiny){
      Shiny.setInputValue('workspace_ready',Date.now(),{priority:'event'});
      try{const saved=JSON.parse(localStorage.getItem('wijaikrub-digits-v1'));if(saved&&typeof saved==='object')Shiny.setInputValue('digits_restore',saved,{priority:'event'});}catch(_){}
    }
  }
  // Escape closes the pop-up about a taken name first, and leaves the form behind it open.
  document.addEventListener('keydown',event=>{
    const alert=event.key==='Escape'&&document.getElementById('name-alert');
    if(!alert) return;
    event.preventDefault();event.stopImmediatePropagation();alert.querySelector('.btn-primary').click();
  },true);
  document.addEventListener('click',async event=>{
    document.querySelectorAll('.account-menu[open]').forEach(menu=>{
      if(!menu.contains(event.target)) menu.open=false;
    });
    const disabled=event.target.closest('.workspace-disabled');if(disabled){event.preventDefault();event.stopImmediatePropagation();return;}
    const panelTab=event.target.closest('[data-workspace-tab]');
    if(panelTab){selectPanel(panelTab.dataset.workspaceSide,panelTab.dataset.workspaceTab);return;}
    if(event.target.closest('.ribbon-method')) selectPanel('left','settings');
    const aboutTab=event.target.closest('[data-about-tab]');
    if(aboutTab){
      const target=aboutTab.dataset.aboutTab;
      document.querySelectorAll('[data-about-tab]').forEach(b=>{
        const on=b===aboutTab; b.classList.toggle('is-active',on); b.setAttribute('aria-selected',String(on));
      });
      document.querySelectorAll('[data-about-pane]').forEach(p=>{ p.hidden=p.dataset.aboutPane!==target; });
      return;
    }
    const openLeft=event.target.closest('[data-open-left-tab]');
    if(openLeft){selectPanel('left',openLeft.dataset.openLeftTab);return;}
    const ribbonTab=event.target.closest('[data-ribbon-tab]');
    if(ribbonTab){
      const target=ribbonTab.dataset.ribbonTab;
      document.querySelectorAll('[data-ribbon-tab]').forEach(b=>{
        const on=b===ribbonTab; b.classList.toggle('is-active',on); b.setAttribute('aria-selected',String(on));
      });
      document.querySelectorAll('[data-ribbon-group]').forEach(g=>{ g.hidden=g.dataset.ribbonGroup!==target; });
      return;
    }
    const exampleGroup=event.target.closest('[data-example-group]');
    if(exampleGroup){
      document.querySelectorAll('[data-example-group]').forEach(b=>{
        const on=b===exampleGroup; b.setAttribute('aria-selected',String(on));
        document.getElementById(b.getAttribute('aria-controls')).hidden=!on;
      });
      return;
    }
    for(const [name,id] of [['openExample','open_example'],['confirmExample','confirm_example'],['restoreExample','restore_example']]){
      const button=event.target.closest(`[data-${name.replace('E','-e')}]`);
      if(button){if(window.Shiny)Shiny.setInputValue(id,button.dataset[name],{priority:'event'});return;}
    }
    if(event.target.closest('[data-copy-guide]')){
      const content=document.getElementById('guide-report-text');const status=document.querySelector('.guide-copy-status');if(!content||!status)return;
      try{await navigator.clipboard.writeText(content.textContent);status.textContent='คัดลอกแล้ว';}
      catch(_){status.textContent='เลือกข้อความเพื่อคัดลอก';}
      return;
    }
    // Pop-up about a variable name that is taken: use the suggested name, or go back to the form.
    const named=event.target.closest('[data-name-alert]');
    if(named){const alert=named.closest('.krub-name-alert');const field=document.getElementById(alert.dataset.field);alert.remove();if(field)delete field.dataset.sent;
      if(field&&named.dataset.nameAlert){field.value=named.dataset.nameAlert;field.dispatchEvent(new Event('input',{bubbles:true}));field.dispatchEvent(new Event('change',{bubbles:true}));}
      if(field){field.focus();field.select();}return;}
    const quick=event.target.closest('[data-quick-click]');
    if(quick){const target=document.getElementById(quick.dataset.quickClick);if(target){if(quick.dataset.method)selectPanel('left','settings');target.click();}return;}
    const pref=event.target.closest('[data-pref]');
    if(pref){setPref(pref.dataset.pref,!prefs[pref.dataset.pref]);return;}
    if(event.target.closest('#caption-edit-toggle')){
      const field=document.getElementById('caption');const button=document.getElementById('caption-edit-toggle');
      field.readOnly=!field.readOnly;button.textContent=field.readOnly?'Edit':'Done';
      button.setAttribute('aria-label',field.readOnly?'แก้ไขชื่อตาราง':'ยืนยันชื่อตาราง');
      if(!field.readOnly)field.focus();else field.blur();
      return;
    }
    if(event.target.closest('#reset_analysis')){const field=document.getElementById('caption');const button=document.getElementById('caption-edit-toggle');if(field)field.readOnly=false;if(button){button.textContent='Done';button.setAttribute('aria-label','ยืนยันชื่อตาราง');}selectPanel('left','settings');selectPanel('right','report');}
    if(event.target.closest('[data-project-open]')){const input=document.getElementById('project_file');if(input){input.value='';input.click();}return;}
    if(event.target.closest('[data-workspace-import]')){const input=root()?.querySelector('input[type="file"]');if(input)input.click();return;}
    const focus=event.target.closest('[data-focus]');
    if(focus){const side=focus.dataset.focus;setFocus(focused===side?'':side);return;}
    if(event.target.closest('[data-reset-layout]')){layout={...defaults};apply(true);setFocus('');return;}
    if(event.target.closest('[data-copy-code]')){
      const content=document.getElementById('analysis-r-code');const status=document.querySelector('.code-copy-status');if(!content||!status)return;
      try{await navigator.clipboard.writeText(content.textContent);status.textContent='คัดลอกแล้ว';}
      catch(_){status.textContent='เลือกข้อความเพื่อคัดลอก หรือดาวน์โหลด .R';}
    }
  },true);
  document.addEventListener('keydown',event=>{
    if(event.key==='Escape'){
      document.querySelectorAll('.account-menu[open]').forEach(menu=>{menu.open=false;menu.querySelector('summary').focus();});
    }
    const handle=event.target.closest('[data-split]');
    if(handle){
      const name=handle.dataset.split;
      const back='ArrowLeft';const forward='ArrowRight';
      if(![back,forward,'Home','End'].includes(event.key))return;
      event.preventDefault();const [min,max]=limits();
      layout[name]=event.key==='Home'?min:event.key==='End'?max:clamp(layout[name]+(event.key===forward?1:-1)*(event.shiftKey?5:2),min,max);
      apply(true);return;
    }
    const panelTab=event.target.closest('[data-workspace-tab]');
    if(panelTab && ['ArrowLeft','ArrowRight','Home','End'].includes(event.key)){
      event.preventDefault();
      const tabs=[...root().querySelectorAll(`[data-workspace-side="${panelTab.dataset.workspaceSide}"]`)];
      const index=event.key==='Home'?0:event.key==='End'?tabs.length-1:
        (tabs.indexOf(panelTab)+(event.key==='ArrowRight'?1:-1)+tabs.length)%tabs.length;
      selectPanel(panelTab.dataset.workspaceSide,tabs[index].dataset.workspaceTab,true);
      return;
    }
  });
  document.addEventListener('pointerdown',event=>{
    const handle=event.target.closest('[data-split]');if(!handle||event.button!==0||focused)return;
    event.preventDefault();handle.focus();handle.setPointerCapture(event.pointerId);
    drag={handle,name:handle.dataset.split};root().classList.add('is-resizing');
  });
  document.addEventListener('pointermove',event=>{
    if(!drag)return;
    const name=drag.name;const panel=document.getElementById('workspace-panes');
    const bounds=panel.getBoundingClientRect();const [min,max]=limits();
    layout[name]=clamp(100*(event.clientX-bounds.left)/bounds.width,min,max);apply();
  });
  function endDrag(){if(!drag)return;root()?.classList.remove('is-resizing');drag=null;apply(true);}
  document.addEventListener('pointerup',endDrag);document.addEventListener('pointercancel',endDrag);
  document.addEventListener('dblclick',event=>{const handle=event.target.closest('[data-split]');if(handle){layout[handle.dataset.split]=defaults[handle.dataset.split];apply(true);}});
  window.addEventListener('resize',()=>apply());
  // Option sections slide open and shut instead of jumping. A second click turns the motion around.
  const motion=new WeakMap();
  function toggleSection(box){
    const summary=box.querySelector(':scope > summary');
    const opening=!box.open||box.classList.contains('is-closing');
    const from=box.offsetHeight;
    motion.get(box)?.cancel();
    box.classList.toggle('is-closing',!opening);
    if(opening) box.open=true;
    const edges=box.offsetHeight-box.clientHeight;
    const to=opening?box.offsetHeight:summary.offsetHeight+edges;
    const slide=box.animate([{height:from+'px'},{height:to+'px'}],{duration:200,easing:'ease'});
    motion.set(box,slide);
    slide.onfinish=()=>{motion.delete(box);if(!opening)box.open=false;box.classList.remove('is-closing');};
  }
  document.addEventListener('click',event=>{
    const summary=event.target.closest('details.krub-opt-box > summary');
    if(!summary||event.defaultPrevented||event.target.closest('button, a, input, label')||!summary.animate||matchMedia('(prefers-reduced-motion: reduce)').matches)return;
    event.preventDefault();toggleSection(summary.parentElement);
  });
  // Settings that need another one stay visible but greyed out until every box named in data-enabled-by is ticked.
  function updateDependents(){
    const blocks=[...document.querySelectorAll('[data-enabled-by]')];
    blocks.forEach(block=>block.classList.toggle('is-off',!block.dataset.enabledBy.split(' ').every(id=>document.getElementById(id)?.checked)));
    blocks.forEach(block=>block.querySelectorAll('input').forEach(input=>{input.disabled=!!input.closest('.krub-dependent.is-off');}));
  }
  document.addEventListener('change',event=>{if(event.target.matches('input[type="checkbox"]'))updateDependents();});
  if(window.jQuery) jQuery(document).on('shiny:bound',updateDependents);
  // A table scrolled sideways gets a line beside its fixed first column.
  document.addEventListener('scroll',event=>{
    const area=event.target;if(!area.classList)return;
    const table=area.matches('.report-html-wrap')?area:area.matches('.report-pane .dataTables_scrollBody')?area.closest('.dataTables_scroll'):null;
    if(table) table.classList.toggle('is-scrolled-x',area.scrollLeft>0);
  },true);
  function register(){
    if(!window.Shiny)return;
    Shiny.addCustomMessageHandler('workspace-method',value=>{method=value;applyMethod();});
    Shiny.addCustomMessageHandler('project-restore',value=>restoreInputs(value.inputs||{},value.instance));
    Shiny.addCustomMessageHandler('digits-save',value=>{try{localStorage.setItem('wijaikrub-digits-v1',JSON.stringify(value));}catch(_){}});
    Shiny.addCustomMessageHandler('workspace-uploaded',_message=>{if(prefs.autoPreview&&Date.now()-restoringSince>3000)selectPanel('left','preview');});
    // After an example is opened: its settings are on the left, how to read it on the right.
    Shiny.addCustomMessageHandler('example-opened',_message=>{setFocus('');selectPanel('right','guide');
      document.querySelector('.guide-body')?.scrollTo(0,0);});
    Shiny.addCustomMessageHandler('workspace-availability',value=>{availability=value;applyAvailability();});
  }
  document.addEventListener('DOMContentLoaded',()=>{register();init();new MutationObserver(init).observe(document.body,{childList:true,subtree:true});});
  if(window.jQuery) jQuery(document).on('shiny:connected',()=>{register();init();});
})();
