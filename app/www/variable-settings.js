/* Variable settings beside the list of variables. Each change is sent as it is made. */
(() => {
  const form = () => document.getElementById('variable-form');
  const send = (input, value) => window.Shiny && Shiny.setInputValue(input, value, {priority: 'event'});
  const change = (field, value, item) => send('var_change', {variable: form().dataset.variable, field, value, item: item ?? null});
  const taken = () => { const names = JSON.parse(form().dataset.taken || '[]'); return Array.isArray(names) ? names : [names]; };
  let redrawing = false; // the server is replacing the panel
  let kept = null;       // what to put back afterwards
  let focusNext = '';    // where the keyboard should be after a row has moved

  function checkName(field) {
    const name = field.value.trim();
    const problem = !name ? 'กรุณาตั้งชื่อ ยังไม่บันทึก' : taken().includes(name) ? `มีการใช้ชื่อ “${name}” แล้ว ยังไม่บันทึกชื่อนี้` : '';
    const note = document.getElementById('vs_name_problem');
    note.textContent = problem; note.hidden = !problem;
    field.setAttribute('aria-invalid', String(!!problem));
    if (problem) document.getElementById('vs_status').textContent = 'ยังไม่บันทึกชื่อ';
    return !problem;
  }
  function commit(field) {
    if (redrawing || !form()) return;
    const value = field.value.trim();
    if (field.id === 'vs_name') {
      if (!value) { field.value = field.dataset.saved; checkName(field); return; }
      if (value !== field.dataset.saved && document.getElementById('name-alert')) return;
    }
    if (value === (field.dataset.sent ?? field.dataset.saved)) return;
    field.dataset.sent = value;
    change(field.dataset.varField, value, field.closest('[data-level]')?.dataset.level);
  }
  document.addEventListener('input', event => {
    const field = event.target.closest('[data-var-field]'); if (!field) return;
    delete field.dataset.sent;
    if (field.id === 'vs_name') checkName(field);
  });
  document.addEventListener('change', event => { const field = event.target.closest('[data-var-field]'); if (field) commit(field); });
  document.addEventListener('focusout', event => { const field = event.target.closest('[data-var-field]'); if (field) commit(field); });
  document.addEventListener('keydown', event => {
    const field = event.target.closest('[data-var-field]'); if (!field || event.key !== 'Escape') return;
    field.value = field.dataset.saved; delete field.dataset.sent;
    if (field.id === 'vs_name') checkName(field);
  });
  document.addEventListener('click', event => {
    const row = event.target.closest('[data-var-row]');
    if (row) {
      // A name that cannot be used must be dealt with first, or it would be lost without a word.
      const name = document.getElementById('vs_name');
      if (name && !checkName(name)) { if (!document.getElementById('name-alert')) { delete name.dataset.sent; commit(name); } return; }
      send('var_select', row.dataset.varRow); return;
    }
    if (!form()?.contains(event.target)) return;
    const type = event.target.closest('[data-var-measure]');
    if (type) { change('measure', type.dataset.varMeasure); return; }
    const move = event.target.closest('[data-var-move]');
    if (move) {
      const up = move.dataset.varMove === 'up';
      focusNext = `vs_${up ? 'up' : 'down'}_${Number(move.id.split('_').pop()) + (up ? -1 : 1)}`;
      change('move', move.dataset.varMove, move.closest('[data-level]').dataset.level); return;
    }
    if (event.target.closest('[data-var-all]')) send('var_all_levels', Date.now());
    else if (event.target.closest('[data-var-delete]')) send('vs_delete', form().dataset.variable);
  });

  // A new drawing of the panel keeps the place, the open section and text being typed.
  const scrollers = ['.krub-vs', '.krub-var-list'];
  function keep() {
    const active = document.activeElement;
    const inside = form()?.contains(active);
    const field = inside && active.matches('[data-var-field]') ? active : null;
    kept = {variable: form()?.dataset.variable, id: focusNext || (inside ? active.id : ''), more: !!document.getElementById('vs_more')?.open,
      typed: field && !focusNext && field.value !== field.dataset.saved && field.dataset.sent === undefined ? field.value : null,
      at: field ? [field.selectionStart, field.selectionEnd] : null};
    focusNext = '';
  }
  function putBack() {
    if (!kept || !form()) return;
    if (kept.variable === form().dataset.variable) {
      const more = document.getElementById('vs_more'); if (more) more.open = kept.more;
      let target = kept.id && document.getElementById(kept.id);
      if (target?.disabled) target = target.parentElement.querySelector('[data-var-move]:not(:disabled)');
      if (target) {
        if (kept.typed !== null) { target.value = kept.typed; if (target.id === 'vs_name') checkName(target); }
        target.focus({preventScroll: true});
        if (kept.at && target.setSelectionRange) target.setSelectionRange(...kept.at);
      }
    }
    kept = null;
  }
  const places = {};
  document.addEventListener('scroll', event => {
    if (event.target.matches?.('.krub-vs,.krub-var-list') && !redrawing) places[event.target.className] = [event.target.scrollTop, form()?.dataset.variable];
  }, true);
  function restoreScroll() {
    for (const selector of scrollers) {
      const area = document.querySelector(selector); const place = area && places[area.className];
      if (place && (selector === '.krub-var-list' || place[1] === form()?.dataset.variable)) area.scrollTop = place[0];
    }
  }
  // The workspace itself is drawn by the server, so wait for it.
  function watch() {
    const settings = document.getElementById('variable_settings'); const list = document.getElementById('variables_panel');
    if (!settings || !list || settings.dataset.watched) return;
    settings.dataset.watched = 'true';
    new MutationObserver(() => { if (!form()) return; redrawing = false; putBack(); restoreScroll(); }).observe(settings, {childList: true});
    new MutationObserver(restoreScroll).observe(list, {childList: true});
  }
  new MutationObserver(watch).observe(document.documentElement, {childList: true, subtree: true});
  jQuery(document).on('shiny:value', event => { if (event.name === 'variable_settings') { keep(); redrawing = true; } });
  jQuery(document).on('shiny:connected', () => {
    Shiny.addCustomMessageHandler('variable-saved', value => {
      const panel = form(); if (!panel || panel.dataset.variable !== value.variable) return;
      panel.dataset.taken = JSON.stringify(value.taken);
      if (value.field === 'name') {
        panel.dataset.variable = value.name; document.getElementById('vs_title').textContent = value.name;
        const field = document.getElementById('vs_name'); field.dataset.saved = value.name; checkName(field);
      }
      panel.querySelectorAll('[data-var-field]').forEach(field => { if (field.dataset.sent !== undefined) { field.dataset.saved = field.dataset.sent; delete field.dataset.sent; } });
      document.getElementById('vs_status').textContent = 'บันทึกแล้ว';
    });
  });
})();
