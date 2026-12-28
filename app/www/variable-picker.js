/* Visible variable assignment backed by standard Shiny select input bindings. */
(() => {
  function valueInput(target) { return target.querySelector('.variable-binding select'); }
  function values(target) { return Array.from(valueInput(target).selectedOptions, option => option.value); }
  function sourceValues(picker) { return Array.from(picker.querySelectorAll('.variable-option[aria-pressed="true"]'), option => option.dataset.variable); }
  // A conditionalPanel that is switched off hides its targets; a hidden tab pane must not.
  const visible = element => { const panel = element.closest('[data-display-if]'); return !panel || panel.style.display !== 'none'; };
  function assignedNames(picker) {
    // Only targets currently shown count, so a hidden layout never swallows variables.
    const names = new Set();
    picker.querySelectorAll('.variable-target').forEach(target => {
      if (visible(target)) values(target).forEach(name => names.add(name));
    });
    return names;
  }
  function refresh(picker) {
    if (!picker) return;
    if (!picker.dataset.watching) {
      picker.dataset.watching = 'true';
      let queued = false;
      new MutationObserver(() => {
        if (queued) return; queued = true;
        requestAnimationFrame(() => { queued = false; refresh(picker); });
      }).observe(picker, {subtree: true, attributes: true, attributeFilter: ['style', 'class']});
    }
    const assigned = assignedNames(picker);
    picker.querySelectorAll('.variable-option').forEach(option => {
      const used = assigned.has(option.dataset.variable);
      if (option.hidden !== used) option.hidden = used;
      if (used && option.getAttribute('aria-pressed') === 'true') option.setAttribute('aria-pressed', 'false');
    });
    const empty = ![...picker.querySelectorAll('.variable-option')].some(option => !option.hidden);
    const source = picker.querySelector('.variable-source');
    if (source) source.classList.toggle('is-exhausted', empty);
    const selected = sourceValues(picker);
    picker.querySelectorAll('.variable-target').forEach(target => {
      const allowed = JSON.parse(target.dataset.choices);
      const current = values(target);
      target.querySelector('.variable-assign').disabled = !selected.some(name => allowed.includes(name) && !current.includes(name));
    });
    const clear = picker.querySelector('.variable-clear-all');
    if (clear) clear.disabled = !assigned.size;
  }
  // Pre-select the next free variable after the one just moved, so the arrow can be pressed repeatedly.
  function selectNext(picker, target, movedNames) {
    const options = [...picker.querySelectorAll('.variable-option')];
    options.forEach(option => option.setAttribute('aria-pressed', 'false'));
    const allowed = JSON.parse(target.dataset.choices);
    const free = option => !option.hidden && allowed.includes(option.dataset.variable);
    const lastMoved = Math.max(...options.map((option, index) => movedNames.includes(option.dataset.variable) ? index : -1));
    const next = options.slice(lastMoved + 1).find(free) || options.find(free);
    if (next) {
      next.setAttribute('aria-pressed', 'true');
      next.scrollIntoView({block: 'nearest'});
    }
    // Recompute which arrows are enabled now that the new selection is in place.
    refresh(picker);
  }
  function render(target) {
    const box = target.querySelector('.variable-values');
    box.replaceChildren();
    const current = values(target);
    if (!current.length) {
      const hint = document.createElement('span');
      hint.className = 'variable-empty';
      hint.textContent = target.dataset.multiple === 'true' ? 'เพิ่มตัวแปรที่ต้องการ' : 'เพิ่ม 1 ตัวแปร';
      box.append(hint);
    }
    current.forEach(name => {
      const row = document.createElement('div'); row.className = 'variable-chip';
      const label = document.createElement('span'); label.textContent = name;
      const remove = document.createElement('button');
      remove.type = 'button'; remove.className = 'variable-remove'; remove.dataset.value = name;
      remove.textContent = '×'; remove.setAttribute('aria-label', `นำ ${name} ออก`);
      row.append(label, remove); box.append(row);
    });
    refresh(target.closest('.variable-picker'));
  }
  function setValues(target, next) {
    const input = valueInput(target);
    input.replaceChildren(...next.map(name => new Option(name, name, true, true)));
    // Shiny's native binding subscribes to jQuery change events.
    window.jQuery(input).trigger('change');
    render(target);
  }
  document.addEventListener('click', event => {
    const option = event.target.closest('.variable-option');
    if (option) {
      // One variable at a time: choosing another replaces the selection (click again to clear).
      const wasSelected = option.getAttribute('aria-pressed') === 'true';
      option.closest('.variable-picker').querySelectorAll('.variable-option').forEach(other => other.setAttribute('aria-pressed', 'false'));
      option.setAttribute('aria-pressed', wasSelected ? 'false' : 'true');
      refresh(option.closest('.variable-picker'));
      return;
    }
    const clearAll = event.target.closest('.variable-clear-all');
    if (clearAll) {
      const picker = clearAll.closest('.variable-picker');
      picker.querySelectorAll('.variable-target').forEach(target => { if (values(target).length) setValues(target, []); });
      picker.querySelectorAll('.variable-option').forEach(option => option.setAttribute('aria-pressed', 'false'));
      refresh(picker);
      picker.querySelector('.variable-help').textContent = 'ล้างตัวแปรทั้งหมดแล้ว · เริ่มเลือกใหม่ได้ทันที';
      return;
    }
    const assign = event.target.closest('.variable-assign');
    const remove = event.target.closest('.variable-remove');
    if (!assign && !remove) return;
    const target = event.target.closest('.variable-target');
    const picker = target.closest('.variable-picker');
    if (assign) {
      const allowed = JSON.parse(target.dataset.choices);
      const requested = sourceValues(picker);
      const accepted = requested.filter(name => allowed.includes(name));
      const next = target.dataset.multiple === 'true' ? [...new Set([...values(target), ...accepted])] : accepted.slice(0, 1);
      if (accepted.length) { setValues(target, next); selectNext(picker, target, accepted); }
      picker.querySelector('.variable-help').textContent = accepted.length < requested.length
        ? 'เพิ่มเฉพาะตัวแปรที่ใช้ได้ · ตัวแปรตามต้องเป็นตัวเลข'
        : target.dataset.multiple === 'true' ? 'เพิ่มตัวแปรแล้ว · กด × เพื่อนำออก' : 'กำหนดตัวแปรแล้ว (รับได้ครั้งละ 1 ตัวแปร)';
    } else {
      setValues(target, values(target).filter(name => name !== remove.dataset.value));
      target.querySelector('.variable-assign').focus();
      picker.querySelector('.variable-help').textContent = 'นำตัวแปรออกแล้ว';
    }
  });
  // Used by workspace.js when opening a project: set a picker's values by its input id.
  window.wijaikrubSetVariables = (id, names) => {
    const select = document.getElementById(id);
    const target = select && select.closest('.variable-target');
    if (!target) return false;
    const allowed = JSON.parse(target.dataset.choices);
    if (!allowed.length) return false;                       // controls not populated yet
    const next = names.filter(name => allowed.includes(name));
    setValues(target, target.dataset.multiple === 'true' ? next : next.slice(0, 1));
    return true;
  };
  function init() {
    if (!window.jQuery) return;
    window.jQuery(document).on('shiny:bound.variablePicker', event => {
      const target = event.target.closest?.('.variable-target');
      if (target) render(target);
    });
    document.querySelectorAll('.variable-target').forEach(render);
  }
  if (document.readyState === 'loading') document.addEventListener('DOMContentLoaded', init);
  else init();
})();
