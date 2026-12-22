/* viewer.js — клиентская часть просмотрщика v2.
 * Состояние ползунков живёт здесь. Сервер считает только по «Пересчитать» (Enter, или авто-режим, 500 мс):
 *   Shiny.setInputValue('recalc', {…значения, nonce}) -> 'vw-computed' {params, ms, cached} | 'vw-error' {text}.
 * «Изменено / соответствует» клиент определяет сам, сравнивая ползунки с params последнего расчёта.
 */
(function () {
  'use strict';
  var CFG, S, APPLIED = null, busy = true, autoTimer = null, tipOwner = null, helpOpener = null;
  var EPS = 1e-9;
  function qs(s, r) { return (r || document).querySelector(s); }
  function qsa(s, r) { return Array.prototype.slice.call((r || document).querySelectorAll(s)); }
  function nonce() { return Date.now() + Math.random(); }
  function setInput(name, value, event) {
    if (window.Shiny && Shiny.setInputValue) Shiny.setInputValue(name, value, event ? { priority: 'event' } : undefined);
  }
  function copy(o) { return JSON.parse(JSON.stringify(o)); }

  /* --- форматирование значений (как vw_value_text в texts.R) --- */
  function doyText(d) {
    var dt = new Date(Date.UTC(2001, 0, 1) + (Math.round(d) - 1) * 864e5);
    return dt.getUTCDate() + ' ' + CFG.month_gen[dt.getUTCMonth()];
  }
  function valueText(id, v) {
    var s = CFG.sliders[id];
    if (v === null || v === undefined || isNaN(v)) return '—';
    if (id === 'spring_first_day') return doyText(v) + ' (день ' + Math.round(v) + ')';
    if (id === 'lag_days' && Number(v) === 0) return CFG.ui.lag_auto;
    var num = Number(v).toFixed(s.digits);
    if ([].concat(CFG.trim0).indexOf(id) >= 0) num = num.replace(/0+$/, '').replace(/\.$/, '.0');
    num = num.replace('-', '−');
    if ([].concat(CFG.no_unit).indexOf(id) >= 0) return num;
    return num + ' ' + s.unit;
  }

  function setVal(el, id, txt) {
    var u = CFG.sliders[id].unit, i = txt.lastIndexOf(' ' + u);
    if (id !== 'spring_first_day' && i > 0 && i + u.length + 1 === txt.length) {
      el.innerHTML = '';
      el.appendChild(document.createTextNode(txt.slice(0, i) + ' '));
      var s = document.createElement('span'); s.className = 'vw-unit'; s.textContent = u; el.appendChild(s);
    } else el.textContent = txt;
  }

  /* --- состояние --- */
  function eff(st, id) { return (id === 't_melt' && st.t_melt_same) ? st.t_thresh : st[id]; }
  function eqv(a, b) { return Math.abs(Number(a) - Number(b)) < EPS; }
  // действует ли параметр при базисе и фильтре состояния st (как vw_param_active в texts.R)
  function active(st, id) {
    var u = CFG.filter_use[id];
    if (!u) return true;
    return st.base === 'B0' && [].concat(u).indexOf(st.base_method) >= 0;
  }
  function changedKeys(a, b) {
    var out = [];
    if (!a || !b) return out;
    // параметр фильтра, не действующий ни в одном из двух состояний, на расчёт не влияет — не считается изменённым
    CFG.ids.forEach(function (id) { if ((active(a, id) || active(b, id)) && !eqv(eff(a, id), eff(b, id))) out.push(id); });
    if (a.base !== b.base) out.push('base');
    if ((a.base === 'B0' || b.base === 'B0') && a.base_method !== b.base_method) out.push('base_method');
    if (a.expand !== b.expand) out.push('expand');
    if (Number(a.event_level) !== Number(b.event_level)) out.push('event_level');
    if (!!a.order_rule !== !!b.order_rule) out.push('order_rule');
    return out;
  }
  function payload() {
    var p = {};
    CFG.ids.forEach(function (id) { p[id] = eff(S, id); });
    p.t_melt_same = !!S.t_melt_same; p.base = S.base; p.base_method = S.base_method; p.expand = S.expand; p.event_level = Number(S.event_level); p.order_rule = !!S.order_rule;
    return p;
  }
  function matchSet() {
    var hit = null;
    Object.keys(CFG.snow_sets).forEach(function (k) {
      var s = CFG.snow_sets[k];
      if (eqv(S.mf, s.mf) && eqv(S.t_thresh, s.t_thresh) && eqv(eff(S, 't_melt'), s.t_melt)) hit = hit || k;
    });
    return hit;
  }

  /* --- отрисовка состояния --- */
  function render() {
    var D = CFG.defaults, dirty = changedKeys(S, APPLIED);
    CFG.ids.forEach(function (id) {
      var row = qs('.vw-param[data-id="' + id + '"]'), sl = qs('#sl-' + id), v = eff(S, id);
      if (!row || !sl) return;
      if (document.activeElement !== sl || Number(sl.value) !== Number(v)) sl.value = v;
      setVal(qs('#val-' + id), id, valueText(id, v));
      // параметры фильтра: строка видна, если параметр действует при выбранном фильтре; при B2c — видна, но недоступна
      var isFilter = !!CFG.filter_use[id];
      if (isFilter) row.hidden = !active({ base: 'B0', base_method: S.base_method }, id);
      var dis = (id === 't_melt' && S.t_melt_same) || (id === 'lag_k' && Number(S.lag_days) > 0) || (isFilter && S.base === 'B2c');
      sl.disabled = dis; row.classList.toggle('is-disabled', dis);
      row.classList.toggle('is-dirty', dirty.indexOf(id) >= 0);
      var r1 = qs('.vw-reset1', row);
      var isDef = eqv(eff(S, id), eff(D, id)) && (id !== 't_melt' || !!S.t_melt_same === !!D.t_melt_same);
      if (r1) r1.hidden = isDef;
    });
    var cb = qs('#cb-t_melt_same'); if (cb) cb.checked = !!S.t_melt_same;
    var ms = matchSet();
    qsa('.vw-set-btn').forEach(function (b) { b.setAttribute('aria-pressed', b.dataset.set === ms ? 'true' : 'false'); });
    qs('#vw-own').hidden = !!ms;
    qsa('.vw-base-btn').forEach(function (b) { b.setAttribute('aria-checked', b.dataset.base === S.base ? 'true' : 'false'); });
    qs('#vw-filter-off').hidden = S.base !== 'B2c';
    qs('.vw-baserow .vw-reset1').hidden = S.base === D.base;
    var msel = qs('#sel-base_method'), mrow = qs('.vw-methodrow[data-id="base_method"]');
    if (msel.value !== S.base_method) msel.value = S.base_method;
    msel.disabled = S.base === 'B2c';
    mrow.classList.toggle('is-disabled', S.base === 'B2c');
    mrow.classList.toggle('is-dirty', dirty.indexOf('base_method') >= 0);
    qs('#code-base_method').textContent = S.base_method;
    qs('.vw-reset1', mrow).hidden = S.base_method === D.base_method;
    var esel = qs('#sel-expand'), erow = qs('.vw-methodrow[data-id="expand"]');
    if (esel.value !== S.expand) esel.value = S.expand;
    erow.classList.toggle('is-dirty', dirty.indexOf('expand') >= 0);
    qs('#code-expand').textContent = S.expand;
    qs('.vw-reset1', erow).hidden = S.expand === D.expand;
    var lsel = qs('#sel-event_level'), lrow = qs('.vw-methodrow[data-id="event_level"]');
    if (Number(lsel.value) !== Number(S.event_level)) lsel.value = String(S.event_level);
    lrow.classList.toggle('is-dirty', dirty.indexOf('event_level') >= 0);
    qs('#code-event_level').textContent = S.event_level;
    qs('.vw-reset1', lrow).hidden = Number(S.event_level) === Number(D.event_level);
    var or = qs('#cb-order_rule'); or.checked = !!S.order_rule;
    var orRow = or.closest('.vw-checkrow');
    orRow.classList.toggle('is-dirty', dirty.indexOf('order_rule') >= 0);
    qs('.vw-reset1', orRow).hidden = !!S.order_rule === !!D.order_rule;
    qs('.vw-baserow').classList.toggle('is-dirty', dirty.indexOf('base') >= 0);
    // кнопка и строка состояния
    var btn = qs('#vw-recalc'), st = qs('#vw-status'), txt = qs('#vw-status-text');
    var isDirty = dirty.length > 0 && !!APPLIED;
    btn.classList.toggle('is-dirty', isDirty && !busy);
    btn.disabled = busy || !isDirty;
    btn.textContent = busy ? CFG.msg.busy : CFG.msg.recalc;
    st.classList.toggle('is-dirty', isDirty);
    if (busy) txt.textContent = CFG.msg.busy;
    else if (isDirty) txt.textContent = CFG.msg.dirty.replace('%s', dirty.map(function (k) { return CFG.names[k]; }).join(', '));
    else txt.textContent = CFG.msg.clean;
    document.querySelector('.vw-app').classList.toggle('is-busy', busy);
    qsa('.vw-ann-dirty').forEach(function (p) { p.hidden = !isDirty; });
  }
  function isDirty() { return !!APPLIED && changedKeys(S, APPLIED).length > 0; }
  function setBusy(b) { busy = b; render(); }

  /* --- пересчёт --- */
  function recalc() {
    if (busy || !isDirty()) return;
    clearTimeout(autoTimer);
    qs('#vw-error').hidden = true;
    var p = payload(); p.nonce = nonce();
    setBusy(true);
    setInput('recalc', p, true);
  }
  function scheduleAuto() {
    clearTimeout(autoTimer);
    if (qs('#cb-auto').checked) autoTimer = setTimeout(recalc, 500);
  }
  function changed() { render(); scheduleAuto(); }

  /* --- подсказки --- */
  function showTip(el) {
    var tip = qs('#vw-tip'), text = el.getAttribute('data-tip');
    if (!text) return;
    tipOwner = el; tip.textContent = text; tip.hidden = false;
    var r = el.getBoundingClientRect(), tw = tip.offsetWidth, th = tip.offsetHeight;
    var x = Math.min(Math.max(8, r.right - tw), window.innerWidth - tw - 8);
    var y = r.bottom + 6; if (y + th > window.innerHeight - 8) y = r.top - th - 6;
    tip.style.left = x + 'px'; tip.style.top = y + 'px';
  }
  function hideTip() { qs('#vw-tip').hidden = true; tipOwner = null; }

  /* --- справка --- */
  function openHelp(id, opener) {
    var h = qs('#vw-help'); helpOpener = opener || document.activeElement;
    h.hidden = false; qs('#vw-help-btn').setAttribute('aria-expanded', 'true');
    qsa('.vw-help-param.is-target').forEach(function (e) { e.classList.remove('is-target'); });
    var target = id ? document.getElementById('help-' + id) : null;
    var body = qs('#vw-help-body');
    if (target) { body.scrollTop = target.offsetTop - body.offsetTop - 8; if (target.classList.contains('vw-help-param')) target.classList.add('is-target'); }
    else body.scrollTop = 0;
    h.focus({ preventScroll: true });
  }
  function closeHelp() {
    var h = qs('#vw-help'); if (h.hidden) return false;
    h.hidden = true; qs('#vw-help-btn').setAttribute('aria-expanded', 'false');
    if (helpOpener && helpOpener.focus) helpOpener.focus({ preventScroll: true });
    return true;
  }

  /* --- пометка: выбор, сохранение --- */
  function annSave() {
    var b = qs('.vw-choice[aria-pressed="true"]'), c = qs('#vw-comment');
    setInput('ann_save', { should_be: b ? b.dataset.should : '', comment: c ? c.value : '', nonce: nonce() }, true);
  }
  function clearSel() { setInput('clear_sel', nonce(), true); }

  function isField(el) {
    if (!el || !el.tagName) return false;
    var t = el.tagName.toLowerCase();
    if (t === 'textarea' || t === 'select') return true;
    if (t === 'input') return ['checkbox', 'radio'].indexOf(el.type) < 0;
    return !!el.isContentEditable;
  }

  function init() {
    CFG = JSON.parse(qs('#vw-config').textContent);
    S = copy(CFG.defaults);

    // ползунки
    qsa('.vw-slider').forEach(function (sl) {
      var id = sl.dataset.id;
      sl.addEventListener('input', function () {
        S[id] = parseFloat(sl.value);
        changed();
      });
      sl.addEventListener('pointerup', function () { setTimeout(function () { sl.blur(); }, 0); });
    });
    qs('#cb-t_melt_same').addEventListener('change', function (e) {
      S.t_melt_same = e.target.checked; if (!S.t_melt_same) S.t_melt = S.t_thresh; changed();
    });
    qs('#cb-order_rule').addEventListener('change', function (e) { S.order_rule = e.target.checked; changed(); });
    qsa('.vw-set-btn').forEach(function (b) {
      b.addEventListener('click', function () {
        var s = CFG.snow_sets[b.dataset.set];
        S.mf = s.mf; S.t_thresh = s.t_thresh; S.t_melt = s.t_melt; S.t_melt_same = !!s.t_melt_same; changed();
      });
    });
    qsa('.vw-base-btn').forEach(function (b) { b.addEventListener('click', function () { S.base = b.dataset.base; changed(); }); });
    qs('#sel-base_method').addEventListener('change', function (e) { S.base_method = e.target.value; changed(); });
    qs('#sel-expand').addEventListener('change', function (e) { S.expand = e.target.value; changed(); });
    qs('#sel-event_level').addEventListener('change', function (e) { S.event_level = Number(e.target.value); changed(); });
    qsa('.vw-reset1').forEach(function (b) {
      b.addEventListener('click', function () {
        var id = b.dataset.reset, D = CFG.defaults;
        S[id] = D[id]; if (id === 't_melt') S.t_melt_same = D.t_melt_same;
        hideTip(); changed();
      });
    });
    qs('#vw-reset').addEventListener('click', function () { S = copy(CFG.defaults); changed(); });
    qs('#vw-recalc').addEventListener('click', recalc);
    qs('#cb-auto').addEventListener('change', function () { scheduleAuto(); });
    qs('#cb-prev').addEventListener('change', function (e) { setInput('show_prev', e.target.checked); });

    // верхняя строка
    qsa('[data-nav]').forEach(function (b) {
      b.addEventListener('click', function () { setInput('nav', { what: b.dataset.nav, step: Number(b.dataset.step), nonce: nonce() }, true); });
    });
    qsa('.vw-mode .vw-seg-btn').forEach(function (b) {
      b.addEventListener('click', function () {
        qsa('.vw-mode .vw-seg-btn').forEach(function (x) { x.setAttribute('aria-checked', x === b ? 'true' : 'false'); });
        setInput('win_mode', b.dataset.mode);
      });
    });
    qs('#river').addEventListener('change', function () { setBusy(true); });
    qs('#vw-help-btn').addEventListener('click', function (e) { if (!closeHelp()) openHelp(null, e.currentTarget); });
    qs('#vw-help-close').addEventListener('click', closeHelp);
    qsa('.vw-help-toc a').forEach(function (a) {
      a.addEventListener('click', function (e) { e.preventDefault(); openHelp(a.getAttribute('href').replace('#help-', ''), helpOpener); });
    });

    // панели и вкладки
    qsa('.vw-toggle').forEach(function (b) {
      b.addEventListener('click', function () {
        var p = qs('#panel-' + b.dataset.panel), open = p.hidden;
        p.hidden = !open; b.setAttribute('aria-pressed', open ? 'true' : 'false');
        if (window.jQuery) { jQuery(p).trigger(open ? 'shown' : 'hidden'); jQuery(window).trigger('resize'); }
        if (open) setTimeout(function () { p.scrollIntoView({ block: 'nearest', behavior: 'smooth' }); }, 50);
      });
    });
    function selectTab(name) {
      qsa('.vw-tab').forEach(function (t) {
        var on = t.id === 'tabbtn-' + name; t.setAttribute('aria-selected', on ? 'true' : 'false');
        qs('#' + t.getAttribute('aria-controls')).hidden = !on;
      });
    }
    qs('#tabbtn-params').addEventListener('click', function () { selectTab('params'); });
    qs('#tabbtn-ann').addEventListener('click', function () { selectTab('ann'); });
    qs('#tabbtn-data').addEventListener('click', function () { selectTab('data'); });

    // вкладка «данные»: загрузка своих рядов
    var upMode = 'one';
    qsa('.vw-up-mode .vw-seg-btn').forEach(function (b) {
      b.addEventListener('click', function () {
        upMode = b.dataset.up;
        qsa('.vw-up-mode .vw-seg-btn').forEach(function (x) { x.setAttribute('aria-checked', x === b ? 'true' : 'false'); });
        qs('.vw-up-one').hidden = upMode !== 'one'; qs('.vw-up-two').hidden = upMode !== 'two';
      });
    });
    function upMsg(ok, text, warn) {
      var st = qs('#vw-up-status'), er = qs('#vw-up-err'), wl = qs('#vw-up-warn');
      st.hidden = !ok || !text; er.hidden = ok || !text; wl.innerHTML = ''; wl.hidden = true;
      if (ok) st.textContent = text || ''; else er.textContent = text || '';
      [].concat(warn || []).forEach(function (w) { var li = document.createElement('li'); li.textContent = w; wl.appendChild(li); wl.hidden = false; });
    }
    qs('#vw-up-go').addEventListener('click', function () {
      var ids = upMode === 'two' ? ['#up_q', '#up_meteo'] : ['#up_all'];
      var nf = ids.filter(function (id) { var f = qs(id); return f && f.files && f.files.length; }).length;
      var big = ids.map(function (id) { var f = qs(id); return f && f.files && f.files[0]; })
        .filter(function (f) { return f && f.size > CFG.up_max_mb * 1024 * 1024; })[0];
      if (big) { upMsg(false, CFG.msg.up_too_big.replace('%s', big.name).replace('%d', CFG.up_max_mb), []); return; }
      upMsg(true, CFG.msg.up_busy, []);
      setInput('up_go', { mode: upMode, name: qs('#vw-up-name').value, files: nf, nonce: nonce() }, true);
    });
    qs('#vw-up-sample').addEventListener('click', function () { setInput('up_sample', nonce(), true); });

    // вкладка «данные»: выгрузка
    function expPeriod() { var r = qs('input[name="vw-exp-period"]:checked'); return r ? r.value : 'year'; }
    function expSync() { qs('.vw-exp-dates').classList.toggle('is-off', expPeriod() !== 'custom'); }
    qsa('input[name="vw-exp-period"]').forEach(function (r) { r.addEventListener('change', expSync); });
    qsa('.vw-date').forEach(function (d) {
      d.addEventListener('change', function () { var c = qs('input[name="vw-exp-period"][value="custom"]'); c.checked = true; expSync(); });
    });
    expSync();
    qsa('.vw-exp-btn').forEach(function (b) {
      b.addEventListener('click', function () {
        var f = qs('input[name="vw-exp-fmt"]:checked');
        qs('#vw-exp-err').hidden = true; qs('#vw-exp-status').hidden = true;
        setInput('export', { what: b.dataset.what, period: expPeriod(), from: qs('#vw-exp-from').value, to: qs('#vw-exp-to').value,
                             fmt: f ? f.value : 'comma', nonce: nonce() }, true);
      });
    });

    // подсказки и «?»
    document.addEventListener('mouseover', function (e) { var el = e.target.closest && e.target.closest('[data-tip]'); if (el && el !== tipOwner) showTip(el); });
    document.addEventListener('mouseout', function (e) { var el = e.target.closest && e.target.closest('[data-tip]'); if (el && !el.contains(e.relatedTarget)) hideTip(); });
    document.addEventListener('focusin', function (e) { if (e.target.matches && e.target.matches('[data-tip]')) showTip(e.target); });
    document.addEventListener('focusout', function (e) { if (e.target === tipOwner) hideTip(); });

    // делегирование: «?», панель пометки, список пометок
    document.addEventListener('click', function (e) {
      var t = e.target.closest ? e.target : e.target.parentElement;
      var q = t.closest('.vw-q');
      if (q) { hideTip(); openHelp(q.dataset.help, q); return; }
      var ch = t.closest('.vw-choice');
      if (ch) {
        var on = ch.getAttribute('aria-pressed') !== 'true';
        qsa('.vw-choice').forEach(function (x) { x.setAttribute('aria-pressed', 'false'); });
        ch.setAttribute('aria-pressed', on ? 'true' : 'false');
        var er = qs('.vw-ann-err'); if (er) er.hidden = true;
        return;
      }
      if (t.closest('#vw-ann-save')) { annSave(); return; }
      if (t.closest('#vw-ann-cancel')) { clearSel(); return; }
      var go = t.closest('.vw-ann-go');
      if (go) { setInput('ann_go', { id: Number(go.dataset.id), nonce: nonce() }, true); return; }
      var del = t.closest('.vw-ann-del');
      if (del) {
        var li = del.closest('.vw-ann'); qs('.vw-ann-confirm', li).hidden = false; del.hidden = true;
        qs('.vw-ann-del-no', li).focus(); return;
      }
      var no = t.closest('.vw-ann-del-no');
      if (no) { var li2 = no.closest('.vw-ann'); qs('.vw-ann-confirm', li2).hidden = true; var d2 = qs('.vw-ann-del', li2); d2.hidden = false; d2.focus(); return; }
      var yes = t.closest('.vw-ann-del-yes');
      if (yes) { setInput('ann_del', { id: Number(yes.dataset.id), nonce: nonce() }, true); return; }
      var ap = t.closest('.vw-ann-apply');
      if (ap) { setInput('ann_apply', { id: Number(ap.dataset.id), nonce: nonce() }, true); return; }
    });

    // клавиши
    document.addEventListener('keydown', function (e) {
      var t = e.target, tag = (t.tagName || '').toLowerCase();
      if (t.id === 'vw-comment') {
        if (e.key === 'Enter') { e.preventDefault(); annSave(); }
        else if (e.key === 'Escape') { e.preventDefault(); clearSel(); }
        return;
      }
      if (e.key === 'Escape') {
        if (tipOwner) hideTip();
        if (!closeHelp()) clearSel();
        return;
      }
      if (e.altKey || e.ctrlKey || e.metaKey) return;
      var onRange = tag === 'input' && t.type === 'range';
      if (e.key.indexOf('Arrow') === 0) {
        if (isField(t) || onRange) return;
        if (t.closest && t.closest('.vw-help')) return;
        var map = { ArrowLeft: ['year', -1], ArrowRight: ['year', 1], ArrowUp: ['river', -1], ArrowDown: ['river', 1] }[e.key];
        if (!map) return;
        e.preventDefault();
        if (map[0] === 'river') setBusy(true);
        setInput('nav', { what: map[0], step: map[1], nonce: nonce() }, true);
        return;
      }
      if (e.key === 'Enter') {
        if (tag === 'button' || tag === 'a' || tag === 'select' || tag === 'textarea' || (tag === 'input' && t.type === 'text')) return;
        e.preventDefault(); recalc();
      }
    });
    window.addEventListener('resize', hideTip);

    // сообщения сервера
    Shiny.addCustomMessageHandler('vw-computed', function (m) {
      APPLIED = m.params; busy = false;
      qs('#vw-ms').textContent = m.cached ? CFG.ui.cached : CFG.ui.ms.replace('%d', m.ms);
      qs('#vw-error').hidden = true;
      // у ряда без расчленения grwat кнопка и панель сравнения не нужны
      var rb = qs('.vw-toggle[data-panel="ref"]'), rp = qs('#panel-ref'), nr = m.has_ref === false;
      if (rb) { rb.hidden = nr; if (nr) { rp.hidden = true; rb.setAttribute('aria-pressed', 'false'); } }
      render();
    });
    Shiny.addCustomMessageHandler('vw-error', function (m) {
      busy = false; var e = qs('#vw-error'); e.textContent = m.text; e.hidden = false; render();
    });
    Shiny.addCustomMessageHandler('vw-set-params', function (m) {
      var p = m.params; S = copy(CFG.defaults);
      Object.keys(p).forEach(function (k) { S[k] = p[k]; });
      selectTab('params'); changed();
    });
    Shiny.addCustomMessageHandler('vw-ann-error', function (m) {
      var e = qs('.vw-ann-err') || qs('#vw-ann-tab-err');
      if (!e) { e = document.createElement('p'); e.id = 'vw-ann-tab-err'; e.className = 'vw-error'; e.setAttribute('role', 'alert'); qs('#tab-ann').prepend(e); }
      e.textContent = m.text; e.hidden = false;
    });
    Shiny.addCustomMessageHandler('vw-ann-saved', function (m) { var e = qs('#vw-ann-tab-err'); if (e) e.hidden = true; });
    // скачивание: текст CSV -> Blob -> <a download>; для Excel — метка UTF-8 (BOM)
    Shiny.addCustomMessageHandler('vw-download', function (m) {
      var blob = new Blob([(m.bom ? '\ufeff' : '') + m.text], { type: 'text/csv;charset=utf-8' });
      var a = document.createElement('a'), url = URL.createObjectURL(blob);
      a.href = url; a.download = m.name; a.style.display = 'none'; document.body.appendChild(a); a.click();
      setTimeout(function () { URL.revokeObjectURL(url); a.remove(); }, 1000);
      var st = qs('#vw-exp-status'); if (st && m.note) { st.textContent = m.note; st.hidden = false; }
    });
    Shiny.addCustomMessageHandler('vw-export-error', function (m) { var e = qs('#vw-exp-err'); e.textContent = m.text; e.hidden = false; });
    Shiny.addCustomMessageHandler('vw-window', function (m) {
      qs('#vw-exp-year').textContent = m.text;
      ['#vw-exp-from', '#vw-exp-to'].forEach(function (id, i) {
        var d = qs(id); d.min = m.min; d.max = m.max;
        if (!d.value || d.value < m.min || d.value > m.max) d.value = i ? m.max : m.min;
      });
    });
    Shiny.addCustomMessageHandler('vw-up-result', function (m) {
      upMsg(!!m.ok, m.text, m.warn);
    });

    if (window.jQuery) {
      jQuery(document).on('shiny:connected', function () {
        setInput('win_mode', 'cal'); setInput('show_prev', true);
      });
      jQuery(document).on('shiny:idle', function () { if (busy && APPLIED) { busy = false; render(); } });
      jQuery(document).on('shiny:value', function (ev) { if (ev.name === 'sel_panel') setTimeout(render, 0); });
    }
    render();
  }
  if (document.readyState === 'loading') document.addEventListener('DOMContentLoaded', init); else init();
})();
