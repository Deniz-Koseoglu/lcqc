// LCQC peak editor (inst/shiny-app/utils/peak_editor.R): the browser's side. No words of its own: every text it shows
// (the right-click menu, the join hint, the Apply label) comes from the server.
// Ported and adapted from the simdisR peak editor (inst/app/www/peak_editor.js), copied, not shared.
//
// Every gesture becomes ONE Shiny input, <module>-ev = {type, ..., seq, gen, nonce} (event priority; see peak_editor.R for the
// list): move {handle, x, px, join}, select {x | handle | peak}, cmd {name, side, x}, mode {name}, split {x, px},
// add {x, xmin, xmax}, draw {x0, x1, px}, undo, redo, reset, refresh, apply {reason}, cancel, redetect, snap {on}, auto {on},
// nudge {dir, steps}, dlg {choice}. 'gen' is the generation of the view the gesture was made on (from the last update applied; a
// drag carries the one it started on): the server does not apply a move, a command or a selection by number made on an older view.
// The server answers with the message 'lcqc-pe-update' (traces, shapes, the peaks and where each handle may go, the state of the
// buttons), applied in place (Plotly.restyle / relayout): the plot is not drawn again, so the zoom stays.
//
// The handles (shapes 'pe:start:<g>', 'pe:end:<g>', 'pe:drop:<p>') are dragged HERE, sideways only, not by plotly (its shapes
// are not editable): a press within 6 px of a handle is taken before plotly sees it (capture phase); the handle is dimmed and a bar
// follows the mouse, held where the server's bounds allow it, and a dashed line shows the new baseline from the fixed end of the
// group to the trace. The bar and every dashed line (drag, split preview, draw) are drawn in an SVG overlay of our own over the plot
// area, not by plotly: no restyle or relayout per mouse move on a figure of 90 000 points. An end dragged onto the next group's start
// (a start onto the previous group's end) shows the join hint and joins the groups on release. One 'move' is sent on release; the
// server clamps, snaps, commits or refuses, and answers. Escape gives a drag (or a drawn line) up.
// A toolbar command waits for its answer before its buttons work again (a double click is one command); arrow keys pressed while a
// nudge is on its way are added up into the next one; a held Del does not repeat, a held Ctrl+Z / Ctrl+Y waits for each answer.
// The keys act only while the editor's modal is open and visible, and never while typing in a field.
(function() {
  'use strict';
  if (window.lcqcPE) return;
  var PE = window.lcqcPE = { eds: {} };
  // the editor's traces, in the order R builds them (.pe_traces)
  var T = { signal: 0, baselines: 1, skims: 2, fill: 3, fill_sel: 4, edited: 5, auto: 6, labels: 7, tops: 8, gesture: 9 };
  var HANDLE_PX = 6, CLICK_PX = 3, LABEL_PX = 26;

  function arr(v) { return (v === null || v === undefined) ? [] : [].concat(v); }
  function ed(id) {
    return PE.eds[id] || (PE.eds[id] = { mode: 'select', snap: true, auto: false, ro: false, sel: null, active: null, seq: 0, gen: 0,
                                         view: {}, words: {}, col: {}, ui: {}, full: [], prio: [] });
  }
  function send(e, ev) {
    if (!e.ev || !window.Shiny || !Shiny.setInputValue) return;
    ev.nonce = Math.random(); ev.seq = e.seq;
    if (ev.gen === undefined) ev.gen = e.gen;
    Shiny.setInputValue(e.ev, ev, { priority: 'event' });
  }
  // a wait for the server's answer (a command, a key held): over at the next update, or after 'ms' at the latest
  function wait(e, k, ms, then) {
    e[k] = true; clearTimeout(e[k + 'T']);
    e[k + 'T'] = setTimeout(function() { e[k] = false; if (then) then(); }, ms);
  }
  function unwait(e, k) { e[k] = false; clearTimeout(e[k + 'T']); }
  function shapeInfo(s) {                       // 'pe:<kind>:<num>' -> {kind, num}
    if (!s || typeof s.name !== 'string' || s.name.indexOf('pe:') !== 0) return null;
    var p = s.name.split(':');
    return { kind: p[1], num: p[2], handle: p[1] + ':' + p[2] };
  }
  // run a Plotly call without taking its own relayout events for the user's
  function quiet(e, fn) {
    e.busy = (e.busy || 0) + 1;
    var done = function() { e.busy = Math.max(0, e.busy - 1); };
    try { var p = fn(); if (p && p.then) p.then(done, done); else done(); } catch (err) { done(); }
  }
  function cardOf(id) { return document.querySelector('.pe-card[data-pe="' + id + '"]'); }
  function visible(el) { return !!(el && document.body.contains(el) && el.getClientRects().length); }
  function ready(gd) { var fl = gd && gd._fullLayout; return !!(fl && fl._size && fl.xaxis && fl.yaxis); }
  function plotPx(gd, ev) {
    var fl = gd._fullLayout, bb = gd.getBoundingClientRect();
    return { x: ev.clientX - bb.left - fl._size.l, y: ev.clientY - bb.top - fl._size.t };
  }
  function inPlot(gd, p) { var sz = gd._fullLayout._size; return p.x >= 0 && p.y >= 0 && p.x <= sz.w && p.y <= sz.h; }
  // the time of one pixel along x
  function pxTime(gd) { var fl = gd._fullLayout, r = fl.xaxis.range; return Math.abs(r[1] - r[0]) / Math.max(1, fl._size.w); }
  function interp(xs, ys, t) {
    var n = xs.length;
    if (n < 1 || !isFinite(t)) return NaN;
    if (n === 1 || t <= xs[0]) return +ys[0];
    if (t >= xs[n - 1]) return +ys[n - 1];
    var lo = 0, hi = n - 1;
    while (hi - lo > 1) { var mid = (lo + hi) >> 1; if (xs[mid] <= t) lo = mid; else hi = mid; }
    var a = xs[lo], b = xs[hi];
    return b > a ? +ys[lo] + (ys[hi] - ys[lo]) * (t - a) / (b - a) : +ys[lo];
  }
  function nearestX(xs, t) {                    // the data point nearest to t
    var n = xs.length; if (!n) return t;
    var lo = 0, hi = n;
    while (lo < hi) { var mid = (lo + hi) >> 1; if (xs[mid] < t) lo = mid + 1; else hi = mid; }
    if (lo >= n) return xs[n - 1];
    if (lo > 0 && Math.abs(xs[lo - 1] - t) <= Math.abs(xs[lo] - t)) return xs[lo - 1];
    return xs[lo];
  }
  function sigData(e) { var d = e.gd.data[T.signal] || {}; return { x: arr(d.x), y: arr(d.y) }; }
  function sigAt(e, t) { var s = sigData(e); return interp(s.x, s.y, t); }
  // the peak whose range holds t (at a shared limit the one with the nearer top); strict: inside, not on a limit
  function peakAt(e, t, strict) {
    var v = e.view || {}, s = arr(v.s), en = arr(v.e), ap = arr(v.apex), best = -1, bd = Infinity;
    for (var i = 0; i < s.length; i++) {
      var ok = strict ? (t > s[i] && t < en[i]) : (t >= s[i] && t <= en[i]);
      if (ok && Math.abs(ap[i] - t) < bd) { bd = Math.abs(ap[i] - t); best = i; }
    }
    return best;                                // index into the arrays (peak number - 1), or -1
  }

  // ---- the toolbar follows the state ----
  // (while the editor's own dialog is shown only its buttons, the toggles and the footer's Cancel work: the others are greyed; a
  // command's buttons also wait for its answer)
  function syncBar(id) {
    var e = ed(id), ui = e.ui || {}, can = ui.can || {}, dlg = !!e.dialog;
    document.querySelectorAll('[data-pe="' + id + '"][data-pe-act="mode"]').forEach(function(b) {
      var on = b.getAttribute('data-pe-val') === e.mode;
      b.classList.toggle('active', on); b.setAttribute('aria-pressed', on ? 'true' : 'false');
      b.disabled = dlg;
    });
    [['snap', e.snap], ['auto', e.auto]].forEach(function(z) {
      document.querySelectorAll('[data-pe="' + id + '"][data-pe-act="' + z[0] + '"]').forEach(function(b) {
        b.classList.toggle('active', !!z[1]); b.setAttribute('aria-pressed', z[1] ? 'true' : 'false');
      });
    });
    document.querySelectorAll('[data-pe="' + id + '"][data-pe-act="cmd"]').forEach(function(b) {
      var k = b.getAttribute('data-pe-val');
      b.disabled = dlg || !!e.cmdWait || ((k in can) && !can[k]);
    });
    ['undo', 'redo', 'reset'].forEach(function(k) {
      document.querySelectorAll('[data-pe="' + id + '"][data-pe-act="' + k + '"]').forEach(function(b) { b.disabled = dlg || ((k in can) && !can[k]); });
    });
    document.querySelectorAll('[data-pe="' + id + '"][data-pe-act="apply"]').forEach(function(b) {
      if (ui.apply !== undefined) b.textContent = ui.apply;
      b.disabled = dlg || !ui.apply_on;
    });
    var card = cardOf(id);
    if (card) card.setAttribute('data-pe-mode', e.mode);
  }
  function setMode(id, m, tell) {
    var e = ed(id);
    if (e.ro && m !== 'select') return;
    e.mode = m; syncBar(id); clearGesture(e);
    if (e.gd && e.gd._fullLayout) quiet(e, function() { return Plotly.restyle(e.gd, { visible: m === 'add' }, [T.tops]); });
    if (tell) send(e, { type: 'mode', name: m });
  }

  // ---- labels: as many as there is room for at this zoom (priority 0 always) ----
  function relabel(e) {
    var gd = e.gd, fl = gd && gd._fullLayout;
    if (!fl || !fl._size || !fl.xaxis) return;
    var d = gd.data[T.labels] || {}, x = arr(d.x), full = arr(e.full), prio = arr(e.prio);
    var r = fl.xaxis.range, lo = Math.min(r[0], r[1]), hi = Math.max(r[0], r[1]);
    var cand = [];
    for (var i = 0; i < x.length; i++) if (x[i] !== null && x[i] >= lo && x[i] <= hi) cand.push({ i: i, p: prio[i] || 0, px: fl.xaxis.l2p(x[i]) });
    cand.sort(function(a, b) { return a.p - b.p || a.px - b.px; });
    var kept = [], show = {};
    cand.forEach(function(c) {
      var near = kept.some(function(q) { return Math.abs(q - c.px) < LABEL_PX * 0.9; });
      if (c.p === 0 || !near) { kept.push(c.px); show[c.i] = true; }
    });
    // (a hidden label is a space, not '': plotly drops the text of an empty label for good)
    var texts = full.map(function(t, i) { return show[i] ? t : ' '; });
    var key = JSON.stringify(texts);
    if (key === e.labKey) return;
    e.labKey = key;
    quiet(e, function() { return Plotly.restyle(gd, { text: [texts] }, [T.labels]); });
  }

  // ---- the server's answer ----
  function keepState(e, m) {
    if (m.view !== undefined) e.view = m.view || {};
    if (m.ui !== undefined) e.ui = m.ui || {};
    if (m.words !== undefined) e.words = m.words || {};
    if (m.col !== undefined) e.col = m.col || {};
    if (typeof m.snap === 'boolean') e.snap = m.snap;
    if (typeof m.auto === 'boolean') e.auto = m.auto;
    if (typeof m.ro === 'boolean') e.ro = m.ro;
    if (m.mode) e.mode = m.mode;
    if (m.gen !== undefined && m.gen !== null) e.gen = +m.gen;
    e.sel = (m.sel === undefined || m.sel === null) ? null : +m.sel;
    e.active = m.active || null;
    e.dialog = !!m.dialog;
  }
  function apply(e, m) {
    var gd = e.gd;
    if (!gd || !gd._fullLayout || !window.Plotly) { e.pending = m; return; }
    e.seq = m.seq;
    keepState(e, m);
    // (the answer: the bar and the lines of a gesture go, the buttons work again, the arrow keys pressed meanwhile are sent)
    clearOverlay(e);
    unwait(e, 'cmdWait'); unwait(e, 'keyWait');
    if (e.nudgeWait) { unwait(e, 'nudgeWait'); flushNudge(e); }
    var t = m.traces || {};
    var idx = [], xs = [], ys = [];
    ['baselines', 'skims', 'fill', 'fill_sel', 'edited', 'auto', 'labels', 'tops'].forEach(function(k) {
      if (!t[k]) return;
      idx.push(T[k]); xs.push(arr(t[k].x)); ys.push(arr(t[k].y));
    });
    var lb = t.labels || {};
    e.full = arr(lb.text); e.prio = arr(lb.prio); e.labKey = null;
    quiet(e, function() {
      return Plotly.restyle(gd, { x: xs, y: ys }, idx).then(function() {
        return Plotly.restyle(gd, { text: [arr(lb.text)], customdata: [arr(lb.customdata)] }, [T.labels]);
      }).then(function() {
        return Plotly.restyle(gd, { visible: [e.auto, e.mode === 'add'] }, [T.auto, T.tops]);
      }).then(function() {
        return Plotly.relayout(gd, { shapes: arr(m.shapes) });
      }).then(function() { relabel(e); });
    });
    syncBar(gd.id);
  }
  function onUpdate(m) {
    var e = ed(m.plot);
    // (while a handle is dragged the shapes are not replaced under it: the answer waits)
    if (!e.gd || !document.body.contains(e.gd) || e.drag) { e.pending = m; return; }
    apply(e, m);
  }

  // ---- handles ----
  function handleAt(e, ev) {
    var gd = e.gd; if (!ready(gd) || e.ro) return null;
    var fl = gd._fullLayout, m = plotPx(gd, ev);
    if (m.x < -HANDLE_PX || m.y < -HANDLE_PX || m.x > fl._size.w + HANDLE_PX || m.y > fl._size.h + HANDLE_PX) return null;
    var sh = gd.layout.shapes || [], best = null, bd = HANDLE_PX + 0.01;
    for (var i = 0; i < sh.length; i++) {
      var info = shapeInfo(sh[i]); if (!info) continue;
      var hx = m.x - fl.xaxis.l2p(+sh[i].x0), ya = fl.yaxis.l2p(+sh[i].y0), yb = fl.yaxis.l2p(+sh[i].y1);
      if (Math.abs(hx) > HANDLE_PX || m.y < Math.min(ya, yb) - HANDLE_PX || m.y > Math.max(ya, yb) + HANDLE_PX) continue;
      // (two handles at one place, a group's end and the next group's start: the active one, else the nearer)
      var d = Math.abs(hx) - (info.handle === e.active ? 2 : 0);
      if (d < bd) { bd = d; best = { i: i, info: info }; }
    }
    return best;
  }
  function cursorAt(e, ev) {
    if (e.drag || e.dragDraw) return;
    var gd = e.gd, dc = gd && gd.querySelector('.nsewdrag');
    if (!dc) return;
    var c = null;
    if (e.mode === 'select' && handleAt(e, ev)) c = 'ew-resize';
    else if (e.mode !== 'select') c = 'crosshair';
    if (c !== (e.cursor || null)) {
      e.cursor = c;
      if (c) dc.style.setProperty('cursor', c, 'important'); else dc.style.removeProperty('cursor');
    }
    // (the split preview once per animation frame, with the last position)
    if (e.mode === 'split') {
      e.spAt = { clientX: ev.clientX, clientY: ev.clientY };
      if (!e.spRaf) e.spRaf = requestAnimationFrame(function() {
        e.spRaf = 0;
        if (e.mode === 'split' && e.spAt && !e.drag && !e.dragDraw) splitPreview(e, e.spAt);
      });
    }
  }

  // ---- the overlay: the dragged bar and the dashed lines of a gesture, in an SVG over the plot area (not plotly) ----
  var SVG = 'http://www.w3.org/2000/svg';
  function overlay(e) {
    var gd = e.gd; if (!ready(gd)) return null;
    var card = cardOf(gd.id), host = (card && card.querySelector('.pe-fig')) || gd.parentNode;
    if (!host) return null;
    var o = e.ov;
    if (!o || !host.contains(o.svg)) {
      var svg = document.createElementNS(SVG, 'svg'), line = document.createElementNS(SVG, 'path'), bar = document.createElementNS(SVG, 'line');
      svg.setAttribute('class', 'pe-overlay');
      line.setAttribute('fill', 'none'); line.setAttribute('stroke-width', '2'); line.setAttribute('stroke-dasharray', '6,4');
      bar.setAttribute('stroke-width', '4'); bar.setAttribute('stroke-linecap', 'round');
      line.style.display = 'none'; bar.style.display = 'none';
      svg.appendChild(line); svg.appendChild(bar); host.appendChild(svg);
      o = e.ov = { svg: svg, line: line, bar: bar, lineOn: false, barOn: false };
    }
    // (placed on the plot area each time: the window or the modal may have been resized)
    var sz = gd._fullLayout._size, gb = gd.getBoundingClientRect(), hb = host.getBoundingClientRect(), s = o.svg.style;
    s.left = (gb.left - hb.left + host.scrollLeft + sz.l) + 'px'; s.top = (gb.top - hb.top + host.scrollTop + sz.t) + 'px';
    s.width = Math.max(0, sz.w) + 'px'; s.height = Math.max(0, sz.h) + 'px';
    return o;
  }
  function ok(v) { return v !== null && v !== undefined && isFinite(v); }
  // the dashed line through the points (x, y) (data units)
  function gesture(e, x, y, color) {
    var o = overlay(e); if (!o) return;
    var fl = e.gd._fullLayout, pts = [];
    for (var i = 0; i < x.length; i++) if (ok(x[i]) && ok(y[i])) pts.push(fl.xaxis.l2p(+x[i]).toFixed(1) + ',' + fl.yaxis.l2p(+y[i]).toFixed(1));
    if (pts.length < 2) { clearGesture(e); return; }
    o.line.setAttribute('d', 'M' + pts.join('L'));
    o.line.setAttribute('stroke', color || (e.col.active || '#d35400'));
    if (!o.lineOn) { o.line.style.display = ''; o.lineOn = true; }
  }
  function clearGesture(e) { var o = e.ov; if (o && o.lineOn) { o.line.style.display = 'none'; o.lineOn = false; } }
  // the dragged bar: upright at time t, from y0 to y1 (data units)
  function dragBar(e, t, y0, y1, color) {
    var o = overlay(e); if (!o) return;
    var fl = e.gd._fullLayout, px = fl.xaxis.l2p(t).toFixed(1);
    o.bar.setAttribute('x1', px); o.bar.setAttribute('x2', px);
    o.bar.setAttribute('y1', fl.yaxis.l2p(y0).toFixed(1)); o.bar.setAttribute('y2', fl.yaxis.l2p(y1).toFixed(1));
    o.bar.setAttribute('stroke', color);
    if (!o.barOn) { o.bar.style.display = ''; o.barOn = true; }
  }
  function clearOverlay(e) {
    clearGesture(e);
    var o = e.ov; if (o && o.barOn) { o.bar.style.display = 'none'; o.barOn = false; }
  }
  // Split mode: a dashed upright line follows the pointer inside a peak (grey where that side of the peak has no room)
  function splitPreview(e, ev) {
    var gd = e.gd; if (!ready(gd)) return;
    var p = plotPx(gd, ev); if (!inPlot(gd, p)) { clearGesture(e); return; }
    var t = gd._fullLayout.xaxis.p2l(p.x), i = peakAt(e, t, true);
    if (i < 0) { clearGesture(e); return; }
    var s = sigData(e); t = nearestX(s.x, t);
    var sp = arr((e.view.split || [])[i]), ap = arr(e.view.apex)[i];
    var lo = t < ap ? sp[0] : sp[2], hi = t < ap ? sp[1] : sp[3];
    var ok = (lo !== null && hi !== null && lo !== undefined && t >= lo - 1e-12 && t <= hi + 1e-12);
    var yr = gd._fullLayout.yaxis.range, y = sigAt(e, t);
    gesture(e, [t, t], [y - 0.06 * Math.abs(yr[1] - yr[0]), y], ok ? (e.col.active || '#d35400') : '#9aa0a6');
  }
  // A press on a handle (select mode), taken before plotly: a drag moves it; a click selects its peak and makes it active
  function handleDown(e, ev) {
    if (ev.button !== 0 || e.mode !== 'select' || e.dialog) return false;
    var hit = handleAt(e, ev); if (!hit) return false;
    ev.preventDefault(); ev.stopPropagation();
    focusCard(e);
    var gd = e.gd, s = (gd.layout.shapes || [])[hit.i];
    // (gen: the view the drag is made on; the handle's own y0 and opacity, the shape itself is never moved, only dimmed)
    var d = { hit: hit, cx: ev.clientX, cy: ev.clientY, moved: false, raf: 0, last: null, x: +s.x0, xRaw: +s.x0, join: false,
              gen: e.gen, y0: +s.y0, opacity: s.opacity, dimmed: false };
    e.drag = d;
    var undim = function() {
      if (!d.dimmed) return;
      d.dimmed = false;
      var u = {}; u['shapes[' + hit.i + '].opacity'] = (d.opacity === undefined || d.opacity === null) ? 1 : d.opacity;
      quiet(e, function() { return Plotly.relayout(gd, u); });
    };
    var move = function(mv) {
      mv.preventDefault();
      if (!d.moved && Math.abs(mv.clientX - d.cx) <= CLICK_PX && Math.abs(mv.clientY - d.cy) <= CLICK_PX) return;
      if (!d.moved) {
        d.moved = true; d.dimmed = true;
        var u = {}; u['shapes[' + hit.i + '].opacity'] = 0.3;
        quiet(e, function() { return Plotly.relayout(gd, u); });
      }
      d.last = plotPx(gd, mv);
      if (!d.raf) d.raf = requestAnimationFrame(function() { d.raf = 0; dragStep(e, d); });
    };
    var off = function() {
      document.removeEventListener('mousemove', move, true);
      document.removeEventListener('mouseup', up, true);
      window.removeEventListener('keydown', esc, true);
      if (d.raf) { cancelAnimationFrame(d.raf); d.raf = 0; }
      showHint(e, null);
      e.drag = null;
    };
    var esc = function(kv) {
      if (kv.key !== 'Escape') return;
      kv.preventDefault(); kv.stopPropagation(); if (kv.stopImmediatePropagation) kv.stopImmediatePropagation();
      off();
      clearOverlay(e);
      if (e.pending) { var p = e.pending; e.pending = null; apply(e, p); }   // (its shapes replace the dimmed one)
      else undim();
    };
    var up = function() {
      if (d.raf) { cancelAnimationFrame(d.raf); d.raf = 0; dragStep(e, d); }
      off();
      if (d.moved) {
        // An answer that came during the drag: for the same view it is older than the one this move brings (dropped, so that the
        // handle does not jump back first); for a newer view (the peaks changed) it is applied, and the move, sent with the view it
        // was made on, is refused by the server with a notice
        var p = e.pending; e.pending = null;
        if (p && p.gen !== undefined && p.gen !== null && +p.gen !== d.gen) apply(e, p);
        send(e, { type: 'move', handle: hit.info.handle, x: d.xRaw, px: pxTime(gd), join: d.join, gen: d.gen });
        return;
      }
      if (e.pending) { var p2 = e.pending; e.pending = null; apply(e, p2); }
      send(e, { type: 'select', handle: hit.info.handle, gen: d.gen });
    };
    document.addEventListener('mousemove', move, true);
    document.addEventListener('mouseup', up, true);
    window.addEventListener('keydown', esc, true);
    return true;
  }
  // the pointer at plot pixels: the bar held within the bounds (an end may go on to the next group's start: a join), on a data point
  function dragStep(e, d) {
    var gd = e.gd, fl = gd._fullLayout, p = d.last, info = d.hit.info;
    if (!p || !ready(gd)) return;
    var t = fl.xaxis.p2l(p.x), s = sigData(e);
    d.xRaw = t;
    var b = (e.view.bounds || {})[info.handle] || {}, lo = b.lo, hi = b.hi;
    d.join = false;
    if (info.kind === 'end' && typeof b.nx === 'number' && t >= b.nx) { d.join = true; t = b.nx; }
    else if (info.kind === 'start' && typeof b.pv === 'number' && t <= b.pv) { d.join = true; t = b.pv; }
    else {
      if (typeof lo === 'number' && t < lo) t = lo;
      if (typeof hi === 'number' && t > hi) t = hi;
      t = nearestX(s.x, t);
    }
    d.x = t;
    var yr = fl.yaxis.range, h = 0.08 * Math.abs(yr[1] - yr[0]), y = sigAt(e, t);
    var col = d.join ? (e.col.join || '#16a085') : (e.col.active || '#d35400');
    if (info.kind === 'drop') dragBar(e, t, d.y0, Math.max(y, d.y0 + h), col);
    else dragBar(e, t, y - h / 2, y + h / 2, col);
    // the new baseline (dashed): from the fixed end of the group to the trace under the pointer
    if (info.kind === 'start' || info.kind === 'end') {
      var g = +info.num - 1, gs = arr(e.view.gs), ge = arr(e.view.ge);
      var other = info.kind === 'start' ? ge[g] : gs[g];
      if (typeof other === 'number') gesture(e, [other, t], [sigAt(e, other), y], col);
    }
    showHint(e, d.join ? (info.kind === 'end' ? e.words.join : e.words.join_prev) : null, p);
  }
  function showHint(e, text, p) {
    var card = e.gd ? cardOf(e.gd.id) : null; if (!card) return;
    var el = card.querySelector('.pe-float-hint');
    if (!text) { if (el && el.style.display !== 'none') el.style.display = 'none'; return; }
    if (!el) { el = document.createElement('div'); el.className = 'pe-float-hint'; card.querySelector('.pe-fig').appendChild(el); }
    var fl = e.gd._fullLayout;
    el.textContent = text; el.style.display = 'block';
    el.style.left = (p.x + fl._size.l + 12) + 'px'; el.style.top = (p.y + fl._size.t - 28) + 'px';
  }

  // ---- Draw mode: a baseline drawn from the start to the end of a peak (its ends follow the trace) ----
  function drawDown(e, ev) {
    if (ev.button !== 0 || e.mode !== 'draw' || e.ro || e.dialog) return false;
    var gd = e.gd; if (!ready(gd)) return false;
    var p0 = plotPx(gd, ev); if (!inPlot(gd, p0)) return false;
    ev.preventDefault(); ev.stopPropagation();
    focusCard(e);
    var fl = gd._fullLayout, s = sigData(e), tol = HANDLE_PX * pxTime(gd);
    // (an end within 6 px of a group's outer limit sticks to it: the new peak will share that limit)
    var stick = function(t, ends) {
      var best = null, bd = tol;
      arr(ends).forEach(function(v) { if (Math.abs(v - t) <= bd) { bd = Math.abs(v - t); best = v; } });
      return best;
    };
    var d = { x0: nearestX(s.x, fl.xaxis.p2l(p0.x)), x1: null, cx: ev.clientX, moved: false };
    e.dragDraw = d;
    var move = function(mv) {
      mv.preventDefault();
      if (!d.moved && Math.abs(mv.clientX - d.cx) <= CLICK_PX) return;
      d.moved = true;
      var t = nearestX(s.x, fl.xaxis.p2l(plotPx(gd, mv).x));
      var a = Math.min(d.x0, t), b = Math.max(d.x0, t);
      var sa = stick(a, e.view.ge), sb = stick(b, e.view.gs);
      if (sa !== null) a = sa; if (sb !== null) b = sb;
      d.a = a; d.b = b;
      gesture(e, [a, b], [sigAt(e, a), sigAt(e, b)], (sa !== null || sb !== null) ? (e.col.join || '#16a085') : null);
    };
    var off = function() {
      document.removeEventListener('mousemove', move, true);
      document.removeEventListener('mouseup', up, true);
      window.removeEventListener('keydown', esc, true);
      e.dragDraw = null;
      clearGesture(e);
    };
    // (Escape gives the line up: nothing is sent; the mode stays Draw)
    var esc = function(kv) {
      if (kv.key !== 'Escape') return;
      kv.preventDefault(); kv.stopPropagation(); if (kv.stopImmediatePropagation) kv.stopImmediatePropagation();
      off();
    };
    var up = function(uv) {
      off();
      if (!d.moved || !ok(d.a) || !ok(d.b)) return;
      send(e, { type: 'draw', x0: d.a, x1: d.b, px: pxTime(gd) });
    };
    document.addEventListener('mousemove', move, true);
    document.addEventListener('mouseup', up, true);
    window.addEventListener('keydown', esc, true);
    return true;
  }

  // ---- clicks (select, split, add) ----
  function labelAt(e, ev) {
    var gd = e.gd, fl = gd._fullLayout; if (!ready(gd)) return null;
    var m = plotPx(gd, ev), d = gd.data[T.labels] || {}, x = arr(d.x), y = arr(d.y), id = arr(d.customdata), best = null, bd = Infinity;
    for (var i = 0; i < x.length; i++) {
      if (x[i] === null || y[i] === null) continue;
      var dx = m.x - fl.xaxis.d2p(x[i]), dy = m.y - fl.yaxis.d2p(y[i]);
      if (!(Math.abs(dx) <= 10 && dy >= -28 && dy <= 10)) continue;
      var dd = dx * dx + dy * dy;
      if (dd < bd) { bd = dd; best = id[i]; }
    }
    return best;
  }
  function onDown(e, ev) {
    closeMenu();
    if (handleDown(e, ev)) return;
    if (drawDown(e, ev)) return;
    e.down = { x: ev.clientX, y: ev.clientY, button: ev.button };
    focusCard(e);
  }
  function onUp(e, ev) {
    var dn = e.down; e.down = null;
    if (!dn || dn.button !== 0 || Math.abs(ev.clientX - dn.x) > CLICK_PX || Math.abs(ev.clientY - dn.y) > CLICK_PX) return;
    var gd = e.gd; if (!ready(gd) || e.dialog) return;
    var p = plotPx(gd, ev); if (!inPlot(gd, p)) return;
    var fl = gd._fullLayout, t = fl.xaxis.p2l(p.x), r = fl.xaxis.range;
    if (e.mode === 'split') { send(e, { type: 'split', x: t, px: pxTime(gd) }); return; }
    if (e.mode === 'add') { send(e, { type: 'add', x: t, xmin: Math.min(r[0], r[1]), xmax: Math.max(r[0], r[1]) }); return; }
    if (e.mode !== 'select') return;
    var lab = labelAt(e, ev);
    if (lab !== null && lab !== undefined) { send(e, { type: 'select', peak: lab }); return; }
    send(e, { type: 'select', x: t });
  }

  // ---- the right-click menu ----
  var MENU = null;
  function closeMenu() { if (MENU && MENU.parentNode) MENU.parentNode.removeChild(MENU); MENU = null; }
  function onContext(e, ev) {
    var gd = e.gd; if (!ready(gd) || e.ro || e.dialog) return;
    var p = plotPx(gd, ev); if (!inPlot(gd, p)) return;
    ev.preventDefault(); ev.stopPropagation();
    closeMenu();
    var fl = gd._fullLayout, t = fl.xaxis.p2l(p.x), r = fl.xaxis.range, v = e.view || {}, w = e.words.menu || {};
    var i = peakAt(e, t, false), items = [];
    var base = { x: t, xmin: Math.min(r[0], r[1]), xmax: Math.max(r[0], r[1]) };
    if (i < 0) items.push([w.add, { type: 'cmd', name: 'add' }, true]);
    else {
      var first = arr(v.first)[i], last = arr(v.last)[i], n = arr(v.p).length, g = arr(v.g);
      var sp = arr((v.split || [])[i]), ap = arr(v.apex)[i], si = arr(v.s)[i], ei = arr(v.e)[i];
      var lo = t < ap ? sp[0] : sp[2], hi = t < ap ? sp[1] : sp[3];
      var splitOk = t > si && t < ei && lo !== null && lo !== undefined;
      items.push([w.delete, { type: 'cmd', name: 'delete' }, n > 1]);
      items.push([w.merge_left, { type: 'cmd', name: 'merge', side: 'left' }, !first]);
      items.push([w.merge_right, { type: 'cmd', name: 'merge', side: 'right' }, !last]);
      items.push([w.sep_left, { type: 'cmd', name: 'separate', side: 'left' }, !first]);
      items.push([w.sep_right, { type: 'cmd', name: 'separate', side: 'right' }, !last]);
      items.push([w.join, { type: 'cmd', name: 'join' }, g[i] < (g.length ? g[g.length - 1] : 0)]);
      items.push([w.split, { type: 'cmd', name: 'split' }, splitOk]);
    }
    var m = document.createElement('div');
    m.className = 'pe-menu dropdown-menu show'; m.setAttribute('role', 'menu');
    items.forEach(function(it) {
      var b = document.createElement('button');
      b.type = 'button'; b.className = 'dropdown-item'; b.setAttribute('role', 'menuitem'); b.textContent = it[0] || '';
      if (!it[2]) b.disabled = true;
      b.addEventListener('click', function(ce) {
        ce.preventDefault(); ce.stopPropagation(); closeMenu();
        send(e, Object.assign({}, base, it[1], { px: pxTime(gd) }));
      });
      m.appendChild(b);
    });
    var card = cardOf(gd.id), host = (card && card.querySelector('.pe-fig')) || gd.parentNode || document.body;
    var hb = host.getBoundingClientRect();
    m.style.position = 'absolute'; m.style.left = (ev.clientX - hb.left) + 'px'; m.style.top = (ev.clientY - hb.top) + 'px';
    host.appendChild(m); MENU = m;
  }

  function focusCard(e) {
    var card = cardOf(e.gd.id);
    if (card && card.focus) { try { card.focus({ preventScroll: true }); } catch (err) { card.focus(); } }
  }

  PE.attach = function(gd, cfg) {
    cfg = cfg || {};
    var id = cfg.plot || gd.id;
    var e = ed(id);
    e.gd = gd; e.ev = cfg.ev || e.ev; e.reason = cfg.reason || e.reason;
    keepState(e, cfg);
    e.seq = cfg.seq || 0;
    e.drag = null; e.dragDraw = null;
    if (gd._peOff) gd._peOff();
    var dn = function(ev) { onDown(e, ev); };
    var hov = function(ev) { cursorAt(e, ev); };
    var ctx = function(ev) { onContext(e, ev); };
    var lv = function() { e.spAt = null; if (e.mode === 'split') clearGesture(e); };
    var rel = function(d) {
      if (!d) return;
      var keys = Object.keys(d);
      if (keys.some(function(k) { return /^[xy]axis\.(range|autorange)/.test(k); })) {
        var fl = gd._fullLayout;
        if (fl && fl.xaxis && fl.yaxis) e.zoom = { key: gd.layout.uirevision, x: fl.xaxis.range.slice(), y: fl.yaxis.range.slice() };
        setTimeout(function() { relabel(e); }, 0);
      }
    };
    // (the zoom, kept over a plot drawn anew as long as the uirevision is the same: the same chromatogram and base)
    if (e.zoom && e.zoom.key === gd.layout.uirevision && window.Plotly)
      setTimeout(function() { Plotly.relayout(gd, { 'xaxis.range': e.zoom.x, 'yaxis.range': e.zoom.y }); }, 0);
    else e.zoom = null;
    gd.on('plotly_relayout', rel);
    gd.addEventListener('mousedown', dn, true);
    gd.addEventListener('mousemove', hov, true);
    gd.addEventListener('mouseleave', lv, true);
    gd.addEventListener('contextmenu', ctx, true);
    gd._peOff = function() {
      if (gd.removeListener) gd.removeListener('plotly_relayout', rel);
      gd.removeEventListener('mousedown', dn, true);
      gd.removeEventListener('mousemove', hov, true);
      gd.removeEventListener('mouseleave', lv, true);
      gd.removeEventListener('contextmenu', ctx, true);
    };
    var lb = gd.data[T.labels] || {};
    e.full = arr(lb.text); e.prio = arr(lb.meta); e.labKey = null;
    syncBar(id);
    // an update that came before the plot was drawn, newer than what it was drawn with
    if (e.pending && e.pending.seq > e.seq) { var p = e.pending; e.pending = null; apply(e, p); }
    else { e.pending = null; relabel(e); }
  };

  // the button is released over plotly's drag cover, not over the plot: so it is heard on the document
  document.addEventListener('mouseup', function(ev) {
    Object.keys(PE.eds).forEach(function(id) { var e = PE.eds[id]; if (e.down && e.gd) onUp(e, ev); });
  }, true);
  document.addEventListener('mousedown', function(ev) {
    if (MENU && !(ev.target && MENU.contains(ev.target))) closeMenu();
  }, true);

  // ---- the toolbar, the dialog and the footer ----
  document.addEventListener('click', function(ev) {
    var b = ev.target && ev.target.closest ? ev.target.closest('[data-pe-act]') : null;
    if (!b || b.disabled) return;
    var id = b.getAttribute('data-pe'), act = b.getAttribute('data-pe-act'), val = b.getAttribute('data-pe-val') || '';
    if (!id) return;
    var e = ed(id);
    if (act === 'mode') { setMode(id, val, true); return; }
    if (act === 'snap') { e.snap = !e.snap; syncBar(id); send(e, { type: 'snap', on: e.snap }); return; }
    if (act === 'auto') { e.auto = !e.auto; syncBar(id); send(e, { type: 'auto', on: e.auto }); return; }
    if (act === 'cmd') {
      // (the command's buttons wait for its answer: a double click does not do it twice)
      var z = val.split(':');
      send(e, { type: 'cmd', name: z[0], side: z[1] || 'right' });
      wait(e, 'cmdWait', 5000, function() { syncBar(id); }); syncBar(id);
      return;
    }
    if (act === 'dlg') { send(e, { type: 'dlg', choice: val }); return; }
    if (act === 'apply') {
      var r = e.reason ? document.getElementById(e.reason) : null;
      send(e, { type: 'apply', reason: r ? r.value : '' }); return;
    }
    send(e, { type: act });
  });
  // the editor the keys are for: the open one, visible (its modal shown)
  function keyTarget() {
    var ids = Object.keys(PE.eds);
    for (var i = 0; i < ids.length; i++) {
      var e = PE.eds[ids[i]];
      if (e.gd && visible(e.gd)) return { id: ids[i], e: e };
    }
    return null;
  }
  document.addEventListener('keydown', function(ev) {
    var t = ev.target, tag = t && t.tagName ? t.tagName.toLowerCase() : '';
    if (tag === 'input' || tag === 'textarea' || tag === 'select' || (t && t.isContentEditable)) return;
    var k = keyTarget(); if (!k) return;
    var e = k.e, ctrl = ev.ctrlKey || ev.metaKey, key = ev.key;
    var undo = ctrl && !ev.shiftKey && (key === 'z' || key === 'Z');
    var redo = (ctrl && (key === 'y' || key === 'Y')) || (ctrl && ev.shiftKey && (key === 'z' || key === 'Z'));
    if (key === 'Escape') {
      // (Escape never closes the modal: it leaves a menu, a mode, or the selection)
      ev.preventDefault(); ev.stopPropagation();
      if (MENU) { closeMenu(); return; }
      if (e.dialog) { send(e, { type: 'dlg', choice: 'cancel' }); return; }
      if (e.mode !== 'select') { setMode(k.id, 'select', true); return; }
      send(e, { type: 'select' });
      return;
    }
    if (e.dialog) return;
    if (key === 'Delete') { ev.preventDefault(); if (!ev.repeat) send(e, { type: 'cmd', name: 'delete' }); }
    else if (undo || redo) {
      // (a held key: the next undo or redo only after the answer to the last)
      ev.preventDefault();
      if (ev.repeat && e.keyWait) return;
      send(e, { type: undo ? 'undo' : 'redo' }); wait(e, 'keyWait', 3000);
    }
    else if ((key === 'ArrowLeft' || key === 'ArrowRight') && e.active) {
      ev.preventDefault(); nudge(e, (key === 'ArrowLeft' ? -1 : 1) * (ev.shiftKey ? 10 : 1));
    }
  }, true);
  // The arrow keys: one nudge on its way at a time; the steps pressed meanwhile are added up and sent with the answer
  function nudge(e, n) {
    e.nudgeAcc = (e.nudgeAcc || 0) + n;
    if (!e.nudgeWait) flushNudge(e);
  }
  function flushNudge(e) {
    var n = e.nudgeAcc || 0; e.nudgeAcc = 0;
    if (!n) return;
    send(e, { type: 'nudge', dir: n < 0 ? -1 : 1, steps: Math.abs(n) });
    wait(e, 'nudgeWait', 3000, function() { flushNudge(e); });
  }

  function init() { if (window.Shiny && Shiny.addCustomMessageHandler) Shiny.addCustomMessageHandler('lcqc-pe-update', onUpdate); }
  if (window.Shiny && Shiny.addCustomMessageHandler) init();
  else document.addEventListener('DOMContentLoaded', init);
})();
