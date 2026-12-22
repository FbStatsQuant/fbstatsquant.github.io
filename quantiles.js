// Home: swap the portrait for seven quantile curves that can be dragged but never cross.
// An illustration of the idea behind joint quantile fitting, not a fitted result.
(function () {
  var stage = document.querySelector('.stage');
  if (!stage || !window.PointerEvent) return;
  var svg = stage.querySelector('svg.curves'), play = stage.querySelector('.play');
  var dare = stage.querySelector('.dare'), after = stage.querySelector('.after'), back = stage.querySelector('.back');
  var score = stage.querySelector('.score');
  var still = matchMedia('(prefers-reduced-motion: reduce)');
  var NS = 'http://www.w3.org/2000/svg';

  var LEVELS = [5, 20, 35, 50, 65, 80, 95], Z = [-1.645, -0.842, -0.385, 0, 0.385, 0.842, 1.645];
  var K = Z.length, MID = 3, M = 97, GAP = 0.013, SHARP = 120, STEP = 0.02, REACH = 0.13;
  var HANDLES = [{ k: 1, x: 0.24 }, { k: 3, x: 0.52 }, { k: 5, x: 0.79 }];

  // Heights run from 0 (bottom) to 1 (top); x runs from 0 to 1.
  function centre(x) { return 0.47 + 0.13 * Math.sin(5.6 * x + 0.5) + 0.05 * Math.sin(11 * x + 1.2); }
  function spread(x) { return 0.105 + 0.035 * Math.sin(4.4 * x + 3.4); }

  var fan = 1, bumps = [], pivot = MID, q = [], tries = 0, w = 0, h = 0, raf = 0, opened = 0;

  function rest(k, x) { return centre(x) + fan * Z[k] * spread(x); }
  function above(value, floor) { return floor + Math.log(1 + Math.exp(SHARP * (value - floor))) / SHARP; }

  // Move the held curve freely, then push its neighbours outward so the order always holds.
  function solve() {
    for (var i = 0; i < M; i++) {
      var x = i / (M - 1), want = [], k;
      for (k = 0; k < K; k++) {
        want[k] = rest(k, x);
        bumps.forEach(function (b) { if (b.k === k) want[k] += b.d * Math.exp(-Math.pow((x - b.x) / REACH, 2)); });
      }
      var v = [];
      v[pivot] = Math.min(0.96 - (K - 1 - pivot) * STEP, Math.max(0.04 + pivot * STEP, want[pivot]));
      for (k = pivot + 1; k < K; k++) v[k] = above(want[k], v[k - 1] + GAP);
      for (k = pivot - 1; k >= 0; k--) v[k] = -above(-want[k], -v[k + 1] + GAP);
      for (k = 0; k < K; k++) (q[k] = q[k] || [])[i] = v[k];
    }
  }
  function crossings() {
    var n = 0;
    for (var k = 1; k < K; k++) for (var i = 0; i < M; i++) if (q[k][i] <= q[k - 1][i]) n++;
    return n;
  }
  function valueAt(k, x) {
    var t = Math.max(0, Math.min(1, x)) * (M - 1), i = Math.min(M - 2, Math.floor(t));
    return q[k][i] + (t - i) * (q[k][i + 1] - q[k][i]);
  }

  function el(name, cls, parent) {
    var e = document.createElementNS(NS, name);
    e.setAttribute('class', cls); parent.appendChild(e); return e;
  }
  var dotsG = el('g', 'dots', svg), bands = [], lines = [], labels = [], handles = [], dots = [];
  for (var k = 0; k < K - 1; k++) bands.push(el('path', 'band b' + Math.min(k, K - 2 - k), svg));
  for (k = 0; k < K; k++) lines.push(el('path', 'line' + (k === MID ? ' median' : ''), svg));
  [[0, '5%'], [K - 1, '95%']].forEach(function (p) {
    var t = el('text', 'label', svg); t.textContent = p[1]; labels.push({ k: p[0], node: t });
  });
  HANDLES.forEach(function (s) {
    var c = el('circle', 'handle', svg);
    c.setAttribute('r', 8); c.setAttribute('tabindex', '0'); c.setAttribute('role', 'slider');
    c.setAttribute('aria-orientation', 'vertical');
    c.setAttribute('aria-label', LEVELS[s.k] + '% curve. Use the up and down arrow keys to move it.');
    c.setAttribute('aria-valuemin', 0); c.setAttribute('aria-valuemax', 100);
    handles.push({ k: s.k, x: s.x, node: c });
  });
  // Simulated observations from the same centre and spread (fixed seed).
  var seed = 7;
  function rnd() { seed = (seed * 16807) % 2147483647; return seed / 2147483647; }
  for (var n = 0; n < 130; n++) {
    var x = rnd(), z = Math.sqrt(-2 * Math.log(rnd())) * Math.cos(2 * Math.PI * rnd());
    var c = el('circle', 'dot', dotsG); c.setAttribute('r', 2.2);
    dots.push({ x: x, y: Math.max(0.03, Math.min(0.97, centre(x) + z * spread(x))), node: c });
  }

  function X(x) { return x * w; }
  function Y(y) { return (1 - y) * h; }
  function trace(k, reverse) {
    var s = '';
    for (var i = 0; i < M; i++) { var j = reverse ? M - 1 - i : i; s += (i || reverse ? 'L' : 'M') + X(j / (M - 1)).toFixed(1) + ' ' + Y(q[k][j]).toFixed(1); }
    return s;
  }
  function draw() {
    solve();
    for (var k = 0; k < K; k++) lines[k].setAttribute('d', trace(k));
    for (k = 0; k < K - 1; k++) bands[k].setAttribute('d', trace(k) + trace(k + 1, true) + 'Z');
    labels.forEach(function (l) { l.node.setAttribute('x', w - 10); 
      var edge = q[l.k].slice(-14); // clear the curve along the whole label
      l.node.setAttribute('y', l.k === 0 ? Y(Math.min.apply(0, edge)) + 20 : Y(Math.max.apply(0, edge)) - 9); });
    handles.forEach(function (s) {
      var x = s.x; // ride along with a drag, then glide home
      bumps.forEach(function (b) { if (b.k === s.k) x += (b.x - s.x) * (b.from ? b.d0 ? Math.exp(-5 * b.s) : 0 : 1); });
      s.node.setAttribute('cx', X(x)); s.node.setAttribute('cy', Y(valueAt(s.k, x)));
      s.node.setAttribute('aria-valuenow', Math.round(100 * valueAt(s.k, s.x)));
    });
    score.textContent = 'Tries: ' + tries + '   Crossings: ' + crossings();
  }
  function size() {
    var r = svg.getBoundingClientRect(); if (!r.width) return;
    w = r.width; h = r.height; svg.setAttribute('viewBox', '0 0 ' + w + ' ' + h);
    dots.forEach(function (p) { p.node.setAttribute('cx', X(p.x)); p.node.setAttribute('cy', Y(p.y)); });
    draw();
  }

  function frame(now) {
    raf = 0; var busy = false;
    if (opened) {
      var t = Math.min(1, Math.max(0, (now - opened - 120) / 900));
      fan = 1 - Math.pow(1 - t, 4); if (t < 1) busy = true; else opened = 0;
    }
    bumps = bumps.filter(function (b) {
      if (!b.from) return true;
      var s = b.s = Math.max(0, (now - b.from) / 1000); b.d = b.d0 * Math.exp(-5 * s) * Math.cos(8 * s);
      if (s > 1.3) return false; busy = true; return true;
    });
    draw(); if (busy) wake();
  }
  function wake() { if (!raf) raf = requestAnimationFrame(frame); }
  function release(b) {
    if (still.matches) bumps = bumps.filter(function (o) { return o !== b; });
    else { b.d0 = b.d; b.s = 0; b.from = performance.now(); }
    wake();
  }

  var held = null;
  function at(e) { var r = svg.getBoundingClientRect(); return { x: (e.clientX - r.left) / r.width, y: 1 - (e.clientY - r.top) / r.height }; }
  svg.addEventListener('pointerdown', function (e) {
    if (held || e.button) return;
    var p = at(e), best = 0;
    for (var k = 1; k < K; k++) if (Math.abs(valueAt(k, p.x) - p.y) < Math.abs(valueAt(best, p.x) - p.y)) best = k;
    var now = valueAt(best, p.x);
    bumps = []; pivot = best;
    held = { k: best, x: p.x, d: now - rest(best, p.x), off: p.y - now, id: e.pointerId, far: 0 };
    bumps.push(held); lines[best].classList.add('held'); svg.classList.add('holding');
    svg.setPointerCapture(e.pointerId); wake();
  });
  svg.addEventListener('pointermove', function (e) {
    if (!held || e.pointerId !== held.id) return;
    var p = at(e); held.x = Math.max(0, Math.min(1, p.x));
    held.d = p.y - held.off - rest(held.k, held.x); held.far = Math.max(held.far, Math.abs(held.d)); wake();
  });
  function drop(e) {
    if (!held || e.pointerId !== held.id) return;
    lines[held.k].classList.remove('held'); svg.classList.remove('holding');
    if (held.far > 0.04) tries++;
    release(held); held = null;
  }
  svg.addEventListener('pointerup', drop); svg.addEventListener('pointercancel', drop);

  handles.forEach(function (s) {
    var b = null;
    s.node.addEventListener('keydown', function (e) {
      var dir = e.key === 'ArrowUp' ? 1 : e.key === 'ArrowDown' ? -1 : 0; if (!dir) return;
      e.preventDefault();
      if (!b) { b = { k: s.k, x: s.x, d: 0 }; bumps = [b]; pivot = s.k; tries++; }
      b.d = Math.max(-0.6, Math.min(0.6, b.d + dir * 0.03)); wake();
    });
    s.node.addEventListener('blur', function () { if (b) { release(b); b = null; } });
  });

  function show(on) {
    stage.classList.toggle('playing', on);
    play.inert = !on; dare.hidden = on; after.hidden = !on;
    bumps = []; pivot = MID;
    if (on) { fan = still.matches ? 1 : 0; opened = still.matches ? 0 : performance.now(); size(); wake(); back.focus({ preventScroll: true }); }
    else dare.focus({ preventScroll: true });
  }
  dare.addEventListener('click', function () { show(true); });
  back.addEventListener('click', function () { show(false); });
  if (window.ResizeObserver) new ResizeObserver(size).observe(svg); else addEventListener('resize', size);
  play.inert = true; play.hidden = false; dare.hidden = false; size();
})();
