// Interactive applets for the companion website. No R needed: everything runs in the browser.
// Each applet is a <div class="applet" data-applet="NAME"></div> on a chapter page.
(function () {
  'use strict';
  // ---------- random numbers (seeded, so a page shows the same first picture every time) ----------
  function rng(seed) { return function () { seed |= 0; seed = seed + 0x6D2B79F5 | 0; var t = Math.imul(seed ^ seed >>> 15, 1 | seed); t = t + Math.imul(t ^ t >>> 7, 61 | t) ^ t; return ((t ^ t >>> 14) >>> 0) / 4294967296; }; }
  var R = rng(2025);
  function unif() { return R(); }
  function norm() { var u = 0, v = 0; while (u === 0) u = R(); v = R(); return Math.sqrt(-2 * Math.log(u)) * Math.cos(2 * Math.PI * v); }
  function rexp(rate) { return -Math.log(1 - R()) / rate; }
  function rpois(l) { var L = Math.exp(-l), k = 0, p = 1; do { k++; p *= R(); } while (p > L); return k - 1; }
  var dnorm = function (x, m, s) { s = s || 1; m = m || 0; return Math.exp(-0.5 * Math.pow((x - m) / s, 2)) / (s * Math.sqrt(2 * Math.PI)); };
  function mean(a) { var s = 0; for (var i = 0; i < a.length; i++) s += a[i]; return s / a.length; }
  function sd(a) { var m = mean(a), s = 0; for (var i = 0; i < a.length; i++) s += (a[i] - m) * (a[i] - m); return Math.sqrt(s / (a.length - 1)); }

  // ---------- tiny plotting helper ----------
  function Plot(canvas, opt) {
    var dpr = Math.min(2, window.devicePixelRatio || 1);
    var W = canvas.clientWidth || 640, H = Math.round(W * (opt.aspect || 0.55) * (W < 560 ? 1.45 : 1));
    canvas.width = W * dpr; canvas.height = H * dpr; canvas.style.height = H + 'px';
    var c = canvas.getContext('2d'); c.setTransform(dpr, 0, 0, dpr, 0, 0);
    var L = 52, Rr = 14, T = 22, B = 40;
    var x0 = opt.x[0], x1 = opt.x[1], y0 = opt.y[0], y1 = opt.y[1];
    var X = function (v) { return L + (v - x0) / (x1 - x0) * (W - L - Rr); };
    var Y = function (v) { return H - B - (v - y0) / (y1 - y0) * (H - T - B); };
    c.clearRect(0, 0, W, H); c.font = '12px system-ui, sans-serif'; c.fillStyle = '#222'; c.strokeStyle = '#222'; c.lineWidth = 1;
    c.beginPath(); c.moveTo(L, T); c.lineTo(L, H - B); c.lineTo(W - Rr, H - B); c.stroke();
    function ticks(a, b, n) { var step = Math.pow(10, Math.floor(Math.log10((b - a) / n))); var m = (b - a) / n / step; step *= m > 5 ? 10 : m > 2 ? 5 : m > 1 ? 2 : 1; var out = []; for (var v = Math.ceil(a / step) * step; v <= b + 1e-9; v += step) out.push(+v.toFixed(10)); return out; }
    c.textAlign = 'center'; ticks(x0, x1, 6).forEach(function (v) { c.fillText(String(+v.toPrecision(6)), X(v), H - B + 15); c.beginPath(); c.moveTo(X(v), H - B); c.lineTo(X(v), H - B + 4); c.stroke(); });
    c.textAlign = 'right'; ticks(y0, y1, 4).forEach(function (v) { c.fillText(String(+v.toPrecision(6)), L - 6, Y(v) + 4); c.beginPath(); c.moveTo(L - 4, Y(v)); c.lineTo(L, Y(v)); c.stroke(); });
    c.textAlign = 'center'; if (opt.xlab) c.fillText(opt.xlab, (L + W - Rr) / 2, H - 6);
    if (opt.ylab) { c.save(); c.translate(13, (T + H - B) / 2); c.rotate(-Math.PI / 2); c.fillText(opt.ylab, 0, 0); c.restore(); }
    if (opt.title) { c.font = 'bold 13px system-ui, sans-serif'; c.fillText(opt.title, (L + W - Rr) / 2, 14); c.font = '12px system-ui, sans-serif'; }
    return {
      c: c, X: X, Y: Y, W: W, H: H, L: L, T: T, B: B, Rr: Rr,
      hist: function (data, nb, col) {
        var w = (x1 - x0) / nb, cnt = new Array(nb).fill(0), n = 0;
        data.forEach(function (v) { var k = Math.floor((v - x0) / w); if (k >= 0 && k < nb) { cnt[k]++; } n++; });
        c.fillStyle = col || '#d9d9d9'; c.strokeStyle = '#555';
        for (var k = 0; k < nb; k++) { var d = cnt[k] / (n * w); var y = Y(Math.min(d, y1)); c.fillRect(X(x0 + k * w), y, X(x0 + (k + 1) * w) - X(x0 + k * w), Y(y0) - y); c.strokeRect(X(x0 + k * w), y, X(x0 + (k + 1) * w) - X(x0 + k * w), Y(y0) - y); }
        c.strokeStyle = '#222';
      },
      curve: function (f, o) { o = o || {}; c.save(); c.strokeStyle = o.col || '#000'; c.lineWidth = o.lw || 2; if (o.dash) c.setLineDash(o.dash); c.beginPath(); var first = true; for (var i = 0; i <= 300; i++) { var x = x0 + (x1 - x0) * i / 300, y = f(x); if (!isFinite(y)) { first = true; continue; } y = Math.max(y0, Math.min(y1, y)); if (first) { c.moveTo(X(x), Y(y)); first = false; } else c.lineTo(X(x), Y(y)); } c.stroke(); c.restore(); },
      line: function (xa, ya, xb, yb, o) { o = o || {}; c.save(); c.strokeStyle = o.col || '#000'; c.lineWidth = o.lw || 1.5; if (o.dash) c.setLineDash(o.dash); c.beginPath(); c.moveTo(X(xa), Y(ya)); c.lineTo(X(xb), Y(yb)); c.stroke(); c.restore(); },
      pt: function (x, y, o) { o = o || {}; c.save(); c.fillStyle = o.col || '#000'; c.beginPath(); c.arc(X(x), Y(y), o.r || 3, 0, 7); c.fill(); if (o.ring) { c.strokeStyle = o.ring; c.lineWidth = 2; c.stroke(); } c.restore(); },
      text: function (s, x, y, o) { o = o || {}; c.save(); c.fillStyle = o.col || '#000'; c.textAlign = o.al || 'left'; c.font = (o.b ? 'bold ' : '') + (o.sz || 12) + 'px system-ui, sans-serif'; c.fillText(s, X(x), Y(y)); c.restore(); },
      legend: function (items) {
        if (W < 560) { var lg = canvas.nextElementSibling; if (!lg || !lg.classList.contains('alegend')) { lg = el('div', { class: 'alegend' }); canvas.after(lg); }
          lg.innerHTML = items.map(function (it) { var k = it.box ? '<i style="display:inline-block;width:12px;height:9px;border:1px solid #555;background:' + it.box + '"></i>' : '<i style="display:inline-block;width:16px;border-top:2px ' + (it.dash ? (it.dash[0] > 3 ? 'dashed' : 'dotted') : 'solid') + ' #000;vertical-align:middle"></i>'; return '<span>' + k + ' ' + it.t + '</span>'; }).join(''); return; }
        c.save(); var x = W - Rr - 150, y = T + 6; items.forEach(function (it, i) { var yy = y + i * 16; if (it.box) { c.fillStyle = it.box; c.fillRect(x, yy - 8, 14, 10); c.strokeStyle = '#555'; c.strokeRect(x, yy - 8, 14, 10); } else { c.strokeStyle = it.col || '#000'; c.lineWidth = 2; if (it.dash) c.setLineDash(it.dash); c.beginPath(); c.moveTo(x, yy - 3); c.lineTo(x + 14, yy - 3); c.stroke(); c.setLineDash([]); } c.fillStyle = '#222'; c.textAlign = 'left'; c.fillText(it.t, x + 20, yy); }); c.restore(); }
    };
  }
  function el(tag, attrs, html) { var e = document.createElement(tag); for (var k in attrs || {}) e.setAttribute(k, attrs[k]); if (html != null) e.innerHTML = html; return e; }
  function slider(box, label, min, max, step, val, fmt) {
    var w = el('label', { class: 'ctl' }); var s = el('input', { type: 'range', min: min, max: max, step: step, value: val }); var o = el('b', {}, fmt ? fmt(val) : val);
    w.append(label + ' ', s, ' ', o); box.append(w); s.addEventListener('input', function () { o.textContent = fmt ? fmt(+s.value) : s.value; });
    return s;
  }
  function select(box, label, opts) { var w = el('label', { class: 'ctl' }); var s = el('select'); opts.forEach(function (o) { s.append(el('option', { value: o[0] }, o[1])); }); w.append(label + ' ', s); box.append(w); return s; }
  function button(box, t) { var b = el('button', { type: 'button' }, t); box.append(b); return b; }
  function frame(root, title, note) {
    root.innerHTML = ''; root.append(el('h5', {}, '▶ Try it: ' + title)); if (note) root.append(el('p', { class: 'anote' }, note));
    var ctl = el('div', { class: 'actl' }); root.append(ctl); return ctl;
  }
  function canvas(root) { var cv = el('canvas'); root.append(cv); return cv; }
  function out(root) { var p = el('p', { class: 'aout' }); root.append(p); return p; }

  var APPLETS = {};

  // ---------- Chapter 4: Y_1 and Z_n = n(Y_1 - theta) ----------
  APPLETS.minmax = function (root) {
    var ctl = frame(root, 'the minimum and its scaling', 'Each run draws 2000 samples of size n from e<sup>−(x−θ)</sup>, x &gt; θ, with θ = 3. Move n: the histogram of Y<sub>1</sub> collapses onto θ, but Z<sub>n</sub> = n(Y<sub>1</sub> − θ) keeps the same Exp(1) shape.');
    var n = slider(ctl, 'n =', 5, 300, 5, 10), sc = select(ctl, 'scale by', [['n', 'n'], ['sqrt', '√n'], ['n2', 'n²']]);
    var c1 = canvas(root), c2 = canvas(root), o = out(root);
    function draw() {
      var N = +n.value, th = 3, y = [], z = [], f = { n: N, sqrt: Math.sqrt(N), n2: N * N }[sc.value];
      for (var r = 0; r < 2000; r++) { var m = Infinity; for (var i = 0; i < N; i++) m = Math.min(m, th + rexp(1)); y.push(m); z.push(f * (m - th)); }
      var p = Plot(c1, { x: [3, 3.6], y: [0, Math.max(10, N * 0.9)], xlab: 'Y₁', ylab: 'density', title: 'Y₁ = min(X₁, …, Xₙ)', aspect: 0.42 });
      p.hist(y, 60); p.line(3, 0, 3, Math.max(10, N * 0.9), { dash: [5, 4], lw: 2 }); p.legend([{ t: 'simulated Y₁', box: '#d9d9d9' }, { t: 'θ = 3', dash: [5, 4] }]);
      var zmax = sc.value === 'n' ? 8 : sc.value === 'sqrt' ? 2 : Math.max(8, 8 * N);
      var q = Plot(c2, { x: [0, zmax], y: [0, sc.value === 'n' ? 1.1 : sc.value === 'sqrt' ? Math.max(1.5, Math.sqrt(N)) : 1.1 / N], xlab: 'scaled error', ylab: 'density', title: (sc.value === 'n' ? 'n' : sc.value === 'sqrt' ? '√n' : 'n²') + '(Y₁ − θ)', aspect: 0.42 });
      q.hist(z, 60); if (sc.value === 'n') { q.curve(function (x) { return Math.exp(-x); }); q.legend([{ t: 'simulated Zₙ', box: '#d9d9d9' }, { t: 'Exp(1) density' }]); }
      o.innerHTML = 'mean of Y<sub>1</sub> = ' + mean(y).toFixed(4) + ' (θ + 1/n = ' + (3 + 1 / N).toFixed(4) + '), mean of the scaled error = ' + mean(z).toFixed(3) + (sc.value === 'n' ? ' (Exp(1) mean = 1)' : sc.value === 'sqrt' ? ' → shrinks to 0 as n grows' : ' → blows up as n grows');
    }
    n.addEventListener('change', draw); n.addEventListener('input', draw); sc.addEventListener('change', draw); draw();
  };

  // ---------- Chapter 5: central limit theorem ----------
  APPLETS.clt = function (root) {
    var ctl = frame(root, 'the Central Limit Theorem', 'Draw 2000 samples of size n, standardize each sample mean, and compare the histogram with the N(0,1) density. Try the Cauchy: there the CLT fails, whatever n is.');
    var d = select(ctl, 'population', [['exp', 'Exponential(1)'], ['unif', 'Uniform(0,1)'], ['bern', 'Bernoulli(0.1)'], ['pois', 'Poisson(0.5)'], ['cauchy', 'Cauchy(0,1)']]);
    var n = slider(ctl, 'n =', 1, 200, 1, 5), cv = canvas(root), o = out(root);
    var POP = { exp: [function () { return rexp(1); }, 1, 1], unif: [unif, 0.5, Math.sqrt(1 / 12)], bern: [function () { return unif() < 0.1 ? 1 : 0; }, 0.1, Math.sqrt(0.09)], pois: [function () { return rpois(0.5); }, 0.5, Math.sqrt(0.5)], cauchy: [function () { return Math.tan(Math.PI * (unif() - 0.5)); }, 0, 1] };
    function draw() {
      var P = POP[d.value], N = +n.value, z = [];
      for (var r = 0; r < 2000; r++) { var s = 0; for (var i = 0; i < N; i++) s += P[0](); var xb = s / N; z.push(d.value === 'cauchy' ? xb : (xb - P[1]) / (P[2] / Math.sqrt(N))); }
      var p = Plot(cv, { x: [-4, 4], y: [0, 0.6], xlab: d.value === 'cauchy' ? 'sample mean (Cauchy: no standardization possible)' : '√n (X̄ − μ)/σ', ylab: 'density', title: 'n = ' + N });
      p.hist(z, 48); p.curve(function (x) { return dnorm(x); }); p.legend([{ t: 'simulated', box: '#d9d9d9' }, { t: 'N(0,1) density' }]);
      var inside = z.filter(function (v) { return Math.abs(v) < 1.96; }).length / z.length;
      o.innerHTML = 'Proportion within ±1.96: <b>' + (100 * inside).toFixed(1) + '%</b> (normal: 95%).' + (d.value === 'cauchy' ? ' For the Cauchy, the sample mean is again Cauchy(0,1) for every n, so this never approaches 95%.' : '');
    }
    d.addEventListener('change', draw); n.addEventListener('input', draw); draw();
  };

  // ---------- Chapter 6: Monte Carlo integration ----------
  APPLETS.mcint = function (root) {
    var ctl = frame(root, 'Monte Carlo integration', 'Estimate I = ∫<sub>0</sub><sup>1</sup> e<sup>−x²</sup> dx by the average of e<sup>−U²</sup>, U ~ Uniform(0,1). The band is the estimate ± 2 SE. Its width shrinks like 1/√M.');
    var m = slider(ctl, 'M =', 100, 20000, 100, 2000), b = button(ctl, 'New simulation'), cv = canvas(root), o = out(root);
    var I = 0.7468241328, vals = [];
    function sim() { vals = []; for (var i = 0; i < 20000; i++) { var u = unif(); vals.push(Math.exp(-u * u)); } draw(); }
    function draw() {
      var M = +m.value, s = 0, s2 = 0, est = [], lo = [], hi = [];
      for (var i = 0; i < M; i++) { s += vals[i]; s2 += vals[i] * vals[i]; var k = i + 1, e = s / k, se = k > 1 ? Math.sqrt((s2 / k - e * e) / k) : 0; est.push(e); lo.push(e - 2 * se); hi.push(e + 2 * se); }
      var p = Plot(cv, { x: [0, M], y: [0.6, 0.9], xlab: 'number of simulations M', ylab: 'estimate', title: 'Running estimate of I' });
      var c = p.c; c.save(); c.fillStyle = 'rgba(0,0,0,0.12)'; c.beginPath(); for (var i = 9; i < M; i++) c.lineTo(p.X(i + 1), p.Y(Math.min(0.9, hi[i]))); for (var j = M - 1; j >= 9; j--) c.lineTo(p.X(j + 1), p.Y(Math.max(0.6, lo[j]))); c.fill(); c.restore();
      c.save(); c.strokeStyle = '#000'; c.lineWidth = 1.5; c.beginPath(); for (var i2 = 0; i2 < M; i2++) { var y = Math.max(0.6, Math.min(0.9, est[i2])); i2 ? c.lineTo(p.X(i2 + 1), p.Y(y)) : c.moveTo(p.X(1), p.Y(y)); } c.stroke(); c.restore();
      p.line(0, I, M, I, { dash: [6, 4], lw: 2 }); p.legend([{ t: 'running estimate' }, { t: 'exact I = 0.7468', dash: [6, 4] }, { t: '± 2 SE', box: 'rgba(0,0,0,0.12)' }]);
      o.innerHTML = 'Estimate with M = ' + M + ': <b>' + est[M - 1].toFixed(4) + '</b>, SE = ' + ((hi[M - 1] - est[M - 1]) / 2).toFixed(4) + ', error = ' + Math.abs(est[M - 1] - I).toFixed(4) + '.';
    }
    m.addEventListener('input', draw); b.addEventListener('click', sim); sim();
  };

  // ---------- Chapter 7: Poisson likelihood ----------
  APPLETS.lik = function (root) {
    var ctl = frame(root, 'the likelihood function', 'A sample of size n from Poisson(λ = 3). Drag the λ slider: the dot moves along the log-likelihood. The top of the curve is the MLE, λ̂ = x̄. Larger n gives a sharper curve.');
    var n = slider(ctl, 'n =', 5, 200, 5, 20), l = slider(ctl, 'λ =', 0.5, 6, 0.05, 2, function (v) { return (+v).toFixed(2); }), b = button(ctl, 'New sample'), cv = canvas(root), o = out(root);
    var data = [];
    function sim() { data = []; for (var i = 0; i < 200; i++) data.push(rpois(3)); draw(); }
    function draw() {
      var N = +n.value, x = data.slice(0, N), S = x.reduce(function (a, b) { return a + b; }, 0), xb = S / N;
      var ll = function (la) { return S * Math.log(la) - N * la; }, top = ll(xb), lam = +l.value;
      var p = Plot(cv, { x: [0.5, 6], y: [top - 40, top + 3], xlab: 'λ', ylab: 'log-likelihood', title: 'ℓ(λ) = (Σxᵢ) log λ − nλ' });
      p.curve(ll); p.line(xb, top - 40, xb, top, { dash: [5, 4] }); p.pt(xb, top, { r: 4 }); p.pt(lam, Math.max(top - 40, ll(lam)), { r: 6, col: '#fff', ring: '#000' });
      p.legend([{ t: 'log-likelihood' }, { t: 'MLE λ̂ = x̄', dash: [5, 4] }]);
      o.innerHTML = 'x̄ = <b>' + xb.toFixed(3) + '</b> (the MLE). At λ = ' + lam.toFixed(2) + ', ℓ(λ) − ℓ(λ̂) = ' + (ll(lam) - top).toFixed(2) + '.';
    }
    n.addEventListener('input', draw); l.addEventListener('input', draw); b.addEventListener('click', sim); sim();
  };

  // ---------- Chapter 11: regression with draggable points ----------
  APPLETS.reg = function (root) {
    frame(root, 'least squares and influential points', 'Drag any point. The least squares line, R² and Cook\'s distance update at once. Points with Cook\'s distance above 4/n are ringed. Try dragging one point far to the right and up or down.');
    var cv = canvas(root), o = out(root), pts = [];
    for (var i = 0; i < 15; i++) { var x = 1 + 8 * i / 14 + 0.3 * norm(); pts.push([x, 2 + 0.8 * x + norm()]); }
    var drag = -1, P = null;
    function fit() { var n = pts.length, mx = 0, my = 0; pts.forEach(function (q) { mx += q[0]; my += q[1]; }); mx /= n; my /= n; var sxx = 0, sxy = 0, syy = 0; pts.forEach(function (q) { sxx += (q[0] - mx) * (q[0] - mx); sxy += (q[0] - mx) * (q[1] - my); syy += (q[1] - my) * (q[1] - my); }); var b1 = sxy / sxx, b0 = my - b1 * mx; var sse = 0; pts.forEach(function (q) { var r = q[1] - b0 - b1 * q[0]; sse += r * r; }); var s2 = sse / (n - 2); var cook = pts.map(function (q) { var h = 1 / n + (q[0] - mx) * (q[0] - mx) / sxx, r = q[1] - b0 - b1 * q[0]; return r * r / (2 * s2) * h / ((1 - h) * (1 - h)); }); return { b0: b0, b1: b1, r2: 1 - sse / syy, cook: cook, n: n }; }
    function draw() {
      var f = fit(); P = Plot(cv, { x: [0, 14], y: [-2, 16], xlab: 'x', ylab: 'y', title: 'ŷ = ' + f.b0.toFixed(2) + ' + ' + f.b1.toFixed(2) + ' x' });
      P.line(0, f.b0, 14, f.b0 + 14 * f.b1, { lw: 2.5 });
      pts.forEach(function (q, i) { P.pt(q[0], q[1], { r: 5, col: '#666', ring: f.cook[i] > 4 / f.n ? '#000' : null }); });
      var big = f.cook.map(function (c, i) { return [c, i]; }).sort(function (a, b) { return b[0] - a[0]; })[0];
      o.innerHTML = 'R² = <b>' + f.r2.toFixed(3) + '</b>, slope = ' + f.b1.toFixed(3) + '. Largest Cook\'s distance = <b>' + big[0].toFixed(2) + '</b> (cut-off 4/n = ' + (4 / f.n).toFixed(2) + ').';
    }
    function pos(e) { var r = cv.getBoundingClientRect(), t = e.touches ? e.touches[0] : e; var px = t.clientX - r.left, py = t.clientY - r.top; return [0 + (px - P.L) / (P.W - P.L - P.Rr) * 14, -2 + (P.H - P.B - py) / (P.H - P.T - P.B) * 18]; }
    function down(e) { var q = pos(e), best = -1, bd = 1e9; pts.forEach(function (p, i) { var d = Math.hypot((p[0] - q[0]) / 14, (p[1] - q[1]) / 18); if (d < bd) { bd = d; best = i; } }); if (bd < 0.05) { drag = best; e.preventDefault(); } }
    function move(e) { if (drag < 0) return; var q = pos(e); pts[drag] = [Math.max(0, Math.min(14, q[0])), Math.max(-2, Math.min(16, q[1]))]; draw(); e.preventDefault(); }
    function up() { drag = -1; }
    cv.addEventListener('mousedown', down); cv.addEventListener('mousemove', move); window.addEventListener('mouseup', up);
    cv.addEventListener('touchstart', down, { passive: false }); cv.addEventListener('touchmove', move, { passive: false }); cv.addEventListener('touchend', up);
    cv.style.touchAction = 'none'; draw(); window.addEventListener('resize', draw);
  };

  // ---------- Chapter 13: the bootstrap ----------
  APPLETS.boot = function (root) {
    var ctl = frame(root, 'the bootstrap', 'One sample of size 30 from a skewed population. Each bootstrap replicate resamples the data with replacement and recomputes the statistic. The 2.5% and 97.5% quantiles give a 95% percentile interval.');
    var st = select(ctl, 'statistic', [['mean', 'mean'], ['median', 'median'], ['sd', 'standard deviation']]), B = slider(ctl, 'B =', 100, 5000, 100, 1000), b = button(ctl, 'New sample'), cv = canvas(root), o = out(root);
    var x = [];
    function S(a) { var v = a.slice().sort(function (p, q) { return p - q; }); if (st.value === 'mean') return mean(a); if (st.value === 'sd') return sd(a); var m = v.length; return m % 2 ? v[(m - 1) / 2] : (v[m / 2 - 1] + v[m / 2]) / 2; }
    function sim() { x = []; for (var i = 0; i < 30; i++) x.push(rexp(0.5)); draw(); }
    function draw() {
      var NB = +B.value, t = [];
      for (var r = 0; r < NB; r++) { var s = []; for (var i = 0; i < x.length; i++) s.push(x[Math.floor(unif() * x.length)]); t.push(S(s)); }
      t.sort(function (p, q) { return p - q; }); var lo = t[Math.floor(0.025 * NB)], hi = t[Math.floor(0.975 * NB) - 1], th = S(x);
      var a = t[0] - 0.1 * (t[NB - 1] - t[0]), z = t[NB - 1] + 0.1 * (t[NB - 1] - t[0]);
      var w = (z - a) / 40, cnt = new Array(40).fill(0); t.forEach(function (v) { var k = Math.min(39, Math.floor((v - a) / w)); cnt[k]++; }); var ymax = Math.max.apply(null, cnt) / (NB * w) * 1.15;
      var p = Plot(cv, { x: [a, z], y: [0, ymax], xlab: 'bootstrap replicates of the ' + st.options[st.selectedIndex].text, ylab: 'density', title: B.value + ' bootstrap replicates' });
      p.hist(t, 40); p.line(th, 0, th, ymax, { lw: 2.5 }); p.line(lo, 0, lo, ymax, { dash: [5, 4] }); p.line(hi, 0, hi, ymax, { dash: [5, 4] });
      p.legend([{ t: 'bootstrap replicates', box: '#d9d9d9' }, { t: 'observed statistic' }, { t: '95% percentile limits', dash: [5, 4] }]);
      o.innerHTML = 'Observed ' + st.options[st.selectedIndex].text + ' = <b>' + th.toFixed(3) + '</b>; bootstrap SE = ' + sd(t).toFixed(3) + '; 95% percentile interval (' + lo.toFixed(3) + ', ' + hi.toFixed(3) + ').';
    }
    st.addEventListener('change', draw); B.addEventListener('change', draw); b.addEventListener('click', sim); sim();
  };

  // ---------- Chapter 14: the delta method ----------
  APPLETS.delta = function (root) {
    var ctl = frame(root, 'the delta method', 'X̄ is the mean of n draws from Exponential with mean μ = 2. For g(x) = x², the delta method says g(X̄) ≈ N(μ², [g′(μ)]² σ²/n) = N(4, 16·4/n). Watch the approximation improve as n grows.');
    var n = slider(ctl, 'n =', 2, 300, 1, 10), cv = canvas(root), o = out(root);
    function draw() {
      var N = +n.value, g = [];
      for (var r = 0; r < 3000; r++) { var s = 0; for (var i = 0; i < N; i++) s += rexp(0.5); g.push(Math.pow(s / N, 2)); }
      var sdd = Math.sqrt(64 / N), a = Math.max(0, 4 - 4 * sdd), z = 4 + 5 * sdd;
      var p = Plot(cv, { x: [a, z], y: [0, 1.25 * dnorm(4, 4, sdd)], xlab: 'g(X̄) = X̄²', ylab: 'density', title: 'n = ' + N });
      p.hist(g, 50); p.curve(function (x) { return dnorm(x, 4, sdd); }); p.legend([{ t: 'simulated g(X̄)', box: '#d9d9d9' }, { t: 'delta-method normal' }]);
      o.innerHTML = 'Simulated mean ' + mean(g).toFixed(3) + ' and SD ' + sd(g).toFixed(3) + '; delta method: mean 4, SD ' + sdd.toFixed(3) + '.';
    }
    n.addEventListener('input', draw); draw();
  };

  // ---------- Chapter 15: EM for a two-component normal mixture ----------
  APPLETS.em = function (root) {
    var ctl = frame(root, 'the EM algorithm', 'Data from a 40:60 mixture of N(2, 0.5²) and N(4.5, 0.6²). Press "One EM step": the E-step computes each point\'s responsibility, the M-step updates the weights, means and SDs. The log-likelihood never decreases.');
    var one = button(ctl, 'One EM step'), ten = button(ctl, '10 steps'), rs = button(ctl, 'Restart'), cv = canvas(root), cv2 = canvas(root), o = out(root);
    var x = [], th, hist;
    for (var i = 0; i < 300; i++) x.push(unif() < 0.4 ? 2 + 0.5 * norm() : 4.5 + 0.6 * norm());
    function ll(t) { var s = 0; x.forEach(function (v) { s += Math.log(t.p * dnorm(v, t.m1, t.s1) + (1 - t.p) * dnorm(v, t.m2, t.s2)); }); return s; }
    function start() { th = { p: 0.5, m1: 1, m2: 6, s1: 1, s2: 1 }; hist = [ll(th)]; draw(); }
    function step() { var w = x.map(function (v) { var a = th.p * dnorm(v, th.m1, th.s1), b = (1 - th.p) * dnorm(v, th.m2, th.s2); return a / (a + b); }); var sw = w.reduce(function (a, b) { return a + b; }, 0), n = x.length; var m1 = 0, m2 = 0; x.forEach(function (v, i) { m1 += w[i] * v; m2 += (1 - w[i]) * v; }); m1 /= sw; m2 /= (n - sw); var v1 = 0, v2 = 0; x.forEach(function (v, i) { v1 += w[i] * (v - m1) * (v - m1); v2 += (1 - w[i]) * (v - m2) * (v - m2); }); th = { p: sw / n, m1: m1, m2: m2, s1: Math.sqrt(v1 / sw), s2: Math.sqrt(v2 / (n - sw)) }; hist.push(ll(th)); }
    function draw() {
      var p = Plot(cv, { x: [0, 7], y: [0, 0.6], xlab: 'x', ylab: 'density', title: 'Fitted mixture after ' + (hist.length - 1) + ' EM steps', aspect: 0.45 });
      p.hist(x, 40); p.curve(function (v) { return th.p * dnorm(v, th.m1, th.s1) + (1 - th.p) * dnorm(v, th.m2, th.s2); }, { lw: 2.5 });
      p.curve(function (v) { return th.p * dnorm(v, th.m1, th.s1); }, { dash: [5, 4], lw: 1.5 }); p.curve(function (v) { return (1 - th.p) * dnorm(v, th.m2, th.s2); }, { dash: [2, 3], lw: 1.5 });
      p.legend([{ t: 'data', box: '#d9d9d9' }, { t: 'mixture fit' }, { t: 'component 1', dash: [5, 4] }, { t: 'component 2', dash: [2, 3] }]);
      var lo = Math.min.apply(null, hist), hi = Math.max.apply(null, hist);
      var q = Plot(cv2, { x: [0, Math.max(10, hist.length - 1)], y: [lo - 5, hi + 5], xlab: 'EM step', ylab: 'log-likelihood', title: 'The log-likelihood never decreases', aspect: 0.32 });
      hist.forEach(function (v, i) { q.pt(i, v, { r: 3 }); if (i) q.line(i - 1, hist[i - 1], i, v); });
      o.innerHTML = 'weight p = <b>' + th.p.toFixed(3) + '</b>, μ₁ = ' + th.m1.toFixed(3) + ', μ₂ = ' + th.m2.toFixed(3) + ', σ₁ = ' + th.s1.toFixed(3) + ', σ₂ = ' + th.s2.toFixed(3) + '; log-likelihood = ' + hist[hist.length - 1].toFixed(2);
    }
    one.addEventListener('click', function () { step(); draw(); }); ten.addEventListener('click', function () { for (var i = 0; i < 10; i++) step(); draw(); }); rs.addEventListener('click', start); start();
  };

  function boot() {
    document.querySelectorAll('.applet[data-applet]').forEach(function (r) { var f = APPLETS[r.getAttribute('data-applet')]; if (f) { try { f(r); } catch (e) { r.textContent = 'Applet error: ' + e.message; } } });
  }
  var t; window.addEventListener('resize', function () { clearTimeout(t); t = setTimeout(function () { document.querySelectorAll('.applet[data-applet]').forEach(function (r) { if (r.getAttribute('data-applet') !== 'reg') { var f = APPLETS[r.getAttribute('data-applet')]; if (f) f(r); } }); }, 300); });
  if (document.readyState === 'loading') document.addEventListener('DOMContentLoaded', boot); else boot();
})();
