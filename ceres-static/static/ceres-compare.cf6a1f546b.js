(function () {
  "use strict";

  function lgamma(x) {
    var c = [76.18009172947146, -86.50532032941677, 24.01409824083091, -1.231739572450155, 0.1208650973866179e-2, -0.5395239384953e-5];
    var y = x, t = x + 5.5, s = 1.000000000190015;
    t -= (x + 0.5) * Math.log(t);
    for (var j = 0; j < 6; j++) s += c[j] / ++y;
    return -t + Math.log(2.5066282746310005 * s / x);
  }
  function betacf(a, b, x) {
    var tiny = 1e-300, c = 1, d = 1 - (a + b) * x / (a + 1), h, m, aa, del;
    d = 1 / (Math.abs(d) < tiny ? tiny : d); h = d;
    for (m = 1; m <= 500; m++) {
      aa = m * (b - m) * x / ((a + 2 * m - 1) * (a + 2 * m));
      d = 1 + aa * d; d = 1 / (Math.abs(d) < tiny ? tiny : d); c = 1 + aa / c; if (Math.abs(c) < tiny) c = tiny; h *= d * c;
      aa = -(a + m) * (a + b + m) * x / ((a + 2 * m) * (a + 2 * m + 1));
      d = 1 + aa * d; d = 1 / (Math.abs(d) < tiny ? tiny : d); c = 1 + aa / c; if (Math.abs(c) < tiny) c = tiny; del = d * c; h *= del;
      if (Math.abs(del - 1) < 1e-14) break;
    }
    return h;
  }
  function ibeta(x, a, b) {
    if (x <= 0) return 0; if (x >= 1) return 1;
    var f = Math.exp(lgamma(a + b) - lgamma(a) - lgamma(b) + a * Math.log(x) + b * Math.log(1 - x));
    return x < (a + 1) / (a + b + 2) ? f * betacf(a, b, x) / a : 1 - f * betacf(b, a, 1 - x) / b;
  }

  function tcdf(t, df) { var p = ibeta(df / (df + t * t), df / 2, 0.5) / 2; return t > 0 ? 1 - p : p; }
  var tKept = {};
  function tinv(p, df) {
    var k = p + "/" + df; if (k in tKept) return tKept[k];
    var lo = -1, hi = 1, i, m;
    while (tcdf(lo, df) > p && lo > -1e9) lo *= 2;
    while (tcdf(hi, df) < p && hi < 1e9) hi *= 2;
    for (i = 0; i < 100 && hi - lo > 1e-12 * Math.max(1, Math.abs(lo)); i++) { m = (lo + hi) / 2; if (tcdf(m, df) < p) lo = m; else hi = m; }
    return (tKept[k] = (lo + hi) / 2);
  }

  function evalAst(e, x, b) {
    var n = b.length, i, zero = function () { return new Array(n).fill(0); };
    if (typeof e === "number") return { v: e, g: zero() };
    var f = e[0];
    if (f === "x") return { v: x[e[1]], g: zero() };
    if (f === "p") { var g = zero(); g[e[1]] = 1; return { v: b[e[1]], g: g }; }
    var a = []; for (i = 1; i < e.length; i++) a.push(evalAst(e[i], x, b));
    var u = a[0], w = a[1];
    var lin = function (v, c1, c2) { return { v: v, g: u.g.map(function (d, k) { return (d ? c1 * d : 0) + (w && w.g[k] ? c2 * w.g[k] : 0); }) }; };
    switch (f) {
      case "+": return w ? lin(u.v + w.v, 1, 1) : u;
      case "-": return w ? lin(u.v - w.v, 1, -1) : lin(-u.v, -1, 0);
      case "*": return lin(u.v * w.v, w.v, u.v);
      case "/": return lin(u.v / w.v, 1 / w.v, -u.v / (w.v * w.v));
      case "^": var r = Math.pow(u.v, w.v); return lin(r, w.v * Math.pow(u.v, w.v - 1), u.v === 0 && w.v > 0 ? 0 : r * Math.log(u.v));
      case "exp": var ex = Math.exp(u.v); return lin(ex, ex, 0);
      case "log": if (!w) return lin(Math.log(u.v), 1 / u.v, 0);
        var lb = Math.log(w.v), lu = Math.log(u.v); return lin(lu / lb, 1 / (u.v * lb), -lu / (w.v * lb * lb));
      case "log10": return lin(Math.log(u.v) / Math.LN10, 1 / (u.v * Math.LN10), 0);
      case "log2": return lin(Math.log(u.v) / Math.LN2, 1 / (u.v * Math.LN2), 0);
      case "log1p": return lin(Math.log1p(u.v), 1 / (1 + u.v), 0);
      case "expm1": return lin(Math.expm1(u.v), Math.exp(u.v), 0);
      case "sqrt": var sq = Math.sqrt(u.v); return lin(sq, 0.5 / sq, 0);
      case "abs": return lin(Math.abs(u.v), u.v < 0 ? -1 : 1, 0);
      case "sin": return lin(Math.sin(u.v), Math.cos(u.v), 0);
      case "cos": return lin(Math.cos(u.v), -Math.sin(u.v), 0);
      case "tan": var tn = Math.tan(u.v); return lin(tn, 1 + tn * tn, 0);
      case "atan": return lin(Math.atan(u.v), 1 / (1 + u.v * u.v), 0);
      case "sinh": return lin(Math.sinh(u.v), Math.cosh(u.v), 0);
      case "cosh": return lin(Math.cosh(u.v), Math.sinh(u.v), 0);
      case "tanh": var th = Math.tanh(u.v); return lin(th, 1 - th * th, 0);
      case "pmin": case "min": return a.reduce(function (p, q) { return q.v < p.v ? q : p; });
      case "pmax": case "max": return a.reduce(function (p, q) { return q.v > p.v ? q : p; });
    }
    return { v: NaN, g: zero() };
  }

  function used(r) { return r.inputs.filter(function (i) { return !i.fixed; }).length; }
  function inputId(inp) { return inp.n + (inp.ln ? " (ln)" : ""); }
  function isLog(rec) { return rec.sp === "log" || rec.sp === "logpct"; }
  function unit(rec, v) { return isLog(rec) ? Math.exp(v) : v; }

  function predict(rec, vals) {
    var x = [], out = [], i, j, k;
    for (i = 0; i < rec.inputs.length; i++) {
      var inp = rec.inputs[i], v = vals[inputId(inp)];
      if (inp.t === "cat") {
        if (inp.lv.indexOf(v) < 0) return { msg: "None of its programs has " + inp.n + " = " + (v == null ? "?" : v) + "." };
        x.push(v); continue;
      }
      if (typeof v !== "number" || !isFinite(v)) return { msg: "Enter a value for " + inp.n + "." };
      if ((inp.tr === "log" && v <= 0) || (inp.tr === "loglog" && v <= 1) || (inp.tr === "log1p" && v < 0))
        return { msg: inp.n + " must be " + (inp.tr === "log" ? "greater than 0" : inp.tr === "loglog" ? "greater than 1" : "0 or more") + " for this CER." };
      if (v < inp.lo || v > inp.hi) out.push(inp.n);
      x.push(inp.tr === "log" ? Math.log(v) : inp.tr === "log1p" ? Math.log1p(v) : inp.tr === "loglog" ? Math.log(Math.max(Math.log(v), 1e-9)) : v);
    }
    var term = function (t) { return t.reduce(function (p, f) { return p * (f.length > 1 ? f[1][x[f[0]]] || 0 : x[f[0]]); }, 1); };
    var mu = 0, x0;
    if (rec.ast) {
      var r = evalAst(rec.ast, x, rec.b); mu = r.v; x0 = r.g;
      if (!isFinite(mu)) return { msg: "This equation gives no value for these inputs." };
    } else {
      x0 = rec.terms.map(term);
      for (j = 0; j < x0.length; j++) mu += x0[j] * rec.b[j];
      for (k = 0; k < (rec.gap || []).length; k++) {
        var g = rec.gap[k], now = term(g.t), fit = 0, size = Math.abs(now) + g.size;
        for (j = 0; j < x0.length; j++) { fit += x0[j] * g.B[j]; size += Math.abs(x0[j] * g.B[j]); }
        if (Math.abs(now - fit) > 1e-6 * size) return { msg: "None of its programs has this combination of values." };
      }
    }
    var lev = 0, p = rec.W.length ? rec.W[0].length : 0;
    for (k = 0; k < p; k++) { var s = 0; for (j = 0; j < x0.length; j++) s += x0[j] * rec.W[j][k]; lev += s * s; }
    var pct = rec.sp === "pct" || rec.sp === "logpct";
    return { mu: mu, est: unit(rec, mu), se: Math.sqrt(rec.s2 * (pct ? Math.max(mu * mu, 1e-20) : 1) + rec.s2 * lev), out: out };
  }
  function range(rec, p, level) {
    var t = rec.tq[level]; return p.msg ? null : [unit(rec, p.mu - t * p.se), unit(rec, p.mu + t * p.se)];
  }
  function quantile(rec, p, q) { return unit(rec, p.mu + tinv(q, rec.df) * p.se); }
  function chance(rec, p, cost) {
    if (isLog(rec) && cost <= 0) return 0;
    return tcdf(((isLog(rec) ? Math.log(cost) : cost) - p.mu) / p.se, rec.df);
  }

  function score(y, yh, loo) {
    var n = y.length, m = 0, i, sse = 0, sst = 0, ape = 0, in25 = 0, sy = 0, sp = 0, la = 0, miss = 0;
    for (i = 0; i < n; i++) m += y[i] / n;
    for (i = 0; i < n; i++) {
      var e = yh[i] - y[i], a = Math.max(Math.abs(y[i]), 1e-10);
      sse += e * e; sst += (y[i] - m) * (y[i] - m); ape += Math.abs(e) / a / n; if (Math.abs(e) / a <= 0.25) in25++;
      sy += y[i]; sp += yh[i];
      if (loo[i] == null || !isFinite(loo[i])) miss++; else la += Math.abs(loo[i] - y[i]) / a / n;
    }
    return { n: n, r2: sst > 0 ? 1 - sse / sst : null, mape: ape, in25: in25 / n, bias: sy ? sp / sy - 1 : null, loo: miss ? null : la, looMiss: miss };
  }

  function shared(recs) {
    var maps = recs.map(function (r) { var m = {}; r.rows.forEach(function (n, i) { m[n] = i; }); return m; });
    return recs[0].rows.filter(function (n, i) {
      return maps.every(function (m, k) { return n in m && Math.abs(recs[k].y[m[n]] - recs[0].y[i]) <= 1e-9 * Math.abs(recs[0].y[i]); });
    }).map(function (n) { return { name: n, at: maps.map(function (m) { return m[n]; }) }; });
  }

  function slim(r) { return { b: r.b, terms: r.terms, ast: r.ast, sp: r.sp, gap: r.gap, inputs: r.inputs.map(function (i) { return { n: i.n, ln: !!i.ln, t: i.t, tr: i.tr, lv: i.lv }; }) }; }
  var LEVELS = [50, 68, 80, 90, 95];
  var core = { tcdf: tcdf, tinv: tinv, evalAst: evalAst, predict: predict, range: range, quantile: quantile, chance: chance, score: score, shared: shared, inputId: inputId, slim: slim };
  if (typeof module !== "undefined" && module.exports) { core.valid = valid; module.exports = core; return; }

  var MAX = 5;
  var favs = {}, current = {}, loaded = false, keepsNothing = false;
  var st = { slots: {}, primary: null, vals: {}, level: 90, scen: [], budget: null, wi: null, log: false, sort: "new", resp: "", all: false };

  function db() {
    return new Promise(function (res, rej) {
      var r = indexedDB.open("ceres-compare", 1);
      r.onupgradeneeded = function () { r.result.createObjectStore("kept"); };
      r.onsuccess = function () { res(r.result); }; r.onerror = function () { rej(r.error); };
    });
  }
  function tx(mode, fn) {
    return db().then(function (d) {
      return new Promise(function (res, rej) {
        var t = d.transaction("kept", mode), q = fn(t.objectStore("kept"));
        t.oncomplete = function () { d.close(); res(q && q.result); }; t.onerror = t.onabort = function () { d.close(); rej(t.error); };
      });
    });
  }
  var channel = null; try { channel = new BroadcastChannel("ceres-compare"); } catch (e) {   }
  function put(key, v) {
    return tx("readwrite", function (s) { return v == null ? s.delete(key) : s.put(v, key); })
      .then(function () { if (channel && key !== "state") channel.postMessage("changed"); })
      .catch(function () { if (!keepsNothing) { keepsNothing = true; toast("This browser does not let CERES keep favorites. They last until you close this page: use Save to file to keep them.", "warning", 12000); } });
  }
  var stTimer = null;

  var rev = 0, moved = 0, INPUT_FREE = { Favorites: 1, Accuracy: 1, Scorecard: 1 };
  function keepState(inputsOnly) { if (inputsOnly) moved++; else rev++; clearTimeout(stTimer); stTimer = setTimeout(function () { var s = Object.assign({}, st); delete s.scen; put("state", s); }, 400); }
  function keepScen() { rev++; put("scen", st.scen); }
  function load(first) {
    return tx("readonly", function (s) { return s.getAllKeys(); }).then(function (keys) {
      return tx("readonly", function (s) { return s.getAll(); }).then(function (v) {
        favs = {};
        keys.forEach(function (k, i) { if (k.indexOf("fav:") === 0 && valid(v[i])) favs[v[i].key] = v[i]; else if (k === "scen" && Array.isArray(v[i])) st.scen = v[i]; else if (k === "state" && first) Object.assign(st, v[i]); });
      });
    }).catch(function () { }).then(function () { loaded = true; tidy(); refresh(); });
  }
  if (channel) channel.onmessage = function () { load(false); };

  function valid(r) {
    var num = function (a) { return Array.isArray(a) && a.every(function (x) { return x === null || typeof x === "number"; }); };
    var str = function (a) { return typeof a === "string"; };
    return !!r && r.v === 1 && str(r.key) && str(r.name) && str(r.resp) && Array.isArray(r.rows) && num(r.y) && num(r.yh) && num(r.loo) && num(r.b) &&
      r.y.length === r.rows.length && r.yh.length === r.rows.length && r.loo.length === r.rows.length && Array.isArray(r.inputs) &&
      r.inputs.every(function (i) { return i && str(i.n) && Array.isArray(i.v) && (i.t === "cat" ? Array.isArray(i.lv) : typeof i.lo === "number" && typeof i.hi === "number"); }) &&
      Array.isArray(r.W) && r.W.length === r.b.length && r.W.every(num) && (Array.isArray(r.ast) || typeof r.ast === "number" || (Array.isArray(r.terms) && r.terms.length === r.b.length)) &&
      typeof r.s2 === "number" && typeof r.df === "number" && !!r.tq && LEVELS.every(function (l) { return typeof r.tq[l] === "number"; }) && !!r.coefs && Array.isArray(r.coefs.term) &&
      ["est", "p"].every(function (k) { return num(r.coefs[k]) && r.coefs[k].length === r.coefs.term.length; }) && !!r.fit && num([r.fit.r2, r.fit.adj, r.fit.se, r.fit.f].map(function (x) { return x === undefined ? null : x; })) &&
      typeof r.n === "number" && (r.held == null || typeof r.held === "number") && (r.vif == null || typeof r.vif === "number") && (r.excluded == null || Array.isArray(r.excluded)) &&
      r.inputs.every(function (i) { return i.v.length === r.rows.length && (i.t === "cat" ? i.lv.length > 0 && i.lv.every(str) && str(i.med) : typeof i.med === "number"); }) && computes(r);
  }
  function computes(r) { try { var v = {}; r.inputs.forEach(function (i) { v[inputId(i)] = i.med; }); var p = predict(r, v); return typeof (p.msg || p.est) !== "undefined"; } catch (e) { return false; } }

  function chosen() {
    var k = Object.keys(st.slots).filter(function (x) { return favs[x]; }).sort(function (a, b) { return st.slots[a] - st.slots[b]; });
    return k.sort(function (a, b) { return (b === st.primary) - (a === st.primary); }).map(function (x) { return favs[x]; });
  }
  function tidy() {
    Object.keys(st.slots).forEach(function (k) { if (!favs[k]) delete st.slots[k]; });
    if (!st.slots[st.primary]) { var c = Object.keys(st.slots).sort(function (a, b) { return st.slots[a] - st.slots[b]; }); st.primary = c[0] || null; }
    fillMissing();
  }

  var made = {};
  function once(what, recs, dep, fn) {
    var m = made[what]; if (m && m.dep === dep && m.recs.length === recs.length && m.recs.every(function (r, k) { return r === recs[k]; })) return m.val;
    var val = fn(); made[what] = { recs: recs.slice(), dep: dep, val: val }; return val;
  }
  function inputsOf(recs) {
    var by = {}, list = [];
    recs.forEach(function (r) {
      r.inputs.forEach(function (i) {
        var id = inputId(i), e = by[id];
        if (!e) { e = by[id] = { id: id, n: i.n, t: i.t, ln: i.ln, lo: i.lo, hi: i.hi, med: i.med, int: i.int, tr: i.tr, lv: (i.lv || []).slice(), used: [] }; list.push(e); }
        else if (i.t === "num") { e.lo = Math.min(e.lo, i.lo); e.hi = Math.max(e.hi, i.hi); e.int = e.int && i.int; if (i.tr === "log" || i.tr === "loglog") e.tr = i.tr; }
        else i.lv.forEach(function (l) { if (e.lv.indexOf(l) < 0) e.lv.push(l); });
        e.used.push(r);
      });
    });
    return list;
  }
  function fillMissing() { inputsOf(chosen()).forEach(function (i) { var v = st.vals[i.id]; if (v === undefined || (i.t === "cat" ? i.lv.indexOf(v) < 0 : v !== null && typeof v !== "number")) st.vals[i.id] = i.med; }); }
  function compare(key, on) {
    if (!on) { delete st.slots[key]; } else {
      var cur = chosen(), r = favs[key];
      if (cur.length && cur[0].resp !== r.resp) {
        return toast(esc(r.name) + " predicts <b>" + esc(r.resp) + "</b>, and you are comparing CERs for <b>" + esc(cur[0].resp) + "</b>." + act("switch", "Compare " + esc(r.resp) + " instead", key), "warning", 12000);
      }
      if (cur.length >= MAX) return toast("You can compare up to " + MAX + " CERs at once. Take one out first.", "warning");
      for (var s = 1, used = cur.map(function (x) { return st.slots[x.key]; }); used.indexOf(s) >= 0;) s++;
      st.slots[key] = s;
    }
    tidy(); keepState(); refresh(); return true;
  }

  function esc(s) { return String(s == null ? "" : s).replace(/[&<>"']/g, function (c) { return "&#" + c.charCodeAt(0) + ";"; }); }
  function group(s) { var p = s.split("."); p[0] = p[0].replace(/\B(?=(\d{3})+(?!\d))/g, ","); return p.join("."); }
  function plain(v, d) { var s = Number(v.toPrecision(d)); return Math.abs(s) >= 1e15 || (s !== 0 && Math.abs(s) < 1e-6) ? s.toExponential(2) : String(s).indexOf("e") < 0 ? String(s) : s.toFixed(12).replace(/0+$/, ""); }
  function num(v) { return v == null || !isFinite(v) ? "\u2014" : Math.abs(v) >= 1000 ? (Math.abs(v) < 1e15 ? group(String(Math.round(v))) : v.toExponential(3)) : plain(v, 4).replace("-", "\u2212"); }
  function pct(v, sign) { if (v == null || !isFinite(v)) return "\u2014"; var s = (Math.abs(v) * 100).toFixed(Math.abs(v) >= 9.995 ? 0 : 1); return (+s === 0 ? "" : v < 0 ? "\u2212" : sign ? "+" : "") + group(s) + "%"; }
  function pval(p) { return p == null || !isFinite(p) ? "\u2014" : p < 0.001 ? "< 0.001" : p > 0.05 && p < 0.0505 ? p.toFixed(4) : p.toFixed(3); }
  function many(n, w) { return n + " " + w + (n === 1 ? "" : "s"); }
  function list(a) { return a.length < 2 ? a.join("") : a.slice(0, -1).join(", ") + " and " + a[a.length - 1]; }
  function dot(r) { return '<i class="c-cc-dot" style="--cc:var(--cc-' + st.slots[r.key] + ')"></i>'; }
  function act(what, label, arg) { return ' <button type="button" class="c-cc-link" data-cc="' + what + '"' + (arg != null ? ' data-arg="' + esc(arg) + '"' : "") + ">" + label + "</button>"; }
  function ago(ms) { var d = new Date(ms); return isNaN(d) ? "" : d.toLocaleDateString(undefined, { year: "numeric", month: "short", day: "numeric" }); }
  function kindOf(r) { return r.type + (r.eq_name ? " \u00b7 " + r.eq_name : "") + " \u00b7 " + (r.error === "OLS" ? "OLS" : r.error); }
  function toast(html, type, ms) { if (window.Shiny && Shiny.notifications) Shiny.notifications.show({ id: "cc-toast", html: '<span class="c-cc-toast">' + html + "</span>", type: type || "message", duration: ms || 6000 }); }
  function card(title, sub, body, cls, right) {
    return '<section class="c-cc-card ' + (cls || "") + '">' + (title ? '<div class="c-cc-cardhead"><div><h4>' + title + "</h4>" + (sub ? "<p>" + sub + "</p>" : "") + "</div>" + (right || "") + "</div>" : "") + body + "</section>";
  }
  function table(head, rows, cls) {
    return '<div class="c-cc-scroll"><table class="c-cc-table ' + (cls || "") + '"><thead><tr>' + head.map(function (h) { return "<th>" + h + "</th>"; }).join("") + "</tr></thead><tbody>" +
      rows.map(function (r) { var c = r.cls ? ' class="' + r.cls + '"' : ""; return "<tr" + c + ">" + (r.cells || r).map(function (x) { return "<td>" + x + "</td>"; }).join("") + "</tr>"; }).join("") + "</tbody></table></div>";
  }
  function legend(recs, extra) { return '<div class="c-cc-legend">' + recs.map(function (r) { return "<span>" + dot(r) + esc(r.name) + (r.key === st.primary ? " (primary)" : "") + "</span>"; }).join("") + (extra || "") + "</div>"; }

  function ticks(lo, hi, n) {
    var raw = (hi - lo) / (n || 5), p = Math.pow(10, Math.floor(Math.log10(raw))), s = [1, 2, 5, 10].map(function (k) { return k * p; }).filter(function (k) { return k >= raw * 0.999; })[0], t = [];
    for (var v = Math.ceil(lo / s - 1e-9) * s; v <= hi + s * 1e-9 && v + s > v; v += s) t.push(Math.abs(v) < s * 1e-9 ? 0 : v);
    return t;
  }
  function logTicks(lo, hi) {
    var all = [], few = hi / lo > 300 ? [1] : hi / lo > 30 ? [1, 3] : [1, 2, 5];
    for (var e = Math.floor(Math.log10(lo)); e <= Math.ceil(Math.log10(hi)); e++) few.forEach(function (k) { var v = k * Math.pow(10, e); if (v >= lo * 0.999 && v <= hi * 1.001) all.push(v); });
    return all.length > 1 ? all : ticks(lo, hi, 4);
  }
  function short(v) { var a = Math.abs(v); return a >= 1e9 ? plain(v / 1e9, 3) + "B" : a >= 1e6 ? plain(v / 1e6, 3) + "M" : a >= 1e4 ? plain(v / 1e3, 3) + "k" : num(v); }

  var hovers = {}, hoverN = 0;
  function chart(w, h, x, y, opt, body) {
    var L = 56, R = 14, T = opt.ylab ? 26 : 12, B = 44, lx = opt.logx, ly = opt.logy;
    var f = function (d, a, b, lg) { var p = lg ? Math.log(d[0]) : d[0], q = lg ? Math.log(d[1]) : d[1]; return function (v) { return a + ((lg ? Math.log(v) : v) - p) / (q - p || 1) * (b - a); }; };
    var X = f(x, L, w - R, lx), Y = f(y, h - B, T, ly), box = { l: L, r: w - R, t: T, b: h - B };
    var xt = opt.xt || (lx ? logTicks(x[0], x[1]) : ticks(x[0], x[1], w < 420 ? 4 : 6)), yt = opt.yt || (ly ? logTicks(y[0], y[1]) : ticks(y[0], y[1], 5));
    var top = opt.ylab ? '<text class="t" x="' + (L - 46) + '" y="12">' + esc(opt.ylab) + "</text>" : "";
    var s = '<svg class="c-cc-svg" width="' + w + '" height="' + h + '" viewBox="0 0 ' + w + " " + h + '" role="img" aria-label="' + esc(opt.label) + '">' + top;
    yt.forEach(function (v) { s += '<line class="g" x1="' + L + '" x2="' + (w - R) + '" y1="' + Y(v) + '" y2="' + Y(v) + '"/><text x="' + (L - 8) + '" y="' + (Y(v) + 4) + '" text-anchor="end">' + (opt.yfmt || short)(v) + "</text>"; });
    xt.forEach(function (v) { s += '<text x="' + X(v) + '" y="' + (h - B + 18) + '" text-anchor="middle">' + short(v) + "</text>"; });
    s += '<text class="t" x="' + (L + w - R) / 2 + '" y="' + (h - 6) + '" text-anchor="middle">' + esc(opt.xlab) + "</text>" + body(X, Y, box);
    if (opt.hover) {
      var id = "h" + (++hoverN), inv = function (px) { var u = (px - L) / (w - R - L); return lx ? Math.exp(Math.log(x[0]) + u * (Math.log(x[1]) - Math.log(x[0]))) : x[0] + u * (x[1] - x[0]); };
      hovers[id] = function (px) { return opt.hover(inv(px)); };
      s += '<line class="cross" x1="0" x2="0" y1="' + T + '" y2="' + (h - B) + '" visibility="hidden"/><rect class="hit" data-hover="' + id + '" x="' + L + '" y="' + T + '" width="' + (w - R - L) + '" height="' + (h - B - T) + '"/>';
    }
    return s + "</svg>";
  }
  function path(pts) { var up = true; return pts.map(function (p) { if (!isFinite(p[0]) || !isFinite(p[1])) { up = true; return ""; } var s = (up ? "M" : "L") + p[0].toFixed(1) + " " + p[1].toFixed(1); up = false; return s; }).join(""); }
  function tipRow(r, v) { return "<div>" + dot(r) + "<b>" + v + "</b> " + esc(r.name) + "</div>"; }
  function spread(a) { var lo = Infinity, hi = -Infinity; a.forEach(function (v) { if (isFinite(v)) { if (v < lo) lo = v; if (v > hi) hi = v; } }); return [lo, hi]; }

  var CLOUD = 800;
  function cloud(pts, cls, style) {
    var seen = new Set(), d = "";
    pts.forEach(function (p) { var x = Math.round(p[0] * 2) / 2, y = Math.round(p[1] * 2) / 2, k = x * 1e5 + y; if (x === x && y === y && !seen.has(k)) { seen.add(k); d += "M" + x + " " + y + "h0"; } });
    return '<path class="cloud ' + cls + '"' + (style ? ' style="' + style + '"' : "") + ' d="' + d + '"/>';
  }

  function stepFor(i) {
    var raw = (i.hi - i.lo) / 200, p = Math.pow(10, Math.floor(Math.log10(raw))), s = p * [1, 2, 5, 10].filter(function (k) { return k * p >= raw * (1 - 1e-9); })[0];
    return i.int ? Math.max(1, s) : s;
  }
  function programs(recs) { return once("programs", recs, "", function () {
    var by = {};
    recs.forEach(function (r) {
      if (r.dataset !== recs[0].dataset) return;
      r.rows.forEach(function (n, k) { var e = by[n] || (by[n] = { name: n, x: {}, y: r.y[k] }); r.inputs.forEach(function (i) { e.x[inputId(i)] = i.v[k]; }); });
    });
    return Object.keys(by).map(function (k) { return by[k]; });
  }); }

  function fromList(recs) { return once("list", recs, "", function () { return programs(recs).map(function (p) { return '<option value="' + esc(p.name) + '">' + esc(p.name) + "</option>"; }).join(""); }); }
  function fillFrom() { var e = document.getElementById("cc_from"); if (e && e.dataset.more) { delete e.dataset.more; e.insertAdjacentHTML("beforeend", fromList(chosen())); } }
  function sideHtml() {
    var recs = chosen();
    if (!recs.length) return '<div class="c-sec"><span>Compare</span></div><p class="c-cc-hint">Pick favorites to compare and their inputs appear here.</p>';
    var s = '<div class="c-sec"><span>Predicting ' + esc(recs[0].resp) + '</span></div><div class="c-cc-picked">' + recs.map(function (r) {
      var p = r.key === st.primary;
      return '<div class="c-cc-pick' + (p ? " is-primary" : "") + '">' + dot(r) + '<span class="n">' + esc(r.name) + "</span>" + (p ? '<span class="c-cc-tag">Primary</span>' : act("primary", "Make primary", r.key)) + "</div>";
    }).join("") + "</div>";
    s += '<div class="c-sec"><span>Inputs</span></div><label class="c-cc-lab" for="cc_from">Fill in from a program</label><select id="cc_from" class="form-select" data-cc-from' + (programs(recs).length > 300 ? ' data-more="1"' : "") + '><option value="">Choose a program\u2026</option><option value="\u0001median">Median program</option>' +
      (programs(recs).length > 300 ? "" : fromList(recs)) + "</select>";
    inputsOf(recs).forEach(function (i, k) {
      var id = "cc_in_" + k, dots = '<span class="c-cc-users" title="Used by ' + esc(list(i.used.map(function (r) { return r.name; }))) + '">' + i.used.map(dot).join("") + "</span>";
      if (i.t === "cat")
        s += '<div class="c-cc-in"><div class="h"><label for="' + id + '">' + esc(i.id) + "</label>" + dots + '</div><select id="' + id + '" class="form-select" data-cc-in="' + esc(i.id) + '">' +
          i.lv.map(function (l) { return '<option value="' + esc(l) + '"' + (l === st.vals[i.id] ? " selected" : "") + ">" + esc(l) + "</option>"; }).join("") + "</select></div>";
      else {
        var v = st.vals[i.id], sp = stepFor(i), lo = Math.ceil(i.lo / sp - 1e-9) * sp, hi = Math.floor(i.hi / sp + 1e-9) * sp, d = Math.max(0, -Math.floor(Math.log10(sp) + 1e-9));
        s += '<div class="c-cc-in" data-lo="' + i.lo + '" data-hi="' + i.hi + '"><div class="h"><label for="' + id + '">' + esc(i.id) + "</label>" + dots + '</div><input id="' + id + '" type="number" step="any" class="form-control" data-cc-in="' + esc(i.id) + '" value="' + (v == null ? "" : esc(v)) + '">' +
          (i.hi > i.lo ? '<input type="range" aria-label="' + esc(i.id) + '" data-cc-range="' + esc(i.id) + '" min="' + lo.toFixed(d) + '" max="' + hi.toFixed(d) + '" step="' + sp.toFixed(d) + '" value="' + (v == null ? lo : v) + '">' : "") +
          '<small><span class="w">Outside the data: </span><span class="o">Data: </span>' + num(i.lo) + " to " + num(i.hi) + "</small></div>";
      }
    });
    return s + '<div class="c-sec"><span>Range</span></div><label class="c-cc-lab" for="cc_level">Prediction range</label><select id="cc_level" class="form-select" data-cc-level>' +
      LEVELS.map(function (l) { return '<option value="' + l + '"' + (l === st.level ? " selected" : "") + ">" + l + "%</option>"; }).join("") + "</select>" +
      '<button type="button" class="btn btn-default c-cc-wide" data-cc="scenario">Save as a scenario</button>';
  }
  function markOutside() { document.querySelectorAll("#cc_side .c-cc-in[data-lo]").forEach(function (f) { var b = f.querySelector("[data-cc-in]"), v = b.value === "" ? NaN : +b.value; f.classList.toggle("is-out", v < +f.dataset.lo || v > +f.dataset.hi); }); }

  function now(recs, vals) { return recs.map(function (r) { var p = predict(r, vals || st.vals); return { r: r, p: p, ok: !p.msg, pi: range(r, p, st.level) }; }); }
  function family(res) { var e = res.filter(function (x) { return x.ok; }).map(function (x) { return x.p.est; }); return e.length ? { lo: Math.min.apply(null, e), hi: Math.max.apply(null, e), n: e.length } : null; }
  function needs(n) {
    var c = chosen().length; if (c >= n) return null;
    var f = Object.keys(favs).length;
    return empty(f < n ? (f ? "Add another favorite to compare" : "No favorite CERs yet") : "Pick CERs to compare",
      f < n ? steps() : "Turn on Compare for " + (n > 1 ? "two or more" : "one or more") + " of your favorites." + act("goto", "Open Favorites", "Favorites"));
  }
  function steps() { return '<ol class="c-cc-steps"><li>In <b>CER Generation</b>, run a Log Linear, Linear or Non-Linear model.</li><li>Click a row to open its model.</li><li>Press <b><i class="c-cc-star"></i> Add to favorites</b>.</li></ol><p>Favorites stay in this browser on this computer, also after you close CERES or load other data.</p>'; }
  function empty(title, body) { return '<div class="c-cc-empty"><div class="c-cc-bigstar"></div><h4>' + title + "</h4>" + (body.charAt(0) === "<" ? body : "<p>" + body + "</p>") + "</div>"; }
  function own(r) { return r._s || Object.defineProperty(r, "_s", { value: score(r.y, r.yh, r.loo), enumerable: false })._s; }

  function basis(recs) { return once("basis", recs, "", function () {
    var com = recs.length > 1 ? shared(recs) : [], same = recs.every(function (r) { return r.n === recs[0].n; }) && com.length === recs[0].n;
    var fair = recs.length < 2 || com.length >= 3;
    var rows = fair && recs.length > 1 ? com : null, pick = function (r, k, f) { return rows ? rows.map(function (x) { return r[f][x.at[k]]; }) : r[f]; };
    return {
      fair: fair, rows: rows, s: recs.map(function (r, k) { return score(pick(r, k, "y"), pick(r, k, "yh"), pick(r, k, "loo")); }),
      note: recs.length < 2 ? "On its " + many(recs[0].n, "program") + "." : !fair ? "These CERs share fewer than 3 programs, so each is scored on its own and no best is marked."
        : same ? "All on the same " + many(com.length, "program") + "." : "Scored on the " + many(com.length, "program") + " that every CER here was fitted on."
    };
  }); }

  var panes = {
    Favorites: {
      html: function () {
        var all = Object.keys(favs).map(function (k) { return favs[k]; });
        var file = '<button type="button" class="btn btn-default" data-cc="import">Open file</button>';
        if (!all.length) return empty("No favorite CERs yet", steps() + '<p class="c-cc-gap">Have a favorites file from someone else? ' + file + "</p>");
        var resps = all.map(function (r) { return r.resp; }).filter(function (v, i, a) { return a.indexOf(v) === i; }).sort();
        if (resps.indexOf(st.resp) < 0) st.resp = "";
        var opt = function (v, l, s) { return '<option value="' + esc(v) + '"' + (v === s ? " selected" : "") + ">" + esc(l) + "</option>"; };
        var show = all.filter(function (r) { return !st.resp || r.resp === st.resp; });
        show.sort(st.sort === "name" ? function (a, b) { return a.name.localeCompare(b.name); } : st.sort === "err" ? function (a, b) { return own(a).mape - own(b).mape; } : function (a, b) { return b.at - a.at; });
        var s = '<div class="c-cc-bar"><label>Predicting <select class="form-select" data-cc-set="resp">' + opt("", "Everything", st.resp) + resps.map(function (r) { return opt(r, r, st.resp); }).join("") + "</select></label>" +
          '<label>Sort by <select class="form-select" data-cc-set="sort">' + opt("new", "Newest first", st.sort) + opt("name", "Name", st.sort) + opt("err", "Lowest average error", st.sort) + "</select></label>" +
          '<span class="sp"></span><span class="files"><button type="button" class="btn btn-default" data-cc="export">Save to file</button>' + file + "</span></div>";
        s += '<div class="c-cc-cards">' + show.map(function (r) {
          var on = !!st.slots[r.key], m = own(r), p = r.key === st.primary;
          var fact = function (l, v) { return "<div><span>" + l + "</span><b>" + v + "</b></div>"; };
          return '<article class="c-cc-fav' + (on ? " is-on" : "") + '"' + (on ? ' style="--cc:var(--cc-' + st.slots[r.key] + ')"' : "") + ">" +
            '<div class="who"><textarea class="name" rows="1" aria-label="Name" maxlength="80" data-cc-name="' + esc(r.key) + '">' + esc(r.name) + "</textarea>" +
            '<p class="sub">' + esc(kindOf(r)) + " \u00b7 Predicts <b>" + esc(r.resp) + "</b>" + (r.dataset ? " from " + esc(r.dataset) : "") + (r.held ? ", " + r.held + " held out" : "") + (r.excluded ? ", " + r.excluded.length + " excluded in CER Tuning" : "") + "</p></div>" +
            '<div class="facts">' + fact("Programs", r.n) + fact("Inputs", used(r)) + fact("R\u00b2", m.r2 == null ? "\u2014" : m.r2.toFixed(3)) + fact("Avg. error", pct(m.mape)) + "</div>" +
            '<div class="pick"><button type="button" class="c-cc-switch" role="switch" aria-checked="' + on + '" data-cc="compare" data-arg="' + esc(r.key) + '"><i></i>Compare</button>' +
            (on ? (p ? '<span class="c-cc-tag">Primary</span>' : act("primary", "Make primary", r.key)) : "") + "</div>" +
            '<button type="button" class="c-cc-starbtn" data-cc="unfav" data-arg="' + esc(r.key) + '" title="Remove from favorites" aria-label="Remove from favorites"><i class="c-cc-star"></i></button>' +
            '<div class="eq">' + tex(r) + "</div>" + (r.warn ? '<p class="wide c-cc-warn">' + esc(r.warn) + "</p>" : "") + (r.note ? '<p class="wide sub">' + esc(r.note) + "</p>" : "") +
            '<div class="foot"><textarea rows="1" maxlength="600" placeholder="Add a note" aria-label="Note" data-cc-note="' + esc(r.key) + '">' + esc(r.memo || "") + "</textarea>" + '<span class="when">' + ago(r.at) + "</span></div></article>";
        }).join("") + "</div>";
        return s + '<p class="c-cc-foot">R\u00b2 and average error are in the units of the response, so Log Linear and Linear CERs read the same way. Favorites hold the programs\u2019 names and costs, and stay in this browser on this computer. Save to file makes a copy to back up or share.</p>';
      }
    },

    Estimates: {
      html: function (w) {
        var no = needs(1); if (no) return no;
        var recs = chosen(), res = now(recs), a = res[0], f = family(res), resp = esc(recs[0].resp);
        var head = '<div class="c-cc-hero"><div><span class="k">' + dot(a.r) + "Primary: " + esc(a.r.name) + '</span><div class="big">' + (a.ok ? num(a.p.est) : "\u2014") + "</div>" +
          (a.ok ? "<p>" + st.level + "% range <b>" + num(a.pi[0]) + "</b> to <b>" + num(a.pi[1]) + "</b></p>" : '<p class="c-cc-warn">' + esc(a.p.msg) + "</p>") + "</div>";
        if (recs.length > 1 && f) {
          var agree = a.ok ? res.slice(1).filter(function (x) { return x.ok; }) : [], inside = agree.filter(function (x) { return x.p.est >= a.pi[0] && x.p.est <= a.pi[1]; }).length;
          head += '<div><span class="k">Low to high across ' + many(f.n, "CER") + '</span><div class="big">' + num(f.lo) + " \u2013 " + num(f.hi) + "</div><p>" +
            (a.ok && a.p.est > 0 ? "Spread " + pct((f.hi - f.lo) / Math.abs(a.p.est)) + " of the primary, which is " + (f.lo === f.hi ? "the same" : a.p.est === f.lo ? "the lowest" : a.p.est === f.hi ? "the highest" : "inside the range") + "." : "") + "</p></div>" +
            (agree.length ? '<div><span class="k">Do they agree?</span><div class="big">' + inside + " of " + agree.length + "</div><p>of the other estimates fall inside the primary\u2019s " + st.level + "% range.</p></div>" : "");
        }
        head += "</div>";
        var ok = res.filter(function (x) { return x.ok; }), d = ok.length ? spread([].concat.apply([], ok.map(function (x) { return [x.pi[0], x.pi[1], x.p.est]; }))) : [0, 1];
        var lg = ok.length && d[0] > 0 && d[1] / d[0] > 12, g = function (v) { return lg ? Math.log(v) : v; }, a0 = g(d[0]), a1 = g(d[1]), at = function (v) { return Math.max(0, Math.min(100, 2 + 96 * (g(v) - a0) / (a1 - a0 || 1))); };
        var tk = !ok.length ? [] : lg ? logTicks(d[0], d[1]) : ticks(d[0], d[1], w < 700 ? 3 : 6);
        var rows = res.map(function (x) {
          var pr = x.r.key === st.primary;
          return '<div class="c-cc-row' + (pr ? " is-primary" : "") + '"><div class="who"><b>' + dot(x.r) + esc(x.r.name) + "</b><small>" + esc(kindOf(x.r)) + ", " + many(used(x.r), "input") + "</small>" +
            (x.ok && x.p.out.length ? '<small class="c-cc-warn">Outside its data: ' + esc(list(x.p.out)) + "</small>" : "") + (x.r.warn ? '<small class="c-cc-warn">' + esc(x.r.warn) + "</small>" : "") + "</div>" +
            (x.ok ? '<div class="strip" data-tip="' + esc("<b>" + esc(x.r.name) + "</b><div>Estimate " + num(x.p.est) + "</div><div>" + st.level + "% range " + num(x.pi[0]) + " to " + num(x.pi[1]) + "</div>") + '">' +
              (f && recs.length > 1 ? '<i class="band" style="left:' + at(f.lo) + "%;width:" + (at(f.hi) - at(f.lo)) + '%"></i>' : "") +
              '<i class="pi" style="--cc:var(--cc-' + st.slots[x.r.key] + ");left:" + at(x.pi[0]) + "%;width:" + (at(x.pi[1]) - at(x.pi[0])) + '%"></i><i class="pt" style="--cc:var(--cc-' + st.slots[x.r.key] + ");left:" + at(x.p.est) + '%"></i></div>' +
              '<div class="val"><b>' + num(x.p.est) + "</b><small>" + (pr ? "primary" : a.ok && a.p.est > 0 ? pct(x.p.est / a.p.est - 1, true) + " vs primary" : "") + "</small></div>" : '<div class="none">' + esc(x.p.msg) + "</div><div></div>") + "</div>";
        }).join("");
        var axis = '<div class="c-cc-row c-cc-axis"><div></div><div class="strip">' + tk.map(function (t) { return '<span style="left:' + at(t) + '%">' + short(t) + "</span>"; }).join("") + "</div><div></div></div>";
        var s = head + card("Estimates side by side", "Dot: the estimate. Line: that CER\u2019s own " + st.level + "% prediction range." + (recs.length > 1 ? " Shaded: low to high." : "") + (lg ? " Log scale." : ""), '<div class="c-cc-rows">' + rows + axis + "</div>", "", '<div class="c-cc-switches"><button type="button" class="btn btn-default" data-cc="copysum">Copy summary</button><button type="button" class="btn btn-default" data-cc="excel">Excel workbook</button></div>');
        return s + nearest(recs, resp) + '<p class="c-cc-foot">A Log Linear estimate is the median, as on the Predictions tab. Ranges are prediction ranges for one new program.</p>';
      }
    },

    "What If": {
      html: function (w) {
        var no = needs(1); if (no) return no;
        var recs = chosen(), ins = inputsOf(recs), i = ins.filter(function (x) { return x.id === st.wi; })[0] || ins[0];
        if (!i) return empty("Nothing to change", "These CERs have no inputs.");
        st.wi = i.id;
        var chips = '<div class="c-cc-chips" role="group" aria-label="Input to change">' + ins.map(function (x) { return '<button type="button" aria-pressed="' + (x.id === i.id) + '" data-cc="wi" data-arg="' + esc(x.id) + '">' + esc(x.id) + "</button>"; }).join("") + "</div>";
        var with_ = function (v) { var o = Object.assign({}, st.vals); o[i.id] = v; return o; };
        var uses = recs.filter(function (r) { return i.used.indexOf(r) >= 0; }), flat = recs.filter(function (r) { return i.used.indexOf(r) < 0; }), body, resp = recs[0].resp;
        var log = st.log && i.t === "num" && i.lo > 0;
        if (i.t === "cat") {
          var lv = i.lv.map(function (l) { return { l: l, res: now(recs, with_(l)) }; });
          body = table([esc(i.id)].concat(recs.map(function (r) { return dot(r) + esc(r.name); })), lv.map(function (x) {
            return { cls: x.l === st.vals[i.id] ? "is-now" : "", cells: [esc(x.l) + (x.l === st.vals[i.id] ? ' <span class="c-cc-tag">Your input</span>' : "")].concat(x.res.map(function (y) { return y.ok ? num(y.p.est) : "\u2014"; })) };
          }));
        } else {
          var pr = programs(recs).filter(function (p) { return typeof p.x[i.id] === "number"; }), v0 = st.vals[i.id], span = i.hi - i.lo;
          var x = log ? [i.lo / 1.25, i.hi * 1.25] : [i.lo - span * 0.05, i.hi + span * 0.12];
          if (typeof v0 === "number") { if (v0 > x[1]) x[1] = v0 * 1.05; if (v0 < x[0] && (!log || v0 > 0)) x[0] = log ? v0 / 1.05 : v0 - span * 0.03; }
          if (i.tr === "log" || i.tr === "loglog") x[0] = Math.max(x[0], Math.min(i.lo, x[1] / 1e6), 1e-12);
          if (i.tr === "log1p") x[0] = Math.max(x[0], 0);
          var N = 70, grid = Array.from({ length: N + 1 }, function (_, k) { return log ? Math.exp(Math.log(x[0]) + k / N * (Math.log(x[1]) - Math.log(x[0]))) : x[0] + k / N * (x[1] - x[0]); });
          var lines = recs.map(function (r) { return grid.map(function (g) { var p = predict(r, with_(g)); return p.msg ? NaN : p.est; }); });
          var pr0 = recs[0], band = st.band ? grid.map(function (g) { var p = predict(pr0, with_(g)); return range(pr0, p, st.level) || [NaN, NaN]; }) : [];
          var ys = spread([].concat.apply([], lines.concat(log ? [] : band)).concat(pr.map(function (p) { return p.y; }))); if (!isFinite(ys[0])) ys = [0, 1];
          var ly = log && ys[0] > 0, y = ly ? [ys[0] / 1.15, ys[1] * 1.15] : [Math.min(0, ys[0]), ys[1] * 1.05];
          body = chart(w - 40, 390, x, y, {
            logx: log, logy: ly, label: "Estimate against " + i.id, xlab: i.id, ylab: resp, hover: function (v) {
              return "<b>" + esc(i.id) + " " + num(v) + "</b>" + recs.map(function (r) { var p = predict(r, with_(v)); return tipRow(r, p.msg ? "\u2014" : num(p.est)); }).join("");
            }
          }, function (X, Y, b) {
            var s = "";
            if (X(i.lo) > b.l) s += '<rect class="nodata" x="' + b.l + '" y="' + b.t + '" width="' + (X(i.lo) - b.l) + '" height="' + (b.b - b.t) + '"/>';
            if (X(i.hi) < b.r) s += '<rect class="nodata" x="' + X(i.hi) + '" y="' + b.t + '" width="' + (b.r - X(i.hi)) + '" height="' + (b.b - b.t) + '"/><text x="' + (b.r - 6) + '" y="' + (b.t + 14) + '" text-anchor="end">no data</text>';
            if (st.band) {
              var bp = band.map(function (q, j) { return [X(grid[j]), Y(ly ? Math.max(q[0], y[0]) : q[0]), Y(q[1])]; }).filter(function (q) { return isFinite(q[1]) && isFinite(q[2]); });
              if (bp.length > 1) s += '<path class="bandp" style="fill:var(--cc-' + st.slots[pr0.key] + ')" d="' + path(bp.map(function (q) { return [q[0], q[2]]; })) + bp.slice().reverse().map(function (q) { return "L" + q[0].toFixed(1) + " " + q[1].toFixed(1); }).join("") + 'Z"/>';
            }
            if (pr.length > CLOUD) s += once("cloud", recs, [i.id, w, x, y, log].join(), function () { return cloud(pr.filter(function (p) { return !ly || p.y > 0; }).map(function (p) { return [X(p.x[i.id]), Y(p.y)]; }), "is-prog"); });
            else pr.forEach(function (p) { if (!ly || p.y > 0) s += '<circle class="prog" r="3.5" cx="' + X(p.x[i.id]).toFixed(1) + '" cy="' + Y(p.y).toFixed(1) + '"/>'; });
            if (typeof v0 === "number" && (!log || v0 > 0)) s += '<line class="you" x1="' + X(v0) + '" x2="' + X(v0) + '" y1="' + b.t + '" y2="' + b.b + '"/><text x="' + (X(v0) + (X(v0) > b.r - 80 ? -6 : 6)) + '" y="' + (b.b - 8) + '"' + (X(v0) > b.r - 80 ? ' text-anchor="end"' : "") + ">your input</text>";
            recs.map(function (r, k) { return k; }).reverse().forEach(function (k) { s += '<path class="ln' + (k ? "" : " is-primary") + '" style="stroke:var(--cc-' + st.slots[recs[k].key] + ')" d="' + path(lines[k].map(function (v, j) { return [X(grid[j]), !ly || v > 0 ? Y(v) : NaN]; })) + '"/>'; });
            return s;
          }) + legend(recs, '<span><i class="c-cc-dot is-prog"></i>Programs in the data</span>');
        }
        var note = flat.length ? '<p class="c-cc-foot">Flat because ' + (flat.length === 1 ? "it does" : "they do") + " not use " + esc(i.id) + ": " + esc(list(flat.map(function (r) { return r.name; }))) + ".</p>" : "";
        return card("What if this input changes?", "Every other input stays at your value.", chips + body + note, "", i.t !== "num" ? "" : '<div class="c-cc-switches">' + flip("band", "Primary\u2019s " + st.level + "% range", st.band) + (i.lo > 0 ? logSwitch() : "") + "</div>") + sensitivity(recs, ins) + swing(recs, ins);
      }
    },

    Uncertainty: {
      html: function (w) {
        var no = needs(1); if (no) return no;
        var recs = chosen(), res = now(recs).filter(function (x) { return x.ok; }), f = family(res);
        if (!f) return card("How likely is each cost?", "", '<p class="c-cc-warn">' + esc(predict(recs[0], st.vals).msg) + "</p>");
        if (!isFinite(st.budget) || st.budget === null) { var b0 = quantile(res[0].r, res[0].p, 0.7), m = Math.pow(10, Math.floor(Math.log10(Math.abs(b0) || 1)) - 1); st.budget = Number((Math.round(b0 / m) * m).toPrecision(6)); }
        var qs = [0.01, 0.02, 0.03, 0.05, 0.075, 0.1, 0.15, 0.2, 0.25, 0.3, 0.35, 0.4, 0.45, 0.5, 0.55, 0.6, 0.65, 0.7, 0.75, 0.8, 0.85, 0.9, 0.925, 0.95, 0.97, 0.98, 0.99];
        var x = [Math.min.apply(null, res.map(function (r) { return quantile(r.r, r.p, 0.01); })), Math.max.apply(null, res.map(function (r) { return quantile(r.r, r.p, 0.95); }))];
        if (st.budget > x[1] && st.budget < x[1] * 3) x[1] = st.budget * 1.05;
        var p100 = function (v) { return Math.round(v * 100) + "%"; };
        var top = '<div class="c-cc-budget"><label for="cc_budget">If the budget is</label><input id="cc_budget" type="number" step="any" class="form-control" data-cc-budget value="' + st.budget + '"><span>the chance of finishing at or below it is</span></div>' +
          '<div class="c-cc-tiles" id="cc_tiles">' + tiles(res) + "</div>";
        var svg = chart(w - 40, 390, x, [0, 1], {
          label: "Chance of each cost", xlab: recs[0].resp, ylab: "Chance at or below", yt: [0, 0.2, 0.4, 0.5, 0.6, 0.8, 1], yfmt: p100,
          hover: function (v) { return "<b>At or below " + num(v) + "</b>" + res.map(function (r) { return tipRow(r.r, p100(chance(r.r, r.p, v))); }).join(""); }
        }, function (X, Y, b) {
          var s = '<line class="you" id="cc_bline" x1="' + X(st.budget) + '" x2="' + X(st.budget) + '" y1="' + b.t + '" y2="' + b.b + '"' + (st.budget < x[0] || st.budget > x[1] ? ' visibility="hidden"' : "") + "/>";
          res.slice().reverse().forEach(function (r) { s += '<path class="ln' + (r.r.key === st.primary ? " is-primary" : "") + '" style="stroke:var(--cc-' + st.slots[r.r.key] + ')" d="' + path(qs.map(function (q) { return [quantile(r.r, r.p, q), q]; }).filter(function (p) { return p[0] <= x[1] && p[0] >= x[0]; }).map(function (p) { return [X(p[0]), Y(p[1])]; })) + '"/>'; });
          return s;
        });
        var show = [0.1, 0.3, 0.5, 0.7, 0.8, 0.9];
        return card("How likely is each cost?", "Read up from a cost to the curve: the height is the chance of coming in at or below it. A steeper curve is a surer estimate.", top + svg + legend(res.map(function (r) { return r.r; }), '<span><i class="c-cc-dash"></i>Your budget</span>')) +
          card("Cost at each confidence level", "The cost that each CER expects not to exceed, this often.", table(["CER"].concat(show.map(p100)), res.map(function (r) { return { cls: r.r.key === st.primary ? "is-primary" : "", cells: [dot(r.r) + esc(r.r.name)].concat(show.map(function (q) { return num(quantile(r.r, r.p, q)); })) }; }))) +
          '<p class="c-cc-foot">From each CER\u2019s own prediction range: what its equation leaves unexplained, and how well the data pins the equation down. It does not include uncertainty in your inputs, or other sources of risk.</p>';
      }
    },

    Accuracy: {
      html: function (w) {
        var no = needs(1); if (no) return no;
        var recs = chosen(), b = basis(recs), resp = recs[0].resp;
        var pts = once("pts", recs, "", function () { return recs.map(function (r, k) { return b.rows ? b.rows.map(function (x) { return { n: x.name, y: r.y[x.at[k]], p: r.yh[x.at[k]] }; }) : r.rows.map(function (n, j) { return { n: n, y: r.y[j], p: r.yh[j] }; }); }); });
        var d = once("span", recs, "", function () { var a = []; pts.forEach(function (p) { p.forEach(function (q) { a.push(q.y, q.p); }); }); return spread(a); }), lg = st.log && d[0] > 0;
        var dom = lg ? [d[0] / 1.15, d[1] * 1.15] : [Math.min(0, d[0]), d[1] * 1.05], plots;
        var over = overlaid(recs), one = function (ks, ww, hh) {
          return '<div class="c-cc-mini">' + (over ? "" : "<b>" + dot(recs[ks[0]]) + esc(recs[ks[0]].name) + "</b>") + chart(ww, hh, dom, dom, { logx: lg, logy: lg, label: "Actual against predicted, " + list(ks.map(function (k) { return recs[k].name; })), xlab: "Predicted " + resp, ylab: "Actual " + resp }, function (X, Y, box) {
            var tip = function (r, q) { return "<b>" + esc(q.n) + "</b>" + (over ? "<div>" + dot(r) + esc(r.name) + "</div>" : "") + "<div>Actual " + num(q.y) + "</div><div>Predicted " + num(q.p) + " (" + pct(q.p / q.y - 1, true) + ")</div>"; };
            var dots = pts[0].length * recs.length > CLOUD ? far(recs, pts, ks, X, Y, box, tip) : null;
            return '<line class="ref" x1="' + X(dom[0]) + '" y1="' + Y(dom[0]) + '" x2="' + X(dom[1]) + '" y2="' + Y(dom[1]) + '"/>' + (dots || ks.slice().reverse().map(function (k) { var r = recs[k]; return pts[k].map(function (q) {
              return '<circle class="pt" data-prog="' + esc(q.n) + '" r="4.5" style="fill:var(--cc-' + st.slots[r.key] + ')" cx="' + X(q.p).toFixed(1) + '" cy="' + Y(q.y).toFixed(1) + '" data-tip="' + esc(tip(r, q)) + '"/>';
            }).join(""); }).join(""));
          }) + "</div>";
        };
        var cols = over || recs.length === 1 ? 1 : w < 720 ? 1 : recs.length === 2 || recs.length === 4 ? 2 : w < 1000 ? 2 : 3, ww = Math.floor((w - 40 - (cols - 1) * 18) / cols);
        plots = '<div class="c-cc-minis" style="grid-template-columns:repeat(' + cols + ',minmax(0,1fr))">' + (over ? one(recs.map(function (r, k) { return k; }), ww, 460) + legend(recs) : recs.map(function (r, k) { return one([k], ww, cols === 1 ? 380 : 290); }).join("")) + "</div>";
        var s = card("Actual against predicted", "On the diagonal: predicted exactly. Above it the program cost more than predicted. Point at a program to find it in every CER. " + b.note, plots, "", '<div class="c-cc-switches">' + (recs.length > 1 ? flip("over", "One chart", over) : "") + (d[0] > 0 ? logSwitch() : "") + "</div>");
        if (b.rows || recs.length === 1) {
          var rows = once("misses", recs, "", function () {
            var a = pts[0].map(function (q, j) { return { n: q.n, y: q.y, e: pts.map(function (p) { return p[j].p / p[j].y - 1; }) }; });
            a.forEach(function (r) { r.w = r.e.reduce(function (m, v) { return m + Math.abs(v) / r.e.length; }, 0); });
            return a.sort(function (p, q) { return q.w - p.w; });
          });
          var cut = rows.slice(0, st.all ? 200 : 12), hit = rows.filter(function (r) { return r.e.every(function (v) { return Math.abs(v) > 0.25; }); });
          s += card("Which programs do they miss?", "How far each prediction is from the actual, as a share of the actual, worst first. " + (recs.length > 1 && hit.length ? "<b>" + many(hit.length, "program") + "</b> " + (hit.length === 1 ? "is" : "are") + " missed by more than 25% by every CER: a sign of something the inputs do not capture." : ""),
            table(["Program", "Actual"].concat(recs.map(function (r) { return dot(r) + esc(r.name); })), cut.map(function (r) { return [esc(r.n), num(r.y)].concat(r.e.map(heat)); }), "is-heat") +
            (rows.length > 12 ? '<p class="c-cc-gap">' + act("all", st.all ? "Show the 12 worst" : rows.length > 200 ? "Show the 200 worst" : "Show all " + rows.length + " programs") + "</p>" : ""), "", '<div class="c-cc-scale"><span>Too low</span><i></i><span>Too high</span></div>');
        }
        return s + bySize(recs, pts);
      }
    },

    Scorecard: {
      html: function (w) {
        var no = needs(1); if (no) return no;
        var recs = chosen(), b = basis(recs), T = scoreTable(recs, b), F = findings(recs, b);
        return card("Is the extra complexity worth it?", "Every CER measured the same way, in the units of " + esc(recs[0].resp) + ". " + b.note, table(T.head, T.rows, "is-score")) +
          payoff(recs, b, w) + card("What stands out", "", '<ul class="c-cc-find">' + F.map(function (x) { return "<li>" + x + "</li>"; }).join("") + "</ul>") +
          '<p class="c-cc-foot"><b>New-program error</b>: the average miss when each program is left out and then predicted, the best guide to how a CER will do on yours. \u2248 marks MUPE, ZMPE and Non-Linear CERs, where it is worked out from one fit instead of refitting for each program. <b>Total bias</b>: all predictions added up, against all actuals.</p>';
      }
    },

    Equations: {
      move: function (el) { var e = el.querySelector("#cc_support"); if (e) e.innerHTML = support(chosen()); return !!e; },
      html: function () {
        var no = needs(1); if (no) return no;
        var recs = chosen(), terms = [], f4 = function (v) { return v == null ? "\u2014" : v.toFixed(4); };
        recs.forEach(function (r) { if (r.kind !== "nl") r.coefs.term.forEach(function (t) { if (terms.indexOf(t) < 0) terms.push(t); }); });
        var lm = recs.filter(function (r) { return r.kind !== "nl"; }), nl = recs.filter(function (r) { return r.kind === "nl"; });
        var cell = function (r, k) { var p = r.coefs.p[k]; return "<b>" + (r.coefs.est[k] == null ? "\u2014" : plain(r.coefs.est[k], 4).replace("-", "\u2212")) + '</b><small class="' + (p != null && p < 0.05 ? "" : "c-cc-warn") + '">p ' + pval(p) + "</small>"; };
        var s = card("Equations", "", '<div class="c-cc-eqs">' + recs.map(function (r) {
          return '<div class="c-cc-eqrow"><div class="who"><b>' + dot(r) + esc(r.name) + "</b><small>" + esc(kindOf(r)) + '</small></div><div class="eq">' + tex(r) + '</div><button type="button" class="btn btn-default" data-cc="copyeq" data-arg="' + esc(r.key) + '">Copy</button></div>' + (r.note ? '<p class="c-cc-foot">' + esc(r.note) + "</p>" : "");
        }).join("") + "</div>");
        if (lm.length) s += card("Coefficients", "The number each CER gives each term, with its p-value." + (lm.some(function (r) { return r.kind === "loglin"; }) ? " For a number input, a Log Linear coefficient is an exponent: 0.6 means 10% more of the input adds about 6%." : "") +
          (lm.length < 2 ? "" : lm.every(function (r) { return r.kind === lm[0].kind; }) ? " A term whose number jumps between CERs is sharing its effect with another input." : " Compare Log Linear numbers only with Log Linear, and Linear only with Linear: their units differ."),
          table(["Term"].concat(lm.map(function (r) { return dot(r) + esc(r.name); })), terms.map(function (t) { return [esc(t === "(Intercept)" ? "Intercept" : t)].concat(lm.map(function (r) { var k = r.coefs.term.indexOf(t); return k < 0 ? '<span class="off">not used</span>' : cell(r, k); })); }), "is-coef"));
        nl.forEach(function (r) { s += card("Parameters: " + esc(r.name), "", table(["Parameter", "Estimate"], r.coefs.term.map(function (t, k) { return [esc(t), cell(r, k)]; }), "is-coef is-narrow")); });
        s += '<div id="cc_support">' + support(recs) + "</div>";
        return s + card("Fit statistics as fitted", "As on each model\u2019s own Fit Statistics tab. Log Linear R\u00b2 and standard error are in log space, and MUPE and ZMPE ones are percentage-weighted, so they do not compare between types of CER. The Scorecard puts them all on one footing.",
          table(["", "Dataset", "Programs", "R\u00b2", "Adj. R\u00b2", "Residual SE", "F", "Error term"], recs.map(function (r) { return [dot(r) + esc(r.name), esc(r.dataset || "\u2014"), r.n, f4(r.fit.r2), f4(r.fit.adj), num(r.fit.se), num(r.fit.f), esc(r.error)]; })));
      }
    },

    Scenarios: {
      html: function () {
        var no = needs(1); if (no) return no;
        var recs = chosen(), ins = inputsOf(recs), sc = st.scen, base = now(recs), rows = [{ id: "", name: "Your inputs now", vals: st.vals }].concat(sc);
        var add = '<button type="button" class="btn btn-primary" data-cc="scenario">Save your inputs as a scenario</button>';
        var all = rows.map(function (x) { return { s: x, res: now(recs, x.vals) }; });
        var est = table(["Scenario"].concat(recs.map(function (r) { return dot(r) + esc(r.name); }), recs.length > 1 ? ["Low to high"] : [], ["Primary against now", ""]), all.map(function (x) {
          var f = family(x.res), p = x.res[0], q = base[0];
          return { cls: x.s.id ? "" : "is-now", cells: [x.s.id ? '<input class="c-cc-inline" aria-label="Scenario name" maxlength="60" data-cc-scen="' + x.s.id + '" value="' + esc(x.s.name) + '">' : "<b>" + x.s.name + "</b>"].concat(
            x.res.map(function (y) { return y.ok ? (y.p.out.length ? '<span class="c-cc-warn" data-tip="' + esc("Outside its data: " + esc(list(y.p.out))) + '">' + num(y.p.est) + " \u26a0</span>" : num(y.p.est)) : '<span data-tip="' + esc(esc(y.p.msg)) + '">\u2014</span>'; }),
            recs.length > 1 ? [f ? '<span class="nw">' + num(f.lo) + " to " + num(f.hi) + "</span>" : "\u2014"] : [], [x.s.id && p.ok && q.ok && q.p.est > 0 ? pct(p.p.est / q.p.est - 1, true) : ""],
            [x.s.id ? '<span class="nw">' + act("useScen", "Use", x.s.id) + act("delScen", "Delete", x.s.id) + "</span>" : ""]) };
        }));
        var s = card("Scenarios", "Set the inputs on the left, save them under a name, and compare designs, blocks or trade options across all your CERs at once.", est + (sc.length ? "" : '<p class="c-cc-gap">No scenarios saved yet.</p>'), "", add);
        if (sc.length) {
          var ok = all.map(function (x) { return { s: x.s, res: x.res.filter(function (y) { return y.ok; }) }; }).filter(function (x) { return x.res.length; });
          var d = spread([].concat.apply([], ok.map(function (x) { return x.res.map(function (y) { return y.p.est; }); }))), lo = Math.min(0, d[0]), at = function (v) { return 1 + 98 * (v - lo) / (d[1] - lo || 1); };
          s += card("Each scenario\u2019s spread", "One dot per CER. The bar runs from its lowest to its highest estimate.", '<div class="c-cc-rows is-scen">' + ok.map(function (x) {
            var f = family(x.res);
            return '<div class="c-cc-row"><div class="who"><b>' + esc(x.s.name) + '</b></div><div class="strip"><i class="band" style="left:' + at(f.lo) + "%;width:" + (at(f.hi) - at(f.lo)) + '%"></i>' +
              x.res.slice().reverse().map(function (y) { return '<i class="pt" style="--cc:var(--cc-' + st.slots[y.r.key] + ");left:" + at(y.p.est) + '%" data-tip="' + esc("<b>" + esc(y.r.name) + "</b><div>" + num(y.p.est) + "</div>") + '"></i>'; }).join("") + '</div><div class="val"><b>' + (x.res[0].r.key === st.primary ? num(x.res[0].p.est) : "\u2014") + "</b><small>primary</small></div></div>";
          }).join("") + '<div class="c-cc-row c-cc-axis"><div></div><div class="strip">' + ticks(lo, d[1], 6).map(function (t) { return '<span style="left:' + at(t) + '%">' + short(t) + "</span>"; }).join("") + "</div><div></div></div></div>" + legend(recs));
          s += card("What each scenario assumes", "", table(["Input"].concat(rows.map(function (x) { return esc(x.name); })), ins.map(function (i) {
            return [esc(i.id)].concat(rows.map(function (x) { var v = x.vals[i.id], ch = x.id && v !== st.vals[i.id]; return (ch ? "<b>" : "") + (v == null ? "\u2014" : typeof v === "number" ? num(v) : esc(v)) + (ch ? "</b>" : ""); }));
          })) + '<p class="c-cc-foot">Bold: different from your inputs now.</p>');
        }
        return s;
      }
    }
  };

  function support(recs) {
    return card("Where each CER is supported", "The range of each input over the programs it was fitted on. Your input is marked when it lies outside.",
        table(["Input", "Your input"].concat(recs.map(function (r) { return dot(r) + esc(r.name); })), inputsOf(recs).map(function (i) {
          var v = st.vals[i.id];
          return [esc(i.id), i.t === "cat" ? esc(v) : num(v)].concat(recs.map(function (r) {
            var e = r.inputs.filter(function (x) { return inputId(x) === i.id; })[0]; if (!e) return '<span class="off">not used</span>';
            var bad = e.t === "cat" ? e.lv.indexOf(v) < 0 : typeof v === "number" && (v < e.lo || v > e.hi);
            return '<span class="' + (bad ? "c-cc-warn" : "") + '">' + (e.t === "cat" ? esc(e.lv.join(", ")) : num(e.lo) + " to " + num(e.hi)) + (bad ? " (outside)" : "") + "</span>";
          }));
        })));
  }
  function tiles(res) { return res.map(function (r) { var c = chance(r.r, r.p, st.budget); return "<div>" + dot(r.r) + "<b>" + (typeof st.budget === "number" && isFinite(st.budget) ? Math.round(c * 100) + "%" : "\u2014") + "</b><span>" + esc(r.r.name) + "</span></div>"; }).join(""); }
  function flip(what, label, on) { return '<button type="button" class="c-cc-switch" role="switch" aria-checked="' + !!on + '" data-cc="' + what + '"><i></i>' + label + "</button>"; }
  function logSwitch() { return flip("log", "Log scale", st.log); }
  function overlaid(recs) { return recs.length > 1 && (st.over == null ? recs.length <= 3 : st.over); }

  function far(recs, pts, ks, X, Y, box, tip) {
    var id = "n" + (++hoverN), at = ks.map(function (k) { return pts[k].map(function (q) { return [X(q.p), Y(q.y)]; }); });
    hovers[id] = {
      near: function (px, py) {
        var best = null, dist = 144; at.forEach(function (a, j) { a.forEach(function (c, m) { var e = (c[0] - px) * (c[0] - px) + (c[1] - py) * (c[1] - py); if (e < dist) { dist = e; best = [j, m]; } }); });
        if (!best) return null; var k = ks[best[0]], q = pts[k][best[1]]; return { n: q.n, html: tip(recs[k], q) };
      },
      mark: function (n) {
        return ks.map(function (k, j) { var m = pts[k].findIndex(function (q) { return q.n === n; }); return m < 0 ? "" : '<circle class="pt is-lit" r="5" style="fill:var(--cc-' + st.slots[recs[k].key] + ')" cx="' + at[j][m][0].toFixed(1) + '" cy="' + at[j][m][1].toFixed(1) + '"/>'; }).join("");
      }
    };
    return ks.map(function (k, j) { return cloud(at[j], "", "stroke:var(--cc-" + st.slots[recs[k].key] + ")"); }).reverse().join("") +
      '<g class="marks"></g><rect class="hit" data-near="' + id + '" x="' + box.l + '" y="' + box.t + '" width="' + (box.r - box.l) + '" height="' + (box.b - box.t) + '"/>';
  }
  function heat(v) { var a = Math.min(1, Math.abs(v) / 0.6); return '<span class="heat" style="--a:' + (a * 0.62).toFixed(2) + ";--h:var(--cc-" + (v < 0 ? "low" : "high") + ')">' + pct(v, true) + "</span>"; }

  function nearest(recs, resp) {
    var ins = inputsOf(recs), pr = programs(recs).filter(function (p) { return ins.every(function (i) { return p.x[i.id] != null || i.used[0].dataset !== recs[0].dataset; }); });
    if (pr.length < 3 || ins.some(function (i) { return st.vals[i.id] == null; })) return "";
    var use = ins.filter(function (i) { return pr[0].x[i.id] != null; }).map(function (i) {
      if (i.t === "cat") return { i: i };
      var lg = i.lo > 0 && st.vals[i.id] > 0;
      return once("near " + i.id, recs, lg, function () {
        var g = lg ? Math.log : function (v) { return v; }, v = pr.map(function (p) { return g(p.x[i.id]); }), m = v.reduce(function (a, b) { return a + b; }, 0) / v.length;
        return { i: i, g: g, v: v, sd: Math.sqrt(v.reduce(function (a, b) { return a + (b - m) * (b - m); }, 0) / v.length) || 1 };
      });
    });
    var by = {}, here = use.map(function (u) { return u.g ? u.g(st.vals[u.i.id]) : st.vals[u.i.id]; }), top = [];
    pr.forEach(function (p, k) {
      var d = 0; for (var j = 0; j < use.length; j++) { var u = use[j], e = u.g ? (u.v[k] - here[j]) / u.sd : p.x[u.i.id] === here[j] ? 0 : 1.5; d += e * e; }
      if (top.length < 5 || d < top[4].d) { var q = top.length; while (q && top[q - 1].d > d) q--; top.splice(q, 0, { d: d, p: p }); if (top.length > 5) top.pop(); }
    });
    recs[0].rows.forEach(function (n, k) { if (top.some(function (x) { return x.p.name === n; })) by[n] = recs[0].yh[k]; });
    return card("Closest past programs", "The programs in the data most like your inputs: a check on whether the estimate is believable.",
      table(["Program"].concat(use.map(function (u) { return esc(u.i.id); }), ["Actual", "Primary predicted"]), [{ cls: "is-now", cells: ["<b>Your inputs</b>"].concat(use.map(function (u) { var v = st.vals[u.i.id]; return typeof v === "number" ? num(v) : esc(v); }), ["", "<b>" + num(predict(recs[0], st.vals).est) + "</b>"]) }].concat(
        top.map(function (x) { var p = x.p; return [esc(p.name)].concat(use.map(function (u) { var v = p.x[u.i.id]; return typeof v === "number" ? num(v) : esc(v); }), ["<b>" + num(p.y) + "</b>", by[p.name] == null ? "\u2014" : num(by[p.name]) + " <small>" + pct(by[p.name] / p.y - 1, true) + "</small>"]); }))));
  }
  function sensitivity(recs, ins) {
    var n = ins.filter(function (i) { return i.t === "num"; }); if (!n.length) return "";
    var base = now(recs), rows = n.map(function (i) {
      var o = Object.assign({}, st.vals); var v = st.vals[i.id]; o[i.id] = v + Math.abs(v) * 0.1; var up = now(recs, o);
      return { i: i, e: recs.map(function (r, k) { return i.used.indexOf(r) < 0 ? undefined : v && base[k].ok && up[k].ok ? up[k].p.est / base[k].p.est - 1 : null; }) };
    });
    var mx = Math.max.apply(null, [].concat.apply([1e-9], rows.map(function (r) { return r.e.map(function (v) { return Math.abs(v || 0); }); })));
    return card("What moves the estimate most", "The change in each estimate when one input goes up by 10% from your value." + (n.some(function (i) { return i.ln; }) ? " For an input in ln, that is 10% of the ln." : ""), table(["Input"].concat(recs.map(function (r) { return dot(r) + esc(r.name); })), rows.map(function (r) {
      return [esc(r.i.id)].concat(r.e.map(function (v, k) { return v === undefined ? '<span class="off">not used</span>' : v === null ? "\u2014" : '<span class="c-cc-meter"><i style="--cc:var(--cc-' + st.slots[recs[k].key] + ");width:" + (Math.abs(v) / mx * 100).toFixed(1) + '%"></i></span>' + pct(v, true); }));
    }), "is-meter"));
  }

  function swing(recs, ins) {
    var r = recs[0], b = predict(r, st.vals); if (b.msg) return "";
    var rows = r.inputs.map(function (i) {
      var vs = i.t === "cat" ? i.lv : (function (s) { var q = function (p) { var k = p * (s.length - 1), f = Math.floor(k); return s[f] + (k - f) * ((s[f + 1] == null ? s[f] : s[f + 1]) - s[f]); }; return [q(0.1), q(0.9)]; })(sorted(r, i));
      var e = vs.map(function (v) { var o = Object.assign({}, st.vals); o[inputId(i)] = v; var p = predict(r, o); return p.msg ? null : { v: v, e: p.est }; }).filter(Boolean).sort(function (a, c) { return a.e - c.e; });
      return e.length ? { i: i, lo: e[0], hi: e[e.length - 1] } : null;
    }).filter(Boolean).sort(function (a, c) { return (c.hi.e - c.lo.e) - (a.hi.e - a.lo.e); });
    if (!rows.length) return "";
    var d = spread([b.est].concat(rows.map(function (x) { return x.lo.e; }), rows.map(function (x) { return x.hi.e; }))), at = function (v) { return 2 + 96 * (v - d[0]) / (d[1] - d[0] || 1); }, say = function (v) { return typeof v === "number" ? num(v) : esc(v); };
    return card("How far could the primary move?", dot(r) + esc(r.name) + ": each input on its own, from the low end to the high end of the programs in its data (10th to 90th percentile). The line is your estimate, " + num(b.est) + ".", '<div class="c-cc-rows is-swing">' + rows.map(function (x) {
      return '<div class="c-cc-row"><div class="who"><b>' + esc(inputId(x.i)) + "</b><small>" + say(x.lo.v) + " to " + say(x.hi.v) + '</small></div><div class="strip" data-tip="' + esc("<b>" + esc(inputId(x.i)) + "</b><div>" + say(x.lo.v) + ": " + num(x.lo.e) + "</div><div>" + say(x.hi.v) + ": " + num(x.hi.e) + "</div>") + '"><i class="bar lo" style="left:' + Math.min(at(x.lo.e), at(b.est)) + "%;width:" + Math.max(0, at(Math.min(b.est, x.hi.e)) - at(x.lo.e)) + '%"></i><i class="bar hi" style="left:' + at(Math.max(b.est, x.lo.e)) + "%;width:" + Math.max(0, at(x.hi.e) - at(Math.max(b.est, x.lo.e))) + '%"></i><i class="mid" style="left:' + at(b.est) + '%"></i></div><div class="val"><b>' + num(x.lo.e) + " to " + num(x.hi.e) + "</b></div></div>";
    }).join("") + "</div>");
  }
  function sorted(r, i) { var m = r._v || Object.defineProperty(r, "_v", { value: {}, enumerable: false })._v, k = inputId(i); return m[k] || (m[k] = i.v.slice().sort(function (a, c) { return a - c; })); }
  function bySize(recs, pts) {
    var min = Math.min.apply(null, pts.map(function (p) { return p.length; })); if (min < 9) return "";
    var cuts = once("cuts", recs, "", function () { return recs.map(function (r, k) {
      var q = pts[k].slice().sort(function (a, b) { return a.y - b.y; }), n = q.length;
      return [q.slice(0, Math.round(n / 3)), q.slice(Math.round(n / 3), Math.round(2 * n / 3)), q.slice(Math.round(2 * n / 3))].map(function (g) {
        return { from: g[0].y, to: g[g.length - 1].y, e: g.reduce(function (s, x) { return s + Math.abs(x.p / x.y - 1) / g.length; }, 0), b: g.reduce(function (s, x) { return s + x.p; }, 0) / g.reduce(function (s, x) { return s + x.y; }, 0) - 1 };
      });
    }); });
    var one = pts.every(function (p) { return p.length === pts[0].length; });
    return card("Does size matter?", "Average error for the cheapest, middle and costliest third of the programs. In brackets: whether that group is predicted too high (+) or too low (\u2212) in total.",
      table(["CER"].concat(["Cheapest third", "Middle third", "Costliest third"].map(function (h, j) { return h + (one ? "<small>" + num(cuts[0][j].from) + " to " + num(cuts[0][j].to) + "</small>" : ""); })), recs.map(function (r, k) { return [dot(r) + esc(r.name)].concat(cuts[k].map(function (g) { return "<b>" + pct(g.e) + "</b> <small>(" + pct(g.b, true) + ")</small>"; })); })));
  }

  function payoff(recs, b, w) {
    var p = recs.map(function (r, k) { return { r: r, x: used(r), fit: b.s[k].mape, loo: b.s[k].loo }; }).filter(function (q) { return q.loo != null; });
    if (!b.fair || p.length < 2) return "";
    var seen = {}, n = {}; p.forEach(function (q) { n[q.x] = (n[q.x] || 0) + 1; });
    p.forEach(function (q) { seen[q.x] = (seen[q.x] || 0) + 1; q.at = q.x + (seen[q.x] - (n[q.x] + 1) / 2) * 0.16; });
    var xs = p.map(function (q) { return q.x; }), x = [Math.min.apply(null, xs) - 0.6, Math.max.apply(null, xs) + 0.6], xt = Object.keys(n).map(Number), d = spread([].concat.apply([], p.map(function (q) { return [q.fit, q.loo]; }))), pad = Math.max((d[1] - d[0]) * 0.25, 0.01);
    return card("Do the extra inputs pay off?", "Filled: error on a new program. Ring: error on the programs it was fitted on. Lower is better, and a long line between them means the CER leans on its own data.",
      chart(w - 40, 280, x, [Math.max(0, d[0] - pad), d[1] + pad], { label: "Error against number of inputs", xlab: "Number of inputs", ylab: "Average error", xt: xt, yfmt: function (v) { return plain(v * 100, 3) + "%"; } }, function (X, Y) {
        return p.map(function (q) {
          var c = "var(--cc-" + st.slots[q.r.key] + ")", t = ' data-tip="' + esc("<b>" + esc(q.r.name) + "</b><div>New program " + pct(q.loo) + "</div><div>Fitted programs " + pct(q.fit) + "</div>") + '"';
          return "<g" + t + '><line x1="' + X(q.at) + '" x2="' + X(q.at) + '" y1="' + Y(q.fit) + '" y2="' + Y(q.loo) + '" style="stroke:' + c + '" stroke-width="2"/><circle class="ring" r="5" cx="' + X(q.at) + '" cy="' + Y(q.fit) + '" style="stroke:' + c + '"/><circle r="6.5" cx="' + X(q.at) + '" cy="' + Y(q.loo) + '" style="fill:' + c + '"/></g>';
        }).join("");
      }) + legend(p.map(function (q) { return q.r; })));
  }
  function weakest(r) { var k = -1; r.coefs.p.forEach(function (p, i) { if (r.coefs.term[i] !== "(Intercept)" && p != null && (k < 0 || p > r.coefs.p[k])) k = i; }); return k < 0 ? null : { t: r.coefs.term[k], p: r.coefs.p[k] }; }
  function scoreTable(recs, b) {
    var best = function (f, up) { if (!b.fair || recs.length < 2) return function () { return ""; }; var v = b.s.map(f).filter(function (x) { return x != null; }), t = up ? Math.max.apply(null, v) : Math.min.apply(null, v.map(Math.abs)); return function (x) { return x != null && (up ? x : Math.abs(x)) === t ? " is-best" : ""; }; };
    var col = [["R\u00b2", "r2", function (v) { return v.toFixed(3); }, true], ["Average error", "mape", pct], ["Within 25%", "in25", function (v) { return Math.round(v * 100) + "%"; }, true], ["Total bias", "bias", function (v) { return pct(v, true); }], ["New-program error", "loo", pct]];
    var tops = col.map(function (c) { return best(function (s) { return s[c[1]]; }, c[3]); });
    return {
      head: ["CER", "Inputs", "Programs fitted"].concat(col.map(function (c) { return c[0]; }), ["Weakest p-value", "Max VIF"]),
      rows: recs.map(function (r, k) {
        var s = b.s[k], w = weakest(r);
        return { cls: r.key === st.primary ? "is-primary" : "", cells: [dot(r) + "<b>" + esc(r.name) + "</b><small>" + esc(kindOf(r)) + "</small>", used(r), r.n].concat(col.map(function (c, j) {
          var v = s[c[1]]; return '<span class="c-cc-score' + tops[j](v) + '"' + (c[1] === "loo" && s.looMiss ? ' data-tip="' + many(s.looMiss, "program") + ' cannot be predicted when left out, such as the only one of its category."' : "") + ">" + (v == null ? "\u2014" : (c[1] === "loo" && !r.loo_exact ? "\u2248 " : "") + c[2](v)) + "</span>";
        }), [w ? '<span class="' + (w.p > 0.05 ? "c-cc-warn" : "") + '">' + pval(w.p) + "</span><small>" + esc(w.t) + "</small>" : "\u2014", r.vif == null ? "\u2014" : '<span class="' + (r.vif > 10 ? "c-cc-warn" : "") + '">' + num(r.vif) + "</span>"]) };
      })
    };
  }

  function findings(recs, b) {
    var out = [], nm = function (r) { return dot(r) + "<b>" + esc(r.name) + "</b>"; };
    var ranked = recs.map(function (r, k) { return { r: r, s: b.s[k] }; }).filter(function (x) { return x.s.loo != null; }).sort(function (p, q) { return p.s.loo - q.s.loo; });
    if (b.fair && ranked.length > 1) {
      var t = ranked[0], close = ranked.slice(1).filter(function (x) { return x.s.loo - t.s.loo <= 0.02 && used(x.r) < used(t.r); }).sort(function (p, q) { return used(p.r) - used(q.r); })[0];
      out.push(nm(t.r) + " has the lowest new-program error, " + pct(t.s.loo) + ". The highest is " + pct(ranked[ranked.length - 1].s.loo) + ", from " + nm(ranked[ranked.length - 1].r) + ".");
      if (close) out.push(nm(close.r) + " is within " + ((close.s.loo - t.s.loo) * 100).toFixed(1) + " points of it with " + many(used(t.r) - used(close.r), "fewer input") + ".");
    }
    recs.forEach(function (r, k) {
      var s = b.s[k], w = weakest(r);
      if (s.loo != null && s.loo > s.mape * 1.35 && s.loo - s.mape > 0.03) out.push(nm(r) + " does noticeably worse on programs it has not seen (" + pct(s.loo) + " against " + pct(s.mape) + "): a sign of too many inputs for its data.");
      if (w && w.p > 0.05) out.push(nm(r) + (r.kind === "nl" ? ": the data does not pin down its parameter <b>" : ": the data does not clearly support <b>") + esc(w.t) + "</b> (p = " + pval(w.p) + ").");
      if (r.vif > 10) out.push(nm(r) + " has inputs that move together (VIF " + num(r.vif) + "), so do not read much into its single coefficients.");
      if (s.bias != null && Math.abs(s.bias) > 0.05) out.push(nm(r) + " predicts " + pct(Math.abs(s.bias)) + " too " + (s.bias < 0 ? "low" : "high") + " in total" + (isLog(r) && s.bias < 0 ? ", as a median estimate usually does when added up" : "") + ".");
      if (r.df < 10) out.push(nm(r) + " has only " + many(r.df, "degree") + " of freedom left, so its ranges are wide and its scores uncertain.");
      if (r.warn) out.push(nm(r) + ": " + esc(r.warn));
    });
    if (!out.length) out.push("Nothing unusual: every term is supported, no inputs move together, and no CER is biased by more than 5%.");
    return out;
  }
  function tex(r) { return r.tex ? '<span class="c-cc-tex" data-tex="' + esc(r.tex) + '"><code>' + esc(r.eq) + "</code></span>" : "<code>" + esc(r.eq) + "</code>"; }
  var set = new Map();
  function typeset(el) {
    if (window.katex) el.querySelectorAll(".c-cc-tex").forEach(function (e) {
      var k = e.dataset.tex, h = set.get(k);
      if (h === undefined) { try { h = katex.renderToString(k, { throwOnError: false }); } catch (x) { h = null; } if (set.size > 200) set.clear(); set.set(k, h); }
      if (h) e.innerHTML = h;
    });
  }

  function tabOpen() { var e = document.getElementById("cc_side"); return !!e && e.getClientRects().length > 0; }
  function pane() { var a = document.querySelector('#compare_tabs a.active[data-value], #compare_tabs li.active > a[data-value]'); return a ? a.dataset.value : "Favorites"; }
  var drawn = {}, hoversOf = {}, sideDrawn = -1;
  function paint() { rev++; draw(true); }
  function draw(again) {
    if (!loaded || !tabOpen()) return;
    var name = pane(), el = document.getElementById("cc_" + name.toLowerCase().replace(/ /g, "")); if (!el) return;
    var w = el.clientWidth, key = rev + "/" + (INPUT_FREE[name] ? "" : moved) + "/" + w; hideTip();
    if (!again && drawn[name] === key) { hovers = hoversOf[name]; return; }
    drawn[name] = key; hovers = hoversOf[name] = {};
    var top = window.scrollY; el.innerHTML = panes[name].html(w || 900);
    typeset(el); grow(el);
    if (window.scrollY !== top) window.scrollTo(0, top);
  }

  var sizesItself = window.CSS && CSS.supports && CSS.supports("field-sizing", "content");
  function fit(t) { if (!sizesItself) { t.style.height = "auto"; t.style.height = t.scrollHeight + 2 + "px"; } }
  function grow(el) { if (!sizesItself) el.querySelectorAll("textarea").forEach(fit); }
  function side() { var e = document.getElementById("cc_side"); if (e && loaded) { e.innerHTML = sideHtml(); markOutside(); sideDrawn = rev; } }
  function refresh() { rev++; stars(); if (tabOpen()) { side(); draw(true); } }
  function show() { if (!tabOpen()) return; if (sideDrawn !== rev) side(); draw(false); }
  var asked = 0;
  function soon() { if (!asked) asked = requestAnimationFrame(function () {
    asked = 0; var name = pane(), el = tabOpen() && document.getElementById("cc_" + name.toLowerCase().replace(/ /g, "")), key = el && rev + "/" + el.clientWidth;
    if (el && panes[name].move && drawn[name] && drawn[name].split("/")[0] + "/" + drawn[name].split("/")[2] === key && panes[name].move(el)) drawn[name] = rev + "/" + moved + "/" + el.clientWidth; else draw(true);
  }); }
  function go(name) { var a = document.querySelector('#compare_tabs a[data-value="' + name + '"]'); if (a) a.click(); }

  function stars() {
    document.querySelectorAll(".c-fav-btn").forEach(function (b) {
      var on = !!(current[b.dataset.fav] && favs[current[b.dataset.fav]]), t = b.querySelector("span");
      b.setAttribute("aria-pressed", on); if (t) t.textContent = on ? "In your favorites" : "Add to favorites";
      b.title = on ? "Remove this CER from your favorites" : "Keep this CER for Compare CERs";
    });
    var a = document.querySelector('.navbar a[data-value="Compare CERs"]'), n = Object.keys(favs).length; if (!a) return;
    if (loaded) {
      document.documentElement.classList.toggle("c-has-favs", n > 0 || a.classList.contains("active"));
      try { if (n) localStorage.setItem("ceres-has-favs", "1"); else localStorage.removeItem("ceres-has-favs"); } catch (e) {   }
    }
    var c = a.querySelector(".c-cc-count"); if (!c) { c = document.createElement("span"); c.className = "c-cc-count"; a.appendChild(c); }
    c.textContent = n || ""; c.hidden = !n;
  }
  function drop(key) {
    var r = favs[key]; if (!r) return;
    var was = { slots: Object.assign({}, st.slots), primary: st.primary };
    delete favs[key]; put("fav:" + key, null); tidy(); keepState(); refresh(); undo = { r: r, was: was };
    toast(esc(r.name) + " removed from your favorites." + act("undo", "Undo"));
  }
  var undo = null;
  function add(r, said) {
    var taken = function (n) { return Object.keys(favs).some(function (k) { return k !== r.key && favs[k].name === n; }); }, n = r.name;
    if (taken(n)) { n = r.inputs.filter(function (i) { return !i.fixed; }).map(inputId).join(" + "); if (n.length > 70) n = r.name; }
    if (taken(n)) n += ", " + (r.kind === "nl" ? r.eq_name || r.type : r.type) + (r.error === "OLS" ? "" : " " + r.error);
    for (var c0 = n, q = 2; taken(n); q++) n = c0 + " (" + q + ")";
    r.name = n;
    r.at = r.at || Date.now(); favs[r.key] = r; put("fav:" + r.key, r);
    var c = chosen(), join = !st.slots[r.key] && c.length < MAX && (!c.length || c[0].resp === r.resp);
    if (join) compare(r.key, true); else { tidy(); refresh(); }
    if (said) toast("<b>" + esc(r.name) + "</b> is in your favorites" + (join ? " and in the comparison." : ".") + act("open", "Compare CERs"));
  }

  function saveFile() {
    var a = document.createElement("a"), all = Object.keys(favs).map(function (k) { return favs[k]; });
    a.href = URL.createObjectURL(new Blob([JSON.stringify({ format: "ceres-favorites", version: 1, saved_at: new Date().toISOString(), favorites: all, scenarios: st.scen })], { type: "application/json" }));
    var d = new Date(); a.download = "CERES favorites " + d.getFullYear() + "-" + ("0" + (d.getMonth() + 1)).slice(-2) + "-" + ("0" + d.getDate()).slice(-2) + ".json"; document.body.appendChild(a); a.click(); a.remove(); setTimeout(function () { URL.revokeObjectURL(a.href); }, 5000);
  }
  function openFile() {
    var f = document.createElement("input"); f.type = "file"; f.accept = ".json,application/json"; f.id = "cc_file"; f.hidden = true;
    var old = document.getElementById("cc_file"); if (old) old.remove(); document.body.appendChild(f);
    f.addEventListener("change", function () {
      if (!f.files[0]) return;
      f.files[0].text().then(function (t) {
        var d; try { d = JSON.parse(t); } catch (e) { d = null; }
        if (!d || d.format !== "ceres-favorites" || !Array.isArray(d.favorites)) return toast("This is not a CERES favorites file.", "error", 8000);
        if (d.version > 1) return toast("This file was made by a newer CERES. Update this one to open it.", "error", 8000);
        var good = d.favorites.filter(valid), fresh = good.filter(function (r) { return !favs[r.key]; }), known = {};
        fresh.forEach(function (r) { favs[r.key] = r; put("fav:" + r.key, r); });
        st.scen.forEach(function (s) { known[s.id] = 1; });
        (Array.isArray(d.scenarios) ? d.scenarios : []).forEach(function (s) { if (s && typeof s.name === "string" && s.vals && typeof s.vals === "object" && /^s[a-z0-9]+$/.test(s.id) && !known[s.id]) st.scen.push({ id: s.id, name: s.name, vals: s.vals }); });
        tidy(); keepState(); keepScen(); refresh();
        toast(many(fresh.length, "favorite") + " added." + (good.length > fresh.length ? " " + (good.length - fresh.length) + " you already had." : "") + (d.favorites.length > good.length ? " " + (d.favorites.length - good.length) + " could not be read." : "") + (good.length && !tabOpen() ? act("open", "Compare CERs") : ""), d.favorites.length > good.length ? "warning" : "message", 8000);
      });
      f.remove();
    });
    f.click();
  }
  function strip(h) { var d = document.createElement("div"); d.innerHTML = String(h).replace(/<small>/g, " <small>"); return d.textContent.replace(/\s+/g, " ").trim(); }
  function excel() {
    var recs = chosen(), res = now(recs), b = basis(recs), ins = inputsOf(recs), T = scoreTable(recs, b), names = recs.map(function (r) { return r.name; });
    var qs = [0.1, 0.2, 0.3, 0.4, 0.5, 0.6, 0.7, 0.8, 0.9], tables = [
      { sheet: "Scorecard", note: b.note, head: T.head, rows: recs.map(function (r, k) { var s = b.s[k], w = weakest(r); return [r.name, used(r), r.n, s.r2, s.mape, s.in25, s.bias, s.loo, w ? w.p : null, r.vif == null ? null : r.vif]; }) },
      { sheet: "Confidence levels", note: "The cost each CER expects not to exceed, this often, at the inputs as exported.", head: ["CER"].concat(qs.map(function (q) { return q * 100 + "%"; })), rows: res.filter(function (x) { return x.ok; }).map(function (x) { return [x.r.name].concat(qs.map(function (q) { return quantile(x.r, x.p, q); })); }) },
      { sheet: "Equations", note: "", head: ["CER", "Type", "Dataset", "Equation"], rows: recs.map(function (r) { return [r.name, kindOf(r), r.dataset, r.eq]; }) }];
    if (st.scen.length) tables.push({ sheet: "Scenarios", note: "", head: ["Scenario"].concat(names, ins.map(function (i) { return "Input: " + i.id; })), rows: st.scen.map(function (s) { return [s.name].concat(now(recs, s.vals).map(function (x) { return x.ok ? x.p.est : null; }), ins.map(function (i) { return s.vals[i.id] == null ? null : s.vals[i.id]; })); }) });
    if (b.rows || recs.length === 1) tables.push({ sheet: "Programs", note: "Actual cost and each CER\u2019s prediction.", head: ["Program", "Actual"].concat(names), rows: (b.rows || recs[0].rows.map(function (n, i) { return { name: n, at: [i] }; })).map(function (x) { return [x.name, recs[0].y[x.at[0]]].concat(recs.map(function (r, k) { return r.yh[x.at[k]]; })); }) });
    Shiny.setInputValue("ceres_cmp_export", JSON.stringify({
      resp: recs[0].resp, level: st.level, tables: tables,
      inputs: ins.map(function (i) { return { id: i.id, label: i.id, value: st.vals[i.id], range: i.t === "cat" ? i.lv.join(", ") : num(i.lo) + " to " + num(i.hi) }; }),
      cers: res.map(function (x) { return { name: x.r.name, primary: x.r.key === st.primary, rec: slim(x.r), est: x.ok ? x.p.est : null, lo: x.ok ? x.pi[0] : null, hi: x.ok ? x.pi[1] : null, note: x.p.msg || (x.p.out.length ? "Outside its data: " + list(x.p.out) : "") }; })
    }), { priority: "event" });
  }

  function copy(t, b, label) {
    var done = function () { b.textContent = "Copied"; setTimeout(function () { b.textContent = label; }, 1500); };
    var by = function () { var a = document.createElement("textarea"); a.value = t; a.style.cssText = "position:fixed;opacity:0"; document.body.appendChild(a); a.select(); document.execCommand("copy"); a.remove(); done(); };
    if (navigator.clipboard && window.isSecureContext) navigator.clipboard.writeText(t).then(done, by); else by();
  }

  function summary() {
    var recs = chosen(), res = now(recs), a = res[0], f = family(res), say = function (x) { return x.ok ? num(x.p.est) + " (" + st.level + "% range " + num(x.pi[0]) + " to " + num(x.pi[1]) + ")" + (x.p.out.length ? ", outside its data: " + list(x.p.out) : "") : "no estimate. " + x.p.msg; };
    return [recs[0].resp + " estimate", "Inputs: " + inputsOf(recs).map(function (i) { var v = st.vals[i.id]; return i.id + " " + (typeof v === "number" ? num(v) : v == null ? "blank" : v); }).join(", "), "",
      "Primary: " + a.r.name + " [" + kindOf(a.r) + "]: " + say(a)].concat(res.slice(1).map(function (x) { return "Reference: " + x.r.name + " [" + kindOf(x.r) + "]: " + say(x); }),
      f && f.n > 1 ? ["", "Low to high across " + f.n + " CERs: " + num(f.lo) + " to " + num(f.hi)] : [], ["", "Primary equation: " + a.r.eq]).join("\n");
  }

  var acts = {
    compare: function (k) { compare(k, !st.slots[k]); },
    primary: function (k) { st.primary = k; keepState(); refresh(); },
    unfav: drop,
    undo: function () { if (!undo) return; favs[undo.r.key] = undo.r; put("fav:" + undo.r.key, undo.r); if (chosen().length < MAX) { st.slots = undo.was.slots; st.primary = undo.was.primary; } undo = null; Shiny.notifications.remove("cc-toast"); tidy(); keepState(); refresh(); },
    "switch": function (k) { st.slots = {}; st.primary = null; st.budget = null; compare(k, true); },
    "goto": go,
    open: function () {
      if (window.jQuery) window.jQuery(".modal.show").modal("hide");
      var a = document.querySelector('.navbar a[data-value="Compare CERs"]'); if (a) a.click(); go(chosen().length > 1 ? "Estimates" : "Favorites");
    },
    wi: function (k) { st.wi = k; keepState(); paint(); },
    log: function () { st.log = !st.log; keepState(); paint(); },
    band: function () { st.band = !st.band; keepState(); paint(); },
    over: function () { st.over = !overlaid(chosen()); keepState(); paint(); },
    copysum: function (k, b) { copy(summary(), b, "Copy summary"); },
    all: function () { st.all = !st.all; paint(); },
    scenario: function () {
      if (st.scen.length >= 12) return toast("You can keep up to 12 scenarios. Delete one first.", "warning");
      var v = {}, n = 1; inputsOf(chosen()).forEach(function (i) { v[i.id] = st.vals[i.id]; });
      while (st.scen.some(function (s) { return s.name === "Scenario " + n; })) n++;
      st.scen.push({ id: "s" + Date.now().toString(36) + n, name: "Scenario " + n, vals: v }); keepScen();
      if (pane() === "Scenarios") { paint(); var b = document.querySelectorAll("[data-cc-scen]"); if (b.length) { b[b.length - 1].focus(); b[b.length - 1].select(); } }
      else toast("Saved as <b>Scenario " + n + "</b>." + act("goto", "Open Scenarios", "Scenarios"));
    },
    useScen: function (k) { var s = st.scen.filter(function (x) { return x.id === k; })[0]; if (s) { Object.assign(st.vals, s.vals); fillMissing(); keepState(); refresh(); } },
    delScen: function (k) { st.scen = st.scen.filter(function (x) { return x.id !== k; }); keepScen(); paint(); },
    "export": saveFile, "import": openFile, excel: excel,
    copyeq: function (k, b) { copy(favs[k].eq.replace(/\u00d7/g, "*").replace(/\u2212/g, "-"), b, "Copy"); }
  };
  document.addEventListener("click", function (e) {
    var b = e.target.closest && e.target.closest("[data-cc]"); if (b && acts[b.dataset.cc]) { acts[b.dataset.cc](b.dataset.arg, b); return; }
    var f = e.target.closest && e.target.closest(".c-fav-btn"); if (!f || !window.Shiny) return;
    var m = f.dataset.fav; if (current[m] && favs[current[m]]) drop(current[m]); else Shiny.setInputValue("ceres_fav_add", m, { priority: "event" });
  });
  function setInput(id, v) { st.vals[id] = v; keepState(true); markOutside(); if (!INPUT_FREE[pane()]) soon(); }
  document.addEventListener("input", function (e) {
    var t = e.target, d = t.dataset; if (!d) return;
    if (d.ccRange !== undefined) { var box = t.closest(".c-cc-in").querySelector("[data-cc-in]"); box.value = t.value; setInput(d.ccRange, +t.value); }
    else if (d.ccIn !== undefined) {
      if (t.type !== "number") return setInput(d.ccIn, t.value);
      var r = t.closest(".c-cc-in").querySelector("[data-cc-range]"), v = t.value === "" ? null : +t.value; if (r && v != null) r.value = v; setInput(d.ccIn, v);
    } else if (d.ccNote !== undefined && favs[d.ccNote]) { favs[d.ccNote].memo = t.value; fit(t); }
    else if (d.ccName !== undefined) fit(t);
    else if (d.ccBudget !== undefined) {
      st.budget = t.value === "" ? null : +t.value; keepState();
      var res = now(chosen()).filter(function (x) { return x.ok; }), el = document.getElementById("cc_tiles"); if (el) el.innerHTML = tiles(res);
    }
  });
  document.addEventListener("keydown", function (e) {
    if (e.key === "Enter" && e.target.dataset && e.target.dataset.ccName !== undefined) { e.preventDefault(); e.target.blur(); }
  });
  document.addEventListener("change", function (e) {
    var t = e.target, d = t.dataset; if (!d) return;
    if (d.ccFrom !== undefined && t.value) {
      var recs = chosen(), p = programs(recs).filter(function (x) { return x.name === t.value; })[0], none = [];
      inputsOf(recs).forEach(function (i) { if (t.value === "\u0001median") st.vals[i.id] = i.med; else if (p && p.x[i.id] != null) st.vals[i.id] = p.x[i.id]; else { none.push(i.id); if (i.t === "num") st.vals[i.id] = null; } });
      if (none.length) toast(esc(t.value) + " has no value for " + esc(list(none)) + " here. Set " + (none.length > 1 ? "them" : "it") + " yourself.", "warning", 9000);
      var v = t.value; keepState(); refresh(); fillFrom(); document.getElementById("cc_from").value = v;
    } else if (d.ccLevel !== undefined) { st.level = +t.value; keepState(); paint(); }
    else if (d.ccSet !== undefined) { st[d.ccSet] = t.value; keepState(); paint(); }
    else if (d.ccName !== undefined && favs[d.ccName]) { var r = favs[d.ccName]; r.name = t.value.replace(/\s+/g, " ").trim() || r.name; t.value = r.name; rev++; put("fav:" + r.key, r); side(); }
    else if (d.ccNote !== undefined && favs[d.ccNote]) { rev++; put("fav:" + d.ccNote, favs[d.ccNote]); }
    else if (d.ccScen !== undefined) { st.scen.forEach(function (s) { if (s.id === d.ccScen) s.name = t.value.trim() || s.name; }); keepScen(); paint(); }
    else if (d.ccBudget !== undefined) paint();
  });

  var tip = null, lit = [], marked = null;
  function mark(n) {
    if (n === marked) return; marked = n;
    document.querySelectorAll(".c-cc-pane [data-near]").forEach(function (e) { var h = hovers[e.dataset.near]; e.previousElementSibling.innerHTML = n && h ? h.mark(n) : ""; });
  }
  function hideTip() { mark(null); if (tip) tip.hidden = true; lit.forEach(function (e) { e.classList.remove("is-lit"); }); lit = []; document.querySelectorAll(".c-cc-svg .cross").forEach(function (l) { l.setAttribute("visibility", "hidden"); }); }
  document.addEventListener("pointermove", function (e) {
    var t = e.target.closest && e.target.closest(".c-cc-pane [data-tip], .c-cc-pane [data-hover], .c-cc-pane [data-near]");
    if (!t) { if (tip && !tip.hidden) hideTip(); return; }
    if (!tip) { tip = document.createElement("div"); tip.className = "c-cc-tip"; document.body.appendChild(tip); }
    var h; if (t.dataset.hover) {
      var sv = t.closest("svg"), px = e.clientX - sv.getBoundingClientRect().left, l = sv.querySelector(".cross"); h = hovers[t.dataset.hover] ? hovers[t.dataset.hover](px) : "";
      l.setAttribute("x1", px); l.setAttribute("x2", px); l.setAttribute("visibility", "visible");
    } else if (t.dataset.near) {
      var o = t.closest("svg").getBoundingClientRect(), near = hovers[t.dataset.near] && hovers[t.dataset.near].near(e.clientX - o.left, e.clientY - o.top);
      mark(near ? near.n : null); h = near ? near.html : "";
    } else h = t.dataset.tip;
    if (t.dataset.prog && !t.classList.contains("is-lit")) { lit.forEach(function (x) { x.classList.remove("is-lit"); }); lit = Array.prototype.filter.call(document.querySelectorAll(".c-cc-pane .pt[data-prog]"), function (x) { return x.dataset.prog === t.dataset.prog; }); lit.forEach(function (x) { x.classList.add("is-lit"); }); }
    if (tip._h !== h) { tip.innerHTML = tip._h = h; } tip.hidden = !h;
    var w = tip.offsetWidth, ht = tip.offsetHeight; tip.style.left = Math.max(6, Math.min(innerWidth - w - 6, e.clientX + 14)) + "px"; tip.style.top = Math.max(6, e.clientY + 16 + ht > innerHeight ? e.clientY - ht - 12 : e.clientY + 16) + "px";
  });
  document.addEventListener("scroll", function () { if (tip && !tip.hidden) hideTip(); }, true);
  ["pointerover", "pointerdown", "focusin"].forEach(function (n) { document.addEventListener(n, function (e) { if (e.target.id === "cc_from") fillFrom(); }, true); });

  (function hook() {
    if (!(window.Shiny && Shiny.addCustomMessageHandler && window.jQuery)) return setTimeout(hook, 20);
    Shiny.addCustomMessageHandler("ceres-fav-current", function (m) { current[m.mode] = m.key; stars(); });
    Shiny.addCustomMessageHandler("ceres-fav-add", function (m) { var r; try { r = JSON.parse(m.record); } catch (e) { r = null; } if (!valid(r)) return toast("This CER could not be added.", "error"); current[m.mode] = r.key; add(r, true); });
    Shiny.addCustomMessageHandler("ceres-cmp-excel", function (m) { document.getElementById("ceres_cmp_excel").click(); });
    var $d = window.jQuery(document);
    $d.on("shown.bs.tab", function (e) { var v = e.target && e.target.dataset && e.target.dataset.value; if (e.target.closest && e.target.closest(".navbar")) stars(); if (v === "Compare CERs" || (e.target.closest && e.target.closest("#compare_tabs"))) show(); });
    $d.on("show.bs.modal", stars); $d.on("shiny:value", function (e) { if (e.name === "nl_export_ui" || e.name === "ols_summary") setTimeout(stars, 0); });
    var wide = 0; window.addEventListener("resize", function () { if (innerWidth !== wide) { wide = innerWidth; if (tabOpen()) soon(); } });
    load(true);
  })();
})();

