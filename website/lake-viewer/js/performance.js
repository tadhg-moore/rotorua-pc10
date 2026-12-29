// Rotorua lake viewer, model performance page: 10-member historical ensemble against lake observations.
// Data: data/performance.js (observed / modelled pairs) and data/trust.js (trust grades), both from R/export_lake_performance.R.
// Every statistic on the page is calculated here from the monthly (TLI: yearly) pairs.
(() => {
  const $ = s => document.querySelector(s);
  const el = (t, a = {}, h = "") => Object.assign(document.createElement(t), a, h ? { innerHTML: h } : {});
  const D = window.__PERF, T = window.__TRUST;
  // the red bar wraps to two lines on narrower windows: keep the sticky controls just below it
  const barH = () => document.documentElement.style.setProperty("--bar", $("#top").offsetHeight + "px"); barH(); addEventListener("resize", barH);
  if (!D || !T) { $("#lede").textContent = "The performance data could not be loaded. Run export_lake_performance() (R/export_lake_performance.R) and reload."; return; }
  const MS = D.meta.measures, MK = Object.fromEntries(MS.map(m => [m.key, m]));
  const GROUPS = { temp: "Temperature", strat: "Stratification", oxy: "Bottom oxygen", p: "Phosphorus", n: "Nitrogen", tli: "Trophic level" };
  const SEA = { Annual: ["Whole year", [1,2,3,4,5,6,7,8,9,10,11,12]], Summer: ["Summer (Dec–Feb)", [12,1,2]], Autumn: ["Autumn (Mar–May)", [3,4,5]],
                Winter: ["Winter (Jun–Aug)", [6,7,8]], Spring: ["Spring (Sep–Nov)", [9,10,11]] };
  const MON = ["J","F","M","A","M","J","J","A","S","O","N","D"], MONL = ["Jan","Feb","Mar","Apr","May","Jun","Jul","Aug","Sep","Oct","Nov","Dec"];
  const MOD = "#0072B2", PCOL = ["#E69F00", "#009E73", "#56B4E9", "#D55E00"];   // period colours; the newest is always orange
  const trustKey = k => k === "surf_tp_nofloc" ? "surf_tp" : k, trust = k => T.measures[trustKey(k)];

  const S = { m: "tli4", se: "Annual", st: "month", w: "1989-2026", p: "last" };
  const fromViewer = location.hash.includes("from=viewer");
  { const q = new URLSearchParams(location.hash.slice(1)); for (const k in S) if (q.get(k)) S[k] = q.get(k);
    if (!MK[S.m]) S.m = "tli4"; if (!SEA[S.se]) S.se = "Annual"; if (!["month", "year"].includes(S.st)) S.st = "month"; if (![...$("#win").options].some(o => o.value === S.w)) S.w = "1989-2026"; }

  // ---- numbers
  const ok = x => x !== null && x !== undefined && isFinite(x);
  const mean = a => a.reduce((x, y) => x + y, 0) / a.length;
  const median = a => { const b = [...a].sort((x, y) => x - y), n = b.length; return n ? (n % 2 ? b[(n - 1) / 2] : (b[n / 2 - 1] + b[n / 2]) / 2) : null; };
  const sd = a => { const m = mean(a); return Math.sqrt(mean(a.map(x => (x - m) ** 2))); };
  const hyOf = mi => Math.floor(mi / 12) + (mi % 12 >= 6 ? 1 : 0), moOf = mi => mi % 12 + 1;
  const xOf = mi => (mi + .5) / 12;
  const yearly = m => MK[m].step === "year";
  const stepOf = m => yearly(m) ? "year" : S.st;
  // observed / modelled pairs for measure m in hydrological years a..b: [{x, hy, mo, obs, mod: [10], label}]
  function pairs(m, a, b, se = S.se, st = stepOf(m)) {
    const s = D.series[m];
    if (yearly(m)) return s.t.map((h, i) => ({ x: h, hy: h, mo: 0, obs: s.obs[i], mod: s.mod.map(v => v[i]), label: `${h}` })).filter(p => p.hy >= a && p.hy <= b);
    const mons = SEA[se][1];
    const q = s.t.map((mi, i) => ({ x: xOf(mi), hy: hyOf(mi), mo: moOf(mi), obs: s.obs[i], mod: s.mod.map(v => v[i]), label: `${MONL[mi % 12]} ${Math.floor(mi / 12)}` })).filter(p => p.hy >= a && p.hy <= b && mons.includes(p.mo));
    if (st === "month") return q;
    const need = se !== "Annual" ? 2 : MK[m].src === "buoy" ? 8 : 5, by = {};
    for (const p of q) (by[p.hy] ||= []).push(p);
    return Object.values(by).filter(g => g.length >= need).map(g => ({ x: g[0].hy, hy: g[0].hy, mo: 0, obs: mean(g.map(p => p.obs)), mod: g[0].mod.map((_, j) => mean(g.map(p => p.mod[j]))), label: `${g[0].hy} (${g.length} months)` }));
  }
  const kge = (o, s) => { const so = sd(o), ss = sd(s), mo = mean(o); if (!(so > 0) || !(ss > 0) || !mo) return null; const r = corr(o, s); return 1 - Math.hypot(r - 1, ss / so - 1, mean(s) / mo - 1); };
  const corr = (a, b) => { const x = mean(a), y = mean(b), d = Math.sqrt(a.reduce((t, v) => t + (v - x) ** 2, 0) * b.reduce((t, v) => t + (v - y) ** 2, 0)); return d > 0 ? a.reduce((t, v, i) => t + (v - x) * (b[i] - y), 0) / d : null; };
  function stats(q, sim) {   // sim: modelled value of a pair
    const n = q.length; if (!n) return { n };
    const o = q.map(p => p.obs), s = q.map(sim), r = { n, obs: mean(o), mod: mean(s), bias: mean(s) - mean(o), rmse: Math.sqrt(mean(s.map((v, i) => (v - o[i]) ** 2))) };
    if (n < (q[0].mo ? 12 : 8)) return r;
    r.r = corr(o, s); r.kge = kge(o, s);
    // benchmark: the observed average for the same calendar month in the other years of the period
    const e = q.map((p, i) => { const z = q.filter(u => u.mo === p.mo && u.hy !== p.hy); return z.length >= 3 ? [(s[i] - p.obs) ** 2, (mean(z.map(u => u.obs)) - p.obs) ** 2] : null; }).filter(Boolean);
    if (e.length >= n * .8) { const b = mean(e.map(v => v[1])); if (b > 0) r.ss = 1 - mean(e.map(v => v[0])) / b; }
    return r;
  }
  const medOf = p => median(p.mod);
  const skill = (m, a, b) => { const q = pairs(m, a, b), s = stats(q, medOf); s.mem = q.length ? D.meta.members.map((_, j) => stats(q, p => p.mod[j])) : []; return s; };
  const num = (v, d, sign) => !ok(v) ? "–" : (+v.toFixed(d) < 0 ? "−" : sign && +v.toFixed(d) > 0 ? "+" : "") + Math.abs(v).toFixed(d);
  const pct = m => !["temp"].includes(MK[m].group) && !/TLI|%/.test(MK[m].unit);
  const diff = (m, s) => !s.n ? "no data" : `${num(s.bias, MK[m].dp, true)} ${MK[m].unit.replace("% of days", "% points")}${pct(m) && s.obs ? ` (${num(100 * s.bias / s.obs, 0, true)}%)` : ""}`;
  const span = (a, b) => `${a}–${String(b).slice(2)}`;
  const DOTS = { High: 3, Medium: 2, Low: 1, None: 0 };
  const badge = g => g ? `<span class="grade g-${g}"><i aria-hidden="true">${"●".repeat(DOTS[g])}${"○".repeat(3 - DOTS[g])}</i> ${g}</span>` : `<span class="fine">not graded</span>`;

  // ---- confidence table (whole-year monthly pairs, whatever is selected below)
  function confidence() {
    const save = [S.se, S.st]; S.se = "Annual"; S.st = "month";
    const t = $("#conf-t");
    t.innerHTML = `<thead><tr><th>Measure</th><th>Trust grade</th><th>2023–26 check</th><th>Difference, 2008–22</th><th>Difference, 2023–26</th><th>Use it for</th><th>Not for</th></tr></thead>`;
    const tb = el("tbody"); t.append(tb);
    for (const [g, gl] of Object.entries(GROUPS)) for (const x of MS.filter(m => m.group === g && m.key !== "surf_tp_nofloc" && !/^tl_/.test(m.key))) {
      const c = trust(x.key), a = skill(x.key, 2008, 2022), b = skill(x.key, 2023, 2026), r = el("tr"); r.dataset.k = x.key;
      const th = el("th", { scope: "row" }), bt = el("button", { type: "button", className: "linkbtn", textContent: x.label }); bt.title = gl;
      bt.onclick = () => { S.m = x.key; draw(); $("#ts-sec").scrollIntoView(); }; th.append(bt); r.append(th);
      r.insertAdjacentHTML("beforeend", `<td>${badge(c.trust)}</td><td>${badge(c.recent)}</td><td class="num">${diff(x.key, a)}</td><td class="num">${diff(x.key, b)}</td><td>${c.good}</td><td>${c.bad}</td>`);
      tb.append(r); }
    [S.se, S.st] = save;
    $("#extra").innerHTML = T.extra.map(e => `<p><b>${e.label}</b> ${badge(e.trust)} ${e.why}</p>`).join("");
  }

  // ---- charts
  const NS = "http://www.w3.org/2000/svg", sv = (t, a = {}, txt) => { const e = document.createElementNS(NS, t); for (const k in a) e.setAttribute(k, a[k]); if (txt !== undefined) e.textContent = txt; return e; };
  const ticks = (lo, hi, n = 5) => { const st = 10 ** Math.floor(Math.log10((hi - lo) / n)), e = [1, 2, 2.5, 5, 10].map(x => x * st).find(x => (hi - lo) / x <= n), out = []; for (let v = Math.ceil(lo / e - 1e-9) * e; v <= hi + e * 1e-9; v += e) out.push(+v.toFixed(10)); return out; };
  const range = v => { v = v.filter(ok); let lo = Math.min(...v), hi = Math.max(...v); if (!(hi > lo)) { hi += 1; lo -= 1; } const nonneg = lo >= 0, d = (hi - lo) * .06; return [nonneg ? Math.max(0, lo - d) : lo - d, hi + d]; };
  function frame(box, o) {
    const { W, H } = o, l = 52, r = 10, t = o.top ?? 10, b = 38, X = x => l + (x - o.x[0]) / (o.x[1] - o.x[0]) * (W - l - r), Y = y => t + (1 - (y - o.y[0]) / (o.y[1] - o.y[0])) * (H - t - b);
    const svg = sv("svg", { viewBox: `0 0 ${W} ${H}`, role: "img", "aria-label": o.label });
    const back = sv("g"); svg.append(back);
    for (const v of ticks(...o.y)) svg.append(sv("line", { x1: l, x2: W - r, y1: Y(v), y2: Y(v), class: "gl" }), sv("text", { x: l - 5, y: Y(v) + 4, "text-anchor": "end" }, String(v).replace("-", "−")));
    svg.append(sv("line", { x1: l, x2: W - r, y1: H - b, y2: H - b, class: "ax" }));
    for (const [v, s] of o.xt) svg.append(sv("text", { x: X(v), y: H - b + 15, "text-anchor": "middle" }, s));
    const cy = t + (H - t - b) / 2; svg.append(sv("text", { x: 11, y: cy, "text-anchor": "middle", transform: `rotate(-90 11 ${cy})`, class: "axlab" }, o.yl), sv("text", { x: l + (W - l - r) / 2, y: H - 5, "text-anchor": "middle", class: "axlab" }, o.xl));
    box.innerHTML = ""; box.append(svg); return { svg, back, X, Y, l, r: W - r, t, b: H - b };
  }
  const line = pts => { let d = "", pen = false; for (const p of pts) { if (!ok(p[1])) { pen = false; continue; } d += (pen ? "L" : "M") + p[0].toFixed(1) + "," + p[1].toFixed(1); pen = true; } return d; };
  const area = pts => pts.length > 1 ? "M" + pts.map(p => `${p[0].toFixed(1)},${p[1].toFixed(1)}`).join("L") + "L" + [...pts].reverse().map(p => `${p[0].toFixed(1)},${p[2].toFixed(1)}`).join("L") + "Z" : "";
  const dot = (c, x, y, a, tip) => { const e = sv("circle", { cx: x, cy: y, ...a }); e.dataset.tip = tip; c.append(e); };
  const short = m => MK[m].label.replace(/ \(.*$/, "").replace(/, .*$/, "");
  const pcol = (P, i) => PCOL[4 - P.length + i];

  function drawTS() {
    const m = S.m, x = MK[m], s = D.series[m], st = stepOf(m), [a, b] = S.w.split("-").map(Number), q = pairs(m, a, b);
    let band;
    if (yearly(m)) band = s.band.med.map((v, i) => [s.band.t0 + i, v, s.band.lo[i], s.band.hi[i], s.band.t0 + i]);
    else if (st === "month") band = s.band.med.map((v, i) => { const mi = s.band.t0 + i; return SEA[S.se][1].includes(moOf(mi)) ? [xOf(mi), v, s.band.lo[i], s.band.hi[i], hyOf(mi)] : [xOf(mi), null, null, null, hyOf(mi)]; });
    else band = q.map(p => [p.x, medOf(p), Math.min(...p.mod), Math.max(...p.mod), p.hy]);
    band = band.filter(p => p[4] >= a && p[4] <= b);
    const yr = st === "year", x0 = yr ? a - .6 : a - .5, x1 = yr ? b + .6 : b + .5, y = range([...band.flatMap(p => [p[2], p[3]]), ...q.map(p => p.obs)]);
    const big = innerWidth > 700, xs = []; for (let v = Math.ceil(x0); v <= x1; v++) if (b - a < 12 ? big || v % 2 === 0 : v % (big ? 5 : 10) === 0) xs.push([v, v]);
    const c = frame($("#ts"), { W: big ? 1120 : 400, H: big ? 340 : 300, top: 34, x: [x0, x1], y, xt: xs, yl: x.unit, xl: yr ? "Hydrological year (July–June, named by the year it ends)" : "Year", label: `${x.label}: modelled and observed` });
    const edge = h => yr ? h + .5 : h + .5;   // end of hydrological year h (monthly axis: 1 July of year h = h + 0.5)
    x.periods.forEach((p, i) => { const l = Math.max(edge(p.from - 1), x0), r = Math.min(edge(p.to), x1); if (r <= l) return; const w = c.X(r) - c.X(l), held = p.role === "held out";
      if (held) c.back.append(sv("rect", { x: c.X(l), y: c.t, width: w, height: c.b - c.t, class: "held" }));
      c.svg.append(sv("rect", { x: c.X(l) + 1, y: c.t - 8, width: w - 2, height: 5, fill: pcol(x.periods, i) }));
      const t = sv("text", { x: c.X(l) + 3, y: c.t - 13, class: "plab" }, w > 150 ? `${span(p.from, p.to)}: ${p.role}` : w > 50 ? span(p.from, p.to) : ""); t.dataset.tip = `${span(p.from, p.to)}: ${p.role}`; c.svg.append(t); });
    const pz = D.meta.pause.map(v => v / 12).map(v => yr ? v + .5 : v), l = Math.max(pz[0], x0), r = Math.min(pz[1], x1);
    if (r > l) { c.back.append(sv("rect", { x: c.X(l), y: c.t, width: c.X(r) - c.X(l), height: c.b - c.t, class: "pause" })); c.svg.append(sv("text", { x: c.X(l) + 3, y: c.b - 5, class: "plab" }, "Dosing pause")); }
    const al = D.meta.alum / 12 + (yr ? .5 : 0); if (al > x0 && al < x1) { c.back.append(sv("line", { x1: c.X(al), x2: c.X(al), y1: c.t, y2: c.b, stroke: "#777", "stroke-dasharray": "3 3" })); c.svg.append(sv("text", { x: c.X(al) + 3, y: c.t + 11, class: "plab" }, "Alum starts")); }
    let run = []; const flush = () => { if (run.length > 1) c.svg.append(sv("path", { d: area(run), fill: MOD, "fill-opacity": .22 })); run = []; };
    for (const p of band) { if (ok(p[1])) run.push([c.X(p[0]), c.Y(p[2]), c.Y(p[3])]); else flush(); } flush();
    c.svg.append(sv("path", { d: line(band.map(p => [c.X(p[0]), ok(p[1]) ? c.Y(p[1]) : null])), class: "l", stroke: MOD, "stroke-width": 1.8 }));
    if (yr) for (const p of band) dot(c.svg, c.X(p[0]), c.Y(p[1]), { r: 3, fill: MOD }, `${p[4]}: modelled ${num(p[1], x.dp)} ${x.unit}`);
    for (const p of q) dot(c.svg, c.X(p.x), c.Y(p.obs), { r: yr ? 4 : 2.8, fill: "#000" }, `${p.label}: observed ${num(p.obs, x.dp)}, modelled ${num(medOf(p), x.dp)} (${num(Math.min(...p.mod), x.dp)} to ${num(Math.max(...p.mod), x.dp)}) ${x.unit}`);
    $("#ts-note").innerHTML = `<b>Black dots</b>: observed. <b style="color:${MOD}">Blue line and band</b>: model median and range of the ten parameter sets${st === "month" && !yearly(m) ? ", every month" : yearly(m) ? ", every year" : ", for the months that were sampled"}. Yellow shading: held-out years. Grey shading: Puarenga dosing paused (September 2018 to November 2020).${st === "month" && !yearly(m) ? " Dots compare best with the skill table, which uses the model on sampled days only." : ""}`;
  }

  function drawScatter() {
    const m = S.m, x = MK[m], P = x.periods, all = P.flatMap((p, i) => pairs(m, p.from, p.to).map(q => ({ ...q, i }))), v = all.flatMap(p => [p.obs, medOf(p)]);
    if (!all.length) { $("#sc").innerHTML = ""; $("#sc-note").textContent = "No paired data for this choice."; return; }
    const y = range(v), tk = ticks(...y), c = frame($("#sc"), { W: 380, H: 330, x: y, y, xt: tk.map(t => [t, String(t).replace("-", "−")]), yl: `Modelled (${x.unit})`, xl: `Observed (${x.unit})`, label: `${x.label}: modelled against observed` });
    c.svg.append(sv("line", { x1: c.X(y[0]), y1: c.Y(y[0]), x2: c.X(y[1]), y2: c.Y(y[1]), stroke: "#000", "stroke-dasharray": "4 3" }));
    for (const p of all) dot(c.svg, c.X(p.obs), c.Y(medOf(p)), { r: stepOf(m) === "year" ? 4 : 2.8, fill: pcol(P, p.i), "fill-opacity": .75 }, `${p.label}: observed ${num(p.obs, x.dp)}, modelled ${num(medOf(p), x.dp)} ${x.unit}`);
    $("#sc-note").innerHTML = `On the dashed line the two agree; below it the model is too low. ${P.map((p, i) => `<span class="k"><i style="background:${pcol(P, i)}"></i>${span(p.from, p.to)}</span>`).join(" ")}`;
  }

  function drawSeason() {
    const m = S.m, x = MK[m], P = x.periods, sel = $("#speriod"), box = $("#sea").parentElement; box.hidden = yearly(m); if (yearly(m)) return;
    const i = S.p === "last" || !P[+S.p] ? P.length - 1 : +S.p; sel.innerHTML = ""; P.forEach((p, j) => sel.append(el("option", { value: j, textContent: `${span(p.from, p.to)} (${p.role})` }))); sel.value = i;
    const q = pairs(m, P[i].from, P[i].to, "Annual", "month"), R = [];
    for (let k = 0; k < 12; k++) { const mo = (6 + k) % 12 + 1, z = q.filter(p => p.mo === mo); if (!z.length) { R.push([k, null]); continue; } const o = z.map(p => p.obs), mm = D.meta.members.map((_, j) => mean(z.map(p => p.mod[j]))); R.push([k, mean(o), median(mm), Math.min(...mm), Math.max(...mm), Math.min(...o), Math.max(...o), z.length, mo]); }
    const g = R.filter(r => r[1] !== null); if (!g.length) { $("#sea").innerHTML = ""; $("#sea-note").textContent = "No paired data in this period."; return; }
    const c = frame($("#sea"), { W: 380, H: 330, x: [-.4, 11.4], y: range(g.flatMap(r => r.slice(1, 7))), xt: R.map((_, k) => [k, MON[(6 + k) % 12]]), yl: x.unit, xl: "Month (July to June)", label: `${x.label}: average for each month` });
    for (const r of g) c.svg.append(sv("line", { x1: c.X(r[0]), x2: c.X(r[0]), y1: c.Y(r[5]), y2: c.Y(r[6]), stroke: "#000", "stroke-opacity": .3, "stroke-width": 1.2 }));
    c.svg.append(sv("path", { d: area(g.map(r => [c.X(r[0]), c.Y(r[3]), c.Y(r[4])])), fill: MOD, "fill-opacity": .22 }), sv("path", { d: line(R.map(r => [c.X(r[0]), ok(r[2]) ? c.Y(r[2]) : null])), class: "l", stroke: MOD, "stroke-width": 2 }), sv("path", { d: line(R.map(r => [c.X(r[0]), ok(r[1]) ? c.Y(r[1]) : null])), class: "l", stroke: "#000", "stroke-width": 1.4 }));
    for (const r of g) dot(c.svg, c.X(r[0]), c.Y(r[1]), { r: 3.2, fill: "#000" }, `${MONL[r[8] - 1]}: observed ${num(r[1], x.dp)} (${num(r[5], x.dp)} to ${num(r[6], x.dp)}, ${r[7]} years), modelled ${num(r[2], x.dp)} ${x.unit}`);
    $("#sea-note").innerHTML = `Black: observed average for each month, with thin bars from the lowest to the highest year. <span style="color:${MOD};font-weight:600">Blue</span>: model median and parameter range.`;
  }

  function drawWhy() {
    const c = trust(S.m);
    $("#why-b").innerHTML = `<p>${badge(c.trust)} <span class="fine">trust grade</span></p><p>${badge(c.recent)} <span class="fine">2023–26 check</span></p><p><b>Use it for:</b> ${c.good}.</p><p><b>Not for:</b> ${c.bad.replace(/\.$/, "")}.</p>` +
      (c.problem ? `<p><b>Known problem:</b> ${c.problem}.</p>` : "") +
      `<p class="fine">Grade rests on: ${c.targets.map(t => t === "physics" ? "lake physics, which passed a split-sample test across contrasting climate years" : t).join("; ")}.${c.capped ? " It scored High in calibration but is capped at Low until the recent phosphorus shortfall is explained." : ""}</p>`;
  }

  function drawSkill() {
    const m = S.m, x = MK[m], P = x.periods, st = stepOf(m), t = $("#sk-t"), row = (lab, role, s, col) => {
      const rg = k => { const v = s.mem.map(z => z[k]).filter(ok); return v.length ? `${num(Math.min(...v), k === "bias" || k === "rmse" ? x.dp : 2, k === "bias")} to ${num(Math.max(...v), k === "bias" || k === "rmse" ? x.dp : 2, k === "bias")}` : ""; };
      const cell = (k, d, sg) => `<td class="num">${num(s[k], d, sg)}${ok(s[k]) && s.mem.length ? `<small>${rg(k)}</small>` : ""}</td>`;
      return `<tr><th scope="row"><i class="sw" style="background:${col}"></i>${lab}<small>${role}</small></th><td class="num">${s.n || 0}</td>` + (s.n ? `<td class="num">${num(s.obs, x.dp)}</td><td class="num">${num(s.mod, x.dp)}</td>${cell("bias", x.dp, true)}${cell("rmse", x.dp)}${cell("r", 2)}${cell("kge", 2)}${cell("ss", 2)}` : `<td colspan="7" class="fine">no paired data</td>`) + "</tr>"; };
    t.innerHTML = `<thead><tr><th>Period</th><th>${st === "year" ? "Years" : "Months"}</th><th>Observed</th><th>Modelled</th><th>Bias</th><th>RMSE</th><th>r</th><th>KGE</th><th>Skill against average</th></tr></thead><tbody>` +
      P.map((p, i) => row(span(p.from, p.to), p.role, skill(m, p.from, p.to), pcol(P, i))).join("") + "</tbody>";
    $("#sk-lede").innerHTML = `${x.label}, ${yearly(m) ? "whole year" : SEA[S.se][0].toLowerCase()}, ${st === "year" ? "yearly averages" : "monthly values"}${/TLI|%/.test(x.unit) ? "" : ` (${x.unit})`}. Large figures are for the ensemble median; small ones show the range across the ten parameter sets.`;
    const crit = { surf_tp: "0.3", surf_tp_nofloc: "0.3", surf_tn: "0.3" }[m];
    $("#sk-note").innerHTML = `${crit ? `Volume 2 of the report suggests a KGE of at least ${crit} for monthly values of this measure. ` : ""}Skill against average: above 0, the model beats guessing the observed average for ${st === "year" ? "the other years" : "that calendar month"}; below 0, it does not. A dash means too few values (12 months or 8 years are needed). <button type="button" class="linkbtn" id="ab2">What these mean</button>`;
    $("#ab2").onclick = () => $("#about").showModal();
  }

  function say() {
    const m = S.m, x = MK[m], p = x.periods.at(-1), s = skill(m, p.from, p.to); $("#p-title").textContent = x.label;
    if (!s.n) { $("#p-say").textContent = "No paired data in the most recent period for this choice."; return; }
    const lo = Math.min(...s.mem.map(z => z.bias)), hi = Math.max(...s.mem.map(z => z.bias)), side = lo > 0 ? "All ten parameter sets are too high." : hi < 0 ? "All ten parameter sets are too low." : "Some parameter sets are too high and some too low.";
    $("#p-say").innerHTML = `In ${span(p.from, p.to)} (${p.role})${S.se !== "Annual" && !yearly(m) ? `, ${SEA[S.se][0].toLowerCase()},` : ""} the model averages <b>${num(s.mod, x.dp)}</b> against <b>${num(s.obs, x.dp)} ${x.unit}</b> observed: ${diff(m, s)}. ${side}`;
  }

  // ---- controls
  const tabs = $("#groups"), fill = (sel, o) => { sel.innerHTML = ""; for (const [v, t] of o) sel.append(el("option", { value: v, textContent: t })); };
  for (const [g, lab] of Object.entries(GROUPS)) { const b = el("button", { type: "button", role: "tab", textContent: lab }); b.setAttribute("role", "tab"); b.dataset.g = g; b.onclick = () => { S.m = MS.find(x => x.group === g).key; draw(); }; tabs.append(b); }
  fill($("#season"), Object.entries(SEA).map(([k, v]) => [k, v[0]]));
  for (const [id, k] of [["#measure", "m"], ["#season", "se"], ["#step", "st"], ["#win", "w"], ["#speriod", "p"]]) $(id).onchange = e => { S[k] = e.target.value; draw(); };
  const about = $("#about"); $("#about-btn").onclick = () => about.showModal(); $("#about-x").onclick = () => about.close(); about.addEventListener("click", e => { if (e.target === about) about.close(); });
  const tip = $("#tip"); document.addEventListener("mousemove", e => { const t = e.target.closest?.("[data-tip]"); if (!t) { tip.hidden = true; return; } tip.hidden = false; tip.textContent = t.dataset.tip;
    tip.style.left = Math.min(e.clientX, innerWidth - tip.offsetWidth - 24) + "px"; tip.style.top = e.clientY + "px"; });

  let lastM = null;
  function draw() {
    if (lastM && MK[S.m].src !== MK[lastM].src) S.p = "last"; lastM = S.m;
    history.replaceState(null, "", "#" + new URLSearchParams(S));
    const g = MK[S.m].group; for (const b of tabs.children) b.setAttribute("aria-selected", b.dataset.g === g);
    fill($("#measure"), MS.filter(m => m.group === g).map(m => [m.key, m.label])); $("#measure").value = S.m;
    $("#season").value = yearly(S.m) ? "Annual" : S.se; $("#step").value = stepOf(S.m); $("#win").value = S.w; $("#season").disabled = $("#step").disabled = yearly(S.m);
    for (const r of $("#conf-t").querySelectorAll("tr[data-k]")) r.classList.toggle("on", r.dataset.k === S.m);
    say(); drawTS(); drawScatter(); drawSeason(); drawWhy(); drawSkill();
  }
  { const s = [S.se, S.st]; S.se = "Annual"; S.st = "month"; const t = skill("surf_tp", 2023, 2026); [S.se, S.st] = s;
    $("#tp-warn").innerHTML = `The largest warning is recent phosphorus: in 2023–26 modelled surface TP averages ${num(t.mod, 0)} mg/m³ against ${num(t.obs, 0)} observed, and the projections start from the end of that period.`; }
  confidence(); draw();
  $("#to-skill").onclick = e => { e.preventDefault(); $("#skill").scrollIntoView(); };
  if (fromViewer) (document.fonts?.ready || Promise.resolve()).then(() => $("#ts-sec").scrollIntoView({ behavior: "instant" }));
  let wide = innerWidth > 700; addEventListener("resize", () => { if (wide !== innerWidth > 700) { wide = !wide; drawTS(); } });
})();
