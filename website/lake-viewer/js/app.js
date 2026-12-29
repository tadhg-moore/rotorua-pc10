// Rotorua lake viewer: GLM-AED climate x alum runs (written by R/export_lake_viewer.R into data/bundle.js).
// Small multiples (rows = SSP, columns = 30-year period; one dot per climate model), a focus panel with the
// model spread, a year-by-year series and the seasonal cycle, month x depth change maps, and the alum dose-response.
(() => {
  const $ = s => document.querySelector(s);
  const el = (t, a = {}, h = "") => Object.assign(document.createElement(t), a, h ? { innerHTML: h } : {});
  const L = window.__LAKE;
  // the red bar wraps to two lines on narrower windows: keep the sticky controls just below it
  const barH = () => document.documentElement.style.setProperty("--bar", $("#top").offsetHeight + "px"); barH(); addEventListener("resize", barH);
  if (!L) { $("#lede").textContent = "The lake data could not be loaded. Run export_lake_viewer() (R/export_lake_viewer.R) and reload."; return; }
  const meta = L.meta, MS = meta.measures, MK = Object.fromEntries(MS.map(m => [m.key, m]));
  const SSP = { ssp126: ["SSP1-2.6", "low emissions", "#0072B2"], ssp245: ["SSP2-4.5", "intermediate", "#E69F00"], ssp370: ["SSP3-7.0", "high", "#D55E00"] };
  const GROUPS = { temp: "Temperature", strat: "Stratification", oxy: "Bottom oxygen", p: "Phosphorus", n: "Nitrogen", tli: "Trophic level" };
  const DOSE = { D1: "current dosing", D2: "half current dosing", D0: "no dosing" };
  const SEA = { Annual: ["Whole year", [1,2,3,4,5,6,7,8,9,10,11,12]], Summer: ["Summer (Dec–Feb)", [12,1,2]], Autumn: ["Autumn (Mar–May)", [3,4,5]],
                Winter: ["Winter (Jun–Aug)", [6,7,8]], Spring: ["Spring (Sep–Nov)", [9,10,11]] };
  const MDAYS = [31, 28.25, 31, 30, 31, 30, 31, 31, 30, 31, 30, 31];
  const MON = ["J","F","M","A","M","J","J","A","S","O","N","D"];
  const MINUS = "−";
  const lc = s => /^[A-Z][a-z]/.test(s) ? s[0].toLowerCase() + s.slice(1) : s;   // "Surface TP" -> "surface TP", "TLI4" unchanged
  const LOWER_WORSE = new Set(["bot_o2", "bot_o2_min", "secchi"]);
  // which month x depth profile goes with which measure
  const PROF = { surf_temp: "temp", bot_temp: "temp", vol_temp: "temp", surf_temp_max: "temp", strat_days: "temp", strat_run: "temp", drho: "temp",
    hypox_days: "OXY_oxy", anox_days: "OXY_oxy", bot_o2: "OXY_oxy", bot_o2_min: "OXY_oxy", surf_tp: "TOT_tp", vol_tp: "TOT_tp", p_export: "TOT_tp",
    surf_frp: "PHS_frp", bot_frp: "PHS_frp", sed_frp: "PHS_frp", surf_nh4: "NIT_amm", bot_nh4: "NIT_amm" };
  const PROFLAB = { temp: ["Temperature", "°C"], OXY_oxy: ["Dissolved oxygen", "g/m³"], TOT_tp: ["Total phosphorus", "mg/m³"],
    PHS_frp: ["FRP (DRP)", "mg/m³"], NIT_amm: ["Ammonium (NH4-N)", "mg/m³"] };

  // ---- state, kept in the URL hash
  const S = { g: "tli", m: "tli4", dose: "D1", se: "Annual", view: "change", base: "control", gcm: "median", s: "ssp370", p: "2055-84", dm: "", un: "all" };
  const readHash = () => { const q = new URLSearchParams(location.hash.slice(1)); for (const k in S) if (q.get(k)) S[k] = q.get(k);
    if (!MK[S.m]) S.m = "tli4"; S.g = MK[S.m].group; if (!meta.periods.includes(S.p)) S.p = meta.periods.at(-1); if (!SSP[S.s]) S.s = "ssp370"; };
  const writeHash = () => history.replaceState(null, "", "#" + new URLSearchParams(S));
  readHash();

  // the two no-change runs: "control" holds the 1997-2026 climate, "control2026" holds today's (2026)
  const CTL = () => S.base === "today" && L.annual.control2026_D1 ? "control2026" : "control";
  const ctlName = () => CTL() === "control2026" ? "today’s-climate (2026) control" : "control";
  const ctlWhat = () => CTL() === "control2026" ? "climate held at 2026" : "climate held at the 1997–2026 average";
  // ---- numbers
  const ok = x => x !== null && x !== undefined && !isNaN(x);
  const median = a => { const b = a.filter(ok).sort((x, y) => x - y), n = b.length; return n ? (n % 2 ? b[(n - 1) / 2] : (b[n / 2 - 1] + b[n / 2]) / 2) : null; };
  const mean = a => { const b = a.filter(ok); return b.length ? b.reduce((x, y) => x + y, 0) / b.length : null; };
  const pyears = p => { const [a, b] = p.split("-").map(Number); return [a, 2000 + b]; };
  const kindOf = m => MK[m].kind;
  const seasonOK = m => kindOf(m) !== "annual";
  const effSeason = m => seasonOK(m) ? S.se : "Annual";
  // a run's value for measure m over period p in season se
  function runVal(id, m, p, se = effSeason(m)) {
    if (kindOf(m) === "annual") {
      const [a, b] = pyears(p), a0 = meta.years[0]; return mean((L.annual[id]?.[m] || []).slice(a - a0, b - a0 + 1)); }
    return seasonal(L.monthly[id]?.[p]?.[m], m, se);
  }
  function seasonal(arr, m, se) {
    if (!arr) return null; const mons = SEA[se][1];
    if (kindOf(m) === "days") return mons.reduce((s, k) => s + (arr[k - 1] ?? 0), 0);
    let s = 0, w = 0; for (const k of mons) if (ok(arr[k - 1])) { s += arr[k - 1] * MDAYS[k - 1]; w += MDAYS[k - 1]; } return w ? s / w : null;
  }
  function histVal(m, se = effSeason(m)) {
    if (kindOf(m) === "annual") { const y = L.hist.years, i0 = y.indexOf(2007); return mean(L.hist.annual[m].slice(i0)); }
    return seasonal(L.hist.monthly[m], m, se);
  }
  const rid = (branch, dose) => `${branch}_${dose}`;
  const baseVal = (m, p, dose = S.dose) => S.base === "hist" ? histVal(m) : runVal(rid(CTL(), dose), m, p);
  // value for GCM g, SSP s, period p (change or value according to S.view)
  const cell = (m, s, p, g, dose = S.dose) => {
    if (L.unc && effSeason(m) === "Annual") { const v = L.unc.mem[rid(`${g}_${s}`, dose)]?.[p]?.[m]; if (!v) return null;
      if (S.view !== "change") return median(v);
      const b = S.base === "hist" ? L.unc.hist[m] : L.unc.mem[rid(CTL(), dose)]?.[p]?.[m];
      return b ? median(v.map((x, i) => ok(x) && ok(b[i]) ? x - b[i] : null)) : null; }
    const v = runVal(rid(`${g}_${s}`, dose), m, p); if (!ok(v)) return null;
    return S.view === "change" ? v - baseVal(m, p, dose) : v; };
  const cells = (m, s, p, dose) => meta.gcms.map(g => cell(m, s, p, g, dose));
  // ---- uncertainty: climate models and parameter sets (ensemble bundles). U.mem holds every parameter set's whole-year value per
  // run x period x measure; contrasts are paired within a parameter set, then summarised three ways:
  //   gcm  = one value per climate model (median over parameter sets)
  //   par  = one value per parameter set (median over climate models)
  //   all  = every climate model x parameter set combination
  const U = L.unc || null, NM = U ? U.members.length : 1;
  const SRC = { gcm: ["Climate models", "#0a4650"], par: ["Parameters", "#7a3b8f"], all: ["Combined", "#545555"] };
  const shownSrc = () => !U ? ["gcm"] : S.un === "all" ? ["gcm", "par", "all"] : S.un === "comb" ? ["all"] : [S.un];
  const DOSES = ["D0", "D2", "D1"].filter(d => Object.keys(L.annual).some(id => id.endsWith("_" + d) && !id.startsWith("control")));
  const memv = (id, m, p) => U?.mem[id]?.[p]?.[m] || null;
  const sub = (a, b) => a && b ? a.map((x, i) => ok(x) && ok(b[i]) ? x - b[i] : null) : null;
  const rng = a => { const b = (a || []).filter(ok); return b.length ? [Math.min(...b), Math.max(...b)] : null; };
  const summar = rows => {   // rows = [gcm][parameter set]
    const have = rows.filter(r => r && r.some(ok)); if (!have.length) return null;
    const gcm = rows.map(r => r ? median(r) : null), par = Array.from({ length: NM }, (_, i) => median(have.map(r => r[i]))), all = have.flat().filter(ok);
    return { rows, gcm, par, all, med: median(gcm) }; };   // the headline number, as in the grid
  const baseMem = (m, p, dose) => S.base === "hist" ? U?.hist[m] : memv(rid(CTL(), dose), m, p);
  // climate change (or value) under SSP s, and the effect of stopping alum (no dosing - current) under SSP s
  const uClim = (m, s, p, dose = S.dose, view = S.view) => U && summar(meta.gcms.map(g => { const v = memv(rid(`${g}_${s}`, dose), m, p);
    return view === "change" ? sub(v, baseMem(m, p, dose)) : v; }));
  const uAlum = (m, s, p) => U && summar(meta.gcms.map(g => sub(memv(rid(`${g}_${s}`, "D0"), m, p), memv(rid(`${g}_${s}`, "D1"), m, p))));
  // share of the variance across combinations: climate model, parameter set, and their interaction
  const shares = u => { const R = u.rows.filter(r => r && r.every(ok)); if (R.length < 2 || NM < 2) return null;
    const mu = mean(R.flat()), g = R.map(r => mean(r)), k = Array.from({ length: NM }, (_, i) => mean(R.map(r => r[i])));
    const ssg = NM * g.reduce((t, x) => t + (x - mu) ** 2, 0), ssp = R.length * k.reduce((t, x) => t + (x - mu) ** 2, 0);
    let sst = 0; for (const r of R) for (const x of r) sst += (x - mu) ** 2; if (!(sst > 0)) return null;
    return { gcm: ssg / sst, par: ssp / sst, int: Math.max(0, 1 - (ssg + ssp) / sst) }; };
  const pick = (vals) => S.gcm === "median" ? median(vals) : S.gcm === "spread" ? (Math.max(...vals.filter(ok)) - Math.min(...vals.filter(ok))) : vals[meta.gcms.indexOf(S.gcm)];
  const dp = m => MK[m].dp;
  const fmt = (v, m, sign = S.view === "change") => !ok(v) ? "–" : (sign && v > 0 ? "+" : v < 0 ? MINUS : "") + Math.abs(v).toFixed(dp(m));
  const unit = m => MK[m].unit;
  const isDays = m => MK[m].unit === "days";

  // ---- colour (orange = worse, blue = better for change; teal sequential for values)
  const hex = h => [1, 3, 5].map(i => parseInt(h.slice(i, i + 2), 16));
  const mix = (a, b, t) => a.map((x, i) => Math.round(x + (b[i] - x) * t));
  const rgb = c => `rgb(${c[0]},${c[1]},${c[2]})`;
  const ramp = stops => { const s = stops.map(hex), n = s.length - 1; return t => { t = Math.max(0, Math.min(1, t)); const k = Math.min(n - 1, Math.floor(t * n)); return rgb(mix(s[k], s[k + 1], t * n - k)); }; };
  const DIV = ramp(["#0072B2", "#7fb6d8", "#f1ece4", "#eaa36c", "#D55E00"]);
  const SEQ = ramp(["#e3f5f0", "#8fd0c4", "#2a8f9d", "#0a4650"]);
  const SPREAD = ramp(["#fbeaf2", "#CC79A7", "#6b2a4d"]);
  const colourFor = (m, lo, hi) => {
    if (S.gcm === "spread") return v => SPREAD(v / (hi || 1));
    if (S.view === "change") { const sgn = LOWER_WORSE.has(m) ? -1 : 1; return v => DIV(0.5 + 0.5 * sgn * v / (hi || 1)); }
    return v => SEQ((v - lo) / ((hi - lo) || 1));
  };

  // ---- controls
  const tabs = $("#groups");
  for (const [g, lab] of Object.entries(GROUPS)) { const b = el("button", { role: "tab", textContent: lab, type: "button" }); b.dataset.g = g;
    b.onclick = () => { S.g = g; S.m = MS.find(x => x.group === g).key; draw(); }; tabs.append(b); }
  const fill = (sel, opts) => { sel.innerHTML = ""; for (const [v, t] of opts) sel.append(el("option", { value: v, textContent: t })); };
  fill($("#season"), Object.entries(SEA).map(([k, v]) => [k, v[0]]));
  fill($("#gcm"), [["median", "Median of 6 models"], ...meta.gcms.map(g => [g, g]), ["spread", "Spread (largest − smallest)"]]);
  fill($("#dperiod"), meta.periods.map(p => [p, p.replace("-", "–")]));
  fill($("#dmeasure"), [["", "Same as above"], ...MS.map(m => [m.key, m.label])]);
  for (const [id, k] of [["#dose", "dose"], ["#season", "se"], ["#view", "view"], ["#base", "base"], ["#gcm", "gcm"], ["#measure", "m"], ["#dperiod", "p"], ["#dmeasure", "dm"], ["#unc", "un"]])
    $(id).onchange = e => { S[k] = e.target.value; draw(); };
  if (!U) $("#unc").closest("label").hidden = true;
  for (const o of [...$("#dose").options]) if (!DOSES.includes(o.value)) o.remove();
  const about = $("#about"); $("#about-btn").onclick = () => about.showModal(); $("#about-x").onclick = () => about.close();
  $("#about-cav").onclick = () => { about.showModal(); $("#cav").scrollIntoView({ block: "center" }); };
  about.addEventListener("click", e => { if (e.target === about) about.close(); });
  $("#phi").textContent = `phi ${meta.model_phi}`;
  const tip = $("#tip");
  document.addEventListener("mousemove", e => { const t = e.target.closest?.("[data-tip]"); if (!t) { tip.hidden = true; return; }
    tip.hidden = false; tip.style.left = e.clientX + "px"; tip.style.top = e.clientY + "px"; tip.textContent = t.dataset.tip; });

  // ---- small SVG chart helper
  const NS = "http://www.w3.org/2000/svg";
  const sv = (t, a = {}) => { const e = document.createElementNS(NS, t); for (const k in a) e.setAttribute(k, a[k]); return e; };
  const nice = (lo, hi, n = 5) => { if (!(hi > lo)) { hi = lo + 1; lo = lo - 1; } const st = Math.pow(10, Math.floor(Math.log10((hi - lo) / n))), e = [1, 2, 2.5, 5, 10].map(x => x * st).find(x => (hi - lo) / x <= n);
    const out = []; for (let v = Math.ceil(lo / e) * e; v <= hi + e * 1e-9; v += e) out.push(+v.toFixed(10)); return out; };
  function chart(box, o) {
    const W = o.w || 360, H = o.h || 200, ml = o.ylab ? 54 : 40, mr = 10, mt = 8, mb = o.xlab ? 40 : 22;
    const svg = sv("svg", { viewBox: `0 0 ${W} ${H}`, role: "img", "aria-label": o.label || "" });
    const X = x => ml + (x - o.x[0]) / (o.x[1] - o.x[0]) * (W - ml - mr), Y = y => mt + (1 - (y - o.y[0]) / (o.y[1] - o.y[0])) * (H - mt - mb);
    for (const b of o.bands || []) svg.append(sv("rect", { x: X(b[0]), y: mt, width: X(b[1]) - X(b[0]), height: H - mt - mb, class: "band" + (b[2] ? " on" : "") }));
    for (const t of o.yt) { svg.append(sv("line", { x1: ml, x2: W - mr, y1: Y(t), y2: Y(t), class: "gl" })); const tx = sv("text", { x: ml - 4, y: Y(t) + 3.5, "text-anchor": "end" }); tx.textContent = o.yf ? o.yf(t) : t; svg.append(tx); }
    if (o.zero && o.y[0] < 0 && o.y[1] > 0) svg.append(sv("line", { x1: ml, x2: W - mr, y1: Y(0), y2: Y(0), class: "ax" }));
    svg.append(sv("line", { x1: ml, x2: W - mr, y1: H - mb, y2: H - mb, class: "ax" }));
    for (const t of o.xt) { const tx = sv("text", { x: X(t[0]), y: H - mb + 14, "text-anchor": "middle" }); tx.textContent = t[1]; svg.append(tx); }
    for (const s of o.series) {
      if (s.area) { const q = s.area.filter(a => ok(a[1]) && ok(a[2])); if (!q.length) continue;
        const d = "M" + q.map(a => X(a[0]).toFixed(1) + "," + Y(a[2]).toFixed(1)).join("L") + "L" + q.slice().reverse().map(a => X(a[0]).toFixed(1) + "," + Y(a[1]).toFixed(1)).join("L") + "Z";
        const path = sv("path", { d, fill: s.color, "fill-opacity": s.op ?? .2, stroke: "none" }); if (s.tip) path.dataset.tip = s.tip; svg.append(path); continue; }
      const pts = s.pts.filter(p => ok(p[1])); if (!pts.length) continue;
      if (s.dots) { for (const p of pts) { const c = sv("circle", { cx: X(p[0]), cy: Y(p[1]), r: s.r || 3, fill: s.color, "fill-opacity": s.op ?? 1 }); if (s.tip) c.dataset.tip = s.tip(p); svg.append(c); } continue; }
      let d = "", pen = false; for (const p of s.pts) { if (!ok(p[1])) { pen = false; continue; } d += (pen ? "L" : "M") + X(p[0]).toFixed(1) + "," + Y(p[1]).toFixed(1); pen = true; }
      const path = sv("path", { d, class: "l", stroke: s.color, "stroke-width": s.w || 1.5, "stroke-opacity": s.op ?? 1 });
      if (s.dash) path.setAttribute("stroke-dasharray", s.dash); if (s.tip) path.dataset.tip = s.tip; svg.append(path);
      if (s.ends) for (const p of pts) { const c = sv("circle", { cx: X(p[0]), cy: Y(p[1]), r: s.ends, fill: s.color, "fill-opacity": s.op ?? 1 }); if (s.tip) c.dataset.tip = s.tip; svg.append(c); }
    }
    for (const n of o.marks || []) { svg.append(sv("line", { x1: X(n[0]), x2: X(n[0]), y1: mt, y2: H - mb, stroke: "#777", "stroke-width": .8, "stroke-dasharray": "2 2" }));
      const t = sv("text", { x: X(n[0]) + 3, y: H - mb - 4, "font-size": 8.5 }); t.textContent = n[1]; t.dataset.tip = n[2]; svg.append(t); }
    if (o.ylab) { const cy = mt + (H - mt - mb) / 2, t = sv("text", { x: 11, y: cy, "text-anchor": "middle", transform: `rotate(-90 11 ${cy})`, class: "axlab" }); t.textContent = o.ylab; svg.append(t); }
    if (o.xlab) { const t = sv("text", { x: ml + (W - ml - mr) / 2, y: H - 4, "text-anchor": "middle", class: "axlab" }); t.textContent = o.xlab; svg.append(t); }
    box.innerHTML = ""; box.append(svg);
  }
  const extent = (arrs, pad = 0.06) => { const v = arrs.flat().filter(ok); let lo = Math.min(...v), hi = Math.max(...v); const d = (hi - lo) || Math.abs(hi) * 0.1 || 1; return [lo - d * pad, hi + d * pad]; };

  // ---- draw
  function draw() {
    if (!seasonOK(S.m) && S.se !== "Annual") S.se = "Annual";
    if (S.view === "value" && S.gcm === "spread") S.gcm = "median";
    S.g = MK[S.m].group;
    if (!DOSES.includes(S.dose)) S.dose = "D1";
    writeHash();
    for (const b of tabs.children) b.setAttribute("aria-selected", b.dataset.g === S.g);
    fill($("#measure"), MS.filter(m => m.group === S.g).map(m => [m.key, m.label]));
    for (const [id, k] of [["#dose", "dose"], ["#season", "se"], ["#view", "view"], ["#base", "base"], ["#gcm", "gcm"], ["#measure", "m"], ["#dperiod", "p"], ["#dmeasure", "dm"], ["#unc", "un"]]) $(id).value = S[k];
    $("#season").disabled = !seasonOK(S.m); $("#season").title = seasonOK(S.m) ? "" : "This measure is a whole-year statistic";
    $("#base").disabled = S.view !== "change";
    $("#base-lab").textContent = S.base === "hist" ? "the historical model run (2007–26)" : `a control run with ${ctlWhat()}`;
    const m = S.m, u = unit(m);

    // trust grade of this measure (data/trust.js, shared with performance.html)
    const tr = window.__TRUST?.measures[m], dots = { High: "●●●", Medium: "●●○", Low: "●○○", None: "○○○" }, gb = g => `<span class="grade g-${g}"><i aria-hidden="true">${dots[g]}</i> ${g}</span>`;
    $("#trust").hidden = !tr;
    if (tr) $("#trust").innerHTML = `<span><b>Trust in ${lc(MK[m].label.replace(/ \(.*$/, ""))}:</b> ${gb(tr.trust)}</span>${tr.recent ? `<span>Check against 2023–26 data: ${gb(tr.recent)}</span>` : ""}<span>Use for: ${lc(tr.good)}.</span><a href="performance.html#m=${tr.perf}&from=viewer">See how it compares with measurements</a>`;

    // grid values and scale
    const V = {}; let all = [];
    for (const s of meta.ssps) for (const p of meta.periods) { const v = cells(m, s, p); V[s + p] = v; all.push(...v);
      if (U && effSeason(m) === "Annual" && S.gcm !== "spread") all.push(...(uClim(m, s, p)?.all || [])); }   // the scale holds every combination
    all = all.filter(ok);
    const shown = meta.ssps.flatMap(s => meta.periods.map(p => pick(V[s + p]))).filter(ok);
    let lo, hi;
    if (S.gcm === "spread") { lo = 0; hi = Math.max(...shown); }
    else if (S.view === "change") { hi = Math.max(...all.map(Math.abs)) || 1; lo = -hi; }
    else { [lo, hi] = [Math.min(...all), Math.max(...all)]; }
    const col = colourFor(m, lo, hi);
    const stops = S.gcm === "spread" ? [0, .5, 1].map(t => SPREAD(t)) : S.view === "change" ? (LOWER_WORSE.has(m) ? [1, .5, 0] : [0, .5, 1]).map(t => DIV(t)) : [0, .33, .66, 1].map(t => SEQ(t));
    $("#ramp").style.background = `linear-gradient(90deg,${stops.join(",")})`;
    const tk = $("#ticks").children; const f0 = v => fmt(v, m, S.view === "change" && S.gcm !== "spread");
    tk[0].textContent = f0(lo); tk[1].textContent = S.view === "change" && S.gcm !== "spread" ? "0" : f0((lo + hi) / 2); tk[2].textContent = f0(hi) + " " + u;
    const baseTxt = S.base === "hist" ? "the historical run, 2007–26" : `the ${ctlName()} run at ${DOSE[S.dose]}`;
    $("#leg-note").textContent = S.gcm === "spread" ? `Spread between the six climate models (${u}).` :
      S.view === "change" ? `Change in ${lc(MK[m].label)} compared with ${baseTxt}, ${SEA[effSeason(m)][0].toLowerCase()}. Orange = worse for water quality, blue = better.` :
      `${MK[m].label}, ${SEA[effSeason(m)][0].toLowerCase()}, period average (${u}).`;

    // small multiples
    const grid = $("#grid"); grid.innerHTML = "";
    grid.append(el("div"));
    for (const p of meta.periods) grid.append(el("div", { className: "colh", textContent: p.replace("-", "–") }));
    const [x0, x1] = S.view === "change" ? [lo, hi] : [lo - (hi - lo) * .05, hi + (hi - lo) * .05];
    for (const s of meta.ssps) {
      grid.append(el("div", { className: "rowh" }, `${SSP[s][0]}<small>${SSP[s][1]}</small>`));
      for (const p of meta.periods) {
        const v = V[s + p], val = pick(v);
        const b = el("button", { className: "tile", type: "button" }); b.setAttribute("aria-pressed", s === S.s && p === S.p);
        const u0 = U && effSeason(m) === "Annual" ? uClim(m, s, p) : null;
        const src = u0 ? shownSrc() : ["gcm"], W = 200, RH = 14, H = Math.max(46, 8 + src.length * RH), X = x => 26 + (x - x0) / ((x1 - x0) || 1) * (W - 34);
        const svg = sv("svg", { viewBox: `0 0 ${W} ${H}`, class: "strip" });
        svg.append(sv("rect", { x: 0, y: 0, width: W, height: H, fill: ok(val) ? col(val) : "#eee" }));
        if (S.view === "change") svg.append(sv("line", { x1: X(0), x2: X(0), y1: 3, y2: H - 3, stroke: "#000", "stroke-opacity": .35 }));
        const lines = [];
        src.forEach((k, j) => {
          const vals = k === "gcm" ? v : u0[k], y = H / 2 + (j - (src.length - 1) / 2) * RH, r = rng(vals); if (!r) return;
          if (u0) { const t = sv("text", { x: 4, y: y + 3.5, "font-size": 9, fill: "#000" }); t.textContent = { gcm: "clim", par: "par", all: "both" }[k]; svg.append(t); }
          svg.append(sv("line", { x1: X(r[0]), x2: X(r[1]), y1: y, y2: y, stroke: "#000", "stroke-width": 1.2 }));
          vals.forEach((x, i) => { if (!ok(x)) return; const sel = k === "gcm" && S.gcm === meta.gcms[i];
            const c = sv("circle", { cx: X(x), cy: y, r: sel ? 4.5 : k === "all" ? 1.6 : 3, fill: k === "all" ? "#000" : "#fff", "fill-opacity": k === "all" ? .5 : 1, stroke: k === "all" ? "none" : "#000", "stroke-width": sel ? 2.2 : 1 });
            c.dataset.tip = `${k === "gcm" ? meta.gcms[i] : k === "par" ? "Parameter set " + (i + 1) : "One model x parameter set"}: ${fmt(x, m)} ${u}`; svg.append(c); });
          if (u0) lines.push(`${{ gcm: "clim", par: "par", all: "both" }[k]} ${fmt(r[0], m)} to ${fmt(r[1], m)}`);
        });
        const md = median(v);
        if (ok(md)) svg.append(sv("rect", { x: X(md) - 1, y: 4, width: 2, height: H - 8, fill: "#000", "fill-opacity": .6 }));
        b.append(svg);
        const gr = rng(v);
        const extra = S.gcm !== "median" ? "" : lines.length ? `<br>${lines.join("<br>")}` : gr ? ` · ${fmt(gr[0], m)} to ${fmt(gr[1], m)}` : "";
        b.append(el("span", { className: "tv" }, `${fmt(val, m, S.view === "change" && S.gcm !== "spread")} <small>${u}${extra}</small>`));
        b.onclick = () => { S.s = s; S.p = p; draw(); };
        grid.append(b);
      }
    }
    drawFocus(V); drawDrivers(); drawColumn(); drawDose(); drawSummary();
  }

  // ---- TLI4 split into its four terms (each term's change / 4; they add up to the TLI4 change)
  const TERMS = [["tl_c", "Chlorophyll", "#009E73"], ["tl_p", "Total phosphorus", "#CC79A7"], ["tl_n", "Total nitrogen", "#56B4E9"], ["tl_s", "Secchi depth", "#8c6d31"]];
  const termParts = (fn) => { const parts = TERMS.map(([k]) => fn(k)); return parts.every(ok) ? parts.map(x => x / 4) : null; };
  // climate: per SSP x period, median over models of (branch - baseline) for each term
  const climParts = (s, p) => TERMS.map(([k]) => median(meta.gcms.map(g => { const v = runVal(rid(`${g}_${s}`, S.dose), k, p), b = baseVal(k, p); return ok(v) && ok(b) ? (v - b) / 4 : null; })));
  const alumParts = (branch, p) => termParts(k => runVal(rid(branch, "D0"), k, p) - runVal(rid(branch, "D1"), k, p));
  const alumPartsSSP = (s, p) => { const all = meta.gcms.map(g => alumParts(`${g}_${s}`, p)).filter(Boolean); return TERMS.map((_, j) => median(all.map(a => a[j]))); };
  function drivers() {
    const clim = [], alum = [];
    for (const s of meta.ssps) for (const p of meta.periods) clim.push({ lab: `${SSP[s][0]} ${p.replace("-", "–")}`, col: SSP[s][2], on: p === S.p, parts: climParts(s, p) });
    for (const p of meta.periods) alum.push({ lab: `Control ${p.replace("-", "–")}`, col: "#000", on: p === S.p, parts: alumParts(CTL(), p) });
    for (const s of meta.ssps) for (const p of meta.periods) alum.push({ lab: `${SSP[s][0]} ${p.replace("-", "–")}`, col: SSP[s][2], on: p === S.p, parts: alumPartsSSP(s, p) });
    return { clim, alum };
  }
  function barChart(box, rows, lim) {
    const W = 460, lw = 118, rh = 17, gap = 6, top = 4, H = top + rows.length * rh + Math.floor(rows.length / 3) * gap + 40;
    const X = x => lw + (x + lim) / (2 * lim) * (W - lw - 12);
    const svg = sv("svg", { viewBox: `0 0 ${W} ${H}`, role: "img", "aria-label": "TLI4 change by term" });
    const ticks = nice(-lim, lim, 4).filter(t => Math.abs(t) <= lim + 1e-9);
    const y0 = top, yEnd = H - 38;
    for (const t of ticks) { svg.append(sv("line", { x1: X(t), x2: X(t), y1: y0, y2: yEnd, class: t === 0 ? "ax" : "gl" }));
      const tx = sv("text", { x: X(t), y: yEnd + 13, "text-anchor": "middle" }); tx.textContent = (t > 0 ? "+" : t < 0 ? MINUS : "") + Math.abs(t); svg.append(tx); }
    rows.forEach((r, i) => {
      const y = top + i * rh + Math.floor(i / 3) * gap;
      if (r.on) svg.append(sv("rect", { x: 2, y: y - 1, width: W - 4, height: rh, fill: "none", stroke: "#000", "stroke-width": 1, rx: 2 }));
      const t = sv("text", { x: lw - 6, y: y + rh / 2 + 3.5, "text-anchor": "end", fill: r.col, "font-weight": r.on ? 700 : 400 }); t.textContent = r.lab; svg.append(t);
      if (!r.parts || !r.parts.every(ok)) return;
      let pos = 0, neg = 0;
      r.parts.forEach((v, j) => { const a = v >= 0 ? pos : neg + v; if (v >= 0) pos += v; else neg += v;
        const rc = sv("rect", { x: X(a), y: y + 2, width: Math.max(0.5, X(a + Math.abs(v)) - X(a)), height: rh - 5, fill: TERMS[j][2] });
        rc.dataset.tip = `${r.lab}, ${TERMS[j][1].toLowerCase()}: ${fmt(v, "tli4", true)} TLI units`; svg.append(rc); });
      const tot = r.parts.reduce((a, b) => a + b, 0);
      const tk = sv("rect", { x: X(tot) - 1.5, y: y, width: 3, height: rh - 1, fill: "#000" }); tk.dataset.tip = `${r.lab}, TLI4: ${fmt(tot, "tli4", true)} TLI units`; svg.append(tk);
    });
    const xl = sv("text", { x: lw + (W - lw - 12) / 2, y: H - 3, "text-anchor": "middle", class: "axlab" }); xl.textContent = "Change in TLI4 (TLI units)"; svg.append(xl);
    box.innerHTML = ""; box.append(svg);
  }
  function drawDrivers() {
    $("#drivers").hidden = !TERMS.every(([k]) => MK[k]);   // bundles written before the terms were exported
    if ($("#drivers").hidden) return;
    const D = drivers();
    const k = $("#drv-key"); k.innerHTML = "";
    for (const [, lab, c] of TERMS) k.append(el("span", {}, `<i style="background:${c}"></i>${lab}`));
    k.append(el("span", {}, `<i style="background:#000;width:3px"></i>TLI4 change (sum)`));
    const ext = rows => rows.flatMap(r => r.parts && r.parts.every(ok) ? [r.parts.filter(v => v > 0).reduce((a, b) => a + b, 0), -r.parts.filter(v => v < 0).reduce((a, b) => a + b, 0)] : []);
    const lim = Math.max(...ext(D.clim), ...ext(D.alum), 0.01) * 1.08;
    barChart($("#drv-clim"), D.clim, lim); barChart($("#drv-alum"), D.alum, lim);
    const baseTxt = S.base === "hist" ? "the historical run (2007–26)" : `the control run (${ctlWhat()})`;
    $("#drv-clim-note").textContent = `Change from ${baseTxt}, both at ${DOSE[S.dose]}. Median of the six climate models for each term, so the bar total can differ slightly from the median TLI4 change shown above.`;
    $("#drv-alum-note").textContent = `No dosing minus current dosing in the same climate run: what current dosing is holding back. Positive = stopping alum makes TLI4 worse. Both charts share one scale.`;
    // plain words for the chosen period, highest SSP
    const s = meta.ssps.at(-1), cp = climParts(s, S.p), ap = alumPartsSSP(s, S.p), bp = alumParts(CTL(), S.p);
    const say = (parts) => { const tot = parts.reduce((a, b) => a + b, 0), ord = parts.map((v, j) => [v, j]).sort((a, b) => Math.abs(b[0]) - Math.abs(a[0]));
      const sh = j => Math.round(100 * parts[j] / tot);
      return { tot, txt: `${ord.slice(0, 2).map(([, j]) => `${TERMS[j][1].toLowerCase()} (${fmt(parts[j], "tli4", true)}, ${sh(j)}%)`).join(" and ")}` }; };
    if (cp.every(ok) && ap.every(ok) && bp && bp.every(ok)) {
      const a = say(cp), b = say(ap), c = say(bp), sec = cp[3];
      $("#drv-text").innerHTML = `Under ${SSP[s][0]} in ${S.p.replace("-", "–")} (${DOSE[S.dose]}), TLI4 changes from ${baseTxt} by <b>${fmt(a.tot, "tli4", true)}</b>, mostly through ${a.txt}. ` +
        `${sec < 0 ? "The Secchi term pulls the other way: modelled clarity improves slightly with warming even though chlorophyll rises, which is not yet explained. " : ""}` +
        `Stopping alum raises TLI4 by <b>${fmt(c.tot, "tli4", true)}</b> with no further warming and <b>${fmt(b.tot, "tli4", true)}</b> under ${SSP[s][0]}, mostly through ${b.txt}. ` +
        `Chlorophyll varies little in this model, so its term is probably understated in both.`;
    } else $("#drv-text").textContent = "";
  }

  function drawFocus(V) {
    const m = S.m, s = S.s, p = S.p, u = unit(m), v = V[s + p];
    $("#f-kicker").textContent = `${SSP[s][0]} · ${p.replace("-", "–")} · ${DOSE[S.dose]}`;
    $("#f-title").textContent = MK[m].label;
    const val = pick(v);
    $("#f-val").innerHTML = `${fmt(val, m, S.view === "change" && S.gcm !== "spread")}<small>${u}${S.view === "change" ? " change" : ""}${S.gcm === "median" ? " (median)" : S.gcm === "spread" ? " spread" : " · " + S.gcm}</small>`;
    drawMembers();
    // by model bars
    const box = $("#models"); box.innerHTML = "";
    const lim = Math.max(...v.filter(ok).map(Math.abs), 1e-9), base = S.view === "change" ? null : baseVal(m, p);
    const lo = S.view === "change" ? -lim : Math.min(...v.filter(ok), base ?? Infinity), hi = S.view === "change" ? lim : Math.max(...v.filter(ok), base ?? -Infinity);
    const pos = x => ((x - lo) / ((hi - lo) || 1)) * 100;
    const col = colourFor(m, lo, hi);
    const row = (name, x, cls = "") => { const r = el("div", { className: "mrow " + cls }); r.append(el("span", { textContent: name }));
      const bar = el("div", { className: "bar" });
      if (ok(x)) { const a = S.view === "change" ? Math.min(pos(0), pos(x)) : 0, w = S.view === "change" ? Math.abs(pos(x) - pos(0)) : pos(x);
        bar.append(el("i", { style: `left:${a}%;width:${Math.max(w, .8)}%;background:${S.view === "change" ? col(x) : "#2a8f9d"}` })); }
      if (S.view === "change") bar.append(el("b", { style: `left:${pos(0)}%` }));
      r.append(bar, el("span", { className: "v", textContent: fmt(x, m) })); box.append(r); };
    meta.gcms.forEach((g, i) => row(g, v[i]));
    row("Median", median(v), "med");
    if (S.view === "value") row(S.base === "hist" ? "Hist. 2007–26" : "Control", base, "med");

    // year by year: values (annual), hist + control + six models for the SSP, median bold
    const ys = meta.years, hy = L.hist.years, ann = id => L.annual[id]?.[m] || [];
    const isSeasonal = seasonOK(m) && S.se !== "Annual";
    const series = [], allv = [];
    const ctl = ann(rid(CTL(), S.dose)); allv.push(ctl);
    const hist = L.hist.annual[m] || []; allv.push(hist);
    const g6 = meta.gcms.map(g => ann(rid(`${g}_${s}`, S.dose))); allv.push(...g6);
    const medS = ys.map((_, i) => median(g6.map(a => a[i])));
    const smooth = (a, k = 5) => a.map((_, i) => mean(a.slice(Math.max(0, i - (k >> 1)), i + (k >> 1) + 1)));
    const showG = !U || S.un !== "par", showP = U && S.un !== "gcm";
    const bandS = U?.ann_band[`${s}_${S.dose}`]?.[m], bandC = U?.ann_band[`${CTL()}_${S.dose}`]?.[m];
    if (showP && bandS) { series.push({ area: ys.map((y, i) => [y, bandS.lo[i], bandS.hi[i]]), color: SSP[s][2], op: .28, tip: `Range across ${NM} parameter sets, ${SSP[s][0]}` }); allv.push(bandS.lo, bandS.hi); }
    if (showP && bandC) { series.push({ area: ys.map((y, i) => [y, bandC.lo[i], bandC.hi[i]]), color: "#000", op: .14, tip: "Control: range across parameter sets" }); allv.push(bandC.lo, bandC.hi); }
    series.push({ pts: hy.map((y, i) => [y, hist[i]]), color: "#888", w: 1.5, tip: "Historical run (observed weather and dosing)" });
    const obs = L.hist.obs?.[m] || (m === "tli4" ? L.hist.obs_tli4 : null);
    if (obs) series.push({ pts: hy.map((y, i) => [y, obs[i]]), color: "#000", dots: true, r: 2.2, tip: p => `Observed ${MK[m].label.replace(/^TLI term: /, "")} ${p[0]}: ${p[1].toFixed(2)}` });
    if (showG) g6.forEach((a, i) => series.push({ pts: ys.map((y, j) => [y, a[j]]), color: SSP[s][2], w: S.gcm === meta.gcms[i] ? 2.2 : 1, op: S.gcm === meta.gcms[i] ? 1 : .3, tip: `${meta.gcms[i]} ${SSP[s][0]}` }));
    series.push({ pts: ys.map((y, i) => [y, ctl[i]]), color: "#000", w: 1.4, op: .8, tip: `Control: ${ctlWhat()}` });
    series.push({ pts: ys.map((y, i) => [y, smooth(medS)[i]]), color: SSP[s][2], w: 3, tip: `Median of six models, ${SSP[s][0]} (5-year mean)` });
    const [ya, yb] = extent(allv); const yt = nice(ya, yb, 4);   // allv includes the parameter bands
    chart($("#f-ts"), { w: 360, h: 190, x: [1989, 2084], y: [Math.min(ya, yt[0]), Math.max(yb, yt.at(-1))], yt, xt: [[1990, "1990"], [2026, "2026"], [2050, "2050"], [2084, "2084"]],
      bands: meta.periods.map(q => { const [a, b] = pyears(q); return [a - 0.5, b + 0.5, q === p]; }), series, label: "Annual values",
      marks: [[2027, "2027: El Niño weather year", "HY2027 (Jul 2026–Jun 2027) repeats the weather of 1982–83, a strong El Niño year, in every scenario and both controls"]] });
    $("#f-ts-note").innerHTML = `Annual (hydrological-year) values${isSeasonal ? ", whole year" : ""}: <span style="color:#888">grey</span> historical run, black control, <span style="color:${SSP[s][2]}">${SSP[s][0]}</span> models (thin) and their median (thick, 5-year mean)${obs ? "; dots = observed (lake mean of sites)" : ""}.${U ? (showP ? " Coloured and dark bands: range across parameter sets." : " Parameter range hidden.") : ""} Shaded: the three periods (darker where they overlap). The dip in <b>2027</b> is deliberate: that year repeats the weather of 1982–83, a strong El Niño year, because one was under way in 2026.`;

    // through the year (not for annual-only statistics)
    $("#f-sea-wrap").hidden = !seasonOK(m);
    if (seasonOK(m)) {
      const ord = [7, 8, 9, 10, 11, 12, 1, 2, 3, 4, 5, 6];
      const mv = id => (L.monthly[id]?.[p]?.[m] || []);
      const cm = mv(rid(CTL(), S.dose)), gm = meta.gcms.map(g => mv(rid(`${g}_${s}`, S.dose))), hm = L.hist.monthly[m] || [];
      const mbS = U?.mon_band[`${s}_${S.dose}`]?.[p]?.[m], mbC = U?.mon_band[`${CTL()}_${S.dose}`]?.[p]?.[m];
      const bands = [];
      if (showP && mbS) bands.push({ area: ord.map((k, i) => [i, mbS.lo[k - 1], mbS.hi[k - 1]]), color: SSP[s][2], op: .28, tip: `Range across parameter sets, ${SSP[s][0]}` });
      if (showP && mbC) bands.push({ area: ord.map((k, i) => [i, mbC.lo[k - 1], mbC.hi[k - 1]]), color: "#000", op: .14, tip: "Control: range across parameter sets" });
      const ser = [...bands, { pts: ord.map((k, i) => [i, hm[k - 1]]), color: "#888", w: 1.5, tip: "Historical run 2007–26" },
        ...(showG ? gm : []).map((a, j) => ({ pts: ord.map((k, i) => [i, a[k - 1]]), color: SSP[s][2], w: 1, op: .3, tip: meta.gcms[j] })),
        { pts: ord.map((k, i) => [i, cm[k - 1]]), color: "#000", w: 1.6, tip: "Control" },
        { pts: ord.map((k, i) => [i, median(gm.map(a => a[k - 1]))]), color: SSP[s][2], w: 3, tip: `Median, ${SSP[s][0]}` }];
      const [a, b] = extent([cm, hm, ...gm, ...(showP ? [mbS?.lo || [], mbS?.hi || [], mbC?.lo || [], mbC?.hi || []] : [])]); const yt2 = nice(a, b, 4);
      chart($("#f-sea"), { w: 360, h: 170, x: [-0.3, 11.3], y: [Math.min(a, yt2[0]), Math.max(b, yt2.at(-1))], yt: yt2, xt: ord.map((k, i) => [i, MON[k - 1]]), series: ser,
        bands: SEA[S.se][1].length < 12 ? SEA[S.se][1].map(k => { const i = ord.indexOf(k); return [i - .5, i + .5, true]; }) : [], label: "Seasonal cycle" });
      $("#f-sea-note").textContent = `Monthly ${isDays(m) ? "days per month" : "means"}, ${p.replace("-", "–")}, July to June. Black = control, grey = historical run 2007–26.`;
    }
  }

  // ---- focus panel: climate-model, parameter and combined spread for the selected scenario and period (whole year)
  function stripRow(svg, y, vals, X, k, m, label) {
    const r = rng(vals); if (!r) return; const colr = SRC[k][1];
    const t = sv("text", { x: 2, y: y + 3.5, "font-size": 11, fill: "#000" }); t.textContent = SRC[k][0]; svg.append(t);
    svg.append(sv("line", { x1: X(r[0]), x2: X(r[1]), y1: y, y2: y, stroke: colr, "stroke-width": 2 }));
    vals.forEach((x, i) => { if (!ok(x)) return; const c = sv("circle", { cx: X(x), cy: y, r: k === "all" ? 2.2 : 3.6, fill: colr, "fill-opacity": k === "all" ? .45 : .9 });
      c.dataset.tip = `${label(k, i)}: ${fmt(x, m, true)} ${unit(m)}`; svg.append(c); });
    const md = median(vals); svg.append(sv("rect", { x: X(md) - 1.2, y: y - 7, width: 2.4, height: 14, fill: "#000" }));
  }
  function uncBlock(box, title, u, m, signed) {
    const src = shownSrc(), all = rng(u.all); if (!all) return;
    let [lo, hi] = all; if (signed) { lo = Math.min(lo, 0); hi = Math.max(hi, 0); }
    const pad = (hi - lo) * .06 || 1; lo -= pad; hi += pad;
    const W = 360, RH = 20, H = src.length * RH + 20, X = x => 92 + (x - lo) / (hi - lo) * (W - 100);
    const svg = sv("svg", { viewBox: `0 0 ${W} ${H}`, role: "img", "aria-label": title });
    for (const t of nice(lo, hi, 4)) { if (t < lo || t > hi) continue; svg.append(sv("line", { x1: X(t), x2: X(t), y1: 2, y2: H - 16, class: t === 0 ? "ax" : "gl" }));
      const tx = sv("text", { x: X(t), y: H - 4, "text-anchor": "middle" }); tx.textContent = (signed && t > 0 ? "+" : t < 0 ? MINUS : "") + Math.abs(t); svg.append(tx); }
    const label = (k, i) => k === "gcm" ? meta.gcms[i] : k === "par" ? `Parameter set ${i + 1}` : "One model x parameter set";
    src.forEach((k, j) => stripRow(svg, 10 + j * RH, k === "gcm" ? u.gcm : u[k], X, k, m, label));
    box.append(el("p", { className: "fine" }, `<b>${title}</b>: median ${fmt(u.med, m, signed)} ${unit(m)}. ` +
      src.map(k => { const r = rng(k === "gcm" ? u.gcm : u[k]); return `${SRC[k][0].toLowerCase()} ${fmt(r[0], m, signed)} to ${fmt(r[1], m, signed)}`; }).join("; ") + "."));
    box.append(svg);
    const sh = shares(u);
    if (sh && (S.un === "all" || S.un === "comb")) {
      const pc = x => Math.round(100 * x);
      const bar = el("div", { style: "display:flex;height:10px;border-radius:3px;overflow:hidden;margin:4px 0" });
      bar.append(el("i", { style: `width:${100 * sh.gcm}%;background:${SRC.gcm[1]}` }), el("i", { style: `width:${100 * sh.par}%;background:${SRC.par[1]}` }), el("i", { style: `width:${100 * sh.int}%;background:#c9c4bb` }));
      box.append(bar, el("p", { className: "fine" }, `Where the variation between combinations comes from: <b style="color:${SRC.gcm[1]}">climate model ${pc(sh.gcm)}%</b>, <b style="color:${SRC.par[1]}">parameters ${pc(sh.par)}%</b>, interaction ${pc(sh.int)}% (grey).`));
    }
  }
  function drawMembers() {
    const box = $("#f-par"); box.innerHTML = ""; if (!U) return;
    const m = S.m, s = S.s, p = S.p, c = uClim(m, s, p, S.dose, "change"), a = uAlum(m, s, p);
    box.append(el("h3", { textContent: "Uncertainty (whole year)" }));
    if (c) uncBlock(box, `Change from ${S.base === "hist" ? "the historical run" : "the control"} at ${DOSE[S.dose]}`, c, m, true);
    if (a) uncBlock(box, "Stopping alum (no dosing minus current)", a, m, true);
    box.append(el("p", { className: "fine", textContent: `${meta.gcms.length} climate models, ${NM} parameter sets, ${meta.gcms.length * NM} combinations. Neither range includes error in the model's structure, the choice of weather years or future catchment loads.` }));
  }

  function drawColumn() {
    const pv = PROF[S.m] || ({ p: "TOT_tp", n: "NIT_amm", tli: "TOT_tp" })[S.g] || "temp";
    const [lab, u] = PROFLAB[pv]; const nb = meta.depth_bins.length;
    const key = (g, d = S.dose) => `${g}|${d}|${S.p}`;
    const ctl = S.base === "hist" ? L.profiles["hist|hist|2007-26"]?.[pv] : L.profiles[key(CTL())]?.[pv];
    $("#col-note").textContent = `${lab} by month (July to June, left to right) and depth (surface at the top, 28 m at the bottom), ${S.p.replace("-", "–")}, ${DOSE[S.dose]}. First panel: ${S.base === "hist" ? "the historical run, 2007–26" : "the control run"}. Others: median change for each scenario. ${pv === "TOT_tp" ? "Profile TP leaves out the small refractory pool and phosphorus on alum floc, so it is lower than the TP figures above when alum is dosed. " : ""}${PROF[S.m] ? "" : "This measure has no profile; showing the closest one."}`;
    const box = $("#col-grid"); box.innerHTML = "";
    const ord = [7, 8, 9, 10, 11, 12, 1, 2, 3, 4, 5, 6];
    const panels = [[S.base === "hist" ? "Historical run" : "Control", "value", ctl], ...meta.ssps.map(s => [SSP[s][0], "change", (() => { const a = L.profiles[key(s)]?.[pv]; return a && ctl ? a.map((x, i) => ok(x) && ok(ctl[i]) ? x - ctl[i] : null) : null; })()])];
    const vals = panels.filter(q => q[1] === "value").flatMap(q => q[2] || []).filter(ok), chg = panels.filter(q => q[1] === "change").flatMap(q => q[2] || []).filter(ok);
    const vlo = Math.min(...vals), vhi = Math.max(...vals), clim = Math.max(...chg.map(Math.abs), 1e-9);
    const worseDown = pv === "OXY_oxy";
    for (const [title, kind, arr] of panels) {
      const f = el("figure"); f.append(el("figcaption", {}, `${title}<small>${kind === "value" ? u : "change, " + u}</small>`));
      const W = 240, H = 180, cw = W / 12, ch = H / nb, svg = sv("svg", { viewBox: `0 0 ${W} ${H + 14}` });
      if (arr) ord.forEach((mo, ci) => { for (let b = 0; b < nb; b++) { const x = arr[(mo - 1) * nb + b]; if (!ok(x)) continue;
        const fillc = kind === "value" ? SEQ((x - vlo) / ((vhi - vlo) || 1)) : DIV(0.5 + 0.5 * (worseDown ? -1 : 1) * x / clim);
        const r = sv("rect", { x: ci * cw, y: b * ch, width: cw + .3, height: ch + .3, fill: fillc }); r.dataset.tip = `${MON[mo - 1]}, ${meta.depth_bins[b]}–${meta.depth_bins[b] + 2} m: ${kind === "change" && x > 0 ? "+" : ""}${x.toFixed(2)} ${u}`; svg.append(r); } });
      ord.forEach((mo, ci) => { if (ci % 2) return; const t = sv("text", { x: ci * cw + cw / 2, y: H + 11, "text-anchor": "middle", "font-size": 10, fill: "#545555" }); t.textContent = MON[mo - 1]; svg.append(t); });
      f.append(svg); box.append(f);
    }
    const lg = $("#col-legend"); lg.innerHTML = "";
    const ra = (stops, a, b, c) => { const d = el("div"); d.append(el("div", { className: "rampbar", style: `background:linear-gradient(90deg,${stops.join(",")})` }), el("div", { className: "tk" }, `<span>${a}</span><span>${b}</span><span>${c}</span>`)); return d; };
    lg.append(ra([0, .33, .66, 1].map(SEQ), vlo.toFixed(1), u, vhi.toFixed(1)),
      ra((worseDown ? [1, .5, 0] : [0, .5, 1]).map(DIV), MINUS + clim.toFixed(2), "0 (orange = worse)", "+" + clim.toFixed(2) + " " + u));
  }

  function drawDose() {
    const m = S.dm || S.m, p = S.p, u = unit(m), se = effSeason(m);
    const xs = [["D0", 0], ["D2", 0.5], ["D1", 1]].filter(([d]) => DOSES.includes(d));
    const branches = [...meta.ssps.flatMap(s => meta.gcms.map(g => [`${g}_${s}`, s, g]))];
    const ser = [], allv = [];
    // everything is an anomaly from the control run at current dosing (no further warming), so zero = today's level
    const target = runVal(rid(CTL(), "D1"), m, p, se), an = v => ok(v) ? v - target : v;
    for (const [b, s, g] of branches) { const pts = xs.map(([d, x]) => [x, an(runVal(rid(b, d), m, p, se))]); allv.push(pts.map(q => q[1]));
      ser.push({ pts, color: SSP[s][2], w: 1.2, op: .55, ends: 2.5, tip: `${g} ${SSP[s][0]}: ${pts.map(q => fmt(q[1], m, true)).join(" → ")} ${u}` }); }
    const cpts = xs.map(([d, x]) => [x, an(runVal(rid(CTL(), d), m, p, se))]); allv.push(cpts.map(q => q[1]));
    ser.push({ pts: [[0, 0], [1, 0]], color: "#000", w: 1.2, dash: "5 4", tip: `Current dosing, no further warming (reference): 0` });
    ser.push({ pts: cpts, color: "#000", w: 3, ends: 4, tip: `Control: ${cpts.map(q => fmt(q[1], m, true)).join(" → ")} ${u}` });
    for (const s of meta.ssps) { const pts = xs.map(([d, x]) => [x, an(median(meta.gcms.map(g => runVal(rid(`${g}_${s}`, d), m, p, se))))]);
      ser.push({ pts, color: SSP[s][2], w: 3.2, ends: 4, tip: `Median ${SSP[s][0]}: ${pts.map(q => fmt(q[1], m, true)).join(" → ")} ${u}` }); }
    // uncertainty bars on the scenario medians (paired against each parameter set's own control at current dosing)
    if (U && se === "Annual") {
      const t0 = memv(rid(CTL(), "D1"), m, p), src = shownSrc().filter(k => !(S.un === "all" && k === "gcm"));
      meta.ssps.forEach((s, j) => { for (const [d, x] of xs) { const u1 = summar(meta.gcms.map(g => sub(memv(rid(`${g}_${s}`, d), m, p), t0))); if (!u1) continue;
        for (const k of src) { const r = rng(k === "gcm" ? u1.gcm : u1[k]); if (!r) continue; const xx = x + (j - 1) * 0.018; allv.push(r);
          ser.push({ pts: [[xx, r[0]], [xx, r[1]]], color: SSP[s][2], w: k === "all" ? 1.2 : k === "par" ? 5 : 2.5, op: k === "par" ? .6 : .9, tip: `${SSP[s][0]}, ${SRC[k][0].toLowerCase()}: ${fmt(r[0], m, true)} to ${fmt(r[1], m, true)} ${u}` }); } } });
    }
    $("#dose-note").innerHTML = `Change in ${lc(MK[m].label)} (${u}) from the control run at current dosing, ${SEA[se][0].toLowerCase()}, ${p.replace("-", "–")}. Thick lines: median of six models for ${meta.ssps.map(s => `<span style="color:${SSP[s][2]};font-weight:600">${SSP[s][0]}</span>`).join(", ")}; black: control (so its height is the effect of alum alone). Dose on the x axis is a multiple of current (HY2022–25) dosing. ${DOSES.includes("D2") ? "Only three doses were run" : "Only no dosing and current dosing have been run so far"}, so the lines between them are straight by construction.${U && se === "Annual" ? (S.un === "gcm" ? " Vertical bars: range across climate models." : S.un === "par" ? " Vertical bars: range across parameter sets." : " Vertical bars: thick = range across parameter sets, thin = combined range; the faint lines show the climate models.") : ""}`;

    // second chart: x = lake surface warming at current dosing; y = change when alum is stopped (no dosing minus current), same branch
    const sgn = LOWER_WORSE.has(m) ? -1 : 1;
    const warm = b => runVal(rid(b, "D1"), "surf_temp", p, "Annual") - runVal(rid(CTL(), "D1"), "surf_temp", p, "Annual");
    const ben = b => runVal(rid(b, "D0"), m, p, se) - runVal(rid(b, "D1"), m, p, se);
    const cb = ben(CTL());
    const bs = branches.map(([b, s, g]) => [warm(b), ben(b), s, g]);
    const ss = meta.ssps.map(s => ({ pts: bs.filter(q => q[2] === s).map(q => [q[0], q[1], q[3]]), color: SSP[s][2], dots: true, r: 4.5, tip: q => `${q[2]} ${SSP[s][0]}: +${q[0].toFixed(2)} °C, change ${fmt(q[1], m, true)} ${u}` }));
    ss.push({ pts: [[0, cb, "Control"]], color: "#000", dots: true, r: 5, tip: q => `Control: change ${fmt(q[1], m, true)} ${u}` });
    const wx = [0, ...bs.map(q => q[0])], wy = [cb, ...bs.map(q => q[1])];
    const [xa, xb] = extent([wx]), xt2 = nice(Math.min(0, xa), xb, 4);
    // both charts share one y axis (same measure, same units, same range)
    const [ya, yb] = extent([...allv, wy, [0]]), yt = nice(ya, yb, 5), yr = [Math.min(ya, yt[0]), Math.max(yb, yt.at(-1))];
    const mshort = MK[m].label.replace(/ \(.*$/, ""), ylab = `Change in ${lc(mshort)} (${u})`;
    chart($("#dose-chart"), { w: 450, h: 300, x: [-0.06, 1.06], y: yr, yt, zero: true, ylab, xlab: "Alum dose (multiple of current dosing)",
      xt: [[0, "None"], [0.5, "Half"], [1, "Current"]], series: ser, label: "Dose-response" });
    chart($("#ben-chart"), { w: 360, h: 300, x: [Math.min(xa, xt2[0], 0), Math.max(xb, xt2.at(-1))], y: yr, yt, zero: true, ylab, xlab: "Lake surface warming vs control (°C)",
      xt: xt2.map(t => [t, (t > 0 ? "+" : "") + t]), series: ss, label: "Effect of stopping alum against warming" });
    $("#ben-note").textContent = `Change in ${lc(mshort)} (${u}) when alum is stopped (no dosing minus current dosing, same climate run), against how much warmer the lake surface is than the control in ${p.replace("-", "–")}. ${LOWER_WORSE.has(m) ? "Below zero = stopping alum makes it worse." : "Above zero = stopping alum makes it worse."} One dot per climate run; same y axis as the chart on the left.`;

    // plain words
    const share = !DOSES.includes("D2") ? [] : branches.map(([b]) => { const y0 = runVal(rid(b, "D0"), m, p, se), y5 = runVal(rid(b, "D2"), m, p, se), y1 = runVal(rid(b, "D1"), m, p, se); return (y0 - y5) / (y0 - y1); }).filter(x => ok(x) && isFinite(x));
    const resid = branches.map(([b]) => runVal(rid(b, "D1"), m, p, se) - target).filter(ok);
    const holds = resid.filter(v => sgn * v <= 0).length;
    const t = $("#dose-text"); t.innerHTML = "";
    const bv = bs.map(q => q[1]), bm = median(bv), lab = lc(MK[m].label), pp = p.replace("-", "–");
    t.append(el("p", {}, `With no further warming, stopping alum changes ${lab} by <b>${fmt(cb, m, true)} ${u}</b> relative to current dosing. In the climate runs the change is <b>${fmt(bm, m, true)} ${u}</b> (median; ${fmt(Math.min(...bv), m, true)} to ${fmt(Math.max(...bv), m, true)}), ${Math.abs(bm) > Math.abs(cb) ? "a larger effect: alum matters more as the lake warms" : "no larger an effect than today"}.`));
    if (share.length) t.append(el("p", {}, `Going from no dosing to half the current dose removes about <b>${Math.round(100 * median(share))}%</b> of the change between no dosing and current dosing (range ${Math.round(100 * Math.min(...share))}–${Math.round(100 * Math.max(...share))}%). ${median(share) > 0.55 ? "The response flattens at higher doses: the first half of the dose does most of the work." : median(share) < 0.45 ? "The response steepens at higher doses." : "The response is close to a straight line."}`));
    t.append(el("p", {}, `With current dosing, ${lab} in ${pp} is <b>${fmt(median(resid), m, true)} ${u}</b> from the control run (median; ${fmt(Math.min(...resid), m, true)} to ${fmt(Math.max(...resid), m, true)}). It stays at or better than the control (zero line) in <b>${holds} of ${branches.length}</b> climate runs. ${holds < branches.length ? "Where it does not, the dose needed lies above the range modelled, so these runs cannot say how much more would be needed." : ""}`));
  }

  function drawSummary() {
    const p = S.p, keys = ["surf_temp", "strat_days", "hypox_days", "bot_frp", "surf_tp", "surf_tn", "tli4"];
    $("#s-scope").textContent = `${p.replace("-", "–")}, ${DOSE[S.dose]}, compared with the ${ctlName()} run (same weather years, ${ctlWhat()}).`;
    const ul = $("#s-list"); ul.innerHTML = "";
    const save = [S.view, S.base, S.se]; S.view = "change"; S.base = save[1] === "today" ? "today" : "control"; S.se = "Annual";
    for (const k of keys) {
      const parts = meta.ssps.filter(s => cells(k, s, p).some(ok)).map(s => { const v = cells(k, s, p).filter(ok), md = median(v), agree = v.every(x => Math.sign(x) === Math.sign(md));
        return `${SSP[s][0]} ${fmt(md, k)} (${fmt(Math.min(...v), k)} to ${fmt(Math.max(...v), k)})${agree ? "" : ", models split"}`; });
      const hiS = meta.ssps.at(-1), uu = uClim(k, hiS, p, S.dose, "change");
      const spread = uu ? shownSrc().map(q => { const r = rng(q === "gcm" ? uu.gcm : uu[q]); return `${SRC[q][0].toLowerCase()} ${fmt(r[0], k, true)} to ${fmt(r[1], k, true)}`; }).join("; ") : "";
      ul.append(el("li", {}, `<b>${MK[k].label}</b> (${unit(k)}): ${parts.join("; ")}.${spread ? ` <span class="fine">${SSP[hiS][0]} uncertainty: ${spread}.</span>` : ""}`));
    }
    [S.view, S.base, S.se] = save;
  }

  draw();
})();
