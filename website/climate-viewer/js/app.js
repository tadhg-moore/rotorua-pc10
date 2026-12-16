// Rotorua climate viewer: small multiples of gridded CMIP6 change (one map per scenario x period).
// No map library or basemap: each map is an SVG of the 5 km cells.
// Data: data/climate/manifest.json + one JSON per variable (written by R/export_climate_grid.R).
(async () => {
  const $ = s => document.querySelector(s);
  const el = (t, a = {}, h = "") => Object.assign(document.createElement(t), a, h ? { innerHTML: h } : {});
  // data/climate/bundle.js carries every data file, so the page also works opened straight from disk
  const json = u => window.__CLIMATE?.[u] ? Promise.resolve(window.__CLIMATE[u]) : fetch(u, { cache: "no-cache" }).then(r => { if (!r.ok) throw new Error(`${u} ${r.status}`); return r.json(); });
  const SSP = { ssp126: ["SSP1-2.6", "low emissions"], ssp245: ["SSP2-4.5", "intermediate"], ssp370: ["SSP3-7.0", "high"], ssp585: ["SSP5-8.5", "very high"] };
  const SEA = { Annual: "Whole year", Summer: "Summer (Dec–Feb)", Autumn: "Autumn (Mar–May)", Winter: "Winter (Jun–Aug)", Spring: "Spring (Sep–Nov)" };
  const MINUS = "−";

  let man;
  try { man = await json("data/climate/manifest.json"); }
  catch (e) { $("#lede").textContent = "The climate data could not be loaded. Run the climate_grid_export target and reload."; console.error(e); return; }
  const N = man.cells.lon.length, CS = man.cell_size, H = CS / 2;
  const inCatch = man.cells.catchment.map((c, i) => c ? i : -1).filter(i => i >= 0);
  const catchIdx = inCatch.length ? inCatch : [...Array(N).keys()];

  // ---- state (kept in the URL hash so a view can be shared)
  const first = man.variables.tas ? "tas" : Object.keys(man.variables)[0];
  const S = { v: first, s: man.ssps.includes("ssp245") ? "ssp245" : man.ssps[0], p: man.periods[1] || man.periods[0], se: "Annual", g: "median", view: "change", src: "gcm", pin: null };
  const readHash = () => { const q = new URLSearchParams(location.hash.slice(1));
    for (const k of ["v", "s", "p", "se", "g", "view", "src"]) if (q.get(k)) S[k] = q.get(k);
    S.pin = q.get("c") !== null && q.get("c") !== "" && +q.get("c") < N ? +q.get("c") : null; };
  const writeHash = () => { const q = new URLSearchParams({ v: S.v, s: S.s, p: S.p, se: S.se, g: S.g, view: S.view, src: S.src }); if (S.pin !== null) q.set("c", S.pin); history.replaceState(null, "", "#" + q); };
  readHash();

  // ---- colour
  const hex = h => [1, 3, 5].map(i => parseInt(h.slice(i, i + 2), 16));
  const mix = (a, b, t) => a.map((x, i) => Math.round(x + (b[i] - x) * t));
  const rgb = c => `rgb(${c[0]},${c[1]},${c[2]})`;
  const ramp = stops => { const s = stops.map(hex), n = s.length - 1; return t => { t = Math.max(0, Math.min(1, t)); const k = Math.min(n - 1, Math.floor(t * n)); return rgb(mix(s[k], s[k + 1], t * n - k)); }; };
  const PAL = {
    divUp: ["#0072B2", "#7fb6d8", "#f1ece4", "#eaa36c", "#D55E00"],   // positive = orange
    divDn: ["#D55E00", "#eaa36c", "#f1ece4", "#7fb6d8", "#0072B2"],   // positive = blue (wetter)
    seq: ["#fbe9d6", "#f0a35e", "#D55E00", "#7a2e00"],
    base: ["#e3f5f0", "#8fd0c4", "#2a8f9d", "#0a4650"],
    spread: ["#fbeaf2", "#CC79A7", "#6b2a4d"] };
  const wetter = v => v === "pr" || v === "hurs";

  // ---- data
  const cache = {};
  const ok = x => x !== null && x !== undefined && !isNaN(x);
  const median = a => { const b = a.filter(ok).sort((x, y) => x - y), n = b.length; return n ? (n % 2 ? b[(n - 1) / 2] : (b[n / 2 - 1] + b[n / 2]) / 2) : null; };
  const mean = a => { const b = a.filter(ok); return b.length ? b.reduce((x, y) => x + y, 0) / b.length : null; };
  // "Climate models": change from the GCM files vs 1995-2014 (portal style). "Model inputs": the monthly deltas
  // that drive the catchment and lake models (vs 1985-2014, 21 catchment cells only).
  const useInputs = d => S.src === "inputs" && S.view !== "base" && !!d.inputs;
  const CH = d => useInputs(d) ? d.changeInputs : d.change;
  const baseLab = d => useInputs(d) ? d.inputs.baseline : man.baseline;
  const cellGcm = (d, ssp, p, se, k, ch = CH(d)) => d.gcms.map(g => ch[ssp]?.[p]?.[se]?.[g]?.[k] ?? null);
  async function load(v) {
    if (cache[v]) return cache[v];
    const d = await json("data/climate/" + man.variables[v].file);
    if (d.inputs) { d.changeInputs = {}; for (const ssp in d.inputs.change) for (const p in d.inputs.change[ssp]) for (const se in d.inputs.change[ssp][p]) for (const g in d.inputs.change[ssp][p][se]) {
      const full = Array(N).fill(null); d.inputs.change[ssp][p][se][g].forEach((v, i) => full[d.inputs.cells[i]] = v);
      (((d.changeInputs[ssp] ??= {})[p] ??= {})[se] ??= {})[g] = full; } }
    let lo = Infinity, hi = -Infinity, sp = 0;
    for (const ch of [d.change, d.changeInputs].filter(Boolean)) for (const ssp of d.ssps) for (const p of d.periods) for (const se of d.seasons) for (let k = 0; k < N; k++) {
      const a = cellGcm(d, ssp, p, se, k, ch), m = median(a); if (m === null) continue;
      lo = Math.min(lo, m); hi = Math.max(hi, m);
      const b = a.filter(ok); sp = Math.max(sp, Math.max(...b) - Math.min(...b));
    }
    const lim = Math.max(Math.abs(lo), Math.abs(hi)) || 1;
    d.scale = lo >= -0.02 * hi ? { kind: "seq", lo: 0, hi } : { kind: "div", lo: -lim, hi: lim };
    d.spreadMax = sp || 1;
    d.baseRange = {}; for (const se of d.seasons) { const b = d.base[se].filter(ok); d.baseRange[se] = [Math.min(...b), Math.max(...b)]; }
    return cache[v] = d;
  }
  // value of one cell: {val, dis}
  function cellVal(d, k, ssp, p) {
    if (S.view === "base") return { val: d.base[S.se][k], dis: false };
    const a = cellGcm(d, ssp, p, S.se, k);
    if (S.g === "median") { const m = median(a), b = a.filter(ok);
      // dis: how many models point the opposite way to the median (0 = all agree; zero change counts as agreeing)
      const pos = b.filter(x => x > 0).length, neg = b.filter(x => x < 0).length;
      const dis = m === null ? 0 : m > 0 ? neg : m < 0 ? pos : Math.min(pos, neg);
      return { val: m, dis, n: b.length }; }
    if (S.g === "spread") { const b = a.filter(ok); return { val: b.length ? Math.max(...b) - Math.min(...b) : null, dis: false }; }
    const i = d.gcms.indexOf(S.g); return { val: i < 0 ? null : a[i], dis: false };
  }
  function colour(d) {
    if (S.view === "base") { const [lo, hi] = d.baseRange[S.se]; const f = ramp(PAL.base); return { f: v => f((v - lo) / (hi - lo || 1)), lo, hi, mid: null }; }
    if (S.g === "spread") { const f = ramp(PAL.spread); return { f: v => f(v / d.spreadMax), lo: 0, hi: d.spreadMax, mid: null }; }
    const sc = d.scale;
    if (sc.kind === "seq") { const f = ramp(PAL.seq); return { f: v => f((v - sc.lo) / (sc.hi - sc.lo || 1)), lo: sc.lo, hi: sc.hi, mid: null }; }
    const f = ramp(wetter(S.v) ? PAL.divDn : PAL.divUp); return { f: v => f((v - sc.lo) / (sc.hi - sc.lo)), lo: sc.lo, hi: sc.hi, mid: 0 };
  }
  const unitOf = d => S.view === "base" ? d.unit : (S.g === "spread" && d.kind === "pct" ? "% points" : d.change_unit);
  function fmt(x, d) {
    if (!ok(x)) return "no data";
    const dp = S.view === "base" ? ({ tas: 1, pr: 2, PETsrad: 2, sfcWind: 2, rsds: 0, hurs: 0 }[d.variable] ?? 1) : (d.kind === "pct" ? (Math.abs(x) < 10 ? 1 : 0) : 1);
    const s = Math.abs(x).toFixed(dp);
    const sign = S.view === "base" || S.g === "spread" ? (x < 0 ? MINUS : "") : (x < 0 ? MINUS : (+s === 0 ? "" : "+"));
    return sign + s;
  }
  // per-model value over the readout area (pinned cell or catchment mean)
  function areaVals(d, ssp, p) {
    const idx = S.pin !== null ? [S.pin] : catchIdx;
    if (S.view === "base") return [mean(idx.map(k => d.base[S.se][k]))];
    return d.gcms.map(g => mean(idx.map(k => CH(d)[ssp]?.[p]?.[S.se]?.[g]?.[k] ?? null)));
  }
  function areaMain(d, ssp, p) {
    const gv = areaVals(d, ssp, p), vals = gv.filter(ok);
    if (S.view === "base") return gv[0];
    if (S.g === "median") return median(gv);
    if (S.g === "spread") return vals.length ? Math.max(...vals) - Math.min(...vals) : null;
    return gv[d.gcms.indexOf(S.g)] ?? null;
  }

  // ---- geometry (degrees, longitude scaled by cos(latitude); the catchment outline is drawn over the cells)
  // The view is the Lake Rotorua catchment cells plus a one-cell border (clipped to the data), so the
  // catchment fills the maps. Border cells are drawn faded; averages use the catchment cells only.
  const ext = a => [Math.min(...a), Math.max(...a)];
  const [cl0, cl1] = ext(catchIdx.map(k => man.cells.lon[k])), [ca0, ca1] = ext(catchIdx.map(k => man.cells.lat[k]));
  const [dl0, dl1] = ext(man.cells.lon), [da0, da1] = ext(man.cells.lat);
  const lon0 = Math.max(cl0 - CS, dl0) - H, lon1 = Math.min(cl1 + CS, dl1) + H, lat0 = Math.max(ca0 - CS, da0) - H, lat1 = Math.min(ca1 + CS, da1) + H;
  const inView = k => man.cells.lon[k] > lon0 && man.cells.lon[k] < lon1 && man.cells.lat[k] > lat0 && man.cells.lat[k] < lat1;
  const isCatch = k => !inCatch.length || man.cells.catchment[k];
  const KX = Math.cos((lat0 + lat1) / 2 * Math.PI / 180), W = (lon1 - lon0) * KX, HT = lat1 - lat0;
  const px = lon => ((lon - lon0) * KX).toFixed(4), py = lat => (lat1 - lat).toFixed(4);
  let outline = "";   // the lake polygon, drawn over the cells
  try {
    const gj = await json("data/climate/lake.geojson");
    const rings = []; (gj.features || [gj]).forEach(f => { const g = f.geometry || f; (g.type === "Polygon" ? [g.coordinates] : g.coordinates).forEach(poly => poly.forEach(r => rings.push(r))); });
    outline = rings.map(r => "M" + r.map(c => `${px(c[0])} ${py(c[1])}`).join("L") + "Z").join("");
  } catch (e) { console.warn("no lake outline", e); }

  // dot opacity grows with the share of models that disagree: 1 of 6 faint, 3 of 6 (an even split) solid
  const disOp = r => Math.min(1, .2 + .8 * r.dis / (r.n / 2));
  // optional fixed basemap (img/basemap.png, see R/build_climate_basemap.R), drawn under the cells
  let bm = "";
  try {
    const b = await json("img/basemap.json");
    const [x0, y0, x1, y1] = b.bbox;
    bm = `<image class="bm" href="${b.file}" x="${px(x0)}" y="${py(y1)}" width="${((x1 - x0) * KX).toFixed(4)}" height="${(y1 - y0).toFixed(4)}" preserveAspectRatio="none"/>`;
    $("#credit").textContent = b.attribution; $("#credit").hidden = false; document.body.classList.add("has-bm");
  } catch (e) { /* no basemap: plain cells */ }

  function mapSVG(d, c, ssp, p, big) {
    let cells = "", dots = "";
    for (let k = 0; k < N; k++) {
      if (!inView(k)) continue;
      const r = cellVal(d, k, ssp, p), x = px(man.cells.lon[k] - H), y = py(man.cells.lat[k] + H);
      cells += `<rect class="cell${isCatch(k) ? "" : " out"}" data-k="${k}" x="${x}" y="${y}" width="${(CS * KX).toFixed(4)}" height="${CS}" fill="${r.val === null ? "#eee" : c.f(r.val)}"/>`;
      if (r.dis && isCatch(k)) dots += `<circle class="dis" cx="${px(man.cells.lon[k])}" cy="${py(man.cells.lat[k])}" r="${big ? .0042 : .0036}" fill-opacity="${disOp(r).toFixed(2)}"/>`;
    }
    const pin = S.pin !== null ? `<rect class="pin" x="${px(man.cells.lon[S.pin] - H)}" y="${py(man.cells.lat[S.pin] + H)}" width="${(CS * KX).toFixed(4)}" height="${CS}"/>` : "";
    return `<svg viewBox="0 0 ${W.toFixed(4)} ${HT.toFixed(4)}" data-s="${ssp}" data-p="${p}" role="img" aria-label="${big ? "Map of the catchment" : SSP[ssp]?.[0] + ", " + p}">${bm}${cells}${dots}<path class="lakepoly" d="${outline}"/>${pin}</svg>`;
  }

  // ---- controls
  const tip = $("#tip");
  const vbox = $("#vars");
  vbox.replaceChildren(...Object.entries(man.variables).map(([k, v]) => { const b = el("button", { type: "button", role: "tab", textContent: v.label.replace("Potential evapotranspiration", "Evaporation") }); b.dataset.v = k; b.onclick = () => { S.v = k; render(); }; return b; }));
  $("#season").replaceChildren(...man.seasons.map(s => el("option", { value: s, textContent: SEA[s] || s })));
  $("#season").onchange = e => { S.se = e.target.value; render(); };
  $("#gcm").replaceChildren(el("option", { value: "median", textContent: "Ensemble median" }), el("option", { value: "spread", textContent: "Spread (max − min)" }), ...man.gcms.map(g => el("option", { value: g, textContent: g })));
  $("#gcm").onchange = e => { S.g = e.target.value; render(); };
  $("#view").onchange = e => { S.view = e.target.value; render(); };
  $("#src").onchange = e => { S.src = e.target.value; render(); };
  $("#base").textContent = man.baseline; document.querySelectorAll(".bl").forEach(e => e.textContent = man.baseline);
  const about = $("#about"); $("#about-btn").onclick = () => about.showModal(); $("#about-x").onclick = () => about.close(); $("#about-dis").onclick = () => { about.showModal(); $("#dis-help").scrollIntoView({ block: "center" }); };
  about.addEventListener("click", e => { if (e.target === about) about.close(); });

  // hover value on any cell; click a cell in the large map to pin it
  let cur = null;
  document.addEventListener("mousemove", e => {
    const r = e.target.closest?.("rect.cell"); if (!r || !cur) { tip.hidden = true; return; }
    const svg = r.ownerSVGElement, c = cellVal(cur, +r.dataset.k, svg.dataset.s, svg.dataset.p);
    tip.hidden = false; tip.style.left = e.clientX + "px"; tip.style.top = e.clientY + "px";
    tip.textContent = `${fmt(c.val, cur)} ${unitOf(cur)}${c.dis ? ` · ${c.dis} of ${c.n} models disagree on the direction` : ""}`;
  });
  $("#f-map").addEventListener("click", e => { const r = e.target.closest("rect.cell"); if (!r) return; const k = +r.dataset.k; S.pin = S.pin === k ? null : k; render(); });

  // ---- drawing
  function draw() {
    const d = cur, c = colour(d), u = unitOf(d), base = S.view === "base";
    document.body.classList.toggle("base", base);
    // tabs and selects
    vbox.querySelectorAll("button").forEach(b => b.setAttribute("aria-selected", String(b.dataset.v === S.v)));
    $("#season").value = S.se; $("#view").value = S.view; $("#gcm").value = S.g; $("#gcm").disabled = base;
    // legend
    $("#ramp").style.background = `linear-gradient(90deg,${[...Array(11).keys()].map(i => c.f(c.lo + (c.hi - c.lo) * i / 10)).join(",")})`;
    const t = $("#ticks").children; t[0].textContent = fmt(c.lo, d); t[1].textContent = c.mid === 0 ? "0" : ""; t[2].textContent = fmt(c.hi, d) + " " + u;
    $("#leg-note").textContent = (base ? `Average ${d.label.toLowerCase()}, ${man.baseline}` : S.g === "spread" ? "Largest minus smallest model change" : `Change in ${d.label.toLowerCase()} since ${baseLab(d)}`)
      + "."
      + (useInputs(d) ? " Model inputs exist for the catchment cells only." : "");
    $("#dotkey").hidden = base || S.g !== "median";
    $("#base").textContent = baseLab(d); $("#src").value = S.src; $("#src").disabled = base || !d.inputs;
    // small multiples
    const g = $("#grid"), kids = [el("div")];
    d.periods.forEach(p => kids.push(el("div", { className: "colh", textContent: p })));
    d.ssps.forEach(s => {
      kids.push(el("div", { className: "rowh" }, `${SSP[s]?.[0] || s}<small>${SSP[s]?.[1] || ""}</small>`));
      d.periods.forEach(p => {
        const b = el("button", { type: "button", className: "tile", title: `${SSP[s]?.[0] || s}, ${p}` }, mapSVG(d, c, s, p, false) + `<span class="tv">${fmt(areaMain(d, s, p), d)}<small>${u}</small></span>`);
        b.setAttribute("aria-pressed", String(s === S.s && p === S.p)); b.onclick = () => { S.s = s; S.p = p; render(); }; kids.push(b);
      });
    });
    g.replaceChildren(...kids);
    // focus panel
    $("#f-kicker").textContent = base ? "Baseline" : `${SSP[S.s]?.[0] || S.s} · ${SSP[S.s]?.[1] || ""}`;
    $("#f-title").textContent = base ? `${man.baseline} average` : S.p;
    const where = S.pin !== null ? `Cell at ${man.cells.lat[S.pin].toFixed(2)}°, ${man.cells.lon[S.pin].toFixed(2)}°${man.cells.catchment[S.pin] ? " (in the catchment)" : ""}` : "Catchment average";
    $("#f-val").innerHTML = `${fmt(areaMain(d, S.s, S.p), d)}<small>${u} · ${where}</small>`;
    $("#f-map").innerHTML = mapSVG(d, c, S.s, S.p, true);
    $("#f-hint").textContent = S.pin !== null ? "Click the outlined cell again to go back to the catchment average." : "Click a square to look at that cell on its own. The blue shape is Lake Rotorua.";
    models(d, c, u);
    summary();
    writeHash();
  }
  function models(d, c, u) {
    const box = $("#models"), note = $("#f-note");
    if (S.view === "base") { box.replaceChildren(); note.textContent = `Average of the ${d.gcms.length} models over ${man.baseline}, ${(SEA[S.se] || S.se).toLowerCase()}.`; return; }
    const gv = areaVals(d, S.s, S.p), pos = v => Math.max(0, Math.min(1, (v - c.lo) / (c.hi - c.lo || 1))), z = pos(c.mid === 0 ? 0 : c.lo);
    const row = (name, v, cls = "", color) => { const r = el("div", { className: "mrow " + cls }); r.append(el("span", { textContent: name }));
      const bar = el("div", { className: "bar" }); if (ok(v)) { const a = Math.min(z, pos(v)), b = Math.max(z, pos(v)); bar.append(el("i")); bar.firstChild.style.cssText = `left:${a * 100}%;width:${Math.max((b - a) * 100, 1)}%;background:${color || c.f(v)}`; }
      if (c.mid === 0) { const m = el("b"); m.style.left = z * 100 + "%"; bar.append(m); }
      r.append(bar, el("span", { className: "v", textContent: ok(v) ? fmt(v, d) : "–" })); return r; };
    const rows = d.gcms.map((g, i) => row(g, gv[i], S.g === g ? "med" : ""));
    rows.push(row("Median", median(gv), "med", "#000"));
    box.replaceChildren(...rows);
    const vals = gv.filter(ok);
    note.textContent = `${(SEA[S.se] || S.se)}, ${S.pin !== null ? "this cell" : "catchment average"}. Models range from ${fmt(Math.min(...vals), d)} to ${fmt(Math.max(...vals), d)} ${u}.`;
  }

  // ---- plain-words summary for the chosen scenario, period and season (all variables)
  const TXT = {
    tas:     { up: "warmer", dn: "cooler", noun: "temperature", unit: " °C", dp: 1, kind: "diff", little: 0 },
    pr:      { up: "wetter", dn: "drier", noun: "rainfall", unit: "%", dp: 0, kind: "pct", little: 2 },
    sfcWind: { up: "windier", dn: "calmer", noun: "wind speed", unit: "%", dp: 0, kind: "pct", little: 2 },
    rsds:    { up: "sunnier", dn: "cloudier", noun: "sunshine", unit: "%", dp: 0, kind: "pct", little: 2 },
    hurs:    { up: "more humid", dn: "less humid", noun: "humidity", unit: " percentage points", dp: 1, kind: "diff", little: 0.5 },
    PETsrad: { up: "higher evaporative demand", dn: "lower evaporative demand", noun: "evaporative demand", unit: "%", dp: 0, kind: "pct", little: 2 } };
  const NUM = ["no", "one", "two", "three", "four", "five", "six", "seven", "eight"];
  async function summary() {
    const ds = {}; await Promise.all(Object.keys(man.variables).map(async v => ds[v] = await load(v)));
    const where = S.pin !== null ? "this cell" : "the Lake Rotorua catchment";
    const season = S.se === "Annual" ? "over the year as a whole" : `in ${S.se.toLowerCase()}`;
    const idx = S.pin !== null ? [S.pin] : catchIdx, items = [];
    for (const [v, t] of Object.entries(TXT)) {
      const d = ds[v]; if (!d) continue;
      const gv = d.gcms.map(g => mean(idx.map(k => CH(d)[S.s]?.[S.p]?.[S.se]?.[g]?.[k] ?? null))).filter(ok);
      if (!gv.length) continue;
      const m = median(gv), n = gv.length, lo = Math.min(...gv), hi = Math.max(...gv);
      const agree = gv.filter(x => Math.sign(x) === Math.sign(m)).length, little = Math.abs(m) < t.little;
      const num = x => (x < 0 ? MINUS : "") + Math.abs(x).toFixed(t.dp) + t.unit, rng = `${(lo < 0 ? MINUS : "+") + Math.abs(lo).toFixed(t.dp)} to ${(hi < 0 ? MINUS : "+") + Math.abs(hi).toFixed(t.dp)}${t.unit}`;
      const level = agree === n ? 2 : agree >= n - 1 ? 1 : 0;
      const amt = `${Math.abs(m).toFixed(t.dp)}${t.unit}`, dir = v === "PETsrad" ? (m > 0 ? "higher" : "lower") : (m > 0 ? t.up : t.dn);
      const body = little ? `little change.`
        : level === 0 ? `no clear direction. The models disagree (the middle estimate is about ${amt} ${dir}).`
        : `about ${amt} ${dir}. ${level === 2 ? `All ${NUM[n] || n} models agree on the direction.` : `Most models agree on the direction (${agree} of ${n}).`}`;
      items.push({ v, t, m, level, little, text: `<b>${t.noun[0].toUpperCase() + t.noun.slice(1)}:</b> ${body} <span class="fine">Models range from ${rng}.</span>` });
    }
    const sure = items.filter(i => !i.little && i.level >= 1), unsure = items.filter(i => !i.little && i.level === 0), small = items.filter(i => i.little);
    const list = a => a.length < 2 ? a.join("") : a.slice(0, -1).join(", ") + " and " + a[a.length - 1];
    const adj = sure.filter(i => i.v !== "PETsrad").map(i => i.m > 0 ? i.t.up : i.t.dn), pet = sure.find(i => i.v === "PETsrad");
    const petTxt = pet ? `${pet.m > 0 ? "higher" : "lower"} evaporative demand` : "";
    const change = adj.length ? list(adj) + (pet ? `, with ${petTxt}` : "") : (pet ? `little changed apart from ${petTxt}` : "little changed in the main variables");
    let overall = `By ${S.p.replace("-", "\u2013")} under ${SSP[S.s]?.[0] || S.s} (${SSP[S.s]?.[1] || ""} emissions), ${where} is projected to be ${change}, compared with ${baseLab(Object.values(ds)[0])}, ${season}.`;
    if (small.length) overall += ` There is little change in ${list(small.map(i => i.t.noun))}.`;
    if (unsure.length) overall += ` The models disagree on ${list(unsure.map(i => i.t.noun))}, so those changes are much less certain.`;
    $("#s-scope").textContent = `${SSP[S.s]?.[0] || S.s}, ${S.p}, ${SEA[S.se] || S.se}${S.pin !== null ? ", one cell" : ", catchment average"}. Follows the map you have selected above.`;
    $("#s-overall").textContent = overall;
    $("#s-list").replaceChildren(...items.map(i => el("li", { className: i.little ? "little" : "" }, i.text)));
  }

  async function render() {
    cur = await load(S.v);
    if (!cur.ssps.includes(S.s)) S.s = cur.ssps[0];
    if (!cur.periods.includes(S.p)) S.p = cur.periods[0];
    if (!cur.gcms.includes(S.g) && S.g !== "median" && S.g !== "spread") S.g = "median";
    draw();
  }
  addEventListener("hashchange", () => { readHash(); render(); });
  render();
})();
