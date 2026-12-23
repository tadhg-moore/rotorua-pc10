/* Interactive layer for report-volume-1.qmd and report-volume-2.qmd.
   The pages are complete without it: each chart is placed over the static figure (still in the page, the PDF
   and the Word file) and can be switched back. Data: report-data.js (scripts/build_report_data.R) or the
   table already on the page. Colours: Okabe-Ito blue and orange. */
(function () {
  "use strict";
  var BLUE = "#0072B2", ORANGE = "#D55E00", INK = "#52514e", GRID = "#e4e4e0";
  var NS = "http://www.w3.org/2000/svg";
  function svg(tag, a, parent, text) {
    var e = document.createElementNS(NS, tag);
    for (var k in a) e.setAttribute(k, a[k]);
    if (text != null) e.textContent = text;
    if (parent) parent.appendChild(e);
    return e;
  }
  function el(tag, cls, parent, text) {
    var e = document.createElement(tag);
    if (cls) e.className = cls;
    if (text != null) e.textContent = text;
    if (parent) parent.appendChild(e);
    return e;
  }
  function button(parent, text, fn) {
    var b = el("button", "rep-btn", parent, text);
    b.type = "button";
    b.addEventListener("click", function () { fn(b); });
    return b;
  }
  function step(max) {
    var p = Math.pow(10, Math.floor(Math.log10(max / 5))), r = max / 5 / p;
    return (r <= 1 ? 1 : r <= 2 ? 2 : r <= 5 ? 5 : 10) * p;
  }

  /* o: {x: labels, tickAt(i): text|null, series: [{name, y, color, dash, bar}], band: {name, lo, hi},
         target: {y, name}, unit, yLab, digits, aria, xName} */
  function chart(host, o) {
    var W = 760, H = 360, L = 58, R = 16, T = 26, B = 34, n = o.x.length;
    var stacked = o.series[0].bar;
    var box = el("div", "rep-chart", host), lg = el("div", "rep-legend", box);
    function key(name, color, isBox, op) {
      var s = el("span", "", lg), k = el("span", "rep-key" + (isBox ? " box" : ""), s);
      k.style.background = color; k.style.opacity = op || 1;
      s.appendChild(document.createTextNode(name));
    }
    o.series.forEach(function (s) { key(s.name, s.color, s.bar); });
    if (o.band) key(o.band.name, BLUE, true, 0.2);
    if (o.target) {
      var ts = el("span", "", lg); el("span", "rep-key rep-dash", ts);
      ts.appendChild(document.createTextNode(o.target.name));
    }

    var max = o.target ? o.target.y : 0;
    for (var i = 0; i < n; i++) {
      var tot = 0;
      o.series.forEach(function (s) { var v = s.y[i] || 0; tot = stacked ? tot + v : Math.max(tot, v); });
      max = Math.max(max, tot, o.band ? o.band.hi[i] : 0);
    }
    var st = step(max), top = Math.ceil(max / st) * st;
    var pw = W - L - R, ph = H - T - B;
    function X(i) { return stacked ? L + (i + 0.5) * pw / n : L + i * pw / (n - 1); }
    function Y(v) { return T + ph * (1 - v / top); }

    var g = svg("svg", { viewBox: "0 0 " + W + " " + H, "class": "rep-svg", tabindex: 0, role: "img",
      "aria-label": o.aria + " Use the left and right arrow keys to read values." }, box);
    for (var v = 0; v <= top + 1e-9; v += st) {
      svg("line", { x1: L, x2: W - R, y1: Y(v), y2: Y(v), stroke: v === 0 ? "#8a8a86" : GRID }, g);
      svg("text", { x: L - 8, y: Y(v) + 4, "text-anchor": "end" }, g, String(+v.toFixed(2)));
    }
    svg("text", { x: L, y: 13 }, g, o.yLab);
    for (i = 0; i < n; i++) {
      var t = o.tickAt(i);
      if (t != null) svg("text", { x: X(i), y: H - 12, "text-anchor": "middle" }, g, t);
    }
    if (o.shade) {
      svg("rect", { x: X(o.shade.from), y: T, width: W - R - X(o.shade.from), height: ph, fill: "#6b6b68", opacity: 0.09 }, g);
      svg("text", { x: W - R - 6, y: T + ph - 8, "text-anchor": "end" }, g, o.shade.name);
    }
    if (o.band) {
      var pts = o.band.hi.map(function (h, i) { return X(i) + "," + Y(h); })
        .concat(o.band.lo.map(function (l, i) { return X(i) + "," + Y(l); }).reverse());
      svg("polygon", { points: pts.join(" "), fill: BLUE, opacity: 0.15 }, g);
    }
    if (stacked) {
      var bw = Math.min(24, pw / n - 4);
      for (i = 0; i < n; i++) {
        var base = 0;
        o.series.forEach(function (s, j) {
          var val = s.y[i];
          if (!val) return;
          var gap = j && base ? 2 : 0, h = Y(base) - Y(base + val) - gap;
          if (h > 0) svg("rect", { x: X(i) - bw / 2, y: Y(base + val), width: bw, height: h, fill: s.color }, g);
          base += val;
        });
      }
    }
    if (o.target) {
      svg("line", { x1: L, x2: W - R, y1: Y(o.target.y), y2: Y(o.target.y), stroke: INK, "stroke-width": 1.5, "stroke-dasharray": "6 4" }, g);
    }
    if (!stacked) o.series.forEach(function (s) {
      var p = "", pen = false;
      s.y.forEach(function (v, i) {
        if (v == null) { pen = false; return; }
        p += (pen ? "L" : "M") + X(i).toFixed(1) + " " + Y(v).toFixed(1); pen = true;
      });
      svg("path", { d: p, fill: "none", stroke: s.color, "stroke-width": 2, "stroke-linejoin": "round" }, g);
    });
    var hair = svg("line", { y1: T, y2: T + ph, stroke: "#8a8a86", visibility: "hidden" }, g);
    var tip = el("div", "rep-tip", box); tip.hidden = true; tip.setAttribute("aria-live", "polite");
    var cur = -1;
    function row(value, name, color) {
      var r = el("div", "", tip);
      if (color) { var k = el("span", "rep-key", r); k.style.background = color; }
      el("b", "", r, value); r.appendChild(document.createTextNode(" " + name));
    }
    function show(i) {
      cur = i = Math.max(0, Math.min(n - 1, i));
      hair.setAttribute("x1", X(i)); hair.setAttribute("x2", X(i)); hair.setAttribute("visibility", "visible");
      tip.textContent = ""; tip.hidden = false;
      el("div", "", tip, (o.xName ? o.xName + " " : "") + o.x[i]);
      var sum = 0;
      o.series.forEach(function (s) {
        var v = s.y[i]; sum += v || 0;
        row(v == null ? "no data" : v.toFixed(o.digits) + " " + o.unit, s.tip || s.name, s.color);
      });
      if (stacked) row(sum.toFixed(o.digits) + " " + o.unit, "Total");
      if (o.band) row(o.band.lo[i].toFixed(o.digits) + "–" + o.band.hi[i].toFixed(o.digits), "lower–upper");
      if (o.target) row(String(o.target.y) + " " + o.unit, "sustainable load");
      var k = g.clientWidth / W, x = X(i) * k;
      var left = x + 12 + tip.offsetWidth > box.clientWidth ? x - 12 - tip.offsetWidth : x + 12;
      tip.style.left = Math.max(0, left) + "px"; tip.style.top = (lg.offsetHeight + 30 * k) + "px";
    }
    function hide() { tip.hidden = true; hair.setAttribute("visibility", "hidden"); }
    function at(e) {
      var r = g.getBoundingClientRect(), x = (e.clientX - r.left) * W / r.width - L;
      show(stacked ? Math.floor(x / (pw / n)) : Math.round(x / (pw / (n - 1))));
    }
    g.addEventListener("pointermove", at); g.addEventListener("pointerdown", at);
    g.addEventListener("pointerleave", hide); g.addEventListener("blur", hide);
    g.addEventListener("focus", function () { if (g.matches(":focus-visible")) show(cur < 0 ? n - 1 : cur); });
    g.addEventListener("keydown", function (e) {
      if (e.key === "ArrowLeft" || e.key === "ArrowRight") { e.preventDefault(); show(cur + (e.key === "ArrowLeft" ? -1 : 1)); }
      if (e.key === "Escape") hide();
    });
    return box;
  }

  function dataTable(host, o) {
    var w = el("div", "rep-scroll", host), t = el("table", "", w), h = el("tr", "", el("thead", "", t));
    w.tabIndex = 0; w.setAttribute("role", "region"); w.setAttribute("aria-label", "Data table");
    var cols = o.series.map(function (s) { return [s.name, s.y]; });
    if (o.band) cols.push(["Lower", o.band.lo], ["Upper", o.band.hi]);
    [o.xName || "Month"].concat(cols.map(function (c) { return c[0] + " (" + o.unit + ")"; })).forEach(function (x) { el("th", "", h, x); });
    var b = el("tbody", "", t);
    o.x.forEach(function (x, i) {
      var r = el("tr", "", b); el("td", "", r, x);
      cols.forEach(function (c) { el("td", "", r, c[1][i] == null ? "–" : c[1][i].toFixed(o.digits)); });
    });
    return w;
  }

  /* Put views above a static figure image, with buttons to switch between them */
  function overlay(id, views, staticName) {
    var fig = document.getElementById(id), img = fig && fig.querySelector("img");
    if (!img) return;
    var still = img.closest("a") || img, host = el("div", ""), tools = el("div", "rep-tools", host);
    still.parentNode.insertBefore(host, still);
    var panes = {}, btns = [];
    function pick(name) {
      still.style.display = name === staticName ? "" : "none";
      views.forEach(function (v) {
        if (v.name === name && !panes[v.name]) panes[v.name] = v.make(host);
        if (panes[v.name]) panes[v.name].style.display = v.name === name ? "" : "none";
      });
      btns.forEach(function (b) { b.setAttribute("aria-pressed", String(b.textContent === name)); });
    }
    views.map(function (v) { return v.name; }).concat(staticName).forEach(function (nm) {
      btns.push(button(tools, nm, function () { pick(nm); }));
    });
    return pick;
  }
  function overlayChart(id, o) {
    var pick = overlay(id, [
      { name: "Interactive chart", make: function (h) { return chart(h, o); } },
      { name: "Data table", make: function (h) { return dataTable(h, o); } }], "Report figure");
    if (pick) pick("Interactive chart");
  }

  function loads(D) {
    var hy = D.loads.hy;
    [["fig-loads-tn", "tn", 435, "t N/yr", "TN", 0], ["fig-loads", "tp", 37, "t P/yr", "TP", 1]].forEach(function (c) {
      var d = D.loads[c[1]];
      overlayChart(c[0], {
        x: hy, xName: "Year to June", tickAt: function (i) { return hy[i] % 10 === 0 ? hy[i] : null; },
        series: [{ name: "Without stormflow particulates (PC10 basis)", tip: "without stormflow", y: d.central, color: BLUE },
                 { name: "With stormflow particulates", tip: "with stormflow", y: d.storm, color: ORANGE }],
        band: { name: "Lower–upper estimate (PC10 basis)", lo: d.lower, hi: d.upper },
        shade: { from: hy.indexOf(2006), name: "Alum dosing" },
        target: { y: c[2], name: "Sustainable load, " + c[2] + " " + c[3] },
        unit: c[3], digits: c[5], yLab: "External " + c[4] + " load (" + c[3] + ")",
        aria: "Line chart of annual external " + c[4] + " load to Lake Rotorua, " + hy[0] + " to " + hy[hy.length - 1] + "."
      });
    });
  }
  function dose(D) {
    var m = D.dose.month;
    overlayChart("fig-alum-dosing", {
      x: m, tickAt: function (i) { return /-01$/.test(m[i]) && +m[i].slice(0, 4) % 2 === 0 ? m[i].slice(0, 4) : null; },
      series: [{ name: "Utuhina", y: D.dose.utuhina, color: BLUE }, { name: "Puarenga", y: D.dose.puarenga, color: ORANGE }],
      unit: "×1000 L/day", digits: 2, yLab: "Alum dosed, monthly mean (1000 L/day)",
      aria: "Line chart of monthly mean alum dose at the two plants, " + m[0] + " to " + m[m.length - 1] + "."
    });
  }
  function map() {
    var pick = overlay("fig-map", [{ name: "Interactive map", make: function (h) {
      var f = el("iframe", "rep-map", h);
      f.title = "Interactive map of Lake Rotorua and its catchment"; f.src = "figures/map_rotorua.html";
      f.addEventListener("load", function () {   // the map was made for a full slide: smaller legend and caption here
        var d = f.contentDocument; if (!d) return;
        var st = d.createElement("style");
        st.textContent = ".map-legend{font-size:11px!important;line-height:1.45!important;padding:6px 8px!important}.map-legend i{width:10px!important;height:10px!important;margin-right:5px!important}.map-step{font-size:13px!important;padding:5px 10px!important}";
        d.head.appendChild(st);
      });
      return f;
    } }], "Report figure");
    if (pick) pick("Report figure");
  }

  /* Volume II: annual dose chart, read from the table itself */
  function doseTable() {
    var f = document.getElementById("tbl-alum"), t = f && f.querySelector("table");
    if (!t) return;
    var x = [], u = [], p = [];
    t.querySelectorAll("tbody tr").forEach(function (r) {
      var c = r.cells; x.push(c[0].textContent.trim()); u.push(parseFloat(c[1].textContent)); p.push(parseFloat(c[2].textContent));
    });
    var host = el("div", ""); f.parentNode.insertBefore(host, f);
    chart(host, { x: x, xName: "Year", tickAt: function (i) { return i % 3 === 0 ? x[i] : null; },
      series: [{ name: "Utuhina", y: u, color: BLUE, bar: true }, { name: "Puarenga", y: p, color: ORANGE, bar: true }],
      unit: "t Al", digits: 1, yLab: "Aluminium dosed (t Al/yr)", aria: "Stacked bar chart of the annual aluminium dose in the table below." });
  }

  /* 2019 TLI grid: shade the cells, and compare any cell with the then-reference loads */
  function tliGrid() {
    var f = document.getElementById("tbl-tli2019"), t = f && f.querySelector("table");
    if (!t) return;
    t.classList.add("rep-heat");
    var tn = [].map.call(t.querySelectorAll("thead th"), function (h) { return h.textContent.trim(); });
    var cells = [], ref = null;
    t.querySelectorAll("tbody tr").forEach(function (r) {
      [].slice.call(r.cells, 1).forEach(function (c, j) {
        var d = { c: c, v: parseFloat(c.textContent), n: tn[j + 1], p: r.cells[0].textContent.trim() };
        cells.push(d); if (d.n === "554" && d.p === "39.7") ref = d;
      });
    });
    if (!ref || cells.some(function (d) { return isNaN(d.v); })) return;
    var vs = cells.map(function (d) { return d.v; }), lo = Math.min.apply(0, vs), hi = Math.max.apply(0, vs);
    var out = el("p", "rep-readout"); out.setAttribute("aria-live", "polite");
    out.textContent = "Darker cells have a higher TLI (poorer water quality). Select a cell to compare it with the 2019 reference loads.";
    t.parentNode.insertBefore(out, t);
    function sel(d) {
      cells.forEach(function (k) { k.c.classList.toggle("rep-sel", k === d); });
      var x = d.v - ref.v;
      out.textContent = "At " + d.n + " t N/yr and " + d.p + " t P/yr: TLI " + d.v.toFixed(2) +
        (d === ref ? " (the 2019 reference loads)." : ", " + Math.abs(x).toFixed(2) + (x < 0 ? " below" : " above") + " the 2019 reference (" + ref.v.toFixed(2) + ").") +
        " McBride et al. (2019), without alum.";
    }
    cells.forEach(function (d) {
      var a = 0.06 + 0.5 * (d.v - lo) / (hi - lo);
      d.c.classList.add("rep-cell"); d.c.style.backgroundColor = "rgba(0,114,178," + a.toFixed(2) + ")"; d.c.tabIndex = 0;
      d.c.addEventListener("click", function () { sel(d); });
      d.c.addEventListener("keydown", function (e) { if (e.key === "Enter" || e.key === " ") { e.preventDefault(); sel(d); } });
    });
  }

  /* Filter box on long tables (parameters, datasets) */
  function filters() {
    document.querySelectorAll("main table").forEach(function (t) {
      var rows = [].slice.call(t.querySelectorAll("tbody tr"));
      if (rows.length < 12 || t.closest(".rep-chart, .rep-scroll, #tbl-alum")) return;
      var i = el("input", "rep-filter"); i.type = "search"; i.placeholder = "Filter " + rows.length + " rows";
      i.setAttribute("aria-label", "Filter table rows");
      t.parentNode.insertBefore(i, t);
      i.addEventListener("input", function () {
        var q = i.value.trim().toLowerCase();
        rows.forEach(function (r) { r.style.display = r.textContent.toLowerCase().indexOf(q) < 0 ? "none" : ""; });
      });
    });
  }

  /* Buttons under the title: downloads, and hide the bracketed drafting notes */
  function bar() {
    var title = document.getElementById("title-block-header"), vol = document.body.innerHTML && location.pathname.match(/report-volume-\d/);
    if (!title || !vol) return;
    var b = el("div", "rep-bar"); title.parentNode.insertBefore(b, title.nextSibling);
    [["Download PDF", ".pdf"], ["Download Word", ".docx"]].forEach(function (x) {
      var a = el("a", "rep-btn", b, x[0]); a.href = vol[0] + x[1]; a.setAttribute("download", "");
    });
    var n = 0;
    document.querySelectorAll("main p, main li").forEach(function (p) {
      var s = p.textContent.trim();
      if (p.querySelector("p, li, table") || p.closest("figure, table")) return;
      if (/^\[[\s\S]*\]\.?$/.test(s) && p.children.length === 1 && p.firstElementChild.tagName === "EM") { p.classList.add("rep-note"); n++; }
    });
    if (n) button(b, "Hide drafting notes (" + n + ")", function (k) {
      var on = document.body.classList.toggle("rep-hide-notes");
      k.setAttribute("aria-pressed", String(on)); k.textContent = (on ? "Show" : "Hide") + " drafting notes (" + n + ")";
    });
  }

  document.addEventListener("DOMContentLoaded", function () {
    var D = window.REPORT_DATA;
    [bar, tliGrid, doseTable, filters, map, D && function () { loads(D); }, D && function () { dose(D); }].forEach(function (f) {
      if (f) try { f(); } catch (e) { console.error("report.js:", e); }
    });
  });
})();
