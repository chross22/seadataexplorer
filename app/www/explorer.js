// Sea Data Explorer: drawing areas on the Explore map, clickable value boxes, and the shared sidebar.
//
// Marking areas. The server sends `areas_cfg` (the area being marked, its color, the tool, and the square grid:
// west edge, north edge, square size in degrees, and the ids of squares that hold ocean). With the Draw or Erase tool
// the map stops panning; pressing and dragging draws a box that snaps to whole squares, and releasing sends the box's
// square range as input$area_box. A click without a drag sends one square, which the server toggles. Hovering shows
// the square the next click will mark. With the Move map tool the map pans as usual.
(function () {
  "use strict";
  let cfg = null, map = null, drag = null, box = null, hover = null;
  const set = (id, v) => window.Shiny && Shiny.setInputValue(id, v, { priority: "event" });

  function snap(ll) {
    return { bc: Math.floor((ll.lng - cfg.xmin) / cfg.step), br: Math.floor((cfg.ymax - ll.lat) / cfg.step) };
  }
  function bounds(a, b) {
    const bc1 = Math.min(a.bc, b.bc), bc2 = Math.max(a.bc, b.bc), br1 = Math.min(a.br, b.br), br2 = Math.max(a.br, b.br);
    return { bc1, bc2, br1, br2,
             ll: [[cfg.ymax - (br2 + 1) * cfg.step, cfg.xmin + bc1 * cfg.step], [cfg.ymax - br1 * cfg.step, cfg.xmin + (bc2 + 1) * cfg.step]] };
  }
  const drawing = () => cfg && map && (cfg.tool === "draw" || cfg.tool === "erase");
  const colour = () => (cfg.tool === "erase" ? "#B3261E" : cfg.col);
  const isOcean = (s) => cfg.oceanSet.has(s.br * 1000 + s.bc);

  function apply() {
    if (!map || !cfg) return;
    const c = map.getContainer();
    if (drawing()) { map.dragging.disable(); c.classList.add("areas-drawing"); }
    else { map.dragging.enable(); c.classList.remove("areas-drawing"); clearHover(); }
    c.classList.toggle("areas-erase", cfg.tool === "erase");
    if (hover) hover.setStyle({ color: colour() });
  }
  function clearHover() { if (hover) { hover.remove(); hover = null; } }

  function down(e) {
    if (!drawing() || e.originalEvent.button !== 0) return;
    if (e.sourceTarget instanceof L.CircleMarker) return;   // a sighting dot: let it pin
    const s = snap(e.latlng);
    drag = { a: s, b: s, x: e.containerPoint.x, y: e.containerPoint.y, moved: false };
    clearHover();
    box = L.rectangle(bounds(s, s).ll, { color: colour(), weight: 2.5, dashArray: "6 4", fillColor: colour(),
                                          fillOpacity: 0.18, interactive: false }).addTo(map);
    e.originalEvent.preventDefault();
  }
  function move(e) {
    if (!drawing()) return;
    const s = snap(e.latlng);
    if (drag) {
      if (Math.abs(e.containerPoint.x - drag.x) + Math.abs(e.containerPoint.y - drag.y) > 6) drag.moved = true;
      drag.b = s; box.setBounds(bounds(drag.a, s).ll);
      return;
    }
    if (!isOcean(s)) { clearHover(); return; }
    const ll = bounds(s, s).ll;
    if (hover) hover.setBounds(ll);
    else hover = L.rectangle(ll, { color: colour(), weight: 2, fill: false, interactive: false }).addTo(map);
  }
  function up() {
    if (!drag) return;
    const b = bounds(drag.a, drag.b);
    set("area_box", { op: cfg.tool, click: !drag.moved, bc1: b.bc1, bc2: b.bc2, br1: b.br1, br2: b.br2 });
    if (box) { box.remove(); box = null; }
    drag = null;
  }

  function attach() {
    const w = window.HTMLWidgets && HTMLWidgets.find("#map");
    const m = w && w.getMap && w.getMap();
    if (!m || m === map) return;
    map = m;
    map.on("mousedown", down); map.on("mousemove", move); map.on("mouseout", () => { if (!drag) clearHover(); });
    document.addEventListener("mouseup", up);
    apply();
  }
  setInterval(attach, 700);

  document.addEventListener("DOMContentLoaded", () => {
    if (!window.Shiny) return;
    Shiny.addCustomMessageHandler("areas_cfg", (m) => {
      cfg = m; cfg.oceanSet = new Set([].concat(m.ocean)); attach(); apply();
    });
  });

  // Hovering a named place outlines it on the map before it is clicked.
  let placePreview = null;
  document.addEventListener("mouseover", (e) => {
    const c = e.target.closest(".place-chip[data-bbox]");
    if (!c || !map || !cfg) return;
    const [x1, x2, y1, y2] = c.dataset.bbox.split(",").map(Number);
    if (placePreview) placePreview.remove();
    const style = { color: cfg.col, weight: 3, dashArray: "6 4", fillColor: cfg.col, fillOpacity: 0.12, interactive: false };
    // An uploaded place carries its outline (rings of [lat, lon]); a place from config/region.yml is a box.
    placePreview = (c.dataset.outline ? L.polygon(JSON.parse(c.dataset.outline), style) : L.rectangle([[y1, x1], [y2, x2]], style)).addTo(map);
  });
  document.addEventListener("mouseout", (e) => {
    const c = e.target.closest(".place-chip[data-bbox]");
    if (c && !c.contains(e.relatedTarget) && placePreview) { placePreview.remove(); placePreview = null; }
  });
  document.addEventListener("click", (e) => {
    if (e.target.closest(".place-chip") && placePreview) { placePreview.remove(); placePreview = null; }
  });

  // An area value box that is not marked yet picks that area, opens the Draw tool and brings the map into view.
  document.addEventListener("click", (e) => {
    const vb = e.target.closest(".vb-pick");
    if (!vb) return;
    set("area_pick", vb.dataset.k);
    const mc = document.querySelector("#map");
    if (mc) mc.scrollIntoView({ behavior: "smooth", block: "start" });
  });

  // "＋ Add chart to report": a PNG picture of the chart (Plotly's own export, without the toolbar) is sent to the
  // server, which adds it to the report with a caption written from the chart's settings.
  document.addEventListener("click", async (e) => {
    const b = e.target.closest(".add-report");
    if (!b) return;
    const gd = document.getElementById(b.dataset.plot);
    if (!gd || !gd.data || !window.Plotly) { set("report_add", { plot: b.dataset.plot, img: "" }); return; }
    const w = Math.max(gd.offsetWidth, 600), h = Math.max(gd.offsetHeight, 300);
    b.disabled = true;
    try {
      const img = await Plotly.toImage(gd, { format: "png", width: 1000, height: Math.round(1000 * h / w), scale: 2 });
      let fig = "";   // the figure as drawn, for the plotting code exported with it
      try { fig = JSON.stringify({ data: gd.data, layout: gd.layout }); } catch (err) { fig = ""; }
      set("report_add", { plot: b.dataset.plot, img: img, fig: fig });
      b.textContent = "✓ Added"; setTimeout(() => { b.textContent = "＋ Add chart to report"; }, 1500);
    } finally { b.disabled = false; }
  });

  // "</> Plotting code": the chart as drawn is sent to the server, which shows its R code in a window.
  document.addEventListener("click", (e) => {
    const b = e.target.closest(".show-code");
    if (!b) return;
    const gd = document.getElementById(b.dataset.plot);
    let fig = "";
    try { if (gd && gd.data) fig = JSON.stringify({ data: gd.data, layout: gd.layout }); } catch (err) { fig = ""; }
    set("code_preview", { plot: b.dataset.plot, fig: fig, t: Date.now() });
  });

  // "Print or save as PDF": the report page is printed from a hidden frame, so the app itself is not printed.
  document.addEventListener("DOMContentLoaded", () => {
    if (!window.Shiny) return;
    // Download buttons do nothing while the report is empty.
    Shiny.addCustomMessageHandler("rep_empty", (empty) => {
      document.querySelectorAll("#rep_dl, #rep_docx").forEach((b) => { b.classList.toggle("disabled", !!empty);
        b.title = empty ? "Add charts or results to the report first" : ""; });
    });
    Shiny.addCustomMessageHandler("report_print", (html) => {
      let f = document.getElementById("report-frame");
      if (f) f.remove();
      f = document.createElement("iframe"); f.id = "report-frame";
      f.style.cssText = "position:fixed;right:0;bottom:0;width:0;height:0;border:0;";
      f.onload = () => { setTimeout(() => { f.contentWindow.focus(); f.contentWindow.print(); }, 300); };
      document.body.appendChild(f);
      f.srcdoc = html;
    });
  });

  // The sidebar (layer and time window) serves Explore only. Compare carries its own period and layer controls, kept in
  // step with the sidebar's by the server; the Report, Data and How to use pages need neither.
  function sidebarFor(tab) {
    document.body.classList.toggle("no-sidebar", ["Report", "Data", "How to use", "Analyze data"].includes(tab));
  }
  document.addEventListener("shown.bs.tab", (e) => {
    if (e.target.closest("#nav")) sidebarFor(e.target.getAttribute("data-value"));
  });
  document.addEventListener("DOMContentLoaded", () => {
    const a = document.querySelector("#nav a.active"); if (a) sidebarFor(a.getAttribute("data-value"));
  });
})();

// Scroll-wheel zoom on the maps. Off at first, so the wheel scrolls the page past a map. A click on a map turns it
// on for that map; moving the pointer off the map turns it off again. A wheel turn over a map that is off shows a
// short hint. The + and - buttons, pinch zoom and double-click zoom work throughout.
(function () {
  "use strict";
  const mapOf = c => { const w = window.HTMLWidgets && c.id && HTMLWidgets.find("#" + c.id); return w && w.getMap ? w.getMap() : null; };
  document.addEventListener("click", e => {
    const c = e.target.closest && e.target.closest(".leaflet-container"); if (!c) return;
    const m = mapOf(c); if (m && !m.scrollWheelZoom.enabled()) { m.scrollWheelZoom.enable(); c.classList.add("wheel-on"); c.classList.remove("wheel-hint"); }
  }, true);
  document.addEventListener("mouseout", e => {
    const c = e.target.closest && e.target.closest(".leaflet-container"); if (!c || c.contains(e.relatedTarget)) return;
    const m = mapOf(c); if (m && m.scrollWheelZoom.enabled()) { m.scrollWheelZoom.disable(); c.classList.remove("wheel-on"); }
  });
  let t = null;
  document.addEventListener("wheel", e => {
    const c = e.target.closest && e.target.closest(".leaflet-container"); if (!c || c.classList.contains("wheel-on")) return;
    c.classList.add("wheel-hint"); clearTimeout(t); t = setTimeout(() => c.classList.remove("wheel-hint"), 1400);
  }, { passive: true });
})();

// The rising whale in the header swims to sit under the selected top tab. It swims along a sine wave (up and down
// 9 px, nose following the slope), flips to face the way it goes when it reverses, and eases in
// and out. With the tabs folded into the menu (narrow windows) it stays at its place from the stylesheet. Shiny sends
// a resize event as each tab is shown; only a real change of window width re-places the whale, so the swim is not cut
// short.
(function () {
  "use strict";
  const BODY = 36 / 80;   // the whale's body center, as a share of the whale-rise drawing's width (viewBox 0 0 80 44)
  const AMP = 9;          // wave height, px (up and down from its resting depth)
  const ease = t => 0.5 - 0.5 * Math.cos(Math.PI * t);
  let st = null, raf = 0;  // st: body x (px from the containing block's left), y offset, facing (1 right, -1 left)
  function place(w, ww, x, y, s, ang) {
    w.style.right = "auto";
    w.style.left = (x - ww / 2 - (BODY - 0.5) * ww * s) + "px";   // keeps the body (not the drawing's middle) at x
    w.style.transform = `translateY(${y}px) rotate(${ang}deg) scaleX(${s})`;
  }
  function swim(animate) {
    const w = document.querySelector(".whale-rise"), a = document.querySelector("#nav a.nav-link.active");
    if (!w || !w.getBoundingClientRect().width) return;
    let box = w.parentElement;   // the containing block: the nearest positioned ancestor (an SVG has no offsetParent)
    while (box && box !== document.body && getComputedStyle(box).position === "static") box = box.parentElement;
    const r = a && a.getBoundingClientRect();
    cancelAnimationFrame(raf);
    if (!r || !r.width || getComputedStyle(a.closest(".navbar-collapse") || a).display === "none" || r.top > 80) {
      w.style.left = w.style.right = w.style.transform = ""; st = null; return;
    }
    const ww = parseFloat(getComputedStyle(w).width);   // the drawing's width, unaffected by its turn or tilt
    const x1 = r.left + r.width / 2 - box.getBoundingClientRect().left;
    if (!animate || !st) { st = { x: x1, y: 0, s: st ? Math.sign(st.s) || 1 : 1 }; place(w, ww, st.x, 0, st.s, 0); return; }
    const x0 = st.x, y0 = st.y, s0 = st.s, dx = x1 - x0;
    if (Math.abs(dx) < 1) return;
    const s1 = dx < 0 ? -1 : 1, n = Math.max(1, Math.round(Math.abs(dx) / 150));   // n half-waves: ends level
    const dur = Math.min(2200, Math.max(900, 700 + Math.abs(dx) * 1.6)), t0 = performance.now();
    const step = now => {
      const t = Math.min(1, (now - t0) / dur), e = ease(t);
      // the wave rides on a gentle rise (up to AMP mid-swim), so its dips stay inside the header's bottom edge
      const y = y0 * (1 - e) - AMP * Math.sin(Math.PI * n * e) - AMP * Math.sin(Math.PI * e);
      const slope = -AMP * Math.PI * (n * Math.cos(Math.PI * n * e) + Math.cos(Math.PI * e)) / dx;   // dy/dx along the path
      const ang = Math.max(-15, Math.min(15, Math.atan(slope) * 180 / Math.PI)) * Math.sqrt(Math.sin(Math.PI * e));
      const s = s1;   // reversing direction is a quick flip, at the start of the swim
      st = { x: x0 + dx * e, y: y, s: s };
      place(w, ww, st.x, y, s, ang);
      if (t < 1) raf = requestAnimationFrame(step); else { st.s = s1; st.y = 0; }
    };
    raf = requestAnimationFrame(step);
  }
  document.addEventListener("shown.bs.tab", e => { if (e.target.closest("#nav")) swim(true); });
  let lastW = window.innerWidth;
  window.addEventListener("resize", () => { if (window.innerWidth !== lastW) { lastW = window.innerWidth; swim(false); } });
  window.addEventListener("load", () => swim(false));
  document.addEventListener("DOMContentLoaded", () => setTimeout(() => swim(false), 50));
})();
