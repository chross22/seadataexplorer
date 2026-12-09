// Guided tour of the Sea Data Explorer: a self-contained step-by-step overlay (no external library, works offline).
//
// Each step highlights one part of the page and explains it. `before` brings the part into view (switches the main
// tab or the tab under the map, opens a sidebar section); `demo` is what the "Show me" button does, so a first-time
// user can watch the app respond. The tour starts from the navbar's "Take the tour" button, from the How to use tab,
// or from the welcome prompt shown on a first visit (remembered in this browser's localStorage).
(function () {
  "use strict";

  // ---- Helpers that drive the app the way a user would -------------------------------------------------------------
  const wait = (ms) => new Promise((r) => setTimeout(r, ms));
  const q = (sel) => document.querySelector(sel);
  function showNav(name) { const a = q(`#nav a[data-value="${name}"]`); if (a && !a.classList.contains("active")) bootstrap.Tab.getOrCreateInstance(a).show(); }
  function showStep() { showNav("Analyze data"); }   // Analyze data is one page: the question, places and periods, charts
  function showTab(name) { showStep(); const a = q(`#tabs a[data-value="${name}"]`); if (a && !a.classList.contains("active")) bootstrap.Tab.getOrCreateInstance(a).show(); }
  function openPanel(title) {
    const cur = q("#nav a.active"); if (cur && ["Data", "How to use", "Analyze data", "Report"].includes(cur.getAttribute("data-value"))) showNav("Explore");   // the sidebar is on Explore only
    const item = q(`.accordion-item[data-value="${title}"]`); if (!item) return;
    const btn = item.querySelector(".accordion-button"); if (btn && btn.classList.contains("collapsed")) btn.click();
  }
  function setSelect(id, value) { const el = q("#" + id); if (el && el.selectize) el.selectize.setValue(value); }
  function setRadio(name, value) { const el = q(`input[name="${name}"][value="${value}"]`); if (el && !el.checked) el.click(); }
  const send = (id, v) => window.Shiny && Shiny.setInputValue(id, v, { priority: "event" });
  const pickArea = (k) => send("area_pick", k);
  const season = (s) => send("season_pick", s);
  const quick = (label) => { const b = [...document.querySelectorAll("#year_quick .chip")].find((x) => x.innerText === label); if (b) b.click(); };
  function setCheck(id, on) { const el = q("#" + id); if (el && el.checked !== on) el.click(); }
  const tabsCard = () => { const t = q("#tabs"); return t ? t.closest(".card") : null; };
  const group = (sel) => () => { const el = q(sel); return el ? (el.closest(".form-group, .shiny-input-container") || el) : null; };

  // ---- Steps -------------------------------------------------------------------------------------------------------
  const CMP = "Analyze data";
  // What this copy of the app holds (set by app.R): the region's name and whether the built-in sources are present.
  // Steps with `needs` are skipped when that part of the page is absent, as in a copy where every layer is connected.
  const SD = window.SEA_DATA || { region: "Gulf of Maine", builtin: true };
  const STEPS = [
    { title: "Welcome to the Sea Data Explorer",
      text: (SD.builtin ? "This app puts ocean conditions, whale surveys and plankton tows for the Gulf of Maine on one map, so you can "
                        : `This app puts the data sources connected to it for ${SD.region} on one map, so you can `) +
            "look at them and compare places and times without writing code. The tour takes about two minutes. Use " +
            "<b>Next</b> and <b>Back</b> or the arrow keys; <b>Show me</b> does a step for you." },
    { target: () => q("#nav"), before: () => showNav("Explore"), place: "bottom",
      title: "Two ways to work",
      text: "<b>Explore</b> is for looking: one map of a layer, and the history of any square you click. " +
            "<b>Analyze data</b> is for questions such as <i>is Jordan Basin warmer than Wilkinson Basin?</i> " +
            "or <i>how different was 2024 from the long-term average?</i> The sidebar on the left serves Explore; Analyze data has its " +
            "own period and layer controls, which move with the sidebar's." },
    { target: group("#layer"), before: () => openPanel("Map layer"), place: "right",
      title: "1. Pick what to map",
      text: "Every data set is a <b>layer</b>. The list is grouped by where the data come from" +
            (SD.builtin ? ": Copernicus ocean fields, Maine DMR marine mammal surveys, NOAA EcoMon plankton tows, and any source your organization has connected."
                        : ", one group per connected source."),
      demo: () => setSelect("layer", "env:sst") },
    { target: "#layer_source .layer-src", before: () => openPanel("Map layer"), place: "right",
      title: "Where the numbers come from",
      text: "The colored label names the source of the layer on screen. The same label appears on the map, under each chart, " +
            "and in the Data tab, which lists every source with its dates and terms of use. Private sources are marked in red. " +
            "For the ocean layers, a link opens the datamatch guide to that source." },
    { target: () => q('.accordion-item[data-value="Time window"]'), before: () => openPanel("Time window"), place: "right",
      title: "2. Choose when",
      text: "The box at the top says the window in words. The bars are the years: taller bars have more months with data. " +
            "Click a bar for one year, shift-click another for a span, or use <b>Last 5 years</b> and the other shortcuts. " +
            "The month buttons and season shortcuts pick the months.",
      demo: async () => { quick("Last 10 years"); await wait(500); season("Summer"); } },
    { target: () => { const m = q("#map"); return m ? m.closest(".card") : null; }, before: () => showNav("Explore"), place: "left",
      title: "3. Explore the map",
      text: "Each square is colored by the layer's value over your window; hover over one to read it. <b>Click</b> a square " +
            "and the chart below shows its whole history, month by month, with the months in your window highlighted." },
    { needs: "#show_sightings", target: group("#show_sightings"), before: () => openPanel("Map layer"), place: "right",
      title: "Whale sightings",
      text: "Tick this to show Maine DMR sightings as dots. Click dots to <b>pin</b> them; <b>Compare sightings</b>, under the " +
            "Explore map, then shows the temperature and other conditions at each pinned sighting, side by side.",
      demo: () => setCheck("show_sightings", true) },
    { target: () => q(".where-panel"), before: () => { setCheck("show_sightings", false); showStep(); }, place: "right",
      title: "4. Analyze: mark places",
      text: "Analyze data is one page: the question and its answer at the top, the places and periods it uses below, then the " +
            "charts. In <b>Places</b>, pick an area (<b>A B C D</b>) in the " +
            "panel, then <b>drag a box</b> across the map; the squares it covers join that area. Click one square to add or remove it. " +
            "<b>Erase</b> removes squares and <b>Move map</b> lets you pan; the yellow line says what the next drag will do. " +
            "<b>📍 Named places</b> adds known places (several can be combined in one area), and <b>🔥 Find hotspots</b> marks the " +
            "squares with the highest values of a layer, such as whale sightings, as areas. " +
            "<b>Show me</b> marks Jordan Basin as A and Wilkinson Basin as B.",
      demo: async () => { pickArea("A"); await wait(400); send("place_pick", "Jordan Basin"); await wait(900);
                          pickArea("B"); await wait(400); send("place_pick", "Wilkinson Basin"); } },
    { target: () => q(".when-card"), before: () => showStep(), place: "left",
      title: "5. Analyze: choose periods",
      text: "<b>Period 1</b> is the same time window as Explore's sidebar: change it here or there and both follow. <b>Period 2</b> is a second span of years with the same months. " +
            "The map and boxes can show period 1, its <b>anomaly</b> (how it differs from the long-term average), or the " +
            "<b>change</b> from period 1 to period 2.",
      demo: () => setSelect("mode", "anom") },
    { target: () => q(".results-card"), before: () => showStep(), place: "left",
      title: "6. Values in each area",
      text: "One line per area: its value, a bar on a shared scale, and the difference from area A. The last line is the " +
            "comparison asked at the top of the page. An unmarked area's line starts marking it.",
      demo: () => setSelect("mode", "mean") },
    { target: () => q(".answer-card"), before: () => { showStep(); window.scrollTo({ top: 0, behavior: "smooth" }); }, place: "bottom",
      title: "7. Analyze: ask the question",
      text: "Read the question as a sentence: <i>Compare</i> a layer <i>for</i> places <i>in</i> periods, and everything picked is compared with everything else. " +
            "The layer picked here is also the one the Places map shows, and Explore's map layer. Mark whale hotspots, then compare their sea temperature. Every place and " +
            "period is ranked from highest down, season by season by default, in words and in a table, with a check of whether " +
            "each pair's difference holds year after year. The chart below draws it six ways." },
    { target: tabsCard, before: () => showTab("Over time"), place: "top",
      title: "Over time and through the seasons",
      text: "Below the answer, the chart card: <b>This comparison</b> draws the answer; <b>Over time</b> plots each area month by month or season by season; tick <i>As anomaly</i> to see warm and cold " +
            "years. <b>Seasonal cycle</b> shows the average year in each area. <b>Relationship</b> plots one layer against " +
            "another, and <b>Area profiles</b> lists every layer for each area." },
    { target: tabsCard, before: () => showTab("Layers & areas"), place: "top",
      title: "Several layers, several areas, and their ranges",
      text: "<b>Layers &amp; areas</b> puts up to four layers (temperature and salinity, say) for several areas in one figure, " +
            "one panel per layer. Besides the average it shows the <b>range</b>: how much the layer varies across the squares " +
            "and months in each area, as the middle 50%, 80% or 90% of values, or lowest to highest." },
    { target: () => q('.add-report[data-plot="ts_plot"]'), before: () => showTab("Over time"), place: "top",
      title: "Add a chart to the report",
      text: "Every chart has an <b>＋ Add chart to report</b> button under it. A click takes a picture of the chart as it is now " +
            "and adds it to the Report tab with a caption written for you (layer, areas, period, square size). " +
            "<b>Show me</b> adds this Over time chart, then opens the report so you can see it there.",
      demo: async () => { const b = q('.add-report[data-plot="ts_plot"]'); if (b) b.click(); await wait(1800); showNav("Report"); } },
    { target: () => q('#nav a[data-value="Report"]'), place: "bottom",
      title: "Build a report",
      text: "Every chart has an <b>＋ Add chart to report</b> button, and comparisons have <b>＋ Add result to report</b>. " +
            "The <b>Report</b> tab collects them with a caption written for you; add notes, reorder, then download it as a " +
            "web page or a Word document, or print it to PDF. It holds pictures and results, not data tables." },
    { needs: '.accordion-item[data-value="Marine mammal options (Maine DMR)"]', target: () => q('.accordion-item[data-value="Marine mammal options (Maine DMR)"]'), before: () => openPanel("Marine mammal options (Maine DMR)"), place: "right",
      title: "Survey options",
      text: "Choose species or groups, vessel or aerial surveys, and the least survey effort a square needs before a rate is " +
            "shown. <b>Zooplankton options</b>, just below, picks the plankton taxa." },
    { target: () => q('#nav a[data-value="Data"]'), place: "bottom",
      title: "7. Plug in your own data",
      text: "The <b>Data</b> tab lists every source, and <b>Add a data source</b> connects a file, a folder or a web address. " +
            "Sources you added update on their own when their data change." },
    { target: "#tour_start", place: "bottom",
      title: "That's the tour",
      text: "Start it again any time from here. The <b>How to use</b> tab has the same steps in writing." }
  ];

  // ---- Overlay -----------------------------------------------------------------------------------------------------
  let i = 0, active = false, busy = false, spot, card, target = null, shields = [];

  function build() {
    spot = document.createElement("div"); spot.className = "tour-spot";
    card = document.createElement("div"); card.className = "tour-card"; card.setAttribute("role", "dialog"); card.setAttribute("aria-live", "polite");
    // Four click shields around the spotlight: the page outside it cannot be clicked by accident during the tour,
    // while the highlighted part stays usable so the user can try it.
    shields = [0, 1, 2, 3].map(() => { const d = document.createElement("div"); d.className = "tour-shield"; return d; });
    document.body.append(...shields, spot, card);
    window.addEventListener("resize", place); window.addEventListener("scroll", place, true);
    document.addEventListener("keydown", (e) => {
      if (!active) return;
      if (e.key === "Escape") end(); else if (busy) return; else if (e.key === "ArrowRight") go(i + 1); else if (e.key === "ArrowLeft") go(i - 1);
    });
  }

  // Bring an element into view inside every scrolling container it sits in (the sidebar scrolls on its own).
  function reveal(el) {
    const vh = window.innerHeight, tall = el.getBoundingClientRect().height > vh * 0.6;
    el.scrollIntoView({ block: tall ? "start" : "center", inline: "nearest", behavior: "auto" });
    for (let p = el.parentElement; p && p !== document.body; p = p.parentElement) {
      const cs = getComputedStyle(p);
      if (/(auto|scroll)/.test(cs.overflowY) && p.scrollHeight > p.clientHeight) {
        const r = el.getBoundingClientRect(), pr = p.getBoundingClientRect();
        if (r.top < pr.top || r.bottom > pr.bottom) p.scrollTop += r.top - pr.top - (tall ? 8 : (pr.height - r.height) / 2);
      }
    }
  }

  async function go(n) {
    if (busy || n < 0) return; if (n >= STEPS.length) return end();
    if (STEPS[n].needs && !q(STEPS[n].needs)) return go(n > i ? n + 1 : n - 1);   // skip steps for absent parts
    busy = true; i = n; const s = STEPS[i];
    try {
      if (s.before) { s.before(); await wait(400); }
      target = typeof s.target === "function" ? s.target() : (s.target ? q(s.target) : null);
      if (target) { reveal(target); await wait(150); }
    } finally { busy = false; }
    card.innerHTML =
      `<div class="tour-progress">${STEPS.map((_, k) => `<span class="${k <= i ? "on" : ""}"></span>`).join("")}</div>` +
      `<h6>${s.title}</h6><p>${s.text}</p>` +
      `<div class="tour-btns"><button class="btn btn-sm btn-link tour-skip">${i === STEPS.length - 1 ? "" : "End tour"}</button>` +
      `<span class="ms-auto"></span>` +
      (s.demo ? `<button class="btn btn-sm btn-outline-primary tour-demo">Show me</button>` : "") +
      (i > 0 ? `<button class="btn btn-sm btn-outline-secondary tour-back">Back</button>` : "") +
      `<button class="btn btn-sm btn-primary tour-next">${i === STEPS.length - 1 ? "Done" : "Next"}</button></div>`;
    card.querySelector(".tour-next").onclick = () => go(i + 1);
    const b = card.querySelector(".tour-back"); if (b) b.onclick = () => go(i - 1);
    const sk = card.querySelector(".tour-skip"); if (sk) sk.onclick = end;
    const d = card.querySelector(".tour-demo");
    if (d) d.onclick = async () => { d.disabled = true; d.textContent = "Done ✓"; await s.demo(); await wait(500); place(); };
    place();
    card.querySelector(".tour-next").focus({ preventScroll: true });
  }

  function place() {
    if (!active) return;
    const pad = 6, vw = window.innerWidth, vh = window.innerHeight, cw = Math.min(360, vw - 24);
    card.style.width = cw + "px";
    const ch = card.offsetHeight;
    if (!target || !target.getClientRects().length) {   // no target: center the card, dim the page
      spot.style.cssText = `left:${vw / 2}px;top:${vh / 2}px;width:0;height:0;`; shield(vw / 2, vh / 2, 0, 0);
      card.style.left = (vw - cw) / 2 + "px"; card.style.top = Math.max(12, (vh - ch) / 2) + "px"; return;
    }
    const r = target.getBoundingClientRect();
    const top = Math.min(Math.max(0, r.top - pad), vh - 40), left = Math.max(0, r.left - pad);
    const h = Math.max(40, Math.min(vh - top, r.bottom + pad - top)), w = Math.min(vw - left, r.width + 2 * pad);
    spot.style.cssText = `left:${left}px;top:${top}px;width:${w}px;height:${h}px;`;
    shield(left, top, w, h);
    const fits = { right: left + w + 14 + cw < vw, left: left - 14 - cw > 0, bottom: top + h + 14 + ch < vh, top: top - 14 - ch > 0 };
    const order = [STEPS[i].place || "right", "right", "bottom", "left", "top"];
    const side = order.find((o) => fits[o]) || "inside";
    let x, y;
    if (side === "right") { x = left + w + 14; y = top; }
    else if (side === "left") { x = left - 14 - cw; y = top; }
    else if (side === "bottom") { x = left; y = top + h + 14; }
    else if (side === "top") { x = left; y = top - 14 - ch; }
    else { x = left + 12; y = top + 12; }   // target fills the screen: card sits inside it
    card.style.left = Math.min(Math.max(12, x), vw - cw - 12) + "px";
    card.style.top = Math.min(Math.max(12, y), vh - ch - 12) + "px";
  }

  function shield(x, y, w, h) {
    const vw = window.innerWidth, vh = window.innerHeight;
    const boxes = [[0, 0, vw, y], [0, y + h, vw, vh - y - h], [0, y, x, h], [x + w, y, vw - x - w, h]];
    shields.forEach((d, k) => { const [a, b, c, e] = boxes[k]; d.style.cssText = `left:${a}px;top:${b}px;width:${Math.max(0, c)}px;height:${Math.max(0, e)}px;`; });
  }

  function start() {
    if (!spot) build();
    document.querySelectorAll(".tour-welcome").forEach((m) => m.remove());
    active = true; document.body.classList.add("tour-on"); go(0);
  }
  function end() {
    active = false; document.body.classList.remove("tour-on");
    try { localStorage.setItem("seadata-tour-seen", "1"); } catch (e) {}
  }

  // First visit: offer the tour once the app has drawn.
  function welcome() {
    try { if (localStorage.getItem("seadata-tour-seen")) return; } catch (e) { return; }
    const m = document.createElement("div"); m.className = "tour-welcome";
    m.innerHTML = `<img src="whale-icon.svg" alt=""><div><b>New here?</b><br>A two-minute tour shows how to map, compare and plug in data.</div>` +
                  `<button class="btn btn-sm btn-primary">Take the tour</button><button class="btn btn-sm btn-link">Not now</button>`;
    m.querySelector(".btn-primary").onclick = start;
    m.querySelector(".btn-link").onclick = () => { m.remove(); end(); };
    document.body.append(m);
  }

  window.seadataTour = { start, end, next: () => go(i + 1), back: () => go(i - 1), step: () => i };
  document.addEventListener("click", (e) => { if (e.target.closest(".tour-start")) { e.preventDefault(); start(); } });
  $(document).one("shiny:idle", () => setTimeout(welcome, 800));
})();
