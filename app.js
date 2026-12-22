/* Climate-smart marine protected areas: navigation, maps and charts.
   Addresses: #overview  #explore  #explore/stable  #explore/SP_20/high/2090  #background  #study  #study/limits */
(function () {
  "use strict";
  const $ = (id) => document.getElementById(id);
  const { sites: SITES, decades: DECADES } = window.EBSA_DATA;
  const BY_ID = Object.fromEntries(SITES.map((s) => [s.id, s]));
  const BY_SIZE = [...SITES].sort((a, b) => b.km2 - a.km2);
  const LAST = DECADES.length - 1;
  const SCENARIOS = { 126: "low", 245: "medium", 370: "high" };
  const SCENARIO_ID = { low: "126", medium: "245", high: "370" };
  const CODE = { 126: "SSP1-2.6", 245: "SSP2-4.5", 370: "SSP3-7.0" };
  const COLOUR = { stable: "#1f7fb8", changing: "#e8a317", lost: "#a4243b" };
  const LABEL = { stable: "Stable", changing: "Changing", lost: "Likely lost" };
  const VERDICT = { stable: "Suited to fixed boundaries", changing: "Likely to need flexible boundaries", lost: "Original conditions likely to disappear" };
  const TITLE = "Climate-smart marine protected areas | AGELESS";
  const phone = window.matchMedia("(max-width: 759px)");
  const state = { site: null, scenario: "245", decade: 2090, base: false };

  // ---- Wording --------------------------------------------------------------
  const idx = () => DECADES.indexOf(state.decade);
  const pct = (v) => (v < 1 ? "<1%" : Math.round(v) + "%");
  const say = (v) => (v < 1 ? "less than 1%" : Math.round(v) + "%");
  const share = (v) => (v < 1 ? "less than 1%" : v > 99 && v < 99.95 ? "over 99%" : Math.round(v) + "%");
  const wideText = (v) => (v >= 200 ? "about " + Math.round(v / 100) + " times the 2010s" : say(v) + " of the 2010s");

  function verdictText(s) {
    const [low, med, high] = ["126", "245", "370"].map((k) => s.inside[k][LAST]);
    if (s.outlook === "stable") {
      return high >= 100
        ? "Even with high emissions, the area is projected to hold at least as much of its original habitat in the 2090s as in the 2010s."
        : `Even with high emissions, ${say(high)} of the original habitat is projected to remain here in the 2090s.`;
    }
    if (s.outlook === "changing") {
      const t = `By the 2090s, ${say(high)} of the original habitat is projected to remain here with high emissions, compared with ${low >= 100 ? "all of it" : say(low)} with low emissions.`;
      const wide = s.wide["370"][LAST];
      return high >= 50 ? t : t + (wide >= 50
        ? " Similar habitat remains in the wider region, so boundaries that follow it could help."
        : wide < 20 ? " With high emissions, little similar habitat remains in the wider region either." : "");
    }
    const t = `Already with medium emissions, ${med < 1 ? "" : "only "}${say(med)} of the original habitat is projected to remain here in the 2090s.`;
    return t + (s.wide["245"][LAST] >= 50
      ? " Similar habitat remains in the wider region, so protection would have to follow it."
      : " Little similar habitat remains in the wider region either.");
  }

  // ---- Pages and addresses ----------------------------------------------------
  const OLD = { "page-overview": "overview", "page-factsheet": "background", "page-explorer": "explore", "page-publication": "study" };
  const siteHash = (id) => `#explore/${id}/${SCENARIOS[state.scenario]}/${state.decade}`;
  let current = null;

  function route() {
    const parts = decodeURIComponent(location.hash.slice(1)).split("/").filter(Boolean);
    let page = OLD[parts[0]] || parts[0] || "overview";
    if (!document.querySelector(`[data-page="${page}"]`)) page = "overview";
    document.querySelectorAll("[data-page]").forEach((p) => { p.hidden = p.dataset.page !== page; });
    document.querySelectorAll("[data-nav]").forEach((a) => {
      if (a.dataset.nav === page) a.setAttribute("aria-current", "page"); else a.removeAttribute("aria-current");
    });
    closeMenu();
    stopPlay();
    const key = page + "/" + (page === "explore" ? parts[1] || "" : "");
    const moved = key !== current;
    const first = current === null;
    current = key;
    if (page === "explore") {
      const site = BY_ID[(parts[1] || "").toUpperCase()];
      if (site) {
        if (SCENARIO_ID[parts[2]]) state.scenario = SCENARIO_ID[parts[2]];
        if (DECADES.includes(+parts[3])) state.decade = +parts[3];
        openSite(site, moved);
      } else {
        openWorld(LABEL[parts[1]] ? parts[1] : null);
      }
    }
    const name = page === "explore" && state.site ? state.site.name : page === "overview" ? "" : page === "legal" ? "Legal notice and privacy" : document.querySelector(`[data-nav="${page}"]`).textContent;
    document.title = (name ? name + " | " : "") + TITLE;
    const anchor = page !== "explore" && parts[1] && $(parts[1]);
    if (anchor) anchor.scrollIntoView({ behavior: "instant" });
    else if (moved || page === "legal") window.scrollTo({ top: 0, behavior: "instant" });
    if (moved && !first) (page === "explore" && state.site ? $("s-name") : $("main")).focus({ preventScroll: true });
  }

  const nav = $("site-nav"), menu = document.querySelector(".menu-button");
  function closeMenu() { nav.classList.remove("open"); menu.setAttribute("aria-expanded", "false"); }
  menu.addEventListener("click", () => menu.setAttribute("aria-expanded", String(nav.classList.toggle("open"))));
  nav.addEventListener("click", (e) => { if (e.target.closest("a")) closeMenu(); });
  document.addEventListener("keydown", (e) => { if (e.key === "Escape") closeMenu(); });
  document.querySelector(".site-footer").addEventListener("click", (e) => {   // the link of the open page: scroll to it again
    const a = e.target.closest('a[href^="#"]'); if (a && a.getAttribute("href") === location.hash) route();
  });

  // ---- Map building blocks ------------------------------------------------------
  const COPIES = [-360, 0, 360];                       // the world repeats sideways
  const ring = (flat, dx) => { const r = []; for (let i = 0; i < flat.length; i += 2) r.push([flat[i + 1], flat[i] + dx]); return r; };

  function baseMap(el, options) {
    // On touch screens one finger scrolls the page; two fingers move and zoom the map.
    const map = L.map(el, Object.assign({ dragging: !matchMedia("(pointer: coarse)").matches, inertia: false, maxBoundsViscosity: 1, zoomSnap: 0.25, zoomDelta: 1, wheelPxPerZoomLevel: 90, minZoom: 0, maxZoom: 7, attributionControl: false, zoomControl: false }, options));
    if (el !== "map-base") L.control.zoom({ position: "topright" }).addTo(map);
    map.createPane("land").style.zIndex = 250;
    const land = COPIES.flatMap((dx) => window.LAND_DATA.map((p) => p.map((r) => ring(r, dx))));
    L.polygon(land, { pane: "land", renderer: L.canvas({ pane: "land", padding: 0.4 }), stroke: false, fillColor: "#d6dbe0", fillOpacity: 1, interactive: false }).addTo(map);
    return map;
  }
  const shape = (s, dx, style) => L.polygon(s.poly.map((p) => p.map((r) => ring(r, dx))), style);
  const lines = (s, dx, style) => L.polyline((s.line || s.poly.flat()).map((r) => ring(r, dx)), style);

  // ---- World view ------------------------------------------------------------------
  let worldMap = null, layers = {}, hot = [];
  const opened = new Set();                          // regions the visitor has opened in the list
  const boxes = [...document.querySelectorAll(".filters input")];

  function buildList() {
    const regions = [...new Set(SITES.map((s) => s.region))];
    $("area-list").innerHTML = regions.map((r) => `<details data-region="${r}"><summary><h2>${r}</h2><small></small></summary><ul>` + SITES.filter((s) => s.region === r).map((s) =>
      `<li data-id="${s.id}"><a href="#explore/${s.id}"><i class="dot ${s.outlook}"></i><span>${s.name}</span><small>${LABEL[s.outlook]}</small></a></li>`).join("") + "</ul></details>").join("") +
      '<div id="no-match" hidden><p id="no-match-text"></p><button type="button" class="button quiet" id="reset">Show all 67 areas</button></div>';
    $("reset").addEventListener("click", () => { boxes.forEach((b) => { b.checked = true; }); $("search").value = ""; applyFilter(); $("search").focus(); });
    $("area-list").addEventListener("pointerover", (e) => { 
      const li = e.target.closest("li"), head = e.target.closest("summary");
      if (li) highlight([li.dataset.id]);
      else if (head) highlight(SITES.filter((s) => s.region === head.parentNode.dataset.region).map((s) => s.id));
    });
    $("area-list").addEventListener("click", (e) => {
      const head = e.target.closest("summary"); if (!head) return;
      const d = head.parentNode, r = d.dataset.region;
      if (d.open) opened.delete(r); else opened.add(r);   // the click has not switched it yet
    });
    $("area-list").addEventListener("pointerleave", () => highlight([]));
  }
  const plain = (t) => t.normalize("NFD").replace(/[\u0300-\u036f]/g, "").toLowerCase();
  function matches(s) {
    const words = plain($("search").value).split(/\s+/).filter(Boolean);
    const text = plain([s.name, s.cbd, s.region, s.id].join(" "));
    return words.every((w) => text.includes(w));
  }
  const visible = (s) => boxes.some((b) => b.checked && b.value === s.outlook) && matches(s);
  function applyFilter() {
    let n = 0;
    BY_SIZE.forEach((s) => {                         // large areas first, so small ones stay on top
      const on = visible(s); n += on;
      document.querySelector(`li[data-id="${s.id}"]`).hidden = !on;
      if (worldMap) { layers[s.id].remove(); if (on) layers[s.id].addTo(worldMap); }
    });
    const unfold = $("search").value.trim() !== "" || n <= 10;   // show search results and short lists at once
    document.querySelectorAll("#area-list details").forEach((x) => {
      const k = x.querySelectorAll("li:not([hidden])").length;
      x.hidden = !k; x.open = unfold || opened.has(x.dataset.region);
      x.querySelector("summary small").textContent = k + (k === 1 ? " area" : " areas");
    });
    $("no-match").hidden = n > 0;
    if (!n) {
      const off = SITES.filter(matches).length;
      $("no-match-text").textContent = !off ? "No area matches this search."
        : `${off === 1 ? "1 area matches, but it is" : off + " areas match, but they are"} hidden by the filters above.`;
    }
  }
  const areaStyle = (s, on) => ({ color: on ? "#0f2942" : "#fff", weight: on ? 2.5 : 1, fillColor: COLOUR[s.outlook], fillOpacity: 0.85 });
  function highlight(ids) {                          // on the map and in the list
    if (!worldMap || hot.join() === ids.join()) return;
    const region = ids.length > 1;                   // a whole region: fade all other areas
    if (region || hot.length > 1) SITES.forEach((s) => layers[s.id].setStyle({ fillOpacity: region ? 0.2 : 0.85, opacity: region ? 0.3 : 1 }));
    hot.forEach((id) => layers[id].setStyle(Object.assign(areaStyle(BY_ID[id], false), region ? { fillOpacity: 0.2 } : {})));
    ids.forEach((id) => layers[id].setStyle(Object.assign(areaStyle(BY_ID[id], true), { opacity: 1 })));
    hot = ids;
    document.querySelectorAll("#area-list .hot").forEach((a) => a.classList.remove("hot"));
    if (ids.length === 1) {
      const li = document.querySelector(`li[data-id="${ids[0]}"]`), d = li.closest("details");
      (d.open ? li.firstChild : d.querySelector("summary")).classList.add("hot");
    }
  }
  function openWorld(only) {
    state.site = null;
    $("site-view").hidden = true; $("world-view").hidden = false;
    if (only) { boxes.forEach((b) => { b.checked = b.value === only; }); $("search").value = ""; }
    if (!worldMap) {
      worldMap = baseMap("map-world", { worldCopyJump: true });
      const touch = window.matchMedia("(pointer: coarse)").matches;
      BY_SIZE.forEach((s) => {
        const parts = COPIES.flatMap((dx) => {
          const p = [shape(s, dx, Object.assign({ fillRule: "nonzero" }, areaStyle(s, false), s.line ? { stroke: false } : {}))];
          if (s.km2 < 250000) p.push(L.circleMarker([(s.box[0] + s.box[2]) / 2, (s.box[1] + s.box[3]) / 2 + dx], Object.assign({ radius: 6 }, areaStyle(s, false))));
          return p;
        });
        layers[s.id] = L.featureGroup(parts)
          .on("click", () => { location.hash = "#explore/" + s.id; })
          .on("mouseover", () => highlight([s.id])).on("mouseout", () => highlight([]));
        if (!touch) layers[s.id].bindTooltip(`<b>${s.name}</b>${LABEL[s.outlook]}: ${VERDICT[s.outlook].toLowerCase()}`, { sticky: true, className: "area-tip", direction: "auto" });
      });
    }
    worldMap.invalidateSize({ animate: false });
    if (!worldMap._placed) {
      worldMap.on("zoomend", () => {                 // larger targets once there is room for them
        const z = worldMap.getZoom(), r = z < 1.3 ? 4.5 : z < 3 ? 6 : 9;
        SITES.forEach((s) => layers[s.id].eachLayer((l) => { if (l instanceof L.CircleMarker) l.setRadius(r); }));
      });
      const w = worldMap.getSize();
      const z = Math.max(0, Math.floor(Math.log2(Math.max(w.x / 256, w.y / 330)) * 4) / 4);
      worldMap.setMinZoom(Math.max(0, z - 0.5));
      worldMap.setView([36, 0], z, { animate: false });
      worldMap._placed = true;
    }
    applyFilter();
  }

  // ---- One area ------------------------------------------------------------------------
  let baseM = null, futureM = null, drawn = [], syncing = false;

  function sync(from, to) {
    from.on("move", () => {
      if (syncing || phone.matches) return;
      syncing = true; to.setView(from.getCenter(), from.getZoom(), { animate: false }); syncing = false;
    });
  }
  const mapUrl = (s, scenario, decade) => `assets/ebsa_overlays/${s.id}/${decade === 2010 ? "modern" : scenario + "_" + decade}.webp?v=2`;

  function overlay(map, s, url) {                    // returns a function that swaps the picture
    const [so, w, n, e] = s.img, mid = (s.box[1] + s.box[3]) / 2;
    const shifts = e - w > 359 ? [-360, 0] : [Math.round((mid - (w + e) / 2) / 360) * 360];
    const imgs = shifts.map((dx) => L.imageOverlay(url, [[so, w + dx], [n, e + dx]], { alt: "" }).addTo(map));
    return { set: (u) => imgs.forEach((i) => i.setUrl(u)), remove: () => imgs.forEach((i) => i.remove()) };
  }
  // The other areas as thin outlines; a click opens them with the same scenario and decade.
  const others = [];                                 // one { id: layer } per map
  function addOthers(map) {
    map.createPane("others").style.zIndex = 410;
    map.createPane("edge").style.zIndex = 420;       // the open area stays on top
    const touch = matchMedia("(pointer: coarse)").matches, set = {};
    SITES.forEach((s) => {
      const all = COPIES.flatMap((dx) => (s.line || s.poly.flat()).map((r) => ring(r, dx)));
      const draw = (style) => L.polyline(all, Object.assign({ pane: "others", interactive: false }, style));
      const g = set[s.id] = L.featureGroup([draw({ color: "#0f2942", weight: 2.6, opacity: 0.6 }), draw({ color: "#fff", weight: 1.1 }),
        draw({ weight: touch ? 22 : 12, opacity: 0, interactive: true })]);       // invisible, but easy to hit
      const bold = (on) => others.forEach((o) => { const [a, b] = o[s.id].getLayers(); a.setStyle({ weight: on ? 5 : 2.6, opacity: on ? 0.9 : 0.6 }); b.setStyle({ weight: on ? 2.5 : 1.1 }); });
      g.on("click", () => { bold(false); location.hash = siteHash(s.id); });
      if (!touch) {
        g.on("mouseover", () => bold(true)).on("mouseout", () => bold(false));
        g.bindTooltip(`<b>${s.name}</b>${LABEL[s.outlook]}. Click to open`, { sticky: true, className: "area-tip", direction: "auto" });
      }
    });
    others.push(set);
  }
  const HomeButton = L.Control.extend({
    options: { position: "topright" },
    onAdd() {
      const box = L.DomUtil.create("div", "leaflet-bar home-button");
      box.innerHTML = '<a href="#" role="button" title="Back to the area" aria-label="Back to the area"><svg viewBox="0 0 20 20" width="18" height="18" aria-hidden="true"><circle cx="10" cy="10" r="5"/><path d="M10 1v5M10 14v5M1 10h5M14 10h5"/></svg></a>';
      L.DomEvent.disableClickPropagation(box);
      L.DomEvent.on(box.firstChild, "click", (e) => { L.DomEvent.preventDefault(e); fit(state.site); });
      return box;
    }
  });

  function openSite(s, moved) {
    const changed = state.site !== s;
    state.site = s;
    opened.add(s.region);                            // so that the list shows it on the way back
    $("world-view").hidden = true; $("site-view").hidden = false;
    if (!baseM) {
      baseM = baseMap("map-base"); futureM = baseMap("map-future");
      baseM.setView([0, 0], 2); futureM.setView([0, 0], 2);
      sync(baseM, futureM); sync(futureM, baseM);
      addOthers(baseM); addOthers(futureM);
      new HomeButton().addTo(futureM);
    }
    if (changed || moved) {
      if (moved) state.base = false;
      $("s-region").textContent = s.region;
      $("s-name").textContent = s.name;
      $("s-badge").className = "badge " + s.outlook;
      $("s-badge").innerHTML = `<i class="dot ${s.outlook}"></i>${LABEL[s.outlook]}`;
      $("s-text").innerHTML = `<strong>${VERDICT[s.outlook]}.</strong> ${verdictText(s)}`;
      $("mark").style.left = s.mark * 100 + "%";
      $("f-abnj").textContent = share(s.abnj) + " of the area";
      $("s-meta").textContent = `Area code ${s.id}, ${s.km2.toLocaleString("en")} km². Official name: ${s.cbd}. Low, medium and high emissions: SSP1-2.6, SSP2-4.5, SSP3-7.0.`;
      drawn.forEach((d) => d.remove());
      [baseM, futureM].forEach((m, i) => SITES.forEach((o) => { if (o === s) others[i][o.id].remove(); else others[i][o.id].addTo(m); }));
      const edge = (map) => {
        const g = L.layerGroup().addTo(map), k = s.box[3] - s.box[1] > 359 ? COPIES : [0];
        k.forEach((dx) => { lines(s, dx, { pane: "edge", color: "#fff", weight: 5, opacity: 0.9, interactive: false }).addTo(g); lines(s, dx, { pane: "edge", color: "#d0203f", weight: 2.5, interactive: false }).addTo(g); });
        return g;
      };
      const start = mapUrl(s, "245", 2010);
      const oa = overlay(baseM, s, start), ob = overlay(futureM, s, mapUrl(s, state.scenario, state.decade));
      drawn = [oa, ob, edge(baseM), edge(futureM)];
      drawn.swap = ob.set;
    }
    baseM.invalidateSize({ animate: false }); futureM.invalidateSize({ animate: false });
    if (changed || moved) fit(s);
    update();
  }

  function fit(s) {
    // Always show at least 12 degrees, so that the surroundings of small areas are visible.
    const grow = (a, z) => Math.max(0, 12 - (z - a)) / 2, gy = grow(s.box[0], s.box[2]), gx = grow(s.box[1], s.box[3]);
    const b = L.latLngBounds([[s.box[0] - gy, s.box[1] - gx], [s.box[2] + gy, s.box[3] + gx]]);
    syncing = true;
    const mid = (s.box[1] + s.box[3]) / 2;
    [baseM, futureM].forEach((m) => { m.setMaxBounds(null); m.setMinZoom(0); });
    const o = { padding: [34, 44], maxZoom: 6, animate: false };
    futureM.fitBounds(b, o); baseM.setView(futureM.getCenter(), futureM.getZoom(), { animate: false });
    // The map can be moved around the whole world, and zoomed out until the world fills its height.
    const limit = L.latLngBounds([[-85, mid - 270], [85, mid + 270]]).extend(futureM.getBounds());
    const least = Math.min(futureM.getZoom(), Math.ceil(Math.log2(Math.max(256, futureM.getSize().y) / 256) * 4) / 4);
    [baseM, futureM].forEach((m) => { m.setMinZoom(least); m.setMaxBounds(limit); });
    syncing = false;
  }

  function update() {
    const s = state.site, i = idx(), k = state.scenario;
    ["126", "245", "370"].forEach((x) => { $("v-" + x).textContent = pct(s.inside[x][i]); });
    document.querySelector(`input[name="scenario"][value="${k}"]`).checked = true;
    const d = state.decade + "s";
    $("decade").value = state.decade; $("decade").setAttribute("aria-valuetext", d);
    $("decade-out").textContent = d; $("cap-future").textContent = i ? `${d}, ${SCENARIOS[k]} emissions` : d;
    $("show-future").textContent = i ? d : "2010s (start)";
    $("show-base").setAttribute("aria-pressed", String(state.base)); $("show-future").setAttribute("aria-pressed", String(!state.base));
    $("f-wide").textContent = i ? wideText(s.wide[k][i]) : "starting point";
    drawn.swap(mapUrl(s, k, phone.matches && state.base ? 2010 : state.decade));
    drawChart(s);
    $("table").innerHTML = "<table><thead><tr><th scope=\"col\">Decade</th><th scope=\"col\">Low</th><th scope=\"col\">Medium</th><th scope=\"col\">High</th></tr></thead><tbody>" +
      DECADES.map((y, j) => `<tr><td>${y}s</td>` + ["126", "245", "370"].map((x) => `<td>${pct(s.inside[x][j])}</td>`).join("") + "</tr>").join("") + "</tbody></table>";
  }

  // ---- Chart: original habitat left over time ----------------------------------------------
  function drawChart(s) {
    const W = Math.max(300, Math.min(560, $("chart").clientWidth || 380)), H = 196, L_ = 42, R = 74, T = 10, B = 26;
    const top = Math.max(100, Math.ceil(Math.max(...Object.values(s.inside).flat()) / 25) * 25);
    const x = (j) => L_ + (W - L_ - R) * j / LAST, y = (v) => T + (H - T - B) * (1 - v / top);
    const grid = []; for (let v = 0; v <= top; v += 50) grid.push(v);
    const i = idx(), keys = ["126", "245", "370"], order = keys.filter((k) => k !== state.scenario).concat(state.scenario);
    const ends = keys.map((k) => ({ k, y: y(s.inside[k][LAST]) })).sort((a, b) => a.y - b.y);   // keep end labels apart
    ends.forEach((e, n) => { e.ty = n ? Math.max(e.y, ends[n - 1].ty + 14) : e.y; });
    const over = ends[2].ty - (H - B + 2); if (over > 0) for (let n = 2, lim = H - B + 2; n >= 0; n--, lim -= 14) ends[n].ty = Math.min(ends[n].ty, lim);
    const line = (k) => { const on = k === state.scenario;
      return `<polyline fill="none" stroke="${on ? "#0b63a5" : "#a7b5c2"}" stroke-width="${on ? 3 : 2}" stroke-linejoin="round" stroke-linecap="round" points="${s.inside[k].map((v, j) => x(j).toFixed(1) + "," + y(v).toFixed(1)).join(" ")}"/>`; };
    $("chart").innerHTML = `<svg viewBox="0 0 ${W} ${H}" role="img" aria-label="Original habitat left in the 2090s: ${keys.map((k) => `${say(s.inside[k][LAST])} with ${SCENARIOS[k]} emissions`).join(", ")}.">` +
      grid.map((v) => `<line x1="${L_}" x2="${W - R}" y1="${y(v)}" y2="${y(v)}" stroke="${v ? "#e1e7ed" : "#a7b5c2"}"/><text x="${L_ - 7}" y="${y(v) + 4}" text-anchor="end">${v}%</text>`).join("") +
      [0, 4, 8].map((j) => `<text x="${x(j)}" y="${H - 6}" text-anchor="${j ? (j === 8 ? "end" : "middle") : "start"}">${DECADES[j]}s</text>`).join("") +
      `<line x1="${x(i)}" x2="${x(i)}" y1="${T}" y2="${H - B}" stroke="#52657a" stroke-width="1"/>` + order.map(line).join("") +
      `<circle cx="${x(i)}" cy="${y(s.inside[state.scenario][i])}" r="5.5" fill="#0b63a5" stroke="#fff" stroke-width="2"/>` +
      ends.map((e) => `<text x="${W - R + 9}" y="${e.ty + 4}" class="${e.k === state.scenario ? "on" : ""}">${SCENARIOS[e.k][0].toUpperCase() + SCENARIOS[e.k].slice(1)}</text>`).join("") + "</svg>";
    $("chart").firstChild.addEventListener("click", (e) => {
      const r = e.currentTarget.getBoundingClientRect(), px = (e.clientX - r.left) * W / r.width;
      setDecade(DECADES[Math.max(0, Math.min(LAST, Math.round((px - L_) / (W - L_ - R) * LAST)))]);
    });
  }

  // ---- Controls ---------------------------------------------------------------------------
  function remember() { history.replaceState(null, "", siteHash(state.site.id)); }
  function setDecade(y) { state.decade = y; state.base = false; update(); remember(); }
  document.querySelectorAll('input[name="scenario"]').forEach((r) => r.addEventListener("change", () => { state.scenario = r.value; state.base = false; update(); remember(); }));
  $("decade").addEventListener("input", (e) => { stopPlay(); setDecade(+e.target.value); });
  $("show-base").addEventListener("click", () => { stopPlay(); state.base = true; update(); });
  $("show-future").addEventListener("click", () => { stopPlay(); state.base = false; update(); });
  $("search").addEventListener("input", applyFilter);
  boxes.forEach((b) => b.addEventListener("change", applyFilter));

  let timer = null, run = 0;
  function stopPlay() { run++; clearTimeout(timer); timer = null; $("play-icon").setAttribute("d", "M2 1l11 6-11 6z"); $("play").setAttribute("aria-label", "Play from the 2010s to the 2090s"); }
  $("play").addEventListener("click", async () => {
    if (timer) { stopPlay(); return; }
    const mine = ++run, s = state.site, k = state.scenario;
    timer = -1;
    $("play-icon").setAttribute("d", "M2 1h4v12H2zM8 1h4v12H8z"); $("play").setAttribute("aria-label", "Pause");
    await Promise.all(DECADES.map((y) => new Promise((done) => { const im = new Image(); im.onload = im.onerror = done; im.src = mapUrl(s, k, y); })));
    if (mine !== run) return;
    let i = state.decade === 2090 ? 0 : idx();
    const step = () => { setDecade(DECADES[i]); if (++i <= LAST) timer = setTimeout(step, 900); else stopPlay(); };
    step();
  });

  $("copy-citation").addEventListener("click", async (e) => {
    const text = `${$("citation-authors").textContent} (2026). Climate change will displace habitats prioritised for marine protected areas in the high seas. Preprint, Research Square. https://doi.org/10.21203/rs.3.rs-10333137/v1`;
    const b = e.currentTarget;
    try { await navigator.clipboard.writeText(text); b.textContent = "Copied"; } catch (err) { b.textContent = "Copying is blocked by the browser"; }
    setTimeout(() => { b.textContent = "Copy citation"; }, 2500);
  });

  let resizeTimer = null;
  window.addEventListener("resize", () => {
    clearTimeout(resizeTimer);
    resizeTimer = setTimeout(() => {
      if (!$("world-view").hidden && worldMap) worldMap.invalidateSize();
      if (state.site && !$("page-explore").hidden) { baseM.invalidateSize({ animate: false }); futureM.invalidateSize({ animate: false }); baseM.setView(futureM.getCenter(), futureM.getZoom(), { animate: false }); update(); }
    }, 150);
  });
  window.addEventListener("hashchange", route);
  buildList();
  route();
})();
