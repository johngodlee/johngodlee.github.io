/* UK temperature today vs the same day in past years.
 *
 * History: web/data/grid.json + web/data/doy/MM-DD.bin (ERA5 daily means,
 * built by pipeline/build_history.py).
 * Today: Open-Meteo forecast API, hourly 2 m temperature averaged over the
 * UTC day, to match how the ERA5 daily means are defined.
 */

const HOT = getComputedStyle(document.documentElement).getPropertyValue("--hot").trim();
const COLD = getComputedStyle(document.documentElement).getPropertyValue("--cold").trim();
const CHUNK = 50;         // locations per Open-Meteo request

const fmt1 = d3.format("+.1f");
const fmtT = d3.format(".1f");
const fmtSigned = (v, dp) => (v < 0 ? "\u2212" : "+") + Math.abs(v).toFixed(dp);

// ---------- dates (always the UK calendar day) ----------
function londonISO(d = new Date()) {
  return new Intl.DateTimeFormat("en-CA", { timeZone: "Europe/London" }).format(d);
}
function ordinal(n) {
  const s = ["th", "st", "nd", "rd"], v = n % 100;
  return n + (s[(v - 20) % 10] || s[v] || s[0]);
}
function longDate(iso) {
  const [y, m, d] = iso.split("-").map(Number);
  const dt = new Date(Date.UTC(y, m - 1, d));
  const wd = dt.toLocaleDateString("en-GB", { weekday: "long", timeZone: "UTC" });
  const mon = dt.toLocaleDateString("en-GB", { month: "long", timeZone: "UTC" });
  return { full: `${wd} ${ordinal(d)} ${mon} ${y}`, short: `${ordinal(d)} ${mon}` };
}

const TODAY = londonISO();
const MMDD = TODAY.slice(5);
const DATE = longDate(TODAY);
// reload when the UK date rolls over, so the page always shows today
setInterval(() => { if (londonISO() !== TODAY) location.reload(); }, 60 * 1000);

// ---------- state ----------
let bias = null, biasStats = null;
let grid, hist, today, clim, anom, colour, maxAbs;
let map, marker, selected = null;

// ---------- data loading ----------
async function loadHistory() {
  grid = await (await fetch("data/grid.json")).json();
  const buf = await (await fetch(`data/doy/${MMDD}.bin`)).arrayBuffer();
  hist = new Int16Array(buf);
  try {
    const b = await (await fetch("data/bias.json")).json();
    if (b.bias.length === grid.cells.length) { bias = b.bias; biasStats = b.stats || null; }
  } catch (e) { /* no bias correction available */ }
}

function histValue(y, c) {
  const v = hist[y * grid.cells.length + c];
  return v === grid.nodata ? NaN : v / grid.scale;
}

// Today's values are fetched on a ~0.5 degree subset of cells to stay well
// inside Open-Meteo's free rate limit (600 location-calls a minute). The
// anomaly (today minus the cell's own long-term mean) is then interpolated to
// every cell, which keeps hills and coasts right because the climatology
// carries the local detail.
function sampleCells() {
  const nc = grid.lons.length;
  const pos = new Map(grid.cells.map(([i, j], c) => [i * nc + j, c]));
  const picked = new Set(grid.cells.map(([i, j], c) => (i % 2 === 0 && j % 2 === 0 ? c : -1)).filter(c => c >= 0));
  grid.cells.forEach(([i, j], c) => {
    for (let di = -1; di <= 1; di++) for (let dj = -1; dj <= 1; dj++) {
      if (picked.has(pos.get((i + di) * nc + j + dj))) return;
    }
    picked.add(c);
  });
  return [...picked].sort((a, b) => a - b);
}

const sleep = ms => new Promise(r => setTimeout(r, ms));

async function fetchChunk(idx, status) {
  const p = new URLSearchParams({
    latitude: idx.map(c => grid.lats[grid.cells[c][0]]).join(","),
    longitude: idx.map(c => grid.lons[grid.cells[c][1]]).join(","),
    hourly: "temperature_2m",
    timezone: "GMT",
    start_date: TODAY,
    end_date: TODAY,
  });
  if (grid.elevation) p.set("elevation", idx.map(c => grid.elevation[c]).join(","));
  for (let attempt = 0; attempt < 3; attempt++) {
    const r = await fetch(`https://api.open-meteo.com/v1/forecast?${p}`);
    if (r.status === 429) { status("Open-Meteo is busy, retrying in a minute…"); await sleep(61000); continue; }
    if (!r.ok) throw new Error(`Open-Meteo ${r.status}`);
    const js = await r.json();
    return (Array.isArray(js) ? js : [js]).map(loc => {
      const t = loc.hourly.temperature_2m.filter(v => v != null);
      return t.length ? d3.mean(t) : NaN;
    });
  }
  throw new Error("Open-Meteo rate limit");
}

async function loadTodaySample(sample, status) {
  const key = `uk-temp-today:${TODAY}:${sample.length}:${grid.elevation ? "e" : "n"}`;
  const cached = localStorage.getItem(key);
  if (cached) return JSON.parse(cached).map(v => v ?? NaN);
  const out = [];
  for (let s = 0; s < sample.length; s += CHUNK) {
    out.push(...await fetchChunk(sample.slice(s, s + CHUNK), status));
  }
  Object.keys(localStorage).filter(k => k.startsWith("uk-temp-today:") && k !== key)
    .forEach(k => localStorage.removeItem(k));
  localStorage.setItem(key, JSON.stringify(out.map(v => (isNaN(v) ? null : +v.toFixed(2)))));
  return out;
}

function computeClimatology() {
  const n = grid.cells.length;
  clim = new Float64Array(n);
  for (let c = 0; c < n; c++) {
    const vals = grid.years.map((_, y) => histValue(y, c)).filter(v => !isNaN(v));
    clim[c] = vals.length ? d3.mean(vals) : NaN;
  }
}

function computeAnomaly(sample, sampleT) {
  const n = grid.cells.length;
  // remove the forecast's known offset from ERA5 (pipeline/check_bias.py)
  const off = c => (bias ? bias[c] : 0);
  const pts = sample.map((c, k) => ({ i: grid.cells[c][0], j: grid.cells[c][1], a: sampleT[k] - off(c) - clim[c] }))
    .filter(p => !isNaN(p.a));
  anom = new Float64Array(n);
  today = new Float64Array(n);
  for (let c = 0; c < n; c++) {
    const [i, j] = grid.cells[c];
    let s = 0, ws = 0, exact = NaN;
    for (const p of pts) {
      const d2 = (p.i - i) ** 2 + (p.j - j) ** 2;
      if (d2 === 0) { exact = p.a; break; }
      if (d2 > 9) continue;
      s += p.a / d2; ws += 1 / d2;
    }
    anom[c] = !isNaN(exact) ? exact : ws ? s / ws : NaN;
    today[c] = clim[c] + anom[c];
  }
  maxAbs = Math.max(2, Math.ceil(d3.max(anom, v => (isNaN(v) ? 0 : Math.abs(v)))));
  colour = d3.scaleDiverging(t => d3.interpolateRdBu(1 - t)).domain([-maxAbs, 0, maxAbs]);
}

// ---------- map ----------

function initMap() {
  map = L.map("map", {
    zoomSnap: 0.5, zoomDelta: 0.5, wheelPxPerZoomLevel: 80, wheelDebounceTime: 20,
    minZoom: 4, maxZoom: 11, preferCanvas: true,
  });
  map.attributionControl.setPrefix('<a href="https://leafletjs.com">Leaflet</a>');
  L.tileLayer("https://tile.openstreetmap.org/{z}/{x}/{y}.png", {
    maxZoom: 19,
    // don't fetch tiles for every intermediate step of a pinch or scroll zoom,
    // and keep more off-screen tiles so panning back doesn't refetch them
    updateWhenZooming: false,
    keepBuffer: 4,
    attribution: '&copy; <a href="https://www.openstreetmap.org/copyright">OpenStreetMap</a> contributors',
  }).addTo(map);
  map.fitBounds([[49.9, -8.2], [60.9, 1.8]]);
  map.on("click", e => selectAt(e.latlng));
  map.on("mousemove", e => hoverAt(e));
  map.on("mouseout", () => hideTip());
}

function gridBounds() {
  const h = grid.res / 2;
  return {
    n: grid.lats[0] + h, s: grid.lats[grid.lats.length - 1] - h,
    w: grid.lons[0] - h, e: grid.lons[grid.lons.length - 1] + h,
  };
}

const mercY = lat => Math.log(Math.tan(Math.PI / 4 + (lat * Math.PI) / 360));
const invMercY = y => (Math.atan(Math.sinh(y)) * 180) / Math.PI;

// Each ERA5 grid cell is drawn as its own flat-coloured square, nothing is
// smoothed. All cells go into ONE image (rows spaced in Web Mercator so it
// lines up with the tiles), so zooming is just a CSS scale of one picture.
// Cell outlines are a single multi-line layer shown once you zoom in.
async function drawHeat() {
  const nr = grid.lats.length, nc = grid.lons.length, b = gridBounds();
  const field = new Array(nr * nc).fill(null);
  grid.cells.forEach(([i, j], c) => { if (!isNaN(anom[c])) field[i * nc + j] = d3.rgb(colour(anom[c])); });

  const PX = 8;  // image pixels per cell across
  const W = nc * PX;
  const yN = mercY(b.n), yS = mercY(b.s);
  const H = Math.round(W * (yN - yS) / (((b.e - b.w) * Math.PI) / 180));
  const cv = document.createElement("canvas");
  cv.width = W; cv.height = H;
  const ctx = cv.getContext("2d");
  const img = ctx.createImageData(W, H);
  for (let py = 0; py < H; py++) {
    const lat = invMercY(yN - ((py + 0.5) / H) * (yN - yS));
    const i = Math.floor((b.n - lat) / grid.res);
    for (let px = 0; px < W; px++) {
      const col = field[i * nc + Math.floor(px / PX)];
      if (!col) continue;
      const k = (py * W + px) * 4;
      img.data[k] = col.r; img.data[k + 1] = col.g; img.data[k + 2] = col.b; img.data[k + 3] = 255;
    }
  }
  ctx.putImageData(img, 0, 0);
  L.imageOverlay(cv.toDataURL(), [[b.s, b.w], [b.n, b.e]], { opacity: 0.75, className: "cells-layer" }).addTo(map);

  // outline segments: every edge of every cell, each drawn once
  const h = grid.res / 2, seen = new Set(), segs = [];
  const add = (p, q) => {
    const k = [p, q].map(v => v.join()).sort().join("|");
    if (!seen.has(k)) { seen.add(k); segs.push([p, q]); }
  };
  grid.cells.forEach(([i, j]) => {
    const n = +(grid.lats[i] + h).toFixed(3), s = +(grid.lats[i] - h).toFixed(3);
    const w = +(grid.lons[j] - h).toFixed(3), e = +(grid.lons[j] + h).toFixed(3);
    add([n, w], [n, e]); add([s, w], [s, e]); add([n, w], [s, w]); add([n, e], [s, e]);
  });
  const gridLines = L.polyline(segs, { interactive: false, color: "#fff", weight: 1, opacity: 0.9 });

  const outline = await (await fetch("data/uk_outline.geojson")).json();
  L.geoJSON(outline, { interactive: false, style: { color: "#333", weight: 0.8, fill: false } }).addTo(map);

  const toggleLines = () => {
    if (map.getZoom() >= 6.5) gridLines.addTo(map); else gridLines.remove();
  };
  map.on("zoomend", toggleLines);
  toggleLines();
}

let cellIndex;
function nearestCell(latlng) {
  if (!cellIndex) {
    cellIndex = new Map(grid.cells.map(([i, j], c) => [i * grid.lons.length + j, c]));
  }
  const i = Math.round((grid.lats[0] - latlng.lat) / grid.res);
  const j = Math.round((latlng.lng - grid.lons[0]) / grid.res);
  if (i < 0 || j < 0 || i >= grid.lats.length || j >= grid.lons.length) return -1;
  const c = cellIndex.get(i * grid.lons.length + j);
  return c === undefined || isNaN(anom[c]) ? -1 : c;
}

function selectAt(latlng) {
  const c = nearestCell(latlng);
  if (c < 0) return;
  selected = c;
  const icon = L.divIcon({ className: "x-marker", html: "✕", iconSize: [30, 30], iconAnchor: [15, 15] });
  if (marker) marker.remove();
  marker = L.marker([grid.lats[grid.cells[c][0]], grid.lons[grid.cells[c][1]]], { icon, interactive: false }).addTo(map);
  drawChart(c);
}

// ---------- tooltip ----------
const tip = document.getElementById("tooltip");
function showTip(html, x, y) {
  tip.innerHTML = html; tip.hidden = false;
  const r = tip.getBoundingClientRect();
  tip.style.left = Math.min(x + 14, innerWidth - r.width - 8) + "px";
  tip.style.top = Math.min(y + 14, innerHeight - r.height - 8) + "px";
}
function hideTip() { tip.hidden = true; }
function hoverAt(e) {
  if (map._animatingZoom) return;
  const c = nearestCell(e.latlng);
  if (c < 0) return hideTip();
  const a = anom[c];
  showTip(`<b class="${a >= 0 ? "hot" : "cold"}">${fmt1(a)} °C</b> vs average<br>Today ${fmtT(today[c])} °C, average ${fmtT(clim[c])} °C`,
    e.originalEvent.clientX, e.originalEvent.clientY);
}

// ---------- legend ----------
function drawLegend() {
  const svg = d3.select("#legend-svg");
  const W = svg.node().getBoundingClientRect().width, m = 16, barH = 14, barY = 20;
  svg.selectAll("*").remove();
  const x = d3.scaleLinear().domain([-maxAbs, maxAbs]).range([m, W - m]);
  const gid = "legend-grad";
  const grad = svg.append("defs").append("linearGradient").attr("id", gid);
  d3.range(0, 1.0001, 0.05).forEach(t =>
    grad.append("stop").attr("offset", t).attr("stop-color", colour(-maxAbs + t * 2 * maxAbs)));
  svg.append("rect").attr("x", m).attr("y", barY).attr("width", W - 2 * m).attr("height", barH)
    .attr("fill", `url(#${gid})`).attr("stroke", "#999").attr("stroke-width", 0.5);
  svg.append("g").attr("class", "axis").attr("transform", `translate(0,${barY + barH})`)
    .call(d3.axisBottom(x).ticks(Math.min(12, maxAbs * 2, Math.floor(W / 55))).tickFormat(d => (d > 0 ? "+" : "") + d + "°C"));
  svg.append("text").attr("class", "end-label").attr("x", m).attr("y", barY - 6).attr("fill", COLD)
    .text("Colder than average");
  svg.append("text").attr("class", "end-label").attr("x", W - m).attr("y", barY - 6).attr("fill", HOT)
    .attr("text-anchor", "end").text("Hotter than average");
}

// ---------- bar chart ----------
function drawChart(c) {
  const [i, j] = grid.cells[c];
  const lat = grid.lats[i], lon = grid.lons[j];
  const t = today[c];
  const rows = grid.years.map((year, y) => ({ year, v: histValue(y, c) }))
    .filter(r => !isNaN(r.v))
    .map(r => ({ ...r, d: t - r.v }))
    .sort((a, b) => b.year - a.year);
  const nHot = rows.filter(r => r.d > 0).length;
  const y0 = d3.min(rows, r => r.year), y1 = d3.max(rows, r => r.year);
  const a = anom[c];

  document.getElementById("chart-head").innerHTML = `
    <h2>${Math.abs(lat).toFixed(2)}°${lat >= 0 ? "N" : "S"}, ${Math.abs(lon).toFixed(2)}°${lon >= 0 ? "E" : "W"}</h2>
    <p>Today: <b>${fmtT(t)} °C</b>. Average for ${DATE.short}, ${y0}–${y1}: ${fmtT(clim[c])} °C
       (<span class="${a >= 0 ? "hot" : "cold"}">${fmt1(a)} °C</span>).</p>
    ${bias ? `<p class="hint">Forecast corrected by ${fmtSigned(-bias[c], 2)} °C here for its average offset from ERA5.</p>` : ""}
    <p>Today is hotter than <span class="hot">${nHot}</span> and colder than
       <span class="cold">${rows.length - nHot}</span> of the last ${rows.length} years on this date.</p>`;

  const el = document.getElementById("chart");
  const W = el.clientWidth - 16;
  const m = { t: 46, r: 18, b: 40, l: 46 };
  const rowH = 8;
  const H = m.t + m.b + rows.length * rowH;
  const lim = Math.max(1, Math.ceil(d3.max(rows, r => Math.abs(r.d))));
  const x = d3.scaleLinear().domain([-lim, lim]).range([m.l, W - m.r]).nice();
  const y = d3.scaleBand().domain(rows.map(r => r.year)).range([m.t, H - m.b]).paddingInner(0.18);

  d3.select(el).selectAll("*").remove();
  const svg = d3.select(el).append("svg").attr("width", W).attr("height", H);

  svg.append("g").attr("class", "axis").attr("transform", `translate(0,${m.t})`)
    .call(d3.axisTop(x).ticks(6).tickFormat(d => (d > 0 ? "+" : "") + d));
  svg.append("g").attr("class", "axis").attr("transform", `translate(0,${H - m.b})`)
    .call(d3.axisBottom(x).ticks(6).tickFormat(d => (d > 0 ? "+" : "") + d));
  svg.append("text").attr("class", "axis-label").attr("x", (m.l + W - m.r) / 2).attr("y", H - 6)
    .attr("text-anchor", "middle").text("Today minus that year (°C)");
  svg.append("text").attr("class", "end-label").attr("x", x(0) - 6).attr("y", 14)
    .attr("text-anchor", "end").attr("fill", COLD).text("← today colder");
  svg.append("text").attr("class", "end-label").attr("x", x(0) + 6).attr("y", 14)
    .attr("fill", HOT).text("today hotter →");

  // year labels every 5 years, plus the most recent
  const yTicks = rows.map(r => r.year).filter(yr => yr % 5 === 0 || yr === y1);
  svg.append("g").attr("class", "axis").attr("transform", `translate(${m.l},0)`)
    .call(d3.axisLeft(y).tickValues(yTicks).tickSize(3))
    .call(g => g.select(".domain").remove());

  svg.append("g").selectAll("rect").data(rows).join("rect")
    .attr("x", r => x(Math.min(0, r.d)))
    .attr("width", r => Math.max(1, Math.abs(x(r.d) - x(0))))
    .attr("y", r => y(r.year)).attr("height", y.bandwidth())
    .attr("fill", r => (r.d >= 0 ? HOT : COLD))
    .on("mousemove", (ev, r) => showTip(
      `<b>${DATE.short} ${r.year}</b>: ${fmtT(r.v)} °C<br>Today is <span class="${r.d >= 0 ? "hot" : "cold"}">${fmtT(Math.abs(r.d))} °C ${r.d >= 0 ? "hotter" : "colder"}</span>`,
      ev.clientX, ev.clientY))
    .on("mouseout", hideTip);

  svg.append("line").attr("x1", x(0)).attr("x2", x(0)).attr("y1", m.t).attr("y2", H - m.b)
    .attr("stroke", "#333").attr("stroke-width", 1);
}

// ---------- methods callout ----------
const dlg = document.getElementById("methods");
document.getElementById("help-btn").addEventListener("click", () => dlg.showModal());
dlg.querySelector(".close").addEventListener("click", () => dlg.close());
// a click on the backdrop lands on the <dialog> itself, outside the inner box
dlg.addEventListener("click", e => { if (e.target === dlg) dlg.close(); });

function fillMethods() {
  const y0 = grid.years[0], y1 = grid.years[grid.years.length - 1], n = y1 - y0 + 1;
  const bs = biasStats;
  const bmean = bias ? d3.mean(bias) : NaN;
  const histSrc = grid.demo
    ? "<p><b>The history is currently synthetic demo data, not real observations.</b> Run <code>pipeline/build_history.py</code> to load ERA5.</p>"
    : "";
  document.getElementById("methods-body").innerHTML = `
    ${histSrc}
    <h3>Historic data</h3>
    <p><a href="https://cds.climate.copernicus.eu/datasets/reanalysis-era5-single-levels">ERA5</a>
    Copernicus/ECMWF global reanalysis, hourly 2 m air temperature at native 0.25° grid
    (about 28 km north–south, 16 km east–west at UK latitudes). ${grid.cells.length} grid cells cover the UK.
    Each day's value is the mean of 24 hourly values from 00:00 to 23:00 UTC. ERA5 starts in ${y0}, so the record
    covers ${n} years (${y0}–${y1}).</p>
    <h3>Average temperature on today's date</h3>
    <p>For each grid cell, the average is the mean of that cell's daily values on today's calendar date 
	in each year from ${y0} to ${y1}. For the 29th of February, only leap years are used.</p>
    <h3>Weather today</h3>
    <ul>
      <li>ERA5 runs about five days behind real time, so temperature data for today's date comes from the
      <a href="https://open-meteo.com/">Open-Meteo</a> forecast API (the "best match" blend of national weather models).</li>
      <li>Hourly 2 m temperature is averaged over today's UTC day, matching the definition as the history.
      Hours in the future of the current day are forecasts, so the value can shift slightly through the day.</li>
      ${grid.elevation ? "<li>Each point is requested at the ERA5 cell's own terrain height, so mountain cells aren't compared with valley-floor forecasts.</li>" : ""}
      <li>To stay within Open-Meteo's free usage limits, today's forecast is fetched for a subset of grid cells,
      sampled every 0.5°. For each of these cells we calculate the anomaly: the difference between today's value and that
      cell's long-term average for the date. These anomalies are then interpolated to the remaining cells by inverse-distance
      weighting. Anomalies vary much more smoothly across space than absolute temperatures do, so interpolating anomalies
      rather than temperatures keeps the effects of terrain and coastlines intact.</li>
      <li>Fetched values are cached in the browser for the rest of the day.</li>
    </ul>
    ${bias ? `<h3>Forecast offset correction</h3>
    <p>ERA5 and Open-Meteo use different models, so they don't agree exactly. To measure the bias between these two sources, a year of archived
    Open-Meteo forecasts${bs ? ` (${bs.start} to ${bs.end})` : ""} was compared with ERA5 at
    ${bs ? bs.n_points : "41"} cells 1° apart, as UTC daily means at ERA5 terrain height.</p>
    <ul>
      <li>On average Open-Meteo was <b>${fmtSigned(bs ? bs.mean : bmean, 2)} °C</b> compared with ERA5.</li>
      <li>The offset does not vary meaningfully through the year (monthly means −0.31 to −0.47 °C), so a single offset value for each cell is used.</li>
      <li>The offset does vary geographically, from ${fmtSigned(bs ? bs.point_min : d3.min(bias), 1)} °C (central Highlands) to
      ${fmtSigned(bs ? bs.point_max : d3.max(bias), 1)} °C (West Midlands), being larger further north and on higher ground.
      Each cell's offset is interpolated from the nearest measured points and subtracted from today's forecast.</li>
      <li>Individual days still scatter around that average by about ${bs ? bs.sd_daily.toFixed(1) : "0.7"} °C (SD). The correction can't remove that,
      so treat small anomalies (under about 1 °C) with caution.</li>
    </ul>` : ""}
    <h3>The map</h3>
    <p>Each square is one ERA5 grid cell, coloured by today's value minus that cell's ${y0}–${y1} average for today's date.
    Red is warmer than average, blue is colder. The colour scale is symmetric and stretches to fit today's largest difference.</p>
    <h3>The bar chart</h3>
    <p>Click a cell to display a bar chart showing the anomaly for each previous year. Each bar is <i>today's</i> value minus that cell's value
    on the same date in a given year. A red bar to the right means today is hotter than that year; a blue bar to the left means colder.</p>
    <h3>Caveats</h3>
    <ul>
      <li>0.25° cells average over topographic features and land cover types so local conditions (e.g. city centre, frost hollow) can differ by several degrees.</li>
      <li>ERA5 is a model reconstruction constrained by observations. Earlier years have fewer observations to draw on, and so are less certain.</li>
      <li>Today's value is a forecast and the history is a reanalysis. The average offset is corrected, but not the day-to-day scatter.</li>
    </ul>`;
}

// ---------- boot ----------
async function main() {
  document.getElementById("title").textContent = DATE.full;
  document.title = `UK temperature, ${DATE.full}`;
  initMap();
  if (location.protocol === "file:") {
    document.getElementById("subtitle").textContent =
      "Open this page through the local server (python3 -m http.server 8765 -d web), not as a file.";
    return;
  }
  try {
    await loadHistory();
  } catch (e) {
    document.getElementById("subtitle").textContent =
      "No history data found. Run pipeline/build_history.py (or pipeline/make_demo.py) first.";
    return;
  }
  document.getElementById("demo-banner").hidden = !grid.demo;
  const y0 = grid.years[0], y1 = grid.years[grid.years.length - 1];
  const sub = document.getElementById("subtitle");
  sub.textContent = "Fetching today's temperatures…";
  computeClimatology();
  const sample = sampleCells();
  let sampleT;
  try {
    sampleT = await loadTodaySample(sample, msg => { sub.textContent = msg; });
  } catch (e) {
    sub.textContent = `Couldn't fetch today's temperatures (${e.message}). Try again later.`;
    return;
  }
  computeAnomaly(sample, sampleT);
  document.getElementById("subtitle").textContent =
    `How much hotter or colder is today's mean temperature than the ${y0}–${y1} average for the same day of the year?`;
  document.getElementById("source").innerHTML =
    `Historic data: <a href="https://cds.climate.copernicus.eu/datasets/reanalysis-era5-single-levels">ERA5 reanalysis</a> (Copernicus)${grid.demo ? " [replaced by synthetic demo data for now]" : ""}, daily mean 2 m temperature, ${y0}-${y1}, 0.25° grid. ` +
    `Today's weather: <a href="https://open-meteo.com/">Open-Meteo</a> forecast, daily mean 2 m temperature` +
    `${bias ? `, corrected for average offset from ERA5 (${fmtSigned(d3.mean(bias), 1)} °C UK mean, varies by grid cell)` : ""}. Days run from midnight to midnight UTC`;
  fillMethods();
  drawLegend();
  await drawHeat();
  addEventListener("resize", () => { drawLegend(); if (selected !== null) drawChart(selected); });
}

main();
