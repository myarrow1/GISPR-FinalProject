// Travel times & transfers tab: the tab switch (for all three tabs), the two matrices, and the control
// panel's cumulative transfers chart.
//
// The server sends one message per frame for each matrix, only while its tab shows:
//   'tt_frame': {rows, cols, trip, median, with_transfer, starting, used, scale}
//               cell values are flat arrays, row by row (origin), then column (destination)
//   'rx_frame': {labels, counts, locations, max, mode}
//               counts and locations are flat, row by row (arriving route), then column
//               (departing route)
//   'cum_data' / 'cum_frame': the cumulative chart's curve, and the current frame
// Tables are built when their rows or columns change, and otherwise only recoloured.

// One-hue ramps for a dark surface: near the surface for small values, brightest for large.
var TT_RAMP = ['#0e3d7e', '#1757ac', '#2370cd', '#338ced', '#6aabf1', '#9dc8f7', '#cce3fd']; // blue
var RX_RAMP = ['#4a2410', '#7a3614', '#b0481b', '#e76624', '#f48b55', '#f9b48c', '#fdd9c4']; // orange
var NO_SERVICE = '#2e2e36';

function rampColour(ramp, t) {
  t = Math.max(0, Math.min(1, t));
  var x = t * (ramp.length - 1), i = Math.min(Math.floor(x), ramp.length - 2), f = x - i;
  var a = hexRgb(ramp[i]), b = hexRgb(ramp[i + 1]);
  return 'rgb(' + [0, 1, 2].map(function (k) { return Math.round(a[k] + (b[k] - a[k]) * f); }).join(',') + ')';
}
function hexRgb(h) {
  return [parseInt(h.substr(1, 2), 16), parseInt(h.substr(3, 2), 16), parseInt(h.substr(5, 2), 16)];
}
// Dark text on light cells, light text on dark cells
function textOn(rgb) {
  var c = rgb.match(/\d+/g).map(Number);
  var lum = (0.2126 * c[0] + 0.7152 * c[1] + 0.0722 * c[2]) / 255;
  return lum > 0.55 ? '#111114' : '#f2f2f5';
}
function esc(s) {
  return String(s).replace(/&/g, '&amp;').replace(/</g, '&lt;').replace(/"/g, '&quot;');
}
function asArray(x) { return x == null ? [] : Array.isArray(x) ? x : [x]; }

// Build a matrix table: row headers, column headers (rotated when compact), empty cells
function buildTable(container, rows, cols, compact) {
  var html = '<table class="mx' + (compact ? ' mx-compact' : '') + '"><thead><tr><th class="mx-corner"></th>';
  cols.forEach(function (c) { html += '<th class="mx-col"><span>' + esc(c) + '</span></th>'; });
  html += '</tr></thead><tbody>';
  rows.forEach(function (r, i) {
    html += '<tr><th class="mx-row">' + esc(r) + '</th>';
    cols.forEach(function (c, j) { html += '<td class="mx-cell" data-i="' + (i * cols.length + j) + '"></td>'; });
    html += '</tr>';
  });
  container.innerHTML = html + '</tbody></table>';
  container.dataset.key = JSON.stringify([rows, cols]);
  return container.querySelectorAll('td.mx-cell');
}
function cellsFor(container, rows, cols, compact) {
  if (container.dataset.key !== JSON.stringify([rows, cols])) return buildTable(container, rows, cols, compact);
  return container.querySelectorAll('td.mx-cell');
}

function gradientLegend(el, ramp, lowLabel, highLabel, extra) {
  el.innerHTML =
    '<span class="lg-label">' + lowLabel + '</span>' +
    '<span class="lg-bar" style="background:linear-gradient(to right,' + ramp.join(',') + ')"></span>' +
    '<span class="lg-label">' + highLabel + '</span>' + (extra || '');
}

// Rewrite a legend only when its content changes (not on every frame)
function setLegendOnce(el, ramp, lowLabel, highLabel, extra) {
  var key = JSON.stringify([lowLabel, highLabel, extra]);
  if (el.dataset.key === key) return;
  el.dataset.key = key;
  gradientLegend(el, ramp, lowLabel, highLabel, extra);
}

//---------------- Cumulative transfers chart (control panel) ----------------
// An SVG line chart: the whole night in grey, up to the current frame in cyan.
// 'cum_data' sends the night's values when the night or setting changes;
// 'cum_frame' only moves the current point.
var cumChart = { values: null, frame: 0 };
var CUM_W = 300, CUM_H = 120, CUM_PAD = { l: 34, r: 6, t: 6, b: 18 };

function cumX(i) { return CUM_PAD.l + i / 143 * (CUM_W - CUM_PAD.l - CUM_PAD.r); }
function cumY(v) {
  var top = cumChart.yMax || 1;
  return CUM_H - CUM_PAD.b - v / top * (CUM_H - CUM_PAD.t - CUM_PAD.b);
}
function cumPath(values) {
  return values.map(function (v, i) { return (i ? 'L' : 'M') + cumX(i).toFixed(1) + ',' + cumY(v).toFixed(1); }).join('');
}
function drawCumChart(m) {
  var el = document.getElementById('cum-chart');
  if (!el) return;
  var vals = asArray(m.values), yt = asArray(m.y_ticks), yl = asArray(m.y_labels);
  var xt = asArray(m.x_ticks), xl = asArray(m.x_labels);
  cumChart.values = vals;
  cumChart.yMax = Math.max(yt[yt.length - 1], vals[vals.length - 1], 1);
  var svg = '<svg viewBox="0 0 ' + CUM_W + ' ' + CUM_H + '" width="100%" height="' + CUM_H + '">';
  yt.forEach(function (v, i) {
    var y = cumY(v).toFixed(1);
    svg += '<line x1="' + CUM_PAD.l + '" x2="' + (CUM_W - CUM_PAD.r) + '" y1="' + y + '" y2="' + y + '" class="cum-grid"/>' +
           '<text x="' + (CUM_PAD.l - 5) + '" y="' + y + '" class="cum-axis" text-anchor="end" dominant-baseline="middle">' + yl[i] + '</text>';
  });
  xt.forEach(function (f, i) {
    svg += '<text x="' + cumX(f).toFixed(1) + '" y="' + (CUM_H - 4) + '" class="cum-axis" text-anchor="' +
           (i === 0 ? 'start' : i === xt.length - 1 ? 'end' : 'middle') + '">' + xl[i] + '</text>';
  });
  svg += '<path d="' + cumPath(vals) + '" class="cum-night"/>' +
         '<path id="cum-done" class="cum-done"/><circle id="cum-dot" r="3" class="cum-dot"/></svg>';
  el.innerHTML = svg;
  moveCumFrame(cumChart.frame);
}
function moveCumFrame(f) {
  cumChart.frame = f;
  var vals = cumChart.values;
  if (!vals) return;
  var done = document.getElementById('cum-done'), dot = document.getElementById('cum-dot');
  if (!done || !dot) return;
  done.setAttribute('d', cumPath(vals.slice(0, f + 1)));
  dot.setAttribute('cx', cumX(f).toFixed(1));
  dot.setAttribute('cy', cumY(vals[f]).toFixed(1));
}

function fmtCount(n) {
  return n >= 10000 ? Math.round(n / 1000) + 'k' : n >= 1000 ? (n / 1000).toFixed(1) + 'k' : String(n);
}

$(function () {
  //---------------- Tab switch ----------------
  $(document).on('click', '.tab-btn', function () {
    var tab = this.getAttribute('data-tab');
    $('.tab-btn').removeClass('active');
    $(this).addClass('active');
    document.body.classList.toggle('show-matrix', tab === 'matrix');
    document.body.classList.toggle('show-connect', tab === 'connect');
    document.body.classList.toggle('show-conclude', tab === 'conclude');
    if (tab === 'map') $(window).trigger('resize');   // let Leaflet re-check its size
    Shiny.setInputValue('active_tab', tab);          // the server updates only the tab shown
    // Shiny only renders outputs it sees: tell it the conclusions tab is now visible
    if (tab === 'conclude') $('#conclude-tab').trigger('shown');
  });

  //---------------- Cumulative chart ----------------
  Shiny.addCustomMessageHandler('cum_data', drawCumChart);
  Shiny.addCustomMessageHandler('cum_frame', function (m) { moveCumFrame(m.frame); });

  //---------------- Tooltip for matrix cells ----------------
  var tip = null;
  $(document).on('mousemove', '.mx-cell', function (e) {
    tip = tip || document.getElementById('matrix-tooltip');
    var text = this.getAttribute('data-tip');
    if (!tip || !text) return;
    tip.innerHTML = text;
    tip.style.display = 'block';
    tip.style.left = (e.clientX + 14) + 'px';
    tip.style.top = (e.clientY + 14) + 'px';
  });
  $(document).on('mouseleave', '.mx-cell', function () { if (tip) tip.style.display = 'none'; });

  //---------------- Travel-time matrix ----------------
  Shiny.addCustomMessageHandler('tt_frame', function (m) {
    var rows = asArray(m.rows), cols = asArray(m.cols);
    var trip = asArray(m.trip), median = asArray(m.median), starting = asArray(m.starting);
    var withTransfer = asArray(m.with_transfer), used = asArray(m.used);
    var lo = m.scale[0], hi = m.scale[1];
    var cells = cellsFor(document.getElementById('tt-matrix'), rows, cols, false);
    setLegendOnce(document.getElementById('tt-legend'), TT_RAMP, lo + ' min', hi + '+ min', '');

    cells.forEach(function (td) {
      var k = +td.getAttribute('data-i');
      var from = rows[Math.floor(k / cols.length)], to = cols[k % cols.length];
      var head = '<b>' + esc(from) + ' → ' + esc(to) + '</b><br>';
      if (from === to) {
        td.textContent = '–'; td.style.background = 'transparent'; td.style.color = '#6a6a75';
        td.setAttribute('data-tip', head + 'Same area');
      } else if (trip[k] == null) {
        td.textContent = '–'; td.style.background = NO_SERVICE; td.style.color = '#8a8a95';
        td.setAttribute('data-tip', head + 'No trip starts in this window');
      } else {
        var bg = rampColour(TT_RAMP, (trip[k] - lo) / (hi - lo));
        td.textContent = Math.round(trip[k]);
        td.style.background = bg; td.style.color = textOn(bg);
        var ns = starting[k] || 0;
        td.setAttribute('data-tip', head +
          'Trip time: <b>' + Math.round(trip[k]) + ' min</b> on average<br>' +
          'Trips with a transfer: <b>' + Math.round(100 * withTransfer[k]) + '%</b><br>' +
          'Trip starts in this window: <b>' + (ns > 10 ? '10+' : ns) + '</b>');
      }
    });
  });

  //---------------- Route-to-route transfer matrix ----------------
  Shiny.addCustomMessageHandler('rx_frame', function (m) {
    var labels = asArray(m.labels), counts = asArray(m.counts), locations = asArray(m.locations);
    var n = labels.length, max = Math.max(1, m.max);
    var cells = cellsFor(document.getElementById('rx-matrix'), labels, labels, true);
    setLegendOnce(document.getElementById('rx-legend'), RX_RAMP, '1', fmtCount(max) + ' transfers',
      '<span class="lg-note">(square-root scale; top is the busiest pair of named routes tonight)</span>');

    cells.forEach(function (td) {
      var k = +td.getAttribute('data-i'), c = counts[k] || 0;
      var from = labels[Math.floor(k / n)], to = labels[k % n];
      var head = '<b>' + esc(from) + ' → ' + esc(to) + '</b><br>';
      if (from === to && from !== 'Other routes') {
        td.textContent = ''; td.style.background = 'transparent';
        td.setAttribute('data-tip', head + 'Same route');
      } else if (c === 0) {
        td.textContent = ''; td.style.background = 'transparent';
        td.setAttribute('data-tip', head + 'No transfers');
      } else {
        var bg = rampColour(RX_RAMP, Math.sqrt(c / max));
        td.textContent = fmtCount(c);
        td.style.background = bg; td.style.color = textOn(bg);
        td.setAttribute('data-tip', head + '<b>' + c.toLocaleString() + '</b> feasible transfer' +
          (c === 1 ? '' : 's') + '<br>Distinct transfer locations: <b>' + (locations[k] || 0) + '</b>');
      }
    });
  });
});
