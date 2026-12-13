// Conclusions tab: the vehicles-in-service chart (conclusion 1) and the six-route travel
// time matrix (conclusion 4), drawn from the JSON in <script id="cc-data">. Conclusions 2
// and 3 are rendered by the server (they follow the night and transfer settings).

(function () {
  var BUS = '#b8c4ff', LINK = '#3fae5a';
  // Trip-time shades, fastest brightest: 0-30, 30-60, 60-90 min
  var BLUE = ['#85B7EB', '#378ADD', '#185FA5'], ORANGE = ['#f9b48c', '#e76624', '#9c3f16'];
  var NONE = '#2e2e36';

  function clock(halfHour) {
    var m = 18 * 60 + halfHour * 30;
    return ('0' + Math.floor(m / 60) % 24).slice(-2) + ':' + ('0' + m % 60).slice(-2);
  }

  function vehiclesChart(v, all) {
    // Two y axes: buses and streetcars on the left, Link trains on the right (about a
    // tenth as many); the gridlines are shared
    var el = document.getElementById('cc-vehicles');
    var n = v.half_hour.length, W = 640, H = 236, L = 46, R = 46, T = 40, B = 26;
    var bus = v['Bus & streetcar'], link = v.Link;
    // Four gridlines on round steps: the axis top is 4 x the smallest round step that fits
    var top4 = function (max, steps) {
      for (var i = 0; i < steps.length; i++) if (4 * steps[i] >= max) return 4 * steps[i];
      return 4 * steps[steps.length - 1];
    };
    // The same scales on every night: the axes fit the largest value over all nights
    var peak = function (col) { return Math.max.apply(null, Object.keys(all).map(function (k) { return Math.max.apply(null, all[k][col]); })); };
    var maxBus = top4(peak("Bus & streetcar"), [25, 50, 100, 150, 200, 250, 300]);
    var maxLink = top4(peak("Link"), [5, 10, 15, 20, 25]);
    var x = function (i) { return L + i * (W - L - R) / (n - 1); };
    var y = function (val, max) { return T + (H - T - B) * (1 - val / max); };
    var s = '<svg viewBox="0 0 ' + W + ' ' + H + '" width="100%" style="max-width:' + W + 'px" role="img" ' +
            'aria-label="Average vehicles in service every half hour, 18:00 to 06:00">';
    for (var k = 0; k <= 4; k++) {
      var gy = y(k / 4 * maxBus, maxBus);
      s += '<line x1="' + L + '" x2="' + (W - R) + '" y1="' + gy + '" y2="' + gy + '" stroke="#26262e"/>' +
           '<text x="' + (L - 6) + '" y="' + (gy + 4) + '" text-anchor="end">' + (k / 4 * maxBus) + '</text>' +
           '<text x="' + (W - R + 6) + '" y="' + (gy + 4) + '">' + (k / 4 * maxLink) + '</text>';
    }
    // Axis titles, each with its line's swatch
    s += '<line x1="' + L + '" x2="' + (L + 18) + '" y1="12" y2="12" stroke="' + BUS + '" stroke-width="2"/>' +
         '<text x="' + (L + 24) + '" y="16">Buses &amp; streetcars (left axis)</text>' +
         '<text x="' + (W - R) + '" y="16" text-anchor="end">Link trains (right axis)</text>' +
         '<line x1="' + (W - R - 160) + '" x2="' + (W - R - 142) + '" y1="12" y2="12" stroke="' + LINK +
         '" stroke-width="2" stroke-dasharray="8 4"/>';
    // The 01:00-04:00 gap
    s += '<rect x="' + x(14) + '" y="' + T + '" width="' + (x(20) - x(14)) + '" height="' + (H - T - B) +
         '" fill="#FDB71A" opacity="0.07"/><text x="' + ((x(14) + x(20)) / 2) + '" y="' + (T + 12) +
         '" text-anchor="middle" style="fill:#FDB71A">01:00–04:00</text>';
    for (var i = 0; i < n; i += 4) {
      s += '<text x="' + x(i) + '" y="' + (H - 8) + '" text-anchor="middle">' + clock(v.half_hour[i]) + '</text>';
    }
    function line(vals, max, col, dash, label) {
      var d = vals.map(function (val, j) { return (j ? 'L' : 'M') + x(j).toFixed(1) + ',' + y(val, max).toFixed(1); }).join('');
      var out = '<path d="' + d + '" fill="none" stroke="' + col + '" stroke-width="2" stroke-linejoin="round" ' +
                'stroke-linecap="round"' + (dash ? ' stroke-dasharray="' + dash + '"' : '') + '/>';
      vals.forEach(function (val, j) {
        out += '<circle cx="' + x(j) + '" cy="' + y(val, max) + '" r="7" fill="transparent"><title>' + label + ', ' +
               clock(v.half_hour[j]) + ': ' + Math.round(val) + '</title></circle>';
      });
      return out;
    }
    s += line(bus, maxBus, BUS, null, 'Buses and streetcars') + line(link, maxLink, LINK, '8 4', 'Link trains');
    el.innerHTML = s + '</svg><div class="matrix-note" style="margin:2px 0 0">Average vehicles in service in each half hour, for selected service day.</div>';
  }

  function shade(min, ramp) { return min <= 30 ? ramp[0] : min <= 60 ? ramp[1] : ramp[2]; }

  function owlMatrix(d) {
    var m = d.matrix, cells = {};
    for (var i = 0; i < m.origin_area.length; i++) {
      cells[m.origin_area[i] + '|' + m.dest_area[i]] = {
        today: m.trips_today[i] > 0 ? m.min_today[i] : null, owl: m.trips_owl[i] > 0 ? m.min_owl[i] : null,
        tripsToday: m.trips_today[i], tripsOwl: m.trips_owl[i] };
    }
    var html = '<table class="mx"><tr><th></th>' + d.destinations.map(function (c) {
      return '<th class="mx-col">' + c + '</th>'; }).join('') + '</tr>';
    d.origins.forEach(function (o) {
      html += '<tr><th class="mx-row">' + o + '</th>';
      d.destinations.forEach(function (c) {
        var x = cells[o + '|' + c];
        if (!x) { html += '<td></td>'; return; }
        // Orange: within 90 min with the six routes, and either not connected within 90 min
        // today or more than 10 min faster. Blue: connected within 90 min today otherwise.
        var existing = x.today !== null && x.today <= 90;
        var improved = x.owl !== null && x.owl <= 90 && (!existing || x.today - x.owl > 10);
        var col = improved ? shade(x.owl, ORANGE) : existing ? shade(x.today, BLUE) : NONE;
        var tip = o + ' → ' + c + '|' +
          (x.today === null ? 'Today: no trip starts 01:00–04:00' : 'Today: ' + Math.round(x.today) + ' min (' + x.tripsToday + ' trips)') + '|' +
          (x.owl === null ? 'With the six routes: no trip' : 'With the six routes: ' + Math.round(x.owl) + ' min (' + x.tripsOwl + ' trips)');
        html += '<td class="mx-cell cc-cell" style="background:' + col + '" data-tip="' + tip + '"></td>';
      });
      html += '</tr>';
    });
    document.getElementById('cc-matrix').innerHTML = html + '</table>';

    var sw = function (c, label) { return '<span class="lg-swatch" style="background:' + c + ';margin-left:0"></span>' + label; };
    document.getElementById('cc-legend').innerHTML =
      '<span>Connected today</span>' + sw(BLUE[0], '0–30') + sw(BLUE[1], '30–60') + sw(BLUE[2], '60–90 min') +
      '<span style="margin-left:18px">New, or over 10 min faster, with the six routes</span>' + sw(ORANGE[0], '0–30') +
      sw(ORANGE[1], '30–60') + sw(ORANGE[2], '60–90 min') + '<span style="margin-left:18px"></span>' +
      sw(NONE, 'Over 90 min or no trip');

    var tipEl = document.createElement('div');
    tipEl.className = 'matrix-tooltip';
    document.body.appendChild(tipEl);
    $('#cc-matrix').on('mousemove', 'td.cc-cell', function (e) {
      var p = this.getAttribute('data-tip').split('|');
      tipEl.innerHTML = '<b>' + p[0] + '</b><br>' + p[1] + '<br>' + p[2];
      tipEl.style.display = 'block';
      tipEl.style.left = (e.clientX + 14) + 'px';
      tipEl.style.top = (e.clientY + 14) + 'px';
    }).on('mouseleave', 'td.cc-cell', function () { tipEl.style.display = 'none'; });
  }

  $(function () {
    var el = document.getElementById('cc-data');
    if (!el) return;
    var d = JSON.parse(el.textContent);
    // The chart follows the night on the control bar
    var draw = function () { var v = d.vehicles[$('#night').val()]; if (v) vehiclesChart(v, d.vehicles); };
    draw();
    $('#night').on('change', draw);
    owlMatrix(d);
  });
})();
