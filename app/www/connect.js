// Connectivity by hour tab: twelve small Leaflet maps, one per hour of the night, that
// pan and zoom together.
//
// The server sends:
//   'cx_static' once: {hours, lat, lng, name (one per hub), lines: [{s, lat, lng}],
//                      tiles, max_native_zoom}
//   'cx_data' when the night or transfer setting changes:
//       {index, direct, transfer: hubs x hours in tenths of a stop, hour by hour (value
//        of hub i in hour h at [h * nHubs + i]); max_index; weight; freq: shapes x hours,
//        vehicles per hour; max_freq}
// The index is in stops: stops reached directly + weight x stops reached only with a
// transfer. Stops are drawn as glowing dots, larger and brighter with the index, and
// larger again when zoomed in; routes as light lines, wider and brighter with vehicles
// per hour.

// One-hue ramp for a dark surface (same as the route matrix): dim for low, bright for high
var CX_RAMP = ['#4a2410', '#7a3614', '#b0481b', '#e76624', '#f48b55', '#f9b48c', '#fdd9c4'];
var CX_LINE = '#b8c4ff';
// Link line colours (Sound Transit), for the swatches beside the last-train times
var CX_LINK = { '1 Line': '#28813F', '2 Line': '#007CAD' };

(function () {
  var st = { maps: [], stopLayers: [], lineLayers: [], tips: [], hubs: null, lines: null,
             data: null, syncing: false };

  // Dots grow when zoomed in past the starting zoom, so stops stay visible and comparable
  var BASE_ZOOM = 10;
  function zoomScale(z) { return Math.min(6, Math.max(0.7, Math.pow(1.6, z - BASE_ZOOM))); }

  function ramp(v) {   // v in 0..1
    v = Math.max(0, Math.min(1, v));
    var x = v * (CX_RAMP.length - 1), i = Math.min(Math.floor(x), CX_RAMP.length - 2), f = x - i;
    var a = CX_RAMP[i], b = CX_RAMP[i + 1];
    function ch(c, k) { return parseInt(c.substr(1 + 2 * k, 2), 16); }
    var rgb = [0, 1, 2].map(function (k) { return Math.round(ch(a, k) + f * (ch(b, k) - ch(a, k))); });
    return 'rgb(' + rgb.join(',') + ')';
  }

  // Round to 1, 2 or 5 times a power of ten
  function nice(x) {
    if (x <= 0) return 0;
    var p = Math.pow(10, Math.floor(Math.log10(x))), m = x / p;
    return (m < 1.5 ? 1 : m < 3.5 ? 2 : m < 7.5 ? 5 : 10) * p;
  }

  // Legend in stops, from 0 to the night's highest index (square-root scale)
  function legend(maxStops) {
    var el = document.getElementById('cx-legend');
    if (!el || el.dataset.max === String(maxStops)) return;
    el.dataset.max = String(maxStops);
    var ticks = [0, nice(maxStops * 0.04), nice(maxStops * 0.2), nice(maxStops * 0.5)]
      .filter(function (t, j, a) { return t < maxStops * 0.9 && (j === 0 || t > a[j - 1]); });
    ticks.push(Math.round(maxStops));
    var marks = ticks.map(function (t) {
      return '<span style="position:absolute;left:' + (100 * Math.sqrt(t / maxStops)) +
             '%;transform:translateX(-50%);top:12px">' + t + '</span>';
    }).join('');
    el.innerHTML =
      '<span class="lg-label">Night Reach Index (stops)</span>' +
      '<span style="position:relative;display:inline-block;width:220px;height:28px">' +
      '<span class="lg-bar" style="position:absolute;top:0;width:220px;background:linear-gradient(to right,' + CX_RAMP.join(',') + ')"></span>' +
      marks + '</span>' +
      '<span class="lg-note">(square-root scale)</span>' +
      '<span class="cx-line-key"><span style="height:1px;opacity:.35"></span><span style="height:2px;opacity:.6"></span>' +
      '<span style="height:4px;opacity:.9"></span></span><span class="lg-label">more vehicles per hour</span>';
  }

  // Create the maps (once the tab is visible, so they get their size)
  function createMaps(m) {
    if (st.maps.length) return;
    var cells = document.querySelectorAll('#cx-grid .cx-map');
    cells.forEach(function (div, i) {
      var map = L.map(div, { zoomControl: i === 0, attributionControl: i === cells.length - 1,
                             preferCanvas: true, zoomSnap: 0.5 }).setView([47.61, -122.31], BASE_ZOOM);
      L.tileLayer(m.tiles, { maxNativeZoom: m.max_native_zoom, maxZoom: 18,
                             attribution: 'Tiles &copy; Esri' }).addTo(map);
      var renderer = L.canvas({ padding: 0.3 });   // one canvas: routes are added before stops, so stops draw on top
      st.lineLayers.push(L.layerGroup().addTo(map));
      st.stopLayers.push(L.layerGroup().addTo(map));
      st.tips.push(L.tooltip({ direction: 'top', offset: [0, -6], className: 'cx-tip' }));
      map._cxRenderer = renderer;
      map.on('zoomend', function () {   // resize this map's dots for the new zoom
        var s = zoomScale(map.getZoom());
        st.stopLayers[i].eachLayer(function (mk) { mk.setRadius(mk.options.baseR * s); });
      });
      map.on('moveend', function () {   // keep every map on the same view
        if (st.syncing) return;
        st.syncing = true;
        st.maps.forEach(function (other) {
          if (other !== map) other.setView(map.getCenter(), map.getZoom(), { animate: false });
        });
        st.syncing = false;
      });
      st.maps.push(map);
    });
  }

  // Last Link train of the evening for each line and direction, on the map of the hour it leaves
  function linkLabels(rows) {
    rows = rows || {};
    var n = rows.line ? [].concat(rows.line).length : 0;
    var col = function (k) { return [].concat(rows[k]); };
    document.querySelectorAll('#cx-grid .cx-cell').forEach(function (cell) {
      var h = +cell.getAttribute('data-hour'), box = cell.querySelector('.cx-link'), html = '';
      for (var j = 0; j < n; j++) {
        if (col('hour')[j] !== h) continue;
        html += '<div><span class="cx-sw" style="background:' + (CX_LINK[col('line')[j]] || '#ccc') + '"></span>' +
                '<b>' + col('dep')[j] + '</b> last ' + col('line')[j] + ' to ' + col('to')[j] +
                ' <span class="cx-dim">(from ' + col('from')[j] + ', arr. ' + col('arr')[j] + ')</span></div>';
      }
      box.innerHTML = html;
      box.style.display = html ? 'block' : 'none';
    });
  }

  function draw() {
    var d = st.data, hubs = st.hubs;
    if (!d || !hubs || !st.maps.length) return;
    linkLabels(d.link_last);
    var n = hubs.lat.length, nShapes = d.freq.length / 12;
    legend(Math.round(d.max_index / 10));
    st.maps.forEach(function (map, h) {
      var lines = st.lineLayers[h], stops = st.stopLayers[h], renderer = map._cxRenderer;
      var zs = zoomScale(map.getZoom());
      lines.clearLayers(); stops.clearLayers();

      // Routes: width and brightness by vehicles per hour on that route and direction
      st.lines.forEach(function (ln) {
        var f = d.freq[h * nShapes + ln.s];
        if (!f) return;
        var v = Math.sqrt(f / d.max_freq);
        L.polyline(ln.latlngs, { renderer: renderer, color: CX_LINE,
                                 weight: 0.4 + 3.2 * v, opacity: 0.12 + 0.55 * v,
                                 interactive: false }).addTo(lines);
      });

      // Stops: lowest first, so the best connected are drawn on top
      var order = [];
      for (var i = 0; i < n; i++) if (d.index[h * n + i] > 0) order.push(i);
      order.sort(function (a, b) { return d.index[h * n + a] - d.index[h * n + b]; });
      order.forEach(function (i) {
        var k = h * n + i, v = Math.sqrt(d.index[k] / d.max_index), col = ramp(v);
        var ll = [hubs.lat[i], hubs.lng[i]];
        if (v > 0.45) {   // soft halo on the best connected: the heat-map glow
          var hr = 3 + 9 * v;
          L.circleMarker(ll, { renderer: renderer, baseR: hr, radius: hr * zs,
                               stroke: false, fillColor: col, fillOpacity: 0.07,
                               interactive: false }).addTo(stops);
        }
        var r = 0.8 + 4 * v;
        var dot = L.circleMarker(ll, { renderer: renderer, baseR: r, radius: r * zs,
                                       stroke: false, fillColor: col, fillOpacity: 0.35 + 0.6 * v });
        dot.on('mouseover', function () {
          var dir = d.direct[k] / 10, tra = d.transfer[k] / 10;
          st.tips[h].setLatLng(ll).setContent(
            '<b>' + hubs.name[i] + '</b><br>' +
            'Night Reach Index: <b>' + Math.round(d.index[k] / 10) + ' stops</b><br>' +
            'Reached directly: ' + Math.round(dir) + ' stops<br>' +
            'Only with a transfer: ' + Math.round(tra) + ' stops<br>' +
            'Reachable in all: ' + Math.round(dir + tra) + ' stops');
          map.openTooltip(st.tips[h]);
        });
        dot.on('mouseout', function () { map.closeTooltip(st.tips[h]); });
        dot.addTo(stops);
      });
    });
  }

  $(function () {
    Shiny.addCustomMessageHandler('cx_static', function (m) {
      st.hubs = { lat: m.lat, lng: m.lng, name: m.name };
      st.lines = m.lines.map(function (ln) {
        var lat = [].concat(ln.lat), lng = [].concat(ln.lng);
        return { s: ln.s, latlngs: lat.map(function (y, j) { return [y, lng[j]]; }) };
      });
      createMaps(m);
      draw();
    });
    Shiny.addCustomMessageHandler('cx_data', function (m) {
      st.data = m;
      draw();
    });
    // Maps created while hidden need to re-check their size when the tab is shown
    $(document).on('click', '.tab-btn[data-tab=connect]', function () {
      setTimeout(function () { st.maps.forEach(function (map) { map.invalidateSize(); }); }, 50);
    });
  });
})();
