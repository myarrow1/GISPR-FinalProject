// Transfer symbols, labels and route highlighting for the night transit map.
// Called from app.R through htmlwidgets::onRender(map, "function(el, x, data) { initTransfers(this, el, data); }", data).
//
// The server sends one 'transfer_hubs' message per frame:
//   hubs: columns {lat: [...], lng: [...], size, title, flash, top, from_names, to_names,
//         more, r1, r2, n1, n2, others}, one entry per hub (columns are much quicker for
//         the server to send than one object per hub)
//     from_names / to_names: up to three route-pair names joined with "|"
//     r1, r2: route IDs of the first pair (n1, n2 their names); others: other route IDs, joined with ","
// and one 'vehicles' message per frame: {lat, lng, color} arrays, one entry per running trip.

var TX_COLOR_1 = '#00E5FF';    // first route of a label
var TX_COLOR_2 = '#FF4FD8';    // second route of a label
var TX_COLOR_OTHER = '#FDB71A'; // any other routes in a label

function initTransfers(map, el, data) {
  if (window.txInitialised) return;
  window.txInitialised = true;

  // shape_id -> route_id, to find a route's lines on the map
  var shapeRoute = {};
  for (var i = 0; i < data.shape_id.length; i++) {
    shapeRoute[data.shape_id[i]] = data.route_id[i];
  }

  var hubLayer = L.layerGroup().addTo(map);

  //---------------- Zoom: dot size and which labels show ----------------
  function sizeFactor() {
    var z = map.getZoom();
    return z <= 10 ? 0.35 : z === 11 ? 0.45 : z === 12 ? 0.6 : z === 13 ? 0.8 : 1;
  }
  function resizeDots() {
    var f = sizeFactor();
    el.querySelectorAll('.tx-dot').forEach(function (d) {
      var s = Math.max(4, d.getAttribute('data-size') * f) + 'px';
      d.style.width = s;
      d.style.height = s;
    });
  }
  function setZoomClasses() {
    var c = map.getContainer();
    c.classList.toggle('tx-detail', map.getZoom() >= 14);   // street level: all labels
    c.classList.toggle('tx-far', map.getZoom() <= 12);
    resizeDots();
  }
  map.on('zoomend', setZoomClasses);
  setZoomClasses();

  //---------------- Legend toggle for labels ----------------
  el.addEventListener('change', function (e) {
    if (e.target && e.target.id === 'tx-labels-toggle') {
      map.getContainer().classList.toggle('tx-nolabels', !e.target.checked);
    }
  });
  // Clicks on the legend should not drag or zoom the map
  el.querySelectorAll('.map-legend').forEach(function (lg) {
    L.DomEvent.disableClickPropagation(lg);
  });

  //---------------- Route highlighting ----------------
  function eachShape(fn) {
    Object.keys(shapeRoute).forEach(function (sid) {
      var layer = map.layerManager.getLayer('shape', sid);
      if (layer) fn(layer, shapeRoute[sid]);
    });
  }

  // colours: {route_id: colour}. Those routes are drawn thicker in that colour; the rest fade.
  function highlight(colours) {
    eachShape(function (layer, route) {
      if (!layer._txOrig) {
        layer._txOrig = { color: layer.options.color, weight: layer.options.weight,
                          opacity: layer.options.opacity };
      }
      if (colours[route]) {
        layer.setStyle({ color: colours[route], weight: layer._txOrig.weight * 2 + 2, opacity: 1 });
        layer.bringToFront();
      } else {
        layer.setStyle({ color: layer._txOrig.color, weight: layer._txOrig.weight, opacity: 0.12 });
      }
    });
  }

  function unhighlight() {
    eachShape(function (layer) {
      if (layer._txOrig) layer.setStyle(layer._txOrig);
    });
  }

  function coloursFor(r1, r2, others) {
    var c = {};
    (others || []).forEach(function (r) { if (r) c[r] = TX_COLOR_OTHER; });
    if (r2) c[r2] = TX_COLOR_2;
    if (r1) c[r1] = TX_COLOR_1;
    return c;
  }

  //---------------- Drawing hubs ----------------
  function esc(s) {
    return String(s).replace(/&/g, '&amp;').replace(/"/g, '&quot;').replace(/</g, '&lt;');
  }

  // "8→10 · 8→49 +2" with the first pair's routes coloured wherever they appear
  function labelHtml(h) {
    var from = h.from_names.split('|');
    var to = h.to_names.split('|');
    function name(n) {
      if (n === h.n1) return '<span class="r1">' + esc(n) + '</span>';
      if (n === h.n2) return '<span class="r2">' + esc(n) + '</span>';
      return esc(n);
    }
    var parts = from.map(function (f, k) { return name(f) + '→' + name(to[k]); });
    return parts.join(' · ') + (h.more > 0 ? '&nbsp; +' + h.more : '');
  }

  // One object per hub from the columns the server sends
  function hubRows(cols) {
    if (!cols || cols.lat == null) return [];
    var keys = Object.keys(cols), arrays = {}, rows = [];
    keys.forEach(function (k) { arrays[k] = [].concat(cols[k]); });   // one hub arrives as scalars
    for (var i = 0; i < arrays.lat.length; i++) {
      var h = {};
      keys.forEach(function (k) { h[k] = arrays[k][i]; });
      rows.push(h);
    }
    return rows;
  }

  Shiny.addCustomMessageHandler('transfer_hubs', function (msg) {
    hubLayer.clearLayers();
    hubRows(msg.hubs).forEach(function (h) {
      var cls = 'tx' + (h.flash ? ' tx-flash' : '') + (h.top ? ' tx-top' : '');
      var html =
        '<div class="' + cls + '" title="' + esc(h.title) + '"' +
        ' data-r1="' + esc(h.r1) + '" data-r2="' + esc(h.r2) + '" data-others="' + esc(h.others) + '">' +
        '<span class="tx-dot" data-size="' + h.size + '"></span>' +
        '<span class="tx-label">' + labelHtml(h) + '</span></div>';
      var icon = L.divIcon({ className: 'tx-icon', html: html, iconSize: [0, 0] });
      L.marker([h.lat, h.lng], {
        icon: icon, keyboard: false, zIndexOffset: h.top ? 1000 : (h.flash ? 500 : 0)
      }).addTo(hubLayer);
    });
    resizeDots();
  });

  //---------------- Vehicles ----------------
  // One small dark dot per running trip, outlined in its route's colour, drawn on a
  // canvas in its own pane above the route lines and below the transfer hubs.
  map.createPane('vehicles');
  map.getPane('vehicles').style.zIndex = 445;
  var vehicleRenderer = L.canvas({ pane: 'vehicles' });
  var vehicleLayer = L.layerGroup().addTo(map);
  var showVehicles = true;

  function vehicleRadius() {
    var z = map.getZoom();
    return z <= 11 ? 2 : z <= 13 ? 2.8 : z <= 15 ? 3.5 : 4.5;
  }
  function asArray(x) { return x == null ? [] : Array.isArray(x) ? x : [x]; }

  Shiny.addCustomMessageHandler('vehicles', function (msg) {
    vehicleLayer.clearLayers();
    var lat = asArray(msg.lat), lng = asArray(msg.lng), col = asArray(msg.color);
    var r = vehicleRadius();
    for (var i = 0; i < lat.length; i++) {
      L.circleMarker([lat[i], lng[i]], {
        renderer: vehicleRenderer, pane: 'vehicles', interactive: false,
        radius: r, weight: 1.2, color: col[i], opacity: 0.9,
        fillColor: '#111114', fillOpacity: 1
      }).addTo(vehicleLayer);
    }
  });
  map.on('zoomend', function () {
    var r = vehicleRadius();
    vehicleLayer.eachLayer(function (m) { m.setRadius(r); });
  });

  // Legend toggle for vehicles
  el.addEventListener('change', function (e) {
    if (e.target && e.target.id === 'tx-vehicles-toggle') {
      showVehicles = e.target.checked;
      if (showVehicles) map.addLayer(vehicleLayer); else map.removeLayer(vehicleLayer);
    }
  });

  //---------------- Play buttons: show which speed is running ----------------
  Shiny.addCustomMessageHandler('play_state', function (msg) {
    var slow = document.getElementById('play_slow');
    var fast = document.getElementById('play_fast');
    if (slow) slow.classList.toggle('active', !!msg.slow);
    if (fast) fast.classList.toggle('active', !!msg.fast);
  });

  //---------------- Hover over a hub ----------------
  el.addEventListener('mouseover', function (e) {
    var t = e.target.closest ? e.target.closest('.tx') : null;
    if (!t) return;
    var others = (t.getAttribute('data-others') || '').split(',');
    highlight(coloursFor(t.getAttribute('data-r1'), t.getAttribute('data-r2'), others));
  });
  el.addEventListener('mouseout', function (e) {
    var t = e.target.closest ? e.target.closest('.tx') : null;
    if (!t || (e.relatedTarget && t.contains(e.relatedTarget))) return;
    unhighlight();
  });
}
