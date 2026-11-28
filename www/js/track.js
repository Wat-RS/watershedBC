// ── Anonymous usage tracking ────────────────────────────────────────────────
// Records what people do in the app and sends it to the server in batches (one Shiny
// input every FLUSH_MS, or sooner when the tab is hidden / the queue is long). The server
// writes each batch to the usage_events table in one INSERT (functions_monitoring/usage_events.R).
//
// Sources:
//   - shiny:inputchanged — every Shiny input (buttons, checkboxes, selects, tabs, map clicks,
//     tool modes…), logged only when its value actually changes and a real click, tap or key
//     press came just before it (so updates sent by the server aren't counted); noisy inputs
//     are skipped
//   - user clicks / changes on elements that are NOT Shiny inputs (Lidar, Snow, Stations and
//     timelapse controls, layer control, map PDF, full screen, download links)
//   - Leaflet moveend (debounced): where people look, rounded to ~1 km
// Coordinates are rounded and no IP or identity is recorded: only Shiny's session token.
(function () {
  var FLUSH_MS = 30000, MAX_QUEUE = 100, MAX_VALUE = 400;
  var GESTURE_MS = 2000;   // an input change this soon after a user gesture is the user's
  var queue = [], seen = {}, connected = false, lastGesture = 0;
  ['pointerdown', 'pointerup', 'keydown', 'touchend', 'wheel'].forEach(function (t) {
    document.addEventListener(t, function (e) { if (e.isTrusted) lastGesture = Date.now(); }, true);
  });

  // Inputs that fire constantly or carry no user intent
  var SKIP = /^\.|^track_|^shinyjs-|hover|mouse|_bounds$|_center$|_zoom$|_groups$|_rows_current$|_rows_all$|_state$|_search(_columns)?$|_cell_info$|^plotly_/i;
  // Seek-o-cat: the server logs finished searches, pins and map points by report id instead
  // (seekocat_search / seekocat_pin / seekocat_point); these carry keystrokes or row numbers
  var SKIP_SEEKO = /^seeko-(sel_search|sel_search_auth|zoom_to|map_reports_marker_click|map_reports_click|report_table_)/;

  function round(v) {
    if (typeof v === 'number') return Number.isInteger(v) ? v : Math.round(v * 1000) / 1000;
    if (Array.isArray(v)) return v.map(round);
    if (v && typeof v === 'object') {
      var o = {};
      for (var k in v) if (k !== '.nonce') o[k] = round(v[k]);
      return o;
    }
    return v;
  }
  function clip(v) {
    if (v === undefined) return null;
    var s = JSON.stringify(round(v));
    return s && s.length > MAX_VALUE ? s.slice(0, MAX_VALUE) + '…' : s;
  }

  function log(event, target, value) {
    queue.push({ ts: new Date().toISOString(), event: event, target: String(target || '').slice(0, 200),
                 detail: value === undefined ? null : value });
    if (queue.length >= MAX_QUEUE) flush();
  }

  function flush() {
    if (!queue.length || !connected || !window.Shiny || !Shiny.setInputValue) return;
    var batch = queue; queue = [];
    Shiny.setInputValue('track_batch', JSON.stringify(batch), { priority: 'event' });
  }

  // ── Shiny inputs ──
  $(document).on('shiny:bound', function (e) {
    // Baseline at bind time, so the initial value of an input isn't logged as a change
    if (e.bindingType !== 'input' || !e.binding) return;
    try { seen[e.binding.getId(e.target)] = clip(e.binding.getValue(e.target)); } catch (err) {}
  });
  $(document).on('shiny:inputchanged', function (e) {
    var name = e.name;
    if (!name || SKIP.test(name) || SKIP_SEEKO.test(name)) return;
    var v = clip(e.value);
    if (seen[name] === v) return;
    seen[name] = v;
    if (!connected || Date.now() - lastGesture > GESTURE_MS) return;
    log('input', name, v === null ? null : (v.slice(-1) === '…' ? v : JSON.parse(v)));
  });
  $(document).on('shiny:connected', function () {
    connected = true;
    log('session_start', location.pathname, { w: window.innerWidth, h: window.innerHeight,
                                              ref: document.referrer ? new URL(document.referrer).hostname : null,
                                              bookmark: location.search.indexOf('_state_id_') >= 0 || location.search.indexOf('_inputs_') >= 0 });
  });
  // Not on shiny:connected: that fires before Shiny sends its own first message, and the
  // server reads the bookmark in the URL from whichever message arrives first, so sending
  // a batch then stops bookmarked links restoring their watershed
  $(document).on('shiny:sessioninitialized', flush);

  // ── User actions on elements that aren't Shiny inputs ──
  function label(el) {
    var l = el.closest('label');
    var t = (el.getAttribute('aria-label') || el.title || (l && l.textContent) || el.textContent || '').trim();
    return t.replace(/\s+/g, ' ').slice(0, 80);
  }
  function key(el) {
    var withId = el.id ? el : el.closest('[id]');
    return (withId && withId.id) || el.className || el.tagName.toLowerCase();
  }
  function isShinyInput(el) { return !!el.closest('.shiny-bound-input'); }

  document.addEventListener('click', function (e) {
    if (!e.isTrusted) return;
    var sum = e.target.closest('.guide-page summary');
    if (sum) {   // a guide section opened (not when it's being closed)
      if (!sum.parentElement.open) log('guide_open', sum.textContent.trim().slice(0, 80), null);
      return;
    }
    // Seek-o-cat: a report page or an attached file opened on EcoCat, from the table or a map popup.
    // Target is the report id (file urls are .../documents/r<report id>/...)
    var eco = e.target.closest('.seeko-tab a[href*="/pub/acat/"]');
    if (eco) {
      var href = eco.getAttribute('href') || '';
      var m = href.match(/reportId=(\d+)/) || href.match(/\/documents\/r(\d+)\//);
      return log('seekocat_link', m ? m[1] : '', { kind: /reportId=/.test(href) ? 'report' : 'file',
                                                   where: eco.closest('.leaflet-popup') ? 'map' : 'table',
                                                   label: label(eco) });
    }
    if (e.target.closest('.seeko-zoom')) return;   // map pin: logged by the server (seekocat_pin)
    var el = e.target.closest('a, button, [role=button], .leaflet-bar a');
    if (!el) return;
    if (el.classList.contains('shiny-download-link')) { log('export', el.id, { label: label(el) }); return; }
    var tab = el.closest('.navbar a[data-toggle=tab], .navbar a[data-bs-toggle=tab], .navbar .dropdown-menu a');
    if (tab) return log('page', (tab.getAttribute('data-value') || label(tab)).slice(0, 80), null);
    if (isShinyInput(el) || el.closest('.leaflet-control-layers')) return;  // logged elsewhere
    if (el.closest('.selectize-control, .dataTables_wrapper .paginate_button')) return;
    var lbl = label(el);
    if (el.closest('.guide-page')) return log('guide_click', key(el), { label: lbl });
    log('click', key(el), lbl ? { label: lbl } : null);
  }, true);

  document.addEventListener('change', function (e) {
    if (!e.isTrusted) return;
    var el = e.target;
    if (!el || !/^(INPUT|SELECT|TEXTAREA)$/.test(el.tagName) || isShinyInput(el)) return;
    var v = (el.type === 'checkbox' || el.type === 'radio') ? el.checked : el.value;
    if (el.classList.contains('leaflet-control-layers-selector')) {
      var name = label(el);
      if (el.type === 'radio') return log('basemap', name, null);
      return log(el.checked ? 'layer_on' : 'layer_off', name, null);
    }
    log('control', key(el), { label: label(el), value: v });
  }, true);


  // ── Map view ── (the main map, and the Seek-o-cat map once its tab has been opened)
  function hookMap(sel, target, wait) {
    var w = window.HTMLWidgets && HTMLWidgets.find(sel);
    var map = w && w.getMap && w.getMap();
    if (!map) return setTimeout(function () { hookMap(sel, target, wait); }, wait);
    var t = null, last = '';
    map.on('moveend', function () {
      clearTimeout(t);
      t = setTimeout(function () {
        var c = map.getCenter(), z = map.getZoom();
        var v = { z: z, lat: Math.round(c.lat * 100) / 100, lng: Math.round(c.lng * 100) / 100,
                  user: Date.now() - lastGesture < GESTURE_MS + 1500 };   // false: moved by the app (e.g. zoom to a watershed)
        var s = JSON.stringify(v);
        if (s !== last) { last = s; log('map_view', target, v); }
      }, 1500);
    });
  }
  $(function () {
    hookMap('#mymap', 'mymap', 1000);
    hookMap('#seeko-map_reports', 'seeko', 3000);
  });

  // ── Sending ──
  setInterval(flush, FLUSH_MS);
  document.addEventListener('visibilitychange', function () {
    if (document.visibilityState === 'hidden') { log('tab_hidden', '', null); flush(); }
    else log('tab_visible', '', null);
  });
  window.addEventListener('pagehide', flush);
})();
