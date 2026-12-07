// GasEngineR (R/gasEngineApp.R): the messages between the Visualizer, shown
// in a frame on its machine screen, and the server.
//
// From the frame: 'stanpumpR-viewer-ready' starts the case, a setting the
// machine screen changes ('stanpumpR-viewer-control') and a request for more
// of the run ('stanpumpR-viewer-more') go to the server.  From the server:
// 'gas-run' hands the frame a run to load, or an extension, and the time to
// show.  Only the frame on this page, with this page's token, is heard.
(function () {
  'use strict';
  var frame = function () { return document.getElementById('gasViewer'); };
  var token = function () { var f = frame(); return f ? f.getAttribute('data-token') : null; };

  window.addEventListener('message', function (e) {
    var f = frame();
    if (e.origin !== location.origin || !f || e.source !== f.contentWindow) return;
    var d = e.data;
    if (!d || typeof d !== 'object' || d.token !== token() || !window.Shiny) return;
    if (d.type === 'stanpumpR-viewer-ready') Shiny.setInputValue('gasReady', ready(), { priority: 'event' });
    else if (d.type === 'stanpumpR-viewer-control' && d.control) Shiny.setInputValue('gasControl', d.control, { priority: 'event' });
    else if (d.type === 'stanpumpR-viewer-more') Shiny.setInputValue('gasMore', d.time, { priority: 'event' });
  });

  // The case kept across a reload (step 7): the server sends the whole case
  // after every change ('gas-case', R/gasEngineLink.R's gasLiveCaseQuery()),
  // kept in this tab's session storage with the time shown and the address
  // it was opened at; a reload of the same address hands it back with the
  // ready message, and the server opens it at that time.  Another address
  // (a new link from stanpumpR) is a new case.
  var KEY = 'gasEngineCase';
  var kept = function () {
    try { var x = JSON.parse(sessionStorage.getItem(KEY)); return x && typeof x === 'object' ? x : null; }
    catch (err) { return null; }
  };
  var keep = function (x) { try { sessionStorage.setItem(KEY, JSON.stringify(x)); } catch (err) { /* full or off */ } };
  // the time shown, or null while the frame has no run (loading)
  var shown = function () {
    try {
      var P = frame().contentWindow.Player;
      return P.run && typeof P.T === 'number' && isFinite(P.T) ? P.T : null;
    } catch (err) { return null; }
  };
  var ready = function () {
    var x = kept();
    if (x && x.from === location.search && typeof x.query === 'string')
      return { at: Date.now(), query: x.query, t: typeof x.t === 'number' ? x.t : 0 };
    return { at: Date.now() };
  };
  setInterval(function () {
    var x = kept();
    var t = shown();
    if (x && x.from === location.search && t !== null) { x.t = t; keep(x); }
  }, 2000);

  $(document).on('shiny:connected', function () {
    Shiny.addCustomMessageHandler('gas-case', function (m) {
      if (m.token !== token() || typeof m.query !== 'string') return;
      var x = kept();
      // the time shown, or, while a restored case is still loading, the time
      // it is being restored to
      var t = shown();
      if (t === null) t = x && x.from === location.search && typeof x.t === 'number' ? x.t : 0;
      keep({ query: m.query, from: location.search, t: t });
    });
    Shiny.addCustomMessageHandler('gas-run', function (m) {
      var f = frame();
      if (!f || m.token !== token()) return;
      var w = f.contentWindow;
      w.postMessage({ type: m.kind === 'load' ? 'stanpumpR-viewer-run' : 'stanpumpR-viewer-extend', run: m.run }, location.origin);
      // A run loaded afresh is shown from the time it is sent to: the case
      // kept for a reload takes that time at once, not the old run's until
      // the next poll (CodeRabbit on PR 1212)
      if (m.kind === 'load') {
        var x = kept();
        if (x && x.from === location.search) { x.t = typeof m.seek === 'number' && isFinite(m.seek) ? m.seek : 0; keep(x); }
      }
      // A run loaded again (a new agent, or the engine started over) is shown
      // at the time it was asked for, still playing
      // A case stopped where its run starts is paused at the stop
      if (m.seek != null || m.pause) setTimeout(function () {
        try {
          if (m.pause) w.Player.pause();
          if (m.seek != null) w.Player.seek(m.seek);
        } catch (err) { /* the frame went away */ }
      }, 0);
    });
    // A setting the server refused: the machine shows the one in force again
    Shiny.addCustomMessageHandler('gas-refuse', function (m) {
      var f = frame();
      if (!f || m.token !== token() || typeof m.setting !== 'string') return;
      f.contentWindow.postMessage({ type: 'stanpumpR-viewer-refuse', setting: m.setting,
        id: typeof m.id === 'number' ? m.id : null }, location.origin);
    });
  });

  // Open in stanpumpR: the window is opened at the click, where a browser
  // allows it, and sent to the link the server writes for the time shown
  var opened = null;
  $(document).on('click', '#gasToStanpumpR', function () {
    var f = frame(), T = 0;
    try { T = f.contentWindow.Player.T || 0; } catch (err) { T = 0; }
    opened = window.open('about:blank', '_blank');
    Shiny.setInputValue('gasExportAt', { time: T, at: Date.now() }, { priority: 'event' });
  });
  $(document).on('shiny:connected', function () {
    Shiny.addCustomMessageHandler('gas-open', function (m) {
      if (m.token !== token() || typeof m.url !== 'string' || !/^https?:\/\//.test(m.url)) return;
      if (opened && !opened.closed) { opened.location.href = m.url; } else { window.open(m.url, '_blank'); }
      opened = null;
    });
  });

  // Apply the physiology at the time the machine shows
  $(document).on('click', '#gasApply', function () {
    var f = frame(), T = 0;
    try { T = f.contentWindow.Player.T || 0; } catch (err) { T = 0; }
    Shiny.setInputValue('gasApplyAt', { time: T, at: Date.now() }, { priority: 'event' });
  });
})();
