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
    if (d.type === 'stanpumpR-viewer-ready') Shiny.setInputValue('gasReady', Date.now(), { priority: 'event' });
    else if (d.type === 'stanpumpR-viewer-control' && d.control) Shiny.setInputValue('gasControl', d.control, { priority: 'event' });
    else if (d.type === 'stanpumpR-viewer-more') Shiny.setInputValue('gasMore', d.time, { priority: 'event' });
  });

  $(document).on('shiny:connected', function () {
    Shiny.addCustomMessageHandler('gas-run', function (m) {
      var f = frame();
      if (!f || m.token !== token()) return;
      var w = f.contentWindow;
      w.postMessage({ type: m.kind === 'load' ? 'stanpumpR-viewer-run' : 'stanpumpR-viewer-extend', run: m.run }, location.origin);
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
