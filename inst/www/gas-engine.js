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
    else if (d.type === 'stanpumpR-viewer-more') Shiny.setInputValue('gasMore', { time: d.time, speed: d.speed }, { priority: 'event' });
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
  // A run loaded afresh is posted to the frame, which loads it in a task of
  // its own: until it has, the frame still shows the old run, whose time must
  // not be kept for the new case (CodeRabbit on PR 1212).  `replaced` is the
  // run the frame showed when the new one was posted.
  var awaiting = false, replaced = null;
  // from now until the frame shows a run other than the one it shows now
  // (set once: the case's message and the run's both start it)
  var await_ = function () {
    if (awaiting) return;
    try { var P = frame().contentWindow.Player; replaced = P ? P.run : null; } catch (err) { replaced = null; }
    awaiting = true;
  };
  // the time shown, or null while the frame has no run (loading), or still
  // shows the run a fresh load replaces
  var shown = function () {
    try {
      var P = frame().contentWindow.Player;
      if (awaiting) { if (P.run === replaced) return null; awaiting = false; replaced = null; }
      return P.run && typeof P.T === 'number' && isFinite(P.T) ? P.T : null;
    } catch (err) { return null; }
  };
  var ready = function () {
    var x = kept();
    if (x && x.from === location.search && typeof x.query === 'string')
      return { at: Date.now(), query: x.query, t: typeof x.t === 'number' ? x.t : 0 };
    return { at: Date.now() };
  };
  // the time shown, kept every 2 s and as the page is left, so a reload just
  // after a move of the time bar opens there (Gemini's GasEngineR audit, G5-02)
  var saveTime = function () {
    var x = kept();
    var t = shown();
    if (x && x.from === location.search && t !== null) { x.t = t; keep(x); }
  };
  setInterval(saveTime, 2000);
  // the physiology step in force at the time shown: when the time passes an
  // event the server shows that event in the panel, as long as its controls
  // were not moved (Gemini's GasEngineR audit, G3-02: past the tube slipping
  // at 20 minutes the panel still showed it in the trachea)
  var physiologyStep = null;
  setInterval(function () {
    var t = shown();
    if (t === null || !window.Shiny || !Shiny.setInputValue) return;
    var steps;
    try { steps = frame().contentWindow.Player.run.physiologySteps; } catch (err) { steps = null; }
    if (!Array.isArray(steps) || !steps.length) { physiologyStep = null; return; }
    var i = 0;
    for (var j = 0; j < steps.length; j++) if (steps[j] && steps[j].time <= t + 1e-6) i = j + 1;
    if (i === physiologyStep) return;
    physiologyStep = i;
    // the first reading too: a case reopened just before an event may pass it
    // before the first poll (CodeRabbit on PR 1249); the server keeps controls
    // that were moved
    Shiny.setInputValue('gasPhysiologyAt', { time: t, at: Date.now() }, { priority: 'event' });
  }, 500);
  window.addEventListener('pagehide', saveTime);
  if (typeof document.addEventListener === 'function')
    document.addEventListener('visibilitychange', function () { if (document.visibilityState === 'hidden') saveTime(); });

  $(document).on('shiny:connected', function () {
    Shiny.addCustomMessageHandler('gas-case', function (m) {
      if (m.token !== token() || typeof m.query !== 'string') return;
      var x = kept();
      // the time shown, or, while a restored case is still loading, the time
      // it is being restored to
      // a case loaded afresh carries the time it opens at, which the frame,
      // still showing the old run, cannot give (CodeRabbit on PR 1212)
      var fresh = typeof m.t === 'number' && isFinite(m.t);
      // ... and from then until the frame shows the new run, the poll keeps
      // nothing (CodeRabbit on PR 1212: a poll between this message and the
      // run's kept the old run's time)
      if (fresh) await_();
      var t = fresh ? m.t : shown();
      if (t === null) t = x && x.from === location.search && typeof x.t === 'number' ? x.t : 0;
      keep({ query: m.query, from: location.search, t: t });
    });
    Shiny.addCustomMessageHandler('gas-run', function (m) {
      var f = frame();
      if (!f || m.token !== token()) return;
      var w = f.contentWindow;
      if (m.kind === 'load') { await_(); generation = typeof m.generation === 'number' ? m.generation : null; }
      // the time to show, and a pause at a stop, go with the run, and the
      // Visualizer applies them once it has loaded it (CodeRabbit on PR 1212:
      // sent after it, a seek could arrive while the frame had no run)
      w.postMessage({ type: m.kind === 'load' ? 'stanpumpR-viewer-run' : 'stanpumpR-viewer-extend', run: m.run,
                      seek: typeof m.seek === 'number' ? m.seek : null, pause: m.pause === true }, location.origin);
      // A run loaded afresh is shown from the time it is sent to: the case
      // kept for a reload takes that time at once, not the old run's until
      // the next poll (CodeRabbit on PR 1212)
      if (m.kind === 'load') {
        var x = kept();
        if (x && x.from === location.search) { x.t = typeof m.seek === 'number' && isFinite(m.seek) ? m.seek : 0; keep(x); }
      }
    });
    // The physiology controls moved and not yet applied, and Apply, are
    // marked until they are applied (Richard Epstein, 2026-12-09)
    Shiny.addCustomMessageHandler('gas-pending', function (m) {
      if (m.token !== token()) return;
      var ids = Array.isArray(m.ids) ? m.ids : [];
      document.querySelectorAll('.gas-side .gas-pending').forEach(function (el) { el.classList.remove('gas-pending'); });
      ids.forEach(function (id) {
        var el = document.getElementById(id);
        var group = el && el.closest('.form-group, .checkbox');
        if (group) group.classList.add('gas-pending');
      });
      var apply = document.getElementById('gasApply');
      if (apply) apply.classList.toggle('gas-pending', ids.length > 0);
      var note = document.querySelector('.gas-pending-note');
      if (note) note.style.display = ids.length > 0 ? '' : 'none';
    });
    // The patient's fields: locked while a case runs, opened by Change the
    // patient (Shafer, 2026-12-09)
    Shiny.addCustomMessageHandler('gas-patient', function (m) {
      if (m.token !== token()) return;
      var locked = !!m.locked;
      ['gasWeight', 'gasHeight', 'gasAge', 'gasAdjustToFFM'].forEach(function (id) {
        var el = document.getElementById(id); if (el) el.disabled = locked;
      });
      var sex = document.getElementById('gasSex');
      if (sex && sex.selectize) { if (locked) sex.selectize.disable(); else sex.selectize.enable(); }
      else if (sex) sex.disabled = locked;
      var show = function (sel, on) { var el = document.querySelector(sel); if (el) el.style.display = on ? '' : 'none'; };
      show('#gasEditPatient', locked);
      show('.gas-patient-locked', locked);
      show('#gasRestart', !locked);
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
  // (each export its own window, by number: a refusal closes its own, not a
  // window a later click opened; CodeRabbit on PR 1249)
  var opened = {}, exportId = 0;
  // the number of the run loaded last ('gas-run')
  var generation = null;
  // The time shown, for a case action: while a new case is loading the frame
  // still shows the old one, whose time is not this case's, so the action
  // waits (Codex's GasEngineR audit, G5-01); the server says so
  var actionTime = function (input) {
    var T = shown();
    if (T === null) Shiny.setInputValue('gasLoadingAction', { input: input, at: Date.now() }, { priority: 'event' });
    return T;
  };
  $(document).on('click', '#gasToStanpumpR', function () {
    var T = actionTime('export');
    if (T === null) return;
    exportId += 1;
    opened[exportId] = window.open('about:blank', '_blank');
    Shiny.setInputValue('gasExportAt', { time: T, id: exportId, at: Date.now() }, { priority: 'event' });
  });
  $(document).on('shiny:connected', function () {
    Shiny.addCustomMessageHandler('gas-open', function (m) {
      if (m.token !== token()) return;
      var w = typeof m.id === 'number' ? opened[m.id] : null;
      if (typeof m.id === 'number') delete opened[m.id];
      // no address: the window opened for it is closed (Gemini's GasEngineR
      // audit, G8-01: it stayed open on about:blank)
      if (typeof m.url !== 'string' || !/^https?:\/\//.test(m.url)) {
        if (w && !w.closed) w.close();
        return;
      }
      if (w && !w.closed) { w.location.href = m.url; } else { window.open(m.url, '_blank'); }
    });
  });

  // Copy a link to this case at the time shown (step 12): shown in the field
  // under the button, selected, and copied where the browser allows it
  $(document).on('click', '#gasShare', function () {
    var T = actionTime('share');
    if (T === null) return;
    // the run the time was read from, which the server checks against the
    // case it holds (CodeRabbit on PR 1217)
    Shiny.setInputValue('gasShareAt', { time: T, generation: generation, at: Date.now() }, { priority: 'event' });
  });
  $(document).on('shiny:connected', function () {
    Shiny.addCustomMessageHandler('gas-share', function (m) {
      if (m.token !== token() || typeof m.url !== 'string' || !/^https?:\/\//.test(m.url)) return;
      var field = document.getElementById('gasShareLink'), button = document.getElementById('gasShare');
      if (!field) return;
      field.value = m.url; field.style.display = '';
      field.focus(); field.select();
      var said = function (text) { if (button) { button.textContent = text; setTimeout(function () { button.textContent = 'Copy a link to this case'; }, 2500); } };
      try {
        navigator.clipboard.writeText(m.url).then(function () { said('Copied'); }, function () { said('Copy it from the box below'); });
      } catch (err) { said('Copy it from the box below'); }
    });
  });

  // Apply the physiology at the time the machine shows
  $(document).on('click', '#gasApply', function () {
    var T = actionTime('apply');
    if (T === null) return;
    Shiny.setInputValue('gasApplyAt', { time: T, at: Date.now() }, { priority: 'event' });
  });

  // The units box (R/internationalUnits.R): the run is sent again from the
  // time shown so that the machine screen and the graphs take the new units;
  // nothing the engine computed changes, only what the page draws.
  $(document).on('change', '#internationalUnits', function () {
    var T = shown();
    Shiny.setInputValue('gasUnitsAt', { time: T === null ? 0 : T, at: Date.now() },
                        { priority: 'event' });
  });
})();
