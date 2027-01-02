// Not 'shiny:connected': since Shiny 1.14 that fires before the browser sends
// its "init" message, so the inputs set here went to the server first, without
// the page's URL, and the server never restored a bookmarked link's dose
// table, events or thresholds (only the inputs drawn into the page were).
$(document).on('shiny:sessioninitialized', function(event) {
  // Send shiny the current local time
  var timeNow = new Date().toLocaleTimeString();
  Shiny.setInputValue("client_time", timeNow);

  // determine if to show the intro modal based on last time it was shown
  if (introDue()) {
    Shiny.setInputValue('show_intro_modal', true, {priority: 'event'});
  }

  // send shiny the width of the plot
  watchPlotWidth(document.getElementById(PLOT_OUTPUT_ID));
});

// The width of the plot, which the server lays the plot out for
// (input$plotWidth): the width of the plot's OWN element, the one Shiny
// draws the image in, and not of the card around it.  Until 2027-01-02 it
// was the card's (#plotContainer), which is wider than the image by the
// card's padding, 32 px: the server laid every plot out for a width it was
// not drawn at, so the panels came out shorter than the layout reckoned
// (148 px for 170 where the image is 464 px wide) and the ends of the
// longest name beside them were cut off ("lexmedetomidin" on stanpumpR.io in
// a window 1280 px wide; Devin's browser check of pull request 1512).  Shiny
// draws the image at this element's width, so the two cannot differ again
// whatever is put around the plot.
//
// An element that is not on screen measures 0: the
// Simulator's, while the Help tab or Single Paper Review is open.  That is
// not a width, and it was sent as one, so the server called the plot's width
// invalid, and coming back from Help showed "The simulation could not be
// drawn. Invalid plot width." until the real width had been sent again and
// the plot drawn again, which with a slow plot is seconds (Devin's browser QA
// of pull request 1478, 2026-12-28; reproduced on a plain propofol scenario).
// It is no longer sent: the width the server holds is still the plot's, and
// coming back, the same width being no change, redraws nothing.  The server
// reads a 0 the same way (plotWidthHidden() in R/utils.R), for a browser that
// still holds this file as it was.
var PLOT_OUTPUT_ID = 'PlotSimulation';   // the plot's output (R/app_ui.R)
var PLOT_WIDTH_DELAY = 100;   // ms without a new width before one is sent
function plotWidthOnScreen(width) {
  return typeof width === 'number' && isFinite(width) && width > 0;
}
function watchPlotWidth(box) {
  if (!box) return null;
  var timer = null;
  var observer = new ResizeObserver(function(entries) {
    entries.forEach(function(entry) {
      var width = entry.contentRect.width;
      // A width measured just before the section was hidden is still the
      // plot's, so a 0 leaves it waiting to be sent
      if (!plotWidthOnScreen(width)) return;
      clearTimeout(timer);
      timer = setTimeout(function() {
        Shiny.setInputValue('plotWidth', width);
      }, PLOT_WIDTH_DELAY);
    });
  });
  observer.observe(box);
  return observer;
}

// The Max time and Min time sliders (R/app_ui.R) hold minutes, as the
// server, bookmarks and scenarios read them; they are shown in the Time
// units.  Shiny gives each update from the server (a new range and step
// when the unit changes) its own number formatter, so the slider's onUpdate,
// which Shiny's updates leave in place, puts this one back.  Without it the
// slider still works, in minutes.
var TIME_UNIT_MINUTES = {minutes: 1, hours: 60, days: 1440, weeks: 10080};
var TIME_UNIT_SHORT = {minutes: 'min', hours: 'h', days: 'd', weeks: 'wk'};
function formatSliderMinutes(minutes) {
  var unit = $('#timeUnits').val();
  // read by its own keys only: "constructor" is not a unit (Carbon's fourth
  // UI audit, 2026-11-15, L1)
  if (!Object.prototype.hasOwnProperty.call(TIME_UNIT_MINUTES, unit)) unit = 'minutes';
  var x = Math.round(minutes / TIME_UNIT_MINUTES[unit] * 100) / 100;
  return x + ' ' + TIME_UNIT_SHORT[unit];
}
function formatTimeSlider(el) {
  var slider = $(el).data('ionRangeSlider');
  if (!slider || slider.options.prettify === formatSliderMinutes) return;
  slider.update({
    prettify_enabled: true,
    prettify: formatSliderMinutes,
    onUpdate: function() { formatTimeSlider(el); }
  });
}
$(document).on('shiny:bound', '#maximum, #minimum', function() { formatTimeSlider(this); });
$(document).on('shiny:sessioninitialized', function() {
  formatTimeSlider('#maximum');
  formatTimeSlider('#minimum');
});

// The physiology sliders (R/physiology.R) hold log10 of a multiple of normal
// function, -1 to 1, so that they move on a log scale; they show the multiple
// itself.  As for the time sliders, onUpdate puts the formatter back after a
// server update (Reset to normal).
function formatPhysiologyValue(x) {
  var v = Math.pow(10, x);
  if (Math.abs(x) < 0.005) return 'normal';
  return '\u00d7' + (v < 1 ? v.toFixed(2) : v < 10 ? v.toFixed(1) : v.toFixed(0));
}
function formatPhysiologySlider(el) {
  var slider = $(el).data('ionRangeSlider');
  if (!slider || slider.options.prettify === formatPhysiologyValue) return;
  slider.update({
    prettify_enabled: true,
    prettify: formatPhysiologyValue,
    hide_min_max: true,
    onUpdate: function() { formatPhysiologySlider(el); }
  });
}
var PHYSIOLOGY_SLIDERS = '#physiology_liver, #physiology_renal, #physiology_cardiac, #physiology_gi';
$(document).on('shiny:bound', PHYSIOLOGY_SLIDERS, function() { formatPhysiologySlider(this); });
$(document).on('shiny:sessioninitialized', function() {
  $(PHYSIOLOGY_SLIDERS).each(function() { formatPhysiologySlider(this); });
});

// Suggest a schedule's time between levels (tdmScheduleLevelsInput() in
// R/tdm-schedule-server.R) holds the position of one of a list of times, so
// that it moves on a log scale; it shows the time, in the words the server
// wrote beside it (data-level-labels).  As for the sliders above, onUpdate
// puts the formatter back after a server update (a new dose unit).  The
// words are read by their own keys only.  The slider between fewer changes
// and closer to the target (tdmScheduleChangeInput()) shows its miss the
// same way.
function formatLevelSlider(el) {
  var slider = $(el).data('ionRangeSlider');
  var labels = $(el).closest('[data-level-labels]').data('levelLabels');
  if (!slider || !Array.isArray(labels)) return;
  if (slider.options.prettify && slider.options.prettify.levelLabels === labels) return;
  var prettify = function(i) {
    return Object.prototype.hasOwnProperty.call(labels, i) ? String(labels[i]) : String(i);
  };
  prettify.levelLabels = labels;
  slider.update({
    prettify_enabled: true,
    prettify: prettify,
    onUpdate: function() { formatLevelSlider(el); }
  });
}
$(document).on('shiny:bound', '#tdmScheduleLevels, #tdmScheduleChangeMiss', function() {
  formatLevelSlider(this);
});

// The Physiology panel opens on a statement of what the sliders are for
// (physiologyIntro() in R/physiology.R); its button shows the sliders.  The
// server sends physiology_show when the session's physiology is already away
// from normal (a link or a scenario), so a changed slider is never hidden.
// The sliders were drawn while hidden, so they are told they are shown.
function showPhysiologyControls() {
  var controls = $('#physiology-controls');
  if (!controls.length || controls.is(':visible')) return;
  $('#physiology-intro').hide();
  controls.show();
  controls.trigger('shown');
  $(window).trigger('resize');
}
// The ventilated patient's controls (#field_ventilation) are shown by the
// server when the dose table gains a ventilation row.  Their sliders were
// drawn while hidden, so they are told when the field appears.
$(document).on('shiny:connected', function() {
  var field = document.getElementById('field_ventilation');
  if (!field || !window.MutationObserver) return;
  var wasShown = $(field).is(':visible');
  new MutationObserver(function() {
    var shown = $(field).is(':visible');
    if (shown && !wasShown) {
      $(field).trigger('shown');
      $(window).trigger('resize');
    }
    wasShown = shown;
  }).observe(field, { attributes: true, attributeFilter: ['style', 'class'] });
});
$(document).on('click', '.physiology-continue', function(e) {
  e.preventDefault();
  showPhysiologyControls();
});
$(document).on('shiny:connected', function() {
  Shiny.addCustomMessageHandler('physiology_show', function(message) {
    // reveal is false when only a ventilated patient's control is off normal:
    // those are not behind the statement, which then stays
    if (!message || message.reveal !== false) showPhysiologyControls();
    // ... and the sidebar's Physiology section is opened, so that a link or
    // a scenario with physiology away from normal shows it (Steven L. Shafer,
    // 2026-11-28).  The section's own shown event tells the sliders.
    var section = $('#physiology-controls').closest('.accordion-collapse');
    if (section.length && !section.hasClass('show') && window.bootstrap && bootstrap.Collapse) {
      section.one('shown.bs.collapse', function() {
        $('#physiology-controls, #field_ventilation').trigger('shown');
        $(window).trigger('resize');
      });
      bootstrap.Collapse.getOrCreateInstance(section[0]).show();
    }
  });
});

// The startup drug menu (R/startup-drugs.R): each category's summary says how
// many of its drugs are ticked, so a tick is not lost when it is collapsed.
function startupDrugTickedCount(group) {
  var n = $(group).find('input[type=checkbox]:checked').length;
  $(group).find('.startup-drug-ticked').text(n > 0 ? n + ' ticked' : '');
}
$(document).on('change', '.startup-drug-group input[type=checkbox]', function() {
  startupDrugTickedCount($(this).closest('.startup-drug-group'));
});
// Its two views, Drugs by Category and All Drugs (Shafer, 2026-12-04), are
// two sets of boxes, one shown at a time; a drug's box in one view is kept in
// step with its box in the other (the server reads both).
$(document).on('click', '.startup-view-button', function() {
  var view = $(this).data('startup-view');
  var modal = $(this).closest('.modal');
  modal.find('.startup-view-button').each(function() {
    var on = $(this).data('startup-view') === view;
    $(this).toggleClass('active', on).attr('aria-pressed', on ? 'true' : 'false');
  });
  modal.find('.startup-drug-view').each(function() {
    $(this).toggle($(this).data('startup-view') === view);
  });
});
$(document).on('change', '.startup-drug-view input[type=checkbox]', function() {
  var box = this;
  var modal = $(box).closest('.modal');
  modal.find('.startup-drug-view input[type=checkbox]').each(function() {
    // the same drug's box in the other view, changed only when it differs,
    // so the change it sets off ends there
    if (this !== box && this.value === box.value && this.checked !== box.checked) {
      this.checked = box.checked;
      $(this).trigger('change');
    }
  });
});

// Track mouse position so hover tooltip can be positioned correctly when scrolled
let lastMouseX = 0, lastMouseY = 0;
// Where the hover tip was last placed, and how far the pointer may move
// before it is taken down.  The tip is drawn by the server from a debounced
// hover (hoverOpts() in R/app_ui.R), so a new one arrives only once the
// pointer has rested; without this the old tip stayed on screen, at the old
// place, for as long as the pointer kept moving.  Hiding it here is
// immediate; the next tip the server sends is shown afresh.
let hoverTipX = null, hoverTipY = null;
const HOVER_TIP_MOVE_PX = 6;
$(document).on('mousemove', function(e) {
  lastMouseX = e.clientX;
  lastMouseY = e.clientY;
  if (hoverTipX !== null &&
      Math.hypot(e.clientX - hoverTipX, e.clientY - hoverTipY) > HOVER_TIP_MOVE_PX) {
    hideHoverTip();
  }
});

function hideHoverTip() {
  hoverTipX = null;
  hoverTipY = null;
  let tooltip = document.querySelector('#hover_info_box');
  if (tooltip) tooltip.style.display = 'none';
}

// Leaving the plot takes the tip down too: the hover input is not nulled
// outside the plot (nullOutside = FALSE), so the server would not.  A tip
// still on its way from the server when the pointer left (the debounce had
// already fired) is dropped on arrival rather than drawn beside the pointer
// wherever it is now.
let pointerInPlot = false;
$(document).on('mouseenter', '#PlotSimulation', function() { pointerInPlot = true; });
$(document).on('mouseleave', '#PlotSimulation', function() {
  pointerInPlot = false;
  hideHoverTip();
});

// auto-scroll to the bottom of the logs, and fix hover tooltip scroll position
$(document).on('shiny:value', function(event) {
  if (event.target.id === 'logContent' || event.target.id === 'profiling') {
    setTimeout(function() {
      var $logger = $('#' + event.target.id);
      $logger.scrollTop($logger[0].scrollHeight);
    }, 0);
  }
  if (event.target.id === 'hover_info') {
    setTimeout(function() {
      let tooltip = document.querySelector('#hover_info_box');
      if (tooltip && !pointerInPlot) {
        hideHoverTip();
      } else if (tooltip) {
        tooltip.style.left = (lastMouseX + 10) + 'px';
        tooltip.style.top = (lastMouseY + 10) + 'px';
        tooltip.style.display = '';
        hoverTipX = lastMouseX;
        hoverTipY = lastMouseY;
      } else {
        hoverTipX = null;
        hoverTipY = null;
      }
    }, 0);
  }
});

// Help tab (R/help-server.R).  Every link to a help page is an <a> with a
// data-help-page attribute, and every "load this scenario" button has
// data-help-scenario; one delegated handler each forwards them to Shiny, so
// the help needs no per-link inputs.
// A search result found by a heading also carries data-help-anchor, the id
// that heading has on its page, and the page opens at it: when the page comes
// (the shiny:value handler below), or at once if it is the page shown.
// The heading is looked for inside the help page only: a heading's id can be
// a control's id elsewhere in the app (the Simulator's "sex", the CYP fields),
// which a lookup of the whole document finds first (Devin on #1075).
var helpPendingAnchor = null;
// With `focus`, the heading also takes the focus, as the browser's own jump
// to a fragment moves where Tab goes next (CodeRabbit on #1075).
function helpScrollToAnchor(anchor, focus) {
  var content = document.getElementById('help_content');
  var target = anchor && content ? content.querySelector('#' + CSS.escape(anchor)) : null;
  if (target) {
    target.scrollIntoView({block: 'start'});
    if (focus) {
      if (!target.hasAttribute('tabindex')) target.setAttribute('tabindex', '-1');
      target.focus({preventScroll: true});
    }
    return true;
  }
  return false;
}
// A page's table of contents links to its headings the same way, where the
// browser's own jump went to the control (the Covariates page's "Sex"), and
// moves the focus there, so the keyboard carries on from the section
$(document).on('click', '#help_content a[href^="#"]:not([data-help-page])', function(e) {
  var anchor = $(this).attr('href').slice(1);
  if (!anchor) return;
  e.preventDefault();
  helpScrollToAnchor(anchor, true);
});
$(document).on('click', '[data-help-page]', function(e) {
  e.preventDefault();
  // A help link inside a modal (the investigator pop-up) closes it first
  if ($(this).closest('#shiny-modal').length) $('#shiny-modal').modal('hide');
  var page = $(this).attr('data-help-page');
  var anchor = $(this).attr('data-help-anchor') || null;
  var shown = document.querySelector('#help_content [data-help-id]');
  helpPendingAnchor = null;
  if (anchor && shown && shown.getAttribute('data-help-id') === page) {
    helpScrollToAnchor(anchor);
  } else {
    helpPendingAnchor = anchor;
  }
  Shiny.setInputValue('help_goto', page, {priority: 'event'});
});
// An investigator's name (R/help-investigators.R) opens a pop-up about them
$(document).on('click', '[data-investigator]', function(e) {
  e.preventDefault();
  Shiny.setInputValue('investigator_show', $(this).attr('data-investigator'), {priority: 'event'});
});
$(document).on('click', '[data-help-scenario]', function(e) {
  e.preventDefault();
  Shiny.setInputValue('help_scenario_load', $(this).attr('data-help-scenario'), {priority: 'event'});
});
// A new help page starts at the top, whatever the scroll position of the last
$(document).on('shiny:value', function(event) {
  if (event.target.id === 'help_content') {
    // The page scrolls in bslib's <main>, not the window or .help-main, so a
    // new page opened where the last was left: at its heading, after a
    // search result opened one (Devin's QA of #1075)
    window.scrollTo(0, 0);
    for (var el = event.target; el; el = el.parentElement) el.scrollTop = 0;
    // The page is drawn after this event, so its headings are there a tick on
    var anchor = helpPendingAnchor;
    helpPendingAnchor = null;
    if (anchor) setTimeout(function() { helpScrollToAnchor(anchor); }, 0);
  }
});

// When a modal opens, auto-focus on the first element that wants focus.  The
// Add a dose dialog opened empty (the Add new drug button) focuses its drug
// box instead, so the user can start typing a name at once.
function focusModalStart() {
  var drug = document.getElementById('addDoseDrug');
  if (drug && drug.selectize && !drug.selectize.getValue()) {
    drug.selectize.focus();
    return;
  }
  $('.modal-body .modal-focusme:eq(0)').focus();
}
$(document).on('shown.bs.modal', focusModalStart);

// The browser's own undo (Ctrl+Z) and redo belong to the page, not to the
// field that has the focus: pressed in a dialog with nothing of its own to
// undo, they took back the last edit of a field behind the dialog, a dose
// grid cell or a Patient Profile box, unseen, and the field, focused for it
// and left again, was committed (Carbon's fourth UI audit, 2026-11-15, the
// defect beside H2).  While a dialog is open they act only inside it.
document.addEventListener('beforeinput', function(e) {
  if (e.inputType !== 'historyUndo' && e.inputType !== 'historyRedo') return;
  var open = document.querySelectorAll('.modal.show');
  var modal = open[open.length - 1];
  if (modal && !modal.contains(e.target)) e.preventDefault();
}, true);

// Submit a modal when Enter is pressed while an input is focused (to enable,
// add an attribute `data-submit-btn` containing the ID of the submit button
// to the `modalDialog()` function)
$(document).on('keyup', '.modal-body input, .modal-body textarea', function(e) {
  if (e.key === 'Enter') {
    // ignore if Enter is pressed in a selectize input or a grid
    if ($(this).closest('.selectize-input, .stanpumpr-dose-grid, .stanpumpr-table-grid').length > 0) return;

    e.preventDefault();
    let modal = $(this).closest('.modal-body');
    let submitBtn = modal.attr('data-submit-btn');
    if (submitBtn) $('#' + submitBtn).click();
  }
});

// The welcome is shown once a week (INTRO_INTERVAL_DAYS).  When it was last
// shown is kept in localStorage, not a cookie: stanpumpR.io shows the app in
// a frame from shinyapps.io, a third-party context, where browsers refuse a
// SameSite=Lax cookie (and Chrome one with no SameSite, which it reads as
// Lax), so the welcome came back on every visit (Carbon's second repository
// audit, 2026-11-19, A2-F16).  A frame's localStorage is kept per top-level
// site.  Where storage is refused, the cookie is the fallback.
var INTRO_INTERVAL_DAYS = 7;
var INTRO_KEY = 'stanpumpR.introShown';
function introDue() {
  var now = Date.now();
  try {
    var last = Number(window.localStorage.getItem(INTRO_KEY));
    if (isFinite(last) && last > 0 && last <= now &&
        now - last < INTRO_INTERVAL_DAYS * 864e5) return false;
    window.localStorage.setItem(INTRO_KEY, String(now));
    return true;
  } catch (e) {
    if (getCookie('intro_shown')) return false;
    setCookie('intro_shown', 'true', INTRO_INTERVAL_DAYS);
    return true;
  }
}

function getCookie(name) {
  let match = document.cookie.match(new RegExp('(^| )' + name + '=([^;]+)'));
  return match ? match[2] : null;
}

function setCookie(name, value, days) {
  let date = new Date();
  date.setTime(date.getTime() + (days * 24 * 60 * 60 * 1000));
  // SameSite=Lax, and Secure over HTTPS (Carbon's repository audit, 2026-11-18)
  document.cookie = name + '=' + value + '; expires=' + date.toUTCString() + '; path=/; SameSite=Lax' +
    (location.protocol === 'https:' ? '; Secure' : '');
}


// The Working cover (Steven L. Shafer, 2026-11-15).  A worker runs one
// session's R at a time, so while the server is busy nothing the page sends
// is answered, and a click or a keystroke then waits unseen and lands on a
// page that has changed under it.  After WORKING_COVER_DELAY of a busy
// server the page is covered (no clicks, no focus, no keystrokes) until the
// server is idle again, and says so.  Only the server's own work counts: a
// Single Paper Review runs in a background process and leaves the session
// idle, so its page stays usable (its Stop and Discard buttons included).
// The cover replaces the page spinners the Bayesian update and Suggest
// Dosing put up.
//
// The cover leaves the focus where it was, and with it whatever was being
// typed (Carbon's fourth UI audit, 2026-11-15, H1).  It first made every
// child of <body> inert, which takes the focus from an element inside at
// once: a grid cell being typed in was committed as it stood ("f", its list
// open, became fenoldopamPediatric; a dose of 100 typed as far as "1" was
// stored as 1; "1e" was refused with a message), the next key after the
// cover went found the cell's text selected and replaced it, and an open
// dialog lost its Escape.  Now every element but the focused one and its
// ancestors is made inert, so the focus stays and no focusout fires, and
// every key and click is stopped before it reaches the page (the focused
// element included) until the server is idle; the typing then carries on
// where it stopped.  Ctrl+Z on the page was also the dose table's undo under
// the cover (dose-grid.js, onDocumentKey()), which inert does not stop.
// What is added to the page while the cover is up (a dialog the server
// opens, a notification) is made inert too, and a dialog that opened under
// the cover takes the focus when it lifts, as it would have without it.
var WORKING_COVER_DELAY = 3000;
var WORKING_COVER_TEXT = 'Working. This may take a minute or more.';
// A button whose work is known to take a while says so on its
// data-working-text, and a click on it puts the cover up at once with those
// words, not WORKING_COVER_DELAY later (Steven L. Shafer, 2026-12-12, of
// Suggest a schedule: "Clinicians will expect nearly instant answers from
// stanpumpR. When TDM is searching for a recommendation, consider blocking
// the UI with something that says 'executing lattice search - this may take
// a minute or two' so the user doesn't think it is broken").  If the server
// never takes up the click (no shiny:busy within WORKING_CLICK_WAIT), the
// cover comes down rather than stay up for good.
var WORKING_CLICK_WAIT = 3000;
var workingText = null;
var workingClickTimer = null;
// Between shiny:busy and shiny:idle; and whether the server took up a click
// before the click's own deferred step ran (the busy message can arrive
// first, and then the fallback must not take the cover down while the work
// runs: CodeRabbit on PR 1267)
var workingBusy = false;
var workingClickPending = false;
var workingClickTaken = false;
var workingTimer = null;
var workingUp = false;
var workingInert = [];
var workingObserver = null;

function workingMakeInert(el) {
  if (!(el instanceof HTMLElement) || el.id === 'working-cover' || el.inert) return;
  el.inert = true;
  workingInert.push(el);
}

// A form control's contents (a list's options) are its own, and stay as they are
function workingHoldsOwn(el) {
  return !!el && /^(INPUT|SELECT|TEXTAREA|BUTTON)$/.test(el.tagName);
}

// Every element but `keep` (the focused element, or null) and its ancestors.
// Inert on an ancestor of the focused element would take the focus from it.
function workingInertAround(keep) {
  var chain = [];
  for (var n = keep; n && n !== document.body; n = n.parentElement) chain.unshift(n);
  var parent = document.body;
  chain.forEach(function(onPath) {
    Array.prototype.forEach.call(parent.children, function(c) { if (c !== onPath) workingMakeInert(c); });
    parent = onPath;
  });
  // what is inside the focused element (a dialog that has the focus itself)
  if (!workingHoldsOwn(keep)) Array.prototype.forEach.call(parent.children, workingMakeInert);
}

function workingObserve(keep) {
  if (typeof MutationObserver === 'undefined') return;
  workingObserver = new MutationObserver(function(records) {
    records.forEach(function(rec) {
      Array.prototype.forEach.call(rec.addedNodes, function(node) {
        if (!(node instanceof HTMLElement) || !node.isConnected) return;
        if (node.closest('[inert], #working-cover')) return;
        if (workingHoldsOwn(keep) && keep.contains(node)) return;
        workingMakeInert(node);
      });
    });
  });
  workingObserver.observe(document.body, {childList: true, subtree: true});
}

function showWorkingCover() {
  workingTimer = null;
  if (workingUp || document.getElementById('working-cover')) return;
  var cover = document.createElement('div');
  cover.id = 'working-cover';
  cover.setAttribute('role', 'alert');
  cover.setAttribute('aria-live', 'assertive');
  var card = document.createElement('div');
  card.className = 'working-card';
  var spinner = document.createElement('div');
  spinner.className = 'spinner-border';
  spinner.setAttribute('aria-hidden', 'true');
  var text = document.createElement('p');
  text.textContent = workingText || WORKING_COVER_TEXT;
  card.appendChild(spinner);
  card.appendChild(text);
  cover.appendChild(card);
  // The focused element keeps the focus; a frame's keys would not reach the
  // listeners below, so a focused frame is let go
  var keep = document.activeElement;
  if (!keep || keep === document.body || keep === document.documentElement ||
      !document.body.contains(keep) || keep.tagName === 'IFRAME') keep = null;
  workingUp = true;
  workingInert = [];
  document.body.appendChild(cover);
  workingInertAround(keep);
  workingObserve(keep);
}

// A dialog open with the focus outside it (one the server opened under the
// cover, which could not take the focus then) takes it now: Escape closes a
// dialog only from inside it
function workingRefocus() {
  var open = document.querySelectorAll('.modal.show');
  var modal = open[open.length - 1];
  if (!modal || modal.contains(document.activeElement)) return;
  focusModalStart();
  if (!modal.contains(document.activeElement)) modal.focus();
}

function hideWorkingCover() {
  if (workingTimer !== null) {
    clearTimeout(workingTimer);
    workingTimer = null;
  }
  if (workingClickTimer !== null) {
    clearTimeout(workingClickTimer);
    workingClickTimer = null;
  }
  workingText = null;
  if (workingObserver) {
    workingObserver.disconnect();
    workingObserver = null;
  }
  var wasUp = workingUp;
  workingUp = false;
  workingInert.forEach(function(el) { el.inert = false; });
  workingInert = [];
  var cover = document.getElementById('working-cover');
  if (cover) cover.parentNode.removeChild(cover);
  if (wasUp) workingRefocus();
}

// Under the cover no key or click of the user's reaches the page: the
// listeners run first (on the window, capturing), and stop every one.  The
// keys that work the browser itself, reload and zoom, still do, and an event
// a script raises (a click the server asks for) is not the user's.  A button
// released under the cover is let through, to end a drag begun before it (a
// slider's) rather than leave it held; it cannot click, the click being stopped.
var WORKING_BLOCKED_EVENTS = ['keydown', 'keypress', 'keyup', 'beforeinput', 'paste', 'cut', 'drop',
                              'dragstart', 'pointerdown', 'mousedown', 'click', 'dblclick', 'auxclick',
                              'contextmenu'];
function workingBrowserKey(e) {
  if (e.type.indexOf('key') !== 0) return false;
  if (e.key === 'F5') return true;
  return (e.ctrlKey || e.metaKey) && !e.altKey && /^[rR+=\-0]$/.test(e.key);
}
function workingBlock(e) {
  if (!workingUp || !e.isTrusted) return;
  e.stopImmediatePropagation();
  if (e.cancelable && !workingBrowserKey(e)) e.preventDefault();
}
WORKING_BLOCKED_EVENTS.forEach(function(type) {
  window.addEventListener(type, workingBlock, true);
});

// The user's own click on such a button; after the click's own handlers,
// so that Shiny has sent the button's input first
document.addEventListener('click', function(e) {
  if (!e.isTrusted || workingUp) return;
  var button = e.target instanceof Element ? e.target.closest('[data-working-text]') : null;
  if (!button || button.disabled) return;
  workingText = button.getAttribute('data-working-text');
  workingClickPending = true;
  workingClickTaken = false;
  setTimeout(function() {
    workingClickPending = false;
    // Taken up and already finished: nothing to cover
    if (workingClickTaken && !workingBusy) {
      workingText = null;
      return;
    }
    if (workingTimer !== null) {
      clearTimeout(workingTimer);
      workingTimer = null;
    }
    showWorkingCover();
    // The fallback only while the server has not taken the click up
    if (!workingBusy) workingClickTimer = setTimeout(hideWorkingCover, WORKING_CLICK_WAIT);
  }, 0);
});

$(document).on('shiny:busy', function() {
  workingBusy = true;
  if (workingClickPending) workingClickTaken = true;
  if (workingClickTimer !== null) {
    clearTimeout(workingClickTimer);
    workingClickTimer = null;
  }
  if (workingTimer === null && !workingUp) {
    workingTimer = setTimeout(showWorkingCover, WORKING_COVER_DELAY);
  }
});
$(document).on('shiny:idle', function() {
  workingBusy = false;
  hideWorkingCover();
});
// A session that ended while busy shows Shiny's own reload prompt, which must
// not be covered
$(document).on('shiny:disconnected', function() {
  workingBusy = false;
  hideWorkingCover();
});

// Continue in GasEngineR (the Export panel, R/app_ui.R): the page's query
// string is its bookmark, which GasEngineR reads (R/gasEngineLink.R).  The
// link's address follows the bookmark before any way of opening it (a
// middle click, the context menu, a copy), its query set before any
// fragment the address has; with no bookmark in the address bar (one too
// long to carry, or none yet) the link opens nothing and says why
// (CodeRabbit on PR 1209).  https only, or http to this machine, as
// gasEngineUrlAccepted() rules.
function gasEngineHref(a) {
  var base = a.getAttribute('data-base') || '';
  if (!/[?&]DT=/.test(window.location.search)) return null;
  try {
    var url = new URL(base);
    // judged on the parsed address: no user information, and http only to
    // this machine
    if (url.username || url.password) return null;
    if (url.protocol !== 'https:' &&
        !(url.protocol === 'http:' && (url.hostname === 'localhost' || url.hostname === '127.0.0.1')))
      return null;
    url.search = window.location.search;
    return url.toString();
  } catch (err) {
    return null;
  }
}
function gasEngineSync(a) {
  var href = gasEngineHref(a);
  if (href) a.setAttribute('href', href);
  else a.removeAttribute('href');
  return href;
}
$(document).on('mouseenter focus mousedown contextmenu touchstart', '#gasEngineLink', function() {
  gasEngineSync(this);
});
$(document).on('click auxclick', '#gasEngineLink', function(e) {
  if (gasEngineSync(this)) return;
  e.preventDefault();
  if (e.type === 'click')
    window.alert('This case has no link to carry to GasEngineR: its address is too long ' +
                 'to share, or nothing has been entered yet.');
});


// ---------------------------------------------------------------------------
// The case kept in the browser, and the warning before the host hangs up
// (Steven L. Shafer, 2026-12-08, after Thomas Henthorn reported sessions cut
// off while teaching in an operating room, and a reload bringing the case
// back "only about half the time").  R/session-restore.R has the reasoning.
//
// In short: stanpumpR writes the whole case into its own address, but
// stanpumpR.io shows the app in a frame, so that address is the frame's.  The
// Reload link inside the grey disconnect box reloads the frame, at the
// frame's address, and the case returns; the browser's own reload button, F5,
// Back, or a tablet restoring a discarded tab reload stanpumpr.io, which
// carries nothing.  So the case is kept here as well, and a session that
// opens cold with a recent case in storage offers to restore it.  Restoring
// is a navigation to the saved bookmark, so it runs the same hardened path a
// link does; there is no second way to load a case.
// ---------------------------------------------------------------------------

var CASE_KEY = 'stanpumpR.case';
// A case older than this is not offered: a reload belongs to the day's work,
// and last week's patient must not reappear.
var CASE_MAX_AGE_MS = 12 * 3600 * 1000;
// The longest label the offer will show.  The server's own is three drug
// names and a count, but a stored entry is untrusted like any other, and a
// label of a hundred thousand characters made a card forty thousand pixels
// tall with its buttons off the screen (Codex's audit of the session
// recovery, 2026-12-09, finding 5).
var CASE_LABEL_MAX = 120;
// Read before Shiny connects and writes this session's own bookmark into the
// address: whether the page was opened WITH a case decides whether to offer
// the kept one.
var CASE_OPENED_WITH = window.location.search;

// A kept address is untrusted, like any stored or linked value: it is used
// only to navigate, and only to this page's own address.  Compared as text,
// never parsed, so that nothing resembling another origin can be reached.
function caseOwnUrl(url) {
  if (typeof url !== 'string' || url.length === 0 || url.length > 9000) return false;
  var here = window.location.origin + window.location.pathname;
  // A bookmark always carries a query, so this page's bare address is not a
  // case: restoring it reloaded the same cold page and offered the same case
  // again, for ever (Gemini's finding 10).
  return url.indexOf(here + '?') === 0;
}

function caseForget(store) {
  try { window[store].removeItem(CASE_KEY); } catch (err) { /* refused */ }
}

// A stored label is untrusted: anything but a string is no label, and a long
// one is cut to what the card has room for (Codex's finding 5).
function caseLabel(label) {
  return typeof label === 'string' ? label.slice(0, CASE_LABEL_MAX) : '';
}

// Another stanpumpR on the same origin -- a pull request's preview beside
// production, which shinyapps.io puts on another path -- writes this same key.
// Its case is not ours to read AND NOT OURS TO FORGET: opening a preview
// deleted the case the production app had kept (Devin's review of PR 1252).
function caseOtherApp(url) {
  if (typeof url !== 'string') return false;
  return url.indexOf(window.location.origin + window.location.pathname) !== 0;
}

function caseRead(store) {
  var raw;
  try {
    raw = window[store].getItem(CASE_KEY);
  } catch (err) {
    return null;   // storage refused: there is nothing to read or to forget
  }
  if (!raw) return null;
  var kept = null;
  try { kept = JSON.parse(raw); } catch (err) { kept = null; }
  // left where it is, whatever state it is in: it belongs to another app
  if (kept && typeof kept === 'object' && caseOtherApp(kept.url)) return null;
  // Junk under the key, or a case past the twelve hours: FORGOTTEN, not
  // merely passed over.  A case carries the patient's covariates, and the
  // help page says a kept case is forgotten after twelve hours, so the
  // storage must not go on holding one (Codex's finding 3).
  // An entry carries either this page's own bookmark or an explicit null, the
  // tombstone a case too long to save leaves; an entry with no address at all
  // was read as a tombstone and told the user their case had too many
  // settings (Gemini's finding 10).
  if (!kept || typeof kept !== 'object' ||
      typeof kept.at !== 'number' || !isFinite(kept.at) ||
      !(kept.url === null || caseOwnUrl(kept.url))) {
    caseForget(store);
    return null;
  }
  var age = Date.now() - kept.at;
  if (age >= CASE_MAX_AGE_MS) {
    caseForget(store);
    return null;
  }
  // A clock moved backwards leaves a case in the future: a minute of slack,
  // and that one is KEPT rather than forgotten, the clock being as likely to
  // move back again as the case is to be stale.
  if (age < -60000) return null;
  kept.label = caseLabel(kept.label);
  return kept;
}

// This tab's own case first, then the one any tab left: session storage dies
// with the tab, local storage survives the browser closing.  BOTH are read,
// whichever is offered, because reading is also what forgets a case past the
// twelve hours.
function caseKept() {
  var mine = caseRead('sessionStorage');
  var shared = caseRead('localStorage');
  return mine || shared;
}

// Whether the shared entry is this page's to replace with a tombstone:
// absent, a tombstone itself, or the case this page last wrote.  A live case
// another tab left is NOT, and a tombstone written over it would destroy a
// case that can still be restored while gaining nothing -- the stale-case
// risk a tombstone answers is this page's own (Codex's finding 1).
function caseSharedSpare() {
  var shared = caseRead('localStorage');
  if (!shared || typeof shared.url !== 'string') return true;
  return !!caseMine && shared.at === caseMine.at && shared.url === caseMine.url;
}

function caseWrite(kept) {
  var raw;
  try { raw = JSON.stringify(kept); } catch (err) { return; }
  try { sessionStorage.setItem(CASE_KEY, raw); } catch (err) { /* full, or refused */ }
  // A live case is the latest the browser has, and takes the shared slot; a
  // tombstone takes it only where there is no other tab's case in it.
  if (typeof kept.url !== 'string' && !caseSharedSpare()) return;
  try { localStorage.setItem(CASE_KEY, raw); } catch (err) { /* full, or refused */ }
}

// Forget a case: this tab's own always, and the one every tab shares only
// when it is the same case.  The shared entry can belong to another tab's
// work -- a second case whose tab has since been closed -- and answering an
// offer for THIS case must not throw that away (Devin on PR 1234).
function caseDrop(entry) {
  try { sessionStorage.removeItem(CASE_KEY); } catch (err) { /* refused */ }
  var shared = caseRead('localStorage');
  if (entry && shared && (shared.at !== entry.at || shared.url !== entry.url)) return;
  try { localStorage.removeItem(CASE_KEY); } catch (err) { /* refused */ }
}

// The case this page itself last wrote, or null while it has written none:
// what tells a table emptied by hand from one empty because the page has
// just started.
var caseMine = null;

// What the server last said about THIS session's case, and nothing until it
// has spoken: 'case', 'empty' or 'tooLong'.  stanpumpR writes its own
// bookmark into the address as the session starts, so from then on the
// address is no evidence of anything -- an empty dose table's bookmark
// carries a DT of blank rows (Gemini's finding 2).
var caseServerSaid = null;

// Whether the user emptied THIS page's own case by hand (Delete All Doses).
// A page that never had one is a different thing: there a kept case is worth
// reloading, where here the case is the cleared table itself.
var caseEmptied = false;

// The case to offer, taken once, before the session writes its own empty
// bookmark over it.  A page opened WITH a case is restoring one already, and
// a deep link (R/deep-links.R) was opened for the scenario or the help page
// it names: offering to replace either would be answering a question the
// user did not ask.
// Shiny's own parseQueryString decodes the parameter NAMES, so ?%44T= is a
// bookmark and ?%73cenario= is a deep link: read them the same way, or the
// page and the server disagree about whether this one was opened with a case
// and the offer goes up over a scenario the user asked for (Codex's finding
// 4).
function caseQueryNames(search) {
  return String(search || '').replace(/^\?/, '').split('&').map(function(part) {
    var name = part.split('=')[0].replace(/\+/g, ' ');
    try { return decodeURIComponent(name); } catch (err) { return name; }
  });
}

function caseAddressHasCase(search) {
  return caseQueryNames(search).indexOf('DT') !== -1;
}

function caseOpenedOnPurpose(search) {
  var names = caseQueryNames(search);
  return names.indexOf('DT') !== -1 || names.indexOf('scenario') !== -1 ||
    names.indexOf('help') !== -1;
}
var caseOpenedNames = caseQueryNames(CASE_OPENED_WITH);
var caseOpenedWithLink = caseOpenedNames.indexOf('scenario') !== -1 ||
  caseOpenedNames.indexOf('help') !== -1;
var caseOffer = caseOpenedWithLink ? null : caseKept();
// An address that carries a bookmark may be restoring a case or may be the
// empty one this program wrote for itself, and only the server can say
// which, so where there is one the offer waits for its first word rather
// than being dropped (Gemini's finding 2: a user who pressed Escape on the
// offer and then reloaded could no longer reach the case at all).
var caseOfferWaits = !caseOpenedWithLink && caseAddressHasCase(CASE_OPENED_WITH);

// The page is leaving: the socket closes on the way out, and the disconnect
// card must not flash over a page that is already going.  'pagehide' is the
// page actually going and holds until it comes back; 'beforeunload' is only
// an intention, and a mailto: link (the Edit Drug Defaults dialog has one)
// raises it and then stays exactly where it was -- which left the disconnect
// card suppressed for the rest of the session (Gemini's finding 6), so that
// one counts for a few seconds only.
var CASE_UNLOAD_GRACE_MS = 4000;
var caseLeaving = false;
var caseUnloadAt = 0;
var caseMissedClose = false;

function caseGoing() {
  return caseLeaving || (Date.now() - caseUnloadAt) < CASE_UNLOAD_GRACE_MS;
}

window.addEventListener('pagehide', function() { caseLeaving = true; });
window.addEventListener('beforeunload', function() { caseUnloadAt = Date.now(); });
// ... and is back: a page the browser put aside when the user switched apps
// (the back-forward cache, which is exactly what a tablet does) was marked as
// leaving on the way out, and would have shown nothing when its connection
// turned out to be dead.  A close that arrived while it was away is said now,
// which is the moment the user is there to read it.
window.addEventListener('pageshow', function() {
  caseLeaving = false;
  caseUnloadAt = 0;
  caseMissedRetry();
});

function caseGo(url) {
  caseLeaving = true;
  window.location.replace(url);
}

// THE OFFER, on a page opened cold with a case in storage.  Escape leaves the
// case kept (the user may still want it); "Start fresh" forgets it.
function caseOfferShow() {
  if (!caseOffer || typeof caseOffer.url !== 'string') return;
  if (document.getElementById('session-restore')) return;
  var at = new Date(caseOffer.at);
  var when = isFinite(at.getTime())
    ? at.toLocaleTimeString([], {hour: 'numeric', minute: '2-digit'}) : '';
  var cover = document.createElement('div');
  cover.id = 'session-restore';
  cover.setAttribute('role', 'dialog');
  cover.setAttribute('aria-modal', 'true');
  cover.setAttribute('aria-label', 'Restore the case you were working on');
  var card = document.createElement('div');
  card.className = 'session-card';
  var head = document.createElement('h2');
  head.textContent = 'Restore your case?';
  var text = document.createElement('p');
  text.textContent = 'stanpumpR still has the case you had open' +
    (when ? ' at ' + when : '') +
    (caseOffer.label ? ': ' + caseOffer.label : '') +
    '. Nothing was lost when the connection closed.';
  var buttons = document.createElement('p');
  buttons.className = 'session-buttons';
  var restore = document.createElement('button');
  restore.type = 'button';
  restore.className = 'btn btn-warning';
  restore.textContent = 'Restore this case';
  restore.addEventListener('click', function() { caseGo(caseOffer.url); });
  var fresh = document.createElement('button');
  fresh.type = 'button';
  fresh.className = 'btn btn-outline-secondary ms-2';
  fresh.textContent = 'Start fresh';
  fresh.addEventListener('click', function() { caseDrop(caseOffer); caseOfferHide(); });
  buttons.appendChild(restore);
  buttons.appendChild(fresh);
  card.appendChild(head);
  card.appendChild(text);
  card.appendChild(buttons);
  cover.appendChild(card);
  document.body.appendChild(cover);
  caseHold();
  restore.focus();
}

// What the server says about the address this page was opened with: whether
// the link it carried held a case of its own.  An empty one was this
// program's own bookmark, written for an empty dose table, and the kept case
// is worth offering after all.
//
// It is NOT read off the save-case message, which the bookmark observer sends
// for the blank table before the link's doses are restored: its first word is
// "empty" even for a link that is restoring a case, and the offer went up
// over a session that was restoring correctly (Devin's review of PR 1252).
// R/app_server.R's onRestored() says it once, after the restore; a "case"
// from the save-case message answers it too, since that settles it either
// way, but an "empty" from there never does.
function caseOfferAnswered(verdict) {
  if (!caseOfferWaits) return;
  caseOfferWaits = false;
  if (verdict === 'case') caseOffer = null;
  else caseOfferShow();
}

function caseOfferHide() {
  var cover = document.getElementById('session-restore');
  if (cover) cover.parentNode.removeChild(cover);
  caseRelease();
}

// While one of these cards is up the rest of the page is inert, as under the
// Working cover.  Without it the startup drug menu, a Bootstrap modal, keeps
// the keyboard focus inside itself and Tab never reaches Restore this case
// (Devin on PR 1234); inert also takes the page behind out of the focus
// order altogether, so the two do not fight over it.
var caseInerted = [];
var caseHeld = false;
var caseObserver = null;

function caseMakeInert(el) {
  if (!(el instanceof HTMLElement)) return;   // a text node is not in the way
  if (el.id === 'session-restore' || el.id === 'session-closed' || el.inert) return;
  el.inert = true;
  caseInerted.push(el);
}

function caseHold() {
  if (caseHeld) return;
  caseHeld = true;
  Array.prototype.forEach.call(document.body.children, caseMakeInert);
  // What arrives AFTER the card is up has to be held too, and the startup
  // drug menu is exactly that: the server opens it as the session starts,
  // which is after a page opened cold has put the offer up, and a Bootstrap
  // modal keeps the keyboard focus inside itself -- so Tab never reached
  // "Restore this case", which is the defect this hold was written for
  // (Codex's finding 2; the Working cover has watched for this since
  // Carbon's fourth UI audit, and this did not).
  if (typeof MutationObserver === 'undefined') return;
  caseObserver = new MutationObserver(function(records) {
    records.forEach(function(rec) {
      Array.prototype.forEach.call(rec.addedNodes, caseMakeInert);
    });
  });
  caseObserver.observe(document.body, {childList: true});
}

function caseUnobserve() {
  if (!caseObserver) return;
  caseObserver.disconnect();
  caseObserver = null;
}

function caseRelease() {
  if (!caseHeld) return;
  // The offer and the card share one hold, and the card outlives the offer:
  // a connection that closes while the offer is up leaves the card behind
  // when the offer is dismissed, and releasing then would make a session
  // that has ended reachable again and send the focus back into it
  // (CodeRabbit on PR 1234).  The card keeps the hold, and the focus.
  if (document.getElementById('session-closed')) {
    if (caseCardButton) caseCardButton.focus();
    return;
  }
  caseUnobserve();
  caseInerted.forEach(function(el) { el.inert = false; });
  caseInerted = [];
  caseHeld = false;
  // and the focus goes back into the dialog that had it, as it does when the
  // Working cover lifts: a modal is worked from inside it (CodeRabbit on PR
  // 1234)
  workingRefocus();
}

// The disconnect card's button, while the card is up: what the focus goes to
// when the offer above it is dismissed.
var caseCardButton = null;

$(document).on('keydown', function(e) {
  if (e.key === 'Escape' && document.getElementById('session-restore')) caseOfferHide();
});

$(function() { if (!caseOfferWaits) caseOfferShow(); });

// THE DISCONNECT CARD.  Shiny's own grey-out says "Disconnected from the
// server" with a Reload link that reloads this page, which is right but says
// nothing about the case; on a phone or a tablet the user reaches for the
// browser's reload instead, which on stanpumpR.io opens an empty program.
// This says what happened and reloads the case itself.
function caseDisconnectedUrl() {
  // The address is this program's own bookmark once the session has written
  // it, and it holds a case only where the server said there was one: an
  // empty dose table writes a DT of blank rows, and reloading that address
  // opened an empty program while the kept case went unoffered (Gemini's
  // finding 2).  Before the server's first word the address is all there is.
  if (caseServerSaid === 'case') {
    // the address is that same bookmark and keeps ?debug= with it, so it is
    // preferred; caseMine covers the moment between the server's word and
    // the address being rewritten
    if (caseAddressHasCase(window.location.search)) return window.location.href;
    return caseMine ? caseMine.url : null;
  }
  if (caseServerSaid === null && caseAddressHasCase(window.location.search)) {
    return window.location.href;
  }
  // A case too long for the address cannot be reloaded at all, so there is
  // nothing to look for: reaching into storage offered another tab's case as
  // though it were this session's, under "Your case is safe" (CodeRabbit on
  // PR 1252).
  if (caseServerSaid === 'tooLong') return null;
  // The user cleared this page's table: what a reload gives them is that
  // cleared program, never another tab's case, which "Reload this case" would
  // have opened in its place (Devin's review of PR 1252).
  if (caseEmptied) {
    return caseAddressHasCase(window.location.search) ? window.location.href : null;
  }
  var kept = caseKept();
  return kept && typeof kept.url === 'string' ? kept.url : null;
}

// The close that was held back while the page looked like it was leaving: if
// it is still here once the grace has passed, it is not leaving after all.
function caseMissedRetry() {
  if (!caseMissedClose || caseGoing()) return;
  caseMissedClose = false;
  caseDisconnectedShow();
}

function caseDisconnectedShow() {
  if (document.getElementById('session-closed')) return;
  // The countdown has nothing left to count: the connection is already gone.
  // Stopped before anything else, because a page on its way out shows no card
  // and used to keep its timer, which then put the band up over a connection
  // that had closed (Gemini's finding 6).
  keepAliveStop();
  if (caseGoing()) {
    caseMissedClose = true;
    // 'beforeunload' is an intention the page may never act on, and then
    // nothing else would ever say the connection had closed: 'pageshow' is
    // for a page that really left.  Ask again when the grace ends
    // (CodeRabbit on PR 1252).
    var left = CASE_UNLOAD_GRACE_MS - (Date.now() - caseUnloadAt);
    if (!caseLeaving && left > 0) setTimeout(caseMissedRetry, left + 50);
    return;
  }
  var url = caseDisconnectedUrl();
  // A case too long for the address left a tombstone rather than a stale
  // copy; where storage is refused altogether there is no tombstone to read,
  // so what the server said is asked first (Gemini's finding 9).
  var kept = caseKept();
  var tooLong = !url && (caseServerSaid === 'tooLong' ||
    (!!kept && typeof kept.url !== 'string'));
  document.body.classList.add('stanpumpr-disconnected');
  var cover = document.createElement('div');
  cover.id = 'session-closed';
  cover.setAttribute('role', 'alertdialog');
  cover.setAttribute('aria-label', 'The connection to the server closed');
  var card = document.createElement('div');
  card.className = 'session-card';
  var head = document.createElement('h2');
  head.textContent = 'The connection closed';
  var text = document.createElement('p');
  // Said as it is: a session also ends when something in it fails, and the
  // page cannot tell the two apart, so this names the usual cause without
  // claiming it
  text.textContent = url
    ? 'The connection to the server closed, most often because a session left quiet ' +
      'for a while is freed for other users. Your case is safe.'
    : tooLong
      ? 'The server closed this session. This case had too many settings for stanpumpR ' +
        'to save it, so reloading opens the program empty.'
      : 'The server closed this session. Nothing had been entered yet.';
  var buttons = document.createElement('p');
  buttons.className = 'session-buttons';
  var again = document.createElement('button');
  again.type = 'button';
  again.className = 'btn btn-warning';
  again.textContent = url ? 'Reload this case' : 'Reload stanpumpR';
  again.addEventListener('click', function() {
    if (url) caseGo(url);
    else { caseLeaving = true; window.location.reload(); }
  });
  buttons.appendChild(again);
  card.appendChild(head);
  card.appendChild(text);
  card.appendChild(buttons);
  cover.appendChild(card);
  // The restore offer, if it is up, goes: this card covers it (both are fixed
  // at the same z-index, and the later one wins), and its buttons stayed in
  // the keyboard order behind it, where an unseen Shift+Tab and Enter reached
  // "Start fresh" and threw the kept case away (Gemini's finding 3).  Nothing
  // is lost: this card's own button reloads the same case.
  var offer = document.getElementById('session-restore');
  if (offer) offer.parentNode.removeChild(offer);
  document.body.appendChild(cover);
  // the session behind is over: nothing there is worth reaching.  The hold
  // may be the restore offer's already, which is why caseRelease() checks
  // for this card before it lets go.
  caseCardButton = again;
  caseHold();
  again.focus();
}

$(document).on('shiny:disconnected', caseDisconnectedShow);

// THE WARNING BEFORE THE HOST HANGS UP.  The host closes a browser connection
// that has sent nothing for its idle limit (shinyapps.io: 15 minutes), which
// protects the worker slots every session shares.  The page counts the time
// since it last SENT something -- 'shiny:inputchanged' is exactly that, where
// 'shiny:busy' would also count work the server started itself -- and offers
// to keep the case open before the limit.  Nothing is sent unasked: an
// unattended session still closes and frees its slot, and with the restore
// above that costs the user nothing.
//
// The event is raised just before Shiny decides whether to send the value, so
// an input set to the value it already holds (which Shiny does not resend)
// counts here as traffic that never left.  That only delays the band, and the
// disconnect card is what answers a connection already closed.
var KEEPALIVE_TICK_MS = 1000;
var keepAliveIdleMs = 0;
var keepAliveWarnMs = 0;
var keepAliveSent = Date.now();
var keepAliveTimer = null;

function keepAliveStart(message) {
  var idle = message ? Number(message.idle) : NaN;
  var warn = message ? Number(message.warn) : NaN;
  if (!isFinite(idle) || !isFinite(warn) || idle <= 0 || warn <= 0 || warn >= idle) return;
  keepAliveIdleMs = idle * 1000;
  keepAliveWarnMs = warn * 1000;
  keepAliveTraffic();
  if (keepAliveTimer === null) keepAliveTimer = setInterval(keepAliveTick, KEEPALIVE_TICK_MS);
}

function keepAliveTraffic() {
  keepAliveSent = Date.now();
  keepAliveHide();
}

$(document).on('shiny:inputchanged', keepAliveTraffic);

function keepAliveTick() {
  if (!keepAliveIdleMs) return;
  var quiet = Date.now() - keepAliveSent;
  var left = Math.round((keepAliveIdleMs - quiet) / 1000);
  // Past the limit the host has closed the connection, or is about to: the
  // disconnect card takes over, and a countdown of 0 would only confuse.
  if (quiet < keepAliveIdleMs - keepAliveWarnMs || left <= 0) {
    keepAliveHide();
    return;
  }
  keepAliveShow(left);
}

function keepAliveClock(seconds) {
  var m = Math.floor(seconds / 60), s = seconds % 60;
  return m + ':' + (s < 10 ? '0' : '') + s;
}

function keepAliveShow(left) {
  var band = document.getElementById('keepalive-band');
  if (!band) {
    band = document.createElement('div');
    band.id = 'keepalive-band';
    // polite, and the countdown is not read out: a screen reader would say
    // every second of it
    band.setAttribute('role', 'status');
    band.setAttribute('aria-live', 'polite');
    var text = document.createElement('span');
    text.className = 'keepalive-text';
    text.textContent = 'This case will close soon to free the server for others.';
    var clock = document.createElement('span');
    clock.className = 'keepalive-clock';
    clock.setAttribute('aria-hidden', 'true');
    var button = document.createElement('button');
    button.type = 'button';
    button.className = 'btn btn-warning btn-sm';
    button.textContent = 'Keep it open';
    button.addEventListener('click', function() {
      // The value is not read for itself: sending it is the traffic that
      // restarts the host's idle clock (app_server()'s keepAlive observer).
      if (window.Shiny && Shiny.setInputValue)
        Shiny.setInputValue('keepAlive', Date.now(), {priority: 'event'});
      keepAliveTraffic();
    });
    band.appendChild(text);
    band.appendChild(clock);
    band.appendChild(button);
    document.body.appendChild(band);
    // This band and the deployment notice share one place on the page, and
    // only one is ever up: taking the slot here rather than leaving it to
    // the notice's own ten-second render kept both visible in between, the
    // notice being the wider of the two (CodeRabbit on PR 1268).
    deployHide();
  }
  band.querySelector('.keepalive-clock').textContent = keepAliveClock(left);
}

function keepAliveHide() {
  var band = document.getElementById('keepalive-band');
  if (band) band.parentNode.removeChild(band);
}

// Once the connection has gone there is nothing to keep open: without this
// the countdown reached its warning later and put the band up over the
// disconnect card.
function keepAliveStop() {
  if (keepAliveTimer !== null) {
    clearInterval(keepAliveTimer);
    keepAliveTimer = null;
  }
  keepAliveIdleMs = 0;
  keepAliveHide();
}

// ---------------------------------------------------------------------------
// THE NOTICE BEFORE A DEPLOYMENT (Steven L. Shafer, 2026-12-11, during the
// Posit Connect Cloud soak: "work through a mechanism ... for letting users
// know that a new deployment is coming.  Perhaps stanpumpR could check a file
// on GitHub.  If the file is present, the message could appear in the UI.")
// R/session-restore.R has the reasoning.  In short: deploying destroys every
// live session on either host, so a case being taught is cut off with no
// warning.  The case survives -- it is kept in this browser, and the card
// that follows offers it back -- but a minute's warning turns being cut off
// into a pause.
//
// The address is polled HERE rather than read from the installed program, so
// that a commit to master warns every live session without redeploying the
// program that would have to carry the warning.  Nothing is sent with the
// request: no credentials, no referrer, so nothing of the user or their case
// reaches the host serving it.
//
// What comes back is untrusted, like every value from the network: validated
// for shape, held to a length, and written as text and never as markup.
// ---------------------------------------------------------------------------

var deployNotice = null;      // the settings the server sent, or null for off
var deployPending = null;     // {at: ms, note: string} as last read, or null
var deployTimer = null;
var deployPollTimer = null;
var deployFetching = false;
// Re-rendered on this tick, so that the band reappears within seconds of the
// keep-alive band going rather than at the next poll five minutes later.
var DEPLOY_NOTICE_RENDER_MS = 10000;
var DEPLOY_DISMISS_KEY = 'stanpumpR.deployDismissed';

function deployNoticeStart(message) {
  if (!message || typeof message.url !== 'string') return;
  deployNotice = {
    url: message.url,
    poll: deployNumber(message.poll, 300000),
    tail: deployNumber(message.tail, 7200000),
    ahead: deployNumber(message.ahead, 2592000000),
    noteMax: deployNumber(message.noteMax, 200)
  };
  deployFetch();
  // Both handles are kept: an interval whose handle is thrown away cannot be
  // stopped, and the settings arrive once per session but the page may be
  // told twice.
  if (deployTimer === null) {
    deployPollTimer = setInterval(deployFetch, deployNotice.poll);
    deployTimer = setInterval(deployRender, DEPLOY_NOTICE_RENDER_MS);
  }
}

function deployNumber(x, fallback) {
  var n = typeof x === 'number' ? x : Number(x);
  return (isFinite(n) && n > 0) ? n : fallback;
}

// A failed fetch does nothing at all: no band, no message, no console noise.
// This is a courtesy, and a host that cannot be reached must not become a
// fault in the program.
function deployFetch() {
  if (!deployNotice || deployFetching || typeof fetch !== 'function') return;
  deployFetching = true;
  fetch(deployNotice.url, {
    cache: 'no-cache',           // revalidate: the CDN holds it for minutes
    credentials: 'omit',
    referrerPolicy: 'no-referrer',
    mode: 'cors'
  }).then(function(r) {
    if (!r.ok) throw new Error('refused');
    return r.text();
  }).then(function(text) {
    // A body far larger than the file can be is not the file.
    if (typeof text !== 'string' || text.length > 20000) throw new Error('long');
    deployPending = deployRead(JSON.parse(text));
    deployRender();
  })['catch'](function() {
    /* unreachable, refused, or not the file: nothing is claimed */
  }).then(function() { deployFetching = false; },
          function() { deployFetching = false; });
}

// What the file is allowed to say.  pendingDeploy absent or null is the
// ordinary state: no deployment announced.
function deployRead(value) {
  if (!deployNotice) return null;
  if (!value || typeof value !== 'object') return null;
  var p = value.pendingDeploy;
  if (!p || typeof p !== 'object' || Array.isArray(p)) return null;
  if (typeof p.at !== 'string' || p.at.length > 60) return null;
  var at = Date.parse(p.at);
  if (!isFinite(at)) return null;
  // Further ahead than anyone plans a deployment, or long enough past its
  // time that the deployment has been and gone: an entry left in the file by
  // mistake stops warning rather than nagging for ever.
  var away = at - Date.now();
  if (away > deployNotice.ahead || away < -deployNotice.tail) return null;
  var note = typeof p.note === 'string' ? p.note.slice(0, deployNotice.noteMax) : '';
  return {at: at, note: note};
}

// Dismissed for this tab and this deployment: a different time brings the
// band back, and so does a new tab.  sessionStorage, so that it survives the
// reload a user may make in between without following them to tomorrow.
//
// AND IN MEMORY AS WELL, because a browser may refuse storage to a framed
// site -- which is stanpumpR.io, and the condition this whole feature's
// neighbour was written around.  There the write was swallowed, the next
// render read nothing back, and the band the user had just dismissed
// returned ten seconds later (CodeRabbit on PR 1268).  The in-memory record
// lasts for this page only, so a reload in such a browser does show it
// again; that is as much as a browser refusing storage can be held to.
var deployDismissedAt = null;

function deployDismissed(at) {
  if (deployDismissedAt === String(at)) return true;
  try {
    return window.sessionStorage.getItem(DEPLOY_DISMISS_KEY) === String(at);
  } catch (err) { return false; }
}

function deployDismiss(at) {
  deployDismissedAt = String(at);
  try { window.sessionStorage.setItem(DEPLOY_DISMISS_KEY, String(at)); }
  catch (err) { /* refused: the record above keeps it away for this page */ }
  deployHide();
}

// How long away it is, in the words a person would use.  Deliberately vague:
// a deployment is started by hand, so "about" is the honest word, and a
// countdown to the second would promise a precision nobody has.
function deployWhen(away) {
  if (away <= 60000) return 'now';
  var minutes = Math.round(away / 60000);
  if (minutes < 10) return 'in a few minutes';
  if (minutes < 60) return 'in about ' + (Math.round(minutes / 5) * 5) + ' minutes';
  var hours = away / 3600000;
  if (hours < 1.5) return 'in about an hour';
  if (hours < 24) return 'in about ' + Math.round(hours) + ' hours';
  var days = Math.round(hours / 24);
  return days <= 1 ? 'tomorrow' : 'in about ' + days + ' days';
}

// What it says.  It names the button the user will actually meet -- "Reload
// this case", the card this program puts up when the connection closes -- and
// not the "reconnect" link of the host's own grey box, which belongs to
// shiny-server-client and appears only inside the stanpumpR.io frame.
//
// AND IT PROMISES RECOVERY ONLY WHERE THERE IS SOMETHING TO RECOVER.  The
// promise is read off caseDisconnectedUrl(), the same state the disconnect
// card itself chooses its button from, so the two can never disagree: a case
// too long for the address will NOT come back, and that card offers "Reload
// stanpumpR" rather than "Reload this case", so telling such a user their
// case was saved would be a false promise made in advance (Devin's review of
// PR 1268).  Rendered every ten seconds, so the sentence follows the case: a
// user who enters a drug is promised recovery once the server has saved it.
function deployText(away) {
  var coming = away <= 60000
    ? 'A new version of stanpumpR is being installed.'
    : 'A new version of stanpumpR will be installed ' + deployWhen(away) +
      ', which closes open sessions.';
  if (caseDisconnectedUrl()) {
    return coming + ' Your case is saved: when it happens, press ' +
           '"Reload this case" and your work comes back.';
  }
  if (caseServerSaid === 'tooLong') {
    // NO recovery is offered, because there is none.  An overlong bookmark
    // cannot be reopened at all -- the server answers it with 414, which is
    // why bookmarkForAddressBar() strips the query -- and url() carries that
    // stripped address, so the Export panel's email carries a link that
    // restores nothing either.  The first draft of this sentence sent the
    // user to that email, which was a second false promise in place of the
    // one it replaced (CodeRabbit on PR 1268).  What is left is what the
    // bookmark warning itself says: a smaller case can be saved.
    return coming + ' This case has too many settings for stanpumpR to save it, so it ' +
           'will not come back: simulating fewer drugs would let it be saved.';
  }
  // Nothing entered yet, or the server has not spoken: the announcement
  // alone, with no claim either way.
  return coming;
}

function deployRender() {
  if (!deployNotice) return;
  var p = deployPending;
  if (!p) return deployHide();
  // Past its tail since the last fetch: gone, without waiting for a poll.
  var away = p.at - Date.now();
  if (away < -deployNotice.tail) { deployPending = null; return deployHide(); }
  if (deployDismissed(p.at)) return deployHide();
  // One slot, and the urgent band wins it: "this case will close in 1:30" has
  // a deadline the user must answer, where this has only news.  The card for
  // a connection that has already closed ends the matter altogether.
  if (document.getElementById('keepalive-band') ||
      document.getElementById('session-closed')) return deployHide();
  deployShow(deployText(away));
}

function deployShow(text) {
  var band = document.getElementById('deploy-band');
  if (!band) {
    band = document.createElement('div');
    band.id = 'deploy-band';
    band.setAttribute('role', 'status');
    band.setAttribute('aria-live', 'polite');
    var span = document.createElement('span');
    span.className = 'deploy-text';
    band.appendChild(span);
    var close = document.createElement('button');
    close.type = 'button';
    close.className = 'btn btn-sm deploy-close';
    close.textContent = 'Dismiss';
    close.setAttribute('aria-label', 'Dismiss the notice about a coming update');
    close.addEventListener('click', function() {
      // Read at the click, not captured when the band was built: the band is
      // reused, so a captured time would dismiss the deployment this notice
      // used to be about.
      if (deployPending) deployDismiss(deployPending.at);
      else deployHide();
    });
    band.appendChild(close);
    document.body.appendChild(band);
  }
  var note = deployPending && deployPending.note ? ' ' + deployPending.note : '';
  // textContent, never innerHTML: the sentence carries text read from the
  // network, and the note is written by whoever edits the file.
  band.querySelector('.deploy-text').textContent = text + note;
}

function deployHide() {
  var band = document.getElementById('deploy-band');
  if (band) band.parentNode.removeChild(band);
}

// Registered as this script loads, not on 'shiny:connected': the keep-alive
// settings are sent as the session starts, and a custom message that arrives
// before its handler exists is dropped with a warning in the console.
if (window.Shiny && Shiny.addCustomMessageHandler) {
  Shiny.addCustomMessageHandler('stanpumpR-keepalive', keepAliveStart);
  Shiny.addCustomMessageHandler('stanpumpR-deploy-notice', deployNoticeStart);
  Shiny.addCustomMessageHandler('stanpumpR-restored', function(message) {
    caseOfferAnswered(message && message.case === true ? 'case' : 'empty');
  });
  Shiny.addCustomMessageHandler('stanpumpR-save-case', function(message) {
    if (!message || typeof message !== 'object') return;
    // Too long for the address: the kept case would be a stale copy, and
    // restoring one as though it were current would quietly lose every dose
    // added since.  A tombstone keeps it from being offered.
    if (message.tooLong === true) {
      caseServerSaid = 'tooLong';
      caseOfferAnswered('case');   // too long to save is still a case
      var stone = {at: Date.now(), url: null};
      caseWrite(stone);
      // kept as this page's own, so that emptying the table afterwards
      // clears it: it stayed in the shared store for twelve hours and told
      // the next empty tab that ITS case had too many settings (Gemini's
      // finding 5)
      caseMine = stone;
      return;
    }
    // No drug in the table.  Which of two things that is depends on whether
    // this page ever had a case: a session cut off and reloaded starts
    // empty, and clearing then would destroy the case about to be offered;
    // but a table the user emptied by hand (Delete All Doses) is the case
    // being thrown away, and offering it back after a reload would undo
    // that and lose everything done since (Devin on PR 1234).
    if (typeof message.url !== 'string' || !caseOwnUrl(message.url)) {
      caseServerSaid = 'empty';
      // what the user cleared by hand, which is not the same as a page that
      // never had a case (Devin's review of PR 1252)
      if (caseMine) { caseDrop(caseMine); caseMine = null; caseEmptied = true; }
      return;
    }
    caseServerSaid = 'case';
    caseEmptied = false;
    caseOfferAnswered('case');
    caseMine = {
      at: Date.now(),
      url: message.url,
      label: caseLabel(message.label),
      drugs: Number(message.drugs) || 0
    };
    caseWrite(caseMine);
  });
}
