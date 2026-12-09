# The case kept in the browser, and the warning before the host hangs up
# (R/session-restore.R, the end of inst/www/app.js).  Steven L. Shafer,
# 2026-12-08, after Thomas Henthorn reported sessions cut off while teaching
# in an operating room, and a reload bringing the case back only about half
# the time.

doseRows <- function(drugs) {
  data.frame(Drug = drugs, Time = rep("0", length(drugs)),
             Dose = rep("1", length(drugs)), Units = rep("mg", length(drugs)),
             stringsAsFactors = FALSE)
}

URL <- "https://host/app/?_inputs_&DT=%7B%7D"

test_that("a case with drugs in it is kept, with a label", {
  kept <- savedCase(URL, NULL, doseRows(c("propofol", "fentanyl")))
  expect_equal(kept$url, URL)
  expect_false(kept$tooLong)
  expect_equal(kept$drugs, 2)
  expect_equal(kept$label, "propofol, fentanyl")
})

test_that("a case too long for the address leaves a tombstone, never a stale copy", {
  # Restoring a stale copy as though it were current would quietly lose every
  # dose added since it was saved.
  kept <- savedCase(URL, "This session has too many settings", doseRows("propofol"))
  expect_null(kept$url)
  expect_true(kept$tooLong)
})

test_that("an empty dose table keeps nothing and clears nothing", {
  # A session cut off and reloaded starts empty: clearing here would destroy
  # the case the user is about to be offered.
  for (DT in list(doseRows(character(0)), doseRows(c("", " ")), NULL)) {
    kept <- savedCase(URL, NULL, DT)
    expect_null(kept$url)
    expect_false(kept$tooLong)
  }
})

test_that("the label names the first few drugs and counts the rest", {
  expect_equal(savedCaseLabel(character(0)), "")
  expect_equal(savedCaseLabel("propofol"), "propofol")
  expect_equal(savedCaseLabel(c("a", "b", "c")), "a, b, c")
  expect_equal(savedCaseLabel(c("a", "b", "c", "d", "e")), "a, b, c and 2 more")
  expect_equal(SAVED_CASE_LABEL_DRUGS, 3L)
})

test_that("the idle limit comes from config.yml, with shinyapps.io's default", {
  expect_equal(keepAliveSettings(NULL), list(idle = 900, warn = 120))
  expect_equal(keepAliveSettings(list()), list(idle = 900, warn = 120))
  expect_equal(SESSION_IDLE_SECONDS_DEFAULT, 900L)
  # Posit Connect's hour
  expect_equal(keepAliveSettings(list(session_idle_seconds = 3600)),
               list(idle = 3600, warn = 120))
  expect_equal(keepAliveSettings(list(session_idle_seconds = 900, session_warn_seconds = 300)),
               list(idle = 900, warn = 300))
})

test_that("the warning is a warning at the end, not a band up for most of it", {
  # Held to half the limit, so the time to answer is never longer than the
  # quiet stretch before the band appears: at 900 s and 120 s it appears
  # after 780 s and leaves 120 s to answer
  expect_equal(keepAliveSettings(list(session_idle_seconds = 180))$warn, 90)
  expect_equal(keepAliveSettings(list(session_idle_seconds = 180, session_warn_seconds = 170))$warn, 90)
  # and never shorter than SESSION_WARN_SECONDS_MIN while it is given at all
  expect_equal(keepAliveSettings(list(session_idle_seconds = 900, session_warn_seconds = 1))$warn,
               SESSION_WARN_SECONDS_MIN)
})

test_that("a host that does not close idle connections gets no band", {
  # 0 (Posit Connect with its connection timeout set to never), and anything
  # too short to warn before
  expect_equal(keepAliveSettings(list(session_idle_seconds = 0)), list(idle = 0, warn = 0))
  expect_equal(keepAliveSettings(list(session_idle_seconds = 30)), list(idle = 0, warn = 0))
  # and an unreadable setting falls back to the default rather than to none
  for (bad in list("soon", NA, c(1, 2), list())) {
    expect_equal(keepAliveSettings(list(session_idle_seconds = bad))$idle, 900)
  }
})

test_that("keeping the case open is not a setting the link carries", {
  expect_true("keepAlive" %in% bookmarksToExclude)
})

# --- The page's own half, in Node -------------------------------------------

# inst/www/app.js runs in a small stub of the browser: every top-level
# statement in it is a $(...) registration, a window/document listener or a
# forEach, so the stub needs nothing more, and the logic under test is in
# functions.  `seed` runs before app.js (the address the page was opened at,
# and what storage holds); `steps` runs after it and returns a value, which
# comes back as JSON.
appJS <- function(steps, seed = "") {
  app <- normalizePath(system.file("www", "app.js", package = "stanpumpR"), winslash = "/")
  script <- tempfile(fileext = ".js")
  on.exit(unlink(script))
  writeLines(c(
    "const fs = require('fs'), vm = require('vm');",
    "globalThis.window = globalThis;",
    "const winHandlers = {};",
    "globalThis.addEventListener = function (t, f) { (winHandlers[t] = winHandlers[t] || []).push(f); };",
    "globalThis.fireWindow = function (t, e) { (winHandlers[t] || []).forEach(function (f) { f(e || {}); }); };",
    "let NOW = 1000000000000;",
    "globalThis.setNow = function (t) { NOW = t; };",
    "globalThis.Date.now = function () { return NOW; };",
    "function Store() { this.map = new Map(); }",
    "Store.prototype.getItem = function (k) { return this.map.has(k) ? this.map.get(k) : null; };",
    "Store.prototype.setItem = function (k, v) { this.map.set(k, String(v)); };",
    "Store.prototype.removeItem = function (k) { this.map.delete(k); };",
    "globalThis.sessionStorage = new Store();",
    "globalThis.localStorage = new Store();",
    "globalThis.location = {origin: 'https://host', pathname: '/app/', search: '',",
    "  href: 'https://host/app/', replace: function (u) { this.went = u; }, reload: function () { this.went = 'reload'; }};",
    "function El(tag) { this.tagName = String(tag).toUpperCase(); this.children = []; this.attrs = {};",
    "  this.listeners = {}; this.textContent = ''; this.className = ''; this.id = ''; this.type = '';",
    "  this.parentNode = null; this.classList = {add: function () {}, remove: function () {}}; }",
    "El.prototype.setAttribute = function (k, v) { this.attrs[k] = v; };",
    "El.prototype.appendChild = function (c) { c.parentNode = this; this.children.push(c); return c; };",
    "El.prototype.removeChild = function (c) { this.children = this.children.filter(function (x) { return x !== c; });",
    "  c.parentNode = null; return c; };",
    "El.prototype.addEventListener = function (t, f) { (this.listeners[t] = this.listeners[t] || []).push(f); };",
    "El.prototype.focus = function () {};",
    "El.prototype.click = function () { (this.listeners.click || []).forEach(function (f) { f({}); }); };",
    "El.prototype.walk = function (f) { let hit = f(this) ? this : null;",
    "  for (const c of this.children) hit = hit || c.walk(f); return hit; };",
    "El.prototype.querySelector = function (sel) { const cls = sel.replace(/^\\./, '');",
    "  return this.walk(function (e) { return e.className === cls; }); };",
    "El.prototype.text = function () { return this.children.map(function (c) { return c.text(); }).join('') + this.textContent; };",
    # what the page tells an element from a text node by
    "globalThis.HTMLElement = El;",
    "globalThis.document = {body: new El('body'), createElement: function (t) { return new El(t); },",
    "  addEventListener: function () {}, documentElement: new El('html'), activeElement: null, cookie: '',",
    "  getElementById: function (id) { return document.body.walk(function (e) { return e.id === id; }); },",
    "  querySelector: function () { return null; },",
    "  querySelectorAll: function (sel) { return sel === '.modal.show' ? [globalThis.modal] : []; }};",
    "globalThis.refocused = false;",
    "globalThis.modal = new El('div');",
    "globalThis.modal.contains = function () { return refocused; };",
    "globalThis.modal.focus = function () { refocused = true; };",
    "const handlers = {}, ready = [];",
    "globalThis.$ = function (x) { if (typeof x === 'function') { ready.push(x); return; }",
    "  return {focus: function () {}, is: function () { return false; }, trigger: function () {},",
    "   on: function (ev, a, b) { const f = typeof a === 'function' ? a : b;",
    "    String(ev).split(/\\s+/).forEach(function (e) { (handlers[e] = handlers[e] || []).push(f); }); return this; }}; };",
    "globalThis.fire = function (ev, e) { (handlers[ev] || []).forEach(function (f) { f(e || {}); }); };",
    "globalThis.domReady = function () { ready.forEach(function (f) { f(); }); };",
    "globalThis.sent = [];",
    "globalThis.messages = {};",
    "globalThis.Shiny = {setInputValue: function (n, v) { sent.push([n, v]); },",
    "  addCustomMessageHandler: function (n, f) { messages[n] = f; }};",
    "globalThis.MutationObserver = undefined;",
    # the seed runs before app.js, so it names the key itself; a test holds
    # the two in step
    "globalThis.KEY = 'stanpumpR.case';",
    seed,
    sprintf("vm.runInThisContext(fs.readFileSync(%s, 'utf8'));",
            jsonlite::toJSON(app, auto_unbox = TRUE)),
    # the handlers are registered as the script loads, not on connection
    # (a message sent as the session starts would otherwise be dropped);
    # connecting as well proves it registers once, not twice
    "fire('shiny:connected');",
    "const value = (function () {", steps, "})();",
    "process.stdout.write(JSON.stringify(value === undefined ? null : value));",
    # keepAliveStart leaves an interval running, which would hold node open
    "try { clearInterval(keepAliveTimer); } catch (err) {}"
  ), script)
  out <- suppressWarnings(system2(Sys.which("node"), shQuote(script),
                                  stdout = TRUE, stderr = TRUE, timeout = 60))
  status <- attr(out, "status")
  if (!is.null(status) && status != 0)
    stop("the JavaScript failed: ", paste(out, collapse = "\n"))
  jsonlite::fromJSON(paste(out, collapse = ""), simplifyVector = TRUE)
}

skipWithoutNode <- function() {
  skip_on_cran()
  skip_if(!nzchar(Sys.which("node")), "node is not installed")
}

# What the server sends after a bookmark, as savedCase() builds it
saveCase <- function(url = "https://host/app/?DT=1", label = "propofol", drugs = 1) {
  sprintf("messages['stanpumpR-save-case']({url: %s, tooLong: false, label: %s, drugs: %d});",
          jsonlite::toJSON(url, auto_unbox = TRUE), jsonlite::toJSON(label, auto_unbox = TRUE), drugs)
}

test_that("a kept address is used only to reach this page's own address", {
  skipWithoutNode()
  ok <- appJS("return ['https://host/app/?DT=1', 'https://host/app/?x'].map(caseOwnUrl);")
  expect_true(all(ok))
  # This page's bare address is NOT one: a bookmark always carries a query,
  # and restoring the bare address reloaded the same cold page, which offered
  # the same case again, for ever (Gemini's finding 10).
  bad <- appJS(paste(
    "return ['https://host/app/', 'https://elsewhere/app/?DT=1', 'https://host.evil/app/?DT=1', 'http://host/app/?DT=1',",
    "  'javascript:alert(1)', '//host/app/?DT=1', '/app/?DT=1', 'https://host/other/?DT=1',",
    "  '', 'https://host/app/?' + 'x'.repeat(9000), 7, null, {}].map(caseOwnUrl);"))
  expect_false(any(bad))
})

test_that("the case is kept in both storages, and read back", {
  skipWithoutNode()
  # the key the saved cases of earlier sessions are under: changing it
  # orphans them, so the test seeds name it themselves
  expect_equal(appJS("return CASE_KEY;"), "stanpumpR.case")
  kept <- appJS(paste0(
    saveCase("https://host/app/?DT=1", "propofol, fentanyl", 2),
    "return {session: JSON.parse(sessionStorage.getItem(CASE_KEY)),",
    "        local: JSON.parse(localStorage.getItem(CASE_KEY)),",
    "        back: caseKept()};"))
  expect_equal(kept$session$url, "https://host/app/?DT=1")
  expect_equal(kept$local$url, "https://host/app/?DT=1")
  expect_equal(kept$back$label, "propofol, fentanyl")
  expect_equal(kept$back$drugs, 2)
})

test_that("a case the server could not save leaves a tombstone, and no offer", {
  skipWithoutNode()
  out <- appJS(paste0(
    saveCase(),
    "messages['stanpumpR-save-case']({tooLong: true});",
    "const kept = caseKept();",
    "caseOffer = kept;",
    "caseOfferShow();",
    "return {url: kept.url === undefined ? null : kept.url, offered: !!document.getElementById('session-restore')};"))
  expect_null(out$url)
  expect_false(out$offered)
})

test_that("a table with no drug leaves a case this page did not write alone", {
  skipWithoutNode()
  # The reload that follows a disconnection starts empty: this is the moment
  # the case must not be thrown away
  out <- appJS(paste0(
    "sessionStorage.setItem(KEY, JSON.stringify({at: Date.now() - 60000, url: 'https://host/app/?DT=1'}));",
    "messages['stanpumpR-save-case']({tooLong: false});",
    "messages['stanpumpR-save-case']({url: null, tooLong: false});",
    "return caseKept().url;"))
  expect_equal(out, "https://host/app/?DT=1")
})

test_that("a kept case is offered only when the page opened without one, and is recent", {
  skipWithoutNode()
  keep <- function(at, url = "https://host/app/?DT=1")
    sprintf("sessionStorage.setItem(KEY, JSON.stringify({at: %s, url: %s, label: 'propofol'}));",
            format(at, scientific = FALSE), jsonlite::toJSON(url, auto_unbox = TRUE))
  offered <- function(seed) appJS("domReady(); return !!document.getElementById('session-restore');", seed = seed)
  now <- 1000000000000
  expect_true(offered(keep(now - 60000)))
  # the page already has a case in its address: it is restoring one
  expect_false(offered(paste0(keep(now - 60000), "location.search = '?_inputs_&DT=%7B%7D';")))
  # and a deep link was opened for what it names (R/deep-links.R), so the
  # offer must not appear over a teaching scenario or a help page
  expect_false(offered(paste0(keep(now - 60000), "location.search = '?scenario=warfarin-bayesian-inr';")))
  expect_false(offered(paste0(keep(now - 60000), "location.search = '?help=models/bayesian';")))
  # ?debug= alone is not a deep link
  expect_true(offered(paste0(keep(now - 60000), "location.search = '?debug=1';")))
  # older than CASE_MAX_AGE_MS (12 h)
  expect_false(offered(keep(now - 13 * 3600 * 1000)))
  expect_true(offered(keep(now - 11 * 3600 * 1000)))
  # another origin's address, and junk, are not offered
  expect_false(offered(keep(now - 60000, "https://elsewhere/app/?DT=1")))
  expect_false(offered("sessionStorage.setItem(KEY, 'not json');"))
  expect_false(offered(""))
})

test_that("the offer restores by navigating to the kept bookmark", {
  skipWithoutNode()
  out <- appJS(paste(
    "domReady();",
    "const card = document.getElementById('session-restore');",
    "const text = card.querySelector('session-card').text();",
    "card.walk(function (e) { if (e.textContent === 'Restore this case') e.click(); return false; });",
    "return {went: location.went, text: text, leaving: caseLeaving};"),
    seed = paste0("sessionStorage.setItem(KEY, JSON.stringify({at: Date.now() - 60000,",
                  " url: 'https://host/app/?DT=1', label: 'propofol, fentanyl'}));"))
  expect_equal(out$went, "https://host/app/?DT=1")
  expect_match(out$text, "propofol, fentanyl", fixed = TRUE)
  expect_true(out$leaving)
})

test_that("Start fresh forgets the case; Escape leaves it kept", {
  skipWithoutNode()
  seed <- paste0("sessionStorage.setItem(KEY, JSON.stringify({at: Date.now() - 60000,",
                 " url: 'https://host/app/?DT=1', label: 'propofol'}));")
  fresh <- appJS(paste(
    "domReady();",
    "document.getElementById('session-restore').walk(function (e) {",
    "  if (e.textContent === 'Start fresh') e.click(); return false; });",
    "return {up: !!document.getElementById('session-restore'), kept: caseKept()};"), seed = seed)
  expect_false(fresh$up)
  expect_null(fresh$kept)
  escape <- appJS(paste(
    "domReady(); fire('keydown', {key: 'Escape'});",
    "return {up: !!document.getElementById('session-restore'), kept: caseKept().url};"), seed = seed)
  expect_false(escape$up)
  expect_equal(escape$kept, "https://host/app/?DT=1")
})

test_that("a closed session says so and offers to reload the case itself", {
  skipWithoutNode()
  out <- appJS(paste0(
    saveCase("https://host/app/?DT=1"),
    "fire('shiny:disconnected');",
    "const card = document.getElementById('session-closed');",
    "card.walk(function (e) { if (e.textContent === 'Reload this case') e.click(); return false; });",
    "return {went: location.went, text: card.querySelector('session-card').text()};"))
  expect_equal(out$went, "https://host/app/?DT=1")
  expect_match(out$text, "Your case is safe", fixed = TRUE)
})

test_that("the page's own address is preferred to storage when it has the case", {
  skipWithoutNode()
  out <- appJS(paste0(
    saveCase("https://host/app/?DT=1"),
    "location.search = '?_inputs_&DT=%7B%7D'; location.href = 'https://host/app/?_inputs_&DT=%7B%7D';",
    "fire('shiny:disconnected');",
    "document.getElementById('session-closed').walk(function (e) {",
    "  if (e.textContent === 'Reload this case') e.click(); return false; });",
    "return location.went;"))
  expect_equal(out, "https://host/app/?_inputs_&DT=%7B%7D")
})

test_that("a page the browser put aside and showed again still answers", {
  skipWithoutNode()
  # A tablet switched away from and back to is the case this is for: the page
  # was marked as leaving on the way out
  out <- appJS(paste0(
    saveCase("https://host/app/?DT=1"),
    "fireWindow('pagehide'); fireWindow('pageshow');",
    "fire('shiny:disconnected');",
    "return !!document.getElementById('session-closed');"))
  expect_true(out)
})

test_that("a table emptied by hand throws the case away; one empty at startup does not", {
  skipWithoutNode()
  # Delete All Doses commits a table with no drug (deleteDrugDoses()).  The
  # case must not be offered back after a reload, which would undo the
  # deletion and lose everything done since (Devin on PR 1234)
  emptied <- appJS(paste0(
    saveCase("https://host/app/?DT=1"),
    "messages['stanpumpR-save-case']({tooLong: false});",
    "return caseKept();"))
  expect_null(emptied)
  # but a page that has saved nothing of its own is a session just started,
  # and the case it is about to be offered stays
  kept <- appJS(paste0(
    "sessionStorage.setItem(KEY, JSON.stringify({at: Date.now() - 60000, url: 'https://host/app/?DT=1'}));",
    "messages['stanpumpR-save-case']({tooLong: false});",
    "return caseKept().url;"))
  expect_equal(kept, "https://host/app/?DT=1")
})

test_that("answering for one case does not throw away another tab's", {
  skipWithoutNode()
  # The shared entry can belong to a second case whose tab has been closed
  # (Devin on PR 1234)
  out <- appJS(paste(
    "localStorage.setItem(KEY, JSON.stringify({at: Date.now() - 30000, url: 'https://host/app/?DT=2', label: 'B'}));",
    "domReady();",
    "document.getElementById('session-restore').walk(function (e) {",
    "  if (e.textContent === 'Start fresh') e.click(); return false; });",
    "return {session: sessionStorage.getItem(KEY), shared: JSON.parse(localStorage.getItem(KEY)).url};"),
    seed = paste0("sessionStorage.setItem(KEY, JSON.stringify({at: Date.now() - 60000,",
                  " url: 'https://host/app/?DT=1', label: 'A'}));"))
  expect_null(out$session)
  expect_equal(out$shared, "https://host/app/?DT=2")
  # and when the shared entry IS the one offered, it goes
  gone <- appJS(paste(
    "domReady();",
    "document.getElementById('session-restore').walk(function (e) {",
    "  if (e.textContent === 'Start fresh') e.click(); return false; });",
    "return [sessionStorage.getItem(KEY) === null, localStorage.getItem(KEY) === null];"),
    seed = paste0("const one = JSON.stringify({at: Date.now() - 60000, url: 'https://host/app/?DT=1'});",
                  "sessionStorage.setItem(KEY, one); localStorage.setItem(KEY, one);"))
  expect_true(all(gone))
})

test_that("the page behind a card is inert, so the keyboard reaches its buttons", {
  skipWithoutNode()
  # The startup drug menu is a Bootstrap modal, which keeps the focus inside
  # itself: Tab never reached Restore this case (Devin on PR 1234)
  out <- appJS(paste(
    "const page = document.createElement('div'); document.body.appendChild(page);",
    "domReady();",
    "const held = page.inert === true;",
    "document.getElementById('session-restore').walk(function (e) {",
    "  if (e.textContent === 'Start fresh') e.click(); return false; });",
    "return {held: held, released: page.inert !== true, refocused: refocused};"),
    seed = paste0("sessionStorage.setItem(KEY, JSON.stringify({at: Date.now() - 60000,",
                  " url: 'https://host/app/?DT=1'}));"))
  expect_true(out$held)
  expect_true(out$released)
  expect_true(out$refocused)
  # the disconnect card holds the page too, and keeps it held
  closed <- appJS(paste0(
    "const page = document.createElement('div'); document.body.appendChild(page);",
    saveCase("https://host/app/?DT=1"),
    "fire('shiny:disconnected');",
    "return page.inert === true;"))
  expect_true(closed)
})

test_that("dismissing the offer over a disconnect card does not release the page", {
  skipWithoutNode()
  # The two share one hold and the card outlives the offer: releasing then
  # would make a session that has ended reachable again and send the focus
  # back into it (CodeRabbit on PR 1234)
  out <- appJS(paste0(
    "const page = document.createElement('div'); document.body.appendChild(page);",
    saveCase("https://host/app/?DT=1"),
    "domReady();",
    "fire('shiny:disconnected');",
    "fire('keydown', {key: 'Escape'});",
    "return {offer: !!document.getElementById('session-restore'),",
    "        card: !!document.getElementById('session-closed'),",
    "        held: page.inert === true, refocused: refocused};"),
    seed = paste0("sessionStorage.setItem(KEY, JSON.stringify({at: Date.now() - 60000,",
                  " url: 'https://host/app/?DT=1'}));"))
  expect_false(out$offer)
  expect_true(out$card)
  expect_true(out$held)
  # and the focus did not go back to the dialog behind
  expect_false(out$refocused)
})

test_that("a case that was too long to save is said to be, not promised back", {
  skipWithoutNode()
  out <- appJS(paste0(
    "messages['stanpumpR-save-case']({tooLong: true});",
    "fire('shiny:disconnected');",
    "return document.getElementById('session-closed').querySelector('session-card').text();"))
  expect_match(out, "too many settings", fixed = TRUE)
  expect_false(grepl("Your case is safe", out, fixed = TRUE))
})

test_that("the countdown does not come back over the disconnect card", {
  skipWithoutNode()
  # A session that died at once still has its idle clock running: without
  # stopping it the band appeared minutes later, over the card
  out <- appJS(paste0(
    "keepAliveStart({idle: 900, warn: 120});",
    "fire('shiny:disconnected');",
    "setNow(Date.now() + 800000); keepAliveTick();",
    "return {band: !!document.getElementById('keepalive-band'),",
    "        card: !!document.getElementById('session-closed'), timer: keepAliveTimer};"))
  expect_false(out$band)
  expect_true(out$card)
  expect_null(out$timer)
})

test_that("a page on its way out shows no disconnect card", {
  skipWithoutNode()
  # The socket closes as the page leaves, including on a restore
  expect_false(appJS(paste(
    "caseLeaving = true; fire('shiny:disconnected');",
    "return !!document.getElementById('session-closed');")))
})

test_that("the band appears before the limit, counts down, and is answered", {
  skipWithoutNode()
  band <- function(after, steps = "") appJS(paste0(
    "keepAliveStart({idle: 900, warn: 120});",
    sprintf("setNow(Date.now() + %d);", after * 1000),
    "keepAliveTick();", steps,
    "const b = document.getElementById('keepalive-band');",
    "return {up: !!b, clock: b ? b.querySelector('keepalive-clock').textContent : null, sent: sent};"))
  expect_false(band(600)$up)
  expect_false(band(779)$up)
  shown <- band(781)
  expect_true(shown$up)
  expect_equal(shown$clock, "1:59")
  # past the limit the host has closed it: the disconnect card takes over
  expect_false(band(901)$up)
  # the button sends a value, which is the traffic that restarts the clock
  answered <- band(800, "document.getElementById('keepalive-band').walk(function (e) {
    if (e.textContent === 'Keep it open') e.click(); return false; });")
  expect_false(answered$up)
  expect_equal(answered$sent[[1]][[1]], "keepAlive")
})

test_that("anything the page sends restarts the clock, and a host with no limit shows nothing", {
  skipWithoutNode()
  expect_false(appJS(paste0(
    "keepAliveStart({idle: 900, warn: 120});",
    "setNow(Date.now() + 800000); keepAliveTick();",
    "fire('shiny:inputchanged'); keepAliveTick();",
    "return !!document.getElementById('keepalive-band');")))
  for (settings in c("{idle: 0, warn: 0}", "{idle: 900, warn: 900}", "{}", "null")) {
    expect_false(appJS(paste0(
      "keepAliveStart(", settings, ");",
      "setNow(Date.now() + 800000); keepAliveTick();",
      "return !!document.getElementById('keepalive-band');")))
  }
})

# ---------------------------------------------------------------------------
# Codex's audit of the session recovery, 2026-12-09 (the audit
# docs/audits/session-restore-audit-prompt.md asked for).  Five of its six
# findings reproduced as stated and are fixed here; the sixth is recorded in
# inst/www/grid-funs.js as a difference with no consequence.
# ---------------------------------------------------------------------------

# A MutationObserver that fires on every append to the element watched, as the
# browser's does when the server opens the startup drug menu.  The harness
# leaves MutationObserver undefined, so a test that needs one asks for it.
OBSERVER <- paste(
  "globalThis.MutationObserver = function (cb) { this.cb = cb; };",
  "globalThis.MutationObserver.prototype.observe = function (target) {",
  "  const self = this, orig = target.appendChild.bind(target);",
  "  target.appendChild = function (c) { const r = orig(c);",
  "    if (!self.off) self.cb([{addedNodes: [c]}]); return r; }; };",
  "globalThis.MutationObserver.prototype.disconnect = function () { this.off = true; };")

keptCase <- function(store = "sessionStorage", url = "https://host/app/?DT=1",
                     label = "propofol", ageMs = 60000) {
  sprintf("%s.setItem(KEY, JSON.stringify({at: Date.now() - %d, url: %s, label: %s}));",
          store, ageMs, jsonlite::toJSON(url, auto_unbox = TRUE),
          jsonlite::toJSON(label, auto_unbox = TRUE))
}

test_that("a card holds what arrives after it, which is when the startup menu opens", {
  skipWithoutNode()
  # The server opens the startup drug menu as the session starts, so it
  # arrives AFTER a page opened cold has put the offer up.  The hold was a
  # one-time pass over the page's children and did not cover it, so the
  # modal's focus trap kept Tab inside itself and never reached "Restore this
  # case" -- the very defect the hold was written for (Codex, finding 2).
  out <- appJS(paste(
    "domReady();",
    "const late = document.createElement('div'); late.id = 'shiny-modal-wrapper';",
    "document.body.appendChild(late);",
    "const held = late.inert === true;",
    "document.getElementById('session-restore').walk(function (e) {",
    "  if (e.textContent === 'Start fresh') e.click(); return false; });",
    "const after = document.createElement('div'); document.body.appendChild(after);",
    "return {held: held, released: late.inert !== true, freeAfter: after.inert !== true};"),
    seed = paste0(OBSERVER, keptCase()))
  expect_true(out$held)
  # and the page is wholly usable again once the card goes: nothing stays
  # inert, and what arrives later is not held either
  expect_true(out$released)
  expect_true(out$freeAfter)
  # the disconnect card holds a later arrival too
  closed <- appJS(paste0(
    saveCase("https://host/app/?DT=1"),
    "fire('shiny:disconnected');",
    "const late = document.createElement('div'); document.body.appendChild(late);",
    "return late.inert === true;"), seed = OBSERVER)
  expect_true(closed)
})

test_that("a tombstone does not throw away another tab's case", {
  skipWithoutNode()
  # A case too long for the address leaves a tombstone so that a stale copy is
  # not offered -- but the risk it answers is this page's own, and writing it
  # over a live case another tab left destroyed a case that could still be
  # restored (Codex, finding 1)
  out <- appJS(paste(
    "messages['stanpumpR-save-case']({tooLong: true});",
    "return {shared: JSON.parse(localStorage.getItem(KEY)).url,",
    "        own: JSON.parse(sessionStorage.getItem(KEY)).url};"),
    seed = keptCase("localStorage", "https://host/app/?DT=other", "ketamine"))
  expect_equal(out$shared, "https://host/app/?DT=other")
  expect_null(out$own)
  # this page's OWN case is still tombstoned in both, so the disconnect card
  # knows to say the case was too long rather than promise it back
  mine <- appJS(paste0(
    saveCase("https://host/app/?DT=1"),
    "messages['stanpumpR-save-case']({tooLong: true});",
    "return [JSON.parse(sessionStorage.getItem(KEY)).url === null,",
    "        JSON.parse(localStorage.getItem(KEY)).url === null];"))
  expect_true(all(mine))
})

test_that("a case past the twelve hours is forgotten, not merely passed over", {
  skipWithoutNode()
  # A case carries the patient's covariates and the help page says a kept case
  # is forgotten after twelve hours, so the storage must not go on holding one
  # (Codex, finding 3)
  out <- appJS(paste(
    "domReady();",
    "return {offered: !!document.getElementById('session-restore'),",
    "        own: sessionStorage.getItem(KEY), shared: localStorage.getItem(KEY)};"),
    seed = paste0(keptCase("sessionStorage", ageMs = 13 * 3600 * 1000),
                  keptCase("localStorage", ageMs = 13 * 3600 * 1000)))
  expect_false(out$offered)
  expect_null(out$own)
  expect_null(out$shared)
  # junk under the key goes the same way
  junk <- appJS(paste("return [caseKept() === null,",
                      "        localStorage.getItem(KEY) === null];"),
                seed = "localStorage.setItem(KEY, 'not json');")
  expect_true(all(junk))
  # a clock that moved backwards leaves a case in the future: that one is
  # KEPT, the clock being as likely to move back again as the case is stale
  slack <- appJS("return caseKept() !== null;",
                 seed = keptCase("localStorage", ageMs = -30000))
  expect_true(slack)                 # half a minute ahead is within the slack
  future <- appJS(paste("return [caseKept() === null,",
                        "        localStorage.getItem(KEY) !== null];"),
                  seed = keptCase("localStorage", ageMs = -120000))
  expect_true(all(future))
})

test_that("a deep link is read as the server reads it, encoded or not", {
  skipWithoutNode()
  # Shiny's parseQueryString decodes the parameter names, so ?%73cenario= is a
  # deep link and ?%44T= a bookmark; the page tested the text of the address
  # and put the offer up over a scenario the user had asked for (Codex,
  # finding 4)
  offered <- function(search) {
    appJS("domReady(); return !!document.getElementById('session-restore');",
          seed = paste0(keptCase(), sprintf("location.search = %s;",
                                            jsonlite::toJSON(search, auto_unbox = TRUE))))
  }
  expect_false(offered("?%73cenario=propofol-tci"))
  expect_false(offered("?%68elp=models/bayesian"))
  expect_false(offered("?%44T=%7B%7D"))
  # and what was already right stays right
  expect_false(offered("?scenario=propofol-tci"))
  expect_false(offered("?help=export"))
  expect_false(offered("?debug=1&DT=%7B%7D"))
  expect_true(offered(""))
  expect_true(offered("?debug=1"))
})

test_that("a stored label is untrusted, like every other stored value", {
  skipWithoutNode()
  # A label is read back from storage and written into the card: an object
  # whose toString JSON can carry threw where the card is built, so no card
  # appeared at all, and a hundred thousand characters made one forty thousand
  # pixels tall with its buttons off the screen (Codex, finding 5)
  shown <- function(label) {
    appJS(paste(
      "domReady();",
      "const card = document.body.walk(function (e) { return e.className === 'session-card'; });",
      "return {offered: !!document.getElementById('session-restore'),",
      "        length: card ? card.text().length : 0};"),
      seed = paste0("localStorage.setItem(KEY, '{\"at\": ' + (Date.now() - 60000) + ',",
                    " \"url\": \"https://host/app/?DT=1\", \"label\": ", label, "}');"))
  }
  object <- shown('{"toString": null}')
  expect_true(object$offered)
  long <- shown(paste0('"', strrep("x", 100000), '"'))
  expect_true(long$offered)
  expect_lt(long$length, 400)
})

# ---------------------------------------------------------------------------
# Gemini's audit of the session recovery, 2026-12-09.  Every finding below
# reproduced as stated before it was fixed.
# ---------------------------------------------------------------------------

atSearch <- function(search) {
  sprintf("location.search = %s; location.href = 'https://host/app/' + location.search;",
          jsonlite::toJSON(search, auto_unbox = TRUE))
}

# The bookmark stanpumpR writes for itself when the dose table is empty: a DT
# of blank rows, which is not a case (R/app_globals.R's doseTableBlank)
EMPTY_BOOKMARK <- "?_inputs_&age=50&_values_&DT=%7B%22Drug%22%3A%5B%22%22%5D%7D"

test_that("the program's own empty bookmark in the address is not a kept case", {
  skipWithoutNode()
  # onBookmarked() writes the session's bookmark into the address as soon as
  # it starts, and an empty dose table's bookmark still carries DT.  The page
  # read any DT in the address as "a case was restored here", so a user who
  # pressed Escape on the offer and then reloaded was given an empty program
  # with no offer, and their case was out of reach (Gemini, finding 2).
  waits <- appJS(paste(
    "domReady();",
    "const atOnce = !!document.getElementById('session-restore');",
    # onRestored() says what the link really carried; the save-case message
    # cannot, since it reports the blank table first (Devin's review of 1252)
    "messages['stanpumpR-restored']({case: false});",
    "return {atOnce: atOnce, afterTheServerSpoke: !!document.getElementById('session-restore')};"),
    seed = paste0(keptCase(), atSearch(EMPTY_BOOKMARK)))
  expect_false(waits$atOnce)             # it waits rather than deciding alone
  expect_true(waits$afterTheServerSpoke)
  # a bookmark that really did carry a case is never offered over, and
  # emptying the table later does not bring the offer back (which would undo
  # the emptying)
  real <- appJS(paste(
    "domReady();",
    saveCase("https://host/app/?DT=real", "ketamine"),
    "const after = !!document.getElementById('session-restore');",
    "messages['stanpumpR-save-case']({url: null});",
    "return [after, !!document.getElementById('session-restore')];"),
    seed = paste0(keptCase(), atSearch(EMPTY_BOOKMARK)))
  expect_false(any(real))
})

test_that("a closed session reloads the case, not the empty bookmark behind it", {
  skipWithoutNode()
  # The message and the address move together in one onBookmarked(), so what
  # the server last said is what the address holds
  kept <- appJS(paste(
    "domReady();",
    "messages['stanpumpR-save-case']({url: null});",
    atSearch(EMPTY_BOOKMARK),
    "fire('shiny:disconnected');",
    "document.getElementById('session-closed').walk(function (e) {",
    "  if (e.tagName === 'BUTTON') e.click(); return false; });",
    "return location.went;"),
    seed = keptCase(url = "https://host/app/?DT=kept"))
  expect_equal(kept, "https://host/app/?DT=kept")
  # a session that does have a case reloads its own bookmark
  own <- appJS(paste(
    saveCase("https://host/app/?DT=mine"),
    atSearch("?DT=mine"),
    "fire('shiny:disconnected');",
    "document.getElementById('session-closed').walk(function (e) {",
    "  if (e.tagName === 'BUTTON') e.click(); return false; });",
    "return location.went;"))
  expect_equal(own, "https://host/app/?DT=mine")
  # and an empty session with nothing kept says so, rather than promising a
  # case back
  empty <- appJS(paste(
    "messages['stanpumpR-save-case']({url: null});",
    atSearch(EMPTY_BOOKMARK),
    "fire('shiny:disconnected');",
    "const card = document.body.walk(function (e) { return e.className === 'session-card'; });",
    "return {text: card.text(), button: card.walk(function (e) {",
    "  return e.tagName === 'BUTTON'; }).textContent};"))
  expect_match(empty$text, "Nothing had been entered yet")
  expect_equal(empty$button, "Reload stanpumpR")
})

test_that("the offer goes when the disconnect card covers it", {
  skipWithoutNode()
  # Both are fixed at the same z-index, so the later one is on top: the
  # offer's buttons stayed in the keyboard order behind the card, where an
  # unseen Shift+Tab and Enter reached Start fresh and threw the kept case
  # away (Gemini, finding 3)
  out <- appJS(paste(
    "domReady();",
    "const up = !!document.getElementById('session-restore');",
    "fire('shiny:disconnected');",
    "return {up: up, gone: !document.getElementById('session-restore'),",
    "        card: !!document.getElementById('session-closed')};"),
    seed = keptCase())
  expect_true(out$up)
  expect_true(out$gone)
  expect_true(out$card)
})

test_that("a tombstone is this page's own, so emptying the table clears it", {
  skipWithoutNode()
  # It was written over the shared entry and never cleared, so for twelve
  # hours any empty tab that lost its connection was told that ITS case had
  # too many settings (Gemini, finding 5)
  out <- appJS(paste(
    saveCase("https://host/app/?DT=1"),
    "setNow(Date.now() + 5000);",
    "messages['stanpumpR-save-case']({tooLong: true});",
    "setNow(Date.now() + 5000);",
    "messages['stanpumpR-save-case']({url: null});",   # Delete All Doses
    "return [sessionStorage.getItem(KEY) === null, localStorage.getItem(KEY) === null];"))
  expect_true(all(out))
})

test_that("a page that did not leave after all still says the connection closed", {
  skipWithoutNode()
  # 'beforeunload' is an intention, not a departure: the mailto: link in Edit
  # Drug Defaults raises it and the page stays exactly where it was, which
  # left the card suppressed for the rest of the session and the countdown
  # running on a connection that had closed (Gemini, finding 6)
  out <- appJS(paste(
    "keepAliveStart({idle: 900, warn: 120});",
    "fireWindow('beforeunload');",
    "setNow(Date.now() + 5000);",                      # the page is still here
    "fire('shiny:disconnected');",
    "setNow(Date.now() + 800000); keepAliveTick();",
    "return {card: !!document.getElementById('session-closed'),",
    "        ticking: keepAliveTimer !== null,",
    "        band: !!document.getElementById('keepalive-band')};"))
  expect_true(out$card)
  expect_false(out$ticking)
  expect_false(out$band)
  # a page that IS going shows nothing, and its countdown stops either way
  going <- appJS(paste(
    "keepAliveStart({idle: 900, warn: 120});",
    "fireWindow('pagehide');",
    "fire('shiny:disconnected');",
    "return {card: !!document.getElementById('session-closed'),",
    "        ticking: keepAliveTimer !== null};"))
  expect_false(going$card)
  expect_false(going$ticking)
  # ... and says so when the user comes back to it, which is the tablet put
  # aside in an operating room and picked up again
  back <- appJS(paste(
    "keepAliveStart({idle: 900, warn: 120});",
    "fireWindow('pagehide');",
    "fire('shiny:disconnected');",
    "fireWindow('pageshow');",
    "return !!document.getElementById('session-closed');"))
  expect_true(back)
})

test_that("a case too long to save is said to be, even where storage is refused", {
  skipWithoutNode()
  # The frame on stanpumpR.io may be refused storage altogether, and then
  # there is no tombstone to read: a user with forty drugs was told nothing
  # had been entered yet (Gemini, finding 9)
  out <- appJS(paste(
    "sessionStorage.setItem = sessionStorage.getItem = function () {",
    "  throw new Error('SecurityError'); };",
    "localStorage.setItem = localStorage.getItem = function () {",
    "  throw new Error('SecurityError'); };",
    "messages['stanpumpR-save-case']({tooLong: true});",
    "fire('shiny:disconnected');",
    "const card = document.body.walk(function (e) { return e.className === 'session-card'; });",
    "return card.text();"))
  expect_match(out, "too many settings")
})

test_that("a stored address must carry a bookmark, and a tombstone must be explicit", {
  skipWithoutNode()
  # This page's bare address is not a case: restoring it reloaded the same
  # cold page, which offered the same case again, for ever.  And an entry
  # with no address at all was read as a tombstone (Gemini, finding 10)
  loop <- appJS(paste(
    "domReady();",
    "return {offered: !!document.getElementById('session-restore'),",
    "        kept: localStorage.getItem(KEY) === null};"),
    seed = paste0("localStorage.setItem(KEY, JSON.stringify({at: Date.now() - 10000,",
                  " url: 'https://host/app/', label: 'p'}));"))
  expect_false(loop$offered)
  expect_true(loop$kept)             # and it is forgotten, not left to be read again
  absent <- appJS(paste(
    "fire('shiny:disconnected');",
    "const card = document.body.walk(function (e) { return e.className === 'session-card'; });",
    "return card.text();"),
    seed = paste0("localStorage.setItem(KEY, JSON.stringify({at: Date.now() - 10000,",
                  " label: 'p'}));"))
  expect_no_match(absent, "too many settings")
})

# ---------------------------------------------------------------------------
# Devin's review of PR 1252: three defects in the fixes above, each
# reproduced before it was changed.
# ---------------------------------------------------------------------------

test_that("the link's own case is what the server reports, whatever the link holds", {
  expect_true(restoredCase(list(DT = list(Drug = c("propofol", "", "")))))
  expect_false(restoredCase(list(DT = list(Drug = c("", "", "")))))   # the blank table
  expect_false(restoredCase(list(DT = list(Drug = character(0)))))
  # a link is untrusted: none of these is a case, and none of them errors
  expect_false(restoredCase(list(DT = "propofol")))
  expect_false(restoredCase(list(DT = 7)))
  expect_false(restoredCase(list(DT = list())))
  expect_false(restoredCase(list()))
  expect_false(restoredCase(NULL))
})

test_that("no offer goes up over a link that is restoring a case", {
  skipWithoutNode()
  # The bookmark observer reports the blank table before onRestored() loads
  # the link's doses, so its first word is "empty" even for a link that holds
  # a case: the offer went up over a session that was restoring correctly,
  # and Restore this case began the whole thing again (Devin's review)
  out <- appJS(paste(
    "domReady();",
    "const atLoad = !!document.getElementById('session-restore');",
    "messages['stanpumpR-save-case']({url: null});",        # the blank table
    "const afterTheBlankTable = !!document.getElementById('session-restore');",
    "messages['stanpumpR-restored']({case: true});",        # ... and it held a case
    saveCase("https://host/app/?DT=real"),
    "return [atLoad, afterTheBlankTable, !!document.getElementById('session-restore')];"),
    seed = paste0(keptCase(), atSearch(EMPTY_BOOKMARK)))
  expect_false(any(out))
  # the empty bookmark still gets its offer, once the server has said so
  empty <- appJS(paste(
    "domReady();",
    "messages['stanpumpR-save-case']({url: null});",
    "const notYet = !!document.getElementById('session-restore');",
    "messages['stanpumpR-restored']({case: false});",
    "return {notYet: notYet, offered: !!document.getElementById('session-restore')};"),
    seed = paste0(keptCase(), atSearch(EMPTY_BOOKMARK)))
  expect_false(empty$notYet)
  expect_true(empty$offered)
  # and a case of this session's own settles it even if that word comes first
  own <- appJS(paste(
    "domReady();",
    saveCase("https://host/app/?DT=real"),
    "messages['stanpumpR-restored']({case: false});",
    "return !!document.getElementById('session-restore');"),
    seed = paste0(keptCase(), atSearch(EMPTY_BOOKMARK)))
  expect_false(own)
})

test_that("a table the user cleared reloads as cleared, not as another tab's case", {
  skipWithoutNode()
  # Delete All Doses leaves this page empty while the shared store may hold
  # another tab's case; "Reload this case" opened that one instead of the
  # cleared program (Devin's review)
  out <- appJS(paste(
    saveCase("https://host/app/?DT=mine"),
    atSearch(EMPTY_BOOKMARK),
    "messages['stanpumpR-save-case']({url: null});",        # Delete All Doses
    "fire('shiny:disconnected');",
    "document.getElementById('session-closed').walk(function (e) {",
    "  if (e.tagName === 'BUTTON') e.click(); return false; });",
    "return location.went;"),
    seed = keptCase("localStorage", "https://host/app/?DT=other", "ketamine"))
  expect_equal(out, paste0("https://host/app/", EMPTY_BOOKMARK))
  # a page that never had a case of its own still offers the kept one: that
  # is what brings a cut-off session back
  startup <- appJS(paste(
    "messages['stanpumpR-save-case']({url: null});",
    "fire('shiny:disconnected');",
    "document.getElementById('session-closed').walk(function (e) {",
    "  if (e.tagName === 'BUTTON') e.click(); return false; });",
    "return location.went;"),
    seed = keptCase("localStorage", "https://host/app/?DT=other", "ketamine"))
  expect_equal(startup, "https://host/app/?DT=other")
})

test_that("another stanpumpR's case on this origin is left alone", {
  skipWithoutNode()
  # shinyapps.io puts a pull request's preview on another path of the same
  # origin, where it writes this same key: reading it deleted the case
  # production had kept (Devin's review)
  theirs <- appJS(paste("return [caseKept() === null,",
                        "        localStorage.getItem(KEY) !== null];"),
                  seed = keptCase("localStorage", "https://host/app_PR_1252/?DT=1"))
  expect_true(all(theirs))
  # even past the twelve hours, which is for ours to forget, not theirs
  old <- appJS("return localStorage.getItem(KEY) !== null;",
               seed = keptCase("localStorage", "https://host/app_PR_1252/?DT=1",
                               ageMs = 13 * 3600 * 1000))
  expect_true(old)
  # ours at that age still goes
  ours <- appJS("return localStorage.getItem(KEY) === null;",
                seed = keptCase("localStorage", ageMs = 13 * 3600 * 1000))
  expect_true(ours)
})

test_that("a close held back while the page looked like leaving is said when it stays", {
  skipWithoutNode()
  # 'beforeunload' is an intention the page may never act on -- the mailto:
  # link raises it and stays -- and 'pageshow' is for a page that really
  # left, so nothing else would ever say the connection had closed
  # (CodeRabbit on PR 1252).  The timer is the browser's; this is what it
  # calls.
  out <- appJS(paste(
    "fireWindow('beforeunload');",
    "setNow(Date.now() + 1000);",
    "fire('shiny:disconnected');",
    "const atOnce = !!document.getElementById('session-closed');",
    "caseMissedRetry();",
    "const insideTheGrace = !!document.getElementById('session-closed');",
    "setNow(Date.now() + 10000); caseMissedRetry();",
    "return {atOnce: atOnce, insideTheGrace: insideTheGrace,",
    "        afterTheGrace: !!document.getElementById('session-closed')};"))
  expect_false(out$atOnce)
  expect_false(out$insideTheGrace)
  expect_true(out$afterTheGrace)
  # a page that really is leaving says nothing while it is away, and says it
  # when it comes back
  gone <- appJS(paste(
    "fireWindow('pagehide');",
    "fire('shiny:disconnected');",
    "setNow(Date.now() + 10000); caseMissedRetry();",
    "const whileAway = !!document.getElementById('session-closed');",
    "fireWindow('pageshow');",
    "return {whileAway: whileAway, back: !!document.getElementById('session-closed')};"))
  expect_false(gone$whileAway)
  expect_true(gone$back)
})

test_that("a case too long to save reloads nothing, not another tab's case", {
  skipWithoutNode()
  # The shared slot keeps another tab's live case rather than this page's
  # tombstone (Codex's finding 1), so where this page's own tombstone is lost
  # the kept case was offered as though it were this session's, under "Your
  # case is safe" (CodeRabbit on PR 1252)
  out <- appJS(paste(
    "messages['stanpumpR-save-case']({tooLong: true});",
    "sessionStorage.removeItem(KEY);",      # the tombstone did not survive
    "fire('shiny:disconnected');",
    "const card = document.body.walk(function (e) { return e.className === 'session-card'; });",
    "card.walk(function (e) { if (e.tagName === 'BUTTON') e.click(); return false; });",
    "return {text: card.text(), went: location.went};"),
    seed = keptCase("localStorage", "https://host/app/?DT=other", "ketamine"))
  expect_match(out$text, "too many settings")
  expect_equal(out$went, "reload")
  # and the other tab's case is still there to be offered to the tab it
  # belongs to
  kept <- appJS(paste(
    "messages['stanpumpR-save-case']({tooLong: true});",
    "return JSON.parse(localStorage.getItem(KEY)).url;"),
    seed = keptCase("localStorage", "https://host/app/?DT=other", "ketamine"))
  expect_equal(kept, "https://host/app/?DT=other")
})
