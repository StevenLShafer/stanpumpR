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
  ok <- appJS("return ['https://host/app/', 'https://host/app/?DT=1'].map(caseOwnUrl);")
  expect_true(all(ok))
  bad <- appJS(paste(
    "return ['https://elsewhere/app/?DT=1', 'https://host.evil/app/?DT=1', 'http://host/app/?DT=1',",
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
