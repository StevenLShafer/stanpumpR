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
    # One of the element's classes, as a real querySelector matches: an exact
    # match on className made an element carrying "btn btn-sm deploy-close"
    # invisible to a test looking for ".deploy-close".
    "El.prototype.querySelector = function (sel) { const cls = sel.replace(/^\\./, '');",
    "  return this.walk(function (e) { return String(e.className).split(/\\s+/).indexOf(cls) >= 0; }); };",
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
    # The notice before a deployment polls an address.  `fetchReply` is what
    # the test wants back: a string body, or null for a host that cannot be
    # reached; `fetched` records every call, so a test can check that nothing
    # is requested when the feature is off and that no credential or referrer
    # is sent.
    "globalThis.fetchReply = null;",
    "globalThis.fetched = [];",
    "globalThis.fetch = function (url, opts) { fetched.push({url: url, opts: opts || {}});",
    "  if (fetchReply === null) return Promise.reject(new Error('unreachable'));",
    "  return Promise.resolve({ok: true, text: function () { return Promise.resolve(fetchReply); }}); };",
    # Enough microtask turns for a fetch's chain of handlers to run through.
    "globalThis.settle = function (n) { let p = Promise.resolve();",
    "  for (let i = 0; i < (n || 20); i++) p = p.then(function () {}); return p; };",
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
    # A step may return a promise (the notice's fetch runs in microtasks), so
    # the value is awaited either way before it is written.
    "Promise.resolve(value).then(function (v) {",
    "  process.stdout.write(JSON.stringify(v === undefined ? null : v));",
    # an interval left running would hold node open
    "  try { clearInterval(keepAliveTimer); } catch (err) {}",
    "  try { clearInterval(deployTimer); } catch (err) {}",
    "  try { clearInterval(deployPollTimer); } catch (err) {}",
    "});"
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


# --- The notice before a deployment ------------------------------------------
#
# Steven L. Shafer, 2026-12-11, during the Posit Connect Cloud soak: a
# deployment destroys every live session on either host, so a case being
# taught is cut off with no warning.  R/session-restore.R has the reasoning.

test_that("the address is the operator's setting, and absent means off", {
  expect_null(deployNoticeUrl(list()))
  expect_null(deployNoticeUrl(list(deploy_notice_url = "")))
  expect_null(deployNoticeUrl(list(deploy_notice_url = NA_character_)))
  expect_null(deployNoticeUrl(list(deploy_notice_url = character(0))))
  # a vector or a list where one address goes
  expect_null(deployNoticeUrl(list(deploy_notice_url = c("https://a/", "https://b/"))))
  expect_null(deployNoticeUrl(list(deploy_notice_url = list("https://a/"))))
  expect_identical(
    deployNoticeUrl(list(deploy_notice_url =
      "https://raw.githubusercontent.com/StevenLShafer/stanpumpR/master/inst/extdata/deploy.json")),
    "https://raw.githubusercontent.com/StevenLShafer/stanpumpR/master/inst/extdata/deploy.json")
})

test_that("only an https address of ordinary length is given to the page", {
  # A page handed "javascript:..." to fetch would be a hole opened by a typo
  for (bad in c("javascript:alert(1)", "http://host/f.json", "//host/f.json",
                "/inst/extdata/deploy.json", "data:text/json,{}",
                "https://host/a b.json", "https://host/\nf.json"))
    expect_null(deployNoticeUrl(list(deploy_notice_url = bad)), info = bad)
  long <- paste0("https://host/", strrep("a", DEPLOY_NOTICE_URL_MAX))
  expect_null(deployNoticeUrl(list(deploy_notice_url = long)))
  ok <- paste0("https://host/", strrep("a", DEPLOY_NOTICE_URL_MAX - 20))
  expect_identical(deployNoticeUrl(list(deploy_notice_url = ok)), ok)
})

test_that("the shipped marker is readable, announced or not", {
  path <- system.file("extdata", "deploy.json", package = "stanpumpR")
  skip_if(!nzchar(path), "no shipped marker")
  value <- jsonlite::fromJSON(path, simplifyVector = TRUE)
  expect_true("pendingDeploy" %in% names(value))
  # Either shape is right, and REQUIRING null here would have made the
  # announcement itself fail its own check: the procedure sets pendingDeploy
  # on master and clears it only after the deployment, and a manual production
  # deploy will not run from a commit whose check is red, so this test would
  # have blocked the very deployment it was announcing (Devin's review of
  # PR 1268).  What matters is that the file stays readable and says a time
  # the page can parse.
  p <- value$pendingDeploy
  if (is.null(p)) {
    succeed()
  } else {
    expect_true(is.list(p) || is.character(p$at))
    expect_true(is.character(p$at) && length(p$at) == 1 && nzchar(p$at))
    expect_false(is.na(as.POSIXct(p$at, tz = "UTC", tryFormats = c(
      "%Y-%m-%dT%H:%M:%OSZ", "%Y-%m-%dT%H:%M:%SZ", "%Y-%m-%d %H:%M:%S"))))
    if (!is.null(p$note))
      expect_true(is.character(p$note) && nchar(p$note) <= DEPLOY_NOTICE_NOTE_MAX)
  }
})

# What the file says, as the page reads it from the network.  `offset` is
# relative to the page's stubbed clock.
# `case` seeds a case worth reloading, which the promise in the band is
# conditional on.
noticeJS <- function(offset, note = NULL, extra = "", case = TRUE) {
  sprintf(paste(
    if (case) saveCase("https://host/app/?DT=1", "propofol", 1) else "",
    "fetchReply = JSON.stringify({soakBuild: 1, pendingDeploy:",
    "  {at: new Date(Date.now() + %f).toISOString()%s}});",
    "messages['stanpumpR-deploy-notice']({url: 'https://host/deploy.json',",
    "  poll: 300000, tail: 7200000, ahead: 2592000000, noteMax: 200});",
    "%s",
    sep = "\n"),
    offset,
    if (is.null(note)) "" else paste0(", note: ", jsonlite::toJSON(note, auto_unbox = TRUE)),
    extra)
}

# The band's text, or "" when there is no band
bandJS <- "return settle().then(function () {
  var b = document.getElementById('deploy-band');
  return b ? b.querySelector('.deploy-text').textContent : '';
});"

test_that("nothing is requested at all where the notice is off", {
  skipWithoutNode()
  # No message from the server: the page polls nothing, so a local run, a test
  # and a PR preview make no outbound request.
  expect_equal(appJS("return settle().then(function () { return fetched.length; });"), 0)
})

test_that("a file that announces nothing puts up no band", {
  skipWithoutNode()
  expect_equal(appJS(paste(
    "fetchReply = JSON.stringify({soakBuild: 1, pendingDeploy: null});",
    "messages['stanpumpR-deploy-notice']({url: 'https://host/d.json'});",
    bandJS)), "")
})

test_that("a deployment hours away is announced, and names the button to press", {
  skipWithoutNode()
  text <- appJS(paste(noticeJS(3 * 3600 * 1000), bandJS))
  expect_match(text, "in about 3 hours")
  # The card this program puts up says "Reload this case"; the host's own grey
  # box says "Reload", and only inside the stanpumpR.io frame.  The notice
  # must name what the user will actually meet.
  expect_match(text, 'press "Reload this case"', fixed = TRUE)
  expect_match(text, "Your case is saved", fixed = TRUE)
  expect_match(appJS(paste(noticeJS(40 * 60 * 1000), bandJS)), "in about 40 minutes")
  expect_match(appJS(paste(noticeJS(4 * 60 * 1000), bandJS)), "in a few minutes")
  expect_match(appJS(paste(noticeJS(70 * 60 * 1000), bandJS)), "in about an hour")
  expect_match(appJS(paste(noticeJS(3 * 24 * 3600 * 1000), bandJS)), "in about 3 days")
})

test_that("recovery is promised only where there is something to recover", {
  skipWithoutNode()
  # The disconnect card chooses "Reload this case" or "Reload stanpumpR" from
  # caseDisconnectedUrl(); the band reads the same state, so the two cannot
  # disagree.  Telling a user whose case is too long to save that it is saved
  # would be a false promise made in advance (Devin's review of PR 1268).
  withCase <- appJS(paste(noticeJS(3600 * 1000), bandJS))
  expect_match(withCase, 'press "Reload this case"', fixed = TRUE)

  # nothing entered: the announcement alone, with no claim either way
  empty <- appJS(paste(noticeJS(3600 * 1000, case = FALSE), bandJS))
  expect_match(empty, "will be installed", fixed = TRUE)
  expect_false(grepl("Your case is saved", empty, fixed = TRUE))
  expect_false(grepl("Reload this case", empty, fixed = TRUE))

  # too long to save: said plainly, with the one thing that does work
  tooLong <- appJS(paste(
    "messages['stanpumpR-save-case']({url: null, tooLong: true});",
    noticeJS(3600 * 1000, case = FALSE), bandJS))
  expect_match(tooLong, "will not come back", fixed = TRUE)
  expect_match(tooLong, "fewer drugs", fixed = TRUE)
  expect_false(grepl("Your case is saved", tooLong, fixed = TRUE))
  # AND IT OFFERS NO RECOVERY, because there is none: an overlong bookmark
  # cannot be reopened (the server answers 414), and url() carries the
  # stripped address, so the Export panel's email restores nothing either.
  # The first fix sent the user there, which was a second false promise in
  # place of the first (CodeRabbit on PR 1268).
  expect_false(grepl("Export", tooLong, fixed = TRUE))
  expect_false(grepl("email", tooLong, fixed = TRUE))
  expect_false(grepl("Reload this case", tooLong, fixed = TRUE))
})

test_that("a deployment under way says so, rather than counting down to it", {
  skipWithoutNode()
  expect_match(appJS(paste(noticeJS(0), bandJS)), "is being installed")
  expect_match(appJS(paste(noticeJS(-60 * 60 * 1000), bandJS)), "is being installed")
})

test_that("a notice left in the file by mistake stops warning", {
  skipWithoutNode()
  # Past the tail: the deployment has been and gone, so an entry nobody
  # cleared must not nag for ever.
  expect_equal(appJS(paste(noticeJS(-3 * 3600 * 1000), bandJS)), "")
  # Further ahead than anyone plans one: not believed at all.
  expect_equal(appJS(paste(noticeJS(60 * 24 * 3600 * 1000), bandJS)), "")
})

test_that("the tail is checked as the clock moves, not only when it is fetched", {
  skipWithoutNode()
  # Fetched while it was still current, rendered after its tail had passed:
  # the band goes without waiting for the next poll five minutes later.
  expect_equal(appJS(paste(
    noticeJS(-2 * 3600 * 1000 + 60000),
    "return settle().then(function () {",
    "  setNow(Date.now() + 10 * 60 * 1000);",
    "  deployRender();",
    "  var b = document.getElementById('deploy-band');",
    "  return b ? 'still up' : '';",
    "});")), "")
})

test_that("a note in the file is shown, and shown as text", {
  skipWithoutNode()
  text <- appJS(paste(noticeJS(3600 * 1000, "The gas engine's new panels."), bandJS))
  expect_match(text, "The gas engine's new panels.", fixed = TRUE)
  # Written with textContent and never as markup: the note is read from the
  # network, like every other value from it.
  markup <- appJS(paste(noticeJS(3600 * 1000, "<img src=x onerror=alert(1)>"), paste(
    "return settle().then(function () {",
    "  var b = document.getElementById('deploy-band');",
    "  var t = b.querySelector('.deploy-text');",
    "  return [t.textContent.indexOf('<img') >= 0, t.children.length];",
    "});")))
  expect_true(as.logical(markup[[1]]))      # kept as the characters it is
  expect_equal(as.numeric(markup[[2]]), 0)   # and no element was made from it
})

test_that("a note far too long for the band is cut", {
  skipWithoutNode()
  text <- appJS(paste(noticeJS(3600 * 1000, strrep("x", 5000)), bandJS))
  expect_lt(nchar(text), 500)
})

test_that("Dismiss puts it away for that deployment, and a new one brings it back", {
  skipWithoutNode()
  out <- appJS(paste(noticeJS(3 * 3600 * 1000), paste(
    "return settle().then(function () {",
    "  var before = !!document.getElementById('deploy-band');",
    "  document.getElementById('deploy-band').querySelector('.deploy-close').click();",
    "  var after = !!document.getElementById('deploy-band');",
    # the same deployment: still away, a render later
    "  deployRender();",
    "  var again = !!document.getElementById('deploy-band');",
    # a different time in the file is a different deployment
    "  deployPending = {at: Date.now() + 3600000, note: ''};",
    "  deployRender();",
    "  var other = !!document.getElementById('deploy-band');",
    "  return [before, after, again, other];",
    "});")))
  expect_equal(as.logical(out), c(TRUE, FALSE, FALSE, TRUE))
})

test_that("Dismiss acts on the deployment the band is about now", {
  skipWithoutNode()
  # The band is reused across renders, so a time captured when it was built
  # would dismiss the deployment the notice used to be about, leaving the
  # current one showing and the old one silenced.
  out <- appJS(paste(noticeJS(3 * 3600 * 1000), paste(
    "return settle().then(function () {",
    "  deployPending = {at: Date.now() + 7200000, note: ''};",
    "  deployRender();",
    "  document.getElementById('deploy-band').querySelector('.deploy-close').click();",
    "  deployRender();",
    "  return [!!document.getElementById('deploy-band'),",
    "          sessionStorage.getItem('stanpumpR.deployDismissed')];",
    "});")))
  expect_false(as.logical(out[[1]]))
  expect_equal(as.numeric(out[[2]]), 1000000000000 + 7200000)
})

test_that("Dismiss holds even where the browser refuses storage", {
  skipWithoutNode()
  # A browser may refuse storage to a framed site, which is stanpumpR.io and
  # the condition this feature's neighbour was written around: there the
  # write was swallowed and the band the user had just dismissed came back at
  # the next render (CodeRabbit on PR 1268).
  out <- appJS(paste(noticeJS(3 * 3600 * 1000, case = FALSE), paste(
    "return settle().then(function () {",
    "  var before = !!document.getElementById('deploy-band');",
    "  document.getElementById('deploy-band').querySelector('.deploy-close').click();",
    "  deployRender();",
    "  var after = !!document.getElementById('deploy-band');",
    # and a different deployment is still announced
    "  deployPending = {at: Date.now() + 3600000, note: ''};",
    "  deployRender();",
    "  return [before, after, !!document.getElementById('deploy-band')];",
    "});")),
    seed = paste(
      "globalThis.sessionStorage = {",
      "  getItem: function () { throw new Error('refused'); },",
      "  setItem: function () { throw new Error('refused'); },",
      "  removeItem: function () { throw new Error('refused'); }};"))
  expect_equal(as.logical(out), c(TRUE, FALSE, TRUE))
})

test_that("the urgent band takes the slot the moment it is made", {
  skipWithoutNode()
  # Deliberately WITHOUT a deployRender() in between: both bands sit in one
  # place, and leaving the slot to the notice's own ten-second render kept
  # the two visible together for up to ten seconds, the notice being the
  # wider of the pair (CodeRabbit on PR 1268).
  out <- appJS(paste(noticeJS(3 * 3600 * 1000), paste(
    "return settle().then(function () {",
    "  var alone = !!document.getElementById('deploy-band');",
    "  keepAliveShow(90);",
    "  return [alone, !!document.getElementById('deploy-band')];",
    "});")))
  expect_equal(as.logical(out), c(TRUE, FALSE))
})

test_that("the band that has a deadline to answer wins the slot", {
  skipWithoutNode()
  out <- appJS(paste(noticeJS(3 * 3600 * 1000), paste(
    "return settle().then(function () {",
    "  var alone = !!document.getElementById('deploy-band');",
    "  keepAliveShow(90);",
    "  deployRender();",
    "  var shared = !!document.getElementById('deploy-band');",
    "  keepAliveHide();",
    "  deployRender();",
    "  var back = !!document.getElementById('deploy-band');",
    # and a connection already closed ends the matter
    "  caseDisconnectedShow();",
    "  deployRender();",
    "  return [alone, shared, back, !!document.getElementById('deploy-band')];",
    "});")))
  expect_equal(as.logical(out), c(TRUE, FALSE, TRUE, FALSE))
})

test_that("a host that cannot be reached is not a fault in the program", {
  skipWithoutNode()
  # fetchReply null: the request is refused, and nothing is claimed either way
  expect_equal(appJS(paste(
    "messages['stanpumpR-deploy-notice']({url: 'https://host/d.json'});",
    bandJS)), "")
})

test_that("a body that is not the file is refused without a word", {
  skipWithoutNode()
  for (body in c("not json at all", "[]", "null", "\"a string\"",
                 "{\"pendingDeploy\": []}", "{\"pendingDeploy\": {}}",
                 "{\"pendingDeploy\": {\"at\": \"not a date\"}}",
                 "{\"pendingDeploy\": {\"at\": 12345}}",
                 "{\"pendingDeploy\": true}")) {
    expect_equal(appJS(paste(
      sprintf("fetchReply = %s;", jsonlite::toJSON(body, auto_unbox = TRUE)),
      "messages['stanpumpR-deploy-notice']({url: 'https://host/d.json'});",
      bandJS)), "", info = body)
  }
  # and a body far larger than the file can be is not the file
  expect_equal(appJS(paste(
    "fetchReply = '{\"pendingDeploy\":null}' + ' '.repeat(30000);",
    "messages['stanpumpR-deploy-notice']({url: 'https://host/d.json'});",
    bandJS)), "")
})

test_that("the request carries nothing of the user", {
  skipWithoutNode()
  out <- appJS(paste(noticeJS(3600 * 1000), paste(
    "return settle().then(function () {",
    "  var o = fetched[0].opts;",
    "  return [fetched.length, fetched[0].url, o.credentials, o.referrerPolicy, o.cache];",
    "});")))
  expect_equal(as.numeric(out[[1]]), 1)
  expect_equal(out[[2]], "https://host/deploy.json")
  # No cookie and no referrer, so nothing of the user or their case reaches
  # the host serving the file: the request says only that somebody is running
  # stanpumpR.
  expect_equal(out[[3]], "omit")
  expect_equal(out[[4]], "no-referrer")
  expect_equal(out[[5]], "no-cache")
})

test_that("a message sent twice does not leave a second pair of timers", {
  skipWithoutNode()
  out <- appJS(paste(noticeJS(3600 * 1000), paste(
    "return settle().then(function () {",
    "  var first = [deployTimer, deployPollTimer];",
    "  messages['stanpumpR-deploy-notice']({url: 'https://host/deploy.json'});",
    "  return settle().then(function () {",
    "    return [deployTimer === first[0], deployPollTimer === first[1], fetched.length];",
    "  });",
    "});")))
  expect_true(as.logical(out[[1]]))
  expect_true(as.logical(out[[2]]))
  expect_equal(as.numeric(out[[3]]), 2)   # it did look again
})
