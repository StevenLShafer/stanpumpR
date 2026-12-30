# https://www.rdocumentation.org/packages/base/versions/3.6.2/topics/all.equal
# Default tolerance is 1.5e-8
#
# The third argument is a RELATIVE tolerance, not a number of decimal places:
# expect_equal_rounded(x, 19.1, 1) passes for anything within 100% of 19.1.
# Sixteen pins were written that way and checked almost nothing (2026-12-02),
# so a tolerance of 0.1 or more is refused. To pin a value to the digits a
# source printed, write expect_equal(round(x, 2), 1.17).
expect_equal_rounded <- function (expected, actual, tolerance = 1.5e-6) {
  if (!is.numeric(tolerance) || length(tolerance) != 1L || !is.finite(tolerance) ||
      tolerance < 0 || tolerance >= 0.1)
    stop("expect_equal_rounded(): tolerance is a relative tolerance, not a ",
         "number of decimal places (got ", deparse(tolerance), "); ",
         "use expect_equal(round(x, d), value) to pin printed digits",
         call. = FALSE)
  expect_equal(actual, expected, tolerance = tolerance)
}

# A Rook request environment for plumber's in-process pr$call(req): what
# httpuv would hand the router, built by hand so that the TCI API's router is
# tested without a port, a subprocess or the network (test-tci-api-http.R).
# `body` is a list (serialized as the API expects it), a character string
# (sent as is, so malformed JSON can be injected) or NULL; `query` is the
# query string without the "?".  `contentType` NULL sends no Content-Type.
rookRequest <- function(method, path, body = NULL, query = "",
                        contentType = "application/json")
{
  bytes <- if (is.null(body)) raw(0)
           else if (is.raw(body)) body
           else if (is.character(body)) charToRaw(enc2utf8(paste(body, collapse = "\n")))
           else charToRaw(as.character(jsonlite::toJSON(body, auto_unbox = TRUE, digits = NA,
                                                         null = "null")))
  req <- new.env(parent = emptyenv())
  req$REQUEST_METHOD <- method
  req$PATH_INFO <- path
  req$QUERY_STRING <- query
  req$SERVER_NAME <- "127.0.0.1"
  req$SERVER_PORT <- "8000"
  req$HTTP_HOST <- "127.0.0.1:8000"
  req$rook.version <- "1.1-0"
  req$rook.url_scheme <- "http"
  if (!is.null(body) && !is.null(contentType)) req$HTTP_CONTENT_TYPE <- contentType
  if (!is.null(body)) req$CONTENT_LENGTH <- as.character(length(bytes))
  req$rook.input <- list(
    read = function() bytes,
    read_lines = function() if (length(bytes)) strsplit(rawToChar(bytes), "\n", fixed = TRUE)[[1]] else character(0),
    rewind = function() invisible(NULL)
  )
  req
}


# shiny::testServer() starts the server before any input exists, where a
# browser reports its inputs first, so the dose table's format starts from the
# server's fallback (elapsed time, TIME_MODE_DEFAULT) whatever Time Display the
# test then sets.  Call after setting the opening inputs, to start the format
# as a browser opening with those inputs would.
startFormatFromInputs <- function(session) {
  env <- session$env
  shiny::isolate(env$doseTableFormat(env$selectorFormat()))
}

# Plasma (central) concentration of a mammillary model after a bolus at time
# 0 and a constant-rate infusion from 0 to tStop, by eigendecomposition of the
# compartmental rate matrix: independent of the package's closed-form
# coefficients.  `set` holds v1..v3 (L) and cl1..cl3 (L/min); a compartment
# with zero intercompartmental clearance is absent.  Returns amount per litre
# of v1 in the dose's amount unit.
mammillaryReference <- function(set, times, bolus = 0, rate = 0, tStop = Inf) {
  peripheral <- Filter(function(i) set[[paste0("cl", i)]] > 0, 2:3)
  n <- 1 + length(peripheral)
  K <- matrix(0, n, n)
  K[1, 1] <- -set$cl1 / set$v1
  for (j in seq_along(peripheral)) {
    i <- peripheral[j]
    q <- set[[paste0("cl", i)]]
    K[1, 1] <- K[1, 1] - q / set$v1
    K[1, j + 1] <- q / set[[paste0("v", i)]]
    K[j + 1, 1] <- q / set$v1
    K[j + 1, j + 1] <- -q / set[[paste0("v", i)]]
  }
  e <- eigen(K)
  mu <- Re(e$values); V <- Re(e$vectors); w <- solve(V)[, 1]
  vapply(times, function(t) {
    tau <- min(t, tStop)
    g <- bolus * exp(mu * t) + rate * (exp(mu * t) - exp(mu * (t - tau))) / mu
    sum(V[1, ] * g * w) / set$v1
  }, numeric(1))
}

# The plasma concentration after a first-order depot dose (F x dose absorbed
# at rate ka) into the same mammillary set, by convolving the depot's input
# with mammillaryReference()'s unit impulse response, for calibrated
# absorption rates (bupivacaine, ropivacaine, diazepam)
depotReference <- function(set, times, dose, ka, F = 1) {
  peripheral <- Filter(function(i) set[[paste0("cl", i)]] > 0, 2:3)
  n <- 1 + length(peripheral)
  K <- matrix(0, n, n)
  K[1, 1] <- -set$cl1 / set$v1
  for (j in seq_along(peripheral)) {
    i <- peripheral[j]
    q <- set[[paste0("cl", i)]]
    K[1, 1] <- K[1, 1] - q / set$v1
    K[1, j + 1] <- q / set[[paste0("v", i)]]
    K[j + 1, 1] <- q / set$v1
    K[j + 1, j + 1] <- -q / set[[paste0("v", i)]]
  }
  e <- eigen(K)
  mu <- Re(e$values); V <- Re(e$vectors); w <- solve(V)[, 1]
  coef <- V[1, ] * w / set$v1
  vapply(times, function(t) {
    F * dose * ka * sum(coef * (exp(mu * t) - exp(-ka * t)) / (ka + mu))
  }, numeric(1))
}

# The largest concentration depotReference() reaches, and when
depotPeakReference <- function(set, dose, ka, F = 1, upper = 1440) {
  o <- optimize(function(t) depotReference(set, t, dose, ka, F), c(0, upper),
                maximum = TRUE, tol = 1e-10)
  c(peak = o$objective, time = o$maximum)
}

# What the dose grid sends (input$doseGrid, inst/www/dose-grid.js), through
# the JSON Shiny reads it from: rows of four strings, the time format they
# were typed in, and the number of edits sent
doseGridInputValue <- function(rows, format = "minutes/relative", seq = 1) {
  json <- jsonlite::toJSON(list(rows = rows, timeFormat = format, seq = seq),
                           auto_unbox = TRUE, null = "null", na = "null")
  jsonlite::fromJSON(json, simplifyVector = FALSE)
}

# What a table grid sends (inst/www/table-grid.js): its rows, a checkbox as
# TRUE or FALSE, and the tag it was drawn with
tableGridInputValue <- function(rows, tag = NULL, seq = 1) {
  value <- list(rows = rows, seq = seq)
  if (!is.null(tag)) value$tag <- tag
  json <- jsonlite::toJSON(value, auto_unbox = TRUE, null = "null", na = "null")
  jsonlite::fromJSON(json, simplifyVector = FALSE)
}

# The fat-free-mass ratio of a man to the library's reference man (70 kg,
# 170 cm, 35 years), written out from Al-Sallami 2015's equation rather than
# taken from pkSizeFactors(), so a drug test can pin its switch-on scaling
# independently of the code under test.  Volumes scale by the ratio,
# clearances by its 0.75 power, and a model's own weight term sees 70 x the
# ratio (pkWeight).  (Claude Code, 2026-11-13.)
ffmRatioMaleIndependent <- function(weight, height, age) {
  ffmMale <- function(w, h, a) {
    bmi <- w / (h / 100)^2
    (0.88 + 0.12 / (1 + (a / 13.4)^(-12.7))) * 9270 * w / (6680 + 216 * bmi)
  }
  ffmMale(weight, height, age) / ffmMale(70, 170, 35)
}

# The size factors of a source cohort's typical patient, written out from
# Al-Sallami 2015's equation rather than taken from cohortSizeFactors(), so a
# drug test can check a model anchored at its cohort independently of the
# code under test (docs/weight-adjustment.md, *Anchoring at the source's
# cohort*): the geometric mean of the cohort's man and woman, weighted by
# their numbers, against the reference man; clearances on each sex's volume
# ratio ^ 0.75.  `cohort` is the list a drug file writes: weight, age, men,
# women, and height or bmi.  (Claude Code, 2026-11-18.)
cohortFactorsIndependent <- function(cohort) {
  ffm <- function(w, h, a, male) {
    bmi <- w / (h / 100)^2
    if (male) (0.88 + 0.12 / (1 + (a / 13.4)^(-12.7))) * 9270 * w / (6680 + 216 * bmi)
    else (1.11 - 0.11 / (1 + (a / 7.1)^(-1.1))) * 9270 * w / (8780 + 244 * bmi)
  }
  ref <- ffm(70, 170, 35, TRUE)
  groups <- if (!is.null(cohort$groups)) cohort$groups else list(cohort)
  lv <- 0; n <- 0
  for (g in groups) {
    h <- if (!is.null(g$height)) g$height else 100 * sqrt(g$weight / g$bmi)
    if (g$men > 0) lv <- lv + g$men * log(ffm(g$weight, h, g$age, TRUE) / ref)
    if (g$women > 0) lv <- lv + g$women * log(ffm(g$weight, h, g$age, FALSE) / ref)
    n <- n + g$men + g$women
  }
  list(volume = exp(lv / n), clearance = exp(0.75 * lv / n))
}

# The name of a directory as Shiny makes one for an upload: 24 hex digits,
# directly in tempdir() (FileUploadContext, shiny 1.14).  The paper review
# reads, and deletes, only a file in such a directory
# (paperReviewIsUploadPath()).
shinyUploadDirName <- function() {
  paste(sample(c(0:9, letters[1:6]), 24, replace = TRUE), collapse = "")
}


# The gas engine with every volume taken litre for litre, as it was until
# 2026-11-28 and as GasMan takes them: for tests of the circuit's algebra,
# whose numbers are in the engine's own litres (gasFreshGasExpansion()).
gasAsStated <- function(...) advanceClosedFormGas(..., volumeConversion = FALSE)

# The body simulateGases() gives a patient of this weight with nothing else
# said: GasMan's scaling with the 10% shunt under anesthesia (2026-11-28,
# R/endobronchial.R).  For a reference run of advanceClosedFormGas(), which
# handed no body runs GasMan's, without a shunt.
gasShuntBody <- function(weight = 70) gasBodyEndobronchial(getGasBody(weight))

# The full engine as the reference for the time until threshold (2026-11-28,
# the fourth piece of the gas engine expansion).  `d` is the dose table with
# the agent turned off and the fresh gas raised at `t`.  Until `t` the body is
# simulateGases()'s (the 10% shunt, the fresh gas adding its inspiratory share
# to the ventilation at the default I:E).  From `t` the ventilation row is the
# ventilation the washout runs at (gasWashoutVentilation(): what the least
# flow that stops rebreathing delivers, the setting / (1 - I/(I + E)), or
# what was being delivered where that is more, held to an end-tidal carbon
# dioxide of 35 mmHg), on a body that adds no fresh gas
# to it, so that the flush flow, whatever its size, changes nothing but the
# rebreathing.
gasFlushEngine <- function(d, t, weight, ..., ieRatio = GAS_IE_DEFAULT, flush = TRUE,
                           original = NULL) {
  before <- gasShuntBody(weight); before$ieRatio <- ieRatio
  # the circle's reservoir of exhaled gas, as simulateGases() gives the
  # app's circuit (gasCircleRows())
  if (GAS_CIRCLE_VOLUME > 0) before$circleVolume <- GAS_CIRCLE_VOLUME
  # ... and the oxygen stored in venous blood (R/arterialOxygen.R)
  before$oxygenStore <- TRUE
  # Without the flush the fresh gas is as it was, and so is the ventilation
  # it delivers (the rebreathing washout)
  if (!flush) return(advanceClosedFormGas(d, weight = weight, body = before, ...))
  after <- gasShuntBody(weight)
  after$circleVolume <- before$circleVolume
  after$oxygenStore <- TRUE
  set <- settingAt(d[d$Drug == "ventilation", , drop = FALSE], t)
  # The washout's ventilation by the rule (gasWashoutVentilation(),
  # 2026-12-02): what the least flow that stops rebreathing delivers, or
  # what the settings in force at `t` were delivering where that is more,
  # and no more than gives an end-tidal carbon dioxide of 35 mmHg.  Those
  # settings are read from `original`, the dose table before the agent was
  # turned off and the fresh gas raised (without it, from the rows before t)
  earlier <- if (!is.null(original)) original[original$Time <= t, c("Time", "Drug", "Dose"), drop = FALSE]
             else d[d$Time < t, , drop = FALSE]
  current <- if (nrow(earlier) == 0) NULL else
    gasSettingsAt(gasSplitSettings(earlier), t, GAS_DEAD_SPACE_FRACTION, gasPressureRatio(before),
                  gasFreshGasExpansion(before), gasInspiratoryFraction(before),
                  gasVapourAdds(before))$VA
  alveolar <- gasWashoutVentilation(set, GAS_DEAD_SPACE_FRACTION, before, current = current)
  d <- rbind(d, data.frame(Time = t, Drug = "ventilation",
                           Dose = alveolar / (1 - GAS_DEAD_SPACE_FRACTION),
                           stringsAsFactors = FALSE)[, names(d), drop = FALSE])
  advanceClosedFormGas(d, weight = weight, body = before,
                       bodySteps = list(time = c(0, t), body = list(before, after)), ...)
}

# A gas run at the ventilation as set, without the fresh gas's inspiratory
# share (gasInspiratoryFraction()), for a test of algebra that holds only then
gasAtSetVentilation <- function(code)
{
  testthat::with_mocked_bindings(code, gasInspiratoryFraction = function(body) 0)
}

# The circle's reservoir as n well-mixed volumes in series, for the measure of
# what one well-mixed box loses (Steven L. Shafer, 2026-12-01: "can we document
# how much accuracy we lose? I think it is trivial, but it would be worth
# saying that in the documentation").  One agent turned on at time 0 at
# constant settings, the engine's own system (gasSystemSoluble(), with the
# oxygen consumed and the carbon dioxide absorbed as gasWashout() takes them)
# with its single reservoir state replaced by n of Vr/n: the exhaled gas
# enters the first, the flow W passes from each to the next, and the
# rebreathed share and the vent draw from the last.  n = 1 is the engine's
# reservoir.  Exact, by matrix exponential.
gasCircleSeries <- function(n, flow, setting = 2, gas = "sevoflurane", ventilation = 6,
                            weight = 70, age = 40, times = seq(0, 60, by = 0.05)) {
  d <- data.frame(Drug = c("oxygen", gas, "ventilation"), Time = 0, Dose = c(flow, setting, ventilation))
  sim <- simulateGases(d, weight = weight, age = age, maximum = 1)
  body <- sim$body
  s <- gasSettingsAt(gasSplitSettings(d), 0, sim$deadSpace, gasPressureRatio(body),
                     gasFreshGasExpansion(body), gasInspiratoryFraction(body),
                     gasVapourAdds(body))
  VO2 <- gasOxygenUptake(body) / gasLungPressureRatio(body)
  rq <- gasRespiratoryQuotient(body)
  u <- VO2 * (1 - rq); cE <- min(rq * VO2 / s$MV, GAS_MAX_EXHALED_CO2)
  props <- gasPropertiesOf(body); props <- props[props$gas == gas, ]
  sys <- gasSystemSoluble(props, body, s$Q, s$VA, sim$Qco, Ffgf = setting, totUptake = u,
                          circuit = "ideal", MV = s$MV, cE = cE)
  bl <- gasCircuitBlend(s$Q, s$VA, s$MV, "ideal", u, cE, parts = TRUE)
  Vr <- gasCircleVolume(body)
  A1 <- sys$A; b1 <- sys$b; m <- nrow(A1); r <- m
  through <- A1[r, r] * Vr + bl$W          # VD x the reservoir's share of the inspired gas
  N <- m - 1 + n
  A <- matrix(0, N, N); b <- numeric(N)
  A[1:(m-1), 1:(m-1)] <- A1[1:(m-1), 1:(m-1)]; b[1:(m-1)] <- b1[1:(m-1)]
  box <- (m - 1) + seq_len(n); last <- box[n]; v <- Vr / n
  A[2, last] <- A1[2, r]
  A[box[1], 2] <- A1[r, 2] * Vr / v
  b[box[1]] <- b1[r] * Vr / v
  A[box[1], last] <- A[box[1], last] + through / v
  A[box[1], box[1]] <- A[box[1], box[1]] - bl$W / v
  for (j in seq_len(n)[-1]) { A[box[j], box[j-1]] <- bl$W / v; A[box[j], box[j]] <- -bl$W / v }
  M <- rbind(cbind(A, b), 0)
  dt <- diff(times)[1]; P <- expmPade(M * dt)
  x <- c(numeric(N), 1); out <- matrix(0, length(times), N)
  for (i in seq_along(times)[-1]) { x <- as.vector(P %*% x); out[i, ] <- x[1:N] }
  h <- gasHumidityRatio(body)
  list(time = times, endTidal = out[, 2], brain = out[, 3],
       inspired = sys$fresh * setting * h + sys$reservoir * out[, last] + sys$alveolar * out[, 2],
       rebreathed = sys$reservoir, tau = Vr / bl$W)
}

# The total fresh gas a vaporizer set to `percent` makes of the flowmeters'
# `flow`: it adds its vapour to the carrier, so the flow leaving it is the
# flowmeters' over the carrier's share (gasSettingsAt(vapourAdds = TRUE),
# since 2026-12-02; sea level, where the setting is the fraction of the gas)
gasWithVapour <- function(flow, percent)
  flow / (1 - percent / 100)

# The Physiology panel's controls set and then applied, as a physiology event
# at `time` (R/physiologyApply.R; Shafer, 2026-12-04: the controls only stage
# a change, and nothing reaches the simulation until Apply).  In testServer().
applyPhysiologyInputs <- function(session, ..., time = "0") {
  session$setInputs(...)
  pressed <- session$input$physiologyApply
  session$setInputs(physiologyTime = time,
                    physiologyApply = if (is.null(pressed)) 1 else pressed + 1)
}

# A deployment that can send mail.  Export's email and Single Paper Review's
# count of the month's reviews are withdrawn where it cannot (emailAvailable(),
# R/config-environment.R), and the Send observer refuses before it reaches the
# checks a UI test is making, so a test that exercises Email Slide has to be a
# deployment that has mail rather than DEFAULT_CONFIG, which has none.
configWithMail <- function(...) {
  modifyList(DEFAULT_CONFIG,
             modifyList(list(email_username = "app@example.org",
                             email_password = "pw"), list(...)))
}

# --- inst/www/app.js, in Node -----------------------------------------------
# For the tests of what the page itself does (test-session-restore.R,
# test-plot-width.R).  Written for the first of them, 2026-12-08, and moved
# here unchanged on 2026-12-29 when the second needed it.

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


# ---------------------------------------------------------------------------
# Caffeine's stated figures, recomputed from the model
#
# test-caffeine-retirement-review.R holds the figures stated in
# R/drugs_caffeine.R's header and in inst/app-help/drugs/caffeine.md to what
# the model actually gives, so that a model change reddens the prose that
# describes it.  It lives here, as applyPhysiologyInputs() does, because
# AGENTS.md names it and test-agent-docs.R scans R/, data-raw/ and
# tests/testthat/helper*.R for the functions the orientation names.
# ---------------------------------------------------------------------------

# Blanchard and Sawers' own men, and their measurements: the comparison both
# the header and the help page make.  Their heights are not printed, so 180 cm
# is this file's reading, as the header says.
BLANCHARD <- list(weight = 79.5, height = 180, age = 21.8, sex = "male",
                  dosePerKg = 5, areaIV = 4214, areaPO = 4188, peakPO = 10.0)

caffeineStatedFigures <- function()
{
  b <- BLANCHARD
  dose <- b$dosePerKg * b$weight
  s <- caffeine(b$weight, b$height, b$age, b$sex)$PK$default
  k <- s$cl1 / s$v1
  ka <- s$ka_PO
  Fo <- s$bioavailability_PO

  # the oral peak, analytically: the model's own peak, not a grid sample
  tmax <- log(ka / k) / (ka - k)
  cmax <- (Fo * dose / s$v1) * ka / (ka - k) * (exp(-k * tmax) - exp(-ka * tmax))

  # the areas.  An oral dose delivers F x dose; an intravenous one all of it,
  # and the infusion's length does not change the area.
  areaPO <- Fo * dose / s$cl1
  areaIV <- dose / s$cl1

  # Csajka's own oral fit, one compartment on the apparent parameters this
  # file records and does not use
  kc <- CAFFEINE_CSAJKA_CL_F / CAFFEINE_CSAJKA_V_F
  tc <- log(0.064 / kc) / (0.064 - kc)
  csajkaPeak <- (dose / CAFFEINE_CSAJKA_V_F) * exp(-kc * tc)
  csajkaArea <- dose / CAFFEINE_CSAJKA_CL_F

  list(
    peakRatio       = cmax / b$peakPO,
    csajkaPeakRatio = csajkaPeak / b$peakPO,
    areaRatioPO     = areaPO / b$areaPO,
    csajkaAreaRatio = csajkaArea / b$areaPO,
    areaRatioIV     = areaIV / b$areaIV,
    shortfallPO     = 1 - areaPO / b$areaPO,
    shortfallIV     = 1 - areaIV / b$areaIV,
    tmax = tmax, cmax = cmax, areaPO = areaPO, areaIV = areaIV)
}
