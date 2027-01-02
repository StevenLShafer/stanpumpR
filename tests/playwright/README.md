# The grids' browser suite

What the app's grids must do, driven in headless Chromium the way a user
drives them (clicks, keys, the clipboard), and checked on the screen and on
the server:

- `dose-grid.test.js`: the main dose table, the dose grid
  (`inst/www/dose-grid.js`, `R/dose-grid.R`), checked on the screen and in the
  server's draft;
- `table-grid.test.js`: the dialogs' grids, the table grid
  (`inst/www/table-grid.js`, `R/table-grid.R`), checked in what the grid sends
  and in what each dialog's Apply writes.

Four more files are not about the grids and run with them:
`back-navigation.test.js`, the browser's Back into the app;
`help-return.test.js`, the Help tab and back, where the plot must be as it
was, with nothing said in its place (the plot measures 0 while it
is hidden, `watchPlotWidth()` in `inst/www/app.js`);
`plot-width.test.js`, where the width the page sends the server is the width
the plot's image is drawn at, and not the wider card's around it, which it
was until 2027-01-02 and which cut the ends off the name beside a narrow
plot; and
`schedule-reopen.test.js`, Suggest a schedule opened a second time, where
every frame from the click on is read and none may show the form or the
result of the dialog's last showing (a browser draws an output it is handed
again with the last value it was sent, which no server test can see;
`R/tdm-schedule-server.R`).

One file is about another app of the package, TDMEngineR, and starts it for
itself on port 7401 (`STANPUMPR_TDM_URL` names one already running):
`tdm-drug-link.test.js`, the drug link, `?drug=<name>` in the page's address.
The page served is always TDMEngineR's own and the server puts the drug's
edition in its place once the browser has connected, so every frame from the
first is read and none may show TDMEngineR's own page on the way
(`tdmEngineAppServer()` in `R/tdmEngineApp.R`).

It was written against the rhandsontable grid first, so that its replacement
was held to the same bar; rhandsontable was removed on 2026-11-06
(`docs/grid-replacement.md` keeps what it failed).

## Running it

Chromium and Playwright must be installed, `require('playwright')` must work,
and R must be able to `pkgload::load_all()` the package.

```bash
node tests/playwright/run.js
```

```bash
node tests/playwright/run.js table-grid.test.js
```

`run.js` starts the app in Shiny's test mode (`options(shiny.testmode = TRUE)`)
on port 7400, runs the test files with `node --test`, and stops the app. A
full run takes about 7 minutes.

To test an app that is already running, set `STANPUMPR_URL` and run a test
file directly:

```bash
STANPUMPR_URL=http://127.0.0.1:7311/ node --test --test-concurrency=1 tests/playwright/dose-grid.test.js
```

`STANPUMPR_BROWSER` chooses the browser: `chromium` (the default), `firefox`
or `webkit`. Off Chromium the clipboard is opened by preference rather than
by permission, and the two slow-link cases are skipped (they emulate the
link through CDP). All three pass (2026-11-08; `docs/grid-replacement.md`,
"Other engines, a phone, and the review of the fixes").

`RSCRIPT` names the R binary and `STANPUMPR_RSCRIPT_ARGS` adds arguments
(`--no-init-file` skips the project's `.Rprofile`, and with it renv).

## On a phone

`phone.test.js` is a smaller suite for the dose grid on a phone: a tap
instead of a click, a value committed by tapping the next cell, the drug
list chosen by tap, a tap on Units that reaches its list, Apply, and the
bookmark. The Units list that opens is the system's own, which Playwright
cannot drive, so the case checks that the tap is not suppressed and then
chooses the unit as the list would (`selectOption()`); it does not open or
use the system's picker. On a phone the dose table's sidebar starts
collapsed, so each case opens it with its toggle, as a user does.

Its last two cases are the case kept in the browser (`R/session-restore.R`):
the app opened again at its bare address offers the last visit's case in a
card over the page, and the cases tap **Restore this case** (the table
comes back, with no startup menu) and **Start fresh** (the case is
forgotten and the startup menu underneath works). Every other case starts
as a first visit: the suite has one page for the whole file, so before each
case it forgets the case the one before left (`forgetKeptCase()`), by going
to a page of the app's own origin that starts no session and clearing the
entry there. Until 2026-12-29 nothing did, and from the second case on the
offer lay over the startup menu's **Start**, so seven of the eight cases
timed out.

Asked for by name it runs as an iPhone 15 in Playwright's WebKit, so WebKit
must be installed (`npx playwright install webkit`) as well as Chromium, or
with `STANPUMPR_PHONE=android` as a Pixel 7 in Chromium. With no file named,
`run.js` runs it with the rest as the Android phone, which needs no second
browser: a suite that is run only when asked for goes stale unseen, as this
one did.

```bash
node tests/playwright/run.js phone.test.js
```

```bash
STANPUMPR_PHONE=android node tests/playwright/run.js phone.test.js
```

It was first written to run on real phones through BrowserStack Automate
(2026-11-09 to 2026-11-10; `docs/grid-replacement.md`, "Real phones on
BrowserStack"), which was removed on 2026-11-13, and it keeps to the
stricter limits Playwright had there on a real iPhone: one browser context
and one page, so each case loads the app afresh; no `page.$$eval()`, no
`pageerror` event, no clipboard; the server's state read with a
synchronous request; text put into a cell with `locator.fill()` and
committed by tapping the next cell (Enter is the desktop suite's); and the
bookmark case reloading from inside the page (`location.reload()`).

## How it works

- `harness.js` starts the app, opens a session with the startup menu's
  default drugs ticked, and reads the server's state through
  `exportTestValues()` in `R/app_server.R` (the draft, the committed table,
  its time format, the undo state, the events, and each drug's threshold and
  colour), which exists only in test mode.
- `adapters/native.js` is the dose grid's DOM: how to find a cell, read the
  rows, open the row menu.
- After every case the session must still be connected: an error in an
  observer ends it. The dialogs' cases also require a page without script
  errors.
- Every case that changes a row of the dose table checks it twice, on the
  screen and in the server's draft (`holds()` in `dose-grid.test.js`).
- A case one grid is known to fail can be listed in `KNOWN_GAP` at the top of
  `dose-grid.test.js`, with the reason; it is then reported as a todo. None is
  listed today.
- A case with options is written `gt(name, { timeout }, fn)`: `gt()` takes
  the options before the function, as `test()` does.
- The Working cover (`inst/www/app.js`) is raised by `coverPage()` and
  lowered by `uncoverPage()` in `harness.js`, which raise the `shiny:busy`
  and `shiny:idle` events Shiny raises for the server's busy and idle
  messages, the only ones the cover reads. The server itself is not held
  busy, so anything the page sends under the cover is answered at once and
  takes the cover down: `coverPage()` says whether it stayed up. It first
  waits until the server has sent nothing for 2 s (`quiet()`): a debounce
  still pending from the case's setup (the longest is 1 s) runs on the
  server under the cover with nothing sent from the page, and its idle took
  the cover down in two or three of every three runs until 2026-12-12.

The R tests (`test-dose-grid.R`, `test-table-grid.R`, and the dialogs'
handlers in `test-ui-adversarial-review.R` and `test-time-units-server.R`)
check the server's side with forged values; this suite runs the grids in a
real browser against the real server.
