# Security hardening

How stanpumpR treats what it is given: a link, a value from the browser, a
table, an uploaded file, a stored case, a message from another window, an
HTTP request, a pull request's code. The steps are listed in the order a
request meets them, each with the file that does it and the test that holds
it.

Until this page was written (2026-12-28) the steps were described only where
each was built: in paragraphs of `AGENTS.md`, in the headers of the code, and
in the tests written for each audit. This page gathers them. It adds no rule
of its own.

**The code and its tests are the authority.** This page is an index with a
sentence or two on each step. A limit is named by its constant so that the
number is read from `R/constants.R`, never from here. `test-agent-docs.R`
holds this page to the code: every function written as `name()` must be
defined, and every repository path must exist. A rename that leaves either
pointing at nothing fails that test. A constant's name is not checked, so a
renamed constant has to be changed here by hand.

**A step that changes is changed here in the same pull request.**

## What stanpumpR is, for this purpose

A Shiny app that simulates drug concentrations. It has no accounts and no
logins, and it keeps no case on the server. A case lives in the page and in
its address: the bookmark link carries the patient's covariates, the doses
and the settings. Two more apps of the same package, GasEngineR and
TDMEngineR, are built on the same code. A set of HTTP APIs is served
separately (section 4).

So the things worth protecting are these:

- **The server process.** One R process serves many sessions, one at a
  time. An input that stops it, or holds it for minutes, reaches every
  session on that worker.
- **The person who opens a link.** A link is sent from one person to
  another. What it carries must not become script in the receiver's page,
  and must not be read as a different case from the one that was sent (a
  unit swapped for a default can be a thousandfold dose error).
- **What a user gives the program.** A case's covariates, an email address,
  and above all a manuscript under peer review.
- **The credentials of the deployment.** The hosting tokens, the mail
  password and the Anthropic key.

## 1. What is untrusted

Everything that arrives from outside the server's own code. Each line names
where it is read.

| What arrives | Why it cannot be trusted | Read by |
|---|---|---|
| A bookmark link | Anyone can write a query string and send it | `R/bookmark-restore.R`, `R/app_ui.R` |
| A deep link (`?scenario=`, `?help=`, `?debug=`) | The same | `deepLinkFromQuery()`, `debugLevel()` |
| Any input value | A page can send any value for any input with `Shiny.setInputValue`, whatever its controls allow | each reader, section 2.3 |
| A table from a grid | The browser's own checks can be bypassed | `doseGridValue()`, `tableGridRead()` |
| A case kept in the browser's storage | Any script of the origin, or the user, can write it | `inst/www/app.js`, `R/session-restore.R` |
| The deployment notice the page fetches | It comes from another host | `inst/www/app.js` |
| An uploaded file, and the path the browser names for it | The path is an input like any other | `paperReviewIsUploadPath()` |
| The model's reply in Single Paper Review | Its shape is asked for, not enforced | `paperReviewConform()` |
| A message from another window | Any window can post one | `inst/www/viewer-launch.js`, `tools/viewer/src/player.js` |
| A run file opened in the Visualizer | It is a file from anywhere | `runProblem()` |
| A case passed between stanpumpR and GasEngineR | It is a link | `gasLiveFromLink()` |
| An HTTP API request | It comes from the network | section 4 |
| A pull request's code | It runs in the build | section 5 |

Reviews by other tools are untrusted in a different sense: a finding is a
lead to reproduce, never a fact (`AGENTS.md`, *Adversarial review by another
LLM*).

## 2. The steps, in the order a request meets them

### 2.1 The page that is served

`R/app_ui.R`.

1. **A content security policy**, as a `meta` tag: everything from the
   page's own origin (images and fonts may also be inline data), no plugins
   (`object-src 'none'`), no change of base address, no form posted
   elsewhere (`form-action 'self'`), and connections only to the page's own
   origin. Where a deployment notice is polled, the one origin that setting
   names is added and nothing else (`deployNoticeOrigin()`).
2. **The referrer is kept to the page's own origin** (`referrer` meta,
   `same-origin`): a bookmark's address carries the patient's covariates and
   must not reach another site as the Referer.
3. **The inline script cannot be closed by a value.** The drug table is
   written into the page as JSON with every `<` written as `\u003c`, so a
   library value of `</script>` stays text.
4. **The page is built from its address and nothing else.** The browser's
   own restore of form fields is off on every control
   (`withoutFormRestore()`), so Back rebuilds the page from the bookmark
   rather than from values the browser kept.
5. **A link that opens another site in a new tab** carries `noopener` or
   `noreferrer`, so the page it opens gets no handle on this one.

The policy allows inline script and `eval`, which Shiny's widgets need. It
therefore does **not** stop a script that reaches the page as markup. What
stops that is the rule the steps below keep: text from outside is written
into the page as text, never as markup. See section 6 for what the policy
cannot do.

Tests: `test-security-app-hardening.R` (the policy's directives, the
referrer, the inline script, the notice's one origin),
`test-back-navigation.R`, `tests/playwright/back-navigation.test.js`.

### 2.2 A link that restores a case

A bookmark is the address bar's query string, so anyone can write one. From
the external audit of 2026-11-02, each finding reproduced in a headless
browser. `R/bookmark-restore.R`, with its history in that file's header.

1. **Is it a bookmark at all?** `isBookmarkQuery()` on the request, and
   `isBookmarkRestore()` in the session, which needs the dose table to be a
   list. `?debug=1` alone restores nothing.
2. **A link the page cannot be built from is answered with HTTP 400.** Every
   Shiny input restores itself as the page is built
   (`shiny::restoreInput()`), and a list or a vector where one value belongs
   stopped the build with a bare HTTP 500. Such a link now gets a page that
   says so and offers the plain app (`unreadableLinkResponse()`). The text
   inputs are read first (`restoredTextReadable()`), because a text area
   fails only after the page function has returned. Only a request that
   restores a bookmark is caught, so a fault in the plain page is never
   disguised as a bad link.
3. **The values the page reads for itself** go through `asScalarNumeric()`
   and `asScalarString()`: one value or nothing.
4. **The dose table and the event table are rebuilt** before anything draws
   them (`restoredDoseTable()`, `restoredEventTable()`). A cell the grid
   would not accept is **blanked, never replaced**. The rows are capped, an
   unknown drug or event empties its row, and the app says that something
   was dropped.
5. **The link's inputs are checked again on a host that withholds the query
   string from the page build** (Posit Connect Cloud), where step 2 does not
   run. `restoredInputValues()` sends each control one ordinary value or
   nothing, strings cut at `MAX_BOOKMARK_INPUT_CHARS`, and a control that
   takes several values is held to its own choices
   (`bookmarkMultipleInputs()`).
6. **The Drug Library's edits** are applied first and held to the dialog's
   own rules drug by drug (`restoredDrugLibrary()`, `drugLibraryProblems()`).
   A drug whose row breaks a rule opens with its standard entry and the app
   says so. The new units a link may add are capped in total
   (`DRUG_LIBRARY_MAX_NEW_UNITS`), each new unit being simulated once.
7. **Everything else a link carries has a reader of its own**: thresholds
   entry by entry (`linkNumbers()`), measured concentrations
   (`restoredBayesObservations()`), physiology events only through
   `physiologyEventDecode()` and `physiologyEventsProblem()`, and a choice
   only if it is one of the control's own (`choiceOf()`).
8. **Deep links** are held to the scenario list and the help page registry
   (`deepLinkFromQuery()`). `?debug=` and the profiler box are read as a
   number or nothing (`debugLevel()`, `profileCode()`).
9. **A link is not longer than the host accepts.** Past
   `MAX_BOOKMARK_URL_CHARS` the address bar is left at the plain address and
   the app says so.
10. **Some inputs never travel in a link**: the email fields, the staged
    Physiology controls, a Visualizer click and every Single Paper Review
    input (`bookmarksToExclude` in `R/app_globals.R`, and the exclusion in
    `app_server()`).

Tests: `test-security-app-hardening.R`, `test-bookmark-input-restore.R`,
`test-deep-links.R`, `test-ui-audit-carbon.R`, `test-ui-audit-carbon4.R`,
`test-coderabbit-730.R`.

### 2.3 Every value the browser sends

A forged message can carry what no control sends. The rule is that **a value
is checked where it is read**, and a refusal is said to the user.

1. **One value or nothing.** A value no control sends is read with
   `asScalarNumeric()`, `asScalarString()`, `validateEntry()` or
   `plotEvent()`. A click that names a drug is held to a drug that can be
   clicked now (`clickedDrug()`). A slider or box with a range of its own has
   a reader that holds it there (`shuntFromInput()`, `ieRatioFromInput()`,
   `tdmScheduleMissCost()` and their kin).
2. **A dose and a time are refused where they are typed**, by the same rule
   in R and in the browser (`validateDose()`, `validateTime()`; R's in
   `R/validate-input.R`, the browser's in `inst/www/grid-funs.js`), held to
   `MAX_DOSE_VALUE` and `MAX_TIME_STRING_LENGTH`. The tests hold the two
   implementations to each other.
3. **A handler never stops on what it read.** A dialog's Apply or OK
   handler checks what it read and says what is wrong with a notification,
   the dialog left open. An observer that simulates for itself asks
   `simulationBlocked()` first and catches what its work raises, so an error
   is said and the session carries on.
4. **Every table a button writes goes through one door**
   (`commitDoseTable()`, then `doseTableWithinLimit()`), so no path takes a
   table past its row limit.
5. **A lookup keyed by typed text has no prototype** (`constructor` typed as
   a drug name once blanked a row), and the help search reads one string of
   at most `HELP_SEARCH_MAX_CHARS`.
6. **A control that exists only for testing is registered only where it is
   switched on** (`selfTestServer()`), so a forged input does nothing in
   production.

Tests: `test-ui-adversarial-review.R`, `test-ui-keyboard-crashes.R`,
`test-ui-audit-carbon.R`, `test-ui-audit-carbon3-inputs.R`,
`test-self-test.R`.

### 2.4 Tables: the grids

`R/dose-grid.R`, `R/table-grid.R`, `inst/www/dose-grid.js`,
`inst/www/table-grid.js`; the history is `docs/grid-replacement.md`.

1. **The grids are stanpumpR's own code.** rhandsontable was replaced
   (decided 2026-11-06): it was frozen on Handsontable 6.2.2, which has
   published advisories. The audit of 2026-11-02 found no script running from a
   hostile cell there, but what a frozen library is handed should be what a
   user could have typed.
2. **A grid's value is rebuilt on the server.** The dose grid's goes through
   `doseGridValue()` and `doseGridAccepted()`, which applies
   `restoredDoseTable()`: the bookmark's rule, on every edit.
3. **A dialog's grid guarantees shape and nothing more.** `tableGridRead()`
   makes every cell one string and never errors. So each handler keeps its
   grid's limits itself: a cut table is refused (`tableGridTruncated()`), a
   grid drawn for another drug is ignored (`tableGridTag()`), ticked rows
   are read with `tickedRows()`, and the row limits, the offered units and
   the threshold ceiling are checked again.
4. **The whole dose table is validated before it is simulated**
   (`validateDoseTableInput()`).

Tests: `test-dose-grid.R`, `test-table-grid.R`, `tests/playwright/` (the
grids driven in a browser).

### 2.5 Work a request can cause

A worker runs one session's R at a time, so one long computation is a denial
of service to every session on that worker. Each limit is checked before the
work starts where it can be.

- What the scheduled doses expand to over the plot: `MAX_SCHEDULED_DOSES`
  (`scheduledDoseCount()`).
- The plot's size on the device: `maxPlotDevicePixels()`.
- The rows of the dose and event tables: `MAX_DOSE_ROWS`, `MAX_EVENT_ROWS`.
- The Bayesian update: `BAYES_MAX_SECONDS` for all drugs together, and no
  level simulated past the plot or `BAYES_MAX_TIME`
  (`bayesianHorizonProblem()`). A level typed at an enormous time once held a
  worker.
- The mail send: bounded attempts and timeouts (`EMAIL_SMTP_ATTEMPTS`,
  `EMAIL_SMTP_CONNECT_TIMEOUT`, `EMAIL_SMTP_TIMEOUT`), because a stalled send
  holds the one R thread.
- An error that stops the simulation or the plot is said in the plot area
  (`plotMessage()`), where it once left a blank plot.

Tests: `test-ui-robustness.R`, `test-ui-audit-carbon.R`.

### 2.6 What the page keeps, and what it fetches

`R/session-restore.R` and the end of `inst/www/app.js`.

1. **Nothing of a case is kept on the server.** The case kept for a reload
   is in the browser's own storage.
2. **Restoring a kept case is a navigation to its bookmark**, so it runs
   every step of 2.2. There is deliberately no second way to load a case.
3. **A kept address is used only to reach this page's own address**
   (`caseOwnUrl()`, compared as text and never parsed), a stored label is a
   string cut to `CASE_LABEL_MAX` or nothing, and another app's entry on the
   same origin is neither read nor removed.
4. **The deployment notice** is fetched only where a setting names its
   address, only over https, and only from the one origin the policy was
   widened for (`deployNoticeUrl()`). The request carries no credentials and
   no referrer. What comes back is checked for shape, its note is cut to
   `DEPLOY_NOTICE_NOTE_MAX` and written as text, and a time too far ahead is
   not believed.

Tests: `test-session-restore.R` (the R rules, and the page's half run in
Node against a stub of the browser).

### 2.7 Uploaded files: Single Paper Review

Confidentiality is the design: the tab is used on manuscripts under peer
review. `docs/paper-review-privacy.md` is the full account.

1. **Only a file Shiny's own upload wrote is read**
   (`paperReviewIsUploadPath()`). The path is the browser's input. Until
   2026-11-14 a page that had uploaded nothing could make the server read
   and delete any file it could reach.
2. **An upload is read into memory and deleted** (`paperReviewReadUpload()`),
   the manuscript is dropped once extracted, and a file that would pass the
   size limit is deleted unread.
3. **Nothing is held on the server**: no manuscript, extraction or review
   outlives its session, and no cache or queue of reviews exists. Nothing of
   a review is logged.
4. **A user's own key** is taken only if it has the key's form
   (`paperReviewOwnKey()`), is held only in the session's input, and is
   never counted.
5. **The operator's key is rationed** (`paperReviewSharedKeyAdmit()`), and a
   count that cannot be read refuses the key.
6. **The reply is untrusted shape.** Every field is conformed to the schema
   (`paperReviewValidate()`, `paperReviewConform()`), and each check runs on
   its own, so a bad field costs a finding and not the review.
7. **The Word report leaves nothing behind** in the temporary directory
   (`paperReviewDocxWrite()`).

Tests: the `test-paper-review-*.R` files, `test-ui-audit-carbon4-paperreview-api.R`.

### 2.8 Mail: Export

`R/sendSlide.R`, `R/email-link.R`, `R/email-limits.R`.

1. **Three limits**: per session (`EMAIL_SESSION_LIMIT`), per worker
   (`EMAIL_WORKER_LIMIT_PER_HOUR`) and per recipient
   (`EMAIL_RECIPIENT_LIMIT_PER_HOUR`). The last counts mailboxes, not
   spellings (`emailAddressKey()`), and a send that fails before the mail
   server is asked is given back (`forgetEmailSend()`). The counts live in
   memory only.
2. **The email carries no comment, and its form has no free-text field.**
   An email is the one place where stanpumpR itself sends what a user typed
   to a third party, from its own account. Until 2026-12-30 the form had a
   comment box, sent in the body behind a ticked "no protected health
   information" box, whose attestation was kept on the server. A tick stops
   a mistake, not somebody who means it: a patient's identity typed, the box
   ticked, and stanpumpR's own email forwarded to the patient (Richard
   Epstein's point; removed on Steven L. Shafer's decision of that day). The
   box, the tick and the attestation are gone, nothing in `app_server()`
   reads either input, and `generateBodyText()` has no argument to carry
   one. Both names stay in `bookmarksToExclude`: a bookmark carries every
   input the browser sent, and the email links to it, so without them a
   comment forged under the old name travelled in the emailed link. What the
   body says of the patient is the age (held to `MAX_AGE` on the server
   too), the sex, the weight and the height.
3. **The body is not given the recipient's address.** Until 2026-12-30 it
   greeted the recipient by it ("Dear name at domain:"), and an address is
   letters, digits and separators of the sender's choosing
   (`isEmailValid()`). `generateBodyText()` and `generateEmail()` take no
   `recipient`; the address is in the To: line and nowhere else.
4. **The email's link is not the session's bookmark** (`emailLink()`).
   A bookmark is two things the sender's browser supplies. Its address is
   the browser's own report of where the page is (`session$clientData`),
   which a page can send as anything: reproduced in a browser on
   2026-12-30, two messages made the session's link open at another site,
   with words of the sender's in its path. And its inputs are whatever the
   browser sent: a name the page never had, a sentence where a number goes.
   So the email's link is built from what the server can vouch for:
   - the address is the `public_url` setting (`emailLinkBase()`; the public
     app's by default, held to the shape of a plain web address, https
     unless it is the machine itself, since the case travels in the link;
     set to `none` the email has no link), never the browser's report;
   - an input is kept only where the page has a control of that name
     (`pageControls()`, read off the page as written, so a new control
     joins by itself) and the value is one that control can hold: a number,
     a tick, one of its own choices, and for the Procedure start, the one
     text box a link restores, a time of day;
   - a saved value is kept only where it is one `onBookmark()` writes and
     the reader that reopens a link accepts it whole (`restoredDoseTable()`,
     `restoredEventTable()`, `restoredBayesObservations()`,
     `restoredDrugLibrary()` and their kin). One of them was not checked
     where it is stored: a measured level's drug is a grid's cell.
   A part is kept as written or left out, never rewritten; without its dose
   table a link reopens no case, so the email then carries the plain
   address, and so does one whose link at the configured address would be
   longer than the server opens (`MAX_BOOKMARK_URL_CHARS`: the session's
   bookmark is held to that length at its own address, which may be the
   shorter). The email says which it has (`emailLinkHasCase()`): it promises
   a reload only beside a link that carries the case. The address bar, the
   kept case and Reload this case are the
   sender's own browser showing the sender's own session, and are not
   changed.
5. **The recipient is never logged.**
6. **The mail credential exists only in production.** A pull request's
   preview has none.

Tests: `test-email-link.R`, `test-security-app-hardening.R`,
`test-export.R`, `test-sendSlide.R`, `test-email-available.R`.

### 2.9 The Visualizer and its windows

`R/viewerRun.R`, `inst/www/viewer-launch.js`, `tools/viewer/src/`.

1. **A run goes only to the window that asked for it.** Each click carries a
   token, in the pop-up's address, its ready message and the server's
   answer, so an earlier click's run is dropped.
2. **A window takes messages only from its own origin and from the window it
   expects**: the pop-up from the page that opened it, a companion from its
   hub, a hub from the companions it opened.
3. **A run file is checked before it is shown** (`runProblem()`): one that
   cannot be drawn is refused with a reason rather than throwing.
4. **The drug to draw is held to a drug the app can draw now**, and a
   Visualizer click is never saved in a link.

Tests: `test-viewer.R`, `test-ui-audit-carbon3-viewer.R`,
`tools/viewer/tests/viewer-injection.test.mjs`,
`tools/viewer/tests/viewer-companions.test.mjs`.

### 2.10 The standalone apps

- **GasEngineR** opens a case from a link or from the tab's storage, both
  untrusted (`gasLiveFromLink()`): the dose table through
  `restoredDoseTable()`, the events through `physiologyEventDecode()`, the
  patient held to `GAS_LIVE_PATIENT_LIMITS`, every setting to
  `GAS_LIVE_SETTING_MAX`, and the rows and events capped
  (`GAS_LIVE_MAX_ROWS`, `PHYSIOLOGY_EVENT_MAX`). A setting from the machine
  screen is held to the same limits on the server.
- **TDMEngineR** reads its grids with `tableGridRead()` and its fields with
  `asScalarString()` and `validateTime()`, as stanpumpR's dialogs do.
- **TDMEngineR's drug link**, `?drug=<name>` in the page's address, opens the
  page for one drug. The name is whatever somebody put in an address, and the
  server reads it from what the browser reports of the address
  (`tdmEngineLinkAsked()`):
  - one query string of at most `TDM_LINK_SEARCH_MAX` bytes, read pair by
    pair, each pair cut at its first `=` and each piece decoded on its own
    (`tdmEngineLinkDecode()`). The drug's pair is the one whose decoded name
    is the parameter's. The name given once, a value that decodes to valid
    UTF-8 and has no `=` of its own: anything else is unreadable, and a piece
    that cannot be decoded (an encoded NUL) does not reach an error;
  - the address is not handed whole to `shiny::parseQueryString()`. That
    reader cuts a pair at every `=` and keeps the piece after the first, so
    `?drug=warfarin=tacrolimus` came back as warfarin and opened its page;
    and it fails as a whole on one piece it cannot decode, after which
    whether a drug was named had to be guessed (Devin's and CodeRabbit's
    reviews of PR 1502);
  - the drug is the name itself or the one that differs only in capitals,
    among the drugs the page already offers (`tdmEngineLinkMatch()`). A near
    name is offered as a link and never opened: a page for another drug than
    the one asked for is the failure a link must not have;
  - the name is shown back only where it has the shape of a library name,
    letters and digits and at most `TDM_LINK_NAME_MAX` of them
    (`tdmEngineLinkNameShaped()`), and then as text. So a link cannot put a
    sentence of its sender's on the page, nor markup;
  - a fault anywhere in reading it leaves TDMEngineR's own page
    (`tdmEngineAppServer()`); it cannot end the session;
  - what it opens is an edition the code makes (`tdmEngineLinkEdition()`):
    the link chooses which of the page's own drugs, and nothing else about
    the page. The server then reads that edition and no input for the drug.
- **AmiodaroneR** is that page with one drug (`tdmEngineEdition()`), so it
  reads everything the same way. Its drug comes from the edition and never
  from an input, the page having no control for it; an example is loaded
  only by an id from the edition's own list; and the longer history it
  allows is a constant of its code, held to `BAYES_LONGEST_LIMIT`
  (`bayesianLongest()`), never a number from the browser.
- **Which app runs** is chosen by an environment variable read before any
  setting (`run_selected_app()`), and an unknown value runs stanpumpR and
  says so on the log.

Tests: `test-gas-engine-link.R`, `test-gas-engine-live.R`,
`test-standalone-apps.R`, `test-amiodarone-app.R`, `test-tdm-drug-link.R`,
and in a browser `tests/playwright/tdm-drug-link.test.js`.

### 2.11 What is written out

1. **The log.** A table goes to the server's log as its size only, and in
   full only to the session's own debug panel (`outputComments()`).
2. **Files a spreadsheet opens.** The API's CSV quotes a text cell that a
   spreadsheet would read as a formula (`apiCsv()`). The workbook needs no
   such guard: its cells are written as text, not formulas, which the
   repository audit of 2026-11-18 checked.
3. **The help pages and the API guide** are the package's own Markdown, and a
   test holds the rendered pages to carrying no script, no event handler and
   no foreign embed.

Tests: `test-security-app-hardening.R` (the log, the rendered pages),
`test-ui-audit-carbon4-paperreview-api.R` (the CSV guard).

## 3. Adding something new

The steps above exist because each of these was once missed. Before a pull
request that adds one of the following is merged:

| Adding | Do |
|---|---|
| An input a link can restore | Read it with a one-value reader. A text input joins `BOOKMARK_TEXT_INPUTS`. A control taking several values joins `bookmarkMultipleInputs()`. Fuzz it: a list, a vector, a long string. |
| A value saved in the bookmark's `_values_` | Give it a reader of its own that rebuilds it from what can be read, and call it before anything uses the value. |
| An input that must not travel | Add it to `bookmarksToExclude`. |
| A value read from the page's address by an app that restores no bookmark | Read it as `tdmEngineLinkAsked()` reads a drug: one string, a length limit, decoding that cannot raise, and a match against a list the code already holds. Show it back only in a shape that cannot be a sentence, and as text (2.10). |
| A number typed in a drug's units | Convert it on load and on a unit switch, by the right factor of two. A range, a threshold and a TCI target move by the Drug Library's factor. A measured level is held in the unit shown, so it moves by `internationalLevelFactors()`: a level shown in molar units does not move when the library's unit does. |
| A dialog with a grid | `tableGridRead()`, then every limit again on the server, and a notification for each refusal. |
| An observer | No error may leave it. Check, notify, return. |
| Work that can be long | Bound it before it starts, by a named constant. |
| Text from outside shown in the page | Write it as text. Never build markup from it. |
| Anything the email says or attaches | Nothing the sender typed as free text, and no address the browser reported. The Export form has an address and a button and gains no text field; the body is not given the recipient's address; a link goes through `emailLink()` (2.8). |
| An input a link should carry into an email | Nothing, if it is a number, a tick or a choice of a control the page is built with: `pageControls()` finds it. A text box is not carried unless `emailLinkInputKept()` is given a rule that reads it as something narrower than text. |
| A value `onBookmark()` saves | Its check in `emailLinkValueKept()`, by the reader that restores it, or the email's link leaves it out. |
| A request the page makes | Name its one origin in the policy, and send no credentials and no referrer. |
| An upload | Accept only a path Shiny's upload wrote. Read, then delete. |
| A message between windows | Check its origin and its source, and carry a token. |
| A line in the log | No table contents, no address, nothing of a manuscript. |
| A secret | In the host's environment or the workflow's secrets. Never as a string in R source. |
| A dependency | Its lockfile's change runs the advisory check on the pull request. For a package that draws in the browser, also look up by hand the JavaScript library it bundles and that library's version: the check cannot see it. |

Then add a test for the hostile case to `test-security-app-hardening.R`, and
update this page.

## 4. The HTTP APIs

Served by one router (`apiRouter()` in `R/api-engines.R`) from a container of
its own, separately from the Shiny apps. The rules are in `AGENTS.md`
(*Simulation API*, *The API audit of 2026-12-26*) and the audit records are
`docs/audits/api-security-audit-chatgpt-2026-12-26.md` and
`docs/audits/api-security-audit-chatgpt-2026-12-27.md`. In outline:

- **The request's shape is checked on the request as it was sent**
  (`apiRequestShape()`): a key written twice, an array where one value
  belongs, `true` where a dose belongs. A body with an escaped NUL is refused
  before it is parsed (`apiEscapedNul()`).
- **A field that is not known is refused or named**, never silently dropped
  where dropping it would change a dose.
- **The work and the response are bounded** before simulating where they can
  be, and by elapsed time where they cannot (`apiTimeLimited()`).
- **The body is limited in size**, a declared type other than JSON is
  refused, and the interactive documentation page is off by default.
- **The service runs as an account with no roles** (`docs/api-hosting.md`,
  section 4a).
- **There is no authentication**, by decision, including on `/tci/v1`, which
  is for development and demonstration. A pump controller uses a deployment
  of its own (`docs/tci-api.md`, section 7.1).

Tests: `test-security-hardening.R`, `test-api-engines.R`, `test-api.R`,
`test-tci-api.R`.

## 5. The build, the deployment and the repository

`AGENTS.md`, *Deploy* (at *Preview security*), is the full account.

1. **A pull request's preview never holds production's credentials.** It
   deploys to a separate hosting account, carries no mail credential, and is
   never built from a fork.
2. **The preview's jobs that hold a write token run none of the pull
   request's code**: the jobs that comment on the pull request and wake the
   QA reviewer. One exception is accepted and recorded in the file itself.
   The workflow that labels a new pull request
   (`.github/workflows/shiny-pr-1-triage.yaml`) runs on `pull_request`, where
   the workflow file is the branch's own, with a token that can write to
   this repository's issues and pull requests. A branch pushed to this
   repository could therefore edit that file to read the token. A fork never
   reaches it, and anyone who can push a branch here can already merge to
   master. **No deploy credential may be moved into that file.**
3. **No workflow is triggered by `pull_request_target`.** The privileged
   half of each preview workflow runs from the default branch's own file.
   The carrier a fork can trigger holds no secret and runs nothing.
4. **Every third-party Action is pinned to a full commit.**
5. **No secret is written into R source.** A setting may come from the
   host's environment (`R/config-environment.R`). The Anthropic key is read
   by its own reader and is deliberately not among those settings.
6. **Nothing reaches master without the required check passing on its pull
   request.** Production on Posit Connect Cloud publishes master nightly.
   The shinyapps.io workflow deploys only a commit whose own check has
   passed, unless it is forced by hand. A deployment is verified by which
   app answers, never by a 200.
7. **Who can change the code.** Two people can change it directly. Anyone
   may propose a change as a pull request (`README.md`).
8. **Every pinned dependency is looked up weekly for a published advisory**
   (`.github/workflows/dependency-advisories.yaml`, since 2026-12-28): each
   package and version in `renv.lock` and in the two npm lockfiles, against
   OSV (osv.dev), which gathers GitHub's advisories and the R Consortium's
   for CRAN and Bioconductor. It also runs on a pull request that changes a
   lockfile, and fails when it could not ask. An advisory judged not to
   apply is recorded with its reason in
   `.github/dependency-advisories-accepted.csv`, which is a security
   decision and Steven L. Shafer's to make. The script,
   `data-raw/dependencyAdvisories.R`, says what a green run does not show;
   section 6 repeats it.

Tests: `test-workflow-security.R` and `test-dependency-advisories.R`, run
from the checkout by `.github/workflows/check-standard.yaml`.

## 6. What is not done, and what is accepted

Each of these is already recorded where it was decided. They are gathered
here so that the list of defenses above is not read as complete.

- **No HTTP security headers are set by the app**: no header policy, no
  `frame-ancestors`, no HSTS. A `meta` policy cannot limit who frames the
  page. shinyapps.io let an app set none, and the headers were to wait for
  the move to Posit Connect (Steven L. Shafer, 2026-11-04). Whether Posit
  Connect Cloud, where production now runs, lets an app set them has not
  been checked.
- **The policy allows inline script and `eval`**, so it is not a defense
  against injected markup. The defense is that none is written (2.1).
- **Master and production have no required reviewer** (accepted,
  Steven L. Shafer, 2026-11-02): one compromised maintainer or agent
  identity can reach production.
- **The labelling workflow's token can be read by a branch pushed to this
  repository** (accepted 2026-12-23, section 5). It is scoped to this
  repository's issues and pull requests, and the hosting tokens are not
  exposed this way.
- **The APIs have no authentication and no rate limit at the host**
  (decided 2026-12-27, to be revisited on real use or abuse). Four slow
  requests can occupy the four instances for the time limit.
- **The API container's base image is named by a tag, not a digest**, and
  the API guide page carries no response headers of its own.
- **The weekly dependency check is not a malware scan**, and four things are
  outside it. It lists advisories somebody has published, so a package
  nobody has reported on is absent, not cleared. It cannot see a JavaScript
  library bundled inside an R package, which is the Handsontable case
  itself: the advisory was against Handsontable on npm, not against
  rhandsontable on CRAN. It does not say whether a package is still
  maintained. And it reads the lockfiles only, so the API container's
  packages (current CRAN binaries, not `renv.lock`'s), the pinned GitHub
  Actions and R itself are not looked up. For R packages the advisory
  database is young and small, so a clean answer there is weak evidence.
- **The email limit is per worker**, so a host that runs several workers
  multiplies it. The mail provider's quota is the last line.
- **A number in the email cannot be closed.** The link and the attached
  files carry the case's doses, times and covariates, each a number the
  sender entered within its field's limits. Nothing else in the email is
  the sender's (2.8): no comment, no address in the body, and a link built
  by `emailLink()`.
- **The address in the To: line is the sender's choice**, as it is for any
  email: what passed `isEmailValid()`.
- **A link outside an email is still the browser's own.** The address bar,
  the kept case and a link a user copies carry whatever that browser sent,
  and are shown to that browser; a link is read as untrusted input when it
  is opened (2.2).
- **A hand-made Visualizer run file with implausible values is drawn**, and
  the messages between Visualizer windows that play in step carry no token
  for the run: they are checked by origin and by source.

## 7. How it is checked

**By audits from outside the code's author**, each finding reproduced before
anything is changed, and each fix given a test that fails without it.

| When | What | Record |
|---|---|---|
| 2026-10-31 | External security review of the Simulation API | `test-security-hardening.R` |
| 2026-11-02 | External security audit of the app, in a browser | `test-security-app-hardening.R` |
| 2026-11 | Adversarial and keyboard reviews of the UI | `test-ui-adversarial-review.R`, `test-ui-keyboard-crashes.R` |
| 2026-11-14 to 11-15 | Four UI audits (Carbon), and a review of their fixes | `test-ui-audit-carbon.R`, the `test-ui-audit-carbon3-*.R` and `test-ui-audit-carbon4*.R` files, `test-coderabbit-730.R` |
| 2026-11-18 to 11-19 | Two audits of the whole repository | `test-carbon-repository-audit.R`, `test-carbon-repository-audit-2.R` |
| 2026-12-09 | The kept case and the disconnect path | `docs/audits/session-restore-audit-assessment.md` |
| 2026-12-11 to 12-13 | Three black-box rounds on the deployed app | `docs/audits/ui-soak/` |
| 2026-12-26 to 12-27 | Three audits of the APIs and two security audits | `docs/audits/` |

**By tests that run on every pull request.** The ones to read first:

- `test-security-app-hardening.R`: the app, in the order of section 2.
- `test-security-hardening.R`: the Simulation API's bounds and strictness.
- `test-workflow-security.R`: the deployment workflows.
- `test-dependency-advisories.R`: the weekly advisory check, with no network.
- `test-session-restore.R`: the kept case and the notice.
- `test-bookmark-input-restore.R`: a link's inputs on a host that withholds
  the query string.

**By two rules about the audits themselves** (`AGENTS.md`): what another
tool reports is a lead until it is reproduced, and nothing of the private
paper archive is sent to another provider before the sender has confirmed
that the provider does not retain it.

## Where the detail is

| Step | In `AGENTS.md`, the paragraph beginning |
|---|---|
| Links | *A bookmark link is untrusted input*; *A bookmark carries the Drug Library's edits* |
| Inputs and observers | *An error in an observer ends the session* |
| Limits | *What the plot area says instead of a plot* |
| Tables | *The grids* |
| The kept case and the notice | *The case kept in the browser, and the warning before the host hangs up*; *The notice before a deployment* |
| Uploads | *Single Paper Review* |
| The Visualizer | *Visualizer*; *Windows that play in step* |
| GasEngineR | *A case moves between GasEngineR and stanpumpR*; *The round-7 GasEngineR audit* |
| The APIs | *Simulation API*; *The API audit of 2026-12-26* |
| The deployment | *Deploy* |
