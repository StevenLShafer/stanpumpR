# Audit of stanpumpR's session recovery: the case kept in the browser, and the warning before the host hangs up

> **For the sender, before this is sent (delete this box from the copy you send).**
> 1. Open https://stanpumpr.io, hover over the **Source** link, and record the commit its tooltip shows. The behaviour described below was written against `f0141fea`, which carries the change. If the tooltip shows an older commit, the change is not deployed yet and the auditor should read the source instead of driving the app.
> 2. No attachment is needed: the source is public and the app is live. Everything in scope is stanpumpR's own code under the MIT licence, so there is no copyrighted paper and no confidentiality constraint here. If you nevertheless attach files for an auditor that cannot reach GitHub, confirm first, on the account you are using, that the provider does not retain uploads or train on them. That check is yours and it comes before the upload.

You are one of several independent auditors. The others are different AI systems; you will not see their reports, and they will not see yours.

Your report will be uploaded to Claude, which wrote this change. **Claude reproduces every claim before anything is changed.** A claim it cannot reproduce costs time and is set aside, so the rules of evidence in section 6 matter more than the number of findings. Two earlier reviewers (Devin and CodeRabbit) found seven real defects in this change; four of those were in code written to fix the other three. That is the pattern to expect: the fixes are where the next defect lives.

---

## 1. What this change is for

On 2026-12-08 Thomas Henthorn, who teaches with stanpumpR in an operating room, reported that a session "gets cut off from the server (happens quite frequently)" and that a reload brings the case back "only about half the time".

The diagnosis, which the change rests on and which you should test as an assumption rather than accept:

- **It is a timeout, not a crash.** shinyapps.io closes a browser connection after 15 minutes without traffic from the browser; a tablet also drops it when the screen locks.
- **The "half the time" was decided before the user touched anything.** stanpumpR writes the whole case (patient, doses, events, options) into its own address on every change, so a reload of *that* address restores everything. But `stanpumpr.io` is shinyapps.io's custom-domain wrapper: a page holding `<iframe src="https://steveshafer.shinyapps.io/stanpumpr/">`, whose frame script syncs no URL. So the case lands in the frame's address while the user's address bar stays at `stanpumpr.io`, empty. The **Reload** link inside the grey disconnect box reloads the frame and the case returns; the browser's own reload button, F5, Back, or a tablet restoring a discarded tab reload the wrapper and open an empty program.

The change keeps the case in the browser's own storage as well, offers it back on a cold start, replaces the grey box with a card that reloads the case, and warns before the host hangs up.

---

## 2. What shipped, and where to look

Merged as `b13751c7` (PR #1234); deployed in `f0141fea`. Line numbers below are at `b13751c7`, and `inst/www/app.js` and `R/session-restore.R` have not changed since, so they hold at current master too. Cite the commit you actually read.

| File | What is in it |
|---|---|
| `R/session-restore.R` | the whole rationale in its header; `savedCase()` (line 72), `savedCaseLabel()` (87), `keepAliveSettings()` (102) |
| `R/app_server.R` | the keep-alive settings sent at session start (44), the `input$keepAlive` observer (48), `stanpumpR-save-case` in `onBookmarked()` (769) |
| `R/app_globals.R` | `"keepAlive"` added to `bookmarksToExclude` |
| `R/constants.R` | `SAVED_CASE_LABEL_DRUGS` 3, `SESSION_IDLE_SECONDS_DEFAULT` 900, `SESSION_WARN_SECONDS` 120, `SESSION_WARN_SECONDS_MIN` 20, `SESSION_IDLE_SECONDS_MIN` 60 |
| `inst/www/app.js` | the new section from line 601: `caseOwnUrl` (629), `caseRead` (635), `caseKept` (654), `caseWrite` (658), `caseDrop` (670), `var caseMine` (680), `var caseOffer` (690), `caseOfferShow` (710), `caseOfferHide` (753), `caseHold` (765), `caseRelease` (773), `caseDisconnectedUrl` (807), `caseDisconnectedShow` (813), `keepAliveStart` (886), `keepAliveTraffic` (896), `keepAliveTick` (903), `keepAliveShow` (921), `keepAliveStop` (963), the message handlers (976) |
| `inst/www/app.css` | `#session-restore`, `#session-closed`, `#keepalive-band`, and `body.stanpumpr-disconnected #ss-connect-dialog { display: none }` |
| `inst/app-help/sharing.md` | *If the connection closes* — what the user is told |
| `tests/testthat/test-session-restore.R` | 94 assertions: the R rules, and the page's own half run in Node with `app.js` evaluated in a small stub of the browser |
| `config.yml.sample` | `session_idle_seconds`, `session_warn_seconds` |

A second, separate fix, found by the same work, merged afterwards as **`a08c3e1f`** (PR #1240): `wholeNumberString()` in `R/validate-input.R`, because `sprintf("%.0f", 2^53 - 1)` prints `9007199254740992` on Windows (R 4.6.1, ucrt) where the browser's `String()` prints it exactly, and `validateTime()` must agree with `inst/www/grid-funs.js`. **It is not in `b13751c7`**, so read it at `a08c3e1f` or later. Audit it too if you can.

### How it works, in one pass

1. `onBookmarked()` sends `stanpumpR-save-case` with `savedCase(url, problem, doseTable())`.
2. `app.js` writes `{at, url, label, drugs}` under the key `stanpumpR.case` into **both** `sessionStorage` (this tab's) and `localStorage` (what survives the tab).
3. A page opened cold with a recent case shows an overlay: *"Restore your case?"* with the time and the drugs, and buttons **Restore this case** / **Start fresh**. Restoring is `location.replace(url)` — a navigation to the saved bookmark, so the restore runs the same hardened path a shared link does (`restoredDoseTable()` and the rest of `onRestored()`, every value untrusted). There is deliberately no second way to load a case.
4. `shiny:disconnected` puts up a card saying the connection closed and offering **Reload this case**, and hides shiny-server-client's own bar.
5. While either card is up, every other child of `<body>` is `inert`.
6. `keepAliveSettings(config)` is sent at session start; `SESSION_WARN_SECONDS` before the idle limit a band offers **Keep it open**, whose click sends `input$keepAlive` — a value read for nothing, the sending of it being the traffic that restarts the host's clock.

---

## 3. The properties that must hold

These are the claims the change makes. Each is a place to attack; find a sequence that breaks one.

**About what is restored**

1. A case offered to the user is never a **stale** case presented as current. In particular, a case too long for the address (`MAX_BOOKMARK_URL_CHARS`, 8000) is not kept at all; a tombstone replaces it, and the card says so rather than offering an older copy whose later doses are missing.
2. A table the user **emptied by hand** (Delete All Doses) is not offered back later. A table empty because the page has just started does not destroy the case about to be offered. The page tells the two apart by whether it has itself written a case (`caseMine`).
3. Nothing older than **12 hours** is offered.
4. A page opened **with** a case in its address, or by a `?scenario=` or `?help=` deep link, is never interrupted by the offer.
5. **Start fresh** forgets the case that was offered. It does not forget a different case that another tab left in shared storage.

**About safety**

6. A kept address is used only to navigate to **this page's own address** (`caseOwnUrl()`, compared as text, never parsed). Nothing in storage can send the browser elsewhere.
7. Everything read back from storage is **untrusted**: junk, a wrong type, a missing field, a timestamp in the future, a 100 kB string, a foreign origin, an entry written by an older version of the app.
8. `input$keepAlive` never reaches the bookmark, the shared link or the exported case.
9. Nothing of the case is kept on the server. What is kept on the user's machine holds no more than the address bar and the browser history already hold, and **Start fresh** clears it.

**About the keyboard and the screen**

10. With the startup drug menu open (a Bootstrap modal, which traps focus), the card's buttons are reachable by keyboard and by pointer.
11. While **any** card is up the page behind stays inert; the hold is released only when no card is left, and the focus then returns to the dialog that had it.
12. The band and the cards are legible and do not overflow at phone width, and do not cover a dialog's buttons.

**About the countdown**

13. The band appears only after a genuinely quiet stretch, and anything the browser **sends** restarts the clock.
14. The band never appears after the connection has already closed, and never sits on top of the disconnect card.
15. Nothing is sent to the server unasked: an unattended session still closes and frees its worker slot. (This is deliberate; a keep-alive that fires by itself would be a defect, not a feature.)
16. The warning is held to at most half the idle limit, and a host that does not close idle connections (`session_idle_seconds: 0`, or below `SESSION_IDLE_SECONDS_MIN`) gets no band at all.

---

## 4. What counts as a failure

1. **A case lost** that the design says survives, or **a case restored** that the design says should not be (the two halves of section 3).
2. **Wrong content restored**: a case that comes back with different doses, units, patient covariates, events, options or measured concentrations than it had.
3. **A state the user cannot leave**: a card that cannot be dismissed, a page left inert, focus trapped or lost.
4. **A misleading message**: the card or the offer saying something the state does not support.
5. **A script error** in the console from any of this code, in any browser.
6. **Two tabs interfering**: anything one tab does that loses or corrupts another tab's case.
7. **A privacy surprise**: anything stored that the user would not expect, or not cleared when they asked.
8. **The band wrong**: appearing when the user is active, not appearing when they are idle, counting down wrongly, or outliving the session.

Not failures, and not to be reported: anything in section 7.

---

## 5. How to exercise it

Use whatever your environment allows and say in the report what it did not allow.

- **The deployed app**, https://stanpumpr.io. Remember it is the wrapper: the app is in a frame. To see the app's own address, open https://steveshafer.shinyapps.io/stanpumpr/ directly.
- **To see the offer**: enter some doses, wait for the address to carry them, then open the app's own address again with no query string. To see the card: the session has to close, which you can force from the console with `Shiny.shinyapp.$socket.close()` — say so if you do, because that is not how a user gets there.
- **Locally**: `devtools::load_all("."); run_app()`.
- **The page's own half in Node**, without a browser: `tests/testthat/test-session-restore.R` evaluates `inst/www/app.js` in a stub of the browser and drives it. Read the harness; it is the cheapest way to try a sequence.
- **The tests**: `devtools::test(filter = "session-restore")`.

---

## 6. Rules of evidence

1. **Every finding carries a file path, a line number, and the exact line quoted**, at a commit you name. A finding without them cannot be checked quickly and will be set aside.
2. **Quote what is there.** Do not paraphrase code and do not reconstruct it from memory. If you cannot open a file, say so and reason from what you can see, marked as reasoning.
3. **Say whether you reproduced it.** Separate "I ran this and saw X" from "reading this, I believe X". Both are welcome; confusing them is not.
4. **Give the sequence.** The exact steps, inputs, device and browser, and what you expected against what happened.
5. **One finding per defect**, with a severity you justify in one line: what a user loses, and how likely they are to meet it.
6. **A number you assert must come from something you ran**, not from an estimate.
7. If you find nothing in a section, say so. A short honest report is more useful than a long speculative one.

---

## 7. Deliberate, already decided: do not report these

- **stanpumpR.io is a frame.** That is shinyapps.io's custom-domain feature, not stanpumpR's code. It is the reason this change exists. A migration to Posit Connect with a custom domain is the cure and is planned; the code fix stands either way.
- **A browser that refuses storage to a framed site keeps nothing**, and then no offer is made. There is nothing the page can do from inside the frame. The disconnect card still works there, because it reads the frame's own address first.
- **A case above 8000 characters is not saved.** Offering a stale copy would be worse. The app says so at the time.
- **Nothing is kept on the server**, by design, for the whole app.
- **The band appears during a Single Paper Review**, which leaves the session idle for up to ten minutes. The user can keep it open. Whether a review should hold the session by itself is for Dr Shafer.
- **`cube()`** (`R/cube.R`) is settled and out of scope, here as everywhere.
- The gas engine, the Visualizer, the drug models and the pharmacokinetics are out of scope for this audit.

---

## 8. Already found and fixed: do not re-report these

Seven defects were found in review and fixed before this audit. Re-reporting them wastes your effort. **Verifying that the fixes are correct and complete is in scope** — four of these seven were found in code written to fix the other three.

| # | Found | What was wrong | What was done |
|---|---|---|---|
| 1 | Devin | Delete All Doses left the previous case kept, so a reload offered the deleted case back and lost everything done since | the page keeps what it last wrote (`caseMine`); a table emptied by hand drops the case, a table empty at startup does not |
| 2 | Devin | **Start fresh** cleared both stores, destroying a second case whose tab had closed | `caseDrop(entry)` clears this tab's always, the shared one only when it is the same case |
| 3 | Devin | the startup modal's focus trap kept Tab inside itself, so the card's buttons could not be reached | the rest of the page is `inert` while a card is up (`caseHold()`) |
| 4 | Devin | a browser refusing storage to the frame keeps nothing | declined as a limitation; stated in the help and in AGENTS.md |
| 5 | CodeRabbit | the sample config did not document that the warning is capped at half the idle limit | documented |
| 6 | CodeRabbit | the help promised "Nothing is lost" without qualifying the over-long case | qualified |
| 7 | CodeRabbit | a connection closing **while the offer was up** left both sharing one hold; dismissing the offer released the page and sent focus back behind a card that was still there | `caseRelease()` lets go only when no card is left, and hands focus to the card's button |

Also already corrected: the comment and documentation claimed the cap gives "as long to answer it as to reach it", which is backwards — it makes the time to answer never **longer** than the quiet stretch before the band.

---

## 9. How to report

Head the report with your environment: what you could run (browser, R, Node), what you could not, and the commit you read or the commit the deployed app's tooltip showed.

Then, for each finding:

```
### <one line: what breaks, in the user's terms>

Severity: <what the user loses, and how likely they are to meet it>
Reproduced: <yes, with the steps below | no, reasoning only>
Where: <path>:<line> at <commit>

> <the exact line or lines, quoted>

Steps: <numbered, exact>
Expected: <...>
Observed: <...>
Why it matters: <one or two sentences>
```

End with a short list of what you checked and found correct, so the next auditor does not repeat it.
