# Live audit of stanpumpR's session recovery: drive the running program

> **For the sender, before this is sent (delete this box from the copy you send).**
> 1. Open https://stanpumpr.io, hover over the **Source** link in the top right, and record the commit its tooltip shows. This prompt describes the program as it stands at `1409c03d` (the merge of PR #1252). If the tooltip shows an older commit the fixes below are not live yet, and the audit should wait rather than report the old behaviour.
> 2. Nothing is attached and nothing need be: the program is public and its source is public under the MIT licence. There is no paper and no confidentiality constraint in this audit.
> 3. Tell the auditor which browser and device you want covered. A tablet matters more than a second desktop browser here (section 6F).

You are one of several independent auditors. The others are different AI systems; you will not see their reports, and they will not see yours.

Your report will be uploaded to Claude, which wrote this code. **Claude reproduces every claim before anything is changed.** A claim it cannot reproduce costs time and is set aside, so the rules of evidence in section 8 matter more than the number of findings.

**This audit is different from the ones before it.** Three passes have now read this code: two full reads of the files (Codex and Gemini) and two diff reviews (Devin and CodeRabbit). Between them they found eighteen defects, and the static reads are reaching their limit — their last findings needed a failed `sessionStorage` write, or a `mailto:` click followed by a disconnection within four seconds. **The two defects that would actually have reached a user were both found by running the program, not by reading it**: a modal that stole the keyboard from the recovery card, and a recovery offer that appeared over a session that was restoring a case perfectly well. Neither is visible in the source without knowing the order in which the server speaks.

So: **drive the program. Do not report anything you have only read.** If you want to read the source to form a hypothesis, do; but a finding in this audit is a sequence of actions and what you saw.

---

## 1. What the program promises

A session that is cut off loses nothing, and the user gets back what they had.

Four parts carry that:

1. **The case is kept in the browser.** The whole case — patient, doses, events, graph options — is written into the program's own address on every change, and also into the browser's storage under `stanpumpR.case`.
2. **A cold start offers it back.** Open the program with no case and a recent one in storage, and a card asks whether to restore it.
3. **A closed connection says so and reloads the case.** When the server closes the session, a card replaces the browser's grey disconnect bar, explains what happened, and offers to reload the case.
4. **A warning before the host hangs up.** shinyapps.io closes a connection that has sent nothing for 15 minutes. Two minutes before that, a band offers to keep the session open.

Why any of this exists: on 2026-12-08 Thomas Henthorn, who teaches with stanpumpR in an operating room, reported that a session "gets cut off from the server (happens quite frequently)" and that reloading brings the case back "only about half the time". The half was decided by the address bar. **stanpumpr.io is a wrapper**: a page holding `<iframe src="https://steveshafer.shinyapps.io/stanpumpr/">` whose script syncs no URL, so the case lands in the frame's address while the user's address bar stays at `stanpumpr.io`, empty. The **Reload** link inside the grey box reloads the frame and the case returns; the browser's own reload, F5, Back, or a tablet restoring a discarded tab reload the wrapper and open an empty program.

---

## 2. Where to drive it

Two addresses, and **the difference between them is the point of the feature**:

| Address | What it is | Why it matters |
|---|---|---|
| https://stanpumpr.io | the wrapper, program in an iframe | what users actually use; the address bar never changes; storage in the frame is partitioned, and some browsers refuse it outright |
| https://steveshafer.shinyapps.io/stanpumpr/ | the program directly | the address bar shows the case; easier to drive; **not** where the original failure lives |

**Run every test in section 6 at stanpumpr.io at least once, except the three
that cannot be run there.** A finding that only reproduces at the direct
address is worth less than one at the wrapper, and should say which it is.

The three, and why: **A2** needs you to copy the program's own bookmark, and
**A4** and **A5** need you to open an address with a query string. The wrapper
gives you neither — its address bar stays at `stanpumpr.io` whatever the
program does, which is the whole defect this feature answers. Run those three
at the direct address only.

**A3** does run at the wrapper, but it becomes a different test there: F5
reloads the wrapper rather than the frame, so it is **E2** with an Escape in
front of it. Run it both ways and say which you did.

---

## 3. What counts as a failure

Report any of these:

1. **A case is lost** that the program promised to keep — the user's doses, patient or events are gone after a reload, a disconnection, or an answer to a card.
2. **A case is offered that is not the user's** — a card offers to reload something other than what that tab was working on.
3. **The user cannot reach a control**: a card or band that the keyboard cannot reach, or that covers a button and takes its clicks.
4. **A card says something untrue** — "Your case is safe" when it is not, or "nothing had been entered" when the user entered forty drugs.
5. **A card appears when it should not**, or does not appear when it should.
6. **The program stops working**: an error message in the plot area, a page that never finishes loading, the browser's own grey disconnect bar appearing *instead of* the program's card, or an uncaught error in the console.
7. **The warning band fails its job**: it never appears, appears far from two minutes before the close, or clicking it does not keep the session alive.

A cosmetic imperfection that costs the user nothing is a note, not a finding. Say which you think it is.

---

## 4. How to force the conditions

You will need devtools. These are diagnostics on a public program; nothing here changes its code.

**Close the connection without waiting fifteen minutes.** In the console, on the program's own context (at stanpumpr.io use the console's frame selector to pick the `steveshafer.shinyapps.io` frame):

```js
Shiny.shinyapp.$socket.close()
```

**Look at what is stored.** Application → Local Storage and Session Storage, key `stanpumpR.case`. It holds a timestamp `at`, an address `url` (or `null`, which is a deliberate marker meaning "this case was too long to save"), and a label.

**Make a case look old.** To test the twelve-hour rule without waiting twelve
hours, edit the stored `at` to `Date.now() - 13*3600*1000`. Age **both**
copies: the case is written to Local Storage and Session Storage alike, and
the page reads the session copy first, so ageing only the shared one and
reloading the same tab leaves a fresh copy that still produces an offer — and
the test then proves nothing. Ageing the shared copy and opening a **new tab**
works too, a new tab having no session copy of its own.

**Timings worth knowing**, so you can tell a slow answer from a wrong one:

| | |
|---|---|
| the program writes its own bookmark and saves the case | about 1–3 s after a change |
| a link that restores a case: the blank table is reported first, the doses arrive after | about 2 s, then about 4 s |
| the countdown band appears | 13 min of no traffic from the browser |
| the band gives you | 2 min to answer |
| the host closes the connection | 15 min of no traffic |
| a kept case is forgotten | 12 h |

The idle tests really do take a quarter of an hour each. Run them in parallel tabs. Budget 60–90 minutes for the whole list.

---

## 5. Start here: the one thing that was never checked live

The most important fix of the last round rests on a message the server sends once, `stanpumpR-restored`, which tells the page whether the link it was opened with actually carried a case. **Nobody has confirmed in a real browser that this message arrives.** It was tested in a stub of the browser and read in the source; the live check was not possible in the session that wrote it.

If that message never arrives, test **6A2** fails one way (an offer appears over a case that is restoring) and **6A3** fails the other (the offer never appears at all, and a case becomes unreachable). Do 6A2 and 6A3 first, and report what you see even if it is correct — a confirmation is worth having here.

---

## 6. The tests

### A. The offer on a cold start

**A1 — the offer, and the keyboard.** Load a case (add a drug, change the patient's age, wait 5 s). Open a new tab at the same address with no query string. Within a few seconds a card offers to restore the case, and the startup drug menu opens behind it.
*Must hold:* the focus is on **Restore this case**; Tab cycles only between that and **Start fresh**; pressing Enter on the hidden startup menu behind the card is impossible; **Restore this case** brings back the patient *and* the doses *and* any events and graph options.

**A2 — a link that is restoring a case must not be offered a different one.** At the direct address: add ketamine, wait 5 s, copy the whole address. Now replace the table with propofol and wait 5 s (storage now holds the propofol case). Open a new tab at the copied ketamine address.
*Must hold:* no card appears at any time — watch for at least 20 s, because the program reports its blank table at about 2 s and its doses at about 4 s. The table fills with ketamine.

**A3 — Escape, then reload.** With a case in storage, open the program cold; the card appears; press Escape; wait 5 s; press F5.
*Must hold:* the card appears again. (The case is still in storage and the user has not refused it, only dismissed it.)

**A4 — deep links.** Open `?scenario=propofol-peripheral-compartments`, and separately `?help=export`, with a case in storage.
*Must hold:* no card. The user asked for that page, not for their old case.

**A5 — the same, encoded.** Open `?%73cenario=propofol-peripheral-compartments`.
*Must hold:* the same as A4.

**A6 — a case too old.** Make the stored case look thirteen hours old (section 4) and reload.
*Must hold:* no card, **and** the stored entry is gone — the help page says a kept case is forgotten after twelve hours, and a case holds the patient's covariates.

### B. The card when the connection closes

**B1 — with a case.** Load a case, close the socket (section 4).
*Must hold:* the program's own card appears, not the browser's grey bar; it says the case is safe; its button brings everything back.

**B2 — with nothing entered.** Open the program, dismiss the startup menu without choosing a drug, close the socket.
*Must hold:* the card does not promise a case back; it offers to reload the program.

**B3 — after the user cleared the table.** Load a case; double-click the plot → **Delete All Doses**; wait 5 s; close the socket.
*Must hold:* the button reloads the program as the user left it — cleared. It must never bring back a case from another tab.

**B4 — a close while the offer is up.** With a case in storage, open cold so the offer appears, then close the socket.
*Must hold:* one card only. Shift+Tab must not reach a **Start fresh** button hidden behind the new card — if it does, pressing Enter there silently deletes the kept case, so try it.

### C. The countdown band

**C1 — it appears and it works.** Load a case and do not touch the page for about 13 minutes.
*Must hold:* a band appears at the top offering to keep the case open, with a countdown; clicking **Keep it open** dismisses it and the session is still alive two minutes later.

**C2 — it does not cover a dialog's buttons.** Open **Settings → Drug Thresholds** (a tall dialog) and leave the page alone for 13 minutes.
*Must hold:* when the band appears, **Apply** and **Cancel** are still visible and still take a click. Try clicking them.

**C3 — its shape.** With the band up, resize the window to roughly 560, 600, 768 and 1280 px wide.
*Must hold:* the sentence stays on one or two lines at every width. Six lines of one or two words each is a finding.

**C4 — ignoring it.** Let the band run out without clicking.
*Must hold:* the connection closes, the program's card appears, and the case reloads from it.

### D. Two tabs

**D1 — one tab's answer must not destroy another's case.** Open two tabs with different cases (A in one, B in the other), wait 5 s after each. Close tab B. Open a third tab cold → it offers B's case. Click **Start fresh**. Now reload tab A and let it save again.
*Must hold:* tab A's own work is unaffected throughout, and nothing it did is lost.

**D2 — optional, if a preview deployment is available.** With production and a `_PR_` preview open on the same origin, load a case in each.
*Must hold:* neither deletes the other's stored case.

### E. The wrapper, which is where this started

**E1 — does storage work in the frame at all?** At stanpumpr.io, load a case and look for `stanpumpR.case` in storage (select the frame's context).
*Record either way.* If the browser refuses storage to the framed program, no card may be offered — but the grey-bar replacement must still reload the case, because the frame's own address holds it. Test that.

**E2 — the reload that used to fail.** At stanpumpr.io, load a case, then press **F5** (which reloads the wrapper, not the frame).
*Must hold:* the program offers the case back. This is the exact failure Henthorn reported.

**E3 — the two reloads agree.** Compare E2 with closing the socket and using the card's own button.
*Must hold:* both give the user the same case.

### F. A tablet, which is the real environment

**F1 — the screen locks.** On a tablet, load a case, lock the screen or switch apps for 16 minutes, then come back.
*Must hold:* the program tells you the connection closed and offers the case — when you return, not silently while you were away.

**F2 — a link that does not leave.** Open **Settings → Edit Drug Defaults** and click the `steven.shafer@stanford.edu` address, then cancel whatever the system offers. Within the next few seconds, close the socket. Repeat with a wait of ten seconds before closing it.
*Must hold:* the card appears in both cases.

**F3 — the band on a narrow screen.** Let the band appear on a phone-width window.
*Must hold:* it is readable and its button is reachable.

---

## 7. Deliberate: do not report these

Each was decided and recorded. Re-raising one costs a reproduction and returns nothing.

1. **Restoring a case is a navigation.** The card reloads the program at the saved address rather than restoring it in place. That is deliberate: it reuses the same hardened path an ordinary shared link takes, and there is no second way to load a case.
2. **Nothing is kept on the server.** No case, no session, ever. The browser's storage and the address are the only copies.
3. **The band may cover a dialog's title and, below 1280 px, its close button.** Measured, not assumed. A dialog on a phone is tall enough that the band must cross its head or its foot; **Cancel** does the same job as the close button, and **Apply** has no substitute, so the head was chosen.
4. **Clicking "Keep it open" lets that tab's case take the shared slot.** The latest case in any tab wins; the user did click something.
5. **A number typed in scientific notation above 2^53** is written with fifteen significant digits, where R would write the digits that round-trip. Reachable only for a *time* (a dose that large is refused), so a difference of one minute in about 1.9 billion years.
6. **`R/cube.R`** is out of scope entirely, by a standing rule of the project.

---

## 8. Rules of evidence

A finding is a sequence somebody else can repeat.

- **The steps, numbered**, from a fresh browser profile or a cleared `stanpumpR.case`, with the address you used and the waits you left.
- **What you expected and what you saw**, in the user's terms.
- **The browser, version and device**, and the commit from the **Source** tooltip.
- **A screenshot** of anything visual: a card, a band, a covered button.
- **The console**, if anything was logged.
- **How often it reproduced** — three times out of three, or one out of five. A sequence that works sometimes is still a finding, and saying so is more useful than implying it always fails.
- **If you cite the source**, give the file path, the line number and the exact line quoted, at the commit you read. Do not paraphrase code from memory: earlier passes in this project have quoted code that did not exist, and every such claim had to be re-run before it could be set aside.

Do not report what you did not run. If you ran out of time, say which tests you did not reach — that is useful, and a guess dressed as an observation is not.

---

## 9. Already found and fixed

All eighteen are fixed in the commit you are driving. They are listed so that
you can tell a new defect from an old one, and
`docs/audits/session-restore-audit-assessment.md` has the detail.

**They are not excluded from your report.** The distinction is whether you saw
it:

- You have **not reproduced** it and are reporting it from the history or the
  source: leave it out. That is the re-report this list exists to prevent.
- You **reproduced** it: report it, at the top, as a regression. A defect that
  was fixed and has come back is the most valuable finding this audit can
  return, and several of these were introduced by the fix for another one.

6A2 is exactly this case: the offer over a link that is restoring a case is in
the list below *and* is one of the two tests section 5 asks you to run first.
If you see it, it is a finding.

- The hold over the page did not cover the startup drug menu, so Tab never reached **Restore this case**.
- The program's own empty bookmark was read as a case, so Escape-then-reload lost the case, and a disconnection on an empty session promised one back.
- The offer appeared over a link that was restoring a case.
- A table the user cleared reloaded as another tab's case.
- A "too long to save" marker took the shared slot from another tab's live case, and could not be cleared.
- A case past twelve hours was passed over but not forgotten.
- A stored label was trusted: an object threw where the card is built, so no card appeared; a very long one pushed the buttons off the screen.
- `?%73cenario=` was not read as a deep link.
- The bare address was accepted as a case, which made restoring it loop.
- The offer stayed behind the disconnect card, where an unseen Shift+Tab and Enter deleted the kept case.
- A `mailto:` click suppressed the disconnect card for the rest of the session; the countdown kept running on a dead connection; a close that arrived while the page was away was never said.
- A preview on the same origin deleted production's kept case.
- The band covered Apply and Cancel, and collapsed to half the window above 560 px.

---

## 10. How to report

One section per finding, most serious first, then a list of what you ran and found correct — that list is as useful as the findings, because it tells us which promises are now actually tested.

### <one line: what breaks, in the user's terms>

**Severity** — would this cost a user their case, or is it cosmetic?
**Where** — stanpumpr.io, the direct address, or both. Browser, version, device, commit.
**Reproduced** — how many times out of how many.

**Steps**
1. …

**Expected** …
**Saw** …
**Screenshot** …
**Why it matters** — in one or two sentences, for a clinician who lost their work in an operating room.
