# The session recovery audit: what the two reports found, and what was done

The audit `session-restore-audit-prompt.md` asked for was run twice, on
2026-12-09, by **Codex (GPT-6)** and by **Gemini (Antigravity)**, each reading
`a08c3e1f`/`627d942b` and the deployed `f8275522`. Codex reported six
findings, Gemini eleven, and two of Gemini's were Codex's seen again, so
there were fifteen distinct findings between them.

**Every claim was reproduced before anything was changed** (the standing rule
in AGENTS.md, *Adversarial review by another LLM*), in the Node harness of
`tests/testthat/test-session-restore.R` for the page's logic and in headless
Chrome over CDP for the layout. **Thirteen are fixed here**, each with a test
that is red on `627d942b`; one is left deliberately, with its reasoning
recorded in the code, and one is accepted as the behaviour it describes.
Several of the thirteen hold more than one defect: Gemini's finding 2 has
three consequences, its 6 three and its 10 two. Nothing either report said about the
code it quoted was invented, and both anchored every finding to a file and a
line, which is what made a day's worth of triage an afternoon's.

The shape of the round is worth recording: **four of the thirteen were in the
code written to answer the previous round's findings** — the hold itself
(Devin #3), the tombstone's rule for the shared slot and `caseMine` (Devin #1
and #2), and the offer left under the disconnect card (CodeRabbit #7). That is
the pattern CodeRabbit's review of PR #730 left in AGENTS.md: *review the fixes
for a review's findings*.

## What was wrong

The two that would have reached a user in an operating room:

1. **The hold did not cover the startup menu** (Codex 2, Gemini 1). The page
   behind a card is made `inert` so the keyboard reaches the card's buttons.
   `caseHold()` passed over the page's children once, at DOM ready; the server
   opens the startup drug menu *after* that, and a Bootstrap modal keeps the
   focus inside itself, so Tab never reached **Restore this case** — the exact
   defect the hold had been written for a day earlier. The Working cover has
   watched for late arrivals with a `MutationObserver` since Carbon's fourth
   UI audit; this now does too. Gemini also found that Tab and Enter operated
   the hidden menu behind the card.

2. **The program's own empty bookmark was read as a case** (Gemini 2).
   `onBookmarked()` writes the session's bookmark into the address as soon as
   it starts, and an empty dose table's bookmark still carries a `DT` of blank
   rows. The page tested the address for `DT` and concluded a case had been
   restored, so: a user who pressed Escape on the offer and reloaded got an
   empty program with no offer and no way back to the case; a disconnect on an
   empty session said *"Your case is safe"* and offered **Reload this case**;
   and a disconnect while the offer was up reloaded the *empty* bookmark. The
   page now goes by what the server said about this session — `caseServerSaid`
   — and where the address carries a bookmark the offer waits for that first
   word instead of deciding alone.

The rest, in the order they are fixed in `inst/www/app.js`:

3. **A tombstone threw away another tab's case** (Codex 1). A case too long
   for the address leaves a tombstone so a stale copy is not offered; it was
   written over the shared entry even when that held a live case from another
   tab, destroying a case that could still be restored. The risk a tombstone
   answers is this page's own, so it now takes the shared slot only where that
   is absent, a tombstone already, or this page's own earlier case.

4. **A tombstone could not be cleared** (Gemini 5). The `tooLong` branch did
   not record what it had written as this page's own, so emptying the table
   afterwards left it in the shared store for twelve hours, telling the next
   empty tab that *its* case had too many settings.

5. **An expired case was passed over, not forgotten** (Codex 3). `caseRead()`
   returned null past the twelve hours and left the entry where it was, while
   the help page says a kept case is forgotten after twelve hours — and a case
   carries the patient's covariates. Reading now forgets: a case past its
   twelve hours, and junk under the key. A case dated in the *future* is kept
   (a clock that moved back is as likely to move back again).

6. **A stored label was trusted** (Codex 5, Gemini 4). The label is read from
   storage and written into the card. An object with a `toString` of `null`,
   which JSON can carry, threw where the card is built, so no card appeared at
   all; a hundred-thousand-character label made a card forty thousand pixels
   tall with its buttons off the screen. The label is now a string or nothing,
   cut to `CASE_LABEL_MAX`.

7. **A deep link was read differently from the server** (Codex 4). Shiny's
   `parseQueryString` decodes the parameter names, so `?%73cenario=` is a deep
   link and `?%44T=` a bookmark; the page tested the address as text and put
   the offer up over a scenario the user had asked for.

8. **A bare address was a restore loop** (Gemini 10). A bookmark always
   carries a query, but `caseOwnUrl()` also accepted this page's bare address:
   restoring it reloaded the same cold page, which offered the same case
   again, without end. An entry with no address at all was read as a tombstone
   and told the user their case had too many settings.

9. **The offer stayed under the disconnect card** (Gemini 3). Both are fixed
   at the same z-index, so the card that arrives second is on top — the
   opposite of what the comment left by CodeRabbit's review assumed. The
   offer's buttons stayed in the keyboard order behind it, where an unseen
   Shift+Tab and Enter reached **Start fresh** and threw the kept case away.
   The offer is now removed when the card goes up; nothing is lost, the card's
   own button reloading the same case.

10. **A page that did not leave was treated as gone** (Gemini 6).
    `beforeunload` is an intention, not a departure: the `mailto:` link in the
    Edit Drug Defaults dialog raises it and the page stays where it is, which
    suppressed the disconnect card for the rest of the session. It now counts
    for a few seconds only, where `pagehide` still holds until the page comes
    back. Two more in the same place: the countdown is stopped on every
    disconnect, where a page thought to be leaving kept its timer and then put
    the band up over a connection that had closed; and a close that arrives
    while the page is away is now said on `pageshow`, which is the tablet put
    aside in an operating room and picked up again — Henthorn's own case.

11. **"Too long to save" was inferred from storage** (Gemini 9). A framed site
    may be refused storage altogether, and then there is no tombstone to read:
    a user with forty drugs was told nothing had been entered yet. What the
    server said is asked first.

12. **The countdown band covered a dialog's buttons** (Gemini 7). Measured
    over the Drug Thresholds dialog in headless Chrome, the band lay across
    **Apply** and **Cancel** at 560, 561, 600, 768 and 1,280 px wide and took
    the clicks, its z-index of 1100 being above a Bootstrap modal's 1055. A
    dialog on a phone is tall enough that the band must cross its head or its
    foot; the close button has a substitute in Cancel and Apply has none, so
    the band moved to the head. What it covers there is measured and said in
    the CSS, not assumed.

13. **The band collapsed to half the window** (Gemini 8). `left` with an
    automatic width shrinks to fit the room from `left` to the right edge — at
    `left: 50%` that is 50vw — so from 561 px, just above the phone query, the
    band was half the window and its sentence ran to six lines of one or two
    words. `width: max-content` fixes it: 529 px and two lines at 561 px, one
    line from 768 px.

## Devin's review of this pull request

Three more, each reproduced before it was changed, and all three in the code
written above.

1. **The offer went up over a link that was restoring a case.** The bookmark
   observer reports the blank table BEFORE `onRestored()` loads the link's
   doses, so the first save-case word is "empty" even for a link that holds a
   case: measured in the running app, the offer appeared at 2 s on that false
   word and the doses arrived at 4 s, leaving the user invited to replace a
   case that had restored perfectly. The page no longer reads that word at
   all. `onRestored()` sends `stanpumpR-restored` once, saying whether the
   link carried a case (`restoredCase()`, which treats anything a link can
   hold as not a case), and only that, or a case of this session's own,
   settles the offer.

2. **A table the user cleared reloaded as another tab's case.** After Delete
   All Doses this page's own case is dropped, and the fall-through to the
   kept case then offered whatever another tab had left in the shared slot
   under "Reload this case". A page that emptied its own table now reloads
   that cleared program; a page that never had a case still offers the kept
   one, which is what brings a cut-off session back.

3. **A preview deleted production's kept case.** shinyapps.io puts a pull
   request's preview on another path of the same origin, where it writes this
   same key. Forgetting an entry that is not this page's own — finding 5
   above — therefore deleted the case the production app had kept. Another
   app's entry is now neither read nor forgotten, at any age.

CodeRabbit's review of the same pull request found two more, also in the code
written here:

4. **A close held back was never said.** `beforeunload` is an intention the
   page may never act on, and `pageshow` only fires for a page that really
   left: a socket that dropped within the four seconds after a `mailto:`
   click was therefore never reported at all. The browser now asks again
   (`caseMissedRetry()`) when the grace ends and the page is still here.

5. **A case too long to save reloaded another tab's.** The shared slot keeps
   another tab's live case rather than this page's tombstone (finding 3
   above), so where this page's own tombstone did not survive, that kept case
   was offered as though it were this session's, under *"Your case is safe"*.
   A `tooLong` session now reloads nothing and says so, and the other tab's
   case is left for the tab it belongs to.

## Left as it is

**The scientific-notation difference above 2^53** (Codex 6). `plainDecimal()`
in `inst/www/grid-funs.js` prints fifteen significant digits where R prints
what round-trips, so `1000000000000001e0` is stored as `1000000000000000`
where R writes `1000000000000001`. Measured: reachable only for a *time* typed
in scientific notation, a dose that large being refused by both, so it is a
difference of one minute in about 1.9 billion years; and the invariant the two
implementations exist to keep — that the server leaves a stored value
unchanged — holds either way, each side's output being a fixed point of the
other's. Recorded in a comment beside the function so the next audit does not
raise it again. It is a different code path from the Windows colon defect PR
#1240 fixed, which was a real failure within range.

**Keeping a tab alive rewrites the shared slot** (Gemini 11, not reproduced by
its author). Clicking **Keep it open** sets an input, and the bookmark
observer depends on every input through `reactiveValuesToList(input)`, so the
session bookmarks again and this tab's case takes the shared slot from another
tab's newer one. That is the shared slot's own rule — the latest case in any
tab wins — and the user did click something; changing the observer's
dependency is a change to the app's reactive graph for no gain here.

## What both reports checked and found right

The colon formatter of PR #1240, exhaustively (Codex swept 36 million
boundary values either side of every multiple of 1e9 up to 2^53 and found no
disagreement between R and the grid; Gemini fuzzed 50,000 minute strings and
the IEEE-754 midpoints). `keepAliveSettings()`'s bounds. `caseOwnUrl()`
against open redirects, scheme injection, protocol-relative addresses and
host confusion. That **Start fresh** keeps another tab's case. That the
twelve-hour expiry and the future-timestamp slack behave as written. That
`keepAlive` is excluded from the bookmark and that the page sends nothing
unasked. That nothing of a case is kept on the server. Gemini also drove the
deployed app and confirmed that a restore brings back both the covariates and
the doses, and that a table emptied by hand is not offered back.
