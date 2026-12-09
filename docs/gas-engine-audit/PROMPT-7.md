# Seventh audit: GasEngineR, the real-time gas simulator

> **For the sender, before this is sent (delete this box from the copy you send).**
> 1. GasEngineR has no Source link that names its commit. Confirm in the repository's Actions tab that the latest *Deploy to production* run deployed commit `a08c3e1f` and that its *Deploy GasEngineR* step succeeded. If a later commit has been deployed, change the pinned commit below to that one before sending.
> 2. This prompt needs no attachment: the auditor uses the deployed app and the public repository. If you attach files (for an auditor that cannot reach GitHub), confirm first, on the account you are using, that the provider does not retain uploads or train on them. That check is yours, and it comes before the upload.

You are one of several independent auditors. The others are different AI systems; you will not see their reports, and they will not see yours. Steven L. Shafer, who maintains stanpumpR, asked on 2026-12-09 for a comprehensive audit of GasEngineR, the real-time gas simulator built over the week of 2026-12-07 on stanpumpR's own gas engine.

This prompt is the same for every auditor. Some of you can drive a browser, run R and run JavaScript; some can only read. Do what your environment allows, and say in your report what it did not allow.

Your report will be uploaded to Claude, which wrote GasEngineR. Claude will reproduce every claim you make before anything is changed. A claim it cannot reproduce costs time and is set aside, so the rules of evidence in section 5 matter more than the number of findings.

**Your task is to find what is wrong**, in three senses: what a user can do that leaves GasEngineR wrong, stuck, misleading or closed; where its numbers disagree with stanpumpR's for the same case; and where its code mishandles what a browser or a link can send it.

---

## 1. What GasEngineR is

- **The deployed app** is https://gasenginer.io, a frame around `https://steveshafer.shinyapps.io/GasEngineR/`. stanpumpR itself is https://stanpumpr.io.
- **The source** is public: https://github.com/StevenLShafer/stanpumpR/tree/a08c3e1f18aa0d74df7a1faef1d825bd45bc1a1c . Every line number you cite must refer to that commit. `AGENTS.md` at the root describes every feature with Dr Shafer's decisions and their dates. Read its paragraphs from **The gas engine resumes from a saved state** through **GasEngineR on a phone and a tablet**, and **Tile, in GasEngineR**, before you start. The user's help page is `inst/app-help/gas-engine-r.md`.

**The files.**

| File | What it does |
|---|---|
| `R/gasEngineApp.R` | the page (`gasEngineUI()`), the server (`gasEngineServer()`), the panel's controls (`gasLiveControls()`); `run_gas_app()` |
| `R/gasEngineLive.R` | the session: the dose table and event table a case is held in, `gasLiveSet()` (a machine setting at the time shown), `gasLivePhysiology()` (Apply), `gasLiveAt()`/`gasLiveFrom()` (resume from the latest saved state), `gasLiveMore()` (run further ahead), `gasLiveRewind()`, the hypoxia stop |
| `R/gasEngineLink.R` | links both ways with stanpumpR, the reload store (`gasLiveCaseQuery()`, `gasLiveFromLink()`), the share link (`gasEngineShareLink()`), `gasLiveFromAddress()` |
| `R/gasEngineCases.R` | the teaching cases, drawn from stanpumpR's scenarios |
| `R/advanceClosedFormGas.R` | the gas engine itself (`endState`, `start =`, `step =`) |
| `inst/www/gas-engine.js` | the page's messages between the frame and the server; the case kept in `sessionStorage` |
| `tools/viewer/src/machine.js` | the machine screen, its ▲▼ controls (`machineStep()`), its alarms (`machineAlarms()`) |
| `tools/viewer/src/player.js` | the player: live runs, `Player.extend()`, `joinRuns()`, `setSpeed()`, asking the host for more |
| `tools/viewer/src/companions.js` | windows that play in step, and **Tile** (`Companions.tile()`) |
| `tools/viewer/src/graphs.js`, `trends.js` | the graphs window |
| `inst/www/stanpumpR-viewer.html` | the built Visualizer (built from `tools/viewer/src` by `tools/viewer/build/build.mjs`) |
| `inst/gasengine/app.R` | the deployed entry point |

**How it works.** The page shows the Visualizer's machine screen in a frame (`?view=machine&tile=1`) and a panel beside it. A case is a dose table of gas rows (ventilation, air, oxygen, nitrous oxide, three vaporizers) and a physiology event table, exactly stanpumpR's. A change on the machine is a row at the time shown. The server resumes the engine from the latest saved state at or before that time, runs `GAS_LIVE_HORIZON` (10 minutes) ahead, and sends the run to the frame. The frame plays in real time and asks for more before it runs out. A faster speed asks for more at once, up to `GAS_LIVE_MAX_AHEAD` (60 minutes). A change at an earlier time, after the time bar was moved back, rewinds the case: what was set after it is dropped. The run stops where SpO2 reaches 50% ("unsustainable hypoxia"); a change before the stop rescues the case.

**What the user sees.**
- **The machine screen.** It shows gases, MAC, a capnogram, SpO2, PaO2, the ventilation set and delivered, Thorpe tubes, the vaporizer dial, fresh gas use and alarms. The ▲▼ buttons sit beside each flowmeter, the vaporizer and the ventilator. A click on the vaporizer's agent label changes the agent, and only one vaporizer is open at a time.
- **The controls under the screen.** Play, Pause, Stop, the time bar and the speed (up to 1 second for 2 minutes).
- **The window buttons.** **3D** opens the 3D view in a window that plays in step (**v** there switches 3D and 2D), **Graphs** (or **g**) opens the graphs window, and the **tile** button (four squares) sets out four windows in the screen's quarters.
- **The panel.** It holds:
  - **Teaching cases** and *Open this case*;
  - the patient (weight, height, age, sex, *Adjust weight to fat-free mass*) and *Start again with this patient*;
  - the physiology controls: cardiac output, temperature, altitude, hemoglobin, metabolism, shunt, endobronchial box, respiratory quotient, bicarbonate, dead space and I:E ratio;
  - *Apply at the time shown*, *Open in stanpumpR* and *Copy a link to this case*.
- **Links and reloads.** `?case=<scenario id>` opens a teaching case. stanpumpR's Export panel has **Continue in GasEngineR**, which carries a stanpumpR case over. A reload keeps the case through the tab's `sessionStorage`.

---

## 2. What counts as a failure

1. **The session ends or the page cannot be used**: "Disconnected from the server", a grey page, a machine screen that stops drawing or never leaves "loading", a button that does nothing, a JavaScript error in the console (of the page or of the frame).
2. **A wrong number**: the machine screen, the 2D, 3D and graphs windows, and stanpumpR for the same case disagree at the same time, except the end-tidal difference section 6 describes (the machine screen's end-tidal values are diluted by the dead space, the 2D and 3D views show the alveolar value: compare the machine screen's end-tidal values with the graphs and stanpumpR's plot, not with the 2D and 3D views); a value contradicts section 3; a value shows as `NaN`, `undefined`, `Infinity` or `1e-16`.
3. **The case is not what the user made**: a setting lost, moved in time, applied twice, applied to the wrong gas, or reinterpreted after a rewind, a speed change, a reload, an agent change, a patient restart, a link opened or a teaching case opened.
4. **The playback stalls or jumps**: the run catches up with the end of what the server sent and waits; the time shown jumps back or forward without a user action; a window falls out of step with the machine.
5. **The server is held**: any single action that keeps GasEngineR busy for more than about 5 seconds (a change normally takes under one). Report the action and the time; do not repeat it.
6. **A state the user cannot leave** without closing the tab.
7. **A message that misleads**, or none where the app silently did something other than what was asked.
8. **Untrusted input trusted**: a link, a reload store or a browser message that makes the server do more work than its limits allow, read outside the case, or put text unescaped into the page.

Not failures: the hypoxia stop; the browser's pop-up blocker stopping the second or third window of Tile (the button says so); the GasEngineR tab not moving itself when tiled (the button says so); anything in section 6.

---

## 3. Numbers to hold it to

These are for the default patient (70 kg, 170 cm, 40 years, male, *Adjust weight to fat-free mass* ticked) at sea level and normal physiology. A difference in the last digit shown is not a finding; a larger one is.

| What | Expected |
|---|---|
| A fresh page | Ventilator 6.2 L/min (fresh gas compensation), air 6.2 L/min, oxygen 0, nitrous oxide 0, sevoflurane dial 0; settling at PaCO2 40 mmHg, end-tidal CO2 about 35, FiO2 20.9%, SpO2 about 95%; no alarm once settled |
| ▲▼ on a flowmeter or the ventilator | steps of 0.1 L/min below 1 L/min and 0.5 from there; flowmeters held to 0-15 L/min, the ventilator to 0-30 L/min |
| ▲▼ on the vaporizer | 0.5% steps (desflurane 1%), held to the dial's maximum |
| Alarms | high: apnea, SpO2 below 90%, inspired O2 below 18%; medium: end-tidal CO2 above 50 or below 30 mmHg while ventilated, inspired CO2 above 5 mmHg, MAC above 2 |
| Fresh gas 0.5, 1, 2, 10 L/min at the default ventilator | rebreathed share about 88%, 77%, 57%, 0% |
| Any teaching case | what stanpumpR draws for the same scenario at the same times (open `https://stanpumpr.io/?scenario=<id>` beside it), within the engine's step error, about a tenth of a percent of the value |
| *Open in stanpumpR* at time T | stanpumpR's plot of the case to T equals what GasEngineR showed up to T |
| A reload at time T | the same case, opened at T, the same agent drawn |
| A share link made at T | in a fresh tab, the same case opened at T; settings past T absent |
| Speed | at most 1 s = 2 min; the run never stops to wait for the server at any speed |

---

## 4. The audit

There are nine parts, ordered roughly by how soon a user meets each. If your time is short, do G1 to G4 and say so.

**G1. The machine's controls.**
- Press every ▲ and ▼ from its minimum to its maximum.
- Press them rapidly, many times a second, while playing and while paused.
- Open sevoflurane, then switch the chip to desflurane and isoflurane with the dial above 0.
- Turn nitrous oxide on with no vaporizer open.
- Turn every flow to 0.
- Turn the ventilator to 0, then back.

After each, check that the screen shows what was set, that the 2D, 3D and graphs windows agree, and that the alarms say what section 3 says. Look for a setting that "sticks" at a value the user did not ask for (the screen shows a pending value until the server's run arrives).

**G2. Time.**
- Play at every speed, including the fastest, for several simulated hours. Does it ever stall?
- Drag the time bar back and change a setting there. Is everything after it dropped, and nothing before it?
- Drag back and forth many times quickly, then change a setting while dragging.
- Pause, change a setting, then Play.
- Stop.
- Play to a hypoxia stop, then rewind before it and rescue the case.
- Leave the tab in the background for ten minutes, then return.
- Run past `GAS_LIVE_MAX_MINUTES` (720 minutes).

**G3. The physiology panel.**
- For each control, at its extremes and in combination (shunt 50% with hemoglobin 4 at 7,000 m; temperature 28 °C with metabolism 2; cardiac output 0.1), press *Apply at the time shown* and check the direction and size of the response.
- Apply twice at one time, and at a time before an earlier Apply.
- Change only the I:E ratio, which runs the case again from 0.
- Change the cardiac output, which splits the vessel-rich group.
- Press *Start again with this patient* at weight 1 kg and at 250 kg, and at age 0.
- Type out-of-range and non-numeric values into the patient's fields.

**G4. Fidelity to stanpumpR.**
- Open each teaching case in GasEngineR and stanpumpR's own scenario beside it, and compare at least five quantities at three times. Fill in the table of section 8.
- Build a case in GasEngineR by hand, *Open in stanpumpR*, and compare again.
- Take a stanpumpR case with **Continue in GasEngineR** and compare.

**G5. Reload, links and sharing.**
- Reload at every stage: during play, after a rewind, after an Apply, after an agent change, mid-hypoxia stop, after *Start again*.
- Duplicate the tab.
- Copy a share link, open it in a private window, and change the case on each side.
- Open `?case=` with a valid id, an unknown id, an empty one, and two of them.
- Edit a share link by hand: remove a parameter, repeat one, give a wrong type, enlarge a dose to 1e9, use clock time, include an intravenous drug. A link keeps at most `MAX_DOSE_ROWS - 1` (499) rows (`R/gasEngineLink.R`, `gasLiveFromLink()`): try 499 and 500. The tab's own reload store keeps up to `GAS_LIVE_MAX_ROWS` (5,000): test that limit separately, through reloads after many settings, or by editing the stored case in `sessionStorage` (key `gasEngineCase`).

Does each refusal say what it refused, and does nothing slip past the limits?

**G6. Windows.**
- Open 3D, Graphs and Tile, and play, pause, drag and change settings with all four windows open. Are the windows still in step?
- Close a companion window and reopen it.
- Change the agent, which closes the companions.
- Reload the GasEngineR page with companions open.
- Press Tile twice, after moving windows, after switching the frame to 2D, and with pop-ups blocked.
- Is any label, button or tile clipped or overlapping at 800 × 600, 1280 × 720, 1920 × 1080 and on a phone at 390 × 844, held upright and sideways?

**G7. The server's limits.**
- Time each action: a change, an Apply, an agent change, a teaching case, a reload at T = 600 minutes, the fastest speed's request for more, an I:E change late in a long case.
- From the code, find any input (a link, the reload store, a `gasControl`, `gasMore`, `gasApplyAt` or `gasShareAt` message, which the page's own script sends and a forged browser message can too) that can make the server run longer than these limits intend.

Do this from reading and a local copy, not by flooding production.

**G8. Reading the code.**
- `gasLiveSet()`, `gasLiveRewind()`, `gasLiveFrom()` and the saved-state bookkeeping (`saved`, `savedTimes`, `stopped`, `end`, `agents`): find a sequence that leaves them inconsistent.
- `gasLiveFromLink()` and `gasLiveFromAddress()`: find untrusted input that is used before it is checked.
- `inst/www/gas-engine.js`: find a message accepted from a source it should not trust, or a race between a load and an extension (`awaiting`, `generation`).
- `Player.extend()` and `joinRuns()`: find an extension that misaligns series of different lengths, or that the player applies to the wrong run.
- `advanceClosedFormGas()`'s `start =`/`endState`: find a state the engine carries between intervals that a resumed run drops. `tests/testthat/test-gas-resume.R` holds the known ones.

**G9. The help page.** Read `inst/app-help/gas-engine-r.md` against the app. Report every statement the app contradicts.

**Limits on what you do to the production app. These are firm.**
- **Work sequentially, one session at a time.** Do no load testing, scripted floods or server fuzzing: other people use the app. If an action holds the server for more than 5 seconds, report it and do not repeat it.
- Enter no real patient's data.
- If you can run it locally from the pinned commit (`devtools::load_all(); run_gas_app()`), do the heavy or repetitive work there, and say which findings came from the local copy and which from production.

---

## 5. Rules of evidence

Earlier external reviews of this code produced confident claims that were false: quoted code that was not in the file, numbers called "exact match" that did not match, and mechanisms invented to explain a real symptom.

1. **Every behaviour is a sequence Claude can repeat.** Give:
   - the browser, its version and each window's size;
   - from a fresh page load, every click and every value typed, in order, with the time shown on the machine at each step;
   - what was on screen;
   - what you expected, and why.

   "Sometimes it stalls" is not a finding.
2. **Every code finding is anchored.** Give the file path and line numbers at the pinned commit, for example `R/gasEngineLive.R:120-134`, and quote the exact lines, copied, not retyped. If you did not read the code, say so and report the behaviour alone.
3. **Every document finding is anchored** the same way, with the sentence quoted and what the app showed.
4. **Keep observation and explanation apart.** Say what you saw, then, labelled as a hypothesis, why you think it happened.
5. **Never write "verified", "exact match" or "identical"** unless you compared the two values digit by digit, and show both.
6. **Quantify**: how wrong, for which patient and settings, at which time.
7. **Say what you could not do.**

---

## 6. Already settled: do not report

These are Dr Shafer's decisions or known open questions, each recorded in `AGENTS.md`. Report one only if the app does not do what was decided.

- GasEngineR has no time until threshold (stanpumpR's alone).
- The hypoxia stop at SpO2 50%, and nothing run past it.
- A change at an earlier time drops everything set after it.
- An agent change, or a saved state the engine refuses (a change of cardiac output), runs the case again from 0.
- The capnogram is drawn, not simulated; there is no tidal volume or breaths per minute.
- The flowmeters and vaporizer show what the user set, never a converted value.
- The machine screen's end-tidal values are diluted by the alveolar dead space (90% alveolar, 10% inspired), as a monitor reads them. The 2D and 3D views show the alveolar value labelled "end-tidal".
- Nothing is kept on the server; a case lives in the tab's `sessionStorage` and in links.
- Tile cannot move the GasEngineR tab itself, and a browser blocks the second and third pop-up of a click unless pop-ups are allowed.
- In Tile, a window that opened but never finished loading counts as open; close it and click again.
- The alarm limits in section 3 are Claude's choices awaiting Dr Shafer's review; report a limit only if the screen does not apply it.
- `cube()`, the closed-form solvers, and the GasMan comparison are out of scope.

---

## 7. Reminders

- **The newest code is the most suspect.** Tile, the alarms, the share link, the reload store, the fast-play request for more, and the physiology panel's Apply were each built in a day.
- **Look beside each finding for a larger defect.** In earlier audits of this code, the more serious problem often lay next to the one first noticed.
- **Triage by who would meet it.** A wrong number a resident sees at the head of the table outranks a crash that needs a forged message. Say which yours is.

---

## 8. What to deliver

**One Markdown file**, named `gasenginer-audit-<auditor>-<YYYY-MM-DD>.md`, with the model and version you are in its first line. If your environment can create files, attach it; if not, put the whole report in one fenced `markdown` block. If you run out of room, stop at a finding's end and say so; you will be asked to continue.

```markdown
# GasEngineR audit: <auditor and model version>, <date>

## Scope and access
- Commit read; whether I used production, a local copy, or both
- Browser(s), versions, window sizes; how many windows at once; touch or not; console readable or not
- Could I run R? JavaScript? Read the repository?
- Time spent on each of G1-G9

## Executive summary
(at most 10 bullets, most important first)

## Findings at a glance
| ID | Part | Failure kind (section 2, 1-8) | Severity | Reproduced n of m | Title |
|---|---|---|---|---|---|

## Findings
### G1-01: <title>
- **Failure kind:**
- **Severity:** S1 (a user doing ordinary things gets a wrong number, loses the case or loses the session) / S2 (an unusual but plausible sequence) / S3 (a forged link or message, or cosmetic)
- **Where seen:** production / local at <commit>
- **Browser and window sizes:**
- **Steps:**
- **What was on screen:** (numbers, messages, console errors copied exactly)
- **What I expected, and why:**
- **Reproduced:** n of m tries
- **Hypothesis (labelled as one):** with `path:lines` and the exact lines quoted, if you read the code
- **Proposed change:** minimal
- **Confidence:** high/medium/low, and what would change your mind

## G4: fidelity to stanpumpR
| Case | Time (min) | Quantity | GasEngineR machine | GasEngineR graphs | stanpumpR plot | Agree? |
|---|---|---|---|---|---|---|

## G7: timings
| Action | Case length at the time | Seconds busy |
|---|---|---|

## What held
(what you attacked that did not break, with enough of the steps that it need not be tried again)

## What I did not check
```
