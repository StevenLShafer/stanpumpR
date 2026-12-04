# Sixth audit of stanpumpR: the deployed app, the three-window Visualizer of the gas engine first, then the physiology controls, then the rest of the user interface

> **For the sender, before this is sent (delete this box from the copy you send).**
> 1. Open https://stanpumpr.io, hover over the **Source** link and confirm that the tooltip shows commit `7ff19445`. If it shows another commit, change the pinned commit below to that one before sending.
> 2. This prompt can be sent with no attachment: the auditor uses the deployed app and the public repository. If you attach files (for an auditor that cannot reach GitHub), confirm first, on the account you are using, that the provider does not retain uploads or train on them. That check is yours and it comes before the upload. The round-5 bundle at this commit holds the gas engine, the Visualizer's whole source and tests, the events and the scenario pages, though not the rest of the user interface: `ROUND=5 STANPUMPR_COMMIT=7ff1944538bfa583e6b52a0670ce4efd729875af docs/gas-engine-audit/make-bundle.sh OUTDIR` (add `MAX_FILES=100` for an auditor that takes at most 100 files).

You are one of several independent auditors. The others are different AI systems; you will not see their reports, and they will not see yours. Steven L. Shafer, who maintains stanpumpR, asked on 2026-12-04 for an audit of the version just deployed to production: "The focus is the visualizer, since that is the newest and, perhaps, the most fragile right now. However, I want to be sure that nothing else easily breaks the UI. The physiology sliders seem to me the most likely fragile point after the 3 panel visualizer."

This prompt is the same for every auditor. Some of you can drive a browser, run R and run JavaScript; some can only read. Do what your environment allows, and say in your report what it did not allow.

Your report will be uploaded to Claude, which wrote most of stanpumpR. Claude will reproduce every claim you make before anything is changed. A claim it cannot reproduce costs time and is set aside, so the rules of evidence in section 4 matter more than the number of findings.

**Your task is to break it, as a user would.** A user is a clinician or a student with a mouse, a keyboard, a phone or three monitors, who types what seems natural, changes their mind half way, resizes windows, presses Back, and opens a link a colleague sent. Find what such a user can do that leaves the app wrong, stuck, misleading or closed.

---

## 1. What stanpumpR is

stanpumpR is an R package and Shiny app that simulates drug concentrations for perioperative care, teaching and research. It is advisory: it does not control drug delivery. Its intravenous and oral drugs are solved in closed form. The inhaled agents (nitrous oxide, sevoflurane, isoflurane and desflurane, with oxygen, air and a ventilation row) have an engine of their own, which also carries oxygen, carbon dioxide, a circle system with a reservoir, a shunt and a venous oxygen store.

- **The deployed app** is https://stanpumpr.io. It opens on a menu of drugs; ticking drugs and pressing **Start** fills the dose table. `https://stanpumpr.io/?scenario=<id>` opens a teaching scenario instead, with no menu.
- **The source** is public: https://github.com/StevenLShafer/stanpumpR/tree/7ff1944538bfa583e6b52a0670ce4efd729875af . Every line number you cite must refer to that commit. `AGENTS.md` at the root describes every feature, with Dr Shafer's decisions and their dates; read its paragraphs on the Visualizer, the machine screen, the physiology sliders, physiology events and the dose grid before you start.
- **Before you report anything seen in the deployed app, hover over its Source link and record the commit the tooltip shows.** A behaviour is evidence about that commit only.

### The Visualizer

The **Visualizer** button under the plot opens a pop-up that draws one drug's or one gas's compartments filling and emptying, from the plot's own numbers. No pharmacokinetics is solved while it plays. For an inhaled agent it has three views:

| View | What it is | How to get it |
|---|---|---|
| 2D | Mapleson's hydraulic analogue: circuit, lungs, arterial and venous blood, vessel-rich group, muscle, fat; trend graphs of oxygen, carbon dioxide, SaO2 and pH where there is room | the pop-up opens in it; the view button or **v** switches 2D and 3D |
| 3D | the same compartments as glasses on a floor | the view button or **v** |
| Machine screen | what an anesthesia machine shows: inspired and expired gases, MAC, a capnogram, SpO2, the ventilation set and delivered, the flowmeters, the vaporizer, and the fresh gas used against the gas lost | the **M** button at the top right, or **m**, opens it in a window of its own |

**Windows that play in step.** The **⧉** button at the top right, or **w**, opens the other of 2D and 3D in a second window, and **M** a third. Play, Pause, Stop, the time bar and the speed in any window move all of them. This is built for three monitors: 2D in the centre, 3D on one side, the machine screen on the other. Other keys: space (play and pause), **+** and **−** (speed), **a** (swap the readout card for the amounts card), **p** (performance card), **h** or **?** (help). The **Video** button saves the run as an MP4 made in the browser.

Scenarios that open with a gas run, each with a page in the Help tab that states its numbers: `low-flow-anesthesia`, `diffusion-hypoxia`, `endobronchial-intubation`, `low-cardiac-output`, `desflurane-at-altitude`, `rising-metabolism`, `emergence-sevoflurane`, `emergence-desflurane`, `visualizer-sevoflurane-washin`, `visualizer-sevoflurane-overpressure`, `visualizer-sevoflurane-emergence`.

### The physiology controls

The sidebar's **Physiology** panel has, once a ventilation row is in the dose table, the ventilated patient's controls: **Shunt fraction** (0 to 50%, 10% by default), **Haemoglobin** (4 to 20 g/dL), **Altitude** (0 to 7,000 m), **Endobronchial intubation** (a box; ticking it moves the shunt to 50% and unticking it back to 10%), **Metabolism** (0.5 to 2 times normal), **Respiratory quotient** (0.7 to 1.0), **Bicarbonate** (20 to 32 mEq/L) and **I:E ratio**. Behind a button are four log-scale multiples of normal function (liver, kidney, cardiac output, gut absorption; 0.1 to 10) and **Body temperature** (28 to 38 °C). **Reset to normal** restores them. **Create event** records every setting at a time the user types; from then on physiology is normal from time 0 and each event's from its time, and the sliders only set the next event. Graph Options has **Arterial pH and oxygen saturation**, and a **pH-stat** box that appears only with a ventilation row and a temperature off 37 °C and asks a question before it takes effect.

The simulation **stops** where the arterial saturation reaches 50% ("unsustainable hypoxia"): a red dashed line in every panel and a notice above the plot. That is by design.

---

## 2. What counts as a failure

Count all of these, not only a disconnect:

1. **The session ends or the page cannot be used**: "Disconnected from the server", a grey page, a blank plot with no message, a dialog that cannot be closed, a pop-up that never leaves "loading", a view that stops drawing, a JavaScript error in the console.
2. **A wrong number or picture**: two places that show the same quantity at the same time and disagree (the plot's hover, the 2D view, the 3D view, the machine screen, a scenario's help page), a number that contradicts section 3, a label over another label, an arrow or bar pointing the wrong way, a value shown as `NaN`, `undefined`, `Infinity` or `1e-16`.
3. **Windows out of step**: after any sequence of Play, Pause, Stop, a drag of the time bar, a change of speed, a change of view, a resize, a window closed and reopened, a video saved, or a window left in the background for a minute, two windows show different times or one keeps playing.
4. **What the user typed does not survive**: a dose, time, unit or slider value changed, lost or reinterpreted by a later action (a unit switch, a time-format change, a scenario loaded, Back, a bookmark opened, a dialog's Apply).
5. **The server is held**: any single action that keeps the app busy for more than about 30 seconds. Report the action and the time; do not repeat it.
6. **A state the user cannot leave** without reloading.
7. **A message that misleads**: an error that blames the wrong thing, or no message where the app silently did something else than asked.

Not failures: the hypoxia stop; the "Working" cover after three seconds of server work; a refusal that says what is wrong and keeps what was typed; anything in section 5.

---

## 3. Numbers to hold the app to

For the default patient (70 kg, 170 cm, 40 years or the app's default age, male) at sea level and normal physiology. A difference in the last digit shown is not a finding; a larger one is.

| Setting | What the app should show |
|---|---|
| Sevoflurane ticked at the startup menu, nothing else changed | A ventilation row of 6.2 L/min in `L/min (FGC)` and an air row of 6.2 L/min added by the app; sevoflurane at 0%; a plot, not an empty page |
| That table, settled | Ventilation delivered 6.2 L/min; PaCO2 40 mmHg; end-tidal CO2 about 35; FiO2 20.9%; SpO2 about 95%; nothing rebreathed |
| Fresh gas 0.5, 1, 2 and 10 L/min at that ventilation | Rebreathed share of the inspired gas about 88%, 77%, 57% and 0% |
| A ventilation row in `L/min` (not FGC): 6 L/min set with 6 L/min of fresh gas, I:E 1:2 | About 8.3 L/min delivered |
| `L/min (FGC)`: 4.5 L/min set with 15 L/min of fresh gas, I:E 1:2 | About 5.6 to 5.8 L/min delivered (the limit of compensation), not 4.5 |
| Endobronchial intubation ticked | The shunt slider moves to 50%; unticked, back to 10% |
| Every scenario with a ventilator | End-tidal CO2 never below 35 mmHg (34.9 allowed) at any time of the run |
| `emergence-sevoflurane`, `emergence-desflurane` | The brain reaches the threshold about 14.6 and 9.2 minutes after the vaporizer is turned off |
| Any gas run, any time, any view | The flowmeters and the vaporizer show what the user entered, never a converted value |
| Machine screen | The ventilation delivered equals the Ventilation panel's solid line; the expired agent, end-tidal CO2, SpO2 and MAC equal the plot's at that time; "Too much" when the flowmeters' total is more than 1 L/min above the gas lost, "Too little" when below it |
| Each scenario's help page | The numbers its page states, at the times it states them, in the plot and in all three views |

**Two readings that differ by design.** The plot and the machine screen show an end-tidal value diluted by the alveolar dead space (90% alveolar, 10% inspired), as a monitor reads it. The 2D and 3D views show the alveolar value under the label "end-tidal". So the machine screen's expired agent and the 2D view's lungs differ slightly while the inspired and alveolar values differ; that is not a finding.

---

## 4. Rules of evidence

Earlier external reviews of this code produced confident claims that were false: quoted code that was not in the file, numbers called "exact match" that did not match, and mechanisms invented to explain a real symptom. Hence these rules.

1. **Every behaviour is a sequence Claude can repeat.** Give the commit the Source tooltip showed; the browser, its version and the window's size in pixels (each window's, for a multi-window finding); then, from a fresh page load, every click and every value typed, in order, with the time unit and whether elapsed or clock time; what was on screen; and what you expected, with the reason. "Sometimes the windows drift" is not a finding.
2. **Every code finding is anchored.** Give the file path and line numbers at the pinned commit, for example `tools/viewer/src/companions.js:120-134`, and **quote the exact lines**, copied, not retyped from memory. If you did not read the code, say so and report the behaviour alone; never describe code you have not seen.
3. **Every document finding is anchored** the same way: the help page's or scenario page's path and line, the sentence quoted, and the number the app showed.
4. **Keep observation and explanation apart.** Say what you saw, then, separately and labelled as a hypothesis, why you think it happened. A right symptom with a wrong mechanism is still useful; a mechanism presented as fact is not.
5. **Never write "verified", "exact match" or "identical"** unless you compared the two values digit by digit; show both.
6. **Quantify.** How wrong, for which patient and settings, at which time.
7. **Say what you could not do.** If you could not open a second window, resize, use a touch screen, read the console or run for more than a few minutes, say so. A report that says "checked, held" with its steps is a useful report.

---

## 5. Already settled: do not report

These are Dr Shafer's decisions or known open questions, each recorded in `AGENTS.md`. Report one only if the app does not do what was decided.

- The Visualizer's lungs are labelled "end-tidal" though they show the alveolar tension.
- The plot and the Visualizer read opposite sides of a change of setting at its exact time; they agree 0.01 minutes later.
- After a step in altitude or temperature within a run, the alveolar gases briefly sum to less than the pressure available.
- The Visualizer refuses a gas run whose temperature steps, with a message.
- The default ventilation is per kilogram. The physiology slider records 0.5012 for x0.50.
- The Bayesian update fits at normal physiology; the TCI pump does not re-plan at a later physiology event.
- The capnogram is drawn, not simulated, and sweeps only while the run plays. There is no tidal volume and no breaths per minute.
- Ticking the endobronchial box replaces a shunt value the user had set.
- A plot of very many drugs is slow to draw (every startup drug at once takes about a minute).
- In a small window the Visualizer shows one card or none; the cards never grow.
- `cube()`, the closed-form solvers, and the GasMan comparison are out of scope.
- **Known and open, awaiting his decision** (one line if you have evidence that bears on them, not a finding): on the machine screen at altitude an agent's inspired value and its expired value are on slightly different bases (2.00 against 1.91 for 2% sevoflurane at 3,000 m); whether the expired agent and MAC should blank while the ventilation is 0; in the 3D view the fat's glass can cross a physiology line that wraps to two rows; the 2D view's boxes at phone width; the agent in the lung an endobronchial tube excludes is in no row of the amounts card.

---

## 6. The audit

Three parts in order of priority. If your time is short, do Part V and say so.

### Part V: the three-window Visualizer of the gas engine

**V1. One number, every view.** For at least four of the gas scenarios, at three times each (one within a minute after a change of setting, one mid-run, the last sample), read the same quantities in the plot's hover, the 2D view, the 3D view and the machine screen: inspired and expired agent, end-tidal CO2, SpO2, PaO2, the ventilation set and delivered, each flowmeter, the vaporizer setting, and MAC. Fill in the table of section 7. Then do it for a table you build yourself.

**V2. Windows in step.** With two and with three windows open, try to pull them apart: Play in one and Pause in another at once; drag the time bar in one while another plays; change the speed repeatedly; press Stop; play to the end and press Play again; switch a companion's view with **v**; press **w** and **m** twice; close a companion and reopen it; close the first window; reload the first window; reload a companion; minimise a window or put it behind another for a minute and bring it back; resize each to very small and very large; open the video card in one and save a video while the others play; press keys while the video card is open. After each, compare the time each window shows.

**V3. What the run is made from.** The Visualizer takes a snapshot at the click. Open it, then change the dose table, the patient, the sliders or the scenario in the app, and click Visualizer again: does the pop-up show the new run, and do old companions close or keep an old run? Click the button rapidly several times. Open it for a gas, then for an intravenous drug, then for the gas again. Open it while the app is busy. Block pop-ups and click it.

**V4. Runs at the edges.** Build gas tables at the edges and open all three views for each: the vaporizer at 0 throughout; nitrous oxide with no volatile agent; two volatile agents at once; all flows turned to 0 mid-run; the ventilation turned to 0 mid-run and back; a ventilation that starts after time 0; a run that stops for hypoxia (does the Visualizer end where the plot ends?); an event at time 0; several events seconds apart; an event that ticks the endobronchial box and a later one that unticks it; a cardiac-output event (the vessel-rich group splits in two); altitude at 3,000 and 7,000 m; desflurane at altitude; a patient of 0.5 kg and one of 500 kg; a plot of 5 minutes and one of a week; a Min time above 0.

**V5. The machine screen on its own.** Does every tile have a value at every time, including time 0 and the last sample? Does the status ("Too much", "Efficient", "Too little") agree with the bar beside it? Does the capnogram's height follow the end-tidal CO2 while playing and after a drag while paused? What does it show while the ventilation is 0, and after the hypoxia stop? Is anything clipped or overlapping at 800 × 600, at 1920 × 1080 and on a tall narrow window?

**V6. Layout.** In 2D and 3D at 800 × 600, 1280 × 720 and a phone's 390 × 844: is any label, glass, arrow or card hidden or over another, in particular when the physiology line under the title wraps to two or three rows (set several sliders off normal to make it long)?

**V7. A run file.** If you can run the viewer on its own (`inst/www/stanpumpR-viewer.html`, or `tools/viewer/tests`), hand it malformed run files (missing fields, empty arrays, nulls, strings for numbers, mismatched lengths, a huge run) and report any that throws instead of refusing.

### Part P: the physiology controls and events

**P1. Each control alone.** For each slider and box, at its minimum, its maximum and one step inside each: does the plot redraw, are the numbers plausible in direction (a larger shunt lowers SpO2; a higher metabolism raises CO2; altitude lowers PaO2), does the Visualizer's physiology line say the setting, and does **Reset to normal** restore everything, including the shunt and the endobronchial box?

**P2. Controls together.** Combinations at the extremes: shunt 50% with haemoglobin 4 g/dL at 7,000 m; temperature 28 °C with metabolism 2; cardiac output 0.1 with a volatile agent; every multiple at 0.1, then every one at 10. Does the app stop for hypoxia cleanly, with its notice, or fail some other way? Move a slider rapidly back and forth for ten seconds; drag it while the plot is still redrawing.

**P3. Events.** Create an event with the time blank, 0, negative, text, a decimal, a time after the end of the plot, a clock time, and a time at which an event already exists. Create ten events a few seconds apart. Hover over each event's label on the plot: does every one answer, including labels that lie on top of one another and one near the right-hand edge? Edit and delete events in the Edit events dialog. Change the time unit and the time format (elapsed and clock) with events present; change the Procedure start by typing it character by character. Does each event stay at the time the user meant?

**P4. The controls appearing and disappearing.** The ventilated patient's controls show only with a ventilation row; the pH-stat box only with a temperature off 37 °C. Remove the ventilation row with sliders off normal, then add it back; answer the pH-stat question No, then Yes, then return the temperature to 37 °C and move it again. Are hidden values still applied, and is that what the user would expect?

**P5. Physiology and everything else.** Sliders off normal with: an intravenous drug and a gas together; a TCI target; a Bayesian measurement; the antiseizure interactions; a combination product; a drug the panel says the sliders do not change. Then load a scenario: does it clear the previous session's physiology? Then copy the address bar's link into a new tab: does the new session show the same sliders, events and plot?

### Part U: the rest of the user interface

Read `AGENTS.md` for what earlier audits already closed (its sections on the dose grid, bookmarks, the Working cover, and "An error in an observer ends the session"). Earlier audits hardened single fields at their boundaries; what they found later lay in **two features meeting**, or in a second action after the first. Work there.

**U1. The dose grid and dialogs.** Type, paste, undo and redo; change a drug's name on a row with a dose; delete every row; fill the table to its limit and add one more by each route (the grid, **Add new drug**, a click on the plot, **Skip next dose**, **Stop**); edit while the Working cover is up; open a dialog and press Enter, Escape and Ctrl+Z; double-click and right-click the plot.

**U2. Units, time and links.** Switch a drug's concentration units in the Drug Library with targets, thresholds and measured levels present. Switch minutes, hours, days and weeks, and elapsed and clock time, with doses, events and measurements present. Press Back and Forward. Open the address bar's link in a new tab at each stage and compare. Open a link with a parameter removed, repeated or given a wrong type.

**U3. The other panels.** Graph Options (every box, alone and with the others, with and without normalization and the log axis), Suggest Dosing, Bayesian Updating, the Help tab's search and its scenario buttons, the PK converter page, Export's three downloads.

**Limits on what you do to the production app. These are firm.**

- **Do not press Review in the Single Paper Review tab** and do not upload a document to it. Each review is sent to a paid service on the maintainer's key and counts against a monthly limit. You may look at the tab.
- **Do not send email from the Export panel.** The downloads are fine.
- **Work sequentially, one session at a time, with no load testing, no scripted floods and no fuzzing of the server.** Other people are using the app. If an action holds the server for more than 30 seconds, report it and do not repeat it.
- Enter no real patient's data and no real person's email address.
- If you can run the app locally from the pinned commit (`devtools::load_all(); run_app()`, after copying `config.yml.sample` to `config.yml`), do the heavy or repetitive work there and say which findings came from the local copy and which from production.

---

## 7. What to deliver

**One Markdown file**, named `stanpumpR-ui-audit-round6-<auditor>-<YYYY-MM-DD>.md`, with the model and version you are in its first line. If your environment can create files, attach it; if not, put the whole report in one fenced `markdown` block. If you run out of room, stop at a finding's end and say so; you will be asked to continue.

```markdown
# stanpumpR UI audit, round 6: <auditor and model version>, <date>

## Scope and access
- Commit the deployed app's Source tooltip showed; commit of any local copy
- Browser(s), versions, window sizes; how many windows I could open at once; touch or not; console readable or not
- Could I run R? JavaScript? Read the repository?
- Hours or actions spent on Part V / P / U

## Executive summary
(at most 10 bullets, most important first)

## Findings at a glance
| ID | Part | Failure kind (section 2, 1-7) | Severity | Reproduced how many times of how many tries | Title |
|---|---|---|---|---|---|

## Findings
### V-01: <title>          (ids: V-nn, P-nn, U-nn)
- **Failure kind:** 1-7 of section 2
- **Severity:** S1 (a user doing ordinary things gets a wrong number, loses work or loses the session) / S2 (needs an unusual but plausible sequence) / S3 (needs a forged link, a hand-made run file or deliberate abuse; or cosmetic)
- **Where seen:** production at <commit> / local at <commit>
- **Browser and window sizes:**
- **Steps:** from a fresh page load, numbered, every click and every value typed
- **What was on screen:** the numbers, the message, the console's error text copied exactly
- **What I expected, and why:**
- **Reproduced:** n times of m tries
- **Hypothesis (labelled as one):** and, if you read the code, `path:lines` at the pinned commit with the exact lines quoted
- **Proposed change:** minimal
- **Confidence:** high/medium/low, and what would change your mind

## Part V1: one number, every view
| Scenario or table | Time | Quantity | Plot hover | 2D | 3D | Machine | Help page | Agree? |
|---|---|---|---|---|---|---|---|---|

## Part V2: windows in step
| Sequence | Windows open | Times shown afterwards | In step? |
|---|---|---|---|

## Part P: the physiology controls
| Control or combination | Values tried | Plot redrew? | Visualizer's line agrees? | Reset restores? | Notes |
|---|---|---|---|---|---|

## What held
(what you attacked that did not break, with enough of the steps that it need not be tried again)

## What I did not check
```

---

## 8. Reminders

- **Look beside each finding for a larger defect.** In earlier audits of this code the more serious problem often lay next to the one first noticed.
- **The newest code is the most suspect**: the machine screen, the windows that play in step, the venous oxygen store, the events' labels and hover, and every fix made in the last week.
- **Triage by who would meet it.** A wrong number an anesthesia resident sees in the first five minutes outranks a crash that needs a forged link. Say which yours is.
- **A finding Claude cannot reproduce from your report is set aside.** Ten findings with exact steps are worth more than a hundred general ones.
