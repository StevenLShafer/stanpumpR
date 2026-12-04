# Synced Visualizer windows and the anesthesia machine screen

Planned 2026-12-02 with Steven L. Shafer. The windows that play in step and the
hook for further views are built (pull request #1182, `tools/viewer/src/companions.js`),
the fresh gas compensation default is built (pull request #1186), and the machine
screen is built (2026-12-03; *What is built*, below).

**The use.** Plan a whole anesthetic (say two hours), open the Visualizer on a
gas run, and on three monitors show the 2D view in the centre (it has the most
information), the 3D view on one side and an **anesthesia machine screen** on
the other, all three playing in step. The machine screen teaches students how
stanpumpR's gas settings correspond to the machine they meet in the operating
room. Shafer's model is the Dräger Primus Infinity Empowered used at Stanford,
"as an illustration": "It is one of many." The screen follows stanpumpR's own
design, not the Primus's (`mockup.html`, `mockup.png`).

## Who builds what

| Part | Session | Where |
|---|---|---|
| Windows that play in step: the 2D window as a hub, companion windows in another view, a shared clock, companions closing when the hub closes or reloads, a hook for further views, the Visualizer's browser tests in CI | "stanpumpR visualizer window behavior" (branch `claude/sweet-bell-czvm6j`) | `tools/viewer/src`, `.github/workflows` |
| L/min (FGC) as the default ventilation unit; the teaching scenarios moved to FGC | "Gas Engine Expansion" | `R/input-tables.R`, `R/gasProperties.R`, scenarios |
| The whole-machine run (every gas, the flows, the ventilation, CO₂, SpO₂, the gas loss) | "Gas Engine Expansion" | `R/viewerRun.R` |
| The machine screen, a third view of the Visualizer page | "Gas Engine Expansion" | a new `tools/viewer/src/machine.js` registered through the hook |

## Decisions (Shafer, 2026-12-02)

- **In step.** Play, pause, stop, the time bar and the speed move every window. When the app sends a new run, the companions close (the hub reloads); they also close when the hub is closed.
- **Fresh gas compensation becomes the default** ventilation unit, because the Stanford Primus has a fresh gas decoupling valve. Air still starts at the ventilation's rate, so the screen opens reading "Too much": "It always is, because you need to have close to 0 rebreathing at the start of the case simply to get the inhaled anesthetic into the patient." The teaching scenarios move to FGC.
- **No tidal volume or breaths per minute** on the screen.
- **Fresh gas is shown as stanpumpR sets it**, a flow per gas, not the Primus's O₂ % and total flow: "That matches the Draeger display, and will match all anesthesia machines regardless of how the flows are set."
- **Thorpe tubes.** Each gas is drawn as a pair of digital Thorpe tubes, 0–1 and 0–10 L/min, after the older machines' two tubes: at 1 L/min or less the low tube reads the flow and the high tube is empty; above it the low tube's bob is pinned at the top and the high tube reads the flow.
- **Colours.** N₂O blue, air yellow, O₂ green (the US tank colours); the agents keep the international vaporizer colours (isoflurane purple, sevoflurane yellow, desflurane blue), although two match air and N₂O.
- **MAC** is the engine's own, adjusted for age (Mapleson 1996) and temperature, with Mapleson's MAC at 40 (not the Primus's 2.10% for sevoflurane), and labelled **"Age 50 Temp 37"**: "Draeger doesn't know the patient's temperature, so it has no choice. We have the choice." The Primus sums the expired multiples of each agent and N₂O, as stanpumpR's summed MAC does.
- **SpO₂** is on the screen, prominently: "The Primus doesn't know it, but it's immediately available on the monitor and the primary item anesthesiologists watch."
- **Fresh gas use.** Gas loss = the patient's uptake (oxygen consumed, nitrous oxide and agent taken up) (+ breathing-system leakage, which stanpumpR does not have). The CO₂ absorbed is shown beside it and not added: the patient exhaled it into the circle, so the circle loses nothing by absorbing it, and the engine's circuit runs short only below the oxygen and agent taken up (Devin's round-5 audit, V-01; until then it was added, which put the threshold at 0.48 L/min where the circuit sustains 0.27). **Too much** = total fresh gas more than 1 L/min above the gas loss (the Primus's econometer rule, IfU p. 152); **too little** below the gas loss. The total fresh gas is shown once, in the Fresh gas card; the bar's needle marks it.
- **A deficit is shown as stanpumpR's circle behaves.** The Primus draws room air to keep ventilating (FG LOW OR LEAK); that is a safety mechanism, and "we don't have a patient at risk, so we can tell it like it is."
- **Capnogram**: a schematic waveform, "to match expectations" (below).

## The screen (`mockup.html`; open it in a browser, the sweep runs)

Two rows aligned across the screen, in the Visualizer's dark colours; colour is
kept for the gases alone.

- **Gases** (top left): inspired and expired O₂, N₂O and each agent in volume %, then MAC with "Age *a* Temp *T*".
- **CO₂** (top right): the capnogram, with etCO₂ (large, mmHg) and inCO₂ beside it.
- **Fresh gas** (bottom left): the Thorpe tubes for N₂O, air and O₂ with their flows as set; the vaporizer's dial and setting; total fresh gas in large type.
- **SpO₂** with PaO₂, and **Ventilation** (minute ventilation delivered, the setting with "(FGC)" when compensated, the I:E ratio), side by side; below them **Fresh gas use**: the gas loss and its parts, the status ("Too much", "Efficient", "Too little"), and a log-scale bar from 0.1 to 16 L/min marking too little, efficient and too much, with a needle at the total fresh gas. The two halves are equal in height.

### The capnogram

Drawn, not simulated: its height follows the simulated etCO₂, its timing the
run's I:E ratio at 10 breaths per minute. The shape follows frames of a Primus
video Shafer supplied: after 0.5 s of dead-space gas a rounded rise,
`1 − 0.4 exp(−u/0.2 s) − 0.6 exp(−u/1.0 s)`, scaled to reach etCO₂ at the end of
expiration; at inspiration a near-vertical fall,
`0.85 exp(−u/0.08 s) + 0.15 exp(−u/0.25 s)`, flat at zero until the next breath.
The sweep crosses a 15 s screen (about 2.5 breaths) from left to right in real
(screen) time, with an erase gap of about 0.4 s: left of the gap is this pass,
right of it the last pass. In the build the sweep runs in screen time while the
case plays at the Visualizer's speed, so at a fast speed one breath spans
several minutes of the case and etCO₂ changes from breath to breath.

## The hook for the machine view

The synced-windows pull request gives the Visualizer page a registry of further
views, so the machine screen is one new file and never touches the clock code:

```js
// tools/viewer/src/machine.js
Views.register('machine', {
  element: 'machine',                  // id of the view's element in viewer.html
  label: 'Machine',                    // shown on the brand line when the view is shown
  canShow: run => run.kind === 'gas' && !!run.machine,  // whether this run can be drawn in the view
  setRun(run) {},                      // every run loaded, before the view is drawn
  show() {}, hide() {},                // the view shown or hidden
  resize() {},                         // after show(), and whenever the window changes size
  draw(state, T) {},                   // at every change of the time shown; T in the run's seconds (run.t)
  frame(ts, playing) {}                // every animation frame (the sweep runs in screen time)
});
```

`show()` can come before any run: a companion opens in its view before its run
arrives. A view registered after a run was loaded is handed that run at once.
A view that cannot show a newly loaded run gives way to the 2D view before
anything is drawn. Video saves only the 2D or 3D view and says so in another.
The w key opens only the other of 2D and 3D; the machine view needs its own
control calling `Companions.open('machine')`.

`Companions.open('machine')` opens the view in a companion window (or brings it
to the front), hands it the run and keeps it in step; a page opened with
`?view=machine` starts in that view. Adding the view also needs `machine.js` in
the file list of `tools/viewer/build/build.mjs`, its marker and element in
`tools/viewer/src/viewer.html`, and a control that calls `Companions.open`.
The whole-machine data belong in the gas run that `viewerGasRun()` sends.

## What is built (2026-12-03)

- **The whole-machine run**: `gasMachineRun()` (`R/gasMachine.R`) reads every
  series from the gas engine's own run, `gasDrugEntries()` keeps it in the gas
  run, and `viewerMachine()` (`R/viewerRun.R`) sends it as the run's `machine`
  part with the settings in force (`gasMachineSettings()`). A run in GasMan's
  mode has none. Tests `tests/testthat/test-gas-machine.R`.
- **The screen**: `tools/viewer/src/machine.js`, registered through the hook;
  the four cards of the mockup, laid out at 1200 × 800 and scaled to its window.
- **Its control**: the **Anesthesia Machine** button (the **M** button until 2026-12-04) at the top right of the first window, and
  the **m** key, shown only for a gas run with the `machine` part; each calls
  `Companions.open('machine')`. `?view=machine` opens in the view.
- **Tests**: `tools/viewer/tests/viewer-machine.test.mjs`.
- The flowmeters' flows and the vaporizer's setting are shown as entered; the
  ventilation shows the delivered value and the setting, with "(FGC)" for a
  compensated row (delivered as set, or the fresh gas entering during
  inspiration where that is more).

Not built: breathing-system leakage (stanpumpR's circle has none), a second
vaporizer dial, a capnogram in a saved video (Video saves only 2D or 3D).

### Open decisions

Chosen in the build, for Shafer to confirm or change:

1. **The capnogram sweeps only while the run plays.** Paused, it stands still.
   (A real monitor never stops; a paused case with a moving waveform seemed
   more confusing.)
2. **The gases' numbers**: nitrous oxide and the agents as the plot shows them
   (partial pressure in per cent of a sea-level atmosphere, the expired value
   with the alveolar dead space's tenth of inspired gas), oxygen in per cent of
   the dry gas, as the plot's oxygen panel is.
3. **One vaporizer dial**, of the agent open at the time shown (the higher
   setting if two are open; the one last open while all are closed).
4. **The status line** compares the flowmeters' total as set with the gas loss
   in the flowmeters' litres (dry, 20 °C). The vapour the vaporizer adds is not
   counted in the total fresh gas shown.
5. **The control**: an **M** button and the **m** key, and the screen only in a
   window of its own; the first window keeps its 2D or 3D view.
6. **inCO₂ is 0** throughout: the engine's absorber takes all of it.
7. **The screen's clock** is the time since the run's start, as the time bar's.

## Performance

Measured 2026-12-02 in headless Chromium on a 4-core cloud machine: the 2D view
playing `tools/viewer/examples/sevoflurane-washin.json` spent 1.95 ms of
JavaScript per frame (worst 2.8 ms); a live capnogram frame of the mockup
0.6 ms (95th percentile 0.8 ms). The 3D view cannot be measured without a GPU.
Windows that open one another share one JavaScript thread, so their frames add
up against the 16.7 ms of a 60 Hz frame. The machine screen should scale to
fill whatever monitor it is on (the mockup is drawn at 1200 × 800).

## Sources

- Dräger, *Instructions for use, Primus Infinity Empowered SW 4.5n* (9053434), supplied by Shafer on 2026-12-02: the econometer (p. 152), the MAC algorithm (pp. 147–149), fresh-gas setting (pp. 95–97), the displayed parameters (pp. 144–146).
- Shafer's screenshot of an earlier Primus screen and frames of a Primus video (2026-12-02), not kept here.
