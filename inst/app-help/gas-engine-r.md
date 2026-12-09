GasEngineR is a real-time gas simulator built on stanpumpR's own gas engine. Its controlling screen is the anesthesia machine: you set the flowmeters, the vaporizer and the ventilator while the case runs, as you would in the operating room, and the end-tidal gases, the MAC, the oxygen and the carbon dioxide answer as they would in a patient. It is a second app of the stanpumpR package, at an address of its own, so that it can be used where a plot against time is not what is wanted: at the head of the table, in a simulation center, or in a lecture.

## Teaching cases

**Teaching cases**, at the top of the panel beside the machine, opens a case ready to teach from: low-flow anesthesia, diffusion hypoxia, an endobronchial tube, a fall in cardiac output, desflurane at altitude, a doubled metabolism, nitrous oxide alone, wash-in and emergence. They are stanpumpR's own [teaching scenarios](help:scenarios/index) that run on the gas engine alone, so each has a page of its own in stanpumpR, linked under the menu, that explains what it shows. A case opens with its patient, its settings and its physiology events, and what the scenario does later (turning the flows down at 10 minutes, a tube slipping at 20) happens as the case reaches it. Change anything on the machine and the case is yours from that time on: what the scenario would have done after it is dropped, as with any change made at an earlier time.

## The machine screen

The screen is the Visualizer's anesthesia machine (see [Inhaled anesthetics](help:inhaled-agents)). Beside each setting are two blue buttons, ▼ and ▲, and until the first change a line under the screen says where they are:

- **Flowmeters**: oxygen, air and nitrous oxide, in L/min, up to 15 L/min each.
- **Vaporizer**: the agent shown on its chip; a click on the chip changes the agent. Only one vaporizer can be on at a time, as on a real machine. The 2D, 3D and graphs windows draw the vaporizer's agent, or nitrous oxide while no vaporizer is open, and so after a vaporizer is closed while nitrous oxide flows.
- **Ventilator**: the ventilation set, in L/min, with fresh gas compensation, the default in stanpumpR.

A change takes effect at the time the screen shows. The case runs in real time from the moment the page opens and keeps running until **Pause** is pressed; the speed and Pause are under the screen. The speed goes up to 1 second for 2 minutes, so a 30-minute wash-in or an emergence can be watched in a quarter of a minute: the engine works the case out as it plays, further ahead the faster it runs, and no faster than that, so it rarely has to stop and wait: a long case with physiology events is worked out again from the start, and can keep it waiting a few seconds. Opening a different agent's vaporizer draws the run again for that agent, in every window open beside it.

The **3D** button opens the gases' 3D view in a window of its own, playing in step with the machine; in that window, the **v** key switches between the 3D and 2D views. The **Graphs** button (or the **g** key) opens the graphs against time in a window of their own: the agent inspired, expired and in the brain, MAC, SpO<sub>2</sub>, oxygen, carbon dioxide, ventilation and pH, the case so far with a cursor at the time shown, and, drawn fainter, the minutes the engine has already worked out ahead, which is where the case goes unless something is changed. Close the window to put them away.

The **tile** button, the small picture of four squares beside **Graphs**, sets out the four windows of a case at once, one to each quarter of the screen: this window, with the machine, in the upper left, the 2D view in the upper right, the 3D view in the lower left and the graphs in the lower right. A browser lets a page open only one window for each click unless pop-ups are allowed for the site, so the first time it may open only one: allow pop-ups for gasenginer.io (the icon at the right of the address bar) and click the button again, which also puts back any window that was moved. A browser also does not let a page move its own tab, so this window stays where it is: put it in the upper left yourself (on Windows, the Windows key and the left arrow, then the Windows key and the up arrow). The windows open on the screen this window is on.

## Alarms

Like a real machine, the screen raises alarms in its header, the reading that raised each one in the same color:

- **High priority**, flashing red: **Apnea** (no ventilation), **SpO<sub>2</sub> low** (below 90%), **FiO<sub>2</sub> low** (inspired oxygen below 18%).
- **Medium priority**, yellow: **etCO<sub>2</sub> high** (above 50 mmHg) and **etCO<sub>2</sub> low** (below 30 mmHg) while the patient is ventilated, **inCO<sub>2</sub> high** (above 5 mmHg; the engine's carbon dioxide absorber never exhausts, so this one does not sound) and **MAC high** (above 2).

They are not silenced and have no limits to set: they are there to be noticed, and to be fixed at the machine. The same alarms show on the machine screen of stanpumpR's own Visualizer.

## On a phone or a tablet

GasEngineR works on a phone and a tablet. Held upright, the machine is at the top, as wide as the screen, and the panel is below it, to scroll to; on a phone the machine is small that way, so turn it sideways, where the machine fills the height and the panel is beside it. The arrows on the machine take a tap as they take a click.

## Time runs one way, and can be rewound

Time runs forward. But the time bar can be moved back, and a change made at an earlier time is a change from there: what was set after it is dropped, and the case runs on from the change. The engine keeps the state of the patient at every change, so a change to the machine runs on from there rather than running the whole case again. A case with physiology events is the exception: each change runs it again from the start, so a long case of that kind takes a few seconds to answer.

## A reload keeps the case

The browser tab keeps the case: the patient, every setting of the machine at every time, the physiology events and the I:E ratio, and the time shown. Reloading the page reopens the case where it was, with the agent each part of it was drawing. That is also how to recover from a dropped connection: when the page says it has lost the server, reload it. A case holds up to 5,000 settings. **Start again with this patient** starts a new case, and opening GasEngineR from a link (stanpumpR's **Continue in GasEngineR**) opens that link's case. The case is kept only in that tab, which forgets it when it is closed; nothing is kept on the server.

## The patient and the physiology

The panel beside the machine holds the patient (weight, height, age, sex and **Adjust weight to fat-free mass**: **Start again with this patient** starts a new case, and says where an entry was held to GasEngineR's limits) and the physiology: cardiac output, body temperature, altitude, hemoglobin, metabolism, shunt, endobronchial intubation, the dead space, the respiratory quotient, bicarbonate and the I:E ratio. When the time shown passes a physiology event, the panel shows the event in force, unless its controls have been moved. **Apply at the time shown** applies them from the time the machine shows, as a [physiology event](help:models/physiology) does in stanpumpR. Only the controls you moved change: the rest stay as they were at that time. The I:E ratio is one setting for the whole case, as in stanpumpR, so a new ratio runs the case again from the start; an Apply that changes only the ratio records no event.

The simulation stops for **unsustainable hypoxia** at an arterial saturation of 50%, as stanpumpR's does. GasEngineR has no time until threshold, which is stanpumpR's alone.

## Moving a case between GasEngineR and stanpumpR

A case moves both ways, through stanpumpR's own [link](help:sharing):

- **Open in stanpumpR**, in GasEngineR's panel, opens stanpumpR on the case up to the time shown: the patient, the ventilator, every flowmeter and vaporizer that was used, the physiology events and the I:E ratio, as a dose table and an event table you can edit. stanpumpR reads it as it reads any link, and applies its own rules for the gases.
- **Continue in GasEngineR**, in stanpumpR's [Export](help:export) panel, opens GasEngineR on the case on the screen: the patient, the gas rows of the dose table, the physiology events and the I:E ratio. Every other drug and event is left out, and GasEngineR says so. A dose table in clock time cannot be carried: switch the time display to elapsed time first. The link is shown only where GasEngineR has been deployed beside stanpumpR.

## Sharing a case

**Copy a link to this case** writes a link to GasEngineR that opens the case as it stands at the time shown, and at that time: the patient, the machine's settings, the physiology events and the I:E ratio. It is copied where the browser allows it, and shown under the button to copy by hand. Whoever opens it gets a copy of the case to run on their own; nothing is kept on the server, and changes on either side are not shared. Settings past the time shown, which the time bar had been moved back over, are not in the link.

A teaching case has a link of its own: GasEngineR's address followed by `?case=` and the case's name, as in `?case=low-flow-anesthesia`, opens that case from the start. The names are those of the scenarios' pages in stanpumpR.

## Acknowledgments

GasEngineR runs stanpumpR's gas engine, and so owes what that engine owes ([acknowledgments](help:models/gas-engine)).

**James H. Philip** created GasMan®, which taught a generation of anesthesiologists the uptake and distribution of the inhaled anesthetics and gave them the picture of it most of us now carry in our minds. GasMan was a critical step toward bringing the pharmacokinetics of the inhaled anesthetics into the operating room. GasEngineR, an anesthesia machine whose settings act on the simulated patient as they are made, is offered in the same spirit. The engine's structure, its standard patient and its tissue coefficients are GasMan's. Its departures from GasMan are stanpumpR's own, and Jim has not reviewed them.

**Richard H. Epstein**, of the University of Miami, validated the engine against GasMan through GasMan's API, and his review of 7 December 2026 shaped GasEngineR directly: the graphs in a window of their own, the layout for a phone or a tablet, the dead space control, and the API for running the engine at scale all came from it. Steven Shafer is deeply grateful to both.

## Running it yourself

GasEngineR runs from R with the package installed:

```r
stanpumpR::run_gas_app()
```

`run_gas_app(stanpumpRUrl = ...)` names the stanpumpR that **Open in stanpumpR** opens; by default, stanpumpr.io.

Like stanpumpR, GasEngineR is an advisory simulator intended to facilitate perioperative patient care, teaching and research. It does not control drug delivery, it has not been reviewed or cleared by any regulatory agency, and how its predictions apply to a patient is a matter of clinical judgment.
