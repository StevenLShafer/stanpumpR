Each drug in the dose table gets its own panel, labelled with the drug's name and its concentration units. A drug whose doses are all 0, as the startup menu enters them, is drawn with a flat line until it is given a dose, and an active metabolite is drawn whenever a drug that forms it is. Panels are stacked, share the time axis, and are coloured with the drug's colour from the library.

## Plasma and effect site

Each drug can be drawn as up to two lines:

- **Plasma** concentration: the concentration the drug's PK model treats as plasma. Hidden by default.
- **Effect site** concentration: the concentration at the site of drug action, which lags the plasma, for a drug whose model has one. This is usually what you care about clinically, and where it exists it is drawn solid by default.

Both are configurable under **Graph Options → Plasma line / Effect site line**, including turning either off. The lag between them, and why the effect site keeps rising after a bolus while the plasma falls, is explained under [The effect site and ke0](help:models/effect-site).

For the inhaled agents the "plasma" line is the end-tidal tension (the alveolar tension with a tenth of inspired gas mixed in, as a monitor samples it) and the "effect site" line is the vessel-rich group (brain) tension.

**What "Plasma" means varies by drug, and some drugs have no effect site at all.** "Plasma" is generic shorthand for whatever specimen and analyte the drug's source model was fitted to: it can be arterial or venous blood, serum rather than plasma, total drug or only the free fraction, or, for a few drugs, not a concentration at all (calcium's line is the *change* in venous serum ionized calcium above the patient's own baseline). A drug without a validated human equilibration rate for its effect — amiodarone is one — has no effect-site line regardless of this setting, and plots only its plasma/serum curve. The individual drug's Help page states its specimen, analyte and whether it has an effect site; this page's "Plasma" and "Effect site" are only the controls' names, not a claim that every drug's lines mean the same thing.

## The shaded band

**Graph Options → Show typical** controls a shaded reference band behind each drug:

- **Range**: the band for that drug, from the *Lower* and *Upper* values in the drug library.
- **Mid**: a narrow band at the typical concentration, plus or minus 5 per cent.
- **none**: no band.

The band is orientation, not a target, and **its evidentiary basis varies by drug**: for most drugs it is a published therapeutic reference range (an analyte, matrix and sampling time stated on the drug's own page), but for some it is a different kind of reference — an anaesthetic's effect-site target, an opioid's MEAC multiple, an antibiotic's expected MBC band, or, where no validated window has been published, an illustrative band built from simulating published doses rather than a clinical treatment range (buprenorphine's band is one such case, stated as not validated on its own Help page). Read the drug's Help page before treating the band as a therapeutic window, and note which line (plasma or effect site) the band is drawn against, since a plasma-sampled reference range is not automatically comparable to an effect-site curve. It can be edited under [Drug Library](help:drug-library).

## The time-until-threshold line

With **Graph Options → Time until threshold** ticked, a thin black line appears on each panel, read against the labels at the panel's right-hand edge. At every moment it shows how long the concentration would take to fall to the drug's recovery threshold if delivery stopped right then. See [Time until threshold](help:models/recovery).

Each panel's labels are in whichever unit suits the longest time on that panel, whatever the x axis shows: minutes (`min`) below 2 hours, hours (`h`) below 2 days, days (`d`) below 3 weeks, and weeks (`wk`) beyond. One panel can therefore read in minutes and the next in days. The search for the threshold stops at a horizon: a day for a drug with an effect site, and a week (or the length of the plot, if that is longer) for a drug timed on its plasma, such as an antibiotic. A line that levels off at the horizon means the time is at least that long, and the hover then says "more than 24 hours" (or "more than 7 days"). The top label is rounded up to a whole number of its unit, so that level need not be the top of the panel: a week's horizon on labels running to 8 d, for example, levels off at 7 d.

## The % MEAC line

With **Graph Options → % MEAC on opioid panels** ticked, each opioid's panel carries a thin black line instead: that opioid's effect-site concentration as a percentage of its MEAC, read against the labels at the right-hand edge. The scale is shared by every opioid panel. Its top is the highest % MEAC any opioid on the plot reaches, rounded up, and the top label says so (`150% MEAC`), so the same percentage is the same height on every panel, and the highest line is the opioid carrying the most analgesia. The labels sit on short ticks of their own rather than on the left axis's gridlines. The line and *Time until threshold* share the right-hand edge, so ticking one unticks the other. See [MEAC: comparing opioids](help:models/meac).

## The compartment panels

With **Graph Options → Peripheral compartments** ticked, each drug's panel, which is the plasma (V1), is followed directly by a panel for each further compartment of its model: **V2** and **V3** in the drug's concentration units, or an inhaled agent's **muscle** and **fat** groups, and the **depot**, the amount of an oral, sublingual, intramuscular, intranasal, subcutaneous or tissue dose still to be absorbed. Each is drawn in the drug's colour and labelled with the compartment alone (an inhaled agent's with the agent too, **Sevoflurane %** over **(Muscle)**), and a drug's TCI rate panel comes after them. See [Peripheral compartments and the depot](help:models/compartments).

## Interacting with the plot

- **Hover** over any curve for the time and concentration at that point. The time is in the **Time units** chosen in the Time panel ("3.5 days"), or the time of day under **Actual time**. The concentration is read at exactly that time from the full simulation: the effect-site concentration (`Ce`) for a drug with an effect site, and the plasma concentration (`Cp`) for one without, such as an antibiotic or a prodrug. It is given to two significant figures, except on a panel that plots a serum osmolality ([mannitol](help:drugs/mannitol)), which is read to a tenth of a mOsm/kg. With **Minto / Schnider** ticked, the hover adds the second model's concentration on the propofol and remifentanil panels, and both pumps' rates on a TCI rate panel. With the time-until-threshold line on, the hover adds that time too, in the same unit as the panel's labels; with the % MEAC line on, it adds the opioid's % MEAC. On the MEAC and interaction panels the hover shows the summed value or the probability, also read at the hovered time, and on a compartment panel the concentration in that compartment or the amount in the depot.
- **Click** anywhere on a drug's panel (or one of its compartment panels) to add a dose of that drug at that time. A small dialog asks for the amount and unit, and the dose is applied immediately, bypassing the draft.
- **Add new drug**, the button at the lower left of the plot, opens the same dialog for a drug that is not yet on the plot, at the start of the plot: pick the drug, change the time if you like, and enter the dose. It saves a trip to the dose table.
- **Double-click** a drug's panel to edit or delete that drug's doses in a compact table.
- On the **Events** panel, click to add an event and double-click to edit the event list.

## Panels that are not drugs

| Panel | Shown when | What it plots |
|---|---|---|
| % MEAC | *Graph Options → Additional plots → MEAC* | Each opioid's effect-site concentration as a percentage of its minimum effective analgesic concentration, and their sum |
| p response | *Graph Options → Additional plots → Interaction* | Probability of response to laryngoscopy from the propofol-opioid interaction surface |
| Events | *Graph Options → Additional plots → Events* | Clinical events on the time axis |
| MAC equivalents | Any potent inhaled agent is running | The concentration in the vessel-rich group (the brain) and, with the plasma line on, the end-tidal concentration, each as a multiple of the age-adjusted MAC, summed over agents |
| Oxygen | Any gas flow is running | Inspired and alveolar oxygen |
| *drug* TCI | The drug has a *Plasma target* or *Effect site target* row | The pump rate the TCI controller ran; see [Target-controlled infusion](help:tci) |
| V2, V3, muscle, fat, depot | *Peripheral compartments*, under the drug's panel | The concentration in each further compartment of the drug's model, and the amount still to be absorbed; see [Peripheral compartments and the depot](help:models/compartments) |

See [Additional plots](help:additional-plots).

## Axes

The y axis of each panel is linear by default; **Log Y axis** switches to logarithmic where that is meaningful. The x axis runs from **Min time** (0 unless moved) to **Max time** and is labelled in the **Time units** chosen in the Time panel (minutes, hours, days or weeks), or with times of day under **Actual time**; see [Time display](help:time-display). The unit changes only the labels: the simulation itself is always computed in minutes. Panel height is set by the **Y axis height** slider.

## Resolution

Curves are evaluated at the time of every dose and event and at points between them that start close together after each dose and spread out after it (on plots longer than a day, no further apart than 1/500 of the plot), then drawn as straight segments. The closed-form solution is exact at every evaluated point; only the drawing between points is an interpolation.
