The inhaled anesthetics are entered in the dose table like any other drug. Seven entries appear in the drug list:

| Entry | Units | Meaning |
|---|---|---|
| air, oxygen, nitrousOxide | L/min | Fresh gas flows at the flowmeters |
| sevoflurane, isoflurane, desflurane | % | Vaporizer settings |
| ventilation | L/min | Minute ventilation |

Set the flows, the vaporizer and the ventilation, and the program simulates alveolar and brain tensions for each agent, the inspired, alveolar and arterial oxygen, the ventilation delivered, the carbon dioxide, and a **MAC equivalents** panel. Nitrogen is carried implicitly and washes out; you do not enter it.

The model is GasMan®'s, the model of inhaled anesthetic uptake and distribution developed by James H. Philip, with a handful of deliberate differences listed under [Where the gas engine differs from GasMan](help:models/gas-differences). The equations are under [The inhaled-gas engine](help:models/gas-engine).

## What is plotted

For each agent two lines, as for an intravenous drug:

- The "plasma" line is the **end-tidal tension**, the quantity the monitor measures: the alveolar tension with a tenth of inspired gas mixed in, as the gas sampled at the end of expiration is (so it reads a little above the alveolar tension while an agent is washing in and a little below while it washes out). The Visualizer's lungs, the time until threshold and the engine itself are on the alveolar tension.
- The "effect site" line is the **vessel-rich group (brain) tension**.

Both are partial pressures, in per cent of the **dry** gas of a sea-level atmosphere: barometric pressure less the water vapour is 713 mmHg at sea level and 37 °C, so 1 per cent is 7.13 mmHg (Severinghaus 1989; see [References](help:references)). At sea level that is the fractional concentration of the dry gas. The unit stays 7.13 mmHg per 1 per cent at any altitude and body temperature, so at altitude, where the dry gas in the lungs has less pressure, a given fraction of it plots as a smaller per cent.

An agent in the dose table is drawn at 0 too. As soon as a gas is named, the dose table adds a **ventilation** row at the default for the patient's weight and, unless a fresh gas is already flowing when the ventilation starts, an **air** row at the same rate and time, so that the plot opens on a ventilated patient breathing air: the agent flat at 0 and the arterial carbon dioxide at 40 mmHg, and the alveolar oxygen settling within a few minutes from about 15.5 per cent (110 mmHg; the lungs start on humidified room air less their carbon dioxide) to about 13 per cent (96 mmHg). Both are ordinary rows that you can change. Set the air to 0 at a later time with nothing else flowing and the circle is closed, and the oxygen in it is consumed within minutes; an air flow of 0 at the ventilation's start is given the ventilation's rate, and a deleted air row is added again, unless another gas flowing then brings the oxygen the patient consumes. A ventilation row entered alone is drawn too, with the air it is given: the ventilation, carbon dioxide and oxygen panels of a patient breathing room air.

## The other panels

A **ventilation** panel shows the ventilatory rate in L/min, since nearly everything else follows from it: the ventilation set (the dose table's row, dashed) and the ventilation delivered (solid), which is higher by what the fresh gas adds to each breath; its band is 10 per cent either side of the default for the patient's weight.

A **carbon dioxide** panel shows the end-tidal tension (solid) and the arterial (dashed), in mmHg, whenever the patient is ventilated: a change at the ventilator or in the fresh gas flow moves it (see [Physiology](help:models/physiology)).

An **oxygen** panel shows the oxygen in the gas whenever any gas flow is running, because a hypoxic mixture should be visible whatever else is given. It has three lines, named in the legend as a monitor names them and drawn whatever the plasma and effect-site line types: **FiO2**, the inspired oxygen, dotted; **EtO2**, the end-tidal oxygen, solid; and **SpO2**, the arterial oxygen saturation, dot-dashed. FiO2 and EtO2 are per cent of the dry gas, as a monitor reads them, so air is 20.9 per cent at any altitude; the saturation is per cent of haemoglobin, sharing the axis because both run from 0 to 100. It is the saturation the model computes for arterial blood (no pulse oximeter is modelled). Directly under it the **Arterial oxygen** panel draws the arterial oxygen tension, PaO2, in mmHg, with a band of 75 to 100 mmHg, which is an arterial saturation of about 95 per cent or more at a normal pH, carbon dioxide and temperature (the saturation at a given tension moves with all three; see [Physiology](help:models/physiology)). With the plot normalized to peak, the ventilation, carbon dioxide and arterial oxygen panels and the FiO2 and SpO2 lines are not drawn.

On oxygen the end-tidal line does not reach 100 per cent, and nor does the FiO2 while a vaporizer adds its agent to the fresh gas. The water vapour the gas takes up in the airway is already outside the scale, and what is left is shared with the carbon dioxide and the anesthetic in the alveoli: with 2 per cent sevoflurane, 713 mmHg less 35 of carbon dioxide and 13 of sevoflurane leaves 664 mmHg of oxygen, 93 per cent. Every **end-tidal** line (oxygen, carbon dioxide and each anesthetic) is what a monitor samples at the end of expiration: the alveolar gas with a tenth of inspired gas from the alveolar dead space, so it lies a little toward the inspired value, above the alveolar tension while an agent is washing in and below it on emergence. The engine, the time until threshold and the Visualizer keep the alveolar tension itself. The arterial oxygen tension lies below the alveolar by what the shunt costs: 10 per cent of the cardiac output under anesthesia, 50 per cent with an endobronchial tube (see [Physiology](help:models/physiology)); the hover on its panel gives the PaO2 in mmHg and the saturation.

## MAC and MAC equivalents

Two meanings of "MAC" are kept apart.

**MAC** is a property of an agent: the alveolar concentration at which half of patients do not move to a surgical incision. For sevoflurane it is 1.8 per cent at age 40, the value of Mapleson's 1996 meta-analysis of MAC and age (GasMan and the US label give 2.1 per cent; see [How stanpumpR differs from GasMan](help:models/gas-differences)). It falls with age, by about 6 per cent per decade (the same relation), so it is 2.2 per cent at age 10 and 1.4 per cent at age 80, at 37 °C. Its only change during an anesthetic is with body temperature, which lowers it (below and in [Physiology](help:models/physiology)).

The **MAC equivalents** panel shows the patient's alveolar concentration *as a multiple of that MAC*, summed over the potent agents present, including nitrous oxide. "1 MAC of sevoflurane" means an alveolar concentration of one MAC equivalent. Agents given together are treated as additive, and one number is what is titrated to.

The panel has two lines, as each agent's panel does. Its **plasma** line is the end-tidal MAC equivalents just described, and its *time until threshold* is read from that line. Its **effect site** line is the brain's: each agent's tension in the vessel-rich group, which lags the end-tidal tension, as a multiple of its MAC, summed over the agents (Steven Shafer, 25 November 2026). With the default line types (Graph Options: plasma line blank, effect-site line solid) the panel shows the brain's line. Turn on the plasma line to see the end-tidal line beside it: on induction the brain trails the end-tidal line, and on emergence it stays above it.

## Rules the dose table enforces

- **Ventilation must be greater than zero** whenever a gas is being given; without it nothing carries gas to the alveoli. If you enter a gas and there is no ventilation row, one is added: 4.5 L/min at 70 kg, 64 mL/kg/min, in proportion to weight. That is the ventilation at which a patient given a fresh gas flow of the same rate holds an arterial carbon dioxide of 40 mmHg, where every run starts; the fresh gas adds to the ventilation delivered, so less fresh gas means more carbon dioxide and more means less.
- **Ventilation sets the air** to its own rate at its starting time, when the fresh gas flowing at that time (oxygen, nitrous oxide or air) brings less oxygen than the patient consumes. The rule looks only at the earliest ventilation row: a later change of ventilation adds nothing. An air flow of 0 at that time is replaced; an air flow you set above 0 is kept. The earliest ventilation may not be below 50 mL/kg/min.
- **At altitude, oxygen is added with the air**, in the proportion that gives the inspired oxygen of air at sea level (set on the Physiology panel; see *Unsustainable hypoxia* under [Physiology](help:models/physiology)). At altitude that oxygen flow is a minimum for the start: a lower flow is raised to it, and a higher one is kept.
- **Entering nitrous oxide adds an oxygen row** at 21 per cent of the fresh gas if there is none (more at altitude, by the same proportion).
- Gas flows and ventilation are **rounded to 0.1 L/min**, or below 1 L/min to two significant figures.
- Inhaled agents are simulated only on plots of **7 days or less**. On a longer plot nothing is simulated, and a message asks you to remove the gas rows or choose a shorter Max time; see [Time display](help:time-display).

Ventilation is **minute ventilation**. What you enter is the ventilation **set**. For a ventilator with fresh gas compensation choose the unit `L/min (FGC)`, and the ventilation delivered is what you set, unless the fresh gas arriving during inspiration is more than that, which no ventilator can take away: 4.5 L/min set is 4.5 L/min delivered with up to 12 L/min of fresh gas at the default I:E ratio, and 7.5 L/min with 20 (see *Fresh gas and the delivered ventilation* under [Physiology](help:models/physiology)); otherwise: The ventilation **delivered** is higher by the share of the fresh gas that enters during inspiration, a third of it at the default I:E ratio of 1:2: 6 L/min set with 6 L/min of fresh gas is 8.3 L/min delivered (see *Fresh gas and the delivered ventilation* under [Physiology](help:models/physiology)). Thirty per cent of the ventilation delivered is taken to be dead space, so the alveolar ventilation, which exchanges gas, is 70 per cent of it. The ventilation panel draws both.

Cardiac output is GasMan's default of 5 L/min at 70 kg. For any other patient it follows body composition (see [The gas engine](help:models/gas-engine)): a 150 kg man of 170 cm has 7.1 L/min. With **Adjust weight to fat-free mass** unticked, or without height, age or sex, it is scaled by (weight/70)^0.75, which gives that man 8.9 L/min. The **Cardiac output** slider of the [Physiology sliders](help:models/physiology) changes it. The Visualizer's readout gives the cardiac output and the alveolar ventilation the simulation ran on.

In the **Visualizer**'s 2D view of an inhaled agent, graphs against time stand between the two cards at the bottom where the window has room: oxygen (alveolar and arterial, mmHg), carbon dioxide (end-tidal and arterial, mmHg), then the oxygen saturation and the arterial pH. Each shows the whole run, with a line at the time being played and the values there beside its title.

## Fresh gas flow and rebreathing

The breathing circuit is the "ideal" circle system: once the fresh gas reaching the lungs covers the ventilation delivered plus the gas being taken up from the alveoli, there is no rebreathing and the patient inspires fresh gas and nothing else. Two things move that point away from the familiar rule of thumb, a fresh gas flow equal to the minute ventilation. A flowmeter's litre, dry at 20 °C, is 1.128 litres once it is warm and humid in the lungs, which lowers it; and the fresh gas that enters during inspiration adds to the breath it has to fill, which raises it by more. At the default I:E ratio of 1:2 rebreathing stops when the flowmeters read 1.33 times the ventilation set (8.0 L/min for 6 L/min set). At a fresh gas flow equal to the ventilation set, nearly a fifth of what the patient inspires is exhaled gas. Below the threshold, the shortfall is made up with exhaled gas. Below the uptake itself (the oxygen consumed, 0.25 L/min at 70 kg, plus the agents being absorbed) not even all of the exhaled gas can make it up: the circuit is closed, nothing is vented, and no gas is created to fill the gap (see [The inhaled-gas engine](help:models/gas-engine)). The uptake adds a little to the threshold: about 0.05 L/min on oxygen and a volatile agent, and close to 1 L/min early in a nitrous oxide induction. See [Where the gas engine differs from GasMan](help:models/gas-differences) for the exact rule. The fresh gas goes to the patient first, so its part of the inspired gas follows the vaporizer at once; the exhaled gas that is rebreathed comes from the 4 litres of it the circle holds, which at a low fresh gas flow take minutes to turn over (see [The inhaled-gas engine](help:models/gas-engine)). The model assumes controlled ventilation. At low flows the alveolar concentration lags the vaporizer setting and the oxygen consumed (3.5 mL/kg/min) is no longer there to dilute what remains, so concentrations run higher than the fresh gas would suggest. [The sevoflurane wash-in scenario](scenario:sevoflurane-washin) shows this.

## The concentration and second gas effects

Nitrous oxide taken up in bulk concentrates whatever else is in the alveolus, so sevoflurane rises faster in its presence. The engine reproduces this coupling, as GasMan does. [The second gas effect scenario](scenario:second-gas-effect) shows it.

## Opioids and MAC

Opioids lower MAC. Under **Graph Options**, ticking *Include opioid - MAC interaction* reports MAC equivalents relative to the opioid-reduced MAC, so the same end-tidal concentration reads as more MAC equivalents when an opioid is on board. The gas concentrations themselves do not change. This is an approximate model and is expected to be replaced; see [Opioid reduction of MAC](help:models/opioid-mac).

## Time until threshold for the gases

*Time until threshold* works for the inhaled agents and for MAC equivalents as for the intravenous drugs: at each moment, how long until the concentration would fall to the threshold if the agent were turned off then. For a gas "turned off" means the vaporizer or the nitrous oxide is turned off, the fresh gas flow is turned up to the least that stops rebreathing (which is what is done to wake a patient), and the patient is not hyperventilated. The washout runs at the ventilation that flow delivers, 1.5 times the ventilation set at an I:E ratio of 1:2, or at the ventilation being delivered where that is more, and in either case at no more than the alveolar ventilation at which the end-tidal carbon dioxide settles at 35 mmHg, 4.3 L/min at 70 kg (since 2 December 2026; see *It does not hyperventilate the patient* on the [Physiology](help:models/physiology) page). Each agent is its own decision, so each panel shows the time for that agent alone.

| Panel | What is timed | Default threshold |
|---|---|---|
| sevoflurane, isoflurane, desflurane | Brain (vessel-rich group) tension | 0.1 × the MAC of that agent at the patient's age and temperature |
| nitrous oxide | Brain tension | 10% at 37 °C |
| MAC equivalents | The summed alveolar series, with every agent turned off | 0.1 MAC equivalents |
| oxygen | Not timed | |

The thresholds can be changed in the Drug Thresholds dialog, where the volatile agents are shown at the patient's age.

**A gas's threshold is its value at 37 °C**, the one clinicians know, whether it is the default or one you type. Body temperature lowers MAC (by 4.6 per cent per degree for the volatile agents, 2.1 per cent for nitrous oxide; see [Physiology](help:models/physiology)), and the threshold moves with it exactly as it moves with age, so a threshold of a tenth of MAC stays a tenth of MAC in a cold patient. Type the number you would use at 37 °C; stanpumpR works out what it is at 32 °C. Sevoflurane's default, 0.18 per cent at age 40 and 37 °C, is used as 0.138 per cent at 32 °C, and the time until threshold is longer for it: 15.2 minutes rather than 10.4 after half an hour at 2 per cent in 6 L/min of oxygen (70 kg, age 40, 6 L/min of ventilation set). The lower threshold is 2.2 minutes of that; the rest is the cold patient's higher solubility and lower carbon dioxide production, which lowers the ventilation that holds the end-tidal carbon dioxide at 35 mmHg from 4.3 to 3.0 L/min. With a temperature event, the threshold is the one at the temperature in force when the agent is turned off, and the threshold line steps with the event, so it is drawn at the threshold the time is counted to (0.18 per cent before an event that cools the patient to 28 °C, 0.105 per cent after it). While the physiology is off normal the shaded band is replaced by a grey ribbon from the curve at normal physiology to the curve as simulated (see [Physiology](help:models/physiology)). This replaced, on 24 November 2026, a rule that held a typed threshold fixed whatever the temperature. See [Time until threshold](help:models/recovery) and the [emergence scenarios](help:scenarios/emergence-sevoflurane).

## The greenhouse effect

The volatile agents and nitrous oxide are greenhouse gases. Nothing in the simulation removes agent from the body except breathing, so all the agent delivered reaches the atmosphere: vented during the case, or breathed out after it, unless it is captured. The Visualizer's amounts card gives the **CO<sub>2</sub> equivalent of the agent delivered**, and the fresh gas label gives the rate at the present setting, in kg of CO<sub>2</sub> equivalent an hour and as the number of typical US cars that emit as much.

The CO<sub>2</sub> equivalent is the mass of agent times its 100-year global warming potential, the horizon used by the US Environmental Protection Agency, the European Environment Agency and the Kyoto Protocol (Sulbaek Andersen and colleagues 2012). The mass comes from the vapour delivered, taken as an ideal gas at 20 °C, where the flowmeters read it. A typical US passenger car emits 5.1 tonnes of CO<sub>2</sub> a year (the same paper), 0.58 kg an hour.

<!-- generated: gas-greenhouse-table -->

The arithmetic carries two teaching points. First, the agent the patient does not take up is thrown away at once, so the fresh gas flow, not the patient, decides most of the emission: at 6 L/min, most of the sevoflurane delivered is vented at once (the [wash-in scenario](scenario:visualizer-sevoflurane-washin)), and an overpressure induction followed by 1 L/min emits a third as much in the hour, for a store in the patient of the same size (the [overpressure and low flow scenario](scenario:visualizer-sevoflurane-overpressure)). Second, the agents differ by far more than their potency: an hour of desflurane at about 1 MAC emits fifty times the CO<sub>2</sub> equivalent of an hour of sevoflurane at the same flow, and nitrous oxide, whose lifetime in the atmosphere is over a century, is given in such volumes that its emission is large too.

## Validation

The engine has been checked against GasMan itself across five scenarios, with each disagreement traced to its cause. Richard H. Epstein ran the GasMan side of the comparison. The record is in the repository at `inst/validation/VALIDATION.md`; see [Testing and validation](help:validation).
