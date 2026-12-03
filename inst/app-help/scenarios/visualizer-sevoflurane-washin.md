## What to look for

Sevoflurane 2.5 per cent in 6 L/min of oxygen, with the ventilator at 8.3 L/min (FGC), for an hour, in a 70 kg, 40-year-old man (MAC 1.8 per cent). Press **Visualizer** under the plot. Each box is one place the agent can be: the breathing circuit (what is inspired), the lungs (end-tidal), the vessel-rich group (the brain and the other well-perfused organs, the effect site, in blue), muscle and fat. A box's fill height is the agent's partial pressure, on one scale for every box. Its width is its capacity, its volume times how soluble the agent is in it, so the filled area is the agent it holds. Agent always runs from a higher level to a lower one: the boxes' levels are the gradients. Press **Play**.

**The lungs fill in a minute; the brain in ten.** The fresh gas covers most of the ventilation, so little is rebreathed (a sixth of each breath) and the circuit stays close to the vaporizer setting (the gold line): 2.3 per cent at a minute. End-tidal reaches 1.18 per cent in 30 seconds and 1.48 per cent in a minute. The vessel-rich group, 6.6 L of capacity behind three-quarters of the cardiac output, follows: it is within a tenth of the end-tidal level from 8.8 minutes, and at 1 MAC from 7.5 minutes, nearly five minutes after end-tidal.

**Then the brain stops taking agent; muscle and fat do not.** Watch the arrows on the blood line under the boxes. At one minute 25 mL/min of vapour goes into the vessel-rich group; by 20 minutes, 0.3 mL/min. Muscle takes about 10 mL/min, and fat 4, from the first minutes to the end of the hour. At an hour muscle is at 37 per cent of the end-tidal level and fat at 2.5 per cent of it.

**Fat's level is low, its store is not.** Sevoflurane's fat holds 493 L of gas against the vessel-rich group's 6.6 L, so its box is the widest even compressed to ten times the narrowest (the note above the boxes says so). Muscle holds more agent than the vessel-rich group from 12 minutes, and fat from 32 minutes, at a level a seventy-fifth of the brain's. At the end of the hour the patient holds 1,015 mL of vapour: 50 in the lungs, 130 in the vessel-rich group, 590 in muscle and 245 in fat. That store is what [emergence](scenario:visualizer-sevoflurane-emergence) has to empty.

**The blood shows why the uptake slows.** The two bars after the lungs are the blood, as in GasMan: arterial, a little below the end-tidal level because a tenth of the blood is shunted past the lungs, and mixed venous, the tissues' levels weighted by their blood flow, which is what returns to the lungs. The uptake is the unshunted cardiac output (nine-tenths of the 5 L/min in the readout) times sevoflurane's blood:gas coefficient (0.74) times the difference between end-tidal and mixed venous, counted as the Visualizer counts all vapour, in litres at the machine (0.887 of the lungs' litres). At one minute venous blood returns at 0.26 per cent against 1.48 end-tidal (1.36 arterial), and 36 mL/min of vapour goes into the blood. By 20 minutes it returns at 1.67 against 2.19, and the uptake has fallen to 15 mL/min. In the 3D view mixed venous blood is the blue ring on the lungs' glass.

**Most of the agent is thrown away.** At 6 L/min, 88 per cent of the agent delivered is vented: 8.1 of 9.2 L of vapour. The amounts card keeps the account. Its last row is the greenhouse effect of the agent delivered: 10.0 kg of CO<sub>2</sub> equivalent in the hour, all of which reaches the atmosphere, vented now or breathed out later. That is as much CO<sub>2</sub> as a typical US car emits in 17 hours; the label of the setting says the same at the present rate, as 17.1 cars. See [The greenhouse effect](help:inhaled-agents).

## Making a video

Press **Video**, then **Save MP4**, as on [the propofol page](scenario:visualizer-propofol-bolus). The hour plays in two minutes at the speed the run opens with; the first twenty seconds carry the story of the brain catching up.

## Try next

- Press **3D view** (or **v**): the same compartments as glasses, the lungs in the middle, the tissues behind them and the circuit to the left, each glass's floor area its capacity and its liquid as tall as the partial pressure. Drag to turn the scene and watch fat's wide, shallow glass fill.
- Load [Watching an overpressure induction, then low flow](scenario:visualizer-sevoflurane-overpressure): the same patient, induced faster and maintained with far less agent thrown away.
- Change the sevoflurane to desflurane at 6 per cent. Desflurane is a third as soluble in fat: its fat box holds 189 L, and every tissue fills faster.

## Background

[Inhaled anesthetics](help:inhaled-agents) explains the circuit and MAC; [The inhaled-gas engine](help:models/gas-engine) the model, including the capacities. [Sevoflurane](help:drugs/sevoflurane) has the parameters.
