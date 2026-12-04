## What to look for

Desflurane 4 per cent in oxygen 2 L/min and nitrous oxide 4 L/min for 45 minutes, in a 70 kg, 40-year-old man ventilated at 6 L/min (FGC). At 45 minutes the desflurane, the nitrous oxide and the oxygen are turned off and the fresh gas becomes room air at 8 L/min; the ventilator stays at 6 L/min.

**Nitrous oxide comes back in bulk.** Two minutes after the change the patient's tissues still hold 9.8 L of nitrous oxide, end-tidal nitrous oxide is still 11 per cent with none inspired, and the Visualizer shows 390 mL/min of it leaving the blood for the lungs. That gas takes up room in the alveoli.

**It dilutes the oxygen.** End-tidal oxygen (on the Visualizer's anesthesia machine screen; the plot draws the inspired oxygen, PaO2 and SpO2) falls from 27 per cent on the anesthetic mixture to 13.8 per cent three minutes after the change, before rising to 14.3 per cent at the end of the hour; a patient ventilated with air who had never had nitrous oxide settles at 14.9 per cent. PaO2 falls to 74 mmHg at three minutes and recovers to 76, and SpO2 dips to 94.6 per cent. In this ventilated patient with normal lungs the effect is real and small. It is larger in a patient who is breathing slowly on room air after the mask is removed, which is where diffusion hypoxia was described, and stanpumpR does not model spontaneous ventilation.

**It dilutes the carbon dioxide too.** End-tidal carbon dioxide falls from 36.0 to 35.0 mmHg in the two minutes after the change and then returns. The ventilator is set at 6 L/min, a little below the 6.2 L/min that settles this patient at 35 mmHg, so that the dip does not take the end-tidal carbon dioxide below 35.

<figure class="help-figure">
<img src="stanpumpr-assets/help/scenario-diffusion-hypoxia-visualizer.png" alt="The Visualizer two minutes after the change to air, drawn for nitrous oxide, in its three views. The 2D view: nothing inspired, end-tidal 12 per cent, the vessel-rich group 32, muscle 40 and fat 20 per cent, with arrows from every tissue back to the lungs and 788 mL/min vented. The 3D view of the same. The machine screen: oxygen inspired 21 and expired 14 per cent, nitrous oxide expired 11 per cent, SpO2 95 per cent, PaO2 75 mmHg">
<figcaption>The Visualizer's three views of this scenario at one time: the 2D view, the 3D view and the machine screen.</figcaption>
</figure>

Press **Visualizer** under the plot and choose nitrous oxide. The picture is at 47 minutes.

## Try next

- Give oxygen instead of air at 45 minutes (oxygen 8 L/min, no air row): PaO2 is 370 mmHg two minutes after the change. This is why oxygen is given while nitrous oxide washes out.
- Lengthen the anesthetic to four hours: muscle and fat hold more nitrous oxide and return it for longer.
- Load [The second gas effect](scenario:second-gas-effect), the same physics run the other way at induction.

## Background

[Inhaled anesthetics](help:inhaled-agents) explains the concentration and second gas effects. [Nitrous oxide](help:drugs/nitrousOxide) has the parameters.
