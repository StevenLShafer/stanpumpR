## What to look for

Desflurane with the vaporizer at 6 per cent, in a 70 kg, 40-year-old man ventilated at 6.2 L/min (FGC), at 3,000 m, where the barometric pressure is 537 mmHg. The altitude is a physiology event at time 0 in the Events panel. The fresh gas is air 5.3 L/min and oxygen 0.9 L/min.

**Six per cent on the dial is not six per cent of an atmosphere.** The desflurane vaporizer delivers a volume per cent, and at 3,000 m a volume per cent holds fewer molecules. The inspired partial pressure is 4.2 per cent of a sea-level atmosphere, end-tidal reaches 3.9, and the patient is at 0.59 MAC at the end of the hour. The same setting at sea level gives 0.86 MAC. MAC is a partial pressure and does not change with altitude; what the dial delivers does.

**A variable-bypass vaporizer does not have this problem.** Sevoflurane at 2 per cent with the same fresh gas gives 0.98 MAC at 3,000 m and 1.00 at sea level, because that kind of vaporizer delivers a partial pressure.

**The oxygen in the fresh gas is the dose table's rule.** Room air at 3,000 m gives an inspired oxygen partial pressure well below sea level's, so when ventilation starts at altitude stanpumpR adds oxygen with the air until the inspired oxygen matches room air at sea level: 5.3 and 0.9 L/min here, 30 per cent oxygen on the monitor. SpO2 settles at 95.5 per cent with a PaO2 of 80 mmHg. It reads 89 per cent at time 0, because the lungs start filled with the ambient air.

<figure class="help-figure">
<img src="stanpumpr-assets/help/scenario-desflurane-at-altitude-visualizer.png" alt="The Visualizer at 30 minutes, in its three views. The 2D view: the physiology line reads Altitude 3000 m, 537 Torr; fresh gas 6.2 L/min at 6 per cent, inspired desflurane 4.24, end-tidal 3.80, MAC end-tidal 0.58. The 3D view of the same. The machine screen: vaporizer 6.0 per cent, desflurane inspired 4.2 and expired 3.8, MAC 0.6, oxygen inspired 30 per cent, SpO2 95 per cent">
<figcaption>The Visualizer's three views of this scenario at one time: the 2D view, the 3D view and the machine screen.</figcaption>
</figure>

Press **Visualizer** under the plot and choose desflurane. The picture is at 30 minutes. The Visualizer's concentrations are partial pressures in per cent of a sea-level atmosphere, which is why the circuit reads 4.24 under a setting of 6.

## Try next

- Turn the vaporizer up to 8.5 per cent: 0.84 MAC at the end of the hour, about what 6 per cent gives at sea level.
- Change desflurane to sevoflurane 2 per cent and compare the MAC panel.
- Edit the event to 5,000 m with the Physiology panel's **Altitude** slider and **Create event** at time 0 (a new event at the same time takes the earlier one's place; the earlier row stays in Edit events), and apply the dose table again: the rules add more oxygen.

## Background

[Physiology](help:models/physiology) describes altitude, the two kinds of vaporizer and the oxygen the rules add. [Desflurane](help:drugs/desflurane) has the parameters.
