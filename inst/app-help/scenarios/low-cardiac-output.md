## What to look for

Sevoflurane 2 per cent in oxygen 1 L/min and air 1 L/min, in a 70 kg, 40-year-old man ventilated at 5.2 L/min (FGC). The Events panel holds two physiology events: at 40 minutes cardiac output falls to half of normal, and at 70 minutes it returns to normal. Nothing on the machine is touched.

**The capnogram falls first.** End-tidal carbon dioxide is 39.6 mmHg before the event, 36.8 a minute after it and 35.9 at three minutes. The ventilation has not changed: less blood is bringing carbon dioxide to the lungs. The carbon dioxide the tissues go on making stays in them, so the end-tidal value climbs back to 37.9 mmHg by 70 minutes, and when cardiac output returns it overshoots to 42.3 mmHg as the stored carbon dioxide is delivered. A sudden fall in end-tidal carbon dioxide with unchanged ventilation is a fall in cardiac output until shown otherwise; a pulmonary embolus, which cuts off the blood flow to part of the lung, does the same.

**The anesthetic deepens with the vaporizer untouched.** With half the blood flow through the lungs, less sevoflurane is carried away: end-tidal sevoflurane rises from 1.60 to 1.90 per cent and the brain from 1.54 to 1.85 per cent over the half hour, from 0.89 to 1.06 MAC. The brain and heart keep most of their blood flow when cardiac output falls, so the brain follows the lungs closely. The patient whose circulation has failed is the one who receives more anesthetic from the same setting.

**The oxygen changes little.** PaO2 falls from 179 to 107 mmHg, because the mixed venous blood passing through the 10 per cent shunt is more desaturated, and SpO2 stays at 97.7 per cent.

The ventilator is set at 5.2 L/min, lower than the 6.2 L/min that settles this patient at an end-tidal carbon dioxide of 35 mmHg, so that the fall at the event does not take it below 35.

<figure class="help-figure">
<img src="stanpumpr-assets/help/scenario-low-cardiac-output-visualizer.png" alt="The Visualizer five minutes after cardiac output halved, in its three views. The 2D view: the physiology line reads Cardiac output times 0.5, physiology event at 40 minutes; end-tidal sevoflurane 1.78 per cent, the vessel-rich group 1.63, cardiac output 2.5 L/min. The 3D view of the same. The machine screen: end-tidal carbon dioxide 36 mmHg, SpO2 98 per cent, ventilation 5.2 L/min">
<figcaption>The Visualizer's three views of this scenario at one time: the 2D view, the 3D view and the machine screen.</figcaption>
</figure>

Press **Visualizer** under the plot and choose sevoflurane. The picture is at 45 minutes; the readout gives the cardiac output in force, 2.5 L/min.

## Try next

- Add propofol at 100 mcg/kg/min from time 0 and see what the same two events do to an intravenous drug.
- Turn the vaporizer down to 1.5 per cent at 42 minutes, as an anesthetist who had read the capnogram would.
- Make the event a cardiac output of 0.25 times normal with the Physiology panel's **Create event** at 40 minutes, which takes the place of the scenario's event at that time. End-tidal carbon dioxide falls to 31 mmHg, and the blood can no longer carry the oxygen the patient consumes: the simulation stops for unsustainable hypoxia at about 52 minutes.

## Background

[Physiology](help:models/physiology) describes the cardiac output slider, the blood flow the brain and heart keep, and physiology events.
