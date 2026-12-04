## What to look for

Sevoflurane 2 per cent in oxygen 1 L/min and air 1 L/min, in a 70 kg, 40-year-old man ventilated at 5 L/min (FGC). The Events panel holds two physiology events: at 20 minutes the tube is in one main bronchus, and at 30 minutes it has been pulled back. With the tube in a bronchus one lung is ventilated and both are perfused, so half the cardiac output passes the lungs without meeting gas.

**The saturation falls on 56 per cent oxygen.** Before the event FiO2 is 56 per cent, PaO2 179 mmHg and SpO2 99 per cent. Half a minute after it SpO2 is 87 per cent, and by 30 minutes 79.5 per cent with a PaO2 of 49 mmHg, while the end-tidal oxygen has not fallen at all (50 per cent; the plot draws only the inspired oxygen, and the Visualizer's anesthesia machine screen shows the expired). The oxygen analyser shows nothing wrong; the SpO2 panel does.

**End-tidal carbon dioxide falls while arterial carbon dioxide rises.** End-tidal carbon dioxide falls from 39.6 to 36.0 mmHg in two minutes and the arterial rises from 44.9 to 47 and then 48.6 mmHg: the gradient between them opens from 5 to 12 mmHg. A falling capnogram here does not mean the patient is being overventilated.

**The anesthetic reaches the brain more slowly.** End-tidal sevoflurane rises a little, from 1.52 to 1.66 per cent, because less blood takes it away from the one ventilated lung. The brain goes the other way: 1.43 per cent before the event and 1.36 at 30 minutes, since half of the arterial blood has taken up nothing. For those ten minutes the end-tidal reading overstates the depth of anesthesia.

**Pulling the tube back corrects it within a minute.** At 31 minutes SpO2 is 99 per cent.

The ventilator is set at 5 L/min, lower than the 6.2 L/min that settles this patient at an end-tidal carbon dioxide of 35 mmHg, so that the fall at the event does not take it below 35. The arterial carbon dioxide is therefore 45 to 49 mmHg through the case.

<figure class="help-figure">
<img src="stanpumpr-assets/help/scenario-endobronchial-intubation-visualizer.png" alt="The Visualizer five minutes after the tube entered a bronchus, in its three views. The 2D view: the physiology line reads Intubation endobronchial, physiology event at 20 minutes, SaO2 80 per cent, PaO2 49 mmHg; end-tidal sevoflurane 1.63 per cent, arterial 1.35, the vessel-rich group 1.36; the oxygen graph shows the arterial tension dropping at the event while the alveolar does not. The 3D view of the same. The machine screen: SpO2 80 per cent, oxygen inspired 56 and expired 50 per cent, end-tidal carbon dioxide 36 mmHg">
<figcaption>The Visualizer's three views of this scenario at one time: the 2D view, the 3D view and the machine screen.</figcaption>
</figure>

Press **Visualizer** under the plot and choose sevoflurane. The picture is at 25 minutes. The physiology line under the title shows the event in amber, and the 2D view greys the half of the lungs that is not ventilated.

## Try next

- Give oxygen alone (oxygen 2 L/min, no air): at 30 minutes PaO2 is 53 mmHg and SpO2 83.5 per cent on an inspired oxygen of 98 per cent. Oxygen does little for a shunt.
- Open the Physiology panel, lower the **Shunt fraction** with the endobronchial box ticked and click **Apply** with the time 20 minutes: the new event replaces the scenario's at that time, in Edit events too. A smaller shunt stands in for hypoxic pulmonary vasoconstriction, which the engine does not model.
- Lower the **Haemoglobin** slider and create the event again: the same shunt desaturates an anemic patient further.

## Background

[Physiology](help:models/physiology) describes the shunt under anesthesia, the endobronchial tube and physiology events.
