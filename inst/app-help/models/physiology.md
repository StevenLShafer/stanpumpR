The **Physiology** panel in the left-hand column asks *what if*: what if hepatic
function were half of normal, the kidneys shut down, or cardiac output fell
by two thirds? It has four sliders of organ function, a fifth for body
temperature (see *Body temperature* below), and, while the dose table has a
ventilation row, sliders for altitude, the shunt fraction and the
haemoglobin, and a box for endobronchial intubation, which act on the inhaled
anesthetics and the arterial oxygen only (see *Altitude*, *Shunt under
anesthesia* and *Endobronchial intubation* below). The Visualizer shows the settings under
its title. Each of the four is a multiple of
normal function, on a log scale from a tenth (0.1) to ten times (10). All four
start at 1, which is normal and changes nothing.

**Nothing on the panel changes the plot until you click Apply.** The controls
only stage a change, as the dose table's edits wait for *Apply Changes*. Under
them is a **Time** field, in the dose table's time units, which starts at 0,
and the **Apply** button, which is enabled while the settings shown differ
from those in force at that time. Apply records the settings as a
**Physiology event** at that time (see *Physiology events* below): at 0, the
physiology from the start of the plot; at a later time, a change during the
case. Every physiology change is an event, and with no event the physiology
is normal. **Reset to normal** puts the controls back (every multiple to 1,
the temperature to 37 °C, the altitude to sea level, the tube to the trachea,
the shunt to 10%, the I:E ratio to 1:2); click Apply to make it so. The
**I:E ratio** is one setting for the whole run, not part of an event: Apply
applies it whatever the time.

For the reasoning behind each rule and the evidence for it, see
[Physiology and pharmacokinetics: the evidence](help:models/physiology-and-pharmacokinetics).

## What the plot shows

When the physiology is away from normal, by the sliders or by physiology
events, each drug it changes loses its shaded band, and a **grey ribbon**
fills the space between the drug's curve at normal physiology and its curve
at the physiology entered. The drug's own line is the changed curve; the other
edge of the ribbon is where the curve would be with normal physiology. The legend names it,
under **Physiology**, while one is drawn. A drug
the physiology does not change keeps its band. The ribbon follows the line the
panel draws: the effect-site line where it is shown, the plasma line
otherwise. It is not drawn under normalization. (Steven Shafer, 25 November
2026: a band that stayed the same "will appear to be a bug because it isn't
what the physiology teaches", and a Y axis that rescales can hide a change
that the ribbon shows.)

For an inhaled agent with *time until threshold* shown, the threshold line
steps with the temperature in force after a physiology event, as the time
until threshold does.

## Sliders and covariates

Where a published model includes a feature of the patient (weight, age,
sex, serum creatinine, a genotype), that feature is a **covariate** of the
model, measured in the patients the model was fitted to, and it is entered
in the **Patient Profile**. The sliders are for something else. They explore
how a change in organ function or body temperature might alter a drug's
pharmacokinetics when no published model describes it, using the
fundamental relationships between physiology and pharmacokinetics set out
below. They are a *what if*, not a model fitted in patients with the
condition. For that reason the panel opens on a short statement to this
effect, and the sliders appear once it has been read (**I understand: show
the sliders**). A link or a scenario that changes a slider shows them at
once.

The controls of the ventilated patient are apart from that statement and need
no button: altitude, endobronchial intubation, the shunt fraction,
haemoglobin, metabolism, the respiratory quotient, bicarbonate and the I:E
ratio appear at the top of the panel as soon as the dose table has a
ventilation row, with an anesthetic or without one. A ventilation row marks a
patient under anesthesia, and these settings shape that patient's oxygen and
carbon dioxide whatever else is given (Steven Shafer, 30 November 2026).

With Graph Options' **Units used outside the United States** ticked, the
haemoglobin slider is in g/L (40 to 200) and bicarbonate in mmol/L, and every
partial pressure on the plot — the arterial oxygen panel, both carbon dioxide
lines, their shaded bands and the hovers — is in kPa, so an end-tidal carbon
dioxide of 40 mmHg reads 5.3 kPa. It changes only what is shown; the engine
works in per cent of an atmosphere either way. See [Units](help:units).

Do not enter one change twice. If a drug's model reads the serum
creatinine, entering a raised creatinine already lowers its renal
clearance; lowering the **Renal function** slider as well counts the
impairment twice. The same holds for the **Serum AST** and the **Liver
function** slider for a drug whose model reads the AST (epirubicin).

The sliders change each drug's pharmacokinetic **parameters**, once, before
the simulation runs. As with any covariate, the parameters then stay fixed
for the whole simulation, unless a **physiology event** changes them at a
time during the case (*Physiology events*, below).

## The liver: flow-limited and capacity-limited drugs

Hepatic clearance is liver blood flow times the extraction ratio,
CL<sub>H</sub> = Q × E. In the well-stirred model (Wilkinson and Shand, 1975)
the extraction ratio comes from the liver's intrinsic clearance,
CL<sub>int</sub>, the metabolic capacity V<sub>m</sub>/K<sub>m</sub>:

E = CL<sub>int</sub> / (Q + CL<sub>int</sub>),
CL<sub>H</sub> = Q × CL<sub>int</sub> / (Q + CL<sub>int</sub>).

Change hepatic blood flow by a factor *q* and metabolic capacity by a factor
*l*. Hepatic clearance then changes by

CL<sub>H</sub>′ / CL<sub>H</sub> = *q l* / (*q* (1 − E) + *l* E),

which needs nothing but the drug's extraction ratio E at normal physiology.

- A drug with a **high** extraction ratio (propofol, E 0.87) is **flow
  limited**. The liver can metabolize far more than reaches it, so its
  clearance follows hepatic blood flow and hardly changes with metabolic
  capacity.
- A drug with a **low** extraction ratio (alfentanil, E 0.28) is **capacity
  limited**. Its clearance follows metabolic capacity, as in liver disease or
  enzyme induction, and hardly changes with hepatic blood flow.

The **Liver function** slider is *l*. The **Cardiac output** slider is *q*,
because liver blood flow is taken as a fixed share of cardiac output (as is
renal blood flow, below). For a
drug given by mouth whose bioavailability includes a hepatic first pass
(morphine), the new extraction ratio E′ = *l* E / (*q* (1 − E) + *l* E) also
changes the oral bioavailability, F′ = F (1 − E′)/(1 − E), never above 1.

Two limits of the liver slider matter for the chemotherapy drugs.

- **Prodrugs.** Cyclophosphamide and dacarbazine are activated in the
  liver. Lowering the slider raises the plotted parent drug, but the active
  metabolite, which is not plotted, falls.
- **What the studies found.** For some drugs, studies of patients with
  liver disease found no change in pharmacokinetics where the slider
  predicts one. Topotecan's clearance was unchanged in hepatic impairment
  (the Hycamtin label; O'Reilly 1996). Vinorelbine's was unchanged in liver
  dysfunction (Kitzen 2010; Gong 2019). Etoposide's total clearance was
  unchanged in obstructive jaundice, because more drug left in the urine
  (Hande 1990). For these drugs the slider shows what the well-stirred
  model predicts, not what was measured.

## The kidneys

**Renal function** scales only the renal share of a drug's clearance. Each drug's clearance is split into a renal
share, a hepatic share, and the rest, which the table at the foot of this page
gives as a column of its own. The rest is the share no organ slider changes,
and a drug's can be there for either of two reasons. It may be genuinely
elsewhere: plasma and tissue esterases (remifentanil, all of whose clearance is
in it), or Hofmann elimination (cisatracurium). Or the source may not let it be
attributed -- a label that does not quantify biliary excretion (piperacillin),
or a clearance above hepatic blood flow, which leaves no
extraction ratio to compute (labetalol, daunorubicin, oxymorphone). Body
temperature changes the rest either way (see below). Setting renal function
to 0.1 removes 90% of the renal share and nothing else.

Some drugs are **metabolized** by the kidney, not just filtered. Propofol is
the main example. Its total clearance is greater than hepatic blood flow, and
the kidneys are the likely reason: they metabolize about 27% of it, with a
renal extraction ratio of 0.58 measured against renal blood flow (Takizawa
2005). The renal share of such a drug follows the same well-stirred rule as
the liver, with renal blood flow a fixed share of cardiac output:
CL<sub>R</sub>′/CL<sub>R</sub> = *q r* / (*q* (1 − E<sub>R</sub>) + *r* E<sub>R</sub>).
So both renal function and cardiac output change it. A renal share with no
renal extraction ratio is filtration of unchanged drug, which changes in
proportion to renal function. A Patient Profile serum creatinine still
changes the drugs whose models read it, and the slider acts on top of that.

## Cardiac output and distribution

Besides hepatic blood flow, cardiac output scales two things:

- **The intercompartmental clearances** (Q2 and Q3), because distribution to
  the tissues is carried by blood flow.
- **The central volume** (V1), in the same direction. With a low cardiac
  output, a bolus mixes into less blood on its first pass, so early
  concentrations are higher, which a mammillary model expresses as a smaller
  V1. The size of this effect is an assumption, V1 in proportion to cardiac
  output, and is not fitted to data.

## The effect site in low cardiac output

**ke0** is the rate at which the effect site equilibrates with blood. It is set
mainly by the drug's relative solubility in blood and brain, not by brain
blood flow; if it were set by flow, every drug acting in the brain would share
one ke0. A drug that is poorly soluble in brain equilibrates quickly, because
almost nothing has to cross before equilibrium is reached. A highly soluble
drug equilibrates slowly, because a great deal has to cross.

Cardiac output still matters. Picture the same arterial concentration in
normal physiology and in shock. With less brain blood flow, less drug is
delivered each minute, so the effect site rises more slowly. That can be made
exact. If the brain is one well-stirred tissue fed by arterial blood,

V dC<sub>brain</sub>/dt = Q E (C<sub>arterial</sub> − C<sub>brain</sub>/λ), with
E = 1 − exp(−PS/Q),

where V is the brain's volume, Q its blood flow, λ the brain:blood partition
coefficient (the solubility) and PS the permeability-surface product of the
blood-brain barrier. Writing the effect site as C<sub>e</sub> = C<sub>brain</sub>/λ
turns this into the ke0 equation,
dC<sub>e</sub>/dt = ke0 (C<sub>arterial</sub> − C<sub>e</sub>), with

ke0 = Q (1 − exp(−PS/Q)) / (V λ).

Two cases follow. For a drug whose entry is limited by flow (PS much larger
than Q), ke0 ≈ Q / (V λ): it falls in exact proportion to brain blood flow,
whatever the solubility, and solubility sets how many minutes that costs. For
a drug limited by the blood-brain barrier (PS much smaller than Q),
ke0 ≈ PS / (V λ): flow hardly matters.

The simulation below shows this. It uses a brain of 1.4 L with a normal blood
flow of 0.75 L/min, holds one arterial curve fixed, and lowers only brain
blood flow. Each drug's λ is chosen to give its ke0 at normal flow.

<!-- generated: physiology-ke0-figure -->

<!-- generated: physiology-ke0-table -->

The fractional change in ke0 is the same for every flow-limited drug. The delay
it causes is not: at a third of normal brain flow, the fast drug's
equilibration half-time grows by about 3 minutes and the highly soluble drug's
by about half an hour. The permeability-limited drug barely changes.

What remains is how brain blood flow follows cardiac output. While blood
pressure is within the range of cerebral autoregulation, brain flow follows
cardiac output only partly, about as cardiac output to the power 0.35:

- Levine 1994 lowered cardiac output 29.9% with lower-body negative pressure
  without systemic hypotension, and middle cerebral artery velocity fell 15.5%
  (an exponent of 0.47).
- Ogoh 2005 lowered and raised cardiac output with lower-body negative pressure
  and albumin, at constant blood pressure and arterial CO<sub>2</sub>, and
  middle cerebral artery velocity rose linearly with it (an exponent of about
  0.35).
- Vlastra 2021 measured grey-matter blood flow by MRI before and after aortic
  valve replacement: 8.2% more flow per added L/min of cardiac output, from
  4.0 L/min (an exponent of 0.33).

The evidence is not strong. On cardiopulmonary bypass with blood pressure held,
halving pump flow did not change cerebral blood flow (Cook 1997), and a
systematic review of 41 studies judged them too weak to confirm that cardiac
output and cerebral blood flow are coupled (Castle-Kirszbaum 2022). Below the
autoregulatory floor, as in true shock, brain flow becomes pressure-passive and
falls further than this.

So stanpumpR takes ke0 at normal physiology and multiplies it by
CO<sup>0.35</sup>, for every drug whose entry into the brain is limited by
flow. Liver function, renal function and GI absorption leave ke0 alone.

**Morphine is the exception.** It is polar, and it crosses the blood-brain
barrier slowly: its equilibration is limited by the barrier (PS much smaller
than brain blood flow), not by delivery. Its ke0 is then
PS / (V λ), and brain blood flow drops out, as the lowest panel of the figure
above shows. So morphine's ke0 is left as it is at every cardiac output; its
clearance and central volume still change with cardiac output like any other
drug's. A drug is marked this way in the physiology table
(`ke0_permeability_limited`); morphine is the only one so far.

In the app the slower ke0 meets the smaller V1. A 2 mg/kg propofol bolus at
three cardiac outputs, simulated by stanpumpR itself:

<!-- generated: physiology-propofol-table -->

The higher plasma concentration raises the effect-site peak; the slower ke0
delays it.

## The gut

**GI absorption** scales the absorption rate constant (ka) of the oral routes.
At a higher setting the drug arrives sooner, and at a lower one later. The
amount absorbed (the bioavailability) does not change.

## The inhaled anesthetics

The gas engine is already a model of physiology: cardiac output, and its split
among the vessel-rich group (the effect site), muscle and fat, are its own
parameters. So **Cardiac output** acts on the inhaled anesthetics directly,
with nothing scaled by assumption except how the flow is shared. Liver, renal
and GI function do not apply: the agents leave by the lungs, and the engine has
no metabolism or gut.

Eger and Shafer's account of inhaled anesthetic kinetics gives the two effects.

**Uptake.** Less blood passes the lungs, so less agent is carried away and the
end-tidal concentration (FA) rises toward the inspired (FI) faster. The effect
is largest for a soluble agent, whose rise is held back most by uptake, and
small for a poorly soluble one, whose FA/FI is near 1 within minutes whatever
the output.

**Redistribution.** "In the extreme case of hypovolemic shock, cerebral blood
flow is preserved at the expense of blood flow to everything else. In this
reduced heart-brain circuit, FA/FI rises extremely fast." So the flow to the
brain and heart does not fall with cardiac output: it follows the same
autoregulated relation as the effect site of the intravenous drugs, cardiac
output to the power 0.35 (see above). The brain and heart take 16% of resting
output (brain 12%, heart 4%, the 35-year-old reference man of Williams and
Leggett 1989, Table 17), whose vessel-rich group takes 76%. They are part of
that group, so in a body scaled by composition they keep 16/76 of the group's
flow: a 150 kg man of 170 cm, whose group takes 70% of his output, gives them
14.7%. What is left of the
output is shared among the rest of the vessel-rich group, muscle and fat in
their normal proportions. At a tenth of normal output the brain and heart
receive 7% of normal output, nearly three quarters of all there is, and the
rest of the body is all but cut off. At a high output the brain's share falls
and the extra flow goes to the other tissues.

The engine's vessel-rich group is one 6 L compartment. Lumped like that, the
flow the brain keeps in shock would be spread over the kidneys, liver and gut,
and the brain would fill far too slowly. So while the slider is away from
normal, the brain and heart become a compartment of their own, which is then
the effect site. Each part has the group's normal flow per litre, so at normal
output the two fill exactly as the one group did. The engine's agreement with
GasMan is unchanged. The Visualizer draws the whole group, so the agent it
holds still adds up.

Simulated by stanpumpR (70 kg, 6 L/min ventilation, fresh gas 6 L/min):

<!-- generated: physiology-gas-table -->

A low output raises FA/FI, much more for sevoflurane than for nitrous oxide.
The brain fills a little more slowly at first, because less blood reaches it
each minute, as for the intravenous drugs. It then rises above normal, because
its blood comes from lungs at a higher tension. At a high output FA/FI rises
more slowly, and the brain ends lower.

Other effects the same chapter
describes are not modelled yet. These are flow shifted to muscle (exercise,
excitement) or to fat, and children's larger vessel-rich group. The
ventilation-perfusion mismatch of the normal anaesthetised lung is modelled as
a shunt (*Shunt under anesthesia*, below), and so is one-lung ventilation
(*Endobronchial intubation*). Ventilation itself is a
dose-table row.

## Body temperature and the inhaled anesthetics

**Body temperature** (28 to 38 °C) acts on the volatile agents through the two
effects of hypothermia that Eger and Shafer's chapter names, and so does
nitrous oxide, less.

**Solubility rises.** Cold blood and tissue dissolve more agent. Zhou, Liu and
Liu measured the blood:gas partition coefficient of desflurane, sevoflurane
and isoflurane in human blood from 37 to 17 °C. Its logarithm rises in a
straight line as temperature falls, by 3.0, 3.0 and 3.8% a degree. Zhou and
Liu measured the same in human brain, heart, liver, muscle and fat, and each
tissue:gas coefficient takes its own tissue's slope (Steven Shafer, 27
November 2026; until 28 November every tissue took the blood's, the authors
having concluded the increases were approximately the same):

| Per degree of cooling | Desflurane | Sevoflurane | Isoflurane |
|---|---|---|---|
| Blood | 3.0% | 3.0% | 3.8% |
| Vessel-rich group (brain) | 3.2% | 3.1% | 3.0% |
| Muscle group | 3.9% | 3.8% | 4.1% |
| Fat group | 3.3% | 3.8% | 4.3% |

So tissue:blood changes a little with temperature: at 31 °C isoflurane's
brain:blood is 5% lower than at 37 °C, and sevoflurane's fat:blood 5% higher.
More agent is carried away from the lungs, so FA/FI rises more slowly, most
for the more soluble isoflurane.

**Haematocrit changes solubility too.** In the same blood, diluted with saline
to haematocrits of 20 to 40%, Zhou, Liu and Liu found the blood:gas
coefficient to fall as the haematocrit falls: its logarithm by 0.94% for each
percentage point of haematocrit for desflurane, 0.92% for sevoflurane and
1.54% for isoflurane. The
**Haemoglobin** slider sets the haematocrit with it, at three times the
haemoglobin, and each volatile agent's blood:gas coefficient follows from its
value at 45% (15 g/dL): at 7 g/dL sevoflurane's is 0.59 where it is 0.74 at
15, so less is carried from the lungs and end-tidal rises faster. The slider
runs from 12 to 60%, so both of its ends are beyond what was measured.
Nitrous oxide and the tissues' coefficients do not move. This is one person's
blood diluted with saline: between people the haematocrit does not predict
solubility (Esper 2015; Hu, Zhou and Liu 2001), and replacing red cells with
the person's own plasma moved isoflurane's the other way (Lerman, Gregory and
Eger 1984). The oxygen bound to hemoglobin depends on the hemoglobin alone; the
hematocrit enters this solubility, because it is what Zhou measured against,
and, a little, the oxygen dissolved in the blood, through its water fraction. Three
times the hemoglobin is an assumption, and it does not hold in microcytic
or macrocytic anemia, thalassemia, hereditary spherocytosis or sickle cell
disease (Richard Epstein's review, 7 December 2026); given how small the
effect is, the error matters little.

**MAC falls.** Liu, Hu and Liu measured isoflurane MAC in children at 37, 34
and 31 °C. Their regression, MAC = 0.0784 T − 1.203, falls by 4.6% of the
normothermic MAC per degree. (The paper's text says "approximately 5.1%",
which its own regression does not give.) The same fall, 4 to 5% a degree, was
measured for isoflurane and halothane in rats and goats and for desflurane in
rats, so it is applied to all three volatile agents. The MAC band and the
summed MAC follow it.

**Nitrous oxide MAC falls less.** The only measurement in any species is in
rats: Antognini, Lewis and Reitan found MAC 1.9 atm at 37.5 °C and 1.6 atm at
29.7 °C, with the regression MAC = 0.03827 T + 0.3836 atm. That is 2.1% of the
normothermic MAC per degree, about half the volatile agents' fall, as its
smaller change in lipid solubility predicts. It is applied to people because
there are no human data.

**Nitrous oxide is more soluble in the cold too.** Allott, Steward, Flook and
Mapleson gathered nearly 200 temperature coefficients of anaesthetic
solubility from the literature. For nitrous oxide in water and the aqueous
media, blood among them, solubility rises 2.3% a degree as temperature falls.
Their regression predicts 1.1% a degree in oil and fat, where no coefficient
had been measured. stanpumpR applies the first to blood, the vessel-rich group
and muscle, and the second to fat.

Simulated by stanpumpR (70 kg, age 40, ventilation 6 L/min, fresh gas 6 L/min):

<!-- generated: physiology-temperature-table -->

The end-tidal concentration rises more slowly in the cold, but MAC falls
faster than solubility rises. So a given inspired concentration is a deeper
anesthetic in a hypothermic patient. Dialled to the same multiple of MAC, as
the chapter says, induction is slower, most for the soluble agents.

**The thresholds move with MAC.** An inhaled agent's threshold for the time
until threshold, the default or one you type, is its value at 37 °C, which is
the value clinicians know: nobody knows what a tenth of sevoflurane's MAC is at
32 °C. It moves with temperature exactly as MAC does, as it already moves with
age, so a tenth of MAC stays a tenth of MAC. Sevoflurane's default at age 40,
0.18 per cent at 37 °C, is 0.138 per cent at 32 °C; after half an hour at
2 per cent in 6 L/min of oxygen (70 kg, age 40, 6 L/min of ventilation set) the brain takes 15.2 minutes to fall to it, against 12.9 to 0.18 per
cent and 10.4 at 37 °C (a cold patient makes less carbon dioxide, so the washout, which does not ventilate below an end-tidal carbon dioxide of 35 mmHg, runs at 3.0 L/min of alveolar ventilation where it runs at 4.3 at 37 °C). With a temperature event, each moment's threshold is
the one at the temperature in force then. The summed MAC series and its
threshold, 0.1 MAC, follow temperature through the MAC they divide by. (Until
24 November 2026 a threshold was held at its typed tension whatever the
temperature, so at 32 °C the default was 0.13 of MAC.)

**Not modelled.** Cardiac output and
ventilation also fall with metabolism in hypothermia, but they have their own
controls (the Cardiac output slider and the ventilation row), so they are not
counted twice. Lower them yourself to match the patient. The coupling is left
to you on purpose: fever raises cardiac output and cooling would by the same
logic lower it, but the two have different causes (inflammation, and heat lost
to the room), so stanpumpR does not tie one slider to the other. The fall in brain
blood flow is not modelled either. GasMan models none of this:
its source code mentions temperature only in the vaporiser's vapour pressure.

## Altitude and the inhaled anesthetics

**Altitude** (0 to 7,000 m) sets the barometric pressure from West's model
atmosphere, anchored at a sea level of exactly 760 Torr,
P = 760 exp(−0.1112 h − 0.00149 h²) Torr with h in km (West's own equation
reads 759.5 at sea level): 760 Torr at sea level, 605 at 2,000 m, 476 at 4,000 m and 324 at 7,000 m.
West built it for high mountain sites: it predicted the measured pressure at
14 of them, from 3,094 m to the summit of Everest, to within 1%, where the
aviation standard atmosphere (308 Torr at 7,000 m) reads too low. West warns
that it reads a few Torr high at latitudes of 45° and above. Altitude acts on
the inhaled anesthetics only.

**Potency follows partial pressure.** The tensions stanpumpR plots, and MAC,
are partial pressures in % of a standard atmosphere (760 mmHg), so 1 MAC means the same
at every altitude. James and White proposed calling MAC the minimum alveolar
partial pressure for this reason. James and colleagues found that 50% nitrous
oxide raised the pain threshold by 71.5% at a sea-level pressure, 40% at
1,460 m and only 19% at a simulated 3,300 m, falling with its partial
pressure.

**What the machine delivers.** Room air, and every gas from a flowmeter, is a
fraction of the ambient pressure. So 67% nitrous oxide at 7,000 m is 29% of a
standard atmosphere. A variable-bypass vaporizer (sevoflurane, isoflurane)
delivers about its dial's sea-level partial pressure at any altitude, because
the agent's saturated vapour pressure does not depend on the barometric
pressure: James and White found that halothane vaporizers in a pressure
chamber at 5,000 and 10,000 feet delivered the same partial pressure as at
sea level, within 0.1 kPa. The desflurane vaporizer is a heated, pressurised
blender that delivers its dial's volume percent, which is a lower partial
pressure at altitude: to keep the same depth, turn the dial up by 760 over the
pressure. Andrews and Johnston's example turns it from 10% to 12.8% at
2,000 m. So in Denver, at about 1,600 m, 2% sevoflurane on the dial gives the
same partial pressure, and the same MAC, as at sea level, although a monitor
that reads volume per cent shows about 2.4%; only desflurane's dial has to be
turned up.

Simulated by stanpumpR (70 kg, age 40, ventilation 6 L/min, fresh gas
6 L/min):

<!-- generated: physiology-altitude-table -->

**Water vapour.** Inspired gas is humidified in the airway to 47 Torr at
37 °C, whatever the pressure, so the other gases share what is left: 713 Torr
at sea level, 277 Torr at 7,000 m. The sea-level humidification is already
inside the tensions stanpumpR plots, and inside MAC, so only its change with
altitude enters: what the fresh gas brings to the alveoli is multiplied by
((P − 47)/P) / (713/760), exactly 1 at sea level, 0.97 at 3,000 m and 0.91 at
7,000 m. A vaporizer's agent and the oxygen are diluted by it alike. Gas the
patient rebreathes was humidified, dried in the circuit and humidified again,
so the factor cancels for it. In a cooled patient the water vapour pressure is
lower (*Water vapour and body temperature*, below).

**The volumes.** Apart from the humidification, the kinetics do not depend on
the pressure in partial pressures. What changes is where a partial pressure
becomes a volume. The same partial pressure taken up is a larger ambient
volume at altitude, so the concentration and second gas effects are larger,
and so is the volume the oxygen consumed takes. The carbon dioxide is a
larger share of the exhaled gas, so at low flows the absorber, by removing it,
concentrates the rebreathed agent more. At 2 L/min of oxygen with 2%
sevoflurane and a minute ventilation of 5 L/min, the end-tidal tension after
an hour is 1.63% at sea level and 1.73% at 7,000 m, the absorber's
concentration slightly outweighing the humidification.

**Oxygen.** Breathing air at 5 L/min, the alveolar oxygen after 30 minutes falls
from about 101 Torr at sea level to about 9 Torr at 7,000 m: the inspired
partial pressure falls, the water vapour takes its 47 Torr, and the oxygen
consumed takes the same partial pressure from what is left. Climbers at that
height survive by breathing far more than 5 L/min, which the ventilation row
can show. (At a ventilation that leaves the arterial saturation at 50 per
cent the app stops the simulation: *Unsustainable hypoxia*, below.)

**Not modelled.** Flows are
taken as true flows. A bobbin flowmeter calibrated at sea level delivers more
than it reads at altitude: James and White measured about 7% more at 4,800 ft
and 19 to 21% more at 10,000 ft above 4 L/min, close to the square root of 760
over the pressure, and much less at low flows. Acclimatisation (a larger haemoglobin mass, a
hypoxic drive to breathe) is not modelled, and cardiac output and ventilation
keep their own controls. The intravenous drugs do not respond.

## Dead space

The **Dead space** slider (Steven Shafer, 7 December 2026, after Richard
Epstein's review) sets the share of each breath that exchanges no gas: 30 per
cent normally (Nunn and Hill 1960), from 20 to 70 per cent. Above 30 per cent
the excess is alveolar dead space, lungs that are ventilated and not
perfused, which is what Trendelenburg or reverse Trendelenburg, a pulmonary
embolism or a fall in cardiac output adds. The slider is how it is added: the
engine does not raise the dead space by itself when the cardiac output falls.
It does three things:

- the alveolar ventilation falls, (1 - dead space) times the ventilation
  delivered, so the arterial carbon dioxide rises and the agent washes in and
  out more slowly;
- the dead alveoli breathe out inspired gas beside the perfused alveoli's, so
  the end-tidal carbon dioxide falls further below the arterial: at 50 per
  cent, from 20 minutes, the arterial carbon dioxide is 49.6 mmHg at 60
  minutes and still rising, the end-tidal 31.3;
- the oxygen falls a little with the alveolar ventilation.

Below 30 per cent the anatomical dead space is less (a short circuit), and
the end-tidal sample keeps its usual 10 per cent of inspired gas. Like the
other controls, it is applied at a time, so a change of position at 40
minutes is a physiology event at 40.

## Unsustainable hypoxia: where the simulation stops

stanpumpR stops simulating at the first time the arterial oxygen saturation
reaches 50 per cent. Everything stops there, the intravenous drugs as well as
the gases: the curves end, a red dashed line marks the time in every panel,
and a notice above the plot says the simulation stopped for unsustainable
hypoxia. Nothing after that time is computed, shown in the Visualizer or
exported.

Why it stops rather than going on: below that saturation the tissues'
respiration fails, and the model's oxygen consumption, carbon dioxide
production and cardiac output, each held at what the patient's size and
settings give, no longer describe the patient. stanpumpR does not know what
they become there, so it does not simulate it (Steven Shafer, 7 December
2026, keeping the stop after Richard Epstein asked for the run to go on with
a warning: "I don't know the physiology when respiration stops").

The stop is hard, and it is not permanent. Change what led to it before that
time (more oxygen, less air or nitrous oxide, more ventilation, a lower
altitude, a smaller shunt, more haemoglobin) and the simulation proceeds for
as long as the saturation stays above 50 per cent.

The dose table's rules keep a run from starting there. When the ventilator
is turned on, air is set to its rate unless the fresh gas already brings
at least the oxygen the patient consumes (0.26 L/min at 70 kg), and the
ventilator may not start below 4.8 L/min at 70 kg in its default unit,
`L/min (FGC)`, or below 3.5 L/min at 70 kg in `L/min` (both in proportion to the oxygen consumption at other sizes), where
the air adds to the breath: at either, a patient on air at the same rate
settles above 90 per cent saturation. At altitude oxygen is added with the
air, in the proportion that gives the inspired oxygen of air at sea level:
at 5,000 m, 4.7 L/min of air and 1.5 L/min of oxygen for a ventilation of
6.2 L/min. An air flow of 0 at
the start is replaced; a flow you set above 0 is kept. At altitude the oxygen
is a minimum for the start, as the ventilation is. The rules act on the
start only: a flow or a ventilation turned down later is taken as entered.

Steven Shafer, 1 December 2026: "That isn't immediately lethal, but it is very
low," and "It makes the point that stanpumpR is not intended to simulate
death." Below it the model's assumptions no longer hold in any case: a cardiac
output and an oxygen consumption that follow only the sliders do not
describe a patient at that saturation.

Two consequences. Breathing air at the default ventilation, 6.2 L/min (FGC)
at 70 kg with air at the same rate, a run settles at 76 per cent at 4,000 m
and at 57 per cent at 5,000 m and continues; it stops after about eight
minutes at 5,400 m (it is heading for 47 per cent, and the venous blood's
oxygen slows the fall) and within seconds at 6,000 m, so at those altitudes
a run needs supplemental oxygen. (With less air more is rebreathed and the
oxygen is lower: on 4.5 L/min of air with 4.5 L/min set in `L/min`, the same
ventilation delivered, a run settles at 69 per cent at 4,000 m and stops
after about nine minutes at 5,000 m.) (The lungs start on room air whatever is set at time 0,
so a run that starts below 50 per cent has two minutes to rise above it,
which oxygen from the start does within seconds.) A person breathing spontaneously there hyperventilates,
which helps materially; stanpumpR models a ventilated patient, whose
ventilation is what was set. The settings of *Where the arithmetic runs
out*, above, no longer read zero: the emptied venous blood is a warning of
its own, and the simulation stops only if the arterial saturation reaches
50 per cent.

## Fresh gas and the delivered ventilation

The ventilation row has two units, for two kinds of ventilator. `L/min (FGC)`,
the default, is a ventilator with fresh gas compensation or decoupling, which
delivers the ventilation that was set whatever the fresh gas flow (*A
ventilator with fresh gas compensation*, at the end of this section). `L/min`
is a ventilator without it, where the fresh gas adds to each breath; the
paragraphs from here to that one describe it.

A ventilator's bellows deliver the breath that was set, and the fresh gas keeps
flowing into the circuit while they do. During inspiration the valve to the
scavenger is held shut, so the fresh gas entering then has nowhere to go but
the patient (Cicman 1993, for the ventilators of that design; a ventilator
with fresh gas compensation or decoupling does not do this: see the end of
this section). The ventilation delivered is therefore the
ventilation set plus the inspiratory share of the fresh gas (Steven Shafer,
27 November 2026: "Fresh gas adds to delivered ventilation"):

```
delivered ventilation = set ventilation + I / (I + E) x fresh gas flow
```

The **I:E ratio** in the Physiology panel sets the share: 1:1, 1:1.5, 1:2
(the default, a third of the fresh gas), 1:3 or 1:4, one setting for the whole
run. The fresh gas is counted in the lungs' litres, 1.128 per litre on the
flowmeter at 37 °C and sea level. Dead space is 30 per cent of the delivered
ventilation unless the **Dead space** slider sets it (below). For a 70 kg patient with the ventilation set to 6 L/min at 1:2:

| Fresh gas flow | Delivered ventilation | Alveolar ventilation | Alveolar carbon dioxide |
|---|---|---|---|
| 1 L/min | 6.4 L/min | 4.5 L/min | 38 mmHg |
| 2 L/min | 6.8 L/min | 4.7 L/min | 36 mmHg |
| 6 L/min | 8.3 L/min | 5.8 L/min | 29 mmHg |
| 10 L/min | 9.8 L/min | 6.8 L/min | 25 mmHg |

(The carbon dioxide is the settled value, the production, 0.8 of the oxygen
consumed, over the alveolar ventilation. The engine reaches it over an hour
or two, as the body's stores of carbon dioxide adjust; the carbon dioxide
panel draws it.) So turning the fresh gas up hyperventilates the
patient, a little at ordinary flows and considerably at high ones, and the
inhaled anesthetics wash in and out faster with it. With 2 per cent
sevoflurane in 2 L/min of oxygen and the ventilation set to 5.7 L/min, the
brain at 30 minutes reads 1.519 per cent at 1:1, 1.515 at 1:2 and 1.512 at
1:4.

**Rebreathing stops at a higher flow.** The fresh gas must now fill a breath
that it has itself enlarged. Nothing is rebreathed once the flowmeters read
the set ventilation (plus any uptake) divided by 1.128 and by the expiratory
share, E / (I + E): 1.33 times the set ventilation at 1:2 (8.0 L/min for
6 L/min set), 1.77 times at 1:1 and 1.11 times at 1:4.

**The time until threshold** turns the fresh gas up to that flow, the least
that stops rebreathing, and runs the washout at the ventilation it delivers.
For a ventilation in `L/min` that is
the set ventilation over the expiratory share, 1.5 times the setting at 1:2
(Steven Shafer, 27 November 2026: "It should use the higher ventilation as
well. The effect of fresh gas flow in a circle system is often modest, but at
high flows it can be considerable."). Where the fresh gas already running
delivers more ventilation than that, the washout starts from what is being
delivered. For a ventilation in `L/min (FGC)` the fresh gas adds nothing below the
limit of compensation, and the washout runs at the ventilation set, or at
the ventilation being delivered where that is more.

**It does not hyperventilate the patient.** Whatever those give, the washout
runs at no more than the alveolar ventilation at which the end-tidal carbon
dioxide settles at 35 mmHg, 4.3 L/min at 70 kg, which follows the
metabolism and the temperature. Steven Shafer, 2 December 2026: "High CO2 is
OK during anesthesia. It speeds recovery through increased cerebral blood
flow. It also speeds the onset of spontaneous ventilation. Low CO2 is a
problem. Among other things, low CO2 makes it a challenge to turn up
ventilation at the end of the case. Thus, at the end of the case if the
ventilator is below the rebreathing rate, turn it up so that there is no
rebreathing. If the ventilator is hyperventilating the patient to an
End-tidal CO2 < 35, turn it down so that the end-tidal CO2 asymptotically
goes to 35. Obviously it won't happen instantly, but it should approach
that. Otherwise, the increased exhalation of the anesthetic is offset by
cerebral blood flow." And: "we don't want hyperventilated patients. Many
anesthesiologists ignore this, and then wonder why their patients take a
long time to emerge from anesthesia." stanpumpR has no cerebral blood flow
that follows the carbon dioxide, so this rule is how the time until
threshold respects it. So the time until threshold is a time at an
end-tidal carbon dioxide of about 35 mmHg: a patient hyperventilated at
emergence takes longer than it says, because the low carbon dioxide narrows
the cerebral vessels and slows the washout of the brain (and delays the
return of spontaneous ventilation), which the engine does not model. A patient ventilated less than that is left as set.
The rule that preceded it, 1.5 times the setting at 1:2, would have taken
the default patient's end-tidal carbon dioxide from 35 toward 32 mmHg. In
the sevoflurane example above, 6 L/min of fresh gas for 6 L/min set, the
patient is hyperventilated to an end-tidal carbon dioxide of 27 mmHg, and
the time until the brain falls to 0.18 per cent is 11.9 minutes at any I:E
ratio; before the rule it was 7.8 minutes at 1:1, 8.5 at 1:2 and 9.1 at
1:4.

GasMan takes the ventilation as set (see [Differences from
GasMan](help:models/gas-differences)).

**A ventilator with fresh gas compensation.** Many current ventilators deliver
the ventilation that was set whatever the fresh gas flow: the Dräger Primus
with a fresh gas decoupling valve, and the GE Aisys, which measures the
fresh gas entering during inspiration and shortens the ventilator's stroke to
match. The mechanisms differ; the ventilation delivered, which is all the
engine reads, is the same. That is the
ventilation row's default unit, `L/min (FGC)` (since 3 December 2026; Steven
Shafer, 2 December 2026, because the Dräger Primus at Stanford has a fresh
gas decoupling valve): the ventilation delivered is the ventilation set, and the
fresh gas adds nothing to it. A ventilation row the dose table adds is in
that unit, and for a ventilator without compensation you choose `L/min`
instead. Because it is the row's unit, compensation can be turned on or off
at any time in a case with another ventilation row. The default for a row in
`L/min (FGC)` is 6.2 L/min at 70 kg, where the plain unit's is
4.5, because with air at the ventilation's rate it is the same ventilation
delivered and so the same arterial carbon dioxide of 40 mmHg. Nothing is
rebreathed once the flowmeters read the ventilation set (plus any uptake)
divided by 1.128, 0.89 times the setting: 5.5 L/min for 6.2 L/min set, so
the air the dose table starts with, at the ventilation's own rate, is
not rebreathed at all (Steven Shafer, 2 December 2026, of the fresh gas at
the start: "you need to have close to 0 rebreathing at the start of the case
simply to get the inhaled anesthetic into the patient"). Changing the unit of a row already entered keeps its number (except
that the earliest ventilation row is raised to that unit's minimum start,
4.8 L/min at 70 kg, when it is below it), and the carbon dioxide then follows
the new delivered ventilation. Compensation has a limit: the ventilator
can take its own stroke down to nothing and no further, so the patient
receives at least the fresh gas that arrives during inspiration. At an I:E
ratio of 1:2 that is a third of the fresh gas flow in the lungs' litres, so
with 4.5 L/min set and 15 L/min of fresh gas the ventilation delivered is
5.6 L/min, not 4.5 (since 2 December 2026). The time until
threshold washes out at the greater of the ventilation set and the
ventilation delivered, or at less where that would take the end-tidal carbon
dioxide below 35 mmHg. (Steven Shafer, 1 December 2026:
"The user selects FGC when there is fresh gas compensation, so we don't need
to add more click boxes to the UI.")

## Metabolism and the respiratory quotient

The body consumes oxygen and makes carbon dioxide, and the gas engine takes
both from the lungs' gas. Two sliders in the Physiology panel set them, shown
while the dose table has a ventilation row (Steven Shafer, 26 November 2026).

**Metabolism** (0.5 to 2 times normal) multiplies the oxygen consumed, which
at 1 is 245 mL/min for a 70 kg patient (3.5 mL/kg/min) and, for any other
patient, in proportion to the cardiac output, which scales allometrically
(below). Use it for a patient
whose oxygen consumption is not the usual one, a shivering patient for
example. stanpumpR does not choose a value for any condition; the slider is
the user's estimate.

**Oxygen consumption scales with size as the cardiac output does**
(Steven Shafer, 7 December 2026, after Richard Epstein's review of the gas
engine: "Scale oxygen consumption allometrically"). The normal oxygen
consumption is 245 mL/min at 70 kg and, for any other patient, 245 mL/min
times the patient's cardiac output over 5 L/min. With the weight alone that
is 10 x weight^0.75 mL/min, the allometric metabolic rate of Brody and
Kleiber; by body composition (the Patient Profile's fat-free mass switch on)
it follows the lean and fat flows, so excess fat adds little. The body then
takes the same share of the oxygen delivered at every size. Until 7
December 2026 it was 3.5 mL/kg/min of total weight, while the cardiac output
was already allometric: a 3.5 kg neonate consumed 12 mL/min, half of what
neonates do, and a 200 kg patient took 44 per cent of the oxygen delivered,
against 24 per cent at 70 kg, which desaturated his venous blood and,
through the shunt, his arterial blood. The default ventilation follows the
oxygen consumption, so the carbon dioxide still opens at 40 mmHg at every
size:

| Patient | Oxygen consumption (mL/min) | Default ventilation, `L/min (FGC)` |
|---|---|---|
| 3.5 kg neonate | 27 (was 12) | 0.65 L/min (was 0.31) |
| 20 kg child | 97 (was 70) | 2.4 L/min (was 1.8) |
| 70 kg man, 170 cm, 35 years | 245 | 6.2 L/min |
| 150 kg man, 170 cm, 35 years | 347 (was 525) | 8.8 L/min (was 13.3) |

**Cardiac output follows the Metabolism slider** (Steven Shafer, 4 December
2026: "Let cardiac output follow oxygen consumption, so that a raised
metabolism raises the output"). The gas engine raises the cardiac output by
5.5 L/min for each L/min of oxygen consumption the slider adds, the slope of
cardiac output on oxygen uptake in exercise (about 5 to 6 L/min per L/min):

```
cardiac output = Cardiac output slider x (normal output + 5.5 x (Metabolism - 1) x normal oxygen consumption)
```

For a 70 kg patient twice the metabolism raises 5 L/min to 6.35, and half
lowers it to 4.33. Every tissue's blood flow moves in the same proportion, so
the compartments keep their shares. The two sliders multiply. The slope is a
provisional choice, awaiting Steven Shafer's confirmation, and it is measured
in exercise: whether a raised metabolism under anesthesia (sepsis,
hyperthermia, a thyroid storm) raises the output as much is an assumption.
Body temperature does not move the output, although it moves the oxygen
consumed: temperature and cardiac output are deliberately not coupled
(Steven Shafer, 16 November 2026), and the cardiac output slider is there
for a cooled patient whose output has fallen. Until 4 December 2026 the
output stayed where the cardiac output slider put it, whatever the
consumption, so twice the metabolism with 7 g/dL of haemoglobin pumped less
oxygen than the tissues were set to take, and the run stopped at once.

**Body temperature moves oxygen consumption too** (Steven Shafer, 27 November
2026: "Oxygen consumption absolutely follows the temperature slider. That is
why patients are cooled during cardiovascular and brain surgery"). The engine
uses a Q10 of 2.0, so consumption halves for every 10 °C of cooling:

```
oxygen consumption = normal oxygen consumption x Metabolism x 2.0 ^ ((T - 37) / 10)
```

That is 6.9 per cent a degree: 71 per cent of normal at 32 °C, 54 per cent at
28 °C and 107 per cent at 38 °C. The value is from Tveita and Sieck's review,
which gives 2.0 for the whole body in therapeutic hypothermia during
anesthesia. Measurements in people are few. Harris, Seelye and Squire found
1.63 in adults on cardiopulmonary bypass between 37 and 30 °C, and the figure
of 2.4 in common use joins measurements in adults at 20 °C to animal work at
37 °C. The value of 2.0 lies between them (Steven Shafer, 27 November 2026);
more detailed data seem to be lacking. The two factors multiply, so a
shivering patient at 35 °C is set with the temperature slider at 35 and the
Metabolism slider above 1.

**Respiratory quotient** (0.7 to 1.0, 0.8 by default) is the carbon dioxide
made for each volume of oxygen consumed. It is set by the fuel the tissues
burn: the oxidation of glucose makes one molecule of carbon dioxide for each
molecule of oxygen, a quotient of 1.0, and that of a fat such as palmitate 16
for every 23, a quotient of 0.7. A mixed diet gives about 0.8. It does not
depend on body habitus (Steven Shafer, 27 November 2026: "I think RQ is only
dependent on what you eat, not body habitus"). What the patient has not
eaten counts too: fasting lowers it, as fat is burned, and so does a
propofol infusion, whose lipid emulsion is fat; a dextrose infusion raises
it (Richard Epstein's review, 7 December 2026). The slider is set by hand:
stanpumpR does not move it for a propofol or dextrose infusion in the dose
table.

For a 70 kg patient breathing air at 6 L/min, the ventilation set to 6 L/min
at 1:2, with the 10 per cent shunt of anesthesia, after an hour:

| Setting | Alveolar oxygen | Arterial oxygen | Saturation |
|---|---|---|---|
| Normal | 109 mmHg | 77 mmHg | 96.3% |
| Metabolism x0.5 | 129 mmHg | 85 mmHg | 98.6% |
| Metabolism x2 | 69 mmHg | 61 mmHg | 84.8% |
| 32 °C | 123 mmHg | 71 mmHg (95 as read at 37 °C) | 98.5% |
| 28 °C | 131 mmHg | 71 mmHg (110 as read at 37 °C) | 99.3% |
| Respiratory quotient 0.7 | 110 mmHg | 75 mmHg | 96.6% |
| Respiratory quotient 1.0 | 108 mmHg | 80 mmHg | 95.8% |

The arterial oxygen is read on the blood's own dissociation curve (*The
dissociation curve*, below), so the settings act on it twice: through the
alveolar oxygen, and through the carbon dioxide and pH they leave the blood
at. At half the metabolism and this ventilation the arterial carbon dioxide
is 19 mmHg and the pH 7.72, and haemoglobin holds its oxygen at a lower
tension; at twice, 57 mmHg and 7.24, and the saturation is 85% at a tension
that would give 91% at a normal pH. With the cardiac output following the
metabolism, the shunted blood is diluted by more blood at twice and by less
at half, which moves the arterial oxygen a little the other way.

Metabolism matters most where oxygen is scarce: at low fresh gas flows, where
the oxygen delivered must at least equal the oxygen consumed, on air, at
altitude and with a shunt. The respiratory quotient acts on carbon dioxide:
in the table's patient the arterial carbon dioxide settles at 29 mmHg and the
pH at 7.54 with a quotient of 0.7, at 32 mmHg and 7.49 with 0.8, and at
38 mmHg and 7.41 with 1.0. The alveolar oxygen hardly moves, and the arterial
oxygen follows the pH along the dissociation curve. The carbon dioxide, the
carbon dioxide and the saturation are always drawn for a ventilated patient,
and the pH can be (*Carbon dioxide, pH and oxygen saturation*, below).

The sliders set oxygen consumption and carbon dioxide production, and the
Metabolism slider the gas engine's cardiac output with them (above). Nothing
flows the other way: neither changes ventilation or any drug's clearance,
each of which has its own control, and the cardiac output of the
intravenous drugs is the cardiac output slider's alone. Both are recorded by a
physiology event (*Physiology events*, below).
**Water vapour and body temperature.** The gas in the lungs is saturated with
water at the patient's temperature, and the patient supplies the water
(Steven Shafer, 28 November 2026: "The water vapor in the circuit is supplied
by the patient, not the machine, so the temperature should be the patient's
temperature"). A heated humidifier, used most often in children, warms the gas
to body temperature and supplies the water instead, so that the patient is not
cooled by the heat of vaporization; at the lungs it makes no difference, and
stanpumpR does not model one. Cold gas holds less water: the vapour pressure
is 47 mmHg at 37 °C, 35.6 at 32 °C, 28.3 at 28 °C and 49.6 at 38 °C, from
Buck's equation for the vapour pressure of water,

```
vapour pressure = 6.1121 x exp(17.368 T / (238.88 + T)) mb
```

scaled by 0.2 per cent so that 37 °C gives exactly the conventional 47 mmHg.
The other gases share what the water leaves, so a cooled patient breathing
air has a little more inspired oxygen, 2.4 mmHg at 32 °C and 3.9 at 28 °C.
The table above includes it.

GasMan has no oxygen consumption (see [Differences from
GasMan](help:models/gas-differences)).

## Carbon dioxide, pH and oxygen saturation

A ventilated patient's plot always has a **ventilation** panel (the
ventilation set and the ventilation delivered, L/min) and a **carbon dioxide** panel, because a
change at the ventilator or in the fresh gas flow changes the carbon dioxide
(Steven Shafer, 30 November 2026), and with oxygen in the gas an **SpO2**
panel, the arterial saturation, under the arterial oxygen tension's (Steven
Shafer, 4 December 2026: "SpO2 (it needs it's own graph - this reverses my
earlier call)"; from 30 November it was a line on the oxygen panel). Tick
**Arterial pH** under Graph Options, offered while the dose table has a
ventilation row, and the pH panel joins them under the carbon dioxide's (28
November 2026; until 4 December 2026 the box also added the saturation).
The gas engine's panels are at the top of the plot, in the order given on
[Inhaled agents](help:inhaled-agents).

**Carbon dioxide** has two lines, in mmHg. The solid line is the end-tidal
tension, what a capnograph reads: the alveolar tension less 10% for the
alveolar dead space, and 0 while nothing is breathed. The dashed line is the
arterial tension. The shaded band is 35 to 50 mmHg, wider above 40 than below (Steven Shafer, 30 November 2026: "CO2 is good for you"; 2 December 2026: "High CO2 is OK during anesthesia ... Low CO2 is a problem"). Carbon dioxide can only be
raised by lowering the ventilation, or by raising the metabolism or the
respiratory quotient: there is no carbon dioxide flowmeter, and the absorber
is always in the circuit. Because fresh gas adds to the ventilation delivered
(*Fresh gas and the delivered ventilation*, above), a higher fresh gas flow
lowers both lines.

**Diffusion hypoxia.** Carbon dioxide leaves in all the gas that leaves the
alveoli, and it takes up room there. When nitrous oxide is turned off it pours
back from the blood into the lungs, more gas leaves than the ventilator
delivers, and for a few minutes it dilutes both the oxygen and the carbon
dioxide: after an hour of 60 per cent nitrous oxide the end-tidal carbon
dioxide falls by about 0.7 mmHg over the three minutes after a switch to
oxygen, and after a switch to air the alveolar oxygen dips to 88 mmHg before
settling at 93.
Steven Shafer, 30 November 2026: "Years ago, when patients were ventilated by
mask routinely, occasionally a patient on 80% nitrous oxide would simply have
the mask removed, returning them to room air. They frequently turned blue
from just this effect. It was transient, of course, but demonstrates the
point." The same accounting holds in apnoea on oxygen, where the carbon
dioxide that accumulates in the alveoli displaces oxygen. (Until 1 December
2026 the engine let carbon dioxide leave only in the ventilation; three
independent audits found it.)

**Arterial pH** is computed from the arterial carbon dioxide and the plasma
bicarbonate, pH = 6.1 + log10(HCO₃ / (0.0307 × PaCO₂)). The band is 7.35 to
7.45, and the panel does not start at zero.

**SpO2** is the arterial saturation, from the arterial oxygen tension on the
dissociation curve at the blood's own pH, carbon dioxide and temperature
(*The dissociation curve*, below); no pulse oximeter is modelled. The band is
95 to 100%. The axis runs from 80 to 100%, and lower only to show a
desaturation below 80, never below 50, where the simulation stops (Steven
Shafer, 4 December 2026: "the sat panel should probably be drawn from 80 to
100%, only dropping lower to accommodate a desaturation down to 50%").

These panels' lines are drawn whatever the plasma and effect-site line types,
and their hover gives the numbers. They are not drawn under normalization.

**Bicarbonate** is a slider in the Physiology panel, 20 to 32 mEq/L, 24 by
default (Steven Shafer, 27 November 2026). It is an input and nothing else: it
does not follow the carbon dioxide, the temperature or any drug, and it does
not change the body's carbon dioxide stores. It moves the pH, and through the
pH the dissociation curve. A physiology event records it with the other
settings.

**Alpha-stat and pH-stat.** A blood gas machine warms the sample to 37 °C, so
in a cooled patient the numbers it reports are not those of the blood in the
patient: at 32 °C the blood's own carbon dioxide tension is about a fifth
lower, and its pH about 0.07 higher. Managing the reported values to 40 mmHg
and 7.40 is alpha-stat, and it is what stanpumpR shows. While the
dose table has a ventilation row and the body temperature is not 37 °C, Graph Options offers a
**pH-stat display**, which shows the arterial carbon dioxide, pH and oxygen
tension at the patient's temperature. Ticking it asks "Are you sure?
Alpha-stat is recommended.", and only a yes turns it on. It changes only what
is shown: the simulation is the same, and so are the end-tidal line and the
saturation. The pH panel's title says which reading it shows.

## Shunt under anesthesia

The **Shunt fraction** slider, shown while the dose table has a ventilation
row, sets the share of the cardiac output that passes no ventilated
alveoli. That blood reaches the arteries as it left the tissues, mixed venous:
it takes up no oxygen and no anesthetic, and gives none off. Steven Shafer put
the physics so (27 November 2026): if the anesthetic is entering from the
pulmonary arteries, it flows through the lungs unaffected; if it is entering
from the trachea, it never reaches the shunt fraction. So only the
unshunted blood takes gas up from the alveoli, and arterial blood is the
mixture of the two streams. For an anesthetic, which blood carries in
proportion to its partial pressure, the arterial partial pressure is
(1 − shunt) of the alveolar plus the shunt's share of the mixed venous. Oxygen
is carried mostly on haemoglobin, so it is the oxygen contents that mix, and
the arterial partial pressure is read back from the mixture's content
(*Oxygen*, below).

The slider starts at **10%, the shunt under anesthesia**: the venous admixture
of an anaesthetised, ventilated patient with normal lungs. Atelectasis appears
in almost nine of ten anaesthetised patients, and by the inert gas technique it
gives a true shunt of about 6% of the cardiac output (Hedenstierna 2002);
measured by the oxygen method, which also counts blood from poorly ventilated
regions, it was 12 to 13% with both lungs ventilated in patients about to have
lung surgery (Beck 2001). The engine has one shunt to stand for both, and the
10% lies between them: it is an interpolation, not a measurement. Awake, with
healthy lungs, the venous admixture on air is about 3% (Said and Banerjee
1963); the same authors measured shunts on oxygen of 7.4% in emphysema, 8.3%
in diffuse pulmonary fibrosis and 9.1% in marked obesity, which may help in
setting the slider for such a patient. The engine assumes anesthesia and
controlled ventilation from time 0, so nothing in it starts at 3%.

**Oxygen.** The arterial oxygen is computed from the alveolar oxygen as
described under *Endobronchial intubation*, below. For a 70 kg patient at a
cardiac output of 5 L/min, breathing 2% sevoflurane in 6 L/min of fresh gas at
a minute ventilation set to 6 L/min (8.3 L/min delivered, with the fresh
gas's share: *Fresh gas and the delivered ventilation*, above), at 30 minutes
and haemoglobin 15 g/dL:

| Shunt fraction | PaO2 on oxygen | PaO2 on oxygen 2 L/min, air 4 L/min | PaO2 on air | SaO2 on air |
|---|---|---|---|---|
| 0% | 667 mmHg | 294 mmHg | 107 mmHg | 99% |
| 3% | 610 mmHg | 241 mmHg | 95 mmHg | 98% |
| 5% | 570 mmHg | 207 mmHg | 88 mmHg | 97% |
| 10% | 462 mmHg | 138 mmHg | 76 mmHg | 96% |
| 15% | 342 mmHg | 100 mmHg | 68 mmHg | 95% |
| 20% | 217 mmHg | 81 mmHg | 62 mmHg | 93% |
| 30% | 88 mmHg | 62 mmHg | 52 mmHg | 89% |

At 0% the arterial oxygen is the alveolar. Anaemia matters little at 10% (on
air the SaO2 is 94% at 7 g/dL and 96% at 17), and altitude a great deal: on
air the SaO2 is 96% at sea level, 90% at 3000 m and 74% at 5000 m, at the
ventilation set (the model does not hyperventilate as an awake person does).

**The anesthetics.** During uptake the arterial partial pressure is below
end-tidal, by a tenth at the first moment, when the venous blood holds none,
and by less as the tissues fill; during washout it is above. The brain follows
the arterial blood, so it rises a little more slowly than without the shunt,
and end-tidal a little faster, less being taken up. With 2% sevoflurane as
above on oxygen, the brain reads 1.56% at 10 minutes and 1.73% at 30, where
without the shunt it would read 1.61% and 1.76%; desflurane 6%, 5.23% and
5.46% against 5.36% and 5.56%. GasMan has no shunt (see [Differences from
GasMan](help:models/gas-differences)).

A physiology event records the slider, so a shunt that changes during a case
can be followed.

## Endobronchial intubation

The **Endobronchial intubation** box, shown with Altitude while the dose
table has a ventilation row, puts the tracheal tube in one main bronchus.
Eger and Shafer's chapter on inhaled anesthetic kinetics describes what
follows: the intubated lung receives all the ventilation, twice its normal
share, and the other lung is not ventilated but is still perfused. Its blood
takes up no agent and joins the arterial blood at the mixed venous partial
pressure, a right-to-left shunt, so end-tidal and arterial partial pressures
diverge. stanpumpR starts from the chapter's idealisation: half the cardiac
output passes the unventilated lung, and the ventilated lung holds half the
alveolar gas. (The half is the chapter's, kept on Shafer's decision of
2026-11-19. Ticking the box moves the **Shunt fraction** slider from 10% to
50%, and unticking it moves the slider back to 10%; the slider lowers the
half, below.)

How much the arterial rise is delayed depends on solubility. For a poorly
soluble agent the end-tidal tension approaches the inspired whatever the blood
takes, so doubling one lung's ventilation cannot make up for the other, and the
arterial partial pressure starts at about half of normal. For a highly soluble
agent doubling the ventilation doubles the delivery and makes up for it, and
the arterial rise is barely delayed. Eger and Severinghaus predicted this with
an analogue model, and Stoelting and Longnecker confirmed it in dogs and
people. In stanpumpR (fresh gas and ventilation 6 L/min), arterial is 74% of
what it is with a tracheal tube for nitrous oxide at 2 minutes and 80% for
isoflurane, 93% and 89% at an hour, while end-tidal reads a little above it. The Visualizer draws the
arterial bar below the end-tidal one.

**Hypoxaemia.** Doubling the ventilation of one lung nearly makes up for the
other lung's loss of carbon dioxide excretion, because carbon dioxide is freely
soluble in blood. It cannot make up for oxygen. Haemoglobin leaving the
ventilated lung is already nearly saturated, so the extra ventilation adds only
the little oxygen that dissolves, while the shunted half of the blood arrives
at mixed venous content. Hypoxaemia necessarily follows. stanpumpR computes the
arterial oxygen from the alveolar oxygen the engine carries: the oxygen content
of blood leaving the ventilated lung (*The dissociation curve*, below),
less the shunt's share of the body's oxygen use. The oxygen the ventilated lung
loads into its blood then equals the body's use exactly, the same oxygen the
gas engine draws from the alveoli. The result is the **Arterial oxygen**
panel, in mmHg, directly under the inspired oxygen panel, with SpO2 under it; the hover gives the PaO2 and
the SaO2, and the Visualizer shows them
under its title, with a tube or without. For a 70 kg patient at a cardiac output
of 5 L/min and oxygen use of 0.25 L/min, breathing 2% sevoflurane in 6 L/min of
fresh gas at a minute ventilation set to 6 L/min, half the cardiac output shunted
gives, at 30 minutes and haemoglobin 15 g/dL (the sevoflurane dilutes the
oxygen: without it the PaO2 at a 20% shunt is 228 mmHg, not 217):

| Fresh gas (6 L/min) | End-tidal PO2 | PaO2 | SaO2 |
|---|---|---|---|
| Oxygen | 670 mmHg | 48 mmHg | 84% |
| Oxygen 2 L/min, air 4 L/min | 295 mmHg | 42 mmHg | 79% |
| Air | 107 mmHg | 39 mmHg | 75% |

Even with pure oxygen, the PaO2 is about 48 mmHg. That is the shunt's
signature: more oxygen hardly helps, and neither does more ventilation (air at
set to 3 L/min gives 72%, to 12 L/min 76%).

**Shunt fraction.** Ticking the box moves the **Shunt fraction** slider to
50% of cardiac output, its maximum (Steven Shafer, 25 November 2026; one
slider for both shunts, 27 November 2026). In practice hypoxic pulmonary vasoconstriction diverts blood
from the unventilated lung, so the shunt is less than half; the slider stands
in for it. Lower it and watch the oxygenation improve. At 30 minutes, as in the
table above:

| Shunt fraction | PaO2 on oxygen | SaO2 on oxygen | PaO2 on air | SaO2 on air |
|---|---|---|---|---|
| 50% | 48 mmHg | 84% | 39 mmHg | 75% |
| 40% | 60 mmHg | 92% | 45 mmHg | 83% |
| 30% | 88 mmHg | 97% | 52 mmHg | 89% |
| 20% | 217 mmHg | 100% | 62 mmHg | 93% |
| 10% | 462 mmHg | 100% | 76 mmHg | 96% |
| 0% | 667 mmHg | 100% | 107 mmHg | 99% |

On oxygen the PaO2 climbs steeply below a shunt of about 30%, as the
saturated blood from the ventilated lung comes to outweigh the shunted blood.
The agents' arterial partial pressures come toward end-tidal in the same way.
At 0% the unventilated lung takes no blood, and only the ventilated lung's
smaller alveolar volume remains of the tube. A physiology event records the
slider with the box.

**Haemoglobin.** The **Haemoglobin** slider (4 to 20 g/dL, 15 by default) is
shown with the Shunt fraction slider. The oxygen the shunted half fails to carry is the same number
of millilitres per decilitre whatever the haemoglobin, so it is a larger share
of a smaller capacity, and an anaemic patient desaturates more: on pure oxygen
the SaO2 is 67% at 7 g/dL and 85% at 17 g/dL, on air 48% and 77%. A physiology
event records it, so a transfusion or a bleed can be followed. It also sets
the haematocrit, which moves each volatile agent's blood:gas coefficient
(*Haematocrit changes solubility too*, above), at any shunt.

**Oxygen is stored in blood as well as in the lungs.** Since 2 December 2026
the engine follows the oxygen in the venous blood, where most of the blood
is (Steven Shafer: "The apnea question is both real and clinically relevant.
I believe that on room air, and end-expiration the blood holds nearly 4 times
more oxygen than the lungs"; "one venous pool. That is where most of the
blood lives. Leave out myoglobin. I only care about the brain stores, and
myoglobin isn't going to give up oxygen to the brain"). At 70 kg the pool is
4.2 litres and holds about 600 mL of oxygen on air, against 335 mL in the
lungs; it scales with fat-free mass as the lungs do. At a steady state
nothing changes: the lungs give the blood what the body consumes. When the
alveolar oxygen changes, the blood fills or empties over a minute or two, and
the arterial oxygen follows more slowly than the alveolar. In apnoea on air
(a disconnection, or the ventilator turned off, with the lungs at their
end-expiratory volume) the saturation passes 90 per cent in about 20 seconds
and 50 per cent in 1.6 minutes; after breathing oxygen, in 8.7 minutes.
Before the store it was 0.8 and 7.5 minutes. The time until threshold does
not use the store (its high fresh gas flow keeps the oxygen plentiful).

**Before the ventilator starts, the patient is breathing room air** (Steven
Shafer, 2 December 2026: "That was the whole idea of starting with arterial
CO2 = 40"). stanpumpR has no spontaneous ventilation, so until the first
ventilation row the lungs, the blood and the carbon dioxide are held as the
run starts them, on room air at an arterial carbon dioxide of 40 mmHg, and
an anesthetic set before then is not taken up. A ventilator set to 0 at
time 0 is apnea from the start, not a ventilator that starts later. A dose table with gases and
no ventilation row at all cannot arise in the app, which adds one.

**Where the arithmetic runs out: oxygen delivery below consumption.** The
blood that passes the ventilated lung must carry all the oxygen the body
consumes. With a large shunt, little haemoglobin, a low cardiac output or a
high metabolism together, it cannot. At a 50 per cent shunt, 4 g/dL and
twice the normal metabolism, a 70 kg patient consumes 490 mL/min, and the
6.35 L/min of cardiac output (raised by the metabolism, above), half of it
through the ventilated lung, carries 7.4 mL in each decilitre even on pure
oxygen: 235 mL/min. The venous blood is then emptied, the tissues taking
all there is and still less than they consume, and there is no steady
state. stanpumpR says so in a warning of its own above the plot, "Oxygen
delivery is below consumption from" the time the venous blood's oxygen is
exhausted (Steven Shafer, 4 December 2026: "say 'oxygen delivery below
consumption' as a warning of its own rather than as arterial
desaturation"). The warning stops nothing. The arterial oxygen is computed
as usual: the blood from the ventilated lung, saturated, mixed with the
shunted blood, which carries none, so here half the end-capillary content,
a saturation of 66 per cent. If that falls to 50 per cent the simulation
stops for unsustainable hypoxia (below), as it would for any other cause.
Until 4 December 2026 an emptied venous pool read an arterial oxygen and
saturation of zero, the lower bound (Steven Shafer, 28 November 2026), which
stopped the simulation at once though the lungs were full of oxygen. A real
patient would not go on consuming more oxygen than is delivered: the tissues
would take less, and would be dying.

**Altitude.** The arterial oxygen starts from the alveolar oxygen, which falls
with the barometric pressure, so the hypoxaemia deepens with altitude. On air
the SaO2 is 75% at sea level, 67% at 3000 m and would be 49% at 5000 m, where
the app stops the simulation (*Unsustainable hypoxia*, below); on oxygen 84%,
81% and 79%. (The ventilation is what was set, with the fresh gas's share: the model does not
hyperventilate at altitude as an awake person does.)

**Not modelled.** Hypoxic pulmonary vasoconstriction as a process: it
diverts part of the blood from the unventilated lung over minutes, so the shunt
is about half only at first and the hypoxaemia then eases, which the Shunt
fraction slider, or a physiology event that lowers it, can only step through;
the lungs' unequal sizes; the slow absorption of the
gas trapped in the unventilated lung; and oxygen stores other than the venous
blood's (arterial blood as a store, tissue oxygen and myoglobin), so the
arterial oxygen follows the tube or the fresh gas over a minute or two, as the
venous blood fills or empties, and not also over the longer time those stores
would add.

**The dissociation curve.** How much oxygen haemoglobin holds at a given
tension depends on the blood's temperature, pH and carbon dioxide. stanpumpR
uses the curve of Dash, Korman and Bassingthwaighte, whose half-saturation
tension, the P50, is 26.8 mmHg at 37 °C, pH 7.4 and a carbon dioxide of
40 mmHg, and moves with all three: 20.6 mmHg at 32 °C and 16.8 at 28 °C;
31 mmHg at pH 7.2 and 23 at pH 7.6. The curve is read at the patient's own
temperature, with the arterial pH and carbon dioxide the gas engine computes.
So a hyperventilated or cooled patient, whose haemoglobin binds oxygen more
tightly, has a lower arterial oxygen tension for the same oxygen in the
blood, and an acidotic patient a lower saturation at the same tension.
Dissolved oxygen is 0.0026 mL/dL for each mmHg, also Dash's; each gram of
haemoglobin carries 1.34 mL when saturated. At standard conditions the curve
agrees with Severinghaus's, which stanpumpR used at every temperature and pH
until 29 November 2026, to within 0.3 of a percentage point of saturation.

In a cooled patient the arterial oxygen has two readings. In vivo, at the
patient's temperature, is what the blood has in the patient. A blood gas
machine warms the sample to 37 °C, where the same blood with the same oxygen
reads higher: 71 mmHg in vivo at 32 °C is 95 mmHg in the machine. stanpumpR
plots the reading at 37 °C (alpha-stat), and the in-vivo value only with the
pH-stat display chosen in Graph Options.

## Body temperature and the intravenous drugs

Cooling slows the elimination of most intravenous drugs, because enzymes and
filtration work more slowly in the cold. stanpumpR multiplies each drug's
capacity to eliminate it by exp(−0.0658 (37 − T)), 6.4% less for each degree
below 37 °C, so 55% of normal at 28 °C, and 6.8% more at 38 °C. The figure is
Michelsen and colleagues' fit to remifentanil in patients on bypass between 20
and 35 °C, the one human study across most of the slider. The rest of the evidence
agrees within its scatter, about 6 to 8% per degree: CYP enzymes in liver
tissue, glucuronidation, filtration by the kidney (amoxicillin, ceftazidime
and doxacurium), esterases (remifentanil) and the chemical breakdown of
atracurium.

The factor acts on what the liver and kidneys can do, not on how much blood
reaches them, which is the Cardiac output slider's. So a drug whose clearance
is limited by liver blood flow changes less: propofol keeps 82% of its
clearance at 28 °C. In patients cooled deeply on bypass, Bartošová and
colleagues found propofol clearance at 42% of normal at 28 °C, because flow
falls too. Lower the Cardiac output slider as well to reproduce that: at 0.4
of normal, propofol falls to 44%. Only drugs with a physiology row respond;
volumes, intercompartmental clearances and ke0 do not change.

## Fever

The slider reaches 38 °C, where thermal stress starts. Every relation above
was measured in people at or below 37 °C (only Antognini's rats reached 38
°C), so the degree above 37 is an extrapolation of each of them: elimination
capacity 6.8% higher, the volatile agents 3 to 4% less soluble, and MAC 4.6%
higher (nitrous oxide's 2.1%). The slider stops at 38 °C because above it
enzymatic action starts to fail, which cannot be extrapolated (Steven Shafer,
25 November 2026).

The sliders move in small steps on a log scale, so the multiple a slider
shows is rounded: x0.50 applies 0.501, x2.00 applies 1.995. The difference is
far below anything the curves can show, and it is not an error.

## Physiology events: physiology that changes during a case

Every physiology change is an event (Steven Shafer, 4 December 2026: "If we
add a time field, then physiological changes are ALWAYS events. I think that
is easier to understand."). Set the controls, type a time beside **Apply** in
the plot's time units, and click Apply. The settings are recorded as an event
labelled **Physiology** in the Events panel, which Apply turns on; resting the
pointer anywhere on that label shows what it recorded. An event already at
that time is replaced. Apply is enabled only while the settings shown differ
from those in force at the time typed, so to return to normal at 60 minutes,
click Reset to normal, type 60 and click Apply. Loading a link or a teaching
scenario puts the physiology in force at time 0 on the controls. When you type
a time, the controls show the physiology in force then, unless you have moved
them since: an event recorded at a later time starts from what is in force
there, so a change of one setting does not undo an earlier event's others.

* physiology is **normal until the first event** (every multiple at 1,
  37 °C, sea level, a tracheal tube), and steps to each event's settings at
  its time, as a step, not a ramp. An event at time 0 is the physiology from
  the start. For a gradual change, create several events, a few minutes
  apart;
* moving a control changes nothing until Apply;
* at each step **the drug in each compartment stays where it is**. Volumes,
  clearances and flows change; amounts do not move from one compartment to
  another. A central volume that halves therefore doubles the plasma
  concentration at that instant. This is the conversion Steven Shafer wrote
  for the Zuppa dexmedetomidine model, whose parameters change on and off
  bypass, and it is checked against an exact matrix-exponential solution;
* for the inhaled anesthetics, the partial pressures in the breathing
  circuit and the lungs carry across a step in cardiac output, temperature
  or intubation, and a cooled tissue keeps the agent it held at a lower
  partial pressure, because it now dissolves more of it. A step in altitude
  moves gas in or out of the lungs and the circuit, which keep their volume:
  going up, gas leaves at the composition it has, so every partial pressure
  falls with the pressure; going down, the lungs draw in fresh gas, as
  much as the fresh gas flow supplies of what they inspire (with no fresh
  gas flowing, nothing is drawn, and the vaporiser adds nothing). A change
  of altitude within a run is a teaching device: an anesthesia machine is
  not on an airplane, and the altitude does not change during a real case.
  For a few minutes after a descent at a low fresh gas flow the lungs are
  still refilling, so the alveolar gases add up to less than the pressure
  there is (at 2 L/min from 3,000 m to sea level, 606 mmHg of 713 at the
  step, and full by about five minutes); the same holds, by under 2 per
  cent, for the lungs' gas at a step in temperature.
  Dissolved agent does not move at the step. MAC steps with the temperature;
* the time until threshold, at each moment, assumes the physiology in force
  at that moment continues.

Events are edited, moved and deleted with the other events (double-click the
Events panel); the dialog shows each Physiology event's settings, only those
away from normal. They travel in a bookmark and are listed in the exported
workbook. A clinical event that changes a drug's model (bypass, for
dexmedetomidine) and a physiology event act together.

What does not follow the events: a drug whose model the sliders do not change
(*Which drugs respond*, below); a drug on the saturable (Michaelis-Menten),
transit-chain or other special engines, or one that forms a metabolite, whose
PK the event engine cannot switch during a run; a drug changed by the
antiseizure interactions, whose own segments take precedence; and a dose
table with a rate into the tissue depot (a regional-anaesthesia infusion, or
an extended-release oral form the program releases that way), which keeps
normal physiology throughout and is named in the panel. A TCI pump plans on
the physiology in force at time 0 (an event at time 0 included); a later event is one the pump does not know of,
so the concentration drifts from the target, as it would in a patient. The Visualizer shows the physiology in force as the run plays, an
endobronchial tube pulled back (or slipping in) during the run included: the
unventilated lung is greyed in the 2D view until the tube is tracheal. A
patient cooled or rewarmed during the run is drawn too: each tissue is drawn
at its capacity at the temperature in force, so a cooled tissue's box (2D) or
glass (3D) widens as its solubility rises, and its partial pressure falls at
the moment of cooling while the agent it holds does not change.

## The sliders and the Bayesian update

When measured concentrations update a drug ([Bayesian updating](help:models/bayesian)),
the fit is made at normal physiology throughout, and the physiology events are
applied to the patient it finds. The measurements describe the patient as
they found them, so applying a change afterwards asks what would happen to
that patient, and does not refit. The model's own line, "(population)", is
drawn at the physiology applied too.

## Which drugs respond

The inhaled anesthetics respond to **Cardiac output**, **Body temperature**,
**Altitude** and **Endobronchial intubation**, as described above.

Only drugs whose renal share and hepatic share were read in a published
source respond. Any other drug ignores the sliders, and the panel lists it
under **Not changed**. Rows marked "not yet" are still waiting for a readable
source for a missing value.

**Which drugs the panel calls changed.** A drug is listed under **Changed**
when the settings you have moved actually change its parameters, not merely
when stanpumpR holds physiology data for it. The two are different: 36 dosable
drugs, most of the antibiotics among them, have no hepatic share of clearance
at all, so moving the liver slider leaves them exactly where they were. Most of
those are cleared by the kidney, and the renal slider does reach them, but not
all: remifentanil is cleared by plasma esterases and cisatracurium chiefly by
Hofmann degradation, and no slider moves either. They appear under **Not
changed by these settings**, which is a different statement from **Not changed
(no physiology data yet)**: stanpumpR has the drug's data, and these particular
settings are what leave it alone. Until December 2026 every one of them was
listed as changed, so a liver-only adjustment claimed a change in vancomycin
while its curve stood still.

This holds when you have recorded physiology events as well. A drug is then
built once for each event's settings, and it is listed under **Changed** when
any of them moves it, which is also when its curve leaves the grey comparison
ribbon. The curve that ribbon is drawn against is simulated through the same
events with every setting left normal, so the only difference between the two
is the physiology itself: a drug the panel calls unchanged shows no ribbon at
all. Until December 2026 the comparison was simulated without the events, which
left a hairline ribbon on such a drug -- the difference between two ways of
advancing the same unchanged model rather than any effect of the sliders.

**A drug the sliders reach through its metabolite.** A few drugs have no row
of their own but form an active metabolite that does, and it is the
metabolite's curve the sliders move: codeine's morphine, hydrocodone's
hydromorphone, oseltamivir's carboxylate and tenofovir alafenamide's
tenofovir. The panel lists those under **Changed through its metabolite**, and
names the metabolite, because the parent's own panel does not move and sending
you there would mislead. Until December 2026 they sat under **Not changed**,
which told you the sliders did nothing for a drug whose drawn metabolite was
moving. A row may be written for a metabolite alone: where the parent is given
orally and only its apparent clearance is known, no extraction ratio can be
computed for it, while a renally cleared metabolite that carries most of the
exposure needs none.

**A computed extraction ratio.** Where no hepatic extraction ratio has been
measured, it is computed from the hepatic share of the drug's clearance:
E = hepatic share × CL / (Q<sub>H</sub> × B:P), with CL the model's own
plasma clearance for the reference man, Q<sub>H</sub> normal hepatic blood
flow, 1.675 L/min (25% of a resting cardiac output of 6.7 L/min, Williams
and Leggett 1989), and B:P the blood-to-plasma concentration ratio. Where no
B:P was found it is taken as 1 and the row says so. The renal share is the
measured fraction of an intravenous dose excreted unchanged in the urine,
not the share a model's creatinine-clearance term implies; the two can
differ (melphalan 0.13 measured, 0.43 in Nath's model), and the covariate
stays the patient's. A route outside the liver and the kidney (chemical
hydrolysis, irreversible binding to protein, deamination throughout the
body) is changed only by **Body temperature**.

**Chemotherapy** (2026-11-17): the drugs with a row are listed in the
table. The drugs that form an active metabolite (doxorubicin, irinotecan,
cisplatin, gemcitabine, capecitabine) have no row, so they do not respond;
nor do the saturable drugs (paclitaxel, fluorouracil, ifosfamide,
thioguanine). Where the program chooses a model by the
patient's age and the one chosen cannot be scaled (vincristine and
cyclophosphamide in children, oxaliplatin's biliary-store model), the
panel says **Not changed for this patient**.

**Antiseizure drugs** (2026-11-18): thirteen have a row. Most models are oral
fits whose clearance is CL/F; with bioavailability near 1 and extraction
ratios at most 0.06, the difference is immaterial, and each row says so.
Levetiracetam's hydrolysis in blood and tissues is changed only by **Body
temperature**. Phenytoin's saturable elimination is outside the sliders,
and ethosuximide's renal share (0.25) is Bauer 1982's renal against total clearance in healthy adults. The rows act through the
antiseizure interactions too, which rebuild each victim at the sliders'
physiology.

**The remaining anaesthetic drugs** (2026-11-18): fentanyl, hydromorphone,
ketamine, rocuronium and vecuronium now have computed extraction ratios
(0.39, 0.48, 0.54, 0.50 and 0.46; rocuronium's 0.21 since its model became
Kleijn 2011 on 2026-11-23, and ketamine's 0.60 since its model became Ihmsen
2001 on 2026-11-30), and sufentanil has Lange's measured 0.92
with 62% of its clearance hepatic. Hydromorphone's blood-to-plasma ratio is
1.35. Rocuronium and vecuronium were measured in plasma and are quaternary
amines, which stay out of red cells, so their ratio is taken as
1 − haematocrit, 0.55; fentanyl's and ketamine's were not found and are
taken as 1. Each row's notes give the measurements that disagree.

**High-extraction drugs** (2026-11-18): propranolol, metoprolol,
verapamil, diltiazem, nicardipine, naloxone, flumazenil, buprenorphine and
intravenous haloperidol have extraction ratios computed from their
intravenous clearances (0.51 to 0.75), so their clearance follows cardiac
output more than liver function. Where an oral bioavailability is known
(metoprolol, verapamil, diltiazem, propranolol), it agrees with the computed
ratio or implies a somewhat larger one. Oxymorphone and labetalol are held
back: their models' clearances exceed hepatic blood flow, so no extraction
ratio can be computed without a measured blood-to-plasma ratio.

**Kidney-cleared drugs** (2026-11-18): the antibiotics cefazolin,
cefalexin, meropenem, piperacillin, cefepime, gentamicin, tobramycin,
amikacin and vancomycin; enoxaparin, fondaparinux and dabigatran;
gabapentin, pregabalin, lisinopril, hydrochlorothiazide, metformin,
milrinone, digoxin, dofetilide, sotalol, ganciclovir, tranexamic acid,
mannitol, lithium, pramipexole, amantadine and magnesium sulfate. Each
renal share is the fraction its label gives as excreted unchanged; where a
label says only "almost exclusively" or "predominantly" (gentamicin,
tobramycin, sotalol, lithium), the row says the number is a judgement.
Mannitol's is 1 (since 2026-12-26; 0.8 until then): its label's "approximately
80%" is what is recovered in the urine in three hours, "with lesser amounts
thereafter", and a share of 0.8 could not give the 36-hour half-life the same
label reports in renal failure.
Most of these models already read the patient's serum creatinine; the
**Renal function** slider acts on top of it, as a what-if beyond the
measured value.

**Amiodarone** (2026-12-17): all three entries respond — intravenous
amiodarone (E 0.168), long-term oral amiodarone (E 0.097 from its apparent
CL1/F) and desethylamiodarone (E 0.107). All of them are wholly hepatic:
renal excretion of unchanged amiodarone is negligible, renal impairment does
not alter its disposition and it is not dialysable, and the drug is
N-dealkylated by CYP3A and CYP2C8. Because every one is low extraction, the
**Liver function** slider moves clearance nearly in proportion and **Cardiac
output** hardly at all, which is what the human studies found: no change in
amiodarone clearance across mild, moderate and severe left ventricular
dysfunction, no cardiac covariate in the largest population analysis, and a
label that reports amiodarone unchanged in cirrhosis while its metabolite
falls. The parent is robust and the metabolite is what moves.

The oral entry is the program's one metabolite-forming model the sliders
carry. All of its clearance is formation of desethylamiodarone, so the
formation rate constant *is* the parent's own elimination rate constant and
moves with it; both moieties carry the same hepatic row, so the 0.90
steady-state ratio between them is approximately preserved, and over nearly
all of the slider range the two move the same way. How closely depends on
where you put the sliders: the two
extraction ratios, 0.097 and 0.107, are close but not equal, so the ratio
holds to within half a per cent at a halved liver and moves by up to about
9 per cent at the corners of the range (at a tenth of normal cardiac output
with ten times normal liver function it reaches 0.99). In a thin band of
settings, about a sixth of one per cent of the range and hugging the line
where cardiac output and liver function are moved by the same factor, the
two clearances straddle normal, so one rises while the other falls; a
halved cardiac output with liver function at 1.13 is such a setting. What
holds everywhere is that the metabolite never overtakes the parent: over
the whole range the ratio never exceeds 0.99. A model that forms a
metabolite from only part of its clearance is still not scaled, because the
share of that clearance which forms the metabolite need not change in the
same proportion. **A physiology
event AFTER time 0 is a separate matter**: the event engine cannot switch a
metabolite-forming model's parameters during a run, so once the event table
holds an event later than 0 amiodarone is held at normal physiology
throughout, and the panel names it. Apply at time 0, which is what the Time
field offers by default, is not that case: an event at 0 with none after it
is the physiology the run starts at, handed to the engines as the sliders
are, so amiodarone answers it in full.

Through a later event, desethylamiodarone is held at normal physiology with
its parent, and so is any metabolite you have not given directly, because
its whole curve is what the parent formed:
were it to follow the events on its own, its volumes would step at an event
while the concentrations formed by a parent that never stepped did not, and
the Visualizer, which draws the amount in a compartment as the concentration
times the volume, would show the drug in the central compartment jump at the
event when the simulation never produced a jump. A metabolite you *do* give
in its own right still follows the events, its curve then being its own.

No human study has measured amiodarone's clearance in liver disease, and the
label's cirrhosis observation comes from a single dose, which cannot detect a
clearance change in a drug whose half-life is measured in weeks. The liver
slider here shows what the well-stirred model predicts from the route of
elimination, not a measured effect.

**Fluoxetine and norfluoxetine** (2026-12-17): both respond, and both are
wholly hepatic (E 0.036 and 0.039, computed from the model's apparent oral
clearances). The Prozac label is unusually direct about both directions.
Renal: in depressed patients on dialysis, fluoxetine 20 mg once daily for
two months produced steady-state fluoxetine *and* norfluoxetine
concentrations comparable with normal renal function, which is what a renal
share of zero reproduces exactly. Liver: in cirrhosis fluoxetine's
half-life was prolonged to a mean of 7.6 days against 2 to 3 days, and
norfluoxetine's elimination was delayed to 12 days against 7 to 9, so both
clearances fall and, all of the parent's clearance being formation of the
metabolite, both steady-state concentrations rise. That is what the pair of
rows gives when you lower **Liver function**, so unlike amiodarone the
direction here is one somebody measured rather than one the well-stirred
model predicts.

Two things the slider does not fix. The model was fitted to steady-state
troughs alone, so its time course is not physiological -- it reaches steady
state within a day where real fluoxetine takes about a month -- and the
slider moves a trough, not a washout; its own page says so. And the
label records that fluoxetine's metabolism is not dose-proportional, while
the model is linear, so the slider shows a proportional change in a drug
whose real metabolism saturates.

**Local anaesthetics** (2026-11-18): bupivacaine (E 0.28) and mepivacaine
(E 0.27) have computed extraction ratios; the sliders change their systemic
disposition, not their absorption from the injection site. Lidocaine and
ropivacaine form their toxic metabolites (MEGX, PPX) through a transit
compartment between formation and the metabolite, which the sliders do not
carry, so they are not scaled.

<!-- generated: physiology-table -->

## References

Allott PR, Steward A, Flook V, Mapleson WW. Variation with temperature of the
solubilities of inhaled anaesthetics in water, oil and biological media.
*Br J Anaesth* 1973;45:294-300. doi:10.1093/bja/45.3.294

Andrews JJ, Johnston RV. The new Tec 6 desflurane vaporizer.
*Anesth Analg* 1993;76:1338-41. doi:10.1213/00000539-199376060-00027

Antognini JF, Lewis BK, Reitan JA. Hypothermia minimally decreases nitrous
oxide anesthetic requirements. *Anesth Analg* 1994;79:980-2.
doi:10.1213/00000539-199411000-00027

Bartošová T, Šíma M, Prskavec T, et al. Deep hypothermia reduces the predictive accuracy of the Eleveld
propofol model: population pharmacokinetic modelling in cardiac surgery.
*Biomed Pharmacother* 2026;200:119523. doi:10.1016/j.biopha.2026.119523

Beck DH, Doepfmer UR, Sinemus C, Bloch A, Schenk MR, Kox WJ. Effects of
sevoflurane and propofol on pulmonary shunt fraction during one-lung
ventilation for thoracic surgery. *Br J Anaesth* 2001;86:38-43.
doi:10.1093/bja/86.1.38

Buck AL. New equations for computing vapor pressure and enhancement factor.
*J Appl Meteorol* 1981;20:1527-32.
doi:10.1175/1520-0450(1981)020<1527:NEFCVP>2.0.CO;2

Castle-Kirszbaum M, Parkin WG, Goldschlager T, Lewis PM. Cardiac output and
cerebral blood flow: a systematic review of cardio-cerebral coupling.
*J Neurosurg Anesthesiol* 2022;34:352-63. doi:10.1097/ANA.0000000000000768

Cook DJ, Proper JA, Orszulak TA, Daly RC, Oliver WC. Effect of pump flow rate
on cerebral blood flow during hypothermic cardiopulmonary bypass in adults.
*J Cardiothorac Vasc Anesth* 1997;11:415-9. doi:10.1016/s1053-0770(97)90047-1

Dash RK, Bassingthwaighte JB. Erratum to: Blood HbO2 and HbCO2 dissociation
curves at varied O2, CO2, pH, 2,3-DPG and temperature levels. *Ann Biomed Eng*
2010;38:1683-701. doi:10.1007/s10439-010-9948-y

Dash RK, Korman B, Bassingthwaighte JB. Simple accurate mathematical models of
blood HbO2 and HbCO2 dissociation curves at varied physiological conditions:
evaluation and comparison with other models. *Eur J Appl Physiol*
2016;116:97-113. doi:10.1007/s00421-015-3228-3

Eger EI II, Severinghaus JW. Effect of uneven pulmonary distribution of blood
and gas on induction with inhalation anesthetics. *Anesthesiology*
1964;25:620-6.

Eger EI II, Shafer SL. The evolution of pharmacokinetics. Chapter 8 of Eger's
scientific autobiography, manuscript, 2017.

Cicman JH, Skibo VF, Yoder JM. Anesthesia systems. Part II: operating
principles of fundamental components. *J Clin Monit* 1993;9:104-111.

Esper T, Wehner M, Meinecke CD, Rueffert H. Blood/gas partition coefficients
for isoflurane, sevoflurane, and desflurane in a clinically relevant patient
population. *Anesth Analg* 2015;120:45-50. doi:10.1213/ANE.0000000000000516

Gong J, Cho M, Gupta R, Synold TW, Frankel P, Ruel C, Fakih M, Chung V, Lim D,
Chao J. A pilot study of vinorelbine safety and pharmacokinetics in patients
with varying degrees of liver dysfunction. *Oncologist* 2019;24:1137-1145.
doi:10.1634/theoncologist.2018-0336

Hande KR, Wolff SN, Greco FA, Hainsworth JD, Reed G, Johnson DH. Etoposide
kinetics in patients with obstructive jaundice. *J Clin Oncol*
1990;8:1101-7. doi:10.1200/JCO.1990.8.6.1101

Harris EA, Seelye ER, Squire AW. Oxygen consumption during cardiopulmonary
bypass with moderate hypothermia in man. *Br J Anaesth* 1971;43:1113-20.
doi:10.1093/bja/43.12.1113

Hedenstierna G. Airway closure, atelectasis and gas exchange during
anaesthesia. *Minerva Anestesiol* 2002;68:332-6.

Hiraoka H, Yamamoto K, Miyoshi S, et al. Kidneys contribute to the
extrahepatic clearance of propofol in humans, but not lungs and brain.
*Br J Clin Pharmacol* 2005;60:176-82. doi:10.1111/j.1365-2125.2005.02393.x

Hu P, Zhou JX, Liu J. Blood solubilities of volatile anesthetics in cardiac
patients. *J Cardiothorac Vasc Anesth* 2001;15:560-2.
doi:10.1053/jcan.2001.26531

James MF, Manson ED, Dennett JE. Nitrous oxide analgesia and altitude.
*Anaesthesia* 1982;37:285-8. doi:10.1111/j.1365-2044.1982.tb01100.x

James MF, White JF. Anesthetic considerations at moderate altitude.
*Anesth Analg* 1984;63:1097-105. PMID 6239572

Kitzen JJ, Puozzo C, de Jonge MJ, Brandely M, Verweij J. Mild to moderate
liver dysfunction does not require dose reduction of oral or intravenous
vinorelbine: results of a pharmacokinetic study. *Eur J Cancer*
2010;46:266-9. doi:10.1016/j.ejca.2009.10.031

Lerman J, Gregory GA, Eger EI II. Hematocrit and the solubility of volatile
anesthetics in blood. *Anesth Analg* 1984;63:911-4.

Levine BD, Giller CA, Lane LD, Buckey JC, Blomqvist CG. Cerebral versus
systemic hemodynamics during graded orthostatic stress in humans.
*Circulation* 1994;90:298-306. doi:10.1161/01.cir.90.1.298

Liu M, Hu X, Liu J. The effect of hypothermia on isoflurane MAC in children.
*Anesthesiology* 2001;94:429-32. doi:10.1097/00000542-200103000-00011

Michelsen LG, Holford NH, Lu W, Hoke JF, Hug CC, Bailey JM. The pharmacokinetics
of remifentanil in patients undergoing coronary artery bypass grafting with
cardiopulmonary bypass. *Anesth Analg* 2001;93:1100-5.
doi:10.1097/00000539-200111000-00006

Ogoh S, Brothers RM, Barnes Q, et al. The effect of changes in cardiac output
on middle cerebral artery mean blood velocity at rest and during exercise.
*J Physiol* 2005;569:697-704. doi:10.1113/jphysiol.2005.095836

O'Reilly S, Rowinsky E, Slichenmyer W, et al. Phase I and pharmacologic
studies of topotecan in patients with impaired hepatic function. *J Natl
Cancer Inst* 1996;88:817-24. doi:10.1093/jnci/88.12.817

Said SI, Banerjee CM. Venous admixture to the pulmonary circulation in human
subjects breathing 100 per cent oxygen. *J Clin Invest* 1963;42:507-15.
doi:10.1172/JCI104739

Stoelting RK, Longnecker DE. Effect of right-to-left shunt on rate of
increase in arterial anesthetic concentration. *Anesthesiology*
1972;36:352-6.

Takizawa D, Hiraoka H, Goto F, Yamamoto K, Horiuchi R. Human kidneys play an
important role in the elimination of propofol. *Anesthesiology*
2005;102:327-30. doi:10.1097/00000542-200502000-00014

Tveita T, Sieck GC. Physiological impact of hypothermia: the good, the bad,
and the ugly. *Physiology (Bethesda)* 2022;37:69-87.
doi:10.1152/physiol.00025.2021

Vlastra W, van Nieuwkerk AC, Bronzwaer AGT, et al. Cerebral blood flow in
patients with severe aortic valve stenosis undergoing transcatheter aortic
valve implantation. *J Am Geriatr Soc* 2021;69:494-9. doi:10.1111/jgs.16882

West JB. Prediction of barometric pressures at high altitude with the use of
model atmospheres. *J Appl Physiol* 1996;81:1850-4.
doi:10.1152/jappl.1996.81.4.1850

Wilkinson GR, Shand DG. Commentary: a physiological approach to hepatic drug
clearance. *Clin Pharmacol Ther* 1975;18:377-90.

Williams LR, Leggett RW. Reference values for resting blood flow to organs of
man. *Clin Phys Physiol Meas* 1989;10:187-217.
doi:10.1088/0143-0815/10/3/001

Zhou J, Liu Y, Liu J. Combined effect of hypothermia and crystalloid
hemodilution on the solubility of volatile anesthetics in human blood.
*Chin Med J (Engl)* 2002;115:1014-9.

Zhou JX, Liu J. The effect of temperature on solubility of volatile
anesthetics in human tissues. *Anesth Analg* 2001;93:234-8.
doi:10.1097/00000539-200107000-00047
