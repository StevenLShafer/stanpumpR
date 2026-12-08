# Richard Epstein's review of the gas engine, 7 December 2026

Richard Epstein, who ran GasMan through its API for
the validation of the gas engine against GasMan, reviewed the engine on
7 December 2026: the general approach, the choices Steven Shafer listed,
and the mathematics document (`docs/gas-engine-mathematics.tex`), which he
annotated. This page lists each of his points and what was done about it.
He asked for the email to win where it and his PDF notes disagree; they did
not disagree on anything below.

His general verdict was that the engine had effectively replaced GasMan
with a more accurate model.

## Changed

| His point | What was done |
|---|---|
| Oxygen consumption is linear in weight (3.5 mL/kg/min) while the cardiac output is allometric. That pushes back on the physiology and rules out large animals. | **Changed** (Shafer, 7 December 2026: "Scale oxygen consumption allometrically"). The consumption is now 245 mL/min at 70 kg and, for any other patient, in proportion to the cardiac output: 10 W^0.75 mL/min with the weight alone, and following the lean and fat flows by body composition. The share of the delivered oxygen the body takes is the same at every size (it was 11% at 3.5 kg and 44% at 200 kg against 24% at 70 kg). The carbon dioxide production follows, and so do the default and the least ventilation and the oxygen the dose table's rules supply, so the carbon dioxide still opens at 40 mmHg at every size. A 3.5 kg neonate now consumes 27 mL/min (it was 12); a 150 kg man of 170 cm 347 (it was 525). GasMan has no oxygen, so the validation against it is unchanged. `getGasBody()`, `gasMetabolicSize()`, `defaultGasVentilation()`; help *Oxygen consumption scales with size as the cardiac output does* on the Physiology page. |
| "Sea level pressure" should be the standard atmosphere: sea level pressure is not a constant (hurricanes). The hard-coded 760 and 713 should be P_B. | **Terminology changed** throughout the documents, the help and the code's text: tensions are in per cent of a *standard atmosphere*, 760 mmHg. The mathematics document now says, in its section on the unit, that 760 and 713 are the unit and not an assumption that the patient is at sea level: the patient's barometric pressure enters through r = P_B/760 wherever a volume or a fraction meets a partial pressure, which is why the engine already ran at altitude. A barometric pressure such as a storm's is the altitude that gives it. |
| A glossary of abbreviations at the front of the mathematics document. | **Added**: *Symbols and abbreviations*, after the contents. |
| Internal remarks ("Claude's choice and a decision for Shafer", the history of the round-3 audits) are not for distribution. | **Removed** from both LaTeX documents: provisional figures are now called provisional, and the audit history is in this folder, not in the documents. |
| r and w are used before they are defined. | r and w are now defined where the fresh gas first uses them (section 4.1), and both are in the glossary. |
| The unclear "it" on page 10 (the reservoir), and "the application" on page 11. | Both rewritten: the sentence names the gas pushed out of the alveoli, P, and says that equation (7) is the corrected balance; "the application" is now stanpumpR throughout. |
| The recalculation interval is not discussed, and GasMan's "breath" confused him: it is not the ventilator's rate. | The *Sub-steps* section existed; it now says outright that the engine has no breaths, that GasMan's tick (which it calls a breath) comes from the weight and not the ventilator, and how much the step matters: for a two-hour plot of 1 L/min of oxygen and 1 L/min of nitrous oxide with 2% sevoflurane, turned off at 60 minutes, the app's 647 recorded times differ from a fixed 0.01-minute step (12,000 times) by at most 0.07% of the peak in alveolar sevoflurane and 0.09% in nitrous oxide. The help's new *What the engine does not model* says the same. |
| Air sums to 99%: what is the missing 1%? | The starting state now says it: 0.93% argon, 0.04% carbon dioxide and traces, not carried; argon is inert and poorly soluble, so leaving it out moves no other gas. |
| Does stanpumpR do closed, semi-open and open circuits? Our "semi-closed circuit" (GasMan's) misled him: the circle is clinically semi-closed. | The documents now call GasMan's 8 L box *GasMan's well-mixed circuit* and say that, as a clinical term, semi-closed describes the circle stanpumpR models whenever some exhaled gas is rebreathed. The mathematics document says that closed, low-flow and high-flow are one circle at different fresh gas flows, and that Mapleson circuits are not modeled. |
| The hemoglobin tip mentions hematocrit at 3:1, which fails in microcytic and macrocytic anemias. Why mention hematocrit at all? | The tip, the Physiology page and the mathematics document now say that oxygen carriage depends on the hemoglobin alone, that the hematocrit enters only the volatile agents' blood solubility because Zhou measured solubility against hematocrit, and that three times the hemoglobin is an assumption that fails in those anemias, thalassemia and spherocytosis; the effect is small either way. |
| The respiratory quotient moves with fasting, propofol (its lipid) and dextrose, not only with what is eaten. | The tip and the Physiology page say so. The slider is still set by hand: stanpumpR does not move it for a propofol or dextrose infusion in the dose table. |
| Say that the emergence times assume an end-tidal carbon dioxide of 35, and that hyperventilation prolongs them, and why. | The Physiology page's *It does not hyperventilate the patient* now says that the time until threshold is a time at an end-tidal carbon dioxide of about 35 mmHg, and that a hyperventilated patient takes longer, because low carbon dioxide narrows the cerebral vessels and slows the brain's washout, which the engine does not model. |
| At altitude (Denver) a clinician would need to enter 2.4% sevoflurane to give 2% of a sea-level atmosphere. | **Not so for a variable-bypass vaporizer**, which the engine already models: the vapor in its chamber is at the agent's saturated vapor pressure, which depends only on temperature, and the dial splits the flow so that the output carries the partial pressure the dial names, its per cent of a standard atmosphere, whatever the ambient pressure; so 2% on the dial in Denver is the same partial pressure, and the same MAC, as at sea level (James and White 1984), although a monitor that reads volume per cent shows about 2.4%. Only desflurane's Tec 6 delivers volume per cent and has to be turned up, by 760 over the pressure. Both documents and the help now say so. |
| GE Aisys machines measure the fresh gas and adjust the ventilator: is that the same as the Dräger's fresh gas compensation? | Yes, for the engine: it reads only the ventilation delivered, which is the setting in both, until the fresh gas entering during inspiration is more than the setting, when it is that fresh gas (at 4.5 L/min set, 15 L/min of fresh gas at 1:2 delivers 5.6 L/min). The help now names both machines. |
| He could not find where to change the physiology or the carbon dioxide. | The *Inhaled anesthetics* help page now has *Where the controls are*: the machine is the dose table; the end-tidal carbon dioxide follows the ventilation, as on a ventilator; the patient's physiology is the sidebar's Physiology section, shown once the dose table has a ventilation row, and a change is applied at the time typed beside **Apply**. |
| Hyperventilation and cerebral blood flow; V/Q mismatch (a pulmonary embolism, reverse Trendelenburg); dead space that changes with position; an exhausted or channeled absorber. | Each is now listed under *What the engine does not model* (help, gas engine page) and *What is not modelled* (mathematics document), with the shunt slider named as the stand-in for every cause of venous admixture. |

## The graphs and the Visualizer

He found the anesthesia machine screen "cute" but "a 1D view of a slice in time", and wrote that "the graphs are more informative". The graphs are stanpumpR itself: its main plot, the default view, is every quantity against time (the ventilation, the flowmeters, each agent's end-tidal and brain tension, MAC, the inspired and arterial oxygen, SpO2 and the end-tidal carbon dioxide), and until the Visualizer was added it was the only picture stanpumpR drew. The Visualizer's three views are additions for teaching, opened from a button under the plot. GasEngineR, the real-time simulator whose controls are the machine screen, is getting the same graphs beside the machine (its step 8).

## Decided by Shafer on 7 December 2026

| His point | Decision |
|---|---|
| Do not stop at a saturation of 50%; let the run continue with an overlay warning. | **Kept the hard stop** ("I don't know the physiology when respiration stops"): below it the oxygen consumption, carbon dioxide production and cardiac output the model holds no longer describe the patient. The stop's message and the Physiology help page now say so. |
| Scale VO2, VCO2 and cardiac output allometrically. | **Done**: the cardiac output was already to weight^0.75; the oxygen consumption follows it, and the carbon dioxide production follows the oxygen consumption (above). |
| Is stanpumpR for teaching or for individual patients? | **Both**, with his caveat that individual use would need measurement of the drugs' action at their effect site. |
| An API for variability at scale. | **Built** ("we need program the API for the gas engine"), in R: `simulateGases(parameters =)` takes individual values of the body's volumes, flows and oxygen consumption and of each gas's partition coefficients and MAC, and `simulateGasesBatch()` runs one simulation per row of a table and returns them in one long table. No HTTP endpoint until stanpumpR is hosted where an API can be served. |
| Label the lungs "alveolar (≈ end-tidal)" in the Visualizer. | **Keep "end-tidal"** (confirming his decision of 2 December). |
| Make the dead space a control (position). | **Built** on Claude's recommendation: a Physiology slider (and a GasEngineR control), 20 to 70% of each breath, 30% by default, the excess above 30% alveolar dead space. |
| Model CO2 absorbent exhaustion or channeling. | **Not modeled** ("Don't model absorbent exhaustion"). |
| Model user errors such as wrong units. | **Not modeled**: "If someone wants that, they can select the wrong units, if offered. If not offered, that is to limit choices to sensible ones." |
| Opioids lowering MAC can take the volatile agent below MAC-awake (high-dose remifentanil). | **Built** on Claude's three recommendations: the MAC panel draws the agent alone and MAC-awake at 0.5 MAC, and the app warns when the opioid-adjusted MAC is 1 or more while the agent alone is below 0.5; the threshold is fixed (Katoh, Uchiyama and Ikeda 1994: 0.36 MAC without fentanyl, 0.30 at 2 ng/mL), and an intravenous hypnotic silences it. |
| Cardiac output following metabolism uses exercise data, which may not apply under anesthesia. | The slope, 5.5 L/min per L/min, stays provisional; the documents say that it is measured in exercise and that its application under anesthesia is an assumption. |
| Residents may have only a laptop, a phone or a tablet; the graphs are more informative than the machine screen. | The graphs now open in a window of their own beside the machine (the **Graphs** button), and GasEngineR has a phone and tablet layout. |

## Research uses he proposed

- **Parameter variability at scale.** Pass individual parameters to the API (or the R package) so that hundreds of thousands of simulations can explore population variability, as he and Frank did with GasMan's API. For the intravenous drugs, the same machinery could show that propofol TCI's achieved concentrations under ±25% variability are parallel to the target, which bears on why the United States has not approved TCI. Today the R package can be scripted, but varying a drug's parameters means editing them by hand, and the gas engine's body can be overridden only through undocumented arguments; the HTTP API serves only the intravenous drugs. A documented argument for parameter multipliers in `simulateDrugsWithCovariates()` and `simulateGases()`, with an example script, is the natural next step after GasEngineR.
- Miami against Denver (altitude), positional dead space, MAC reduction by remifentanil below 0.5 MAC, and the effect of the hematocrit assumption in the anemias, each a study the engine could support.

## Agreed, no change

Esper's blood:gas coefficients ("I don't think small adjustments here create
any issues"); Mapleson's MAC; thresholds defined at 37 °C; the Q10 of 2.0;
water vapor from the patient's temperature; temperature and cardiac output
not coupled; one venous oxygen pool without myoglobin; the separate warning
when oxygen delivery falls below consumption; a carbon dioxide band of 35 to
50 mmHg; alpha-stat by default; the 10% shunt; the vaporizer adding its
vapor to the carrier; showing what the user set; the drawn capnogram; and
the structure, checked against Eger's last chapter ("I think your current
model accurately reflects his thinking and the science").
