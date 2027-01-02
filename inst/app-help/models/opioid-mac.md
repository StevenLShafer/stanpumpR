Opioids lower MAC: with an opioid on board, less inhaled agent is needed to prevent movement at incision. With **Graph Options → Include opioid - MAC interaction** ticked, the MAC-equivalents panel reports the alveolar concentration relative to the opioid-reduced MAC, so the same end-tidal concentration counts for more. The gas concentrations themselves do not change.

## The model

The opioids present are combined on one scale by dividing each effect-site concentration by that opioid's MEAC and adding, exactly as the [MEAC panel](help:models/meac) does:

```
U = Σ Ce_i / MEAC_i
```

The fractional reduction in MAC is a sigmoid in U,

```
R(U) = Emax × U^γ / (U50^γ + U^γ)
```

so the MAC in force is MAC₀ × (1 − R), and an alveolar concentration worth M multiples of MAC without opioid is worth M / (1 − R) with it. Nitrous oxide needs no separate term, being already summed into the MAC equivalents as a fraction of its own MAC.

| Parameter | Value | Meaning |
|---|---|---|
| Emax | 0.9 | Ceiling: opioids cannot replace the anesthetic entirely |
| U50 | 1.76 MEAC | Opioid level at half the ceiling |
| γ | 1 | Slope |

These give a 50 per cent reduction in MAC at about 2.2 MEAC.

## This is an approximate model

The published studies of opioid MAC reduction do not agree well with one another, and the parameters above are a rough fit to nine published points rather than a formal analysis. They were adopted in October 2026 as a placeholder, and are expected to be replaced. The comparison with the published data, using stanpumpR's own MEAC values, is:

| Study | Opioid, plasma concentration (remifentanil: arterial whole blood) | U (MEAC) | Observed reduction (%) | This model (%) |
|---|---|---|---|---|
| McEwan 1993, cited by Brunner 1994 | fentanyl 1.67 ng/mL | 2.8 | 50 | 55 |
| Katoh 1999 | fentanyl 3 ng/mL | 5.0 | 61 | 67 |
| Katoh 1999 | fentanyl 6 ng/mL | 10 | 74 | 77 |
| Brunner 1994 | sufentanil 0.145 ng/mL | 2.6 | 50 | 54 |
| Lang 1996 | remifentanil 1.37 ng/mL | 1.4 | 50 | 39 |
| Lang 1996 | remifentanil 32 ng/mL | 32 | 91 | 85 |
| Westmoreland 1994 | alfentanil 28.8 ng/mL | 0.74 | 50 | 27 |
| Sebel 1992 | fentanyl 0.78 ng/mL | 1.3 | 59 | 38 |
| Sebel 1992 | fentanyl 1.72 ng/mL | 2.9 | 67 | 56 |

The model falls short at low opioid levels and for alfentanil and remifentanil, part of which is the MEAC each is scaled by rather than the curve. The parameters are isolated in `R/opioidMacInteraction.R` so that they can be replaced without touching anything else.

## Other drugs that lower MAC

Opioids are not the only drugs that lower MAC. Dexmedetomidine, the benzodiazepines, ketamine and propofol lower it too, and stanpumpR does not show it: with one of them on board, the MAC-equivalents panel understates how much anesthetic effect the patient has. Each opioid also enters only through its MEAC, with no potency of its own on MAC.

## Movement is not awareness: the MAC-awake warning

MAC is the concentration at which half of patients do not move in response to incision. An opioid lowers it a great deal, so with the interaction on the MAC panel can read 1 or more while the agent itself is well below what keeps a patient unaware. Opioids lower MAC-awake far less than they lower MAC: sevoflurane's MAC-awake was 0.36 MAC without fentanyl and 0.30 MAC at a fentanyl concentration of 2 ng/mL, and 1 ng/mL made no significant difference (Katoh, Uchiyama and Ikeda, *Br J Anaesth* 1994;73:322-5). Richard Epstein raised this in his review of the gas engine.

So with the interaction on and an opioid given, the MAC panel also draws the **agent alone** (the summed MAC equivalents in the brain without the opioid, dotted) and **MAC-awake** (dashed, at 0.5 MAC). From the first time the opioid-adjusted MAC is 1 or more while the agent alone is below 0.5 MAC, a warning above the plot says *Possible awareness*. Three choices, Steven Shafer's of 7 December 2026:

- **0.5 MAC.** MAC-awake is about a third of MAC for sevoflurane, isoflurane and desflurane; 0.5 leaves a margin, as a warning should.
- **The opioid does not move it.** Holding MAC-awake fixed errs toward warning, which is the safer way to err, rather than adding a second uncertain interaction model.
- **Silent with an intravenous hypnotic.** With propofol, ciprofol, etomidate, ketamine, esketamine, dexmedetomidine, midazolam or remimazolam given at a dose above 0, awareness is the hypnotic's to cover, and neither the lines nor the warning appear.

## Interaction with *Time until threshold*

When the MAC time until threshold is computed with this interaction on, the opioid's effect is held at its value at the moment the agents are turned off, although in truth the opioid effect-site concentration would keep changing. The resulting error has no fixed direction: the MAC time may read too long or too short, depending on whether the opioid's own effect-site concentration is still rising or already falling at that moment.

With a short-acting opioid at a high rate the error is large. An example: remifentanil 0.2 mcg/kg/min with 2 per cent sevoflurane in 2 L/min of oxygen for 60 minutes, in a 70 kg 40-year-old man, both stopped together, with a threshold of 0.1 MAC. The line reads 64 minutes, where the time with the remifentanil washing out alongside the sevoflurane is 14 minutes. The remifentanil is at 5.4 times its MEAC, which lowers MAC by 68 per cent, and holding that reduction after the infusion has stopped asks the sevoflurane to fall to a third of the threshold it would otherwise have to reach, while the remifentanil itself is gone within minutes. (These figures were measured on 2 January 2027, when the MAC time until threshold began to be read from the vessel-rich group rather than the end-tidal gas; read from the end-tidal gas the same case gives 45 and 11 minutes. Until then this page gave 24.6 and 22.5 minutes, measured on 25 November 2026, which the program no longer reproduces.)

## What to look for

[The opioid-MAC scenario](scenario:opioid-mac-interaction) gives 1.5 per cent sevoflurane with a remifentanil bolus and infusion. Untick the interaction and the MAC-equivalents line drops to the raw alveolar fraction of MAC.

## References

Brunner MD, Braithwaite P, Jhaveri R, et al. MAC reduction of isoflurane by sufentanil. *Br J Anaesth* 1994;72:42-46.

Katoh T, Uchiyama T, Ikeda K. Effect of fentanyl on awakening concentration of sevoflurane. *Br J Anaesth* 1994;73:322-325.

Katoh T, Kobayashi S, Suzuki A, Iwamoto T, Bito H, Ikeda K. The effect of fentanyl on sevoflurane requirements for somatic and sympathetic responses to surgical incision. *Anesthesiology* 1999;90:398-405.

Lang E, Kapila A, Shlugman D, Hoke JF, Sebel PS, Glass PSA. Reduction of isoflurane minimal alveolar concentration by remifentanil. *Anesthesiology* 1996;85:721-728.

Westmoreland CL, Sebel PS, Gropper A. Fentanyl or alfentanil decreases the minimum alveolar anesthetic concentration of isoflurane in surgical patients. *Anesth Analg* 1994;78:23-28.

Sebel PS, Glass PSA, Fletcher JE, Murphy MR, Gallagher C, Quill T. Reduction of the MAC of desflurane with fentanyl. *Anesthesiology* 1992;76:52-59.
