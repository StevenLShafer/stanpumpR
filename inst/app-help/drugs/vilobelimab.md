### The model

Vilobelimab (Gohibic) is a chimeric IgG4 monoclonal antibody that binds the complement split product C5a. It leaves the rest of the complement cascade intact, including the membrane attack complex. Gohibic is not an approved product. In the United States it is authorized only under an Emergency Use Authorization (April 2023), for adults hospitalized with COVID-19, started within 48 hours of invasive mechanical ventilation or ECMO.

No population model of vilobelimab has been published in a journal. The model here is the sponsor's, as the FDA reproduces it in its review of the Emergency Use Authorization (2023, pages 77-87). It was fitted in 174 patients with hidradenitis suppurativa, given 400 to 1600 mg intravenously every one to four weeks. The final model has two compartments and two elimination pathways working side by side:

- a linear clearance of 0.0138 L/h;
- a saturable pathway with a capacity (Vmax) of 1.80 mg/h and a half-saturation concentration (Km) of 13.6 mcg/mL.

The central volume is 3.72 L. The rate constants between the compartments are 0.0109 /h out and 0.0120 /h back, which make a peripheral volume of 3.38 L and an intercompartmental clearance of 0.0405 L/h.

Elimination saturates, so doses do not simply add. The curve comes from numerical integration over the whole dose table, the engine that runs [tocilizumab](help:drugs/tocilizumab) and [evolocumab](help:drugs/evolocumab). At low concentrations the terminal half-life is about 78 hours; near 200 mcg/mL, where the treatment keeps it, it is about 250 hours. The fact sheet reports a half-life of 95 hours after one 4 mg/kg dose in healthy volunteers, and an exposure that rises more than in proportion to the dose, which is the saturation this model carries.

### Not fitted in COVID-19

The model describes patients with hidradenitis suppurativa, not critically ill patients with COVID-19. Steven Shafer decided (2026-11-30) to use it as published, because it is the only model there is. The sponsor simulated the COVID-19 regimen with it and compared the result with the trough concentrations measured on day 8 in the phase 3 PANAMO trial. The simulated median was 231 mcg/mL and the observed median 154 mcg/mL (84 patients). The model's typical patient gives 201 mcg/mL, and Lim and colleagues (2023) report a geometric mean of 138 mcg/mL. So in a ventilated patient with COVID-19 the curve may run 30 to 50% high. The FDA reviewers judged the model to predict the troughs reasonably, and could not say whether the disease or the patients' characteristics explained the difference.

### Covariates

The final model has weight on the central volume, and weight, the baseline disease score (IHS4), baseline C5a, eGFR and age on Vmax. The review prints the exponents but not the reference values they are centred on, nor the cohort's demographics. None can be applied, so the model is the typical patient's.

- **Body size**: every volume and clearance, Vmax included, is scaled by fat-free mass from stanpumpR's 70 kg reference man, because the cohort's weight, height, age and sexes are not printed. Km is a concentration and is not scaled. With [the scaling switch](help:models/fat-free-mass) off, the published values are used for everyone.
- **Renal function**: an IgG4 is not filtered, and the model's eGFR term cannot be applied without its reference.
- **Pregnancy**: no concentrations have been measured in pregnancy, and nothing is applied. In monkeys the antibody crossed the placenta.

### Product and doses

Gohibic, 800 mg in 250 mL, infused over 30 to 60 minutes on days 1, 2, 4, 8, 15 and 22 while the patient is in hospital. Doses are entered in `mg` or `mg/kg`, and as an infusion in `mg/hr` or `mg/kg/hr`: an 800 mg dose over an hour is `800 mg/hr` from its start, then `0 mg/hr` an hour later. The sepsis study (Bauer 2021) dosed 2 or 4 mg/kg.

### What is not plotted

Concentration only, in mcg/mL. The effect is the suppression of C5a, which is not drawn. No therapeutic range is established. From plots in hidradenitis suppurativa, the sponsor estimated by eye that an average concentration of about 120 mcg/mL halves C5a. Steven Shafer decided (2026-11-30) not to draw it, since it is not a therapeutic range.
