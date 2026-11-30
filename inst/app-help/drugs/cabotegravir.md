### The model

The model comes from Han and colleagues (*Br J Clin Pharmacol* 2022;88:4607-4622, doi 10.1111/bcp.15439). They pooled 16 studies: 1647 adults, 72% with HIV-1 and 26% women, and 23,926 concentrations. The doses were 10, 30 or 60 mg by mouth and 12,169 gluteal injections of 200 to 800 mg of the long-acting suspension. The patients were 18 to 74 years old (median 36) and weighed 41 to 168 kg (median 76.6).

The model has two compartments, with first-order absorption from the tablet and from the injection. The parameters are apparent (divided by the bioavailability of the injection), at 76.6 kg:

- **Oral absorption:** ka 1.41 /h; the tablet's bioavailability is 75.6% of the injection's.
- **Injection absorption:** ka 0.000733 /h in a man with a BMI of 25.4, an absorption half-life of 5.6 weeks. It is 50.9% slower in women and falls with BMI, as (BMI/25.4)<sup>-0.766</sup>.
- **Clearance:** CL/F 0.151 L/h × (weight/76.6)<sup>0.618</sup>.
- **Volumes:** V2/F 5.27 L and V3/F 2.43 L, each × (weight/76.6)<sup>0.702</sup>, with Q/F 0.507 L/h × (weight/76.6)<sup>0.618</sup>.

The curve is total cabotegravir in plasma; more than 99.8% is bound to protein.

### Weeks, not hours

After an injection the depot empties far more slowly than the body clears the drug, so the decline after the peak is the depot emptying (flip-flop kinetics). The terminal half-life is 5.6 weeks in men and 11.5 weeks in women at a BMI of 25.4, against 36.5 hours after a tablet. Concentrations stay measurable for a year after the last injection. When cabotegravir is added to a short plot, stanpumpR offers to show 365 days.

### What is held at the source's reference

Han found three more covariates that the Patient Profile cannot enter, and each is held at the model's reference:

- **Smoking:** a current smoker clears cabotegravir 17.4% faster. The curve is a non-smoker's.
- **Split injections:** two half-doses raise the absorption rate by 47.8%. The labels give one injection of 2 or 3 mL.
- **Needle length:** the absorption rate rises with needle length, as (length/1.5 inch)<sup>0.478</sup>. The curve is for a 1.5-inch needle, which 88.5% of the injections used.

Race and age were tested and not kept.

### Body size

Weight is the source's own covariate on every clearance and volume, so it is kept as fitted and evaluated at the pharmacokinetic weight when [the scaling switch](help:models/fat-free-mass) is on. The BMI on the absorption rate is the patient's own, from weight and height.

### Checks

The Apretude label (Table 10) gives the exposures from the manufacturer's population model. At the typical 76.6 kg man this model gives:

| | This model | Apretude label |
|---|---|---|
| 30 mg by mouth once daily, AUC over 24 h at steady state (mcg·h/mL) | 150 | 145 |
| 600 mg IM every 2 months, AUC over 2 months at steady state (mcg·h/mL) | 3,974 | 3,764 |

The label's median time to peak after an injection is 7 days.

### Dose

Doses are entered in mg of cabotegravir, as labelled (a Vocabria tablet holds 30 mg of cabotegravir as 31.62 mg of the sodium salt):

- **Vocabria:** 30 mg by mouth once daily, as a lead-in of about a month or to bridge missed injections.
- **Apretude (PrEP):** 600 mg IM, 600 mg a month later, then 600 mg every 2 months.
- **Cabenuva (treatment, with rilpivirine):** 600 mg IM, then 400 mg monthly; or 600 mg, 600 mg a month later, then every 2 months. Rilpivirine is a separate injection; the library has no model of long-acting rilpivirine.

Each injection is entered as its own mg IM dose.

### A curve assumes every dose was taken

Missed or late injections lower the trough, and the tail after the last injection lasts a year: see [A curve assumes the drug was taken](help:cautions).

### What is not plotted

There is no therapeutic range for plasma cabotegravir. Han draws the protein-adjusted 90% inhibitory concentration from cell culture, 0.166 mcg/mL, on the simulated curves, and others take four times it, 0.664 mcg/mL, as a target trough. These are floors, not a range, so no band is drawn.

### Children

The labels give exposures in adolescents of at least 35 kg that are similar to adults'. The model is an adult one, and there is no children's model in the library.

### Pregnancy

No clearance has been measured in pregnancy. In HPTN 084 (Delany-Moretlwe 2025), women who became pregnant and stopped injecting had a tail half-life of 52.8 days, against 60.3 days in non-pregnant women, a difference that was not significant. Because the tail is the depot emptying, that says the injection is absorbed at about the same rate in pregnancy; it does not measure clearance. Cabotegravir is cleared by UGT1A1, like raltegravir, whose clearance rises in late pregnancy, so a rise is possible but unmeasured. Whether pregnancy changes cabotegravir's pharmacokinetics is unknown, and nothing is changed when **Pregnant** is ticked.
