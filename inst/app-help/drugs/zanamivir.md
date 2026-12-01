Zanamivir is a neuraminidase inhibitor for influenza. This page models the **intravenous** form, given to patients in hospital. The US product, Relenza, is a powder for oral inhalation; no intravenous zanamivir is approved in the United States, and it is marketed in Europe as Dectova.

### The model

Zuo 2020 pooled eight studies: 125 healthy adults and 533 adults and children in hospital with influenza (58 under 18 years, from 7.1 to 188 kg). Zanamivir is cleared almost entirely by the kidneys, so its clearance follows the creatinine clearance.

- **Clearance:** 6.82 L/h in a healthy adult with normal kidneys. With influenza it is 24% lower (× 0.756). That factor is applied to every patient here, because intravenous zanamivir is given only for influenza: a typical adult with influenza clears 5.16 L/h.
- **Renal function:** clearance is unchanged above a creatinine clearance of 97 mL/min. Below it, clearance falls in a straight line, by 0.929% per mL/min. The creatinine clearance is Cockcroft-Gault from 13 years and Schwartz (1987) below, from the Patient Profile's serum creatinine; when the field is blank, a normal creatinine for age and sex is assumed.
- **Volumes:** V1 12.3 L and V2 6.52 L at 70 kg (together 18.8 L, about the volume of extracellular fluid), each in proportion to weight^0.711; the intercompartmental clearance 4.82 L/h in proportion to weight^0.658.

When [the scaling switch](help:models/fat-free-mass) is on, weight is read with the patient's fat-free mass, for the volumes and for the creatinine clearance alike.

### Children

Schwartz's equation gives a creatinine clearance per 1.73 m² of body surface. The paper does not say whether it converted the children's values to mL/min. Here they are converted (× the child's body surface area / 1.73), so that a smaller child clears less, as the paper's abstract reports. Because clearance has no weight term of its own and stops rising at 97 mL/min, a child's half-life here is shorter than an adult's (about 1.7 h at 1 to 5 years against 2.9 h). The paper says exposures and half-lives in children with normal kidneys were similar to adults'; its tables of children's values are in its supplement, which has not been read.

### Dose

The studies gave 300 or 600 mg twice daily as an intravenous infusion, adjusted to renal function, and children doses by weight. The paper found that twice-daily dosing keeps the trough above the in vitro IC90 of the circulating viruses in 95-98% of infected patients, and once-daily dosing does not. Enter a course as `600 mg bid` at time 0 and `0 mg bid` at the end of the course; without the 0 the schedule continues to the end of the plot. Each `mg bid` dose is a bolus; to enter a 30-minute infusion, use `mg/hr` rows instead.

### What is not plotted

There is no concentration-response relation: no exposure measure predicted clinical or virological response in the paper, so no band is drawn. Renal replacement therapy and ECMO were tested and not kept. The concentrations are of zanamivir in serum.
