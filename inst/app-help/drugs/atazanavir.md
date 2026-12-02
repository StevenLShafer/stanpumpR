### The model

Hong and colleagues (2011, *Antimicrob Agents Chemother* 55:5746-5752) pooled 227 patients with HIV: 51 adults from three company studies and 176 infants, children and adolescents, 4 months to 21 years old, from the PACTG 1020 study. About half took atazanavir with ritonavir. The model has one compartment, first-order absorption after a lag of 55 minutes, and these terms:

- CL/F = 34.6 L/h × (weight/70)^0.60, 11.5% lower in women, 40.9% lower with ritonavir
- V/F = 266 L × (weight/70)^0.706
- ka = 2.04 /h × (age/18)^-0.822, faster in young children
- ritonavir raises the bioavailability 2.32-fold

### Choices stanpumpR made

- **Boosted only.** The drug here is atazanavir taken with ritonavir 100 mg, the regimen the label requires in pregnancy, with tenofovir or efavirenz, and after treatment failure. A dose is mg of atazanavir. Ritonavir's own concentration is not drawn. A 70 kg man has an apparent clearance of 8.8 L/h and a half-life of 9 hours. Atazanavir taken alone, and atazanavir boosted with cobicistat (Evotaz), are not modelled.
- **Region.** Clearance was 14.5% higher in patients studied in Africa. stanpumpR uses the value for North America and Europe.
- **The capsule only.** The oral powder delivered 35.5% less drug in Hong's children and is not offered.
- **Body size.** Weight enters clearance and volume through the source's own terms. With **Adjust weight to fat-free mass** ticked they are evaluated at the pharmacokinetic weight, otherwise at total weight.

### How it compares with the label

The Reyataz label gives an area under the curve of 46.1 mg·h/L over a day at steady state on 300 mg with ritonavir 100 mg in adults with HIV (57.0 in healthy volunteers). This model gives 34.0 for a 70 kg man, about a quarter lower. Most of Hong's patients took the drug as outpatients, and the model carried a separate predose term to keep missed doses from biasing it.

There is no band: the label states no therapeutic range. Atazanavir is taken with food, which the curve assumes. Acid-suppressing drugs and CYP3A inducers lower it, and those interactions are not modelled.
