### The model

Noresketamine (S(+)-norketamine) is esketamine's main metabolite. It is **not dosed directly here**: it has no dose units and does not appear in the dose table's drug list or the startup menu. Its whole curve comes from the [esketamine](help:drugs/esketamine) you give, drawn on a row of its own.

The parameters are from the same analysis as esketamine's, Perez-Ruixo and colleagues (*Clin Pharmacokinet* 2021;60:501-516, [doi:10.1007/s40262-020-00953-4](https://doi.org/10.1007/s40262-020-00953-4)). Esketamine is metabolised in the liver, and 71% of what the liver metabolises becomes noresketamine (2.77 of 3.88 per hour). That includes the first pass of the swallowed part of a nasal dose, which is why noresketamine after a nasal dose exceeds esketamine. Noresketamine then distributes into two compartments:

- central volume 70 L, peripheral volume 115 L;
- clearance 38.0 L/h, intercompartmental clearance 26.1 L/h.

These are **apparent** values. No noresketamine was given, so the share of the liver's conversion that appears as measured noresketamine could not be separated from its volumes and clearance. The curve is what the source fitted, which is what these values give together.

With an Asian race chosen in the Patient Profile, its clearance is 19% lower. Body size is scaled as for esketamine.

### The check against the paper

The paper's own predicted noresketamine peaks (its Table 4: 59, 120 and 180 ng/mL after 28, 56 and 84 mg nasally, in a typical Caucasian adult) are reproduced within 0.4%. The same table's 24-hour areas are 29 to 36% lower than its parameters give, although the peaks agree. No reading of the four parameters reproduces both, so that inconsistency is in the paper.

### Typical concentrations

No band is drawn: no therapeutic range is established for it. After a nasal dose it peaks at about 100 minutes, and its terminal half-life on these values is about 6 hours (the paper's text gives 7.5 hours).
