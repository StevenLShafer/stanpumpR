# The CYP3A5 effect on tacrolimus clearance: 27 studies, 4,338 patients, from the cards

Written 2026-12-22 to answer the standing decision recorded in the header of
`R/drugs_tacrolimus.R`:

> `TACROLIMUS_CYP3A5_EXPRESSER_FACTOR <- 2.00   # not applied: no CYP3A5 field`
> `[decision, Shafer] Whether to add a CYP3A5 field to the Patient Profile.`

The library takes that 2.00 from Woillard 2011 (PMID 21284698), the source of its whole tacrolimus
model. Until now the decision had one number attached. It now has twenty-seven, and the answer is
not 2.00.

## The recommendation

| | n-weighted geometric mean | patients |
|---|---|---|
| expresser (`*1/*1` and `*1/*3` pooled) vs `*3/*3` | **1.64** | 4,338 |
| `*1/*3` vs `*3/*3`, where estimated separately | **1.67** | 444 |
| `*1/*1` vs `*3/*3`, where estimated separately | **2.04** | 134 |

1. **If a CYP3A5 field is added, make it three-level** - `*1/*1`, `*1/*3`, `*3/*3` - not a binary
   expresser flag. Four studies estimate the two contrasts separately, and **all four put `*1/*1`
   above `*1/*3`**: Passey 2011 by 18%, Francke 2025 by 18%, Wang 2024 by 42%, Zhou 2025 by 45%.
   A binary field discards a real and consistent effect.
2. **Use 2.04 for `*1/*1` and 1.67 for `*1/*3`**, relative to `*3/*3`.
3. **If a binary field is preferred, use 1.64, not 2.00.**

**What the 2.00 and the 1.64 are.** They are two estimates of the *same* quantity - the pooled
expresser contrast - and they disagree. Woillard labels its 2.00 as the factor for `*1` carriers
against `*3/*3`, which is exactly the contrast 1.64 pools, so this is a disagreement between
estimates, **not a factor applied to the wrong group**. That 2.04, the pooled `*1/*1` contrast, falls
close to Woillard's 2.00 is a numerical coincidence and is not evidence about what Woillard
estimated; with 6 expressers drawn from a European cohort that group would in any case have been
mostly `*1/*3`. The case for preferring 1.64 rests on weight of evidence - 4,338 patients against 73,
and an SE of 0.73 on the 2.00 - and not on any misassignment.

**Does genotype composition explain the spread?** Partly, and less than it first appeared. Across the
13 studies whose cards give both `*1/*1` and `*1/*3` counts, the `*1/*1` share of the expresser group
does correlate with the estimated pooled ratio in the expected direction, but weakly: r = 0.45, which
is not significant with 13 studies (t = 1.66 on 11 df) and accounts for about 20% of the variance in
the log ratio. An earlier draft of this document called it "most of the spread in the literature".
That was asserted rather than measured, and it is wrong.

**And the library's own source is the weakest estimate in the set.** Woillard had **6 expressers
among 73 patients**, and its card records `SE 0.73 on 2.00` - a 36% relative standard error, wider
than any other estimate here. It is a good model whose genotype term rests on six people.

## How much to trust it

- 22 of the 27 estimates lie below 2.00, and **87% of the 4,338 patients are in studies estimating
  below 2.00**.
- Removing Woillard from the pool changes the weighted mean from 1.637 to 1.631, so the result does
  not depend on the library's own source.
- Between-study heterogeneity is real: SD 0.182 on the log scale, a 95% spread of 1.12 to 2.28,
  range 1.17 to 2.49. Part of that is population. Liver transplant is lowest (Cai 2022, 1.17), lung
  (Miano 2024, 1.78) and haematopoietic cell transplant (Dunlap 2025, 2.14) highest. **A single
  factor across every indication is an approximation**, and the library would be making it.
- **This is a weighted pooling of published point estimates, not a re-estimation.**
  `docs/adding-a-drug.md`'s *Combining several sources* asks for each study to be simulated and one
  model refitted, weighted by the strength of the data. That is the right procedure if these numbers
  are to become library parameters rather than inform a decision. For a single multiplicative factor
  on clearance the gap between the two is small, but it is not nothing, and the figures above should
  be read as a survey.

## Method, and the trap in it

The evidence came from the cards, not the papers: of the carded tacrolimus papers in the
immunosuppressant corpus, 66 mention CYP3A5 and **39 carry a structured entry**. No PDF was opened.
That is the general lesson and it outlasts this question - **the cards are an extractable database.**

**But the `value` field must not be read on its own.** Three codings are in common use and they are
different quantities:

- *pooled expresser*: one indicator, `*1/*1` with `*1/*3` against `*3/*3` - Woillard's form and the
  library's;
- *three-level*: either separate factors per genotype (Passey, Francke, Zhou) or a covariate coded
  0/1/2 so the coefficient is a per-allele step (Wang 2024, Huang 2022);
- *donor and recipient*: separate or combined graft-and-host indicators, a different covariate again.

Wang 2024 is the worked case. Its card's `value` is `-0.348`, which scraped naively gives 1.42. The
equation beside it reads `CL/F = 70.6 x e^(CYP3A5 x -0.348)` with `CYP3A5` coded 0, 1, 2 across
`*1/*1`, `*1/*3`, `*3/*3`, so the factors are 1.000, 0.706 and 0.499: the `*1/*1` ratio is 2.01 and
the pooled ratio, weighted by that study's own 10 and 35 patients, is 1.55. The scraped 1.42 was the
`*1/*3` contrast. A first pass of this survey scraped the value fields and reported a median of 1.50;
it was wrong in kind, and Zhao 2021 would have entered it at 2.5 when that number is a CYP3A5 Vmax
in a PBPK model with no genotype term at all.

Where a study reported genotypes separately, its pooled equivalent above was computed from **its own
genotype counts**, not assumed.

## What was included and excluded

**Included (27).** Passey 2011 1.81, Woillard 2011 2.00, Jalil 2014 1.53, Bergmann 2014 1.60,
Storset 2014 1.30, Prytula 2016 1.45, Andrews 2018 1.90, Hao 2018 1.60, Kim 2018 1.48, Kim 2019
1.49, Andrews 2020 1.40, Chen X 2020 (nephrotic) 1.50, Chen X 2020 (lupus) 2.49, Chen X 2020 (third)
1.61, Chen L 2021 1.29, Liu 2022 1.38, Huang 2022 1.28, Cai 2022 1.17, Chen D 2023 2.05, Wang YP
2024 1.55, Miano 2024 1.78, Fernandez-Alarcon 2024 1.50, Dunlap 2025 2.14, Xiang 2025 1.46, Zhou S
2025 2.03, Francke 2025 1.68, Zhou Y 2026 1.30.

**Excluded (12), with the reason.** Komenkul 2026, Ji 2018, Moes 2016 and Itohara 2019 code donor
and recipient (or liver and intestine graft) genotype in combination, which is a different covariate.
Mohammed Ali 2023's CYP3A5-only model was superseded in the paper by a CYP3A4/CYP3A5 cluster, and
Mohammed Ali 2025 fits CYP3A5 on bioavailability, having tested and rejected it on clearance.
Agergaard 2025 does not print the covariate form. Woillard 2017's coding was inferred by its card
from an abstract and its direction looks reversed. Franken 2022 fixes the factor at Andrews 2019's
value, so it is not independent evidence. Zhao 2021 is a PBPK model with CYP3A5 as a fixed enzyme and
no genotype term. So 2025 cites all its CYP3A5 content from other work. Pei 2023 reports post-hoc
individual Bayesian clearances by genotype (12.2 against 27.3 L/h) rather than a model covariate.

## The Chen papers, as a check on the method

Three models from one group, one hospital, one method, three indications, gave 1.50, 1.61 and 2.49 -
a spread that looked alarming when the cards were written. Against the pooled distribution it is
ordinary: 1.50 and 1.61 sit near the centre, and the 2.49 is the paediatric lupus study whose
reference group was **three children**. Within-group spread of that size is what small reference
groups produce, and it is an argument for pooling rather than for picking a source.
