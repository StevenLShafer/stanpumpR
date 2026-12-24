# The CYP3A5 effect on tacrolimus clearance: 29 studies, 4,388 patients, from the cards

Written 2026-12-22 to answer the standing decision recorded in the header of
`R/drugs_tacrolimus.R`:

> `TACROLIMUS_CYP3A5_EXPRESSER_FACTOR <- 2.00   # not applied: no CYP3A5 field`
> `[decision, Shafer] Whether to add a CYP3A5 field to the Patient Profile.`

The library takes that 2.00 from Woillard 2011 (PMID 21284698), the source of its whole tacrolimus
model. Until now the decision had one number attached. It now has twenty-nine, and the answer is
not 2.00.

**Updated 2026-12-23** with two studies carded that day, Press 2009 and Musuamba 2009 (see *What the
2026-12-23 cards changed*). They move the pooled figure by 0.13% and **change no recommendation**.

## The recommendation

| | n-weighted geometric mean | patients | on 2026-12-22 |
|---|---|---|---|
| expresser (`*1/*1` and `*1/*3` pooled) vs `*3/*3` | **1.64** | 4,388 | 1.64 over 4,338 |
| `*1/*3` vs `*3/*3`, where estimated separately | **1.66** | 475 | 1.67 over 444 |
| `*1/*1` vs `*3/*3`, where estimated separately | **2.04** | 134 | unchanged |

1. **If a CYP3A5 field is added, make it three-level** - `*1/*1`, `*1/*3`, `*3/*3` - not a binary
   expresser flag. Four studies estimate the two contrasts separately, and **all four put `*1/*1`
   above `*1/*3`**: Passey 2011 by 18%, Francke 2025 by 18%, Wang 2024 by 42%, Zhou 2025 by 45%.
   A binary field discards a real and consistent effect.
2. **Use 2.04 for `*1/*1` and 1.66 for `*1/*3`**, relative to `*3/*3`. (1.67 before Press 2009 was
   added on 2026-12-23; the two are the same recommendation.)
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

- 23 of the 29 estimates lie below 2.00, and **87% of the 4,388 patients are in studies estimating
  below 2.00** (86.7%, derived).
- Removing Woillard from the pool changed the weighted mean from 1.637 to 1.631 on the 27-study pool,
  so the result does not depend on the library's own source.
- Between-study heterogeneity is real: **SD 0.197** on the log scale across the 29 listed ratios, a
  95% spread of **1.10 to 2.38**, range **1.17 to 2.55**, all derived from the ratios listed below.
  Recomputing them on the original 27 gives 0.183 and 1.11 to 2.28, against the **0.182 and 1.12 to
  2.28 this survey printed on 2026-12-22**. Those are not the same numbers: they differ in the last
  digit, which is what computing from the two-decimal ratios listed here rather than from the
  unrounded estimates would produce. So the recomputation is **consistent with** the published
  figures and does not reproduce them, and the 0.197 above should be read as carrying the same
  last-digit uncertainty. Part of that is population.
  Liver transplant is lowest (Cai 2022, 1.17), lung (Miano 2024, 1.78) and haematopoietic cell
  transplant (Dunlap 2025, 2.14) highest, and the new Musuamba 2009 at 2.55 is now the maximum. **A single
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
2025 2.03, Francke 2025 1.68, Zhou Y 2026 1.30, Press 2009 1.49, Musuamba 2009 2.55.

**Excluded (12), with the reason.** Komenkul 2026, Ji 2018, Moes 2016 and Itohara 2019 code donor
and recipient (or liver and intestine graft) genotype in combination, which is a different covariate.
Mohammed Ali 2023's CYP3A5-only model was superseded in the paper by a CYP3A4/CYP3A5 cluster, and
Mohammed Ali 2025 fits CYP3A5 on bioavailability, having tested and rejected it on clearance.
Agergaard 2025 does not print the covariate form. Woillard 2017's coding was inferred by its card
from an abstract and its direction looks reversed. Franken 2022 fixes the factor at Andrews 2019's
value, so it is not independent evidence. Zhao 2021 is a PBPK model with CYP3A5 as a fixed enzyme and
no genotype term. So 2025 cites all its CYP3A5 content from other work. Pei 2023 reports post-hoc
individual Bayesian clearances by genotype (12.2 against 27.3 L/h) rather than a model covariate.

## What the 2026-12-23 cards changed

Two tacrolimus papers carded on 2026-12-23 carry a CYP3A5 estimate this survey did not hold, and a
third was found quoted second-hand. **None of them changes a recommendation**, and the arithmetic
showing why is the point.

| source | contrast | estimate | n | in the pool? |
|---|---|---|---|---|
| Press 2009, PMID 19258929 (`papers/digests/PMID_19258929.md`) | `*1/*3` vs `*3/*3` | **1.49** | 31 | yes |
| Musuamba 2009, PMID 19855314 (`papers/digests/PMID_19855314.md`) | `*1` carrier | **2.55** | 19 | yes, with a caveat |
| Cai 2020, quoted by Hu 2024, PMID 38357508 (`papers/digests/PMID_38357508.md`) | `*1` carrier | 1.3 | 52 | **no** |

The three cards named above are written in their own pull requests and reach `master` separately from
this update, so a reader who follows a path here before those merge will not find the file yet. The
paths are given as paths, in this repository's usual style, rather than as links that would be dead
until then.

**Cai is excluded because it is second-hand.** Hu 2024 fits nothing; it quotes Cai 2020's equation
(Eur J Pharm Sci 152:105448, PMID 32621968) without units and without precision. Cai is on the
immunosuppressant to-obtain list and is not in the archive. A number read in a paper that quotes
another paper is a lead, not evidence, and this survey's own method section says the `value` field
must not be read on its own.

**The pooled figure barely moves.** An n-weighted geometric mean needs only the running mean, the
running total and the new pairs, so this is exact rather than a re-derivation:

| | pooled expresser | patients |
|---|---|---|
| before | 1.637 | 4,338 |
| + Press alone | 1.636 | 4,369 |
| + Musuamba alone | 1.640 | 4,357 |
| **+ both** | **1.639** | **4,388** |

A move of +0.13%. Fifty patients against 4,338 cannot shift a weighted mean, and that is the useful
result: it is the same robustness the survey already showed by removing Woillard (1.637 to 1.631).
**To pull the pool to 1.70 would take about 404 patients at Musuamba's 2.55** (derived). The spread
at the extremes is not what the recommendation is sensitive to; weight is.

**The `*1/*3` contrast moves more, because its base is smaller.** Press's 1.49 is a `*1/*3`-versus-
`*3/*3` estimate, and adding it to the 1.67 pooled over 444 patients gives **1.658 over 475**, a fall
of 0.74%. **Recommendation 2 has been updated from 1.67 to 1.66** accordingly, and the table at the
top now carries both the current figure and the one this survey gave on 2026-12-22. It is the same
recommendation: a 0.01 move on a contrast pooled over 475 patients decides nothing.

**Musuamba's caveat, which matters more than its number.** Its effect is **additive**, not
multiplicative: Equation 12 gives `CL/F = 22 L/h` for `*3/*3` and `22 + 34 = 56 L/h` for a `*1`
carrier. The 2.55 is therefore a property of that study's own reference clearance, and the same
+34 L/h against Woillard's 21.2 L/h would read 2.60. Every other estimate pooled here is a ratio by
construction. Including it treats its ratio as if it were one, which is the ordinary thing to do and
is worth saying out loud, because the survey's own closing caveat applies with extra force to this
row: **this is a weighted pooling of published point estimates, not a re-estimation.**

**What is new in kind, rather than in number.** Press reports **interoccasion variability on
bioavailability** (omega^2 0.047, 22%), which `R/bayesian.R` has no term for; and Musuamba shows that
the therapeutic window depends on the assay, immunoassay reading about 26% high against LC-MS/MS
through metabolite cross-reactivity. Neither bears on the CYP3A5 decision, and both are recorded in
their cards.

## The Chen papers, as a check on the method

Three models from one group, one hospital, one method, three indications, gave 1.50, 1.61 and 2.49 -
a spread that looked alarming when the cards were written. Against the pooled distribution it is
ordinary: 1.50 and 1.61 sit near the centre, and the 2.49 is the paediatric lupus study whose
reference group was **three children**. Within-group spread of that size is what small reference
groups produce, and it is an argument for pooling rather than for picking a source.
