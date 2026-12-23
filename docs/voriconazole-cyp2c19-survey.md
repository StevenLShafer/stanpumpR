# The CYP2C19 effect on voriconazole: what the library assumes, and what 16 studies say

Written 2026-12-22 from the digest cards, as a companion to `docs/tacrolimus-cyp3a5-survey.md`.
It answers two questions that the cards have been raising as `[decision]` entries for weeks, most
recently in `papers/digests/PMID_29315506.md` (Mangal 2018), `PMID_37695751.md` (Hu 2023),
`PMID_35046798.md` (Li 2021) and `PMID_39714727.md` (Wu 2025).

**No code is changed here.** This is evidence for a decision, not a model revision.

## What the library does today

`R/drugs_voriconazole.R:124-129` follows Friberg 2012, whose Table 3 footnote pools heterozygous
extensive (what CPIC now calls intermediate) with poor metabolisers:

```r
adult <- age >= 17
child <- age < 12
inhibition <- if (adult && cyp2c19 %in% c("poor", "intermediate")) 1 else
  inverseLogit(VORICONAZOLE_LOGIT_INH + if (child) VORICONAZOLE_LOGIT_INH_CHILD else 0)
```

`inhibition` is Vmax,inh, the share of the time-dependent Michaelis-Menten capacity lost by steady
state. So at steady state, at the reference adult:

| patient | Vmax,inh | share of Vmax,1 kept | saturable capacity |
|---|---|---|---|
| adult normal, rapid or ultrarapid | 0.818 | 18.2% | 20.7 mg/h |
| **adult intermediate** | **1.000** | **0%** | **none** |
| **adult poor** | **1.000** | **0%** | **none** |
| child under 12, **any genotype** | 0.751 | 24.9% | 28.4 mg/h |
| age 12 to 16, **any genotype** | 0.818 | 18.2% | 20.7 mg/h |

Two consequences follow from those five rows, and both are findings.

## Finding 1: an adult intermediate metaboliser is identical to a poor one

In the library they are the same patient in every respect. Sixteen carded papers in the
immunosuppressant corpus bear on whether they should be.

**Six estimate the intermediate and the poor effect separately**, so they measure directly where an
intermediate sits. The effect does not act on the same parameter in each - Vmax in two, apparent
clearance in three, the non-inhibitable clearance fraction in one - so their factors cannot be pooled
into one number. What *is* comparable is **f, the fraction of the poor-metaboliser effect that an
intermediate shows**: f = 0 means an intermediate behaves like a normal metaboliser, f = 1 means it
behaves like a poor one, and **the library sets f = 1**.

| study | n | acts on | intermediate | poor | f |
|---|---|---|---|---|---|
| Wang J 2021 (children) | 99 | Vmax | 0.887 | 0.684 | 0.36 |
| Ling J 2024 | 167 | CL | 0.794 | 0.635 | 0.56 |
| Lin XB 2018 | 106 | CL | 0.705 | 0.449 | 0.54 |
| Li S 2021 | 78 | Vmax | 0.733 | 0.543 | 0.58 |
| Hu L 2023 (children) | 91 | CL | 0.582 | 0.381 | 0.68 |
| Kim Y 2019 | 193 | RCLF | 0.600 | 0.644 | 1.12 |

**n-weighted mean f = 0.70** (unweighted 0.64, median 0.58, range 0.36 to 1.12; 734 patients).
Only Kim 2019 puts an intermediate at or past a poor metaboliser, and it is the one study of the six
whose covariate acts on the non-inhibitable fraction rather than on capacity or clearance.

**Four more tested an intermediate effect and did not retain it** - f at or near 0:

| study | n | what it found |
|---|---|---|
| Wang T 2014 | 151 | poor retained at -37% on CL; intermediate tested, not retained |
| Mangal 2018 | 68 | normal and intermediate "did not differ significantly and were pooled" |
| Khan-asa 2020 | 65 | CYP2C19 genotype *and* phenotype tested; **neither retained at all** |
| Wu Y 2025 | 57 | genotyped in all 57; not retained, no delta-OFV printed |

Taking those four at f = 0 alongside the six gives an n-weighted **f = 0.47 over 1,075 patients**.
That is a floor, not an estimate: "not retained at p < 0.05" is not the same as a measured zero, and a
study without the power to detect an intermediate effect reports exactly that. The honest reading is
that f lies between 0.47 and 0.70, and in neither case near 1.

**Four pool intermediate with poor by assumption rather than by test**: Friberg 2012 (the library's
own source, 5 poor metabolisers), Karlsson 2009 (82 children, the predecessor fit), Muto 2015
(21 children, Vmax,inh fixed to 100% for both) and Yusuff 2026 (31 patients, a single combined
reduced-function term). None of the four tested the two groups against each other, so none is
evidence that they are the same; they are four models that chose not to separate them.

**So the pooling the library inherits is supported by one study of the ten that tested it.**
Of the other nine, five put an intermediate between the two groups and four put it with the normal
metabolisers.

**The direction of the consequence is one-way.** An adult intermediate in the library has no
saturable clearance at all, which is less clearance than any of these studies gives one, so the
library predicts higher concentrations for an intermediate than the literature supports. Voriconazole
is dosed against a trough window, so a prediction that is too high argues for reducing a dose that
may not need reducing. This is a direction inferred across models of different structure, not a
measured bias; quantifying it would need the comparison done inside one model.

## Finding 2: under 17, the genotype does nothing at all

This one needs no pooling. `adult <- age >= 17`, so for every patient below that age the genotype
branch is unreachable and the Patient Profile's **CYP 2C19** field changes nothing - a child, and an
adolescent of 12 to 16, gets the same Vmax,inh whether they are a poor metaboliser or an ultrarapid
one. Yet the paediatric literature is where several of the clearest estimates are:

- **Wang J 2021**, 99 children, CYP2C19 phenotype on Vmax, intermediate 0.887 and poor 0.684.
- **Hu L 2023**, 91 Chinese children aged 2 to 14, on CL, intermediate 0.582 and poor 0.381 - the
  largest separation of the six.
- **Muto 2015**, 21 children aged 2 to under 15, which *did* apply a genotype effect in children
  (Vmax,inh 93.2% in normal and ultrarapid, fixed to 100% in heterozygous and poor).
- **Tilen 2022**, paediatric troughs, with per-allele effects on ln(trough) for `*2` (0.899, SE 0.198,
  p < 1e-5) and `*3` (1.629, SE 0.430, p = 0.00019).

Muto is the sharpest point: it is a paediatric application of the same Friberg structure the library
uses, by authors working in that structure, and it applies the genotype to children. The library's
adult-only gate is narrower than its own model family.

## Recommendations

1. **Give children and adolescents the genotype effect.** This is the better-supported of the two
   findings: four paediatric sources estimate an effect, and Muto 2015 is the same model structure
   applied to children with the genotype in it. **It is not, however, the simpler change, and the gate
   must not simply be deleted.** Dropping `adult &&` would send a paediatric intermediate and a
   paediatric poor metaboliser both to Vmax,inh = 1.000 - finding 1's contested adult pooling,
   propagated into children - and would also cost them the paediatric adjustment, since the
   `VORICONAZOLE_LOGIT_INH_CHILD` term sits in the branch they would no longer reach. A child
   normal metaboliser would be the only one unchanged. Doing this properly means adopting the
   paediatric factors of Wang 2021 or Hu 2023, which is a drug revision under
   `docs/adding-a-drug.md` and needs those PDFs read.
2. **Separate intermediate from poor in adults.** On the evidence an intermediate shows roughly half
   to seven tenths of the poor-metaboliser effect, not all of it. In Friberg's parameterisation that
   means an intermediate keeps part of Vmax at steady state rather than none - the natural form is a
   Vmax,inh between the normal 0.818 and the poor 1.000, which at f = 0.70 is about 0.945, leaving an
   intermediate 5.5% of Vmax,1.
3. **Treat both as parameterisation choices for Shafer, not as settled numbers.** The f values come
   from models with different structures, and `docs/adding-a-drug.md`'s *Combining several sources*
   asks for a re-estimation rather than a pooling where a number is to enter the library.

## What this does not establish

- **It is not a re-estimation.** Six point estimates from six structures have been put on one
  comparable scale; no study was simulated and no model refitted. The f values inform the decision and
  are not themselves library parameters.
- **f is a ratio of effects, not a factor.** It says where an intermediate sits between the two other
  phenotypes in a given model; it does not transfer that model's magnitude to another.
- **Kim 2019 genuinely disagrees**, and it is the largest of the six. Its covariate acts on the
  non-inhibitable clearance fraction, where a reduction means something different from a reduction in
  capacity, which may be the whole of the disagreement - but that is a hypothesis, not a finding, and
  it has not been tested here.
- **The rapid and ultrarapid end is untouched.** The library pools rapid and ultrarapid with normal.
  Mangal 2018 estimates Vmax about 29% higher in rapid and ultrarapid metabolisers, and Wang T 2014
  found an ultrarapid effect significant in screening (-6.38, p < 0.05) that did not survive into its
  final model. Two studies are not enough to move it, and no recommendation is made.
- **No paper here was read for this survey.** Every number is from a digest card written by the
  unattended batch, with the equation read in each card rather than the value field scraped - the
  trap recorded in the tacrolimus survey. Before any of this enters the library the parameters should
  be confirmed on the PDFs.

## The studies, and why each is or is not in the pooling

| study | n | in the pooling | why |
|---|---|---|---|
| Wang J 2021 | 99 | yes | separate Vmax effects |
| Ling J 2024 | 167 | yes | separate CL factors |
| Lin XB 2018 | 106 | yes | separate CL effects, poor as the reference |
| Li S 2021 | 78 | yes | separate Vmax effects |
| Hu L 2023 | 91 | yes | separate CL fractions |
| Kim Y 2019 | 193 | yes | separate RCLF effects |
| Wang T 2014 | 151 | as f = 0 | intermediate tested, not retained |
| Mangal 2018 | 68 | as f = 0 | normal and intermediate pooled after test |
| Khan-asa 2020 | 65 | as f = 0 | no CYP2C19 effect retained at all |
| Wu Y 2025 | 57 | as f = 0 | genotyped, not retained |
| Friberg 2012 | 5 poor | no | pools by assumption; the library's source |
| Karlsson 2009 | 82 | no | pools heterozygous with poor by assumption |
| Muto 2015 | 21 | no | pools by assumption, but applies it to children |
| Yusuff 2026 | 31 | no | one combined reduced-function term |
| Li ZW 2017 | 56 | no | effect is on volume, not clearance |
| Tilen 2022 | - | no | log-linear trough model, per allele, not a PK model |

Excluded as not bearing on the question: Suetsugu 2021 (no genotyping), Abdullah-Koolmees 2024 and
Yuan 2026 (PBPK, enzyme kinetics rather than a phenotype covariate), Wang Y 2024 and Zhao YC 2024
(no separable phenotype estimate in the card), de Zwart 2016 and Saganuwan 2021 (voriconazole appears
only as a perpetrator or a worked example).

## Method

As for tacrolimus: the structured entries in `papers/digests/` were listed, and then **each card's
equation was read** rather than its `value` field taken, because the codings differ - exponential
coefficients in four studies, multiplicative fractions in three, a poor-metaboliser reference in one,
and a logit of Vmax,inh in two. Reading `value` alone would have mixed `exp(-0.51)` with `0.582` with
`2.61`. The f values and the percentages in this document were computed from the factors as each card
prints them; the arithmetic is in the commit that added this file.
