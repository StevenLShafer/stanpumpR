# The CYP3A5 effect on tacrolimus clearance: what the archive's cards already hold

A survey, not a re-estimation. Written 2026-12-22 to inform the standing decision recorded in the
header of `R/drugs_tacrolimus.R`:

> `TACROLIMUS_CYP3A5_EXPRESSER_FACTOR <- 2.00   # not applied: no CYP3A5 field`
> `[decision, Shafer] Whether to add a CYP3A5 field to the Patient Profile.`

The library takes that 2.00 from Woillard 2011 (PMID 21284698), which is the source of its whole
tacrolimus model. Until now the decision had one number attached to it. It now has about thirty.

## Why this was cheap

The unattended digest batch has been carding the archive for weeks. Of the tacrolimus papers in the
immunosuppressant literature corpus that already have cards, **66 mention CYP3A5 and 39 carry a
structured entry for it** - a `genetics:` block with the estimate, its precision and, usually, the
coding. The expensive part, reading the papers, is already paid for. What was missing was the
synthesis, which no unattended card does.

That is the general lesson, and it is worth more than the number below: **the cards are an
extractable database, not just a filing system.** A question of the form "what does the literature
say about parameter X of drug Y" can now often be answered by reading cards rather than papers.

## The trap, which caught this survey's own first pass

**Do not read the `value` field. Read the equation.** The published codings are not the same
quantity, and three are in common use:

- *pooled expresser*: one indicator, `*1/*1` and `*1/*3` together against `*3/*3` - Woillard's form,
  and the library's;
- *three-level*: a covariate coded 0, 1, 2 across `*1/*1`, `*1/*3`, `*3/*3`, so the printed
  coefficient is a per-allele step and not a group contrast;
- *donor and recipient*: separate or combined indicators, which is a different covariate again.

Wang 2024 (PMID 38783953) shows what this costs. Its card's `value` is `-0.348`, which scraped
naively gives a ratio of 1.42. The equation beside it reads

```
CL/F = 70.6 x e^(CYP3A5 x -0.348),  CYP3A5 coded 0 = *1/*1, 1 = *1/*3, 2 = *3/*3
```

so the factors are 1.000, 0.706 and 0.499, the `*1/*1` : `*3/*3` ratio is **2.01**, and the pooled
expresser ratio, weighted by that study's own 10 `*1/*1` and 35 `*1/*3`, is **1.55**. The scraped
1.42 was the `*1/*3` contrast - a real quantity, but not the one the library would apply. The first
pass of this survey made exactly that error on an unknown number of the 29 entries it normalised.

## The preliminary distribution, and what it is worth

Normalising the 29 entries whose convention could be read into an expresser : non-expresser
apparent-clearance ratio gives:

| | |
|---|---|
| n | 29 published estimates |
| range | 1.17 to 2.50 |
| median | 1.50 |
| geometric mean | 1.60 |
| interquartile range | 1.38 to 1.78 |
| where the library's 2.00 sits | 79th percentile; 23 of 29 estimates are below it |

**This table should not be used as the answer.** It mixes the three codings above, so some entries
are `*1/*1` contrasts, some `*1/*3`, and some pooled; it weights a study of 11 children equally with
one of several hundred adults; and it is a plain average of published point estimates, which
`AGENTS.md` forbids as a way of combining sources ("Never just average parameters. Instead,
re-estimate the PK from simulations that reproduce the original trials, weighted by the strength of
the data").

## The signal that survives the caveat

One thing does come through the noise, because it holds whichever way the codings are sorted:

- the `*1/*1` contrasts cluster near **1.9 to 2.1** (Wang 2.01, Francke 1.93, Woillard's own 2.00);
- the **pooled** expresser contrasts, which is what the library would be applying, cluster nearer
  **1.5** (Wang's own pooled figure 1.55, Chen 1.50, Fernandez-Alarcon 1.50, Jalil 1.53).

So Woillard's 2.00 looks less like a central estimate of the pooled effect than like the upper end of
it. If a CYP3A5 field is added and the library keeps applying one factor to a pooled expresser group,
**2.00 is probably too large, and something near 1.5 to 1.6 is better supported** - though on this
survey alone that is a direction of travel, not a fitted value.

## What a proper answer needs

Perhaps a day's work, and all of it on cards rather than PDFs:

1. For each of the 39 structured entries, read the **equation** in the card and classify the coding.
2. Separate the `*1/*1`, `*1/*3` and pooled contrasts; discard the donor-genotype and
   bioavailability entries (Mohammed Ali 2025 puts its CYP3A5 effect on F, not CL).
3. Record each study's n and population from the card's Study section, which the structured entries
   do not carry.
4. Pool on the log scale weighted by n, or better, follow `docs/adding-a-drug.md`'s *Combining
   several sources* and re-estimate.
5. Put the result to Shafer with the three-way disagreement already recorded in the Chen cards
   (1.5, 1.61, 2.49 from one group in three indications) shown as the within-group spread it is.

Ten of the 39 entries were set aside in this pass and need reading rather than scraping: Komenkul
2026 (combined donor-recipient indicator), Andrews 2018 (the card flags its own equation as giving
1.0 where the text says 2.0), Mohammed Ali 2023 (three-level HM/IM/PM), Mohammed Ali 2025 (on
bioavailability), Agergaard 2025 (form not printed), Moes 2016 (donor/recipient combination),
Woillard 2017 (coding inferred by the card from an abstract, and its direction looks reversed), So
2025 and Pei 2023 (individual Bayesian estimates, not a factor), and Franken 2022 (fixed at
Andrews 2019's value, so not independent evidence).
