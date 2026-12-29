# Perioperative antibiotics: what was built, what was learned, what is open

A handoff from the "Dexter Paper" session to the Therapeutic Drug Monitoring
session, written 2026-12-26. The two sessions cannot message each other, so this
file is the transfer.

Everything below is either in the repository at the paths given, or is a
methodological lesson that cost real time to learn. Numbers quoted here were
computed or read in that session; where something is an assumption or a
judgement, it says so.

---

## 0. Read this first

The single most important finding for antibiotic dosing is not a number. It is
this:

> **A probability of target attainment is a statement about one simulated
> sample, and it is easy to mistake it for a statement about the population.**

Round 9 of the Dexter paper audit proved this concretely. The paper's central
quantitative claims were computed from one Monte Carlo draw of 20,000 patients
under a fixed seed. Redrawing from the *same model* and refitting moved the
headline ratio across its threshold: three of five redraws failed a margin that
the stored draw cleared. Nothing was wrong with the arithmetic. The draw was the
estimand without anyone noticing.

For a TDM tool this matters directly. If a redose interval is recommended
because PTA is 95%, and PTA was computed from 400 samples, the Monte-Carlo error
on that 95% is about ±1.1 percentage points, and the *crossing time* is far
noisier than the probability because the curve is nearly flat there. See §3.

---

## 1. What exists in stanpumpR now

| What | Where | Status |
|---|---|---|
| MIC line and MBC band for 23 antibiotics | `R/antibioticThresholds.R`, `R/antibioticMbc.R` | In production |
| Per-drug, per-parameter between-patient variability | `inst/extdata/pkVariability.csv` | **Cefazolin only** |
| Probability of target attainment | `R/pkVariability.R`, `R/targetAttainment.R` | Exported; panel behind a Graph Option |
| The target-attainment panel and redose prompt | `R/app_server.R`, `simulationPlot()` | In production, off by default |
| Help page | `inst/app-help/models/antibiotics.md` | 193 lines |
| Tests | `test-pk-variability.R`, `test-target-attainment.R`, `test-target-attainment-server.R` | Passing |

The 23 antibiotics with a MIC line: cefazolin, cefalexin, ceftriaxone,
clindamycin, gentamicin, metronidazole, tobramycin, amikacin, linezolid,
meropenem, piperacillin, vancomycin, colistin, cefepime, ceftolozane,
teicoplanin, ceftazidime, imipenem, cefuroxime, levofloxacin, moxifloxacin,
amoxicillin, doxycycline.

Both markers are **free** drug: the threshold is free drug at the MIC of the
drug's main organism, and the shaded band is free drug at the expected MBC of
the common pathogens. A free concentration reaches the plotted curve through
`antibioticPlottedConcentration()` — unbound, or divided by fu, or for
ceftriaxone and clindamycin a one-site saturable binding fit.

---

## 2. The variability registry, and why only one drug is in it

`inst/extdata/pkVariability.csv` holds one row per drug and parameter. Cefazolin
has five rows, from Komatsu 2024 Table 3 (PMID 38771029), read on the PDF in the
version corrected on 30 May 2024:

| Parameter | %CV | Caution |
|---|---|---|
| CL | 25.6 | RSE 22.6%, bootstrap 25.3 (19.9–31.3) |
| Vc | 44.2 | RSE 24.9%, bootstrap 44 (31.9–54.7) |
| Q | 45.2 | RSE 27.7%, bootstrap 44.3 (24.6–57.3) |
| Vp | 20.9 | **RSE 51.3%**, bootstrap 21.1 (7.9–32.9) — least precise of the four |
| Residual (proportional, unbound) | 20.9 | Recorded, deliberately NOT used — see §3 |

Three rules govern this file, and they are the reason it has one drug in it
rather than twenty:

**The scale is read, never assumed.** Each row records whether the source
printed a %CV, an omega SD or an omega variance (`PK_VARIABILITY_SCALES`). This
is not pedantry. Komatsu's own Results text writes "the coefficients of variation
of the interindividual variability (omega2)", and read as a variance its 25.6
would be a CV of 506%. A paper can print omega, omega-squared and %CV under
headings that do not distinguish them.

**Only a row read in a primary source is used.** `verification` gates it exactly
as `therapeuticRanges.csv` gates a band. `pkVariabilityOmega()` returns nothing
for a drug whose rows are pending.

**The correction was *to the table*.** Komatsu's 30 May 2024 correction changed
Table 3's column headings. That is precisely how a variability value gets
attached to the wrong parameter, and it is why the version matters.

Between-patient variability has been extracted from the digest cards for 19 of
the 25 perioperative antibiotics. **Those drugs are deliberately absent from the
CSV rather than present and unused**, because reading a card is not reading the
paper. That is the work waiting: open each paper, read the table, record the
scale.

---

## 3. Target attainment: what it computes, and its three stated caveats

`targetAttainment()` gives the share of patients like this one at or above a
target, at each time. `targetAttainmentShortfall()` gives the first time that
share falls below 95% after first reaching it — which is where a redose belongs.

It adds no arithmetic to the engine. Each sample is an ordinary simulation with
parameters scaled through `individualizeModel()`, the path the Simulation API's
`pkMultipliers` already uses. A drug whose structure `pkParameterProblem()`
refuses — saturable elimination, a transit chain, a metabolite, parallel systems
— cannot be computed, and `targetAttainmentProblem()` says so.

**The target is the drug's own threshold** (`endCe`), the one the
time-until-threshold line uses, so an isolate's MIC entered in the Drug
Thresholds dialog moves the probability. There is no second target to set.

Three caveats, all stated on the help page:

1. **The residual error is deliberately left out.** A residual is the error of a
   *measurement* about the prediction. It does not widen the distribution of the
   patient's true concentration and cannot change whether that concentration is
   above the MIC. It is needed to *fit* a level, not to predict one.
2. **Between-occasion variability belongs in the calculation and is left out**,
   because almost no source publishes it. Of the perioperative antibiotics, only
   ciprofloxacin does (Guo 2022, 13.6% on clearance). **So every probability is
   a little optimistic**, and a caller that reports one must say so. Measured
   2026-12-24: a 20% between-occasion CV on clearance lowers the reference
   cefazolin pre-redose trough from 87% to 82%.
3. **Each parameter is sampled on its own.** The CSV records a marginal CV per
   parameter and no covariance, so clearance and central volume are drawn
   independently though real patients' co-vary. Part of the reported spread is
   that independence assumption. Measured the same day: a clearance–volume
   correlation of ±0.7 moves that trough from 87% to 93% or 82%. **A covariance
   column waits on a source that prints the off-diagonal omega, never a guessed
   one.**

### Cost, and the rule that follows from it

One sample is a PK rebuild plus a simulation: 0.007 to 0.018 s since 2026-12-28,
so `TARGET_ATTAINMENT_SAMPLES` (400) is 3 to 7 s from a script, the HTTP
endpoint or the app's own path (a fifth more from a script and twice that on the
app's path until that day, for one `tidyr::gather()` on every simulation's path;
and a fifth to a quarter less from a script or the endpoint since 2026-12-29, the
population model no longer being built beside each sampled patient's own:
`R/targetAttainment.R`, *WHAT IT COSTS*). Until 2026-12-27 it was 0.067 s and 27 s for cefazolin, five sixths of it
`antibioticMbcTable()` rebuilding a constant table inside the model; the table is
now built once per process (`R/antibioticMbc.R`), which makes every simulation of
the twelve antibiotics whose models read their band from it cheaper (cefazolin,
gentamicin, tobramycin and amikacin among the registry's drugs; cefepime's model
does not read it and did not move).

**Each drug drawn pays its own, and the app's own path costs no more than a
script's.** Through `drugPK()` and `processdoseTable()` under the reactive stack,
400 samples are 3.2 s for cefazolin, 2.6 s for cefepime and 3.4 s for gentamicin
in a cloud container, 9.2 s with all three drawn, and a redraw that recomputes
all three took 18 to 19 s on a pull request's shinyapps.io preview (2026-12-28).
Until that day the same path cost about twice as much (5.9, 5.3 and 6.1 s in the
same container, and about 30 s on a preview), because the one `tidyr::gather()`
in `finishDrugSeries()` cost more the deeper its caller stood; `stackSeries()`
stands there now. A profile of that path is in `R/targetAttainment.R` (*WHAT IT
COSTS*): the model build and the simulation in about equal parts. The largest
single piece then left was `antibioticMicTable()`, a constant table rebuilt on
every call, about a tenth of a sample; it is built once per process too since
later that day, which took cefazolin's 400 samples from 2.83 s to 2.55 s on the
app's path and from 4.44 s to 3.77 s from a script, measured by turns in one
process (cefepime, whose model does not read the table, did not move).

> **No reactive output may call it on every redraw.** A caller that puts it on
> the plot must cache it on a key, as `processdoseTable()` caches a simulation.
> `targetAttainmentRuns()` does this in `targetAttainmentCache`. Without that
> cache a change of line type would pay those seconds again, for every drug drawn.

The seed is fixed (`TARGET_ATTAINMENT_SEED`) so two identical redraws cannot
give two different probabilities. **The crossing time is much noisier than the
probability** — 183, 215, 191 and 195 min at n = 50, 100, 200 and 400 — so it is
reported rounded down to 5 minutes, never to the minute.

### It reproduces its source's own conclusion

Komatsu's Monte Carlo found that "in the case of the 4 h dosing regimen, the MIC
of 1.0 was below 90% in patients with good renal function (CLcr >100 mL/min)"
and recommended 3 h for CLcr ≥ 50. Run through stanpumpR at a Cockcroft-Gault
clearance of 108 mL/min: **0.965 at 3 h and 0.810 at 4 h.** Beyond the paper's
range (160 mL/min) even 3 h fails, which is the point of computing it per
patient rather than reading an interval off a guideline.

---

## 4. What was attempted beyond PTA, and what it cost

The Dexter paper went one layer further: a joint model of PK × MIC
distribution × an exposure-to-risk link, calibrated on two observed infection
rates, to answer "does redosing beat enlarging the dose, and by how much". It is
not in stanpumpR and should not be, but the attempt is informative.

**What worked.** The exposure layer — integrating the PK over the MIC
distribution to get a wild-type unprotected share — is sound and is essentially
what PTA already does, with the organism distribution carried explicitly rather
than at a single breakpoint.

**What did not.** Everything downstream of the link. The link was calibrated on
two numbers (14/182 redosed, 32/200 not, Zanetti 2001, PMID 11791504, >400 min
stratum). **Two rates cannot identify a two-parameter link**, so a second
constraint has to be imposed, and every quantitative conclusion then depends on
which constraint. Specifically:

- A **non-negative baseline at zero exposure is incompatible** with the two
  observed rates under the additive form — the arms differ by more than any
  non-negative-background exposure channel can carry.
- The additive equation has **two roots**, both reproducing both observed rates
  exactly, whose ratios differ by a factor of two (66.4 against 34.7). The code
  silently took the first sign change.
- The **order of averaging matters**: averaging exposure over organisms within a
  patient and then risk across patients is a different quantity from averaging
  risk over both, for a concave link. The two give Λ of 0.832 with a *positive*
  0.96% baseline against 0.871 with a *negative* 1.99% one.

**The lesson for TDM:** a concentration target is identifiable from
concentration data. A *risk* target is not identifiable from two aggregate
outcome rates. Keep the tool on the first.

---

## 5. Bypass pharmacokinetics, since cardiac surgery is where redosing matters

Four sources, all read, all verified against PubMed 2026-12-26:

| Source | PMID | Population | What it gives |
|---|---|---|---|
| Asada 2021 | 33211137 | 27 adults, cardiac, bypass | CL reduced, V increased during bypass |
| Asada 2018 | 30410768 | 27 adults, cardiothoracic | **Unbound fraction 21% → 45%** as albumin falls 36 → 27 g/L |
| Lanckohr 2016 | 27209020 | 24 adults, elective cardiac | Vd 14.4 → 22.1 L (**total drug**, factor 1.53) |
| O'Hanlon 2026 | 43164161 | **50 children, 3 days–13 years** | CL × 0.588, Q × 0.640, V2 × 1.18, device as its own compartment |
| Alli 2023 | 37729151 | 16 adults, valve replacement | 2 g q4h insufficient at SCr ≤ 50 µmol/L; **no bypass covariate fitted** |
| O'Hanlon 2024 | 38813588 | Ex vivo, 12 device runs | Adsorption < 10% of a typical dose — so no adsorption term is needed |

**Two traps here, both of which bit.**

*The total/unbound basis.* Lanckohr's 1.53 is a **total-drug** volume factor.
Applying it to an unbound volume is a basis error, and the paper carries a row
explicitly labelled as such to show what it does. Asada 2018 is what makes the
conversion possible: unbound fraction more than doubles during bypass, so a
factor measured on total drug says something quite different about unbound drug.

*The paediatric structure.* O'Hanlon's factors are the strongest bypass effect
available and come from children 3 days to 13 years. Using them for adults is
defensible as a bound, not as an estimate, and must be labelled wherever the
factor appears.

---

## 6. Traps found the hard way

These cost hours each. They are not about antibiotics; they are about this kind
of work.

**A check that passes silently when it could not run is worse than no check.** A
shell pipeline ending in `grep` or `cut` returns *that* command's status, not
`Rscript`'s. Three background reruns reported "exit 0" without writing anything.
Redirect to a file and check `$?` directly.

**Verify the transformation before reading the result.** A dose column already
in grams, divided by 1000, printed 1.1 as 0.001 — which made a 26-point dose
grid look like nine integers and nearly confirmed a false claim about the grid
being too coarse.

**Call the integrator the way its own caller calls it.** `unprotectedExact()`
weights by `tab$p` and never renormalises. Handed a wild-type MIC table whose
weights sum to 0.889 instead of 1, it silently scales the answer by that factor
and returns a plausible-looking number on the wrong basis — 0.887 where the
right answer is 0.789.

**Grep for one form and you will conclude from its absence.** Searching
`micTabWT *<-` matched the table assignment and missed the following
`micTabWT$p <- ...` line, producing a confident and entirely false claim that
six files failed to renormalise. All eleven do.

**Two copies of the same data will diverge.** The certificate's witnesses lived
in two files; a mutation in one left every printed ratio unchanged (an intercept
cancels from a ratio of differences) and produced a risk above 1 that nothing
looked at. One shared file, validated by one checker, run by the gate.

**Test the fix against the thing it was written for.** Three fixes in this
session looked right and did nothing: gating a checker that read its own copy of
the data, an assertion whose name partially matched another (`attr()` matches
partially, like `$` — pass `exact = TRUE`), and a catalogue entry that banned the
number rather than the claim and fired on a legitimate use within a minute.

---

## 7. What is open

**For the registry.** Nineteen perioperative antibiotics have variability in
their digest cards and no row in `pkVariability.csv`. Each needs its paper
opened, its table read, and its scale recorded. That is the highest-value
incremental work for antibiotic dosing accuracy.

**For the calculation.** A covariance column, if and only if a source prints the
off-diagonal omega. Between-occasion variability, same condition. Neither should
be guessed.

**For TDM specifically.** `targetAttainmentDrugs()` currently refuses a drug
whose parameters have been individualized from measured levels, because the
posterior is narrower than omega and sampling omega about the individual
overstates the spread. **A credible band for an individualized drug is step 5 of
`docs/bayesian-tdm-review.md` and is not built.** That is the natural meeting
point between this work and TDM: once a patient has levels, the right object is
a posterior predictive interval, not a population PTA.

**A note on the Bayesian priors.** The update uses one generic prior for every
drug — 35% on clearance, 35% on volume, 23% residual — which are the library's
medians, not each drug's own. Current tools use the model's own. Cefazolin now
has its own values in the registry; wiring them into the update is a decision
nobody has taken, and `docs/bayesian-tdm-review.md` records it.

---

## Sources

Every PMID and DOI below was verified against PubMed on 2026-12-26.

1. Zanetti G, Giardina R, Platt R. *Emerg Infect Dis* 2001;7(5):828–31. PMID 11791504. doi:10.3201/eid0705.017509
2. Komatsu T, Kawai Y, Takayama Y, et al. *Antimicrob Agents Chemother* 2024;68(7):e0026724. PMID 38771029. doi:10.1128/aac.00267-24
3. Asada M, Nagata M, Mizuno T, et al. *Eur J Clin Pharmacol* 2021;77(5):735–45. PMID 33211137. doi:10.1007/s00228-020-03045-1
4. Asada M, Nagata M, Mizuno T, et al. *Pharmacol Res Perspect* 2018;6(6):e00440. PMID 30410768. doi:10.1002/prp2.440
5. Lanckohr C, Horn D, Voeller S, et al. *J Thorac Cardiovasc Surg* 2016;152(2):603–10. PMID 27209020. doi:10.1016/j.jtcvs.2016.04.024
6. O'Hanlon CJ, Holford N, Blackburn L, et al. *Br J Clin Pharmacol* 2026 Dec 10. PMID 43164161. doi:10.1002/bcp.70977
7. O'Hanlon CJ, Holford N, Anderson BJ, et al. *CPT Pharmacometrics Syst Pharmacol* 2024;13(8):1409–21. PMID 38813588. doi:10.1002/psp4.13180
8. Alli A, Paruk F, Roger C, et al. *PLoS One* 2023;18(9):e0291425. PMID 37729151. doi:10.1371/journal.pone.0291425
9. Hanai Y, Hirai J, Kobayashi M, et al. *Ann Gastroenterol Surg* 2025;9(2):369–78. PMID 40046532. doi:10.1002/ags3.12866 — **includes Zanetti; not independent**
10. Bardia A, Lin HM, Zhao X, et al. *JAMA Netw Open* 2026;9(2):e2559349. PMID 41706452. doi:10.1001/jamanetworkopen.2025.59349 — **noncardiac**
11. EUCAST *S. aureus* / cefazolin MIC distribution and ECOFF (2 mg/L).

Citations retrieved from PubMed.
