# Devin's audit for Charles Minto, 9 December 2026: the IV, oral and drug-library sections

This page covers Areas 11 to 16 and Chapter 17 of the report: 449
`R/drugs_*.R` files, 48 of them rated "major". The gas engine and the opioid
receptor panel are triaged in `devin-minto-2026-12-09.md`.

Every claim was treated as a lead (AGENTS.md, *Adversarial review by another
LLM*): checked against the code, the digest cards and the labels in
`papers/labels/`, or reproduced, before anything changed. Tests are in
`tests/testthat/test-devin-minto-drugs.R` and `test-drugs-theophylline.R`.

Most of what the report rates "major" is not a transcription error. It found
none of those: "zero unit-conversion errors". What it rates major comes from
three design choices that are Shafer's, and from models whose source
population or sampling limits the curve. Both are listed below for him.

## Fixed

- **Co-timed doses of a drug with dose-dependent bioavailability.** The
  fraction was read row by row, so two co-timed 8 mg buprenorphine SL rows
  gave 31% more than one 16 mg row, and two 600 mg gabapentin rows 39% more
  than 1200 mg. It is now read at the sum of the doses given together by that
  route (`simCpCe()`).
- **TCI for a drug that gives ke0 with a tPeak of 0** (acetaminophen and
  others). The effect-site search ran 10 s, which gave a 134 g bolus for a
  10 mcg/mL target. `tciKinetics()` now solves the peak time from ke0. The
  error was latent: none of these drugs offers a target unit today.
- **Theophylline in neonates.** Table V of the label targets 7.5 mcg/mL for
  its neonatal rows ("To achieve a target concentration of 7.5 mcg/mL for
  neonatal apnea"; read in the aminophylline injection label in
  `papers/labels/`). The model divided them by 10, which made a neonate's
  clearance 25% low.
- **Bosentan's header and help page** gave the switch-off peak (1.4 h) and
  half-life (2.5 h). The default, with the switch on, is 1.8 h and 6.5 h at
  the reference man.
- **Help that had drifted from the code:**
  - `cautions.md` and `patient-profile.md` listed 5 of 8 albumin readers, 1
    of 2 AST readers (doxorubicin was missing), 4 of 7 gestational-age
    readers, and incomplete CYP 2D6 and CYP 2B6 lists. Each now names
    examples and defers to the table generated from the model signatures.
  - `in-development.md` said pregnancy adjusts 48 drugs (108 read it now),
    named 19 creatinine readers (101), quoted a README section that does not
    exist, and said only first-order absorption is supported.
- **Suggest Dosing's accuracy.** The documents said a steady target is held
  "within about 5%". Rechecked: once reached, a steady target can be overshot
  by up to 10% soon after the first bolus (fentanyl 2 ng/mL, sufentanil 0.3
  ng/mL, propofol 4 mcg/mL: 4 to 5% under, 9 to 10% over). Both documents now
  say so. Devin's larger figures (-24% to +11%) include the climb before the
  target is reached and the falling targets the documents already state.

## Already raised, and waiting on Shafer

- **Cocaine.** The card for Chow 1985 (`papers/digests/PMID_4028628.md`)
  already carries a `[decision]`. Table II does give Vc, Vp and CLI, so the
  one-compartment reduction and the refusal of the IV route can be revisited.
- **Warfarin's defaults** (VKORC1 AA, CYP4F2 CC give an INR of 3.4 on day 7
  on 5 mg). This is the documented choice of the most sensitive genotype.

## For Shafer: three design choices behind most of the "major" files

1. **The FFM switch evaluates a source's own size covariate at the
   pharmacokinetic weight.** This is the documented design: a model's own
   weight term is evaluated at `pkWeight` (`docs/weight-adjustment.md`,
   AGENTS.md). Devin reads it as double counting where the source fitted
   total weight, ABW, BSA or Cockcroft-Gault. Two examples: semaglutide's
   CL/F falls 21% at the source's reference patient, and amoxicillin's 24% at
   120 kg. The files it names are amoxicillin, caffeineNeonatal,
   dobutamineNeonatal, dofetilide, doxorubicinJoerger, liraglutideOvergaard,
   magnesiumSulfate, oxaliplatinBastian, remimazolam, semaglutide,
   semaglutideOral, tinzaparin and fentanyl's V1. Its sharpest instance is
   **sex counted twice**: a male-anchored `pkWeight` inside Cockcroft-Gault,
   which already carries the 0.85 for women, gives women 0.70 to 0.78 of a
   same-size man's creatinine clearance in about 50 drugs (41 with a
   female/male clearance ratio below 0.80). A neonate given a source's own
   actual-weight equation at `pkWeight` is the same question.
2. **Model selection by the number of patients** (`R/modelSelection.R`).
   - Step jumps where a child's model hands over to an adult's: ciprofol V1 ×
     0.09 at 13.5 y, sildenafil V1 × 0.08 at 16.5 y, cytarabine Vss × 0.09 at
     19 y, dexmedetomidine V1 × 0.19 (tPeak 2 to 14.9 min) at 1 y; 52 drugs
     in all.
   - Flips between adult models: doxorubicin Vss × 3.4 at 29 and 81 y;
     cefuroxime CL × 2.4 at 80 y.
   - Special-population models chosen for everyone: cefuroxime's CABG/CPB
     model, aprepitant's paediatric model (4× low against the Cinvanti label),
     n = 9 landiolol, and fluconazole's ICU model (40% below the label).
   - levofloxacinTao has no weight cap, and ondansetron's age exponent is
     clamped at 45 y.

   Devin proposes ranking by population applicability before size, and
   smoothing or warning at the handovers.
3. **Plausibility against the label.** No test compares a default dose with
   the label's Cmax or AUC. Devin proposes adding them.

## For Shafer: models whose curves disagree with their labels or other sources

Each needs a source decision, a paper, or both.

- **Morphine IV is 1.33 times too high.** Lötsch 2002 dosed 5.64 mg of base
  (7.5 mg of sulfate, card `PMID_12189362.md`), while a US intravenous dose
  is labelled as the sulfate. The dose-basis rule calls for the conversion.
  There are two ways to make it: a unit that names the salt, as aminophylline
  and caffeine citrate do, or a factor on intravenous doses. Scaling the
  disposition instead would also lower the morphine formed from codeine.
- **Naloxone IN.** In the first minutes, 4 mg peaks 5 to 11 times above
  Laffont 2024's model and the NARCAN label (Cmax at 7 min against about 30).
  The header says the early minutes are understated, which is the opposite.
  Laffont 2024 (PMC11215134) could replace the absorption.
- **Ropivacaine regional block** peaks about 1.5 h late (143 min against 34
  to 54 min on the label). The model has a two-depot mechanism it could use.
- **Hydromorphone.** Drover's CL of 1.30 L/min is about 1.5 times below the
  label, Lohela and Coda (1.9 to 2.0 L/min), and its Vss is 1066 L against
  303 L.
- **Insulin lispro** (and Mix 50/50 and Mix 75/25): about 1.6 times the
  label's Cmax and AUC.
- **Trough-only or sparse sources with non-physical half-lives:**
  - fluoxetine and norfluoxetine (the help says so);
  - dapagliflozinKobuchi;
  - mirtazapine: 7.4 h against the label's 20 to 40 h;
  - oxymorphone: 1.25 h against 7 to 9 h;
  - digoxin: 104 h against the label's 1.5 to 2 days;
  - bosentan.
- **Others named:**
  - amphotericin B liposomal: 3 to 5 times below the label;
  - cyclosporine: a paediatric renal model, adult troughs 3 times low;
  - dexamethasone IM;
  - doxorubicinLiposomal, anchored at the reference man;
  - enoxaparin: pregnancy multipliers on a geriatric base;
  - hydrocodone, hydrocortisone oral, levothyroxine and mirabegron;
  - mepivacaine: one compartment;
  - labetalol: Kanto 1981's t1/2 alpha, 4.9 min in the abstract against
    5.90 min in Table 2 by Devin's reading. The model was built from the
    abstract and the archive has no card, so this needs the full paper.
- **Pharmacodynamics:**
  - ciprofol's BIS row in `pdEffect.csv`, beside the policy of 2026-11-26
    against EEG endpoints;
  - oliceridine's MEAC described as a 50% rise rather than a doubling;
  - the valproate-phenytoin interaction without Perucca 1980's metabolic
    inhibition;
  - cenobamate's interactions.
- **Usability:**
  - the remifentanil band (0.8 to 2 ng/mL, an analgesic band) drawn behind
    TIVA at 4 to 8 ng/mL;
  - no plausibility warning for 5000 mg of propofol;
  - lags avoided in oral models, so oral peaks come early (oxycodone 35
    against 65 min).
