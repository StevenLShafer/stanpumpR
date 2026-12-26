# Mannitol: an osmotic agent.  What stanpumpR plots for it is not a drug
# concentration but the predicted serum osmolality,
#
#   osmolality(t) = baseline + MANNITOL_OSMOTIC_FRACTION * Cp(t)
#
# where Cp is the plasma mannitol concentration in mOsm/L and the baseline is
# the patient's own serum osmolality before mannitol (the `osmolality`
# covariate, mOsm/kg).  simCpCe() applies the transform; see `osmotic` below.
# The full write-up, including the check against independent data, is in
# docs/mannitol.md.
#
# MEASURED LEVELS
# ===============
# A measured level of mannitol is its OSMOLAR GAP, not the osmolality this
# model plots: R/osmolarGap.R, which says why and where its numbers come
# from (Steven L. Shafer, 2026-12-26: "Build gap monitoring").  The Bayesian
# update compares each gap with the plasma mannitol under the plotted curve
# and estimates the patient's own gap beside the clearance and the volume,
# and the plot draws the gaps on a panel of their own.
#
# Garcia-Morales 2004 (Crit Care Med 32:986-991; read in full 2026-12-25),
# whose patients those numbers come from, also checks two things here:
#
#   - MANNITOL_OSMOTIC_FRACTION, independently of Rudehill.  From its Table
#     7's means, in ten neuro-intensive-care patients on about 1 g/kg every 2
#     to 8 hours: from trough to 10 minutes after the dose the osmolality
#     rose 11 mOsm/kg (313 to 324) and the gap 20 (13 to 33), a ratio of
#     0.55; from trough to an hour after, 8 and 14, 0.57.  Rudehill's 0.555
#     is of a first dose in the operating room; these are of repeated doses
#     days into intensive care.  (The arithmetic is Claude's, not the
#     authors'.)
#   - The clearance, which it suggests is TOO LOW for such patients.  For
#     their mean dose, 0.99 g/kg, this model's steady-state trough in the
#     reference man is 5.3, 8.4 and 14.9 mmol/L at 8-, 6- and 4-hour
#     intervals (more in a smaller patient, and 8 of their 10 were women),
#     where the 19 lowest of their 57 measured concentrations average 4.2 and
#     the paper says the troughs had returned to baseline.  Matching 4.2
#     needs a clearance of 79, 105 or 155 mL/min against this model's 70; the
#     label gives 87 to 109 and Rudehill 87.  The paper reports neither
#     weights nor each patient's interval, so it gives a range and not a
#     value.  [decision] for Steven L. Shafer, put to him on 2026-12-26 and
#     not yet answered: whether to raise CL1 toward the label's.  The model
#     has not been changed.  data-raw/osmolarGap.R reproduces the numbers.
#
# PREGNANCY
# =========
# No study of mannitol pharmacokinetics in pregnancy was found.  Mannitol is
# filtered at the glomerulus and not reabsorbed, so that its clearance is
# used as a measure of the glomerular filtration rate (Deferm 2021), and the
# rise in filtration of late pregnancy is the expected change in its
# clearance.  With the Patient Profile's Pregnant field on and the serum
# creatinine left blank, the Cockcroft-Gault creatinine clearance in the
# renal factor on CL1 is multiplied by PREGNANCY_GFR_FACTOR, 1.5, the
# library's rise in filtration (pregnancyGfrFactor(), R/pregnancy.R), so CL1
# is multiplied by 1.5.  This is physiological, not measured for mannitol.
# With a creatinine entered, the estimate made from a pregnant woman's (low,
# typically 0.4-0.6 mg/dL at term) creatinine already carries the rise and
# nothing more is applied.  The volumes are unchanged: the larger
# extracellular volume of pregnancy would lower the rise in osmolality, but
# by an amount not quantified.  The baseline osmolality of late pregnancy is
# about 10 mOsm/kg lower than outside it, which the user sets through the
# Baseline serum osmolality field; it is not changed by the flag.  Claude
# Code, 2026-10-19.
#
# References (pregnancy)
# ----------------------
# Deferm N et al.  Glomerular filtration rate in asphyxiated neonates under
#   therapeutic whole-body hypothermia, quantified by mannitol clearance.
#   Clin Pharmacokinet 2021;60:897-906.
#   https://doi.org/10.1007/s40262-021-00991-6

# 1 mmol of mannitol is 1 mOsm: it does not dissociate.
MANNITOL_MW <- 182.17   # g/mol

# Net rise in measured serum osmolality per mOsm/L of plasma mannitol.  An
# ideal solute would give 1, but mannitol is confined to the extracellular
# fluid and draws water out of cells, which dilutes sodium and the other
# endogenous solutes, so the measured osmolality rises by less than the
# mannitol concentration.  (The osmolal gap still equals the mannitol
# concentration; it is the calculated osmolality that falls.)  Taken from the
# only adult study found that reports peak plasma mannitol and peak serum
# osmolality in the same patients: 1 g/kg over 30 min gave a mean peak mannitol
# of 5.91 mg/mL and raised serum osmolality from 292 to 310 mOsm/kg
# (Rudehill A et al., J Neurosurg Anesthesiol 1993;5(1):4-12).
MANNITOL_OSMOTIC_FRACTION <- (310 - 292) / (5.91 * 1000 / MANNITOL_MW)  # 0.555

# Kaneda 2010, Table I (printed p. 539), read on the PDF 2026-11-18: the two
# dose groups' means.
MANNITOL_COHORT <- list(groups = list(
  list(weight = 79, height = 167, age = 56, men = 3, women = 7),    # 0.5 g/kg
  list(weight = 93, height = 168, age = 56, men = 3, women = 9)     # 1.0 g/kg
))

mannitol <- function(weight, height, age, sex, adjustToFFM = TRUE,
                     osmolality = OSMOLALITY_DEFAULT, creatinine = NULL,
                     pregnant = FALSE)
{
  # Units **************
  # Time: Minutes
  # Volume: Liters
  # Amount: mOsm (dose in g x 1000 / MANNITOL_MW), so Cp is in mOsm/L

  # Kaneda K et al., J Clin Pharmacol 2010;50(5):536-543: three-compartment
  # population means from 22 adults given 0.5 or 1.0 g/kg over 15 minutes for
  # elective craniotomy.  Clearance was dose dependent in that study, 0.04 L/min
  # in the 0.5 g/kg group and 0.07 L/min in the 1.0 g/kg group.  stanpumpR
  # simulates linear kinetics and cannot switch clearance on dose, so it uses
  # 0.07: that value reproduces the eight-hour concentration of an independent
  # 1 g/kg study (Rudehill 1993; 0.68 vs 0.58 mg/mL observed, against 1.23 with
  # 0.04), and lies closer to the clearances and half-lives reported elsewhere
  # (Cloyd 1986, Rudehill 1993) and to GFR, which is how mannitol is cleared.
  # With 0.04 the terminal half-life would be 7.3 hours (7.4 with V2
  # re-anchored, below).
  v1Ref  <- 2.80
  v2Ref  <- 8.86   # Kaneda's typical patient's, 87 kg; re-anchored below
  v3Ref  <- 12.0
  cl1Ref <- 0.07
  cl2Ref <- 2.07
  cl3Ref <- 0.16

  # Size scaling (see docs/weight-adjustment.md): the means are taken to
  # describe the 70 kg reference adult and scaled to fat-free mass in the
  # usual way.  That is consistent with the study's own finding that
  # weight-based dosing gave higher than expected concentrations in obese
  # patients.  adjustToFFM = FALSE gives the published volumes and
  # distribution clearances unscaled.
  #
  # V2 is the exception.  Kaneda's full paper puts weight on it as
  # 8.86 x exp(0.0136 x (WT - 87)), so its 8.86 L belongs to an 87 kg patient,
  # not to the reference man.  At Steven L. Shafer's direction (2026-10-28) it
  # is re-anchored by fat-free mass: x FFM_REFERENCE / the fat-free mass of
  # Kaneda's typical patient, 87 kg at the cohort's mean height (167.5 cm)
  # and age (56 y), weighted 6 men to 16 women as the cohort was (Table I):
  # 52.69 kg, against the reference man's 54.48.  Because most of the cohort
  # were women, that patient had LESS fat-free mass than the 70 kg reference
  # man, so the re-anchored V2 is 9.16 L, 3.4% above the published value, not
  # below it as a weight ratio would suggest.  With the switch off V2 is the
  # published 8.86 L, unscaled.  Kaneda's exponential weight term itself, and
  # the dose term on CL1 (x (1 - 0.344) at 0.5 g/kg), are not applied.
  #
  # The size-free parameters, V1, V3, CL2 and CL3, are anchored at Kaneda's
  # cohort by dose group (MANNITOL_COHORT, Table I; Steven L. Shafer,
  # 2026-11-18; docs/weight-adjustment.md, Anchoring at the source's cohort):
  # the reference man's volumes are divided by 0.960 and clearances by 0.970.
  # V2 keeps its own anchor above, at the 87 kg its source's weight term is
  # centred on (so size$volume's cohort factor is taken back out of it), and
  # CL1 takes the renal factor below, whose Cockcroft-Gault weight carries the
  # size (anchoring it too would correct it twice).
  size <- pkSizeFactors(weight, height, age, sex, adjustToFFM, legacyVolume = 1,
                        cohort = do.call(cohortSizeFactors, MANNITOL_COHORT))
  if (isTRUE(adjustToFFM)) {
    v2Ref <- v2Ref * do.call(cohortSizeFactors, MANNITOL_COHORT)$volume
    ffmKaneda <- (6 * ffmAlSallami(87, 167.5, 56, SEX_MALE) +
                  16 * ffmAlSallami(87, 167.5, 56, SEX_FEMALE)) / 22
    v2Ref <- v2Ref * FFM_REFERENCE / ffmKaneda     # 9.16 L
  }

  # Renal function.  Mannitol is filtered at the glomerulus and not
  # reabsorbed; nearly all of a dose is excreted unchanged in the urine, so its
  # clearance tracks GFR.  CL1 is scaled by the patient's Cockcroft-Gault
  # creatinine clearance over the reference patient's, at the creatinine
  # entered in the Patient Profile or, when none is, an assumed normal one
  # (R/renalFunction.R; a child's, either way, on the adult scale).
  # Cockcroft-Gault carries body size, so the renal factor replaces the size
  # factor on CL1.  The weight it sees is the
  # pharmacokinetic weight (70 kg x FFM / FFM_ref) with the switch on and
  # total body weight with it off, as for the other renal models.  This is an
  # assumption on top of Kaneda, whose patients had normal renal function and
  # whose model has no renal covariate: in renal failure the label reports a
  # half-life of up to 36 hours, which this reproduces in order of magnitude
  # (see docs/mannitol.md).
  crclWeight <- if (isTRUE(adjustToFFM)) size$pkWeight else weight
  crcl <- creatinineClearanceCG(crclWeight, age, sex,
                                adultEquivalentCreatinine(creatinine, age, sex))
  # Pregnancy (see the header): the renal factor alone, and only when the
  # creatinine is blank.
  gfrPregnancy <- pregnancyGfrFactor(pregnant, creatinine)
  crcl <- crcl * gfrPregnancy
  # Kaneda's clearance is taken to belong to the reference patient (70 kg,
  # 35 years, male, creatinine 0.9 mg/dL; Cockcroft-Gault 113 mL/min), so his
  # renal factor is exactly 1.  Computed here rather than at the top level
  # because R/pkSizeFactors.R and R/renalFunction.R are sourced after this file.
  crclReference <- creatinineClearanceCG(FFM_REFERENCE_WEIGHT, FFM_REFERENCE_AGE,
                                         FFM_REFERENCE_SEX, SCR_ASSUMED_MALE)
  renal <- crcl / crclReference

  default <- list(
    v1  = v1Ref  * size$volume,
    v2  = v2Ref  * size$volume,
    v3  = v3Ref  * size$volume,
    cl1 = cl1Ref * renal,
    cl2 = cl2Ref * size$clearance,
    cl3 = cl3Ref * size$clearance
  )

  events <- c(PK_EVENT_DEFAULT)
  PK <- sapply(events, function(x) list(get0(x)))

  # No effect site.  The reduction in brain water follows the plasma-to-brain
  # osmotic gradient, not an effect-site concentration, and no ke0 has been
  # published, so the plasma curve (the osmolality) is the whole display.
  tPeak <- 0
  MEAC  <- 0

  # Band: the usual target range of serum osmolality during osmotherapy, with
  # 320 mOsm/kg the conventional ceiling.
  typical      <- 310
  # Named for what they are.  Several older models in the library carry these
  # two the other way round; the plot reads the CSV's Lower and Upper instead.
  lowerTypical <- 300
  upperTypical <- 320
  reference <- paste(
    "Kaneda K et al., J Clin Pharmacol 2010;50(5):536-543. https://pubmed.ncbi.nlm.nih.gov/20051588/",
    "Osmolality: Rudehill A et al., J Neurosurg Anesthesiol 1993;5(1):4-12. https://pubmed.ncbi.nlm.nih.gov/8431668/",
    "Renal function: stanpumpR assumption, CL1 scaled by Cockcroft-Gault creatinine clearance",
    "over the reference patient's, from the entered creatinine or an assumed normal one."
  )
  if (gfrPregnancy != 1) {
    reference <- paste0(reference, "; ", pregnancyReference(
      paste0("creatinine clearance x ", PREGNANCY_GFR_FACTOR,
             " (physiological: mannitol is a filtration marker)"),
      paste0("Deferm N et al., Clin Pharmacokinet 2021;60:897-906. ",
             "https://doi.org/10.1007/s40262-021-00991-6")))
  }

  return(
    list(
      PK = PK,
      tPeak = tPeak,
      MEAC = MEAC,
      typical = typical,
      upperTypical = upperTypical,
      lowerTypical = lowerTypical,
      reference = reference,
      osmotic = list(
        baseline        = osmolality,
        fraction        = MANNITOL_OSMOTIC_FRACTION,
        molecularWeight = MANNITOL_MW
      )
    )
  )
}
