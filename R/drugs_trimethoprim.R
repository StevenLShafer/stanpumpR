# -----------------------------------------------------------------------------
# Trimethoprim and sulfamethoxazole (Bactrim): Leegwater 2024
# -----------------------------------------------------------------------------
# Units: time in minutes, volumes in litres, clearances in L/min, doses in mg
# of each component, concentrations in mcg/mL (mg/L) of total drug in plasma.
# Drafted by Claude Code, 2026-12-01, at the request of Steven L. Shafer; the
# outpatient top-200 list of docs/library-expansion/plan.csv, rank 135.
#
# The two components of Bactrim (R/combination-products.R): neither is dosed
# on its own here; the product is dosed in mg of trimethoprim, each mg
# bringing 5 mg of sulfamethoxazole (Steven L. Shafer, 2026-12-01: "mg of
# trimethoprim"), the US convention (a double-strength tablet is 160 mg of
# trimethoprim and 800 mg of sulfamethoxazole).
#
# SOURCE
# ======
# Leegwater E, Baidjoe L, Wilms EB, Visser LG, Touw DJ, de Winter BCM, de Boer
# MGJ, van Paassen J, van den Berg CHSB, van Prehn J, van Gelder T, Moes DJAR.
# Population pharmacokinetics of trimethoprim/sulfamethoxazole: dosage
# optimization for patients with renal insufficiency or receiving continuous
# renal replacement therapy.  Clin Pharmacol Ther 2025;117:184-192 (online
# 2024; PMID 39148353, doi 10.1002/cpt.3421).  Read on the archive's PDF
# (card papers/digests/PMID_39148353.md; Tables 2 and 3 on the page images).
#
# 168 hospitalised adults given oral or intravenous cotrimoxazole in three
# Dutch hospitals, routine therapeutic drug monitoring, 2016-2021 (Table 1:
# 64.3% men, 58.2 years, 76.7 kg, 174.0 cm, CKD-EPI eGFR 70.8 mL/min/1.73
# m2); trimethoprim was measured in 52 of them.  Each component is one
# compartment with first-order absorption, F fixed at 1 (estimated near 1
# first), so the parameters are absolute.  Table 2 and Table 3, at eGFR 68
# mL/min/1.73 m2 without CRRT:
#
#     trimethoprim      CL 4.21 x (eGFR/68)^0.317 L/h, V 134 L, ka 0.337 /h
#     sulfamethoxazole  CL 0.97 x (eGFR/68)^0.27 L/h,  V 37.0 L, ka 0.978 /h
#
# The absorption rates are imprecise (relative standard errors 54% and 45%).
# Weight, age and BMI were tested and not retained.  The CRRT factors are not
# applied: the Patient Profile has no renal replacement field.
#
# N-ACETYL-SULFAMETHOXAZOLE is not drawn: it is inactive, its formation
# fraction (0.4) was assumed rather than estimated, and the card records an
# open question about how its compartment was scaled.  Sulfamethoxazole's
# clearance above is read as its total clearance, including the share
# converted: the Methods (p. 186) say "40% of the total sulfamethoxazole
# clearance was estimated to be converted to N-acetyl sulfamethoxazole".
# nlmixr2lib's transcription quotes the supplement's control stream as
# K23 = 0.4*CL/V2 BESIDE K20 = CL/V2, under which the identified total is
# 1.4 x 0.97 = 1.36 L/h and these curves run 40% high (Devin on #1130).  The
# supplement is not in the archive (papers/pending-work.csv); the label's
# healthy steady state of the parent, 57.4 mcg/mL at 800 mg twice daily, is
# nearer this reading (about 60) than the other (about 43).  Steven L.
# Shafer, 2026-12-01: keep 0.97 L/h as the total, as the Methods say, and
# revisit when the supplement is read.
#
# RENAL FUNCTION.  CKD-EPI 2009 (the source says "CKD-EPI"; its data are from
# 2016-2021, before the 2021 equation was adopted) at the entered serum
# creatinine on the adult scale (adultEquivalentCreatinine()) or, if blank,
# an assumed normal creatinine for age and sex.  Trimethoprim blocks the
# tubular secretion of creatinine, raising serum creatinine 10-30% without a
# change in filtration (the card), so an eGFR read during treatment
# understates the filtration.
#
# THE POPULATION.  Hospitalised patients, many critically ill, with low serum
# albumin (26.6 g/L) and retrospective dosing records.  The label's healthy
# volunteers taking 160/800 mg twice daily reached a mean steady-state
# trimethoprim of 1.72 mcg/mL and total sulfamethoxazole of 68.0 mcg/mL
# (Bactrim label, Clinical Pharmacology; its 57.4 mcg/mL "free" means not
# acetylated, protein-bound drug included: the parent this model plots; the
# 68.0 total includes the acetyl metabolite); this model gives about 2.7 and 60 for the reference man
# (test-drugs-trimethoprim.R): sulfamethoxazole agrees with 57.4,
# and trimethoprim runs about 60% high, its clearance in these inpatients
# being lower than the label's 8-10 h half-life implies (this model's is 19
# h).  No outpatient population model with a renal term was found.
#
# BODY SIZE.  No size covariate, so V and CL take pkSizeFactors() anchored at
# each component's own cohort (Steven L. Shafer's rule of 2026-11-18), from
# Table 1's means (the sexes pooled): sulfamethoxazole, all 168 patients, 108
# men and 60 women, 58.2 years, 76.7 kg, 174.0 cm; trimethoprim, the 52 with
# trimethoprim levels, 33 men and 19 women, 60.3 years, 80.6 kg, 173.8 cm
# (CodeRabbit on #1130).  The eGFR
# is indexed to body surface area and carries no weight, so the anchor
# applies to the clearances too.  ka is not scaled.
#
# THE MIC LINES (Steven L. Shafer, 2026-12-12: "Yes to the MIC lines of
# bactrim").  The combination is tested at a fixed 1:19, so a just-
# susceptible isolate is inhibited by 2 mg/L of trimethoprim with 38 mg/L of
# sulfamethoxazole: CLSI M100's Enterobacterales breakpoint, S <= 2/38, R >=
# 4/76 mg/L (Richter SS et al., J Clin Microbiol 2025;63:e0004825, Table 1,
# M100-ED32, read in full on PubMed Central, PMC12153288), which the FDA
# recognizes for Enterobacterales (its STIC page for trimethoprim-
# sulfamethoxazole, current as of 02/05/2026; it recognizes none for
# staphylococci).  Each panel's line is that component's share, as free
# drug: trimethoprim 2 mg/L free at 0.56 free (44% bound; the label), 3.6
# mg/L total; sulfamethoxazole 38 mg/L free at 0.30 free (70% bound), 127
# mg/L total (antibioticMicTable()).  Each line is read on its own panel,
# and an isolate is inhibited only while BOTH components are above theirs.
# The label's healthy volunteers at 160/800 mg twice daily reach 1.72 and
# 57.4 mcg/mL at steady state, so both lines sit above the curves at the
# usual dose: a just-susceptible isolate is not held below its MIC in plasma,
# which is why the drug is chiefly a urinary one (it is concentrated in
# urine).  No band: no MBC source was read (antibioticNoBands()).
#
# PREGNANCY.  No pharmacokinetics in pregnancy were found for either
# component (PubMed, 2026-12-01).  Both are excreted mainly by the kidney
# (66.8% of trimethoprim unchanged in urine; the label), so each eGFR term
# takes the rise in filtration of pregnancy (pregnancyGfrFactor(), x 1.5 when
# the creatinine is blank), an assumption.
#
# References
# ----------
# Leegwater E et al., Clin Pharmacol Ther 2025;117:184-192.
#   https://doi.org/10.1002/cpt.3421
# BACTRIM (sulfamethoxazole and trimethoprim) tablets, US prescribing
#   information, Sun Pharmaceutical, NDA 017377.
# -----------------------------------------------------------------------------

TRIMETHOPRIM_CL       <- 4.21    # L/h at eGFR 68
TRIMETHOPRIM_EGFR_EXP <- 0.317
TRIMETHOPRIM_V        <- 134     # L
TRIMETHOPRIM_KA       <- 0.337   # /h
SULFAMETHOXAZOLE_CL       <- 0.97    # L/h at eGFR 68
SULFAMETHOXAZOLE_EGFR_EXP <- 0.27
SULFAMETHOXAZOLE_V        <- 37.0    # L
SULFAMETHOXAZOLE_KA       <- 0.978   # /h
COTRIMOXAZOLE_EGFR_REF <- 68     # mL/min/1.73 m2
# Leegwater 2024, Table 1 (see BODY SIZE): all patients (sulfamethoxazole)
# and the 52 with trimethoprim levels
COTRIMOXAZOLE_COHORT <- list(weight = 76.7, height = 174.0, age = 58.2,
                             men = 108, women = 60)
TRIMETHOPRIM_COHORT <- list(weight = 80.6, height = 173.8, age = 60.3,
                            men = 33, women = 19)

#' One component of cotrimoxazole (Leegwater 2024)
#'
#' One compartment, first-order absorption, F 1, CKD-EPI eGFR on clearance;
#' see the header of \code{R/drugs_trimethoprim.R}.
#'
#' @inheritParams baclofen
#' @param cl,egfrExp,v,ka the component's clearance (L/h at eGFR 68), its
#'   eGFR exponent, volume (L) and absorption rate (/h)
#' @param name the component's name, for the reference
#' @param cohort the component's source cohort, for the size anchor
#' @returns a list in the shape \code{getDrugPK()} expects
#' @keywords internal
cotrimoxazoleComponent <- function(weight, height, age, sex, adjustToFFM,
                                   creatinine, pregnant, cl, egfrExp, v, ka, name,
                                   cohort)
{
  size <- pkSizeFactors(weight, height, age, sex, adjustToFFM,
                        legacyVolume = 1, legacyClearance = 1,
                        cohort = do.call(cohortSizeFactors, cohort))
  scr  <- adultEquivalentCreatinine(creatinine, age, sex)
  gfrPregnancy <- pregnancyGfrFactor(pregnant, creatinine)
  egfr <- egfrCKDEPI2009(age, sex, scr) * gfrPregnancy
  clearance <- cl * (egfr / COTRIMOXAZOLE_EGFR_REF)^egfrExp

  default <- list(
    v1  = v * size$volume,
    v2  = 1,
    v3  = 1,
    cl1 = clearance * size$clearance / 60,
    cl2 = 0,
    cl3 = 0,
    ka_PO = ka / 60,
    bioavailability_PO = 1,
    tlag_PO = 0
  )
  events <- c(PK_EVENT_DEFAULT)
  PK <- sapply(events, function(x) list(get0(x)))

  creatinineNote <- if (is.null(creatinine))
    paste0("assumed normal serum creatinine ", format(scr), " mg/dL")
  else
    paste0("serum creatinine ", format(creatinine), " mg/dL")
  reference <- paste0(
    "Leegwater E et al., Clin Pharmacol Ther 2025;117:184-192 (168 hospitalised adults): ",
    name, " one compartment, CL ", cl, " L/h x (eGFR/68)^", egfrExp, ", V ", v,
    " L, ka ", ka, " /h, F 1; CKD-EPI 2009 eGFR ", sprintf("%.0f", egfr),
    " mL/min/1.73 m2, ", creatinineNote, "; anchored at the cohort. ",
    "https://doi.org/10.1002/cpt.3421")
  if (isTRUE(pregnant) && gfrPregnancy != 1)
    reference <- paste0(reference, "; ", pregnancyReference(
      paste0("eGFR x ", PREGNANCY_GFR_FACTOR, " (physiological rise in filtration)")))

  list(
    PK = PK,
    tPeak = 0,          # no effect site
    MEAC = 0,
    typical = 0,
    upperTypical = 0,
    lowerTypical = 0,
    reference = reference
  )
}

#' Trimethoprim (Leegwater 2024), a component of Bactrim
#'
#' @inheritParams baclofen
#' @returns a list in the shape \code{getDrugPK()} expects
#' @export
trimethoprim <- function(weight, height, age, sex, adjustToFFM = TRUE,
                         creatinine = NULL, pregnant = FALSE)
{
  cotrimoxazoleComponent(weight, height, age, sex, adjustToFFM, creatinine, pregnant,
                         TRIMETHOPRIM_CL, TRIMETHOPRIM_EGFR_EXP, TRIMETHOPRIM_V,
                         TRIMETHOPRIM_KA, "trimethoprim", TRIMETHOPRIM_COHORT)
}
