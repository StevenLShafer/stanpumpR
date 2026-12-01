# -----------------------------------------------------------------------------
# Nevirapine, oral (Viramune and generics): Schipani 2011, with the
# autoinduction of its own metabolism derived from the label
# -----------------------------------------------------------------------------
# Units: time in minutes, volumes in litres, clearances in L/min, amounts in
# mg of nevirapine (the tablets and suspension are labelled as nevirapine
# anhydrous; the source dosed the same labelled amounts, so doses are entered
# as labelled with no conversion), concentrations in mcg/mL (= mg/L) of total
# nevirapine in plasma.  Concentration only.  Drafted by Claude Code,
# 2026-11-30, at the request of Steven L. Shafer ("go on to nevirapine";
# docs/library-expansion/plan.csv, Antivirals), who chose to derive the
# autoinduction from the label (2026-11-30).
#
# SOURCE
# ======
# Schipani A, Wyen C, Mahungu T, Hendra H, Egan D, Siccardi M, Davies G, Khoo
# S, Fatkenheuer G, Youle M, Rockstroh J, Brockmeyer NH, Johnson MA, Owen A,
# Back DJ.  Integration of population pharmacokinetics and pharmacogenetics:
# an aid to optimal nevirapine dose selection in HIV-infected individuals.  J
# Antimicrob Chemother 2011;66:1332-1339 (PMID 21441248, PMC3092713, open
# access; read in full from Europe PMC's text, 2026-11-30).  Adults with HIV
# in therapeutic drug monitoring in Germany and London, at least 4 weeks on
# nevirapine (so fully induced): Table 1, 275 patients (161 men, 114 women;
# 237 on 200 mg twice daily, 38 on 400 mg once daily), age 42 (18-82) years,
# weight 72.5 (47-132) kg, 66.5% Caucasian, 33.5% Black; 516GT 46%, 516TT 7%,
# 983TC 3%.  The text says 272 patients and 403 concentrations were modelled.
# One compartment, first-order absorption, NONMEM.  Table 2, final model:
#
#     CL/F = 3.51 + 0.018 (WT - 72.5) - 0.5 X516GT - 1.3 X516TT - 1.4 X983TC  L/h
#     V/F  = 150 L
#     ka   = 1.20 /h
#
# The clearance is the induced one: every patient had taken nevirapine for at
# least 4 weeks.
#
# THE AUTOINDUCTION, DERIVED FROM THE LABEL ([decision], Shafer 2026-11-30)
# ======================================================================
# No population model of the time course of nevirapine's autoinduction was
# found (Ye 2025, PMID 40074933, is a PBPK model).  Kappelhoff 2005 (Antivir
# Ther 10:145-155, PMID 15751772, the 2NN trial; abstract read) fitted
# clearance separately in an induction phase (under 14 days) and at steady
# state (over 28 days), 2.02 and 2.81 L/h, a ratio of 1.39, but no rate of
# induction, and its induction phase already includes partly induced
# patients from day 3, so it understates the single-dose to steady-state
# fold.  Its full text is wanted (papers/pending-work.csv): its 2NN cohort
# could anchor a fitted induction and its sex term.  The US label (section 12.3): "an
# approximately 1.5 to 2 fold increase in the apparent oral clearance of
# nevirapine occurred as treatment continued from a single dose to two to
# four weeks of dosing", and "the terminal phase half-life of nevirapine
# decreased from approximately 45 hours (single dose) to approximately 25-30
# hours following multiple dosing".  So:
#
#   * The induced clearance is Schipani's.  At V/F 150 L its half-life is
#     150 ln 2 / 3.51 = 29.6 h, inside the label's 25-30 h.
#   * The uninduced clearance is the one that gives the label's single-dose
#     half-life at the same volume: 150 ln 2 / 45 = 2.31 L/h, so the fold is
#     3.51 / 2.31 = 1.52 (NEVIRAPINE_INDUCTION_FOLD = 45 / 29.6), inside the
#     label's 1.5 to 2.  Each patient's uninduced clearance is their own
#     Schipani clearance divided by it, so the genotype and weight effects act
#     on both.
#   * The enzyme turns over with a half-life of 6.3 days
#     (NEVIRAPINE_ENZYME_HALF_LIFE_DAYS): induction is 90% complete 21 days
#     after a constant stimulus starts, the middle of the label's two to four
#     weeks.
#   * The drug raises the enzyme's formation (emax form of the engine's
#     autoinduction block, R/advanceMichaelisMenten.R), saturating with an
#     EC50 of 0.1 mg/L, a thirtieth of the 3 mg/L trough target, because both
#     200 and 400 mg a day induce fully.  emax is set so that at the label's
#     steady-state trough on 400 mg a day (4.5 mg/L) the enzyme is exactly
#     the fold, and the clearance exactly Schipani's.
#
# All three are derived, not fitted, and the help page says so.  The
# half-life of the enzyme and the EC50 are the derivation's own choices.  On
# one 200 mg dose the curve then falls with a half-life of 40.5 h between 24
# and 96 h (the enzyme rising a little while the drug is present); the
# label's 45 h is the half-life the uninduced clearance gives alone.  At the
# model's own steady-state trough (3.6 mg/L, below) the enzyme is 1.511, 0.6%
# below the fold.
#
# CYP2B6 ([decision]).  The Patient Profile's CYP 2B6 phenotype: intermediate
# takes Schipani's 516GT term (-0.5 L/h), poor his 516TT term (-1.3 L/h), and
# normal, rapid and ultrarapid none.  His 983TC term (-1.4 L/h, 9 patients)
# has no field of its own: a 983TC heterozygote is an intermediate or poor
# metaboliser depending on 516, which the phenotype field cannot say.
#
# BODY SIZE.  Weight is the source's own covariate on clearance, linear,
# evaluated at the pharmacokinetic weight with the switch on (total weight with
# it off) and held to the studied 47-132 kg.  Below 47 kg the clearance is
# the 47 kg value times (WT/47)^0.75 ([decision]: the source studied no one
# lighter, and a linear term would reach zero at -122 kg).  For a 14.5 kg
# child that is 1.26 L/h, against Bienczak 2017's 1.31 L/h for a typical
# 14.5 kg African child, an extensive metaboliser (PMID 27707991, whose own
# model cannot be rebuilt: its equations are in a supplement the archive does
# not hold).  The volume has no size term in the source, so it is scaled by
# fat-free mass, anchored at Schipani's cohort (161 men and 114 women at 72.5
# kg and 42 years, heights from NCD-RisC for UK and German adults born in
# 1966 less their loss with age: 176.9 and 163.9 cm).
#
# NOT APPLIED.  Sex (the label: women's clearance 13.8% lower in the 2NN
# trial; Schipani tested sex and did not keep it), race, and the CYP3A and
# CYP2B6 inducers and inhibitors (rifampin, efavirenz, fluconazole), none of
# which has a field.
#
# CHECKS (US label, section 12.3; reference patient 72.5 kg, switch off)
#   * One 200 mg dose: label peak 2 +/- 0.4 mcg/mL at 4 h; this model 1.26
#     mcg/mL at 3.7 h, 37% below.  The difference is the volume: 200 mg into
#     V/F 150 L cannot exceed 1.33 mcg/mL, and the label's intravenous volume
#     is 1.21 L/kg (85 L at 70 kg).  Schipani's volume was fitted to sparse
#     monitoring samples, mostly troughs, which identify clearance and not the
#     volume (AGENTS.md, Comparing sources: only clearance is real), so it is
#     used as published and the help page says so.
#   * 400 mg a day at steady state: label trough 4.5 +/- 1.9 mcg/mL (n = 242,
#     the regimen not said; 200 mg twice daily is the labelled one).  This
#     model, 200 mg once daily for 14 days then twice daily, on day 42: 4.21
#     mcg/mL, 6% below; 400 mg once daily from the start: 3.63, 19% below,
#     within the label's SD.
#   * Children (the label's BI 1100.1368): 150 mg/m2 once daily for two weeks
#     then twice daily gave mean troughs of 4 to 6 mcg/mL.  This model, an
#     extrapolation by weight (switch on), on day 42: 4.75 at 1 year and 9 kg,
#     4.94 at 5 years and 18 kg, 5.04 at 10 years and 30 kg.
#   All pinned in tests/testthat/test-drugs-nevirapine.R.
#
# PREGNANCY.  The label: third-trimester troughs from no different to about
# 29% lower; see the pregnancy registry.  Nothing is applied.
#
# References
# ----------
# Schipani A et al., J Antimicrob Chemother 2011;66:1332-1339.
#   https://doi.org/10.1093/jac/dkr087
# Nevirapine tablets, US prescribing information (Aurobindo, ANDA 077521,
#   revised 9/2026; the reference listed drug is Viramune, NDA 020636).
# -----------------------------------------------------------------------------
NEVIRAPINE_CL       <- 3.51     # L/h at 72.5 kg, induced, CYP2B6 516GG/983TT
NEVIRAPINE_CL_WT    <- 0.018    # L/h per kg
NEVIRAPINE_WT_REF   <- 72.5     # kg
NEVIRAPINE_WT_MIN   <- 47       # kg, the lightest patient studied
NEVIRAPINE_WT_MAX   <- 132      # kg, the heaviest
NEVIRAPINE_V        <- 150      # L
NEVIRAPINE_KA       <- 1.20     # /h
NEVIRAPINE_CYP2B6   <- c(poor = -1.3, intermediate = -0.5, normal = 0,
                         rapid = 0, ultrarapid = 0)   # L/h
# The autoinduction, derived from the label (header)
NEVIRAPINE_SINGLE_DOSE_HALF_LIFE <- 45   # h, the label
NEVIRAPINE_INDUCTION_FOLD <- NEVIRAPINE_SINGLE_DOSE_HALF_LIFE /
  (NEVIRAPINE_V * log(2) / NEVIRAPINE_CL)
NEVIRAPINE_ENZYME_HALF_LIFE_DAYS <- 21 * log(2) / log(10)   # 90% by 21 days
NEVIRAPINE_EC50     <- 0.1      # mg/L
NEVIRAPINE_SS_TROUGH <- 4.5     # mg/L, the label's 400 mg/day trough
NEVIRAPINE_COHORT <- list(groups = list(
  list(weight = 72.5, age = 42, men = 161, women = 0, height = 176.9),
  list(weight = 72.5, age = 42, men = 0, women = 114, height = 163.9)))

#' Nevirapine, oral (Schipani 2011), with autoinduction from the label
#'
#' One compartment, apparent oral parameters, a clearance induced by the
#' drug; see the header of \code{R/drugs_nevirapine.R}.
#'
#' @inheritParams cefazolin
#' @param cyp2b6 CYP2B6 phenotype, one of \code{CYP2B6_VALUES}
#' @returns a list in the shape \code{getDrugPK()} expects
#' @export
nevirapine <- function(weight, height, age, sex, adjustToFFM = TRUE,
                       cyp2b6 = CYP2B6_DEFAULT)
{
  g <- NEVIRAPINE_CYP2B6[cyp2b6]
  if (length(cyp2b6) != 1L || is.na(g))
    stop("Invalid cyp2b6 for nevirapine: ", paste(cyp2b6, collapse = ", "))
  size <- pkSizeFactors(weight, height, age, sex, adjustToFFM,
                        legacyVolume = 1, legacyClearance = 1,
                        cohort = do.call(cohortSizeFactors, NEVIRAPINE_COHORT))
  pkW <- if (isTRUE(adjustToFFM)) size$pkWeight else weight
  wHeld <- min(max(pkW, NEVIRAPINE_WT_MIN), NEVIRAPINE_WT_MAX)
  clInduced <- NEVIRAPINE_CL + NEVIRAPINE_CL_WT * (wHeld - NEVIRAPINE_WT_REF) + g[[1]]
  if (pkW < NEVIRAPINE_WT_MIN) clInduced <- clInduced * (pkW / NEVIRAPINE_WT_MIN)^0.75
  cl <- clInduced / NEVIRAPINE_INDUCTION_FOLD / 60      # L/min, uninduced

  default <- list(
    v1  = NEVIRAPINE_V * size$volume,
    v2  = 1,                                 # placeholder: one compartment
    v3  = 1,
    cl1 = cl,                                # the uninduced clearance (help tables)
    cl2 = 0,
    cl3 = 0,
    ka_PO = NEVIRAPINE_KA / 60,
    bioavailability_PO = 1,                  # apparent parameters
    tlag_PO = 0
  )
  events <- c(PK_EVENT_DEFAULT)
  PK <- sapply(events, function(x) list(get0(x)))

  stimSS <- NEVIRAPINE_SS_TROUGH / (NEVIRAPINE_EC50 + NEVIRAPINE_SS_TROUGH)
  reference <- paste0(
    "Schipani A et al., J Antimicrob Chemother 2011;66:1332-1339 (275 adults with ",
    "HIV at steady state): one compartment, CL/F 3.51 L/h + 0.018 L/h/kg x (WT - ",
    "72.5) - 0.5 (CYP2B6 516GT) - 1.3 (516TT), V/F 150 L, ka 1.20 /h. The ",
    "autoinduction is derived from the label: uninduced clearance from the ",
    "single-dose half-life of 45 h (1/1.52 of Schipani's), enzyme half-life 6.3 ",
    "days. https://doi.org/10.1093/jac/dkr087")

  list(
    PK = PK,
    tPeak = 0,          # no concentration-effect relation is plotted
    MEAC = 0,
    typical = 0,        # the 3 mg/L trough target is not drawn (therapeuticRanges.csv)
    upperTypical = 0,
    lowerTypical = 0,
    reference = reference,
    michaelisMenten = list(
      vmax = 0,
      km = 1,                                # unused: no saturable elimination
      clLinear = 0,
      autoinduction = list(
        cl = cl,
        kEnz = log(2) / (NEVIRAPINE_ENZYME_HALF_LIFE_DAYS * 1440),
        emax = (NEVIRAPINE_INDUCTION_FOLD - 1) / stimSS,
        ec50 = NEVIRAPINE_EC50,
        imax = 0
      )
    )
  )
}
