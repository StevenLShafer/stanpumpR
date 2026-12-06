# -----------------------------------------------------------------------------
# Caffeine in adults, oral (Csajka 2005) and intravenous (Lammers 2017)
# -----------------------------------------------------------------------------
# Units: time in minutes, volumes in liters, clearances in L/min; amounts in
# mg of caffeine base, so the plotted concentration is mg/L (mcg/mL).
#
# Drafted by Claude Code, 2026-12-06, at the request of Steven L. Shafer ("Add
# oral and iv caffeine if not already there").  The library held only
# caffeineNeonatal (Lee 2002: intravenous caffeine citrate in preterm
# neonates).  This file adds caffeine for adults, by mouth and by vein, each
# route from its own fit.  Every number below was read on the PDF of its
# source: for the oral route PMID_15752380.pdf in the archive (the Methods,
# equations 1-4, the Results, Table 1 and Table 3, printed p. 344, confirmed
# on the page image); for the intravenous route PMID_28229374.pdf (below).
#
# THE ORAL ROUTE (Csajka 2005)
# ============================
# Csajka C, Haller CA, Benowitz NL, Verotta D.  Mechanistic pharmacokinetic
# modelling of ephedrine, norephedrine and caffeine in healthy subjects.
# Br J Clin Pharmacol 2005;59:335-345 (doi 10.1111/j.1365-2125.2005.02254.x).
# 24 healthy adults pooled from two UCSF crossover studies (Table 1): study 1,
# 8 subjects (5 women, 3 men, 25-38 years, 52-88.9 kg) given a herbal
# supplement whose dose was assayed at 175 mg caffeine; study 2, 16 subjects
# (9 women, 7 men, 22-39 years, 58.6-91.5 kg, 144-188 cm) given 200 mg of
# pharmaceutical caffeine, alone and with ephedrine.  Six women took oral
# contraceptives.  417 caffeine plasma concentrations from 30 min to 18 h, by
# LC-MS/MS (limit 25 ng/mL).  NONMEM, FOCE-INTERACTION.  Caffeine was modeled
# first and on its own: one compartment with first-order absorption (a second
# compartment lowered the objective function by only 0.1), the residual
# caffeine present before dosing in 22 subjects carried as a baseline.
#
#     CL/F = 0.083 L/min (SE 9%, IIV 38%), x (1 - 0.54) with oral contraceptives
#     V/F  = 38.6 L      (SE 5%, IIV 20%)
#     ka   = 0.064 /min  (SE 14%, IIV 50%)
#     lag  = 22.2 min after the herbal formulation only; none after the
#            pharmaceutical caffeine
#
# The half-life these give is ln 2 x 38.6 / 0.083 = 322 min, 5.4 h, as the
# Results (5.3 h) and the Discussion (5.4 h) print.  Ephedrine did not change
# caffeine's disposition.
#
# The parameters are APPARENT (CL/F, V/F): "Since no intravenous drug
# concentration data were available, the absolute bioavailability could not be
# estimated".  The fit takes oral doses only, so the apparent values are used
# with F = 1 inside them; intravenous doses go to the intravenous fit (below).
#
# Checked against what the fit did not see, in the Discussion: "the t1/2 of 5.4
# h and the oral clearance of 5.0 l h-1 in subjects not taking oral
# contraceptives are in agreement with previously reported values of a t1/2 of
# 5.2-6.8 h and oral clearance of 3.9-5.6 l h-1"; and the half-life with oral
# contraceptives, 11.7 h, against 10.7 h reported before.
#
# DOSE BASIS
# ==========
# Caffeine tablets sold in the US (NoDoz, Vivarin and the like) are labelled in
# mg of caffeine (anhydrous caffeine, the base), and so are beverages; the
# doses here are caffeine base, entered as labelled ("mg PO").  The source is
# not explicit: its Methods call study 2's dose "200 mg caffeine sulphate" and
# its Results call it "caffeine citrate", and caffeine citrate is half caffeine
# base.  Three things say the model's doses were caffeine base.  (1) Study 1's
# dose was assayed as 175 mg of caffeine, and the two studies were fitted with
# one V/F and one CL/F: had study 2 entered 200 mg of citrate for 100 mg of
# base, the herbal product's relative bioavailability would have come out near
# 2, where the fit found 1.19, not retained (delta OF -3.9).  (2) V/F, 38.6 L,
# is 0.5-0.7 L/kg over the subjects' weights, which is caffeine's volume of
# total body water; on a citrate basis the true volume would be half that.
# (3) The Discussion compares the oral clearance with other studies' on a base
# basis and finds agreement.  And the study-2 report itself, Haller 2004 (ref
# 14; Clin Pharmacol Ther 75:259-273, PMID 15060505), says in its abstract
# that its subjects ingested "200 mg caffeine".  Blanchard and Sawers 1983,
# which no fit here saw, settles it (below): on the citrate reading the
# oral AUC would be 2.3 times theirs, on the base reading 1.14.
#
# THE INTRAVENOUS ROUTE (Lammers 2017)
# ====================================
# Intravenous doses are disposed of by a model fitted to intravenous data,
# never by the oral fit: oral data cannot show a distribution phase, so a
# model fitted to them alone would be wrong in exactly the minutes after an
# intravenous bolus (Steven L. Shafer's decision on ephedrine, 2026-10-28,
# AGENTS.md).  The source is the paper the library's metoprolol already
# comes from, read on its PDF (PMID_28229374.pdf in the archive; Table 3,
# printed p. 1237, on the page image, the text layer scrambling it):
#
# Lammers LA, Achterbergh R, van Schaik RHN, Romijn JA, Mathot RAA.  Effect
# of short-term fasting on systemic cytochrome P450-mediated drug metabolism
# in healthy subjects: a randomized, controlled, crossover study using a
# cocktail approach.  Clin Pharmacokinet 2017;56:1231-1244
# (doi 10.1007/s40262-017-0515-7).  Twelve healthy white men (Table 1:
# median 23 years, 19-33; 186 cm; 80 kg, 68-103), nonsmokers, no caffeine for
# a day before, given caffeine 50 mg intravenously and 100 mg by mouth as part
# of a five-drug probe cocktail, after an overnight fast and after 36 hours
# of fasting; LC-MS/MS plasma (limit 50 ng/mL), sampled 2, 11.5, 15, 29,
# 41.5, 60, 90 ... minutes and to 9 hours after the intravenous dose.
# NONMEM, oral and intravenous fitted together; one, two and three
# compartments were tried and caffeine took one, so even with a sample at 2
# minutes no distribution phase could be told apart.  Table 3, control:
#
#     CL 6.67 L/h (95% CI 5.32-8.02, IIV 34.6%)     V 50.5 L (44.2-56.8)
#     F  0.97 (0.87-1.07)     ka FIXED at 6 /h (not estimable)
#
# 36 hours of fasting raised CL x 1.17 and lowered V x 0.91; neither is
# applied.  The control is an overnight fast, which is the state of a patient
# before surgery.  The rate of the intravenous injection is not stated.
# Caffeine is a probe of CYP1A2 in a cocktail validated for no interaction
# among its drugs (Turpault et al., the paper's ref 9).  The doses are read as
# caffeine itself, as the paper writes them ("caffeine 50 mg"); a volume of
# 0.63 L/kg, total body water, says the same.
#
# The two routes are run as parallel systems (parallelSystems, getDrugPK(),
# as meloxicam's are): the oral fit, Csajka's, is the drug's own system and
# takes only oral doses (routes = PO), Lammers' fit takes only intravenous
# ones, and the plotted concentration is their sum, each dose disposed of by
# the model fitted to its route.  Lammers' oral arm is not used: its ka was
# fixed, its first oral sample being at 1 hour, so it does not describe
# absorption, and Csajka fitted more subjects (24, women and men, against 12
# men).  The two clearances differ: Csajka's CL/F 4.98 L/h at the reference
# man against Lammers' CL 6.67 L/h at his cohort's 80 kg man (5.94 L/h at the
# reference man after the anchor below), a difference between studies well
# inside either's 35-38% between-subject variability, and not a
# bioavailability, which Lammers measured at 0.97.  [decision] Shafer may
# prefer one model for both routes (Lammers' with its F 0.97 and the fixed
# ka, or its disposition with Csajka's ka), which would give every dose one
# clearance; Blanchard and Sawers 1983 (below) lies midway between the two.
#
# Doses by vein are entered as caffeine (mg, mg/kg, mg/hr, mg/kg/hr), as
# caffeine citrate (mg citrate, mg/kg citrate: half caffeine, the Cafcit
# label, CAFFEINE_BASE_PER_CITRATE), or as caffeine and sodium benzoate, the
# US injection for adults (mg caffeine and sodium benzoate: "250 mg/mL (125
# mg/mL Caffeine)", American Regent's label, a product marketed without FDA
# approval); the doseProducts block converts the last two to caffeine.
#
# CHECKED AGAINST A STUDY NEITHER FIT SAW
# =======================================
# Blanchard J, Sawers SJA.  The absolute bioavailability of caffeine in man.
# Eur J Clin Pharmacol 1983;24:93-98 (doi 10.1007/BF00613933; read on the PDF
# Steven L. Shafer supplied on 2026-12-06, Table 1 on the page image).  Ten
# healthy young men (21.8 years, 79.5 kg, 64-106; no height printed), 9
# nonsmokers, caffeine abstinent for 72 h, crossover: 5 mg/kg (assayed,
# 385.5 mg, 4.85 mg/kg) of Caffeine and Sodium Benzoate Injection USP
# diluted in saline and infused over 30 minutes, and 393.3 mg (4.94 mg/kg)
# of caffeine in 200 mL of water by mouth; HPLC plasma, 0.5 mcg/mL limit,
# to 24 h.  Table 1, normalized to exactly 5 mg/kg: AUC 4213.8 mcg.min/mL
# intravenously (clearance 1.19 mL/min/kg, 5.66 L/h at 79.5 kg) and 4188.2
# by mouth; F 108.3 +/- 3.6%; oral Cmax 10.0 mcg/mL at 29.8 min.  At 79.5
# kg and 5 mg/kg, with the published values (the switch off, there being no
# height), this file gives:
#
#     intravenous, over 30 min    AUC 3576, 0.85 of Blanchard's (Lammers' CL
#                                 6.67 L/h against 5.66)
#     by mouth                    AUC 4789, 1.14 of Blanchard's (Csajka's
#                                 CL/F 4.98 L/h); Cmax 9.1 against 10.0,
#                                 at 55 min against 29.8 (an aqueous solution;
#                                 Csajka does not say what form the 200 mg
#                                 was)
#
# so Blanchard's men lie between the two fits, each within 15%, well inside
# either source's 35-38% between-subject variability.  It also settles the
# oral DOSE BASIS above: read as caffeine citrate, Csajka's doses would halve
# CL/F and V/F and put the oral AUC at 2.3 times Blanchard's.  Two limits.
# Five of Blanchard's ten intravenous curves, sampled every 5 minutes during
# the infusion of about 390 mg, needed two compartments, so a distribution
# phase is there in some people, which Lammers' one compartment (a 50 mg
# dose, 2-minute sampling) could not separate; the first minutes after a
# large fast bolus may be higher than drawn.  And Blanchard's Table 1 gives
# the mean intravenous beta as 0.00228 /min (5.1 h), where the Results give
# a harmonic mean half-life of 4.1 h, which needs 0.00282: one of the two is
# misprinted (the oral pair agree, 0.00258 and 4.5 h); the areas do not
# depend on it.
#
# caffeineNeonatal (Lee 2002, preterm neonates) is a different population,
# so the program's model selection (R/modelSelection.R) has nothing to choose
# between today.  [decision] Shafer may want the two folded into one caffeine
# group chosen by age, as the chemotherapy drugs are; caffeineNeonatal reads
# no age, and the nearest-population rule would hand a child the neonatal
# model, which is far too slow for a child.
#
# WHAT IS NOT IN THE MODEL
# ========================
# - Oral contraceptives: CL x (1 - 0.54) in the source (Table 3; the Results'
#   "46% decrease" is the share kept, 0.038 of 0.083 L/min).  The Patient
#   Profile has no field for them; held at none, CAFFEINE_OC_DECREASE records
#   the factor.
# - Smoking, which induces CYP1A2 and roughly doubles caffeine clearance (Seng
#   2009, PMID 19125908, abstract: CL 114 + 110 x SMOKE mL/min).  No field.
# - The herbal product's 22.2-min lag: the pharmaceutical form had none, and
#   that is the form a dose table describes.
# - Liver disease, pregnancy (below), CYP1A2 inhibitors (fluvoxamine,
#   ciprofloxacin), and the saturation of caffeine's metabolism at large doses
#   (Kaplan 1997, PMID 9378841, abstract: lower clearance at 500 than at 250
#   mg).  The model is linear.
#
# BODY SIZE (docs/weight-adjustment.md)
# =====================================
# The published values carry no size covariate (weight, age and sex were not
# tested), so they take the library's fat-free-mass scaling, volumes by
# $volume and clearances by $clearance; with the switch off they are the
# published values for everyone (legacyVolume = legacyClearance = 1).
# BODY SIZE ANCHOR: Table 1 prints ranges only (22-39 years, 52-91.5 kg, a
# height only for study 2), no central weight, so there is no cohort patient
# to anchor at, and the values stay the 70 kg reference man's, as Shafer
# decided for ranges-only sources on 2026-11-29 (docs/weight-adjustment.md).
# The cohort was 14 women and 10 men.
#
# The intravenous fit has no size covariate either, and Lammers printed his
# cohort's medians (80 kg, 186 cm, 23 years, 12 men), so with the switch on
# it is anchored at that man (cohortSizeFactors(), as metoprolol from the same
# paper is): the reference man's volume is the published one divided by
# 1.166, his clearance divided by 1.122.  With the switch off the published
# values hold for everyone.
#
# PREGNANCY
# =========
# Caffeine's half-life rises two- to threefold late in pregnancy (Knutti 1981,
# PMID 7341280, and 1982, abstracts), but no full text with a clearance was
# read, so the change is recorded (registry row, unquantified) and not
# applied; the model does not name `pregnant`.
#
# THE BAND
# ========
# None.  No therapeutic range is established for caffeine in adults (the
# therapeutic-range row), and the conventional neonatal window of 5-20 mg/L
# (caffeineNeonatal) is for apnea of prematurity.  Concentration only: no
# effect site.
# -----------------------------------------------------------------------------

# Csajka 2005, Table 3: caffeine, subjects not taking oral contraceptives
CAFFEINE_CL <- 0.083   # L/min (CL/F)
CAFFEINE_V  <- 38.6    # L (V/F)
CAFFEINE_KA <- 0.064   # /min
# Recorded and not applied (header): the fractional fall in CL/F with oral
# contraceptives, and the lag after the herbal formulation only
CAFFEINE_OC_DECREASE <- 0.54
CAFFEINE_HERBAL_LAG  <- 22.2   # min

# Lammers 2017, Table 3 (printed p. 1237), caffeine, control (overnight fast)
CAFFEINE_IV_CL <- 6.67   # L/h
CAFFEINE_IV_V  <- 50.5   # L
# Recorded and not applied (header): Lammers' oral bioavailability, and the
# 36-hour fast's factors on CL and V
CAFFEINE_IV_F          <- 0.97
CAFFEINE_FASTING_CL    <- 1.17
CAFFEINE_FASTING_V     <- 0.91
# Lammers 2017, Table 1: the 12 men's medians
CAFFEINE_IV_COHORT <- list(weight = 80, height = 186, age = 23, men = 12, women = 0)

# Mass of caffeine in one mass of caffeine and sodium benzoate injection: "250
# mg/mL (125 mg/mL Caffeine)" (American Regent's label)
CAFFEINE_PER_SODIUM_BENZOATE <- 0.5

#' Caffeine in adults, oral (Csajka 2005) and intravenous (Lammers 2017)
#'
#' One compartment for each route, each from its own fit: by mouth with
#' first-order absorption and apparent oral parameters, by vein from a joint
#' intravenous and oral fit.  Dosed as caffeine (base), or by vein as caffeine
#' citrate or caffeine and sodium benzoate; see the header of
#' \code{R/drugs_caffeine.R}.
#'
#' @inheritParams cefazolin
#' @returns a list in the shape \code{getDrugPK()} expects
#' @export
caffeine <- function(weight, height, age, sex, adjustToFFM = TRUE)
{
  size <- pkSizeFactors(weight, height, age, sex, adjustToFFM,
                        legacyVolume = 1, legacyClearance = 1)
  ivSize <- pkSizeFactors(weight, height, age, sex, adjustToFFM,
                          legacyVolume = 1, legacyClearance = 1,
                          cohort = do.call(cohortSizeFactors, CAFFEINE_IV_COHORT))

  # The oral absorption, carried by both systems so that they run on one
  # time line; the intravenous system receives no oral dose.
  oral <- list(
    ka_PO = CAFFEINE_KA,
    bioavailability_PO = 1,           # apparent parameters: F is inside them
    tlag_PO = 0
  )

  default <- c(list(
    v1  = CAFFEINE_V * size$volume,
    v2  = 1,                          # placeholders: one compartment
    v3  = 1,
    cl1 = CAFFEINE_CL * size$clearance,
    cl2 = 0,
    cl3 = 0
  ), oral)

  ivSet <- c(list(
    v1  = CAFFEINE_IV_V * ivSize$volume,
    v2  = 1,
    v3  = 1,
    cl1 = CAFFEINE_IV_CL / 60 * ivSize$clearance,
    cl2 = 0,
    cl3 = 0
  ), oral)

  events <- c(PK_EVENT_DEFAULT)
  PK <- sapply(events, function(x) list(get0(x)))

  scaled <- if (isTRUE(adjustToFFM)) ", scaled by fat-free mass" else ""
  reference <- paste0(
    "Oral: Csajka C et al., Br J Clin Pharmacol 2005;59:335-345: one compartment with ",
    "first-order absorption in 24 healthy adults (22-39 years) given oral caffeine, ",
    "CL/F 0.083 L/min, V/F 38.6 L, ka 0.064 /min (no oral contraceptives)",
    if (isTRUE(adjustToFFM)) ", scaled by fat-free mass about the 70 kg reference man" else "",
    ". https://doi.org/10.1111/j.1365-2125.2005.02254.x ",
    "Intravenous: Lammers LA et al., Clin Pharmacokinet 2017;56:1231-1244: one ",
    "compartment in 12 healthy men (50 mg IV), CL 6.67 L/h, V 50.5 L",
    if (isTRUE(adjustToFFM)) paste0(scaled, " about the cohort's 80 kg man") else "",
    ". https://doi.org/10.1007/s40262-017-0515-7 ",
    "Each route uses its own fit; their concentrations are added. Doses are caffeine ",
    "(base); caffeine citrate and caffeine and sodium benzoate are half caffeine."
  )

  list(
    PK = PK,
    routes = ROUTE_PO,
    parallelSystems = list(
      list(name = "Intravenous (Lammers 2017)", routes = ROUTE_IV,
           PK = list(default = ivSet))
    ),
    tPeak = 0,          # no effect site
    MEAC = 0,
    typical = 0,
    upperTypical = 0,
    lowerTypical = 0,
    reference = reference,
    doseProducts = c(stats::setNames(CAFFEINE_BASE_PER_CITRATE, CAFFEINE_SALT),
                     stats::setNames(CAFFEINE_PER_SODIUM_BENZOATE,
                                     CAFFEINE_SODIUM_BENZOATE_PRODUCT))
  )
}
