# -----------------------------------------------------------------------------
# Caffeine in adults: Lammers 2017's disposition, intravenous and oral
# -----------------------------------------------------------------------------
# Units: time in minutes, volumes in liters, clearances in L/min; amounts in
# mg of caffeine base, so the plotted concentration is mg/L (mcg/mL).
#
# Drafted by Claude Code, 2026-12-06, at the request of Steven L. Shafer ("Add
# oral and iv caffeine if not already there").  The library held only
# caffeineNeonatal (Lee 2002: intravenous caffeine citrate in preterm
# neonates).  This file adds caffeine for adults, by vein and by mouth: one
# systemic disposition for both routes, from a joint intravenous and oral
# fit, with the oral absorption rate from a second study.  Every number below
# was read on the PDF of its source.
#
# ONE DISPOSITION FOR EVERY ROUTE
# ===============================
# Steven L. Shafer, 2026-12-06: "the systemic disposition is preserved unless
# it causes large distortion of non intravenous routes" (AGENTS.md).  The
# first version of this file ran each route on its own fit, Csajka 2005 by
# mouth and Lammers 2017 by vein, as meloxicam's oral fit and ANJESO fit run;
# under that rule both routes now take Lammers' disposition, measured with
# intravenous data, and the oral route adds only an absorption rate and the
# bioavailability.  How far that moves the oral curve is measured below
# (THE ORAL ROUTE), and it is not judged large.
#
# THE DISPOSITION AND F (Lammers 2017)
# ====================================
# Lammers LA, Achterbergh R, van Schaik RHN, Romijn JA, Mathot RAA.  Effect
# of short-term fasting on systemic cytochrome P450-mediated drug metabolism
# in healthy subjects: a randomized, controlled, crossover study using a
# cocktail approach.  Clin Pharmacokinet 2017;56:1231-1244
# (doi 10.1007/s40262-017-0515-7; PMID_28229374.pdf in the archive, the
# source of the library's metoprolol; Table 3, printed p. 1237, read on the
# page image, the text layer scrambling it).  Twelve healthy white men
# (Table 1: median 23 years, 19-33; 186 cm; 80 kg, 68-103), nonsmokers, no
# caffeine for a day before, given caffeine 50 mg intravenously and 100 mg by
# mouth as part of a five-drug probe cocktail, after an overnight fast and
# after 36 hours of fasting; LC-MS/MS plasma (limit 50 ng/mL), sampled 2,
# 11.5, 15, 29, 41.5, 60, 90 ... minutes and to 9 hours after the
# intravenous dose, and 1 to 10 hours after the oral.  NONMEM, oral and
# intravenous fitted together; one, two and three compartments were tried
# and caffeine took one, so even with a sample at 2 minutes no distribution
# phase could be told apart.  Table 3, control:
#
#     CL 6.67 L/h (95% CI 5.32-8.02, IIV 34.6%)     V 50.5 L (44.2-56.8)
#     F  0.97 (0.87-1.07)     ka FIXED at 6 /h (not estimable)
#
# The half-life is ln 2 x 50.5 / 6.67 = 5.2 h.  36 hours of fasting raised
# CL x 1.17 and lowered V x 0.91; neither is applied.  The control is an
# overnight fast, which is the state of a patient before surgery.  The rate
# of the intravenous injection is not stated.  Caffeine is a probe of CYP1A2
# in a cocktail validated for no interaction among its drugs (Turpault et
# al., the paper's ref 9).  The doses are read as caffeine itself, as the
# paper writes them ("caffeine 50 mg"); a volume of 0.63 L/kg, total body
# water, says the same.  F is read from this joint fit, the same men as the
# disposition, not fitted to another study's exposure (AGENTS.md).
#
# THE ORAL ROUTE: Csajka 2005's ka
# ================================
# Lammers fixed ka at 6 /h, his first oral sample being at 1 hour, so his fit
# does not describe absorption.  The absorption rate is Csajka's, estimated:
# Csajka C, Haller CA, Benowitz NL, Verotta D.  Mechanistic pharmacokinetic
# modelling of ephedrine, norephedrine and caffeine in healthy subjects.
# Br J Clin Pharmacol 2005;59:335-345 (doi 10.1111/j.1365-2125.2005.02254.x;
# PMID_15752380.pdf in the archive; Table 3, printed p. 344, confirmed on the
# page image).  24 healthy adults (14 women and 10 men, 22-39 years, 52-91.5
# kg) given 175 mg of caffeine in a herbal supplement or 200 mg of
# pharmaceutical caffeine, 417 plasma samples from 30 min to 18 h, LC-MS/MS;
# one compartment, first-order absorption, no lag after the pharmaceutical
# caffeine (22.2 min after the herbal product):
#
#     ka = 0.064 /min (SE 14%, IIV 50%)
#     CL/F = 0.083 L/min (IIV 38%), x (1 - 0.54) with oral contraceptives
#     V/F  = 38.6 L (IIV 20%)
#
# Csajka's CL/F and V/F are recorded and not used.  At the reference man the
# oral curve on Lammers' disposition, with Csajka's ka and F 0.97, has 0.81
# of the area of Csajka's own oral fit (CL/F 6.13 against 4.98 L/h) and 0.86
# of its peak, at the same time (54 against 55 min).  Against Blanchard and
# Sawers' measurements (below) its oral area is 0.83 of theirs where
# Csajka's fit gave 1.14: the same size of difference, the other way, and
# well inside either study's 35-38% between-subject variability in
# clearance.  Its oral peak is 0.68 of theirs (Csajka's 0.92).
#
# WHY THE ORAL PEAK IS LOW.  It is NOT a difference between the studies'
# volumes, which is what this header said until 2026-12-24.  Blanchard and
# Sawers' companion paper of the same year (PMID 6886969, young against
# elderly men, below) prints heights, so this model can be scaled to its
# subjects, and at its young men (20.45 years, 178.0 cm, 74.36 kg) the
# model's volume is 627 mL/kg against their measured apparent Vz of 613 --
# the same volume -- while the oral peak falls just as far short (6.84
# against their 9.08 mcg/mL, 0.75, and 17 minutes late; the elderly 7.04
# against 9.28, 0.76).  A volume difference shared with an intravenous peak
# cannot produce a shortfall that survives the volumes agreeing.  Nor is
# Lammers' volume the outlier the 0.42-0.52 L/kg of the bioavailability
# paper suggested: that figure is a dose-over-mean-area clearance divided
# by a mean beta, where the companion paper averages each subject's own
# CL/lambda_z and gets 0.613 L/kg, within 3% of Lammers' 0.63.
#
# Two things cause it, and the arithmetic separates them.  Blanchard gave
# caffeine in water, absorbed far faster than Csajka's estimate: his
# companion paper fits ka 0.34 /min in the young and 0.12 /min in the
# elderly against Csajka's 0.064, though its authors call their own
# sampling too sparse to characterize it.  But absorption is not the whole
# of it, because no absorption rate reaches their peak: instantaneous
# absorption of the whole bioavailable dose into the volume in force gives
# 7.74 mcg/mL, 0.85 of their 9.08.  So of the 25% shortfall about ten
# points is the slow ka, specific to the oral route, and the rest is not
# absorption at all -- their measured F of 1.088 against this model's 0.97,
# and a comparator that is the mean of ten individually fitted,
# lag-corrected peaks rather than the peak of the mean curve, which Fig. 2
# of the bioavailability paper reads at about 9 where its Table 1 gives
# 10.0.
#
# [decision] Shafer may judge the oral peak's shortfall large; then the
# oral route would return to Csajka's own fit as a route-limited system.
# The ground for calling it small is narrower than it was: the part the ka
# causes belongs to the oral route alone and is not shared with an
# intravenous peak, which is what the superseded volume reading claimed.
# Lammers' fixed ka (6 /h) would put the oral peak at 39 min, nearer
# Blanchard's 29.8, at 0.70 of his peak; Csajka's estimate is used because
# it is an estimate.
#
# The dose basis of Csajka's 200 mg, which its Methods call "caffeine
# sulphate" and its Results "caffeine citrate", no longer enters the model:
# a rate constant does not depend on the basis.  Blanchard and Sawers settled
# it anyway: read as citrate, Csajka's own fit would put the oral area at 2.3
# times their measured one; read as caffeine, 1.14.
#
# DOSES
# =====
# By mouth as caffeine, as tablets (NoDoz, Vivarin) and beverages are
# labelled.  By vein as caffeine (mg, mg/kg, mg/hr, mg/kg/hr), as caffeine
# citrate (mg citrate, mg/kg citrate: half caffeine, the Cafcit label,
# CAFFEINE_BASE_PER_CITRATE), or as caffeine and sodium benzoate, the US
# injection for adults (mg caffeine and sodium benzoate: "250 mg/mL (125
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
#     by mouth                    AUC 3468, 0.83 of Blanchard's; Cmax 6.8
#                                 against 10.0, at 55 min against 29.8
#
# Two limits.  Five of Blanchard's ten intravenous curves, sampled every 5
# minutes during the infusion of about 390 mg, needed two compartments, so a
# distribution phase is there in some people, which Lammers' one compartment
# (a 50 mg dose, 2-minute sampling) could not separate; the first minutes
# after a large fast bolus may be higher than drawn.  And Blanchard's Table 1
# gives the mean intravenous beta as 0.00228 /min (5.1 h), where the Results
# give a harmonic mean half-life of 4.1 h, which needs 0.00282: one of the
# two is misprinted (the oral pair agree, 0.00258 and 4.5 h); the areas do
# not depend on it.
#
# caffeineNeonatal (Lee 2002, preterm neonates) is a different population,
# so the program's model selection (R/modelSelection.R) has nothing to choose
# between today.  [decision] Shafer may want the two folded into one caffeine
# group chosen by age, as the chemotherapy drugs are; caffeineNeonatal reads
# no age, and the nearest-population rule would hand a child the neonatal
# model, which is far too slow for a child.  No published model spans
# neonates to adults (PubMed, searched 2026-12-06).  At the same patient the
# two models' clearances differ 42-fold at 1.1 kg and 34-fold at 3 months,
# with Adjust weight to fat-free mass ticked.  The bridge proposed to Shafer
# on 2026-12-06 is a third, derived candidate, caffeinePediatric.  Its
# clearance would be this model's scaled clearance times a sigmoid in
# postmenstrual age (reading Gestational age at birth), fitted to the
# neonatal and infant studies whose rows in papers/pending-work.csv carry
# the drug key caffeine.  From their abstracts alone, half-maturation falls
# near 58 weeks with a Hill coefficient near 7.  He deferred it on
# 2026-12-06 ("For now I mostly need the adult model").  [decision] Four
# questions for him: (1) build it at all; (2) postmenstrual age alone, or
# with postnatal age: Charles 2008 keeps clearance rising as (PNA/12)^0.358
# at a fixed weight, with postconceptional age adding nothing beside it, and
# Engbers 2021 keeps (PNA/23)^0.505, but Engbers never fitted a
# postmenstrual-age model, and in both cohorts gestational age is narrow
# (Charles under 30 weeks, Engbers 24.0 to 28.0), which leaves postnatal and
# postmenstrual age nearly collinear, so neither paper is a test of the two
# against each other (both read in full for their cards on 2026-12-07; until
# 2026-12-14 this line said they show clearance rising after birth faster
# than postmenstrual age predicts, which neither paper tests); (3) an age
# term on volume (Lee 2002's printed volume is 0.87 L/kg at 1.1 kg, Charles
# 2008's 0.84, this model's 0.77); (4) three candidates chosen by age, or
# one continuous model for every age.
#
# WHAT IS NOT IN THE MODEL
# ========================
# - Oral contraceptives: CL/F x (1 - 0.54) in Csajka (Table 3; the Results'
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
# Lammers' fit has no size covariate, and he printed his cohort's medians
# (80 kg, 186 cm, 23 years, 12 men), so with the switch on the disposition is
# anchored at that man (cohortSizeFactors(), as metoprolol from the same
# paper is): the reference man's volume is the published one divided by
# 1.166, his clearance divided by 1.122 (43.3 L and 5.94 L/h).  With the
# switch off the published values hold for everyone (legacyVolume =
# legacyClearance = 1).  ka and F are not scaled.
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

# Lammers 2017, Table 3 (printed p. 1237), caffeine, control (overnight fast)
CAFFEINE_CL <- 6.67    # L/h
CAFFEINE_V  <- 50.5    # L
CAFFEINE_F  <- 0.97
# Lammers 2017, Table 1: the 12 men's medians
CAFFEINE_COHORT <- list(weight = 80, height = 186, age = 23, men = 12, women = 0)
# Csajka 2005, Table 3: the oral absorption rate
CAFFEINE_KA <- 0.064   # /min

# Recorded and not applied (header): Lammers' 36-hour fast on CL and V;
# Csajka's own apparent CL/F and V/F, the fall in CL/F with oral
# contraceptives, and the lag after the herbal formulation only
CAFFEINE_FASTING_CL  <- 1.17
CAFFEINE_FASTING_V   <- 0.91
CAFFEINE_CSAJKA_CL_F <- 0.083  # L/min
CAFFEINE_CSAJKA_V_F  <- 38.6   # L
CAFFEINE_OC_DECREASE <- 0.54
CAFFEINE_HERBAL_LAG  <- 22.2   # min

# Mass of caffeine in one mass of caffeine and sodium benzoate injection: "250
# mg/mL (125 mg/mL Caffeine)" (American Regent's label)
CAFFEINE_PER_SODIUM_BENZOATE <- 0.5

#' Caffeine in adults, intravenous and oral (Lammers 2017, Csajka 2005)
#'
#' One compartment: Lammers' systemic disposition and oral bioavailability
#' for every route, with Csajka's oral absorption rate.  Dosed as caffeine
#' (base), or by vein as caffeine citrate or caffeine and sodium benzoate; see
#' the header of \code{R/drugs_caffeine.R}.
#'
#' @inheritParams cefazolin
#' @returns a list in the shape \code{getDrugPK()} expects
#' @export
caffeine <- function(weight, height, age, sex, adjustToFFM = TRUE)
{
  size <- pkSizeFactors(weight, height, age, sex, adjustToFFM,
                        legacyVolume = 1, legacyClearance = 1,
                        cohort = do.call(cohortSizeFactors, CAFFEINE_COHORT))

  default <- list(
    v1  = CAFFEINE_V * size$volume,
    v2  = 1,                          # placeholders: one compartment
    v3  = 1,
    cl1 = CAFFEINE_CL / 60 * size$clearance,
    cl2 = 0,
    cl3 = 0,
    ka_PO = CAFFEINE_KA,
    bioavailability_PO = CAFFEINE_F,
    tlag_PO = 0
  )

  events <- c(PK_EVENT_DEFAULT)
  PK <- sapply(events, function(x) list(get0(x)))

  reference <- paste0(
    "Lammers LA et al., Clin Pharmacokinet 2017;56:1231-1244: one compartment in 12 ",
    "healthy men given caffeine intravenously and by mouth, CL 6.67 L/h, V 50.5 L, F 0.97",
    if (isTRUE(adjustToFFM)) ", scaled by fat-free mass about the cohort's 80 kg man" else "",
    ". https://doi.org/10.1007/s40262-017-0515-7 ",
    "Oral absorption ka 0.064 /min: Csajka C et al., Br J Clin Pharmacol ",
    "2005;59:335-345. https://doi.org/10.1111/j.1365-2125.2005.02254.x ",
    "Doses are caffeine (base); caffeine citrate and caffeine and sodium benzoate are half caffeine."
  )

  list(
    PK = PK,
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
