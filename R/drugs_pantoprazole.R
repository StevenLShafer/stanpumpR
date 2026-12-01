# -----------------------------------------------------------------------------
# Pantoprazole, intravenous and oral (Protonix): Knebel 2011
# -----------------------------------------------------------------------------
# Units: time in minutes, volumes in litres, clearances in L/min, amounts in mg
# of pantoprazole (the labels' basis: "pantoprazole sodium ... equivalent to 40
# mg of pantoprazole"; the source dosed the same labelled amounts, so doses are
# entered as labelled with no conversion), concentrations in mcg/mL of total
# pantoprazole in plasma.  Concentration only.  Drafted by Claude Code,
# 2026-11-30, at the request of Steven L. Shafer ("Keep going": the outpatient
# top-200 list of docs/library-expansion/plan.csv, rank 16).  Every number
# below was read on the archive's PDF (PMID_20484619.pdf): Table IV and
# equation 6 on the page images of PDF pages 6 and 9, the rest from the text.
#
# SOURCE
# ======
# Knebel W, Tammara B, Udata C, Comer G, Gastonguay MR, Meng X.  Population
# pharmacokinetic modeling of pantoprazole in pediatric patients from birth to
# 16 years.  J Clin Pharmacol 2011;51:333-345 (PMID 20484619; card
# papers/digests/PMID_20484619.md).  Six Wyeth trials: two single-dose
# intravenous (0.8 or 1.6 mg/kg; 22 patients aged 1-16 years) and four oral
# (delayed-release tablet or granules; 1.25 to 40 mg or 0.6 or 1.2 mg/kg; 180
# patients from birth to 16 years); 202 patients, 922 plasma concentrations;
# weight 1.57-127 kg (median 7.93), age 0.025-16 years (median 0.65); 77
# preterm (gestational age under 38 weeks); 4 CYP2C19 poor metabolisers, 165
# extensive, 33 unknown; 146 White, 38 African American.  This is the
# population analysis the Protonix labels' pediatric dosing rests on.
#
# Two compartments, first-order absorption with a lag.  Table IV, final model,
# for the reference patient (female, full term, extensive or unknown CYP2C19,
# not African American, 10 kg, intravenous or tablet):
#
#     CL   = 1.93 L/h  x (WT/10)^0.75 x AGE^1.48 / (AGE^1.48 + AG50^1.48)
#                      x 1.06 (male) x 0.0716 (CYP2C19 poor) x 1.29 (African
#                      American);  AG50 = 0.153 y, x 1.38 when preterm
#     V2   = 1.3 L     x (WT/10)          (central)
#     Q    = 0.23 L/h  x (WT/10)^0.75
#     V3   = 0.596 L   x (WT/10)          (peripheral)
#     ka   = 1.32 /h (tablet); lag 0.444 h; F1 (tablet) fixed at 1, relative
#            to intravenous
#
# AGE is in years and is not defined further; Table I's "Age, y" is postnatal
# age, and the preterm adjustment acts on AG50 rather than on the age, so it
# is read as postnatal age here.  The maturation is zero at birth, so the age
# in it is held at 0.025 years, the youngest patient studied (AGENTS.md, Age
# terms); a preterm birth is a Gestational age at birth under 38 weeks, the
# source's definition (blank is term).
#
# NOT OFFERED: the granules for oral suspension.  The source estimated their
# F at 0.295 against the tablet, which its authors attribute to infants not
# swallowing the dose (p. 344); the label's adults found the granules
# bioequivalent to the tablet in area.  The source's granule data come almost
# entirely from infants under one year, so that F belongs to how the dose was
# taken, not to the product.
#
# BODY SIZE.  Weight (allometric, 0.75 on the clearances and 1 on the volumes,
# fixed) is the source's own covariate on every clearance and volume, kept as
# fitted and evaluated at the pharmacokinetic weight with the switch on (total
# weight with it off); nothing more is applied.  The source's patients
# reached 127 kg, but few were adults, so an adult is an extrapolation by
# weight, checked against the labels below.
#
# THE TABLET'S BIOAVAILABILITY.  The source fixed the tablet's F at 1 and
# estimated one clearance from the intravenous and oral data together, so its
# clearance is partly an apparent oral clearance (p. 337).  The labels give an
# absolute bioavailability of about 77%.  The model is used as published, F =
# 1: it reproduces the tablet label's oral area exactly (below), and taking
# 0.77 on top of a clearance already partly divided by F would put the oral
# area a quarter low.  [decision] Whether to keep F = 1 as published.
#
# CYP2C19.  The source separates only poor metabolisers (four patients, three
# of them preterm infants, all under 7 months) from the rest, so of the
# Patient Profile's five phenotypes only "poor" changes the curve; the others
# are the source's extensive-or-unknown reference.  Its factor, 0.0716 (95%
# CI 0.0274-0.199), is a 14-fold fall in clearance.  The tablet label says
# pediatric poor metabolisers have "approximately 10-fold lower apparent oral
# clearance" and "greater than a 6-fold increase in AUC", and adult poor
# metabolisers a half-life of 3.5 to 10 hours, where this model gives an adult
# poor metaboliser a terminal half-life of 16.5 h.  [decision] Whether to keep
# the source's 0.0716, or take the label's tenfold.
#
# RACE.  The Race field's "Black or African American" takes the source's
# African American factor, 1.29 on clearance (95% CI 0.995-1.63, which the
# authors call indeterminate); every other category, and Not entered, is the
# source's reference.
#
# CHECKS (Protonix labels, adults, CYP2C19 extensive metabolisers; this model
# for a 70 kg woman, the source's reference sex, with the switch off)
#   * CL 8.30 L/h (8.80 for a man); the labels' total clearance 7.6-14.0 L/h;
#     the authors' own adult check, 8.3 L/h against the NDA's 8 (p. 341).
#   * Vss 13.3 L; the labels' 11.0-23.6 L.
#   * 40 mg tablet: AUC 4.81 mcg.h/mL against the label's 4.8 (range 1.4-
#     13.3); Cmax 1.84 mcg/mL at 1.3 h against 2.5 at 2.5 h.  The peak is
#     early and low: the source's absorption is children's, and an adult's
#     enteric-coated tablet leaves the stomach later.
#   * 40 mg intravenously over 15 min: Cmax 3.88 mcg/mL, AUC 4.81 against
#     5.52 +/- 1.42 and 5.4 +/- 1.5.
#   * Half-lives 0.66 and 3.4 h.  The labels give a terminal half-life of
#     about one hour; the slow phase here carries little of the area, and its
#     peripheral volume is the least precise of the source's estimates (31%
#     SE).
#
# PREGNANCY.  No pharmacokinetics of pantoprazole in pregnancy were found
# (registry row); nothing is applied with Pregnant ticked.
#
# References
# ----------
# Knebel W et al., J Clin Pharmacol 2011;51:333-345.
#   https://doi.org/10.1177/0091270010366146
# PROTONIX (pantoprazole sodium) delayed-release tablets and delayed-release
#   oral suspension, US prescribing information, Wyeth (Pfizer), NDA 020987.
# PROTONIX I.V. (pantoprazole sodium) for injection, US prescribing
#   information, Wyeth (Pfizer), NDA 020988.
# -----------------------------------------------------------------------------
PANTOPRAZOLE_CL        <- 1.93     # L/h at 10 kg, mature, female, reference
PANTOPRAZOLE_V1        <- 1.3      # L at 10 kg
PANTOPRAZOLE_Q         <- 0.23     # L/h at 10 kg
PANTOPRAZOLE_V2        <- 0.596    # L at 10 kg
PANTOPRAZOLE_WT_REF    <- 10       # kg
PANTOPRAZOLE_HILL      <- 1.48
PANTOPRAZOLE_AG50      <- 0.153    # years, full term
PANTOPRAZOLE_AG50_PRETERM <- 1.38  # AG50 multiplier, preterm
PANTOPRAZOLE_PRETERM_WEEKS <- 38   # gestational age below which a birth is preterm
PANTOPRAZOLE_MALE      <- 1.06
PANTOPRAZOLE_CYP2C19_PM <- 0.0716
PANTOPRAZOLE_BLACK     <- 1.29
PANTOPRAZOLE_KA        <- 1.32     # /h, tablet
PANTOPRAZOLE_LAG       <- 0.444    # h, tablet
PANTOPRAZOLE_MIN_AGE   <- 0.025    # years, the youngest patient in Knebel 2011

#' Pantoprazole, intravenous and oral (Knebel 2011)
#'
#' Two compartments with allometric weight, a sigmoid maturation of clearance
#' with age, and the source's sex, CYP2C19 poor metaboliser and African
#' American terms; the delayed-release tablet is absorbed at first order after
#' a lag.  See the header of \code{R/drugs_pantoprazole.R}.
#'
#' @inheritParams cefazolin
#' @param cyp2c19 CYP2C19 phenotype, one of \code{CYP2C19_VALUES}: "poor"
#'   multiplies clearance by 0.0716; the other four take the source's
#'   extensive-or-unknown reference
#' @param race the Patient Profile's Race category (\code{RACE_VALUES}): a
#'   Black or African American patient has clearance x 1.29; every other
#'   category and Not entered take the reference
#' @param gestationalAge gestational age at birth in weeks, or NULL for a
#'   term birth; under 38 weeks is preterm, which multiplies the age of half
#'   maturation by 1.38
#' @returns a list in the shape \code{getDrugPK()} expects
#' @export
pantoprazole <- function(weight, height, age, sex, adjustToFFM = TRUE,
                         cyp2c19 = CYP2C19_DEFAULT, race = RACE_DEFAULT,
                         gestationalAge = NULL)
{
  if (!(length(cyp2c19) == 1 && cyp2c19 %in% CYP2C19_VALUES))
    stop("Invalid cyp2c19 for pantoprazole: ", paste(cyp2c19, collapse = ", "))
  race <- checkRace(race)
  # postmenstrualAge() validates the gestational age; a blank one is term
  ga <- postmenstrualAge(0, gestationalAge)
  preterm <- ga < PANTOPRAZOLE_PRETERM_WEEKS

  size <- pkSizeFactors(weight, height, age, sex, adjustToFFM,
                        legacyVolume = 1, legacyClearance = 1)
  pkW <- if (isTRUE(adjustToFFM)) size$pkWeight else weight
  wCL <- (pkW / PANTOPRAZOLE_WT_REF)^0.75
  wV  <- pkW / PANTOPRAZOLE_WT_REF

  # the age term floors at the youngest patient studied (AGENTS.md, Age
  # terms); the size factors keep the patient's own age
  a <- max(age, PANTOPRAZOLE_MIN_AGE)
  ag50 <- PANTOPRAZOLE_AG50 * (if (preterm) PANTOPRAZOLE_AG50_PRETERM else 1)
  maturation <- a^PANTOPRAZOLE_HILL / (a^PANTOPRAZOLE_HILL + ag50^PANTOPRAZOLE_HILL)

  cl <- PANTOPRAZOLE_CL * wCL * maturation *
    (if (sex == SEX_MALE) PANTOPRAZOLE_MALE else 1) *
    (if (cyp2c19 == CYP2C19_POOR) PANTOPRAZOLE_CYP2C19_PM else 1) *
    (if (identical(race, RACE_BLACK)) PANTOPRAZOLE_BLACK else 1)

  default <- list(
    v1  = PANTOPRAZOLE_V1 * wV,
    v2  = PANTOPRAZOLE_V2 * wV,
    v3  = 1,
    cl1 = cl / 60,
    cl2 = PANTOPRAZOLE_Q * wCL / 60,
    cl3 = 0,
    ka_PO = PANTOPRAZOLE_KA / 60,
    bioavailability_PO = 1,      # the tablet's F, fixed at 1 by the source
    tlag_PO = PANTOPRAZOLE_LAG * 60
  )
  events <- c(PK_EVENT_DEFAULT)
  PK <- sapply(events, function(x) list(get0(x)))

  reference <- paste0(
    "Knebel W et al., J Clin Pharmacol 2011;51:333-345 (202 children from birth ",
    "to 16 years, intravenous and oral): two compartments, CL 1.93 L/h x ",
    "(WT/10)^0.75 x maturation (AG50 0.153 y, x1.38 preterm; Hill 1.48) x1.06 male ",
    "x0.0716 CYP2C19 poor x1.29 African American, V1 1.3 L and V2 0.596 L x WT/10, ",
    "Q 0.23 L/h x (WT/10)^0.75; tablet ka 1.32/h, lag 0.444 h, F 1 (fixed). ",
    "Adults by weight. Granules not offered. ",
    "https://doi.org/10.1177/0091270010366146")

  list(
    PK = PK,
    tPeak = 0,          # no concentration-effect relation is plotted
    MEAC = 0,
    typical = 0,        # no therapeutic plasma range
    upperTypical = 0,
    lowerTypical = 0,
    reference = reference
  )
}
