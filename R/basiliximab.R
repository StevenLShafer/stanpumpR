# -----------------------------------------------------------------------------
# Basiliximab (Simulect): two compartments derived from the label's means
# -----------------------------------------------------------------------------
# Units: time in minutes, volumes in litres, clearances in L/min, amounts in
# mg, concentrations in mcg/mL (mg/L).  Concentration only.  Drafted by Claude
# Code, 2026-11-30, at the request of Steven L. Shafer (docs/library-expansion/
# plan.csv, Transplant); his decisions of 2026-11-30: derive the model from the
# label now; one candidate per age group the label describes, chosen by the
# program (R/modelSelection.R); the receptor-saturating 0.2 mcg/mL as the
# threshold; the azathioprine and mycophenolate interactions recorded, not
# applied.
#
# Basiliximab is a chimeric IgG1 monoclonal antibody against the IL-2
# receptor alpha chain (CD25), given as two doses for induction after kidney
# transplantation: 20 mg within 2 hours before surgery and 20 mg on day 4
# (10 mg each below 35 kg).
#
# SOURCE
# ======
# SIMULECT (basiliximab) prescribing information, Novartis, BLA 103764,
# revised 10/2026 (DailyMed setid 1af01887-b69d-444b-91ed-ebfe12784440),
# CLINICAL PHARMACOLOGY, Pharmacokinetics, read on the PDF 2026-11-30.  The
# papers behind it (Kovarik 1999, PMID 10573065; Kovarik 2001, PMID 11309548;
# Mentre 1999, PMID 10567956) are not in the archive and not on PubMed
# Central (papers/pending-work.csv); Kovarik 1999's abstract is the cross-check.
#
#                          Vss (L)      t1/2 (days)   CL (mL/h)
#     adults               8.6 +/- 4.1  7.2 +/- 3.2   41 +/- 19
#     children 1-11 y      4.8 +/- 2.1  9.5 +/- 4.5   17 +/- 6     (n = 25)
#     adolescents 12-16 y  7.8 +/- 5.1  9.1 +/- 3.9   31 +/- 19    (n = 14)
#
# and, in adults only, a peak of 7.1 +/- 5.1 mg/L after 20 mg over 30
# minutes, with Cmax and AUC proportional to the dose up to 60 mg (so the
# kinetics are linear at these doses).
#
# DERIVATION.  V1, Vss, CL and the terminal half-life close two compartments
# exactly (twoCompartmentFromTerminal(), R/prothrombinComplex.R).  The adults'
# V1 is the dose over the peak, 20 mg / 7.1 mg/L = 2.82 L (the 30-minute
# infusion loses well under 1% of a dose whose fast phase lasts hours), about
# the plasma volume, as an IgG's is.  The label prints no peak for children
# or adolescents, so their V1 takes the adults' V1/Vss ratio, 0.328 (Shafer,
# 2026-11-30, the question as put to him).  Each group is one candidate of the
# basiliximab group, chosen by age and weight.
#
# CROSS-CHECK: Kovarik 1999 (169 adult kidney recipients on ciclosporin and
# steroids, empirical Bayes means; abstract): CL 36.7 +/- 15.2 mL/h, V 8.0 L,
# half-life 7.4 days, against the label's 41 mL/h, 8.6 L and 7.2 days.
# Clearance, the one real parameter, agrees within 11%.
#
# BODY SIZE.  The label's means carry no size covariate ("no clinically
# relevant influence of body weight or gender" in adults; none of age, weight
# or BSA in children), so by the library's rule each group's values belong to
# its own typical patient and are scaled from there by fat-free mass
# (docs/weight-adjustment.md, *Anchoring at the source's cohort*, *Every
# parameter is scaled*).  The label prints no demographics, so:
#   * adults: the 70 kg reference man (BODY SIZE ANCHOR: no adult demographics
#     are printed; Kovarik 1999's abstract gives only ranges, 44-131 kg and
#     20-69 years);
#   * children 1-11 years: a 6-year-old boy and girl, each at NCD-RisC's mean
#     US height and BMI at age 6 in 1998, the year Simulect was approved (NCD
#     Risk Factor Collaboration, Lancet 2020;396:1511-24, the country files,
#     read 2026-11-30): boys 120.1 cm and BMI 16.48, girls 118.9 cm and 16.53,
#     so 23.8 and 23.4 kg;
#   * adolescents 12-16 years: a 14-year-old boy and girl, the same way: boys
#     168.0 cm and BMI 22.20, girls 160.5 cm and 22.78, so 62.7 and 58.7 kg.
# The sexes are taken as equal, none being printed.  With the switch off each
# group's printed values are used whatever the patient.
#
# THRESHOLD: 0.2 mcg/mL, the concentration above which IL-2R alpha stays
# fully bound (label, Pharmacodynamics), drawn as endCe (Shafer, 2026-11-30);
# the time until threshold is then the duration of receptor saturation, 36
# +/- 14 days on ciclosporin and steroids in adults and in children.  It is
# not a therapeutic range, and there is no band.
#
# INTERACTIONS, recorded and not applied (Shafer, 2026-11-30): adding
# azathioprine or mycophenolate mofetil to ciclosporin and steroids lowered
# clearance by 22% and 51% on average (saturation 50 and 59 days).  The model
# is the ciclosporin-and-steroids patient's.
#
# PREGNANCY: no pharmacokinetic study (inst/extdata/pregnancyRegistry.csv).
# DOSE BASIS: basiliximab, mg, as the label doses it.
#
# References
# ----------
# SIMULECT (basiliximab) prescribing information, Novartis, revised 10/2026.
# Kovarik JM et al., Transplantation 1999;68:1288-94.
#   https://doi.org/10.1097/00007890-199911150-00012
# -----------------------------------------------------------------------------

# The label's means by group: Vss (L), terminal half-life (h), CL (L/h)
BASILIXIMAB_GROUPS <- list(
  adults = list(vss = 8.6, halfLife = 7.2 * 24, cl = 0.041,
                cohort = NULL, label = "adults"),
  children = list(vss = 4.8, halfLife = 9.5 * 24, cl = 0.017,
                  cohort = list(groups = list(
                    list(weight = 23.8, height = 120.1, age = 6, men = 1, women = 0),
                    list(weight = 23.4, height = 118.9, age = 6, men = 0, women = 1))),
                  label = "children 1-11 years (n = 25)"),
  adolescents = list(vss = 7.8, halfLife = 9.1 * 24, cl = 0.031,
                     cohort = list(groups = list(
                       list(weight = 62.7, height = 168.0, age = 14, men = 1, women = 0),
                       list(weight = 58.7, height = 160.5, age = 14, men = 0, women = 1))),
                     label = "adolescents 12-16 years (n = 14)")
)
BASILIXIMAB_ADULT_V1 <- 20 / 7.1                                  # L, dose / peak
BASILIXIMAB_V1_SHARE <- BASILIXIMAB_ADULT_V1 / BASILIXIMAB_GROUPS$adults$vss

#' Basiliximab: one age group's model from the label
#'
#' @inheritParams cefazolin
#' @param group "adults", "children" or "adolescents"
#' @returns a list in the shape \code{getDrugPK()} expects
#' @keywords internal
basiliximabFromLabel <- function(weight, height, age, sex, adjustToFFM, group)
{
  g <- BASILIXIMAB_GROUPS[[group]]
  size <- pkSizeFactors(weight, height, age, sex, adjustToFFM,
                        legacyVolume = 1, legacyClearance = 1,
                        cohort = if (is.null(g$cohort)) NULL else
                          do.call(cohortSizeFactors, g$cohort))
  set <- twoCompartmentFromTerminal(g$vss * BASILIXIMAB_V1_SHARE, g$vss, g$cl, g$halfLife)
  default <- list(
    v1  = set$v1 * size$volume, v2 = set$v2 * size$volume, v3 = 1,
    cl1 = set$cl * size$clearance / 60, cl2 = set$q * size$clearance / 60, cl3 = 0
  )
  events <- c(PK_EVENT_DEFAULT)
  PK <- sapply(events, function(x) list(get0(x)))

  reference <- paste0(
    "Simulect label (kidney transplantation, ", g$label, "): two compartments ",
    "derived from the means Vss ", g$vss, " L, terminal half-life ",
    signif(g$halfLife / 24, 2), " days and CL ", g$cl * 1000, " mL/h, with V1 ",
    signif(set$v1, 3), " L (",
    if (group == "adults") "20 mg over the 7.1 mg/L peak" else "the adults' V1/Vss ratio",
    "): V2 ", signif(set$v2, 3), " L, Q ", signif(set$q * 1000, 3), " mL/h; ",
    "scaled by fat-free mass from ",
    if (is.null(g$cohort)) "the 70 kg reference man" else "the group's typical patient",
    ". Threshold 0.2 mcg/mL, CD25 saturation. Plasma, concentration only.")

  list(
    PK = PK, tPeak = 0, MEAC = 0,
    typical = 0, upperTypical = 0, lowerTypical = 0,
    reference = reference
  )
}
