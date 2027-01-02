# Size scaling of pharmacokinetic parameters to fat-free mass.
#
# Most of the models in the drug library were reported for a typical adult and
# scale, if at all, with total body weight.  Clearance tracks lean tissue, not
# fat, so stanpumpR scales those models to the patient's fat-free mass (FFM)
# instead.  The scaling is anchored to the FFM of the 70 kg, 170 cm reference
# male: his factors are exactly 1, so a 70 kg man still receives the model's
# published parameters, and a package insert's per-kilogram dose for him is
# unchanged.  Everyone else is scaled from there.
#
# Full write-up: docs/weight-adjustment.md

#' Fat-free mass from weight, height, age and sex
#'
#' Al-Sallami et al. (2015), *Clin Pharmacokinet* 54:1169-1178: the adult
#' fat-free mass of Janmahasatian et al. (2005) multiplied by a sex-specific
#' sigmoid maturation function of postnatal age.  The maturation term is 1 in
#' men from about 20 years, so for an adult man this is the Janmahasatian
#' formula.  In women it approaches 1 slowly (1.03 at 18 years, 1.012 at 50),
#' so an adult woman's fat-free mass is 1-3% above Janmahasatian's.  The model
#' was built on ages 3 to 29 years and adult data; below 3 years it is an
#' extrapolation.
#'
#' @param weight weight in kg
#' @param height height in cm
#' @param age age in years
#' @param sex `"male"` or `"female"`
#' @return fat-free mass in kg
#' @keywords internal
ffmAlSallami <- function(weight, height, age, sex)
{
  BMI <- weight / (height / 100)^2
  if (sex == SEX_MALE) {
    maturation <- 0.88 + (1 - 0.88) / (1 + (age / 13.4)^(-12.7))
    maturation * 9270 * weight / (6680 + 216 * BMI)
  } else {
    maturation <- 1.11 + (1 - 1.11) / (1 + (age / 7.1)^(-1.1))
    maturation * 9270 * weight / (8780 + 244 * BMI)
  }
}

# The reference patient every size-scaled model is anchored to.  Age 35 is the
# Eleveld reference age; the maturation term is 1 there to seven decimals.
FFM_REFERENCE_WEIGHT <- 70
FFM_REFERENCE_HEIGHT <- 170
FFM_REFERENCE_AGE    <- 35
FFM_REFERENCE_SEX    <- SEX_MALE
FFM_REFERENCE <- ffmAlSallami(FFM_REFERENCE_WEIGHT, FFM_REFERENCE_HEIGHT,
                              FFM_REFERENCE_AGE, FFM_REFERENCE_SEX)  # 54.48 kg

# -----------------------------------------------------------------------------
# The normal-fat-mass form (2027-01-02)
# -----------------------------------------------------------------------------
# Fat-free mass is one end of a scale.  Normal fat mass (Holford NHG, Anderson
# BJ, Eur J Pharm Sci 2017;109S:S59-S64; Equations 2 to 4 of O'Hanlon 2023,
# CPT Pharmacometrics Syst Pharmacol 12:401-412, read on the PDF) counts a
# share of the fat as well:
#
#     NFM = FFM + Ffat x (weight - FFM)
#
# Ffat is a property of the drug AND of the parameter: 0 is fat-free mass,
# 1 is total body weight, and a published estimate is usually one value for
# the clearances and another for the volumes.  The size factor is NFM over
# the reference man's NFM at the same Ffat, to the 0.75 power for a
# clearance, so the reference man's factors are exactly 1 at any Ffat.
#
# pkSizeFactors() is written in this form with Ffat = 0 as the default, which
# is the fat-free-mass scaling the library had before, bit for bit: no
# model's numbers moved when the form was introduced, and NO MODEL PASSES AN
# Ffat YET.  It is the place for a published Ffat to go when one is adopted
# for a drug whose parameters take the library's factors, which is a decision
# per drug (Steven L. Shafer's), made from a source that estimated it.
#
# Steven L. Shafer, 2027-01-02: "Build NFM form".
#
# What it does NOT do:
#   * It does not touch the models that carry their source's own normal fat
#     mass (busulfan, dexmedetomidine, acetaminophen, ibuprofen).  Those are
#     centered on their source's own standard (for dexmedetomidine,
#     acetaminophen and ibuprofen a man of 70 kg and 176 cm with 56.1 kg of
#     fat-free mass; for busulfan normal fat masses of 62 and 59 kg), not on
#     the library's reference man (170 cm, 54.5 kg), so moving them here
#     would change their numbers.
#   * It does not move pkWeight, the fat-free-mass-derived weight a model
#     with its own weight term is evaluated at.
#   * It does nothing with the switch off, which is each model's published
#     scaling.
# -----------------------------------------------------------------------------

#' Normal fat mass
#'
#' `FFM + Ffat x (weight - FFM)`: fat-free mass plus the share `ffat` of the
#' fat mass (Holford and Anderson 2017; Equation 2 of O'Hanlon 2023).  With
#' `ffat = 0` it is the fat-free mass and with `ffat = 1` the total weight.
#'
#' @param ffm fat-free mass in kg
#' @param weight weight in kg
#' @param ffat the share of fat mass that counts toward size
#' @return normal fat mass in kg
#' @keywords internal
normalFatMass <- function(ffm, weight, ffat = 0)
{
  # At Ffat = 0 this is the fat-free mass itself, not ffm + 0 x fat, so that
  # the default reproduces the scaling of before this form bit for bit
  if (ffat == 0) ffm else ffm + ffat * (weight - ffm)
}

#' The patient's normal fat mass over the reference man's
#'
#' @inheritParams normalFatMass
#' @param name the argument `ffat` came from, for the error messages
#' @return the ratio, which is the size factor for a volume
#' @noRd
normalFatMassRatio <- function(ffm, weight, ffat, name)
{
  if (!is.numeric(ffat) || length(ffat) != 1 || !is.finite(ffat))
    stop(name, " must be one finite number: the share of fat mass that counts ",
         "toward size (0 is fat-free mass, 1 is total body weight).")
  # The default is the fat-free-mass ratio exactly as it was computed before
  if (ffat == 0) return(ffm / FFM_REFERENCE)
  nfm <- normalFatMass(ffm, weight, ffat)
  reference <- normalFatMass(FFM_REFERENCE, FFM_REFERENCE_WEIGHT, ffat)
  # A negative Ffat (fat counting against size) can take a normal fat mass to
  # zero or below; no volume or clearance can be scaled by that
  if (!isTRUE(nfm > 0) || !isTRUE(reference > 0))
    stop(name, " = ", ffat, " gives a normal fat mass of ", signif(nfm, 4),
         " kg for this patient and ", signif(reference, 4),
         " kg for the reference man; both must be above 0.")
  nfm / reference
}

#' The Ffat a cohort anchor was computed with
#'
#' @param cohort the list [cohortSizeFactors()] returns
#' @param name `"ffatVolume"` or `"ffatClearance"`
#' @return the value, or 0 for a list that does not carry it
#' @noRd
cohortFfat <- function(cohort, name)
{
  value <- cohort[[name, exact = TRUE]]
  if (is.null(value)) 0 else value
}

#' Size factors for scaling a drug model's volumes and clearances
#'
#' Returns the multipliers a drug model applies to its reference (70 kg)
#' volumes and clearances.  With `adjustToFFM = TRUE` the volume factor is the
#' patient's fat-free mass over the reference male's, and the clearance factor
#' is that ratio to the 0.75 power.  With `adjustToFFM = FALSE` the factors are
#' whatever the model used before fat-free-mass scaling was introduced, which
#' the caller supplies as `legacyVolume` and `legacyClearance`, so the switch
#' reproduces the historical output exactly.
#'
#' The scaling is written in the normal-fat-mass form: each factor is the
#' patient's [normalFatMass()] over the reference male's, with `ffatVolume`
#' for the volumes and `ffatClearance` for the clearances.  Both default to
#' 0, which is fat-free mass.  A drug passes another value only where a
#' source estimated it for that drug.
#'
#' @inheritParams ffmAlSallami
#' @param adjustToFFM scale to fat-free mass (`TRUE`) or use the legacy factors
#' @param legacyVolume volume factor when `adjustToFFM` is `FALSE`; defaults to
#'   `weight / 70`.  Pass `1` for a model whose parameters never scaled.
#' @param legacyClearance clearance factor when `adjustToFFM` is `FALSE`;
#'   defaults to `legacyVolume` (fixed rate constants).  Pass
#'   `(weight / 70)^0.75` for a model that already scaled allometrically.
#' @param cohort `NULL`, or the size factors of the source cohort's typical
#'   patient from [cohortSizeFactors()], for a model whose published parameters
#'   carry no size covariate and so belong to that patient rather than to the
#'   70 kg reference man.  With `adjustToFFM = TRUE` the factors are then
#'   relative to that patient, who receives the published values; with
#'   `adjustToFFM = FALSE` it is ignored.
#' @param pediatricSource `TRUE` when the model's source population included
#'   children under 5, so that scaling a child is not an extrapolation from
#'   adults (R/pediatricScaling.R)
#' @param routes `NULL`, or the routes the parameters scaled here serve, so
#'   that the app's warning names the drug only when one of them is dosed
#' @param ffatVolume,ffatClearance the share of fat mass that counts toward
#'   size for the volumes and for the clearances (Ffat): 0, the default, is
#'   fat-free mass and 1 is total body weight.  Used only with
#'   `adjustToFFM = TRUE`.  A `cohort` must have been computed with the same
#'   two values.
#' @return a list: `volume` and `clearance` (the multipliers), `ffm` (kg),
#'   `ffmReference` (kg), and `pkWeight`, the total body weight a model scaled on
#'   weight alone would need to produce the same fat-free-mass ratio
#'   (70 x FFM / FFM of the reference male; it does not move with `ffatVolume`
#'   or `ffatClearance`).
#' @keywords internal
pkSizeFactors <- function(weight, height, age, sex, adjustToFFM = TRUE,
                          legacyVolume = weight / FFM_REFERENCE_WEIGHT,
                          legacyClearance = legacyVolume, cohort = NULL,
                          pediatricSource = FALSE, routes = NULL,
                          ffatVolume = 0, ffatClearance = 0)
{
  ffm <- ffmAlSallami(weight, height, age, sex)
  if (isTRUE(adjustToFFM)) {
    volume <- normalFatMassRatio(ffm, weight, ffatVolume, "ffatVolume")
    clearance <- normalFatMassRatio(ffm, weight, ffatClearance, "ffatClearance")^0.75
    # A child under PEDIATRIC_SCALING_AGE scaled from an adult anchor: no
    # maturation is applied here, and getDrugPK() says so
    # (R/pediatricScaling.R)
    if (!isTRUE(pediatricSource)) pediatricScalingTraceRecord(age, cohort, routes)
    if (!is.null(cohort)) {
      # The anchor is the cohort patient's factors, which are this patient's
      # only when both were computed on the same normal fat mass
      if (cohortFfat(cohort, "ffatVolume") != ffatVolume ||
          cohortFfat(cohort, "ffatClearance") != ffatClearance)
        stop("The cohort anchor was computed with ffatVolume = ",
             cohortFfat(cohort, "ffatVolume"), " and ffatClearance = ",
             cohortFfat(cohort, "ffatClearance"), ", and pkSizeFactors() was ",
             "called with ", ffatVolume, " and ", ffatClearance,
             ": pass the same values to cohortSizeFactors().")
      volume <- volume / cohort$volume
      clearance <- clearance / cohort$clearance
    }
  } else {
    volume <- legacyVolume
    clearance <- legacyClearance
  }
  list(
    volume = volume,
    clearance = clearance,
    ffm = ffm,
    ffmReference = FFM_REFERENCE,
    pkWeight = FFM_REFERENCE_WEIGHT * ffm / FFM_REFERENCE
  )
}

#' The size factors of a source cohort's typical patient
#'
#' A model whose published parameters carry no size covariate describes the
#' typical patient of the cohort it was fitted in, not the 70 kg reference man
#' (Steven L. Shafer, 2026-11-18; `docs/weight-adjustment.md`, *Anchoring at
#' the source's cohort*).  This returns that patient's factors, which
#' [pkSizeFactors()] divides out (`cohort =`), so that a patient like the
#' cohort's receives the published values.  The cohort's sexes are taken as
#' two patients of the cohort's typical weight, height (or BMI) and age, a man
#' and a woman, whose size factors are averaged geometrically, weighted by the
#' numbers of men and women: a 100 kg man's fat-free mass is about a fifth
#' above a 100 kg woman's, so a cohort of both is neither.  The factors are
#' on fat-free mass at the default `ffatVolume` and `ffatClearance` of 0, and
#' on normal fat mass otherwise ([normalFatMass()]).
#' Where a source prints its demographics by group (by sex, by dose, by
#' study), `groups` takes one such list per group and the mean runs over every
#' group's men and women, each at their own group's values.
#'
#' @param weight the cohort's typical weight, kg
#' @param age the cohort's typical age, years
#' @param men,women the numbers of men and women in the cohort
#' @param height the cohort's typical height, cm; or `NULL` with `bmi`
#' @param bmi the cohort's typical BMI, kg/m2, used for the height when no
#'   height is printed
#' @param groups `NULL`, or a list of groups, each a list with `weight`, `age`,
#'   `men`, `women` and `height` or `bmi`; given, it replaces `weight`, `age`,
#'   `men`, `women`, `height` and `bmi` (`ffatVolume` and `ffatClearance`
#'   still apply, to every group)
#' @param ffatVolume,ffatClearance the Ffat the model passes to
#'   [pkSizeFactors()], so that the cohort's patients are sized on the same
#'   normal fat mass as the patient; 0, the default, is fat-free mass
#' @return a list: `volume` and `clearance`, the typical patient's factors,
#'   `age`, the cohort's typical age, and the `ffatVolume` and `ffatClearance`
#'   they were computed with
#' @keywords internal
cohortSizeFactors <- function(weight = NULL, age = NULL, men = NULL, women = NULL,
                              height = NULL, bmi = NULL, groups = NULL,
                              ffatVolume = 0, ffatClearance = 0)
{
  if (is.null(groups))
    groups <- list(list(weight = weight, age = age, men = men, women = women,
                        height = height, bmi = bmi))
  total <- 0
  sums <- c(volume = 0, clearance = 0)
  ageSum <- 0
  # The cohort's own patients are not the patient: what they record is not a
  # child scaled from adults (R/pediatricScaling.R)
  traced <- pediatricScalingTraceRecorded()
  on.exit(.pediatricScalingTrace$child <- traced, add = TRUE)
  for (g in groups) {
    h <- g$height
    if (is.null(h)) {
      if (is.null(g$bmi)) stop("cohortSizeFactors() needs a height or a BMI")
      h <- 100 * sqrt(g$weight / g$bmi)
    }
    if (!(g$men >= 0 && g$women >= 0))
      stop("cohortSizeFactors() needs counts of men and women of 0 or more")
    for (sex in c(SEX_MALE, SEX_FEMALE)) {
      n <- if (sex == SEX_MALE) g$men else g$women
      if (n == 0) next
      f <- pkSizeFactors(g$weight, h, g$age, sex, TRUE,
                         ffatVolume = ffatVolume, ffatClearance = ffatClearance)
      sums <- sums + n * c(log(f$volume), log(f$clearance))
      ageSum <- ageSum + n * g$age
      total <- total + n
    }
  }
  if (total == 0)
    stop("cohortSizeFactors() needs a cohort of at least one man or woman")
  mix <- exp(sums / total)
  # age: the cohort's typical age, read by R/pediatricScaling.R (a cohort of
  # children is not an adult anchor).  The two Ffat are what pkSizeFactors()
  # holds its own to, since an anchor on one normal fat mass divided into a
  # patient's factor on another would give the cohort's patient something
  # other than the published value.
  list(volume = unname(mix[1]), clearance = unname(mix[2]), age = ageSum / total,
       ffatVolume = ffatVolume, ffatClearance = ffatClearance)
}

#' The size factors of one sex of a source cohort
#'
#' A parameter that carries the source's own sex term (an intercept fitted for
#' one sex, with a factor for the other) is anchored at that sex's typical
#' patient, not at the cohort's pooled one (`docs/weight-adjustment.md`,
#' *Anchoring at the source's cohort*).  Anchored at the pooled patient, the
#' fat-free-mass difference between the sexes is applied on top of the
#' source's own sex factor, which already contains it, and neither of the
#' cohort's typical patients receives the published value (Carbon's second
#' repository audit, 2026-11-19, A2-F1: fluoxetine's cohort woman 2.78 L/h
#' for the published 2.91, its man 3.86 for 3.39).
#'
#' @param cohort the arguments of [cohortSizeFactors()] as a list (with or
#'   without `groups`, and with `ffatVolume` and `ffatClearance` where the
#'   model passes them), as the drug files keep them
#' @param sex `SEX_MALE` or `SEX_FEMALE`: the patient's sex
#' @return a list: `volume` and `clearance`, the factors of the cohort's
#'   typical patient of that sex.  A cohort with none of that sex gives the
#'   factors of one patient of that sex at each group's demographics.
#' @keywords internal
cohortSexSizeFactors <- function(cohort, sex)
{
  groups <- cohort$groups
  if (is.null(groups)) groups <- list(cohort)
  male <- identical(sex, SEX_MALE)
  own <- function(g) if (male) g$men else g$women
  none <- sum(vapply(groups, own, numeric(1))) == 0
  groups <- lapply(groups, function(g) {
    n <- if (none) 1 else own(g)
    g$men <- if (male) n else 0
    g$women <- if (male) 0 else n
    g
  })
  groups <- Filter(function(g) g$men + g$women > 0, groups)
  cohortSizeFactors(groups = groups,
                    ffatVolume = cohortFfat(cohort, "ffatVolume"),
                    ffatClearance = cohortFfat(cohort, "ffatClearance"))
}
