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
#' @return a list: `volume` and `clearance` (the multipliers), `ffm` (kg),
#'   `ffmReference` (kg), and `pkWeight`, the total body weight a model scaled on
#'   weight alone would need to produce the same volumes (70 x `volume`).
#' @keywords internal
pkSizeFactors <- function(weight, height, age, sex, adjustToFFM = TRUE,
                          legacyVolume = weight / FFM_REFERENCE_WEIGHT,
                          legacyClearance = legacyVolume, cohort = NULL,
                          pediatricSource = FALSE, routes = NULL)
{
  ffm <- ffmAlSallami(weight, height, age, sex)
  if (isTRUE(adjustToFFM)) {
    volume <- ffm / FFM_REFERENCE
    clearance <- volume^0.75
    # A child under PEDIATRIC_SCALING_AGE scaled from an adult anchor: no
    # maturation is applied here, and getDrugPK() says so
    # (R/pediatricScaling.R)
    if (!isTRUE(pediatricSource)) pediatricScalingTraceRecord(age, cohort, routes)
    if (!is.null(cohort)) {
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
#' and a woman, whose fat-free-mass factors are averaged geometrically,
#' weighted by the numbers of men and women: a 100 kg man's fat-free mass is
#' about a fifth above a 100 kg woman's, so a cohort of both is neither.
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
#'   `men`, `women` and `height` or `bmi`; given, it replaces the other
#'   arguments
#' @return a list: `volume` and `clearance`, the typical patient's factors
#' @keywords internal
cohortSizeFactors <- function(weight = NULL, age = NULL, men = NULL, women = NULL,
                              height = NULL, bmi = NULL, groups = NULL)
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
      f <- pkSizeFactors(g$weight, h, g$age, sex, TRUE)
      sums <- sums + n * c(log(f$volume), log(f$clearance))
      ageSum <- ageSum + n * g$age
      total <- total + n
    }
  }
  if (total == 0)
    stop("cohortSizeFactors() needs a cohort of at least one man or woman")
  mix <- exp(sums / total)
  # age: the cohort's typical age, read by R/pediatricScaling.R (a cohort of
  # children is not an adult anchor)
  list(volume = unname(mix[1]), clearance = unname(mix[2]), age = ageSum / total)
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
#'   without `groups`), as the drug files keep them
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
  cohortSizeFactors(groups = groups)
}
