# The route of a dose is not stored separately: it is a word in its Units
# string ("mg PO", "mg/kg IM", "mg IN", "mg RA", "mg SC").  Units with no route word (bolus and
# infusion units, the TCI targets, the gases' L/min and %) are intravenous, or
# for the gases, treated with them.
#
# The route is matched as a whole word anywhere after the first, not only as
# the last word, so that a unit carrying a further qualifier after the route
# (a dosing frequency, "mg PO bid") still reads as its route.

#' Route of administration implied by dose units
#'
#' @param units Character vector of dose units, as in the dose table.
#' @returns Character vector the same length as `units`: one of `DOSE_ROUTES`
#'   (`"IV"`, `"PO"`, `"SL"`, `"IM"`, `"IN"`, `"RA"`, `"SC"`).
#' @noRd
doseRoute <- function(units) {
  units <- as.character(units)
  route <- rep(ROUTE_IV, length(units))
  for (r in setdiff(DOSE_ROUTES, ROUTE_IV)) {
    route[grepl(paste0(" ", r, "( |$)"), units)] <- r
  }
  route
}

#' Oral formulation named by dose units
#'
#' The word after "PO" in a formulation unit ("mg PO liquid", "mg/kg PO tablet
#' bid"); see `ORAL_FORMULATIONS`.
#'
#' @param units Character vector of dose units, as in the dose table.
#' @returns Character vector the same length as `units`: the formulation, or
#'   NA for a unit that names none.
#' @noRd
doseFormulation <- function(units) {
  units <- as.character(units)
  formulation <- rep(NA_character_, length(units))
  for (f in ORAL_FORMULATIONS) {
    formulation[grepl(paste0(" ", ROUTE_PO, " ", f, "( |$)"), units)] <- f
  }
  formulation
}

#' Product named by dose units
#'
#' A drug given as more than one product, each with its own conversion to
#' what is plotted, names the product as a word of the unit after the mass
#' ("g chloride", "mg/min gluconate": intravenous calcium, `calciumUnits`).
#' The word is matched as a whole word anywhere after the first, so a route
#' or frequency may follow it.
#'
#' @param units Character vector of dose units, as in the dose table.
#' @param products Character vector of the product words to look for.
#' @returns Character vector the same length as `units`: the product each
#'   unit names, or NA for a unit that names none.  A unit naming two is an
#'   error.
#' @noRd
doseProduct <- function(units, products) {
  units <- as.character(units)
  product <- rep(NA_character_, length(units))
  for (p in products) {
    hit <- grepl(paste0(" ", p, "( |$)"), units)
    twice <- hit & !is.na(product)
    if (any(twice))
      stop("Dose unit names two products: ", paste(unique(units[twice]), collapse = ", "))
    product[hit] <- p
  }
  product
}

#' Mass of the plotted drug per mass of the product a dose unit names
#'
#' A drug given as a salt or prodrug that the plot does not show
#' (aminophylline for theophylline) declares a `doseProducts` block: a named
#' numeric vector, the mass of the plotted drug in one unit mass of each
#' product, keyed by the product word its units carry (`doseProduct()`).
#'
#' @param units Character vector of dose units.
#' @param products The drug's `doseProducts` block, or NULL.
#' @returns Numeric vector the length of `units`: the factor for each dose,
#'   1 for a unit naming no product.
#' @noRd
doseProductFactor <- function(units, products) {
  f <- rep(1, length(units))
  if (length(products) == 0) return(f)
  p <- doseProduct(units, names(products))
  hit <- !is.na(p)
  f[hit] <- unname(products[p[hit]])
  f
}

#' Doses in units of potency, as micrograms of a drug plotted by mass
#'
#' A potency-defined peptide plotted by mass (oxytocin: dosed in USP units,
#' measured by LC/MS in ng/mL) declares `unitPotency`, the micrograms in one
#' unit.  Its unit doses ("U", "U/min", "U/hr", "U/kg/min", "U/kg/hr") and
#' milliunit rates ("mU/min") become the same quantity in micrograms ("mcg",
#' "mcg/min", ...), so the rest of the pipeline reads ordinary mass units.
#' Every other unit is returned unchanged.
#'
#' @param dose Numeric vector of doses.
#' @param units Character vector of their units.
#' @param mcgPerUnit Micrograms in one unit, or NULL for a drug with none.
#' @returns A list: `Dose` and `Units`, converted.
#' @noRd
potencyToMass <- function(dose, units, mcgPerUnit) {
  units <- as.character(units)
  if (is.null(mcgPerUnit)) return(list(Dose = dose, Units = units))
  whole <- grepl("^U(/|$)", units)
  milli <- grepl("^mU(/|$)", units)
  if (!any(whole | milli)) return(list(Dose = dose, Units = units))
  dose <- suppressWarnings(as.numeric(dose))
  dose[whole] <- dose[whole] * mcgPerUnit
  dose[milli] <- dose[milli] * mcgPerUnit / 1000
  units[whole] <- sub("^U", "mcg", units[whole])
  units[milli] <- sub("^mU", "mcg", units[milli])
  list(Dose = dose, Units = units)
}

#' Drop the product word from dose units
#'
#' After simCpCe() has converted a dose naming a product (`doseProducts`) to
#' the plotted drug's mass, the unit loses the product word ("mg PO sulfate"
#' becomes "mg PO", "mg/kg citrate" "mg/kg"), so the rest of the pipeline
#' classifies it as an ordinary unit of the drug itself.
#'
#' @param units Character vector of dose units.
#' @param products Character vector of product words.
#' @returns `units` with the product word removed.
#' @noRd
stripDoseProduct <- function(units, products) {
  units <- as.character(units)
  for (p in products) units <- sub(paste0(" ", p, "( |$)"), "\\1", units)
  units
}

#' Is a dose unit an input rate rather than an amount?
#'
#' A rate -- mass per minute, hour or day, with or without per kg -- sets a
#' running input from its time until the next rate row for the drug, whatever
#' its route: the intravenous infusions ("mg/hr", "mcg/kg/min") and the
#' constant-rate oral input ("mg/day PO", `poRateUnits`).  Matched on the
#' "/min", "/hr" or "/day" word, so that a route or other qualifier may follow
#' it.  Every unit offered before the oral rate arrived classifies exactly as
#' the substring tests simCpCe() used ("min" or "hr" anywhere) did, which
#' test-routes.R checks unit by unit.  (Claude Code, 2026-10-07, at the
#' request of Steven L. Shafer.)
#'
#' @param units Character vector of dose units, as in the dose table.
#' @returns Logical vector the same length as `units`.
#' @noRd
isRateUnit <- function(units) {
  grepl("/(min|hr|day)( |$)", as.character(units))
}

#' Order a drug's units by route, keeping the order within each route
#'
#' @param units Character vector of one drug's units.
#' @returns `units`, reordered IV, PO, IM, IN, RA.
#' @noRd
groupUnitsByRoute <- function(units) {
  units[order(match(doseRoute(units), DOSE_ROUTES))]
}

#' The dose a power-form saturation sees: held within its `doseRange`
#' @param doseMg oral doses in mg
#' @param saturation an `oralSaturation` block of the power form
#' @returns the doses, held within `doseRange` when the block has one
#' @keywords internal
oralSaturationPowerDose <- function(doseMg, saturation)
{
  r <- saturation$doseRange
  if (is.null(r)) doseMg else pmin(pmax(doseMg, r[1]), r[2])
}

#' Fraction of an oral dose absorbed when it depends on the size of the dose
#'
#' Some drugs are absorbed by a carrier that saturates, so the fraction of an
#' oral dose that reaches the circulation falls as the dose rises.  Gabapentin,
#' carried by the L-amino acid transporter, is the case in the library.  Such a
#' drug returns an `oralSaturation` block, and every oral dose is scaled by
#'
#'     1 - Imax * D / (ID50 + D)
#'
#' with D the dose in mg per administration.  That is the inhibitory Emax form
#' of Tran et al. (J Pharmacokinet Pharmacodyn 2017;44:567-579) and contains
#' the hyperbolic Dmax / (D50 + D) as the case Imax = 1.  An optional `hill`
#' makes it sigmoid, 1 - Imax D^hill / (ID50^hill + D^hill) (suzetrigine's
#' hill of 5, FDA review of NDA 219209).  The drug's
#' `bioavailability_PO` stays the fraction absorbed in the limit of a small
#' dose; the product of the two is the bioavailability of a given dose.
#'
#' Two further forms are declared with a `form` field (the one above is
#' `form = "saturable"`, the default when the field is absent):
#'
#' * `form = "rising"`, `list(form, D50)`: the fraction is D / (D50 + D), so
#'   bioavailability RISES with the dose towards `bioavailability_PO`, which is
#'   then its maximum.  Sertraline (Alhadab and Brundage 2020, whose single-dose
#'   F(D) is 0.639 D / (15.5 + D)).
#' * `form = "power"`, `list(form, exponent, Dref)`: the fraction is
#'   (D / Dref)^exponent, 1 at the reference dose.  This is how an empirical
#'   power of the dose on apparent clearance, CL/F x (D / Dref)^-exponent, is
#'   carried by a linear engine: the steady-state exposure D / CL(D) is the
#'   same as that of the scaled dose on the reference clearance.  Paroxetine
#'   (Kim 2015).  The fraction may exceed 1 above Dref; it is an exposure
#'   scale on apparent parameters, not a physical bioavailability.  An
#'   optional `doseRange = c(min, max)` holds the dose the power sees within
#'   the doses the source studied (nirmatrelvir, Chan 2023: 75 to 750 mg),
#'   so a negative exponent does not grow without bound at a small dose.
#' * `form = "reduction"`, `list(form, I50, D0, D50, exponent)`: the fraction
#'   is 1 at and below the anchor dose D0 and falls as a power of the dose
#'   above it, 1 - I50 x ((D - D0) / (D50 - D0))^exponent, so that it is
#'   1 - I50 at D50, and is HELD at 1 - I50 above D50: the source fitted
#'   doses up to D50, and the power would otherwise fall through zero (at
#'   about 2.7 times D50), so that a large dose simulated as no drug at all.
#'   The stage 2 relative bioavailability of apixaban (Cirincione 2018:
#'   anchored at 2.5 mg, I50 the fall at 50 mg).
#' * `form = "exponential"`, `list(form, Fmin, Fmax, D50)`: the fraction is
#'   Fmin + (Fmax - Fmin) exp(-ln 2 D / D50), falling from Fmax at a small
#'   dose towards Fmin, halfway at D50.  Rivaroxaban (Willmann 2018, relative
#'   to a 10 mg dose, at which it is 0.998).  It may exceed 1: relative, not
#'   absolute, bioavailability.
#' * `form = "step"`, `list(form, breaks, fractions)`: the fraction is constant
#'   within bands of dose size, `fractions[1]` below `breaks[1]` and one more
#'   per break, each band including its lower break, except that the last band
#'   starts ABOVE the last break.  With two breaks that is the "<30 mg",
#'   "30-120 mg" and ">120 mg" of doravirine's relative bioavailability
#'   (Vaddady 2020, Supplemental Table 1).  It may exceed 1: relative, not
#'   absolute, bioavailability.
#'
#' Each dose is scaled once, by its own size, and is then an independent input
#' to the linear engines, so superposition still holds.  What this cannot
#' represent is dependence shared between doses: two doses taken together are
#' scaled separately, not as their sum, and overlapping absorption from doses
#' close in time does not compete.
#'
#' @param doseMg oral doses in mg per administration
#' @param saturation the drug's `oralSaturation` block, or NULL for none
#' @returns the fraction of each dose absorbed, relative to `bioavailability_PO`
#' @keywords internal
oralSaturationFraction <- function(doseMg, saturation)
{
  if (is.null(saturation)) return(rep(1, length(doseMg)))
  switch(oralSaturationForm(saturation),
    saturable = if (is.null(saturation$hill))
      1 - saturation$Imax * doseMg / (saturation$ID50 + doseMg) else
      1 - saturation$Imax * doseMg^saturation$hill /
        (saturation$ID50^saturation$hill + doseMg^saturation$hill),
    rising    = doseMg / (saturation$D50 + doseMg),
    # A negative exponent is infinite at a dose of 0 (opicapone's -0.225), and
    # 0 x Inf is NaN, which stopped the simulation of a scheduled dose of 0;
    # nothing is absorbed either way, so the fraction is 1 there.  A positive
    # exponent (paroxetine's 0.363) keeps the formula, which is 0 at a dose
    # of 0.
    power     = ifelse(doseMg > 0 | saturation$exponent > 0,
                       (oralSaturationPowerDose(doseMg, saturation) /
                          saturation$Dref)^saturation$exponent, 1),
    reduction = 1 - saturation$I50 *
      (pmin(pmax(doseMg - saturation$D0, 0), saturation$D50 - saturation$D0) /
         (saturation$D50 - saturation$D0))^saturation$exponent,
    exponential = saturation$Fmin + (saturation$Fmax - saturation$Fmin) *
      exp(-log(2) * doseMg / saturation$D50),
    # A straight line through 1 at Dref, held at its ends to the doses the
    # source studied (lumefantrine, Ding 2026: "not suitable for
    # extrapolation beyond the dose range studied here").
    linear    = 1 + saturation$slope *
      (pmin(pmax(doseMg, saturation$Dmin), saturation$Dmax) - saturation$Dref),
    step      = oralSaturationStep(doseMg, saturation$breaks, saturation$fractions)
  )
}

#' The fraction of the `step` form: the band each dose falls in
#' @keywords internal
oralSaturationStep <- function(doseMg, breaks, fractions)
{
  n <- length(breaks)
  band <- findInterval(doseMg, breaks) + 1L
  # the last band starts above the last break, not at it
  band[band == n + 1L & doseMg == breaks[n]] <- n
  fractions[band]
}

#' The form of an `oralSaturation` block: "saturable" unless it says otherwise
#' @keywords internal
oralSaturationForm <- function(saturation)
{
  if (is.null(saturation$form)) ORAL_SATURATION_SATURABLE else saturation$form
}

ORAL_SATURATION_SATURABLE <- "saturable"
ORAL_SATURATION_RISING    <- "rising"
ORAL_SATURATION_POWER     <- "power"
ORAL_SATURATION_REDUCTION <- "reduction"
ORAL_SATURATION_EXPONENTIAL <- "exponential"
ORAL_SATURATION_LINEAR <- "linear"
ORAL_SATURATION_STEP <- "step"
ORAL_SATURATION_FORMS <- c(ORAL_SATURATION_SATURABLE, ORAL_SATURATION_RISING,
                           ORAL_SATURATION_POWER, ORAL_SATURATION_REDUCTION,
                           ORAL_SATURATION_EXPONENTIAL, ORAL_SATURATION_LINEAR,
                           ORAL_SATURATION_STEP)

#' Check a drug model's dose-dependent absorption block
#'
#' The same check serves the oral block (`oralSaturation`: gabapentin,
#' sertraline, paroxetine) and the sublingual one (`sublingualSaturation`,
#' buprenorphine), which take the same forms and are applied by the same
#' `oralSaturationFraction()`.
#'
#' @param saturation the block a drug model returned, or NULL
#' @param drug the drug's name, for the error message
#' @param block the block's name, for the error message
#' @returns `saturation`, unchanged, if it is valid; otherwise an error
#' @keywords internal
validateOralSaturation <- function(saturation, drug, block = "oralSaturation")
{
  if (is.null(saturation)) return(NULL)
  if (!is.list(saturation) ||
      !isTRUE(oralSaturationForm(saturation) %in% ORAL_SATURATION_FORMS))
    stop("Invalid ", block, " for ", drug, ": form must be one of ",
         paste(ORAL_SATURATION_FORMS, collapse = ", "), ".")
  form <- oralSaturationForm(saturation)
  if (form == ORAL_SATURATION_SATURABLE) {
    ok <- is_valid_number(saturation$Imax, 0, 1) &&
      is_valid_number(saturation$ID50) && saturation$ID50 > 0 &&
      (is.null(saturation$hill) ||
         (is_valid_number(saturation$hill) && saturation$hill > 0))
    # Imax above 1 would make the fraction absorbed negative at large doses.
    if (!ok)
      stop("Invalid ", block, " for ", drug, ": needs Imax between 0 and 1 ",
           "and a positive ID50 in mg.")
  } else if (form == ORAL_SATURATION_RISING) {
    if (!(is_valid_number(saturation$D50) && saturation$D50 > 0))
      stop("Invalid ", block, " for ", drug, ": the rising form needs a ",
           "positive D50 in mg.")
  } else if (form == ORAL_SATURATION_POWER) {
    r <- saturation$doseRange
    ok <- is_valid_number(saturation$exponent) &&
      is_valid_number(saturation$Dref) && saturation$Dref > 0 &&
      (is.null(r) || (length(r) == 2 && all(vapply(r, is_valid_number, logical(1))) &&
                        r[1] > 0 && r[2] >= r[1]))
    if (!ok)
      stop("Invalid ", block, " for ", drug, ": the power form needs an ",
           "exponent and a positive reference dose Dref in mg.")
  } else if (form == ORAL_SATURATION_REDUCTION) {
    ok <- is_valid_number(saturation$I50, 0, 1) &&
      is_valid_number(saturation$exponent) && saturation$exponent > 0 &&
      is_valid_number(saturation$D0, 0, Inf) &&
      is_valid_number(saturation$D50) && saturation$D50 > saturation$D0
    if (!ok)
      stop("Invalid ", block, " for ", drug, ": the reduction form needs I50 ",
           "between 0 and 1, a positive exponent, and doses D0 >= 0 and D50 > D0 in mg.")
  } else if (form == ORAL_SATURATION_LINEAR) {
    ok <- is_valid_number(saturation$slope) &&
      is_valid_number(saturation$Dref) && saturation$Dref > 0 &&
      is_valid_number(saturation$Dmin, 0, Inf) &&
      is_valid_number(saturation$Dmax) && saturation$Dmax > saturation$Dmin
    # The fraction must stay positive over the whole held range.
    if (ok)
      ok <- all(1 + saturation$slope *
                  (c(saturation$Dmin, saturation$Dmax) - saturation$Dref) > 0)
    if (!ok)
      stop("Invalid ", block, " for ", drug, ": the linear form needs a ",
           "slope per mg, a positive reference dose Dref and doses ",
           "0 <= Dmin < Dmax in mg over which the fraction stays positive.")
  } else if (form == ORAL_SATURATION_STEP) {
    b <- saturation$breaks; f <- saturation$fractions
    ok <- is.numeric(b) && length(b) >= 1 && all(is.finite(b)) && all(b > 0) &&
      !is.unsorted(b, strictly = TRUE) &&
      is.numeric(f) && length(f) == length(b) + 1 && all(is.finite(f)) && all(f > 0)
    if (!ok)
      stop("Invalid ", block, " for ", drug, ": the step form needs increasing ",
           "positive breaks in mg and one positive fraction more than breaks.")
  } else {
    ok <- is_valid_number(saturation$Fmin, 0, Inf) &&
      is_valid_number(saturation$Fmax, 0, Inf) &&
      is_valid_number(saturation$D50) && saturation$D50 > 0
    if (!ok)
      stop("Invalid ", block, " for ", drug, ": the exponential form needs ",
           "Fmin and Fmax >= 0 and a positive D50 in mg.")
  }
  saturation
}
