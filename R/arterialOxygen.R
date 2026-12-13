# -----------------------------------------------------------------------------
# Arterial oxygen, and the hypoxaemia of an endobronchial tube
# -----------------------------------------------------------------------------
# Steven L. Shafer, 2026-11-19: "Arterial oxygen should be modeled when there
# is an endobronchial intubation.  Roughly 50% of the blood is shunted
# (initially) through the non-ventilated lung.  The ventilated lung gets twice
# as much air.  Because CO2 is freely soluble in blood, doubling the
# ventilation to the ventilated lung mostly compensates for the lack of
# ventilation in the lung that isn't ventilated.  However, that doesn't apply
# to oxygen because it is poorly soluble in blood (which is why we have red
# blood cells).  Doubling the ventilation in the ventilated lung adds a tiny
# amount of oxygen on that side, but nowhere nearly enough to compensate for
# the shunt fraction in the non-ventilated lung.  Hypoxia will necessarily
# result."  Drafted by Claude Code the same day.
#
# THE GAS ENGINE carries oxygen as gas only: the alveolar oxygen tension, a
# constant consumption VO2 drawn from the alveoli (R/advanceClosedFormGas.R,
# (4)).  That is unchanged.  What this file adds is the BLOOD, read off the
# engine's alveolar oxygen at each time:
#
#   * blood leaving the ventilated alveoli (end-capillary) is at the alveolar
#     oxygen tension PAO2, with content
#         Cc'O2 = 1.34 Hb S(PAO2) + d PAO2              (mL O2/dL)
#     S() the haemoglobin saturation, since 2026-11-29 Dash, Korman and
#     Bassingthwaighte 2016's curve at the blood's own temperature, pH and
#     carbon dioxide (below; until then Severinghaus 1979's equation 1,
#     J Appl Physiol 46:599, PMID 35496, the standard curve at 37 C and pH
#     7.4), 1.34 mL O2 per g of haemoglobin, and d the dissolved oxygen,
#     0.00263 mL/dL/mmHg (oxygenDissolved(); 0.003 until then);
#   * the shunt, the share s of cardiac output through the unventilated lung
#     (gasShunt(), R/endobronchial.R: 0.5 with an endobronchial tube), leaves
#     at the mixed venous content CvO2;
#   * arterial blood is their mixture, CaO2 = (1 - s) Cc'O2 + s CvO2, and
#     the tissues take VO2 from it, CvO2 = CaO2 - VO2 / Q (Fick).  Solving the
#     two together,
#         CaO2 = Cc'O2 - (s / (1 - s)) VO2 / Q
#     (VO2 in mL/min, Q in dL/min), so the shunt subtracts its share of the
#     whole body's oxygen use from what the ventilated lung loads.  That is
#     the steady state; since 2026-12-02 the shunted blood is the venous
#     pool's own content (THE OXYGEN STORED IN VENOUS BLOOD, below), so blood's
#     oxygen store is followed and a step reaches the arterial blood through
#     it.
#   * PaO2 is the tension whose content is CaO2 (inverted numerically), and
#     SaO2 its saturation.  With no shunt, CaO2 = Cc'O2 and PaO2 = PAO2 to
#     the last digit.
#
# That is the arithmetic of Shafer's sentence: doubling the ventilated lung's
# ventilation raises its PAO2, but haemoglobin leaving it is already nearly
# saturated, so its content barely rises (the 0.0026 mL/dL/mmHg of dissolved
# oxygen is all that more ventilation buys), while the shunted half arrives
# at mixed venous content.  Carbon dioxide's content rises nearly in
# proportion to its tension (R/gasCarbonDioxide.R, which carries it since
# 2026-11-29), and its compensation is the reason the patient is hypoxaemic
# but not hypercapnic.
#
# THE HAEMOGLOBIN is the Physiology panel's Haemoglobin slider, shown with
# the endobronchial box when it is ticked (Shafer, 2026-11-19), kept in the
# gas body as `haemoglobin` and recorded by a physiology event.
#
# MASS BALANCE.  The oxygen the ventilated lung loads into its blood,
# (1 - s) Q (Cc'O2 - CvO2), equals VO2 exactly by the two equations above,
# the same VO2 the gas engine draws from the alveoli, so the gas and the
# blood agree; the alveolar oxygen itself is the engine's balance of the
# inspired oxygen, the alveolar ventilation (after dead space) and VO2
# (245 mL/min at 70 kg, in proportion to the cardiac output, getGasBody()).
#
# NOT MODELLED.  Hypoxic pulmonary vasoconstriction, which over minutes
# diverts blood from the unventilated lung, so the shunt falls from about
# half (Shafer: "initially").  (Until 2026-12-02 oxygen in blood did not feed
# back into the gas engine, whose oxygen uptake stayed VO2; the venous pool,
# below, now gives the lungs what the blood takes up.  Until 2026-11-29 the dissociation
# curve's shift with temperature, pH and carbon dioxide was not modelled
# either: it is now, below.)
# -----------------------------------------------------------------------------

#' Haemoglobin used for arterial oxygen content, g/dL: the default of the
#' Haemoglobin slider, a normal adult man
#'
#' The slider (Shafer, 2026-11-19), shown with the endobronchial box when it
#' is ticked, because with a 50% shunt the haemoglobin moves the arterial
#' saturation from 68% at 7 g/dL to 87% at 17 g/dL on pure oxygen, and from
#' 48% to 77% on air: the shunt's oxygen debt, VO2/Q, is the same number of
#' mL/dL whatever the haemoglobin, and a larger share of a smaller capacity.
#' Without a shunt it changes nothing the panel shows.
#' @keywords internal
ARTERIAL_OXYGEN_HAEMOGLOBIN <- 15

#' The Haemoglobin slider's range and step, g/dL
#' @keywords internal
HAEMOGLOBIN_MIN <- 4
#' @rdname HAEMOGLOBIN_MIN
#' @keywords internal
HAEMOGLOBIN_MAX <- 20
#' @rdname HAEMOGLOBIN_MIN
#' @keywords internal
HAEMOGLOBIN_STEP <- 0.5

#' A haemoglobin, checked
#' @param x g/dL, or NULL for the default
#' @returns the value; an error outside HAEMOGLOBIN_MIN to HAEMOGLOBIN_MAX
#' @keywords internal
checkHaemoglobin <- function(x)
{
  if (is.null(x)) return(ARTERIAL_OXYGEN_HAEMOGLOBIN)
  if (!is.numeric(x) || length(x) != 1 || !is.finite(x) || x < HAEMOGLOBIN_MIN ||
      x > HAEMOGLOBIN_MAX)
    stop("Invalid haemoglobin: ", format(x), " (", HAEMOGLOBIN_MIN, " to ", HAEMOGLOBIN_MAX, " g/dL)")
  unname(x)
}

#' The Haemoglobin slider, read: the default unless a readable value in range
#' @keywords internal
haemoglobinFromInput <- function(value)
{
  if (!is.numeric(value) || length(value) != 1 || !is.finite(value))
    return(ARTERIAL_OXYGEN_HAEMOGLOBIN)
  max(HAEMOGLOBIN_MIN, min(HAEMOGLOBIN_MAX, value))
}

#' Oxygen carried per gram of haemoglobin, mL O2/g (Hufner's number as used
#' clinically)
#'
#' Kept at the clinical 1.34 with Dash's curve (Shafer, 2026-11-28, point 8
#' of the mathematics): Dash's own capacity is four oxygens per haemoglobin,
#' 1.39 mL/g, and 1.34 allows for the haemoglobin that carries none.
#' @keywords internal
OXYGEN_HUFNER <- 1.34

# ---- The dissociation curve: Dash, Korman and Bassingthwaighte 2016 ----------
#
# The seventh piece of the gas engine expansion (docs/gas-engine-expansion.md;
# the mathematics, docs/gas-engine-expansion-mathematics.md, section 8).
# Until 2026-11-29 the saturation was Severinghaus 1979's equation 1, the
# standard curve at 37 C and pH 7.4 whatever the patient's temperature, pH
# and carbon dioxide (kept as oxygenSaturationSeveringhaus(), for the test
# that holds the two together at standard conditions).  Dash, Korman and
# Bassingthwaighte's curve (Eur J Appl Physiol 2016;116:97-113, PMID
# 26298270; equations 6, 9a to 9d, 10 and 11 confirmed on the page image,
# printed pages 101 and 102) is a Hill curve whose P50 moves with all three:
#
#   S    = (PO2 / P50)^n / (1 + (PO2 / P50)^n)                       eq 6
#   n    = 2.82 - 1.20 x 10^(-PO2 / 29.25)                           eq 11
#   P50  = 26.8 (P50_pH / 26.8) (P50_CO2 / 26.8) (P50_T / 26.8)      eq 10
#   P50_pH  = 26.8 - 25.535 x + 10.646 x^2 - 1.764 x^3               eq 9a
#             x = pH_rbc - 7.24 = 0.795 (pH - 7.4)
#   P50_CO2 = 26.8 + 0.1273 (PCO2 - 40) + 1.083e-4 (PCO2 - 40)^2     eq 9b
#   P50_T   = 26.8 + 1.435 (T - 37) + 0.04163 (T - 37)^2
#             + 6.86e-4 (T - 37)^3                                   eq 9d
#
# with 2,3-DPG at its standard value (equation 9c's term is then 26.8).  The
# pH of equation 9a is the red cell's, 0.795 pH + 1.357, 7.24 at a plasma pH
# of 7.4 (settled on the sources, 2026-11-28: the mathematics, section 8.2).
# P50 is 26.8 mmHg at 37 C, 20.6 at 32 C and 16.8 at 28 C.
#
# The curve is evaluated IN VIVO: at the body's temperature, with the pH and
# the carbon dioxide tension the arterial blood has there
# (gasCarbonDioxide()'s pHinVivo and PaCO2inVivo).  One curve serves the
# end-capillary and the arterial blood: the end-capillary blood's own, a
# little less carbon dioxide and a little more alkaline, is not told apart.
#
# DISSOLVED OXYGEN is Dash and Bassingthwaighte 2010's (Ann Biomed Eng
# 38:1683, equations 10a and A.1, Table 1 and Appendix A read on the page
# image): the solubility in plasma water, [1.37 - 0.0137 (T - 37) + 0.00058
# (T - 37)^2] x 1e-6 / 0.94 M/mmHg, times the blood's water fraction,
# (1 - Hct) 0.94 + Hct 0.65, times 22.256 L of oxygen per mole: 0.00263
# mL/dL/mmHg at 37 C and a haematocrit of 45% (their 0.26 mL/dL at 100 mmHg),
# where 0.003 stood without a source.  The haematocrit is three times the
# haemoglobin (gasHaematocrit()).
#
# WHAT IS REPORTED.  PaO2 and SaO2 are in vivo, at the body's temperature,
# as the alveolar oxygen beside them is.  PaO2at37 is what a blood gas
# machine reads from the same blood warmed to 37 C (alpha-stat): the tension
# at which the 37 C curve, at the pH and the carbon dioxide read at 37 C,
# holds the same content.  The two are equal at 37 C.  Which of them the app
# shows is the display's business (piece 8).

#' Dash's standard P50 and the fractions of water (Dash and Bassingthwaighte
#' 2010, Table 1)
#' @keywords internal
OXYGEN_P50_STANDARD <- 26.8
#' @rdname OXYGEN_P50_STANDARD
#' @keywords internal
OXYGEN_WATER_FRACTION <- c(plasma = 0.94, redCell = 0.65)
#' @rdname OXYGEN_P50_STANDARD
#' @keywords internal
OXYGEN_MOLAR_VOLUME <- 22.256

#' P50 of haemoglobin for oxygen, mmHg (Dash 2016, equations 9a, 9b, 9d, 10)
#' @param pH plasma pH
#' @param pco2 carbon dioxide tension, mmHg
#' @param temperature C
#' @returns mmHg: 26.8 at pH 7.4, 40 mmHg and 37 C
#' @keywords internal
oxygenP50 <- function(pH = 7.4, pco2 = 40, temperature = 37)
{
  x <- 0.795 * (pH - 7.4)
  dT <- temperature - 37
  s <- OXYGEN_P50_STANDARD
  fromPH <- s - 25.535 * x + 10.646 * x^2 - 1.764 * x^3
  fromCO2 <- s + 0.1273 * (pco2 - 40) + 1.083e-4 * (pco2 - 40)^2
  fromT <- s + 1.435 * dT + 0.04163 * dT^2 + 6.86e-4 * dT^3
  s * (fromPH / s) * (fromCO2 / s) * (fromT / s)
}

#' Haemoglobin saturation from PO2 (Dash 2016, equations 6 and 11)
#' @param po2 oxygen tension, mmHg
#' @param pH,pco2,temperature the blood's plasma pH, carbon dioxide tension
#'   (mmHg) and temperature (C), all at the temperature the tension is at
#' @returns fractional saturation, 0 to 1
#' @keywords internal
oxygenSaturation <- function(po2, pH = 7.4, pco2 = 40, temperature = 37)
{
  po2 <- pmax(po2, 0)
  n <- 2.82 - 1.20 * 10^(-po2 / 29.25)
  r <- (po2 / oxygenP50(pH, pco2, temperature))^n
  out <- r / (1 + r)
  out[po2 == 0] <- 0
  out
}

#' Haemoglobin saturation by Severinghaus 1979's equation 1
#'
#' The standard human curve at 37 C and pH 7.4, the engine's until
#' 2026-11-29; kept as a check on Dash's at standard conditions.
#' @param po2 oxygen tension, mmHg
#' @returns fractional saturation
#' @keywords internal
oxygenSaturationSeveringhaus <- function(po2)
{
  po2 <- pmax(po2, 0)
  out <- 1 / (23400 / (po2^3 + 150 * po2) + 1)
  out[po2 == 0] <- 0
  out
}

#' Oxygen dissolved in blood, mL O2/dL/mmHg (Dash and Bassingthwaighte 2010)
#' @param hb haemoglobin, g/dL (the haematocrit is three times it)
#' @param temperature C
#' @returns 0.00263 at 15 g/dL and 37 C
#' @keywords internal
oxygenDissolved <- function(hb = ARTERIAL_OXYGEN_HAEMOGLOBIN, temperature = 37)
{
  dT <- temperature - 37
  alpha <- (1.37 - 0.0137 * dT + 0.00058 * dT^2) * 1e-6 / OXYGEN_WATER_FRACTION[["plasma"]]
  hct <- pmin(pmax(3 * hb / 100, 0), 1)
  water <- (1 - hct) * OXYGEN_WATER_FRACTION[["plasma"]] + hct * OXYGEN_WATER_FRACTION[["redCell"]]
  # mol/L/mmHg x L of oxygen per mol = L/L/mmHg; x 100 for mL/dL
  water * alpha * OXYGEN_MOLAR_VOLUME * 100
}

#' Blood oxygen content, mL O2/dL
#' @param po2 oxygen tension, mmHg
#' @param hb haemoglobin, g/dL
#' @param pH,pco2,temperature the blood's, as \code{oxygenSaturation()}
#' @keywords internal
oxygenContent <- function(po2, hb = ARTERIAL_OXYGEN_HAEMOGLOBIN, pH = 7.4, pco2 = 40,
                          temperature = 37)
{
  OXYGEN_HUFNER * hb * oxygenSaturation(po2, pH, pco2, temperature) +
    oxygenDissolved(hb, temperature) * pmax(po2, 0)
}

#' The oxygen tension of a content
#' @param content mL O2/dL
#' @param hb haemoglobin, g/dL
#' @param upper a tension known to hold at least this content, mmHg
#' @param pH,pco2,temperature the blood's, one value or one per content
#' @returns mmHg, 0 for a content of 0 or less
#' @keywords internal
oxygenTensionOfContent <- function(content, hb = ARTERIAL_OXYGEN_HAEMOGLOBIN, upper = 800,
                                   pH = 7.4, pco2 = 40, temperature = 37)
{
  # By bisection on every content at once: the content rises with the
  # tension, so the root is unique. A uniroot() per row took about a third
  # of the time a gas run took to draw, and a change of body temperature
  # held the deployed app for more than 30 s (Codex's round-6 audit, P-01).
  n <- length(content)
  out <- numeric(n)
  if (n == 0) return(out)
  # a value per content, the last one carried on, as each row read it before
  ext <- function(x) if (length(x) >= n) x[seq_len(n)] else c(x, rep(x[[length(x)]], n - length(x)))
  ok <- which(is.finite(content) & content > 0)
  if (!length(ok)) return(out)
  c <- content[ok]; h <- ext(hb)[ok]; a <- ext(pH)[ok]; b <- ext(pco2)[ok]; t <- ext(temperature)[ok]
  f <- function(p) oxygenContent(p, h, a, b, t)
  hi <- pmax(ext(upper)[ok], 1)
  for (k in 1:60) {
    low <- f(hi) < c
    low[is.na(low)] <- FALSE
    if (!any(low)) break
    hi[low] <- hi[low] * 2
  }
  lo <- numeric(length(hi))
  for (k in 1:100) {
    mid <- (lo + hi) / 2
    below <- f(mid) < c
    below[is.na(below)] <- FALSE
    lo[below] <- mid[below]
    hi[!below] <- mid[!below]
    if (max(hi - lo) < 1e-11) break
  }
  out[ok] <- (lo + hi) / 2
  out
}

#' Arterial oxygen at each time of a gas run
#'
#' @param alveolar the engine's alveolar oxygen, % of a standard atmosphere (760 mmHg)
#'   (state 2 of oxygen)
#' @param shunt the shunt fraction at each time (gasShunt())
#' @param Qco cardiac output at each time, L/min
#' @param VO2 oxygen consumption at each time, L/min (a sea-level volume; 0
#'   where the engine has stopped consuming)
#' @param hb haemoglobin, g/dL
#' @param pH,pco2,temperature the arterial blood's plasma pH and carbon
#'   dioxide tension (mmHg) IN VIVO, at the body's temperature (C), one value
#'   or one per time
#' @param pH37,pco237 the same blood's as read at 37 C; NULL where the body
#'   is at 37 C
#' @param venous the venous pool's oxygen content at each time, mL/dL
#'   (\code{sim$venousOxygen}); NULL without the store, when the shunted
#'   blood is the steady state's
#' @returns a data frame: PAO2, PaO2 (mmHg, in vivo) and SaO2 (%); PaO2at37,
#'   the arterial tension as a blood gas machine reads it at 37 C; and
#'   arterial, the PaO2 in the unit of the oxygen panel
#'   (\code{GAS_ALVEOLAR_TORR})
#' @keywords internal
arterialOxygen <- function(alveolar, shunt, Qco, VO2, hb = ARTERIAL_OXYGEN_HAEMOGLOBIN,
                           pH = 7.4, pco2 = 40, temperature = 37, pH37 = NULL, pco237 = NULL,
                           venous = NULL)
{
  n <- length(alveolar)
  shunt <- rep_len(shunt, n)
  Qco <- rep_len(Qco, n)
  VO2 <- rep_len(VO2, n)
  hb <- rep_len(hb, n)
  pH <- rep_len(pH, n)
  pco2 <- rep_len(pco2, n)
  temperature <- rep_len(temperature, n)
  PAO2 <- pmax(alveolar, 0) / 100 * GAS_ALVEOLAR_TORR
  PaO2 <- PAO2
  content <- oxygenContent(PAO2, hb, pH, pco2, temperature)
  s <- which(shunt > 0)
  if (!is.null(venous) && length(s) > 0) {
    # With the venous oxygen store (below) the shunted blood is the venous
    # pool's own, a state: Ca = (1 - s) Cc + s Cv, which at a steady state is
    # the expression of the other branch, and which always has a solution.
    venous <- rep_len(venous, n)
    # An emptied venous pool (venous 0) contributes its 0 through the shunt
    # and the end-capillary blood its own, so the arterial blood is (1 - s)
    # of the end-capillary content.  Until 2026-12-04 an emptied pool set the
    # arterial content and tension to 0 (Shafer, 2026-11-28, "Let the
    # reading show 0", and Gemini's round-5 audit, M-01), which stopped a run
    # for hypoxia at time 0 with the lungs full of oxygen (6 L/min of oxygen,
    # 7 g/dL, a 10% shunt, twice normal metabolism).  Steven L. Shafer,
    # 2026-12-04, accepting Claude's recommendation: "Compute the arterial
    # reading as usual, the shunted share at the empty pool's 0 and the rest
    # saturated, and say 'oxygen delivery below consumption' as a warning of
    # its own rather than as arterial desaturation"
    # (gasOxygenDeliveryShortfall()).
    content[s] <- (1 - shunt[s]) * content[s] + shunt[s] * venous[s]
    PaO2[s] <- oxygenTensionOfContent(content[s], hb[s], upper = pmax(PAO2[s], 1) * 2, pH = pH[s],
                                      pco2 = pco2[s], temperature = temperature[s])
  } else if (length(s) > 0) {
    # (s / (1 - s)) VO2 / Q, mL/min over dL/min.  Where that is more than
    # the end-capillary blood holds (a large shunt with little haemoglobin,
    # a low cardiac output or, since the Metabolism slider, a high
    # consumption: 9.8 mL/dL at a 50% shunt, 5 L/min and twice normal,
    # against 7.5 at 4 g/dL on pure oxygen) the steady state has no solution
    # and the content, the tension and the saturation read 0: the settings
    # cannot be sustained, which the help page says (*Where the arithmetic
    # runs out*; Devin's review of PR 1039, 2026-11-28, a limit that the
    # cardiac output slider could already reach).  Steven L. Shafer,
    # 2026-11-28: "Let the reading show 0, which is obviously the lower bound
    # and is what would actually be measured when there is no steady-state
    # solution because all of the oxygen in the blood has been extracted.
    # Actually, it would not have been extracted, because there must be a
    # gradient, and the tissues would need to go negative for the arterial
    # blood to reach 0."  And: "It also would not reach 0 because the tissue
    # would have died well before that, so oxygen uptake by the tissue would
    # have stopped probably when the PaO2 dropped below 40.  That's a guess
    # on my part."  So 0 stays, as the bound and not as a prediction; the 40
    # mmHg is his guess, recorded here and not used or printed.
    content[s] <- content[s] - shunt[s] / (1 - shunt[s]) * (1000 * VO2[s]) / (10 * Qco[s])
    PaO2[s] <- oxygenTensionOfContent(content[s], hb[s], upper = PAO2[s], pH = pH[s],
                                      pco2 = pco2[s], temperature = temperature[s])
  }
  # At a shunt of 0 the arterial blood is the end-capillary blood, emptied
  # pool or not; the emptied pool is said by gasOxygenDeliveryShortfall()
  # (Shafer, 2026-12-04; until then it read 0 here too, Gemini's round-5
  # audit, M-01).
  # As a blood gas machine reads it: the same content on the 37 C curve
  at37 <- PaO2
  cold <- which(temperature != 37)
  if (length(cold) > 0 && !is.null(pH37) && !is.null(pco237))
    at37[cold] <- oxygenTensionOfContent(
      pmax(content[cold], 0), hb[cold], upper = pmax(PaO2[cold], 1),
      pH = rep_len(pH37, n)[cold], pco2 = rep_len(pco237, n)[cold], temperature = 37)
  data.frame(PAO2 = PAO2, PaO2 = PaO2,
             SaO2 = 100 * oxygenSaturation(PaO2, pH, pco2, temperature),
             PaO2at37 = at37, arterial = PaO2 / GAS_ALVEOLAR_TORR * 100)
}

#' Arterial oxygen of a simulateGases() run, at its own times
#'
#' The blood's pH, carbon dioxide and temperature are the run's own
#' (\code{gasCarbonDioxide()}); a run without the carbon dioxide state
#' (GasMan's mode) takes pH 7.4 and 40 mmHg.
#' @param sim simulateGases()'s value
#' @returns arterialOxygen()'s data frame with Time, or NULL without oxygen
#' @keywords internal
gasArterialOxygen <- function(sim)
{
  ox <- sim$state[["oxygen"]]
  if (is.null(ox) || is.null(sim$timeLine)) return(NULL)
  n <- nrow(ox)
  bodies <- if (!is.null(sim$bodySteps) && !is.null(sim$bodyRow))
    sim$bodySteps$body[sim$bodyRow] else rep(list(sim$body), n)
  shunt <- vapply(bodies, gasShunt, numeric(1))
  Qco <- vapply(bodies, function(b)
    if (!is.null(sim$cardiacOutput)) sim$cardiacOutput
    else if (is.null(sim$bodySteps) && !is.null(sim$Qco)) sim$Qco
    else b$Q_cardiac, numeric(1))
  # The engine stops consuming oxygen once the alveoli hold none
  # (the consumption in force: the Metabolism slider and body temperature,
  # gasOxygenConsumption())
  VO2 <- vapply(bodies, gasOxygenConsumption, numeric(1)) * (ox[, 2] > 0)
  hb <- vapply(bodies, function(b)
    if (is.null(b$haemoglobin)) ARTERIAL_OXYGEN_HAEMOGLOBIN else b$haemoglobin, numeric(1))
  temperature <- vapply(bodies, function(b)
    if (is.null(b$temperature) || isTRUE(b$volumesAsStated)) 37 else b$temperature, numeric(1))
  co2 <- gasCarbonDioxide(sim)
  out <- if (is.null(co2))
    arterialOxygen(ox[, 2], shunt, Qco, VO2, hb, temperature = temperature)
  else
    arterialOxygen(ox[, 2], shunt, Qco, VO2, hb, pH = co2$pHinVivo, pco2 = co2$PaCO2inVivo,
                   temperature = temperature, pH37 = co2$pH, pco237 = co2$PaCO2,
                   venous = if (length(sim$venousOxygen) == n) sim$venousOxygen else NULL)
  rownames(out) <- NULL
  cbind(Time = sim$timeLine, out)
}

#' The arterial oxygen a gas run carries to the Visualizer
#'
#' Only where an endobronchial tube shunts blood at some time of the run:
#' oxygen is not a concern with both lungs ventilated (Shafer, 2026-11-19).
#' @param sim simulateGases()'s value
#' @param phStat the pH-stat display
#' @returns gasArterialOxygen()'s data frame with \code{shown}, the tension
#'   as the app shows it, or NULL
#' @keywords internal
gasRunArterialOxygen <- function(sim, phStat = FALSE)
{
  # With no shunt too: the arterial blood is then the end-capillary blood,
  # and the Visualizer's oxygen graphs and the plot's arterial oxygen panel
  # show the same run (Codex's round-4 audit, F-03: at a shunt of 0 the plot
  # drew PaO2 and SaO2 and the Visualizer was sent none of the three).  Not
  # in GasMan's mode, which has no arterial oxygen to show.
  if (isTRUE(sim$body$volumesAsStated)) return(NULL)
  ao <- gasArterialOxygen(sim)
  # The tension as the app shows it: as read at 37 C (alpha-stat) unless the
  # pH-stat display is on (R/gasDrugEntries.R)
  if (!is.null(ao)) ao$shown <- if (isTRUE(phStat)) ao$PaO2 else ao$PaO2at37
  ao
}

#' The time a gas run reaches unsustainable hypoxia
#'
#' The first time the arterial oxygen saturation of a simulateGases() run is
#' at or below \code{GAS_HYPOXIA_STOP_SATURATION} (50%; Steven L. Shafer,
#' 2026-12-01), where the app stops simulating: "stanpumpR is not intended to
#' simulate death."  The crossing is interpolated between the engine's points.
#' The run itself is not cut: the caller simulates again to this time.
#' @param sim simulateGases()'s value
#' @param threshold the saturation, per cent
#' @returns the time, minutes (0 for a run that starts there), or NULL for a
#'   run that never reaches it or has no arterial oxygen (no oxygen state,
#'   GasMan's mode)
#' @keywords internal
gasHypoxiaStop <- function(sim, threshold = GAS_HYPOXIA_STOP_SATURATION)
{
  if (is.null(sim)) return(NULL)
  arterial <- gasArterialOxygen(sim)
  if (is.null(arterial) || nrow(arterial) == 0) return(NULL)
  s <- arterial$SaO2
  # A reading that cannot be computed is no better than a low one
  s[!is.finite(s)] <- 0
  t <- arterial$Time
  # A run that starts there has GAS_HYPOXIA_START_GRACE minutes to rise above
  # it: the lungs start on room air whatever is set at time 0, so at altitude
  # a patient given oxygen from the start begins below the threshold and is
  # above it within the minute (Devin's review of PR 1126).  One that does
  # not rise in that time stops at 0.
  from <- 1
  if (s[1] <= threshold) {
    up <- which(s > threshold)
    if (length(up) == 0) return(0)
    from <- up[1]
    # the crossing, between the engine's points, as the stop below is
    crossed <- t[from - 1] + (t[from] - t[from - 1]) *
      (threshold - s[from - 1]) / (s[from] - s[from - 1])
    if (crossed > GAS_HYPOXIA_START_GRACE) return(0)
  }
  low <- which(s <= threshold & seq_along(s) > from)
  if (length(low) == 0) return(NULL)
  i <- low[1]
  if (i == 1 || t[i] == t[i - 1]) return(t[i])
  t[i - 1] + (t[i] - t[i - 1]) * (s[i - 1] - threshold) / (s[i - 1] - s[i])
}

#' The time a gas run's oxygen delivery falls below its consumption
#'
#' The first time the venous oxygen pool (\code{sim$venousOxygen}) is empty:
#' the blood pumped carries less oxygen than the tissues are set to consume,
#' and they have taken all the venous blood holds (Steven L. Shafer,
#' 2026-12-04: said "as a warning of its own rather than as arterial
#' desaturation").  It does not stop the simulation; the arterial reading
#' is computed as usual (\code{arterialOxygen()}), and the hypoxia stop is
#' still the arterial saturation's (\code{gasHypoxiaStop()}).
#' @param sim simulateGases()'s value
#' @returns the time, minutes, or NULL where the pool never empties or the
#'   run has none (GasMan's mode, \code{oxygenStore = FALSE})
#' @keywords internal
gasOxygenDeliveryShortfall <- function(sim)
{
  if (is.null(sim) || is.null(sim$timeLine)) return(NULL)
  v <- sim$venousOxygen
  if (is.null(v) || length(v) != length(sim$timeLine)) return(NULL)
  empty <- which(is.finite(v) & v <= 0)
  if (length(empty) == 0) return(NULL)
  sim$timeLine[empty[1]]
}

#' What the app says when oxygen delivery falls below consumption
#' @param time the time, as the plot shows time (text), or NULL at time 0
#' @keywords internal
oxygenDeliveryMessage <- function(time = NULL)
{
  when <- if (is.null(time)) "from the start" else paste("from", time)
  paste0("Oxygen delivery is below consumption ", when,
         ": the venous blood's oxygen is exhausted.")
}

#' What the app says when the simulation has stopped for hypoxia
#' @param time the stop, as the plot shows time (text), or NULL at time 0
#' @keywords internal
hypoxiaStopMessage <- function(time = NULL)
{
  when <- if (is.null(time)) "from the start" else paste("at", time)
  paste0(
    "Simulation stopped ", when, ": ", HYPOXIA_STOP_WORDS,
    " (arterial oxygen saturation ", GAS_HYPOXIA_STOP_SATURATION, "%). ",
    "Nothing is simulated past this time: below it the tissues' respiration ",
    "fails, and the oxygen consumption, carbon dioxide production and cardiac ",
    "output the model holds no longer describe the patient. Change the settings before it ",
    "(more oxygen, more ventilation, a lower altitude or shunt) to continue."
  )
}

# ── The oxygen stored in venous blood ────────────────────────────────────
#
# Provenance: written by Claude Code (Claude Fable 5.2), 2026-12-02, at the
# request of Steven L. Shafer, after Devin's round-4 audit (L-02) found that
# apnoea on air reached a saturation of 50% in a minute: the engine held
# oxygen in the lungs' gas alone.  Shafer, 2026-12-02: "The apnea question is
# both real and clinically relevant.  I believe that on room air, and
# end-expiration the blood holds nearly 4 times more oxygen than the lungs",
# "Yes, one venous pool.  That is where most of the blood lives.  Leave out
# myoglobin.  I only care about the brain stores, and myoglobin isn't going
# to give up oxygen to the brain."
#
# One state, the oxygen content of the venous pool, Cv (mL/dL).  With Vv the
# pool's volume, Q the cardiac output, s the shunt, Cc the end-capillary
# content (the alveolar oxygen on the blood's own dissociation curve) and
# VO2 the consumption,
#   Vv dCv/dt = Q (Ca - Cv) - VO2,   Ca = (1 - s) Cc + s Cv,
# so the lungs give up U = Q (1 - s) (Cc - Cv), which is VO2 at a steady
# state: every settled number is as it was, and only transients move.  The
# arterial blood holds no store of its own (it is in step with the lungs).
#
# [decision] The two volumes are Claude's, put to Shafer on 2026-12-02 and
# not yet confirmed: 75 mL/kg of blood at the reference man, and four fifths
# of it in the venous pool.
GAS_BLOOD_VOLUME_PER_KG <- 75      # mL/kg at the reference man
GAS_VENOUS_BLOOD_SHARE <- 0.8

#' The venous pool's volume, dL
#'
#' Scaled as the engine's lean compartments are (the muscle group's volume
#' over the reference man's 33 L): with fat-free mass by body composition,
#' with weight without it.
#' @param body a gas body
#' @keywords internal
gasVenousBloodVolume <- function(body)
{
  GAS_VENOUS_BLOOD_SHARE * GAS_BLOOD_VOLUME_PER_KG * 70 / 100 * body$V_muscle / 33
}

#' Whether a body carries the venous oxygen store
#' @param body a gas body
#' @keywords internal
gasOxygenIsStored <- function(body)
  isTRUE(body$oxygenStore) && !isTRUE(body$volumesAsStated)

#' The end-capillary oxygen content of a body's blood, mL/dL
#'
#' @param alveolar the alveolar oxygen, % of a standard atmosphere (760 mmHg)
#' @param body a gas body
#' @param paco2 the arterial carbon dioxide as read at 37 C, mmHg
#' @keywords internal
gasEndCapillaryContent <- function(alveolar, body, paco2 = 40)
{
  temperature <- if (is.null(body$temperature)) 37 else body$temperature
  hb <- if (is.null(body$haemoglobin)) ARTERIAL_OXYGEN_HAEMOGLOBIN else body$haemoglobin
  bicarbonate <- if (is.null(body$bicarbonate)) GAS_BICARBONATE_DEFAULT else body$bicarbonate
  pH <- gasPH(paco2, bicarbonate) + GAS_PH_TEMPERATURE_SLOPE * (37 - temperature)
  oxygenContent(max(alveolar, 0) / 100 * GAS_ALVEOLAR_TORR, hb, pH,
                paco2 / gasCO2TemperatureFactor(body), temperature)
}

#' The venous pool over one sub-step, the end-capillary content held
#'
#' Exact for the content held: Cv relaxes toward Cc - VO2 / (Q (1 - s)) with
#' the time constant Vv / (Q (1 - s)).  The uptake returned is the mean over
#' the step, VO2 plus what the pool gained, so the lungs lose exactly what
#' the blood and the tissues take.
#' @param venous the pool's content at the start, mL/dL
#' @param endCapillary the end-capillary content, mL/dL
#' @param body a gas body
#' @param Qco cardiac output, L/min
#' @param dt the step, min (0 for the rate at the start)
#' @returns \code{venous}, the content at the end, and \code{uptake}, the
#'   oxygen the lungs give up, mL/min STPD
#' @keywords internal
gasVenousOxygenStep <- function(venous, endCapillary, body, Qco, dt)
{
  flow <- 10 * Qco * (1 - gasShunt(body))            # dL/min through the lungs
  VO2 <- 1000 * gasOxygenConsumption(body)           # mL/min
  if (!(flow > 0)) return(list(venous = max(venous - VO2 * dt / gasVenousBloodVolume(body), 0),
                               uptake = 0))
  if (!(dt > 0)) return(list(venous = venous, uptake = flow * (endCapillary - venous)))
  Vv <- gasVenousBloodVolume(body)
  target <- endCapillary - VO2 / flow
  after <- target + (venous - target) * exp(-dt * flow / Vv)
  # the tissues cannot take what the blood does not hold
  if (after < 0) after <- 0
  list(venous = after, uptake = VO2 + Vv * (after - venous) / dt)
}

#' The venous pool in step with an alveolar oxygen: where a run starts
#' @inheritParams gasVenousOxygenStep
#' @keywords internal
gasVenousOxygenStart <- function(endCapillary, body, Qco)
{
  flow <- 10 * Qco * (1 - gasShunt(body))
  max(endCapillary - 1000 * gasOxygenConsumption(body) / flow, 0)
}
