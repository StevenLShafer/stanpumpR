# Carbon dioxide in the gas engine: a state, with the body's stores
#
# The sixth piece of the gas engine expansion (docs/gas-engine-expansion.md;
# the mathematics, docs/gas-engine-expansion-mathematics.md, sections 6 and
# 7, every point of which Steven L. Shafer decided on 2026-11-28: "Yes to all
# eight").  He asked for it on 2026-11-26: "I want to expand the gas engine to
# include end-tidal carbon dioxide".
#
# Until this piece carbon dioxide was not a state.  Its production was the
# respiratory quotient times the oxygen consumed, and its alveolar fraction
# was taken at its steady value, production over alveolar ventilation, so it
# followed any change of ventilation at once.  A patient's does not: the body
# holds about 120 L of carbon dioxide, and after a change of ventilation the
# arterial tension takes minutes to hours to settle.
#
# THE STORES (Farhi and Rahn 1960, Anesthesiology 21:604, PMID 13698175;
# pages 604 to 609 and the appendix read on page images).  Blood and tissue
# carbon dioxide content is linear in tension between 30 and 80 mmHg, blood
# at 4.5 mL/L/mmHg (GAS_CO2_BLOOD_SLOPE).  Each tissue group is a capacitance
# C (mL/mmHg: its tissue's slope times its mass, plus the venous blood
# equilibrated with it), fed by its blood flow and by its own production.
# Their compartments on the engine's groups (GAS_CO2_STORES):
#
#   Vessel-rich group   heart + brain + other   C 39.6   production 164
#     brain and heart   heart + brain           C  8.2   production  94
#     the rest          other                   C 31.4   production  70
#   Muscle group        muscle                  C 120.2  production  40
#   Fat group           bone, fat               no store, no production
#
# C scales with the engine's own volumes (the vessel-rich group's 6 L and the
# muscle group's 33 L at 70 kg), so body composition applies to carbon dioxide
# as to the agents.  Production is shared in the table's proportions, 164:40
# (94:70:40 when the cardiac output slider has split the vessel-rich group),
# each times the body's production.  Fat and bone hold no store here and make
# none, as in the source, which leaves them out as too slow to matter over
# hours (bone alone holds 113 L): fat's venous blood returns at the arterial
# tension.  A run of days would see them, and the help page says so.  Outside
# 30 to 80 mmHg the straight line is extrapolated.
#
# TEMPERATURE.  At constant content blood's tension falls as it cools,
# 10^(0.019 per C) (GAS_CO2_TEMPERATURE_SLOPE; Kelman and Nunn 1966, J Appl
# Physiol 21:1484, page 1486, measured in human blood over 18 to 36.5 C;
# Ashwood, Kost and Kenny 1983, Clin Chem 29:1877, equation 22; both read on
# the page image, 2026-11-29).  So every blood and tissue tension is carried
# as the tension that blood would read at 37 C, which is what a blood gas
# machine reports and what alpha-stat management calls normal at 40.  The
# stores' equations are then the same at every temperature, and only the
# lung, where blood meets gas at body temperature, converts: capillary blood
# leaving alveoli at P_A reads k(T) P_A at 37 C (gasCO2TemperatureFactor()).
# Assumed: the tissue slopes follow the same factor as blood.
#
# THE EQUATIONS.  State: P_A (alveolar, mmHg, in vivo) and, for each tissue
# group with a store, P_j (mmHg as read at 37 C).  With s the shunt, k the
# temperature factor, beta the blood's slope, f_j the tissue's share of the
# cardiac output Q, M_j its production (mL/min STPD), VA the alveolar
# ventilation (L/min BTPS) and gamma the carbon dioxide in a litre of
# alveolar gas per mmHg (gasCO2GasCapacity(), 1.159 mL STPD at 37 C, the
# reciprocal of the alveolar ventilation equation's 0.863):
#
#   arterial      P_a = (1 - s) k P_A + s P_v
#   mixed venous  P_v = sum_j f_j P_j + f_fat P_a
#   C_j dP_j/dt = beta f_j Q (P_a - P_j) + M_j
#   C_L dP_A/dt = beta (1 - s) Q (P_v - k P_A) - gamma VA P_A
#   C_L         = gamma V_alveolar + k beta V_arterial
#
# The inspired tension is 0: the absorber removes all of it and none is in
# the fresh gas.  With the flows fixed the system is linear and is advanced
# by the same matrix exponential as each gas, on the same sub-steps.  In the
# steady state P_A = production / (gamma VA), the alveolar ventilation
# equation (Fenn, Rahn and Otis 1946, Am J Physiol 146:637, equation 17, read
# on the page image: V'a = 0.864 Yo / pC), whatever the shunt.
#
# WHAT COUPLES BACK.  The other gases took carbon dioxide's exhaled volume as
# its production.  They now take what the state excretes, gamma VA P_A
# (gasCO2Excretion()): during hyperventilation, while the stores are being
# washed out, more than is produced.
#
# WHAT IS REPORTED (gasCarbonDioxide()): the alveolar tension; the end-tidal,
# which is the alveolar less an alveolar dead space of
# GAS_CO2_ALVEOLAR_DEAD_SPACE (10% of the alveolar tidal volume, chosen to
# give the arterial to end-tidal difference of 4.6 mmHg that Nunn and Hill
# measured, J Appl Physiol 1960;15:383, with the shunt's 0.6); the arterial
# as a blood gas machine reads it at 37 C (alpha-stat), and in vivo, at the
# body's temperature (pH-stat); the mixed venous; and the pH.
#
# pH is Henderson-Hasselbalch's, 6.1 + log10(HCO3 / (0.0307 PaCO2)), with the
# bicarbonate a setting, 24 mEq/L by default (Shafer, 2026-11-27:
# "Bicarbonate: yes to 24.  Would it be possible to add a slider that started
# at 24, but could run from 20 to 32?  For now I do not want to make
# bicarbonate a function of other physiology").  The solubility is 0.0307
# mmol/L/mmHg, per litre of plasma at 37 C (Dash and Bassingthwaighte 2010,
# Ann Biomed Eng 38:1683, equation 10b, read on the page image: their Table 1
# prints 3.27e-5 M/mmHg, which is per litre of plasma WATER, 3.07e-5 / 0.94).
# pK is 6.1 (Shafer, 2026-11-29: "Use 6.1 for pK"), the conventional value and
# Dash 2016's Table 1; Dash and Bassingthwaighte 2010's equation A.4, Kelman's
# fit, gives 6.09 at pH 7.4 and 37 C.  The bicarbonate is held fixed, so this
# is not a buffer line: an acute rise in PaCO2 raises a patient's bicarbonate
# a little, and the model's pH falls slightly more than the patient's.  In
# vivo, at the body's temperature, the pH is 0.0147 higher per degree of
# cooling (Rosenthal 1948, J Biol Chem 173:25, Table I and equation 1, read on
# the page image; Ashwood 1983, equation 21).
#
# THE START.  The patient arrives with an arterial tension of
# GAS_CO2_ARTERIAL_START (40 mmHg as read at 37 C) and every store in the
# steady state that goes with it (gasCO2Start(); Claude's choice, nothing
# being known of the patient before time 0), and with alveolar gas, not room
# air, in the lungs: the engine starts the alveolar oxygen at the room air's
# less the alveolar carbon dioxide (about 110 mmHg at sea level where it was
# 149), so that the alveolar gases sum to the pressure there is (Devin's
# review of PR 1047: they summed to 745 mmHg of 713).
#
# A STEP IN ALTITUDE.  Where the pressure falls, gas leaves the lungs at its
# composition and the alveolar gas loses that share of its carbon dioxide;
# the state is the gas with the arterial blood in equilibrium with it, which
# loses none, so the tension falls by the gas's share of the capacitance
# times the fall (gasCO2AcrossPressure(): a tenth at an ascent to 5000 m).
# Where the pressure rises the gas drawn in holds none, and the tension
# stays.
#
# NOT GASMAN'S.  GasMan carries no carbon dioxide.  A body in GasMan's mode
# (body$volumesAsStated) and the semi-closed circuit keep the steady value,
# so the GasMan comparisons did not move.  The time until threshold
# (R/gasRecovery.R) carries the state where it integrates the gases together
# (gasCoupledRecovery()); the uncoupled washout (gasWashout()), which must
# stay linear with constant coefficients, takes the steady production at the
# ventilation it runs at.

#' The slope of blood's carbon dioxide content on tension, mL/L/mmHg
#'
#' Farhi and Rahn 1960: linear between 30 and 80 mmHg.
#' @keywords internal
GAS_CO2_BLOOD_SLOPE <- 4.5

#' Farhi and Rahn's carbon dioxide stores on the engine's tissue groups
#'
#' \code{capacitance}, mL/mmHg, and \code{production}, mL/min of their 204,
#' for the vessel-rich group whole (\code{brain}) and as the cardiac output
#' slider splits it (\code{brainHeart}, \code{vrgRest}), and for the muscle
#' group; \code{volume}, the engine's volume at 70 kg that each capacitance
#' is scaled by.
#' @keywords internal
GAS_CO2_STORES <- list(
  capacitance = c(brain = 39.6, brainHeart = 8.2, vrgRest = 31.4, muscle = 120.2),
  production  = c(brain = 164, brainHeart = 94, vrgRest = 70, muscle = 40),
  volume      = c(vesselRich = 6, muscle = 33))

#' Arterial blood equilibrated with the alveoli, L at 70 kg (Farhi and Rahn)
#' @keywords internal
GAS_CO2_ARTERIAL_VOLUME <- 2.4

#' The fall of blood PCO2 with temperature at constant content, log10 per C
#'
#' Kelman and Nunn 1966; Ashwood 1983, equation 22.
#' @keywords internal
GAS_CO2_TEMPERATURE_SLOPE <- 0.019

#' Alveolar dead space as a share of the alveolar tidal volume
#'
#' What makes the end-tidal carbon dioxide lower than the alveolar.
#' @keywords internal
GAS_CO2_ALVEOLAR_DEAD_SPACE <- 0.10

#' The arterial PCO2 a run starts at, mmHg as read at 37 C
#' @keywords internal
GAS_CO2_ARTERIAL_START <- 40

#' The least the end-capillary PCO2 may start at, mmHg as read at 37 C
#'
#' With a large shunt and a low cardiac output the mixed venous tension is so
#' far above the arterial that an arterial 40 would need a negative alveolar
#' tension (0.1 times the cardiac output with a 50\% shunt: -47 mmHg;
#' Devin's review of PR 1047).  The run then starts with the end-capillary
#' tension at this value and the arterial above 40 by what the shunt adds.
#' Claude's choice of value: half of normal.
#' @keywords internal
GAS_CO2_CAPILLARY_START_MIN <- 20

#' The Henderson-Hasselbalch constants and the bicarbonate setting
#'
#' pK 6.1 (Shafer, 2026-11-29); the solubility of carbon dioxide in plasma,
#' mmol/L/mmHg at 37 C (Dash and Bassingthwaighte 2010); the rise of blood pH
#' per degree of cooling (Rosenthal 1948); the bicarbonate, mEq/L (Shafer,
#' 2026-11-27).
#' @keywords internal
GAS_PH_PK <- 6.1
#' @rdname GAS_PH_PK
#' @keywords internal
GAS_CO2_SOLUBILITY <- 0.0307
#' @rdname GAS_PH_PK
#' @keywords internal
GAS_PH_TEMPERATURE_SLOPE <- 0.0147
#' @rdname GAS_PH_PK
#' @keywords internal
GAS_BICARBONATE_DEFAULT <- 24
#' @rdname GAS_PH_PK
#' @keywords internal
GAS_BICARBONATE_MIN <- 20
#' @rdname GAS_PH_PK
#' @keywords internal
GAS_BICARBONATE_MAX <- 32
#' @rdname GAS_PH_PK
#' @keywords internal
GAS_BICARBONATE_STEP <- 1

#' The Bicarbonate slider, read: 24 mEq/L unless a readable value in range
#' @keywords internal
bicarbonateFromInput <- function(value)
{
  if (!is.numeric(value) || length(value) != 1 || !is.finite(value))
    return(GAS_BICARBONATE_DEFAULT)
  max(GAS_BICARBONATE_MIN, min(GAS_BICARBONATE_MAX, value))
}

#' Check a bicarbonate setting
#' @param x mEq/L, or NULL for the default
#' @returns the bicarbonate; an error if it is not one number in range
#' @keywords internal
checkBicarbonate <- function(x)
{
  if (is.null(x)) return(GAS_BICARBONATE_DEFAULT)
  if (!is.numeric(x) || length(x) != 1 || !is.finite(x) || x < GAS_BICARBONATE_MIN ||
      x > GAS_BICARBONATE_MAX)
    stop("Invalid bicarbonate: ", format(x), " (", GAS_BICARBONATE_MIN, " to ",
         GAS_BICARBONATE_MAX, " mEq/L)")
  x
}

#' Whether the engine carries carbon dioxide as a state for a body
#'
#' Not in GasMan's mode, which keeps the steady value.
#' @param body the gas body
#' @keywords internal
gasCO2IsState <- function(body) !is.null(body) && !isTRUE(body$volumesAsStated)

#' A blood PCO2 as read at 37 C, per mmHg in vivo at the body's temperature
#' @param body the gas body
#' @returns 10^(0.019 (37 - T)): 1 at 37 C, 1.24 at 32 C
#' @keywords internal
gasCO2TemperatureFactor <- function(body)
{
  temperature <- if (is.null(body) || is.null(body$temperature)) 37 else body$temperature
  10^(GAS_CO2_TEMPERATURE_SLOPE * (37 - temperature))
}

#' Carbon dioxide in a litre of alveolar gas per mmHg, mL STPD
#'
#' A litre at body temperature holding a partial pressure of P mmHg holds
#' P / 760 x 273.15 / (273.15 + T) litres STPD, whatever the barometric
#' pressure: 1.159 mL per mmHg at 37 C, the reciprocal of the 0.863 of
#' PACO2 = 0.863 VCO2 / VA.
#' @param body the gas body
#' @keywords internal
gasCO2GasCapacity <- function(body)
{
  temperature <- if (is.null(body) || is.null(body$temperature)) 37 else body$temperature
  1000 * 273.15 / (SEA_LEVEL_PRESSURE * (273.15 + temperature))
}

#' Carbon dioxide production, mL/min STPD
#'
#' The oxygen consumption in force (the Metabolism slider and the body's
#' temperature) times the respiratory quotient.
#' @param body the gas body
#' @keywords internal
gasCO2Production <- function(body)
  1000 * gasRespiratoryQuotient(body) * gasOxygenConsumption(body)

#' The carbon dioxide stores of a body's tissue groups
#'
#' @param body the gas body
#' @param weight the patient's weight, kg: the arterial blood equilibrated
#'   with the alveoli is \code{GAS_CO2_ARTERIAL_VOLUME} per 70 kg
#' @returns a list: \code{tissue}, the names of the groups with a store, in
#'   the order of \code{gasTissueShares()}; \code{C}, their capacitances,
#'   mL/mmHg; \code{M}, their production, mL/min STPD; \code{CL}, the
#'   capacitance of the lungs with the arterial blood, mL per mmHg of the
#'   alveolar tension
#' @keywords internal
gasCO2Stores <- function(body, weight = 70)
{
  volumes <- gasTissueVolumes(body)
  split <- "vrgRest" %in% names(volumes)
  vesselRich <- volumes[["brain"]] + if (split) volumes[["vrgRest"]] else 0
  scale <- c(vesselRich = vesselRich / GAS_CO2_STORES$volume[["vesselRich"]],
             muscle = volumes[["muscle"]] / GAS_CO2_STORES$volume[["muscle"]])
  cap <- GAS_CO2_STORES$capacitance
  made <- GAS_CO2_STORES$production
  if (split) {
    C <- c(brain = cap[["brainHeart"]] * scale[["vesselRich"]],
           muscle = cap[["muscle"]] * scale[["muscle"]],
           vrgRest = cap[["vrgRest"]] * scale[["vesselRich"]])
    share <- c(brain = made[["brainHeart"]], muscle = made[["muscle"]],
               vrgRest = made[["vrgRest"]])
  } else {
    C <- c(brain = cap[["brain"]] * scale[["vesselRich"]],
           muscle = cap[["muscle"]] * scale[["muscle"]])
    share <- c(brain = made[["brain"]], muscle = made[["muscle"]])
  }
  list(tissue = names(C), C = C,
       M = gasCO2Production(body) * share / sum(share),
       CL = gasCO2GasCapacity(body) * body$V_alveolar +
         gasCO2TemperatureFactor(body) * GAS_CO2_BLOOD_SLOPE *
         GAS_CO2_ARTERIAL_VOLUME * weight / 70)
}

#' The linear system of carbon dioxide: dy/dt = A y + b
#'
#' The state is the alveolar tension (mmHg, in vivo) and then the tension of
#' each tissue group with a store (mmHg as read at 37 C), in
#' \code{gasCO2Stores()}'s order.  See the file header for the equations.
#'
#' @param body the gas body
#' @param VA alveolar ventilation, L/min at body temperature and the ambient
#'   pressure
#' @param Qco cardiac output, L/min
#' @param weight the patient's weight, kg
#' @returns a list: \code{A}, \code{b}; \code{venous} and \code{arterial},
#'   the row vectors that read the mixed venous and the arterial tension (as
#'   at 37 C) off the state
#' @keywords internal
gasCO2System <- function(body, VA, Qco, weight = 70)
{
  stores <- gasCO2Stores(body, weight)
  shares <- gasTissueShares(body)
  s <- gasShunt(body)
  k <- gasCO2TemperatureFactor(body)
  beta <- GAS_CO2_BLOOD_SLOPE
  gamma <- gasCO2GasCapacity(body)
  n <- 1L + length(stores$tissue)
  f <- unname(shares[stores$tissue])
  fFat <- sum(shares[setdiff(names(shares), stores$tissue)])
  # Mixed venous and arterial as rows on the state: fat's venous blood is
  # arterial, and the arterial is the end-capillary with the shunt's venous
  venous <- c(fFat * (1 - s) * k, f) / (1 - s * fFat)
  arterial <- s * venous
  arterial[1] <- arterial[1] + (1 - s) * k
  A <- matrix(0, n, n)
  b <- numeric(n)
  A[1, ] <- beta * (1 - s) * Qco * venous
  A[1, 1] <- A[1, 1] - beta * (1 - s) * Qco * k - gamma * VA
  A[1, ] <- A[1, ] / stores$CL
  for (j in seq_along(stores$tissue)) {
    row <- beta * f[j] * Qco * arterial
    row[j + 1] <- row[j + 1] - beta * f[j] * Qco
    A[j + 1, ] <- row / stores$C[[j]]
    b[j + 1] <- stores$M[[j]] / stores$C[[j]]
  }
  list(A = A, b = b, venous = venous, arterial = arterial)
}

#' The carbon dioxide state a run starts in
#'
#' Arterial \code{GAS_CO2_ARTERIAL_START} as read at 37 C, and every store in
#' the steady state that goes with it; where that would take the
#' end-capillary tension below \code{GAS_CO2_CAPILLARY_START_MIN} (a large
#' shunt at a low cardiac output), that tension and an arterial above 40.
#'
#' @param body the gas body
#' @param Qco cardiac output, L/min
#' @param weight the patient's weight, kg
#' @returns the state vector, named: alveolar, then the tissues
#' @keywords internal
gasCO2Start <- function(body, Qco, weight = 70)
{
  stores <- gasCO2Stores(body, weight)
  shares <- gasTissueShares(body)
  s <- gasShunt(body)
  k <- gasCO2TemperatureFactor(body)
  f <- unname(shares[stores$tissue])
  fFat <- sum(shares[setdiff(names(shares), stores$tissue)])
  # In the steady state each tissue is above the arterial by its production
  # over its flow's capacity, so the mixed venous is above it by `above`, and
  # the end-capillary below it by s / (1 - s) of that
  excess <- stores$M / (GAS_CO2_BLOOD_SLOPE * f * Qco)
  above <- sum(f * excess)
  capillary <- max(GAS_CO2_ARTERIAL_START - s / (1 - s) * above, GAS_CO2_CAPILLARY_START_MIN)
  arterial <- capillary + s / (1 - s) * above
  stats::setNames(c(capillary / k, arterial + excess), c("alveolar", stores$tissue))
}

#' Carbon dioxide excreted by the lungs, mL/min STPD
#' @param alveolar the alveolar tension, mmHg
#' @param body the gas body
#' @param VA alveolar ventilation, L/min
#' @keywords internal
gasCO2Excretion <- function(alveolar, body, VA) gasCO2GasCapacity(body) * VA * alveolar

#' pH from the arterial PCO2 and the bicarbonate
#' @param paco2 arterial PCO2 as read at 37 C, mmHg
#' @param bicarbonate mEq/L
#' @returns the pH at 37 C
#' @keywords internal
gasPH <- function(paco2, bicarbonate = GAS_BICARBONATE_DEFAULT)
  GAS_PH_PK + log10(bicarbonate / (GAS_CO2_SOLUBILITY * paco2))

#' The carbon dioxide and pH a run reports
#'
#' @param sim \code{advanceClosedFormGas()}'s value, with \code{carbonDioxide}
#' @returns a data frame, one row per time: \code{PACO2}, the alveolar
#'   tension; \code{PETCO2}, the end-tidal, NA while the ventilation is 0;
#'   \code{PaCO2}, the arterial as a
#'   blood gas machine reads it at 37 C (alpha-stat); \code{PaCO2inVivo}, at
#'   the body's temperature (pH-stat); \code{PvCO2}, the mixed venous as read
#'   at 37 C; \code{pH} at 37 C and \code{pHinVivo}; all tensions in mmHg.
#'   NULL for a run without the state (GasMan's mode).
#' @keywords internal
gasCarbonDioxide <- function(sim)
{
  y <- sim$carbonDioxide
  if (is.null(y)) return(NULL)
  n <- nrow(y)
  # Each body's system once, its rows together: a body per row took a
  # data frame per row, a large share of the time a gas run took to draw
  # (Codex's round-6 audit, P-01)
  stepped <- !is.null(sim$bodySteps) && !is.null(sim$bodyRow)
  bodyList <- if (stepped) sim$bodySteps$body else list(sim$body)
  row <- if (stepped) sim$bodyRow else rep(1L, n)
  PaCO2 <- PvCO2 <- k <- temperature <- bicarbonate <- numeric(n)
  for (j in unique(row)) {
    rows <- which(row == j)
    body <- bodyList[[j]]
    Qco <- if (!is.null(sim$cardiacOutput)) sim$cardiacOutput
    else if (is.null(sim$bodySteps) && !is.null(sim$Qco)) sim$Qco else body$Q_cardiac
    sys <- gasCO2System(body, 0, Qco, sim$weight)
    yj <- y[rows, , drop = FALSE]
    PaCO2[rows] <- as.vector(yj %*% sys$arterial)
    PvCO2[rows] <- as.vector(yj %*% sys$venous)
    k[rows] <- gasCO2TemperatureFactor(body)
    temperature[rows] <- if (is.null(body$temperature)) 37 else body$temperature
    bicarbonate[rows] <- if (is.null(body$bicarbonate)) GAS_BICARBONATE_DEFAULT else body$bicarbonate
  }
  pH <- gasPH(PaCO2, bicarbonate)
  # No breath, no end-tidal sample (Devin's review of PR 1047)
  breathing <- if (is.null(sim$ventilation)) rep(TRUE, n) else sim$ventilation > 0
  breathing[is.na(breathing)] <- FALSE
  out <- data.frame(PACO2 = y[, 1],
                    PETCO2 = ifelse(breathing, (1 - gasAlveolarDeadSpace(gasDeadSpaceRows(sim))) * y[, 1], NA_real_),
                    PaCO2 = PaCO2, PaCO2inVivo = PaCO2 / k,
                    PvCO2 = PvCO2,
                    pH = pH, pHinVivo = pH + GAS_PH_TEMPERATURE_SLOPE * (37 - temperature))
  cbind(Time = sim$timeLine, out)
}

#' The alveolar carbon dioxide across a step in the lungs' dry gas pressure
#'
#' @param alveolar the alveolar tension before the step, mmHg
#' @param from,to the bodies before and after
#' @param weight the patient's weight, kg
#' @returns the tension after: lower where the pressure fell, by the gas
#'   phase's share of the lungs' capacitance times the fall
#' @keywords internal
gasCO2AcrossPressure <- function(alveolar, from, to, weight = 70)
{
  a1 <- gasPressureRatio(from) * gasHumidityRatio(from)
  a2 <- gasPressureRatio(to) * gasHumidityRatio(to)
  if (!(a2 < a1)) return(alveolar)
  gasShare <- gasCO2GasCapacity(to) * to$V_alveolar / gasCO2Stores(to, weight)$CL
  alveolar * (1 - gasShare * (1 - a2 / a1))
}
