# The whole anesthesia machine, for the Visualizer's machine screen
#
# Steven L. Shafer, 2026-12-02 (docs/visualizer-machine-screen/README.md):
# beside the Visualizer's 2D and 3D views of ONE agent, a screen that shows
# what an anesthesia machine shows, so that students can relate stanpumpR's
# gas settings to the machine in the operating room: every gas inspired and
# expired, MAC, carbon dioxide, SpO2, the ventilation, the flowmeters and
# the vaporizers as set, and how the fresh gas compares with what the
# patient and the absorber take out of the circle.
#
# Nothing here is solved: every number is read from the gas engine's own
# run (advanceClosedFormGas()), as the plot reads it, or from the dose rows.

#' Fresh gas more than this above the gas loss is "too much", L/min
#'
#' The econometer's rule of the Draeger Primus (Instructions for use, Primus
#' Infinity Empowered SW 4.5n, 9053434, p. 152, supplied by Steven L. Shafer
#' 2026-12-02): surplus, fresh gas more than 1 L/min above the gas
#' consumption; deficit, less than the consumption; efficient between.
#' @keywords internal
GAS_MACHINE_SURPLUS <- 1

#' The gases of the machine screen and how each is labelled
#' @keywords internal
GAS_MACHINE_LABELS <- c(oxygen = "O2", nitrousOxide = "N2O", air = "Air",
                        isoflurane = "Iso", sevoflurane = "Sevo", desflurane = "Des")

#' The whole-machine series of a gas run, at the engine's own times
#'
#' \describe{
#' \item{gases}{for oxygen, nitrous oxide and each volatile agent of the run:
#'   \code{inspired} and \code{expired}, as the plot shows them
#'   (\code{gasInspiredShown()}, \code{gasEndTidalShown()}): oxygen in per
#'   cent of the dry gas, as a monitor reads FiO2 and EtO2; the others the
#'   partial pressure in per cent of a standard atmosphere, which is volume
#'   per cent at sea level and what MAC is defined in.}
#' \item{mac}{the summed end-tidal MAC of the expired values, each agent's
#'   MAC Mapleson's for the patient's age at the body temperature in force
#'   (\code{gasMacSum()}), the plot's MAC panel; \code{temperature} with it.}
#' \item{etCO2, spo2, paO2}{as the app shows them.}
#' \item{ventilation}{the minute ventilation delivered.}
#' \item{loss}{what leaves the circle other than through the relief valve,
#'   L/min as the FLOWMETERS count litres (dry, at
#'   \code{GAS_FLOWMETER_TEMPERATURE}; the lungs' litres over
#'   \code{gasFreshGasExpansion()}), so that it can be set against the
#'   flowmeters' total: the oxygen the lungs give the blood (the consumption,
#'   \code{gasOxygenUptake()}, plus what the venous pool gains, the two
#'   differing only in a transient), the
#'   carbon dioxide the absorber takes (the engine's excretion: the alveolar
#'   tension in all the gas leaving the alveoli, the alveolar ventilation
#'   delivered plus the gas pushed out while the blood gives gas back), and the nitrous oxide
#'   and each agent the blood takes up (negative while it gives agent back).
#'   stanpumpR's circle has no leak.}
#' \item{lossTotal}{the gas the fresh gas must replace: the oxygen the
#'   blood takes and the nitrous oxide and agents taken up.  The carbon dioxide absorbed
#'   is NOT in it: the patient exhaled it into the circle, so absorbing it
#'   is no net loss.}
#' }
#'
#' @param sim \code{simulateGases()}'s value
#' @param phStat TRUE to show the arterial oxygen in vivo
#' @param agents the gases with a row in the dose table, shown at a setting of 0 too
#' @returns a list of series, each one value per row of \code{sim$timeLine};
#'   NULL in GasMan's mode or without the carbon dioxide state
#' @keywords internal
gasMachineRun <- function(sim, phStat = FALSE, agents = NULL)
{
  if (is.null(sim) || is.null(sim$timeLine) || isTRUE(sim$body$volumesAsStated) ||
      is.null(sim$carbonDioxide) || is.null(sim$ventilation)) return(NULL)
  n <- length(sim$timeLine)
  bodies <- gasRowBodies(sim)
  # What depends on the body alone, once per body: per row it was most of
  # the time this took (Codex's round-6 audit, P-01)
  bodyList <- if (is.null(sim$bodySteps)) list(sim$body) else sim$bodySteps$body
  bodyRow <- if (is.null(sim$bodyRow)) rep(1L, n) else sim$bodyRow
  perBody <- function(f) {
    js <- unique(bodyRow)
    v <- vapply(js, function(j) f(bodyList[[j]]), numeric(1))
    v[match(bodyRow, js)]
  }
  # (the engine carries a state for every volatile agent; the screen shows
  # the ones this run gave)
  volatile <- setdiff(intersect(potentAgents(), names(sim$state)), "nitrousOxide")
  # (or has a row for, at 0 too: a vaporizer set to 0, as sevoflurane chosen
  # at the startup menu is, had no dial; Gemini's round-5 audit, V-06)
  volatile <- volatile[vapply(volatile, function(g) g %in% agents || any(sim$state[[g]] > 0),
                              logical(1))]
  shown <- c(intersect(c("oxygen", "nitrousOxide"), names(sim$state)), volatile)
  gases <- lapply(stats::setNames(shown, shown), function(g) {
    if (g == "oxygen")
      list(inspired = gasInspiredShown(sim, g, basis = "dry"),
           expired = gasEndTidalShown(sim, g, fraction = TRUE))
    else
      list(inspired = gasInspiredShown(sim, g), expired = gasEndTidalShown(sim, g))
  })
  bloodGases <- gasShownBloodGases(sim, phStat)
  oxygen <- gasRunArterialOxygen(sim, phStat)

  # The gas loss, in the lungs' litres and then the flowmeters'
  deadSpace <- if (is.null(sim$deadSpace)) GAS_DEAD_SPACE_FRACTION else sim$deadSpace
  perRow <- function(f) vapply(seq_len(n), f, numeric(1))
  toFlowmeter <- perBody(function(b) 1 / gasFreshGasExpansion(b))
  lungs <- perBody(gasLungPressureRatio)
  oxygenUsed <- perBody(gasOxygenUptake) / lungs
  # What the lungs give the blood is the consumption plus what the venous
  # pool gains (R/arterialOxygen.R), the consumption alone only at a steady
  # state: after a step in the shunt or the inspired oxygen the two differ
  # (0.30 against 0.21 L/min as a tube enters a bronchus; ChatGPT's round-5
  # audit, V-01).  The pool's gain is read off its own state, row to row.
  if (!is.null(sim$venousOxygen) && n > 1) {
    t <- sim$timeLine
    gain <- c(diff(sim$venousOxygen) / diff(t), 0)        # mL/dL per minute
    gain[!is.finite(gain)] <- NA                         # a step: two rows at one time
    # (the row before a step keeps its own side's rate, the interval that ends
    # on it: Devin's review of PR 1189)
    for (i in which(is.na(gain))) gain[[i]] <- if (i > 1 && is.finite(gain[[i - 1]])) gain[[i - 1]] else 0
    gain[[n]] <- gain[[n - 1]]
    pool <- perBody(function(b) gasVenousBloodVolume(b) / (1000 * gasOxygenConsumption(b))) * gain
    oxygenUsed <- oxygenUsed * (1 + pool)
  }
  Qco <- perRow(function(i)
    if (!is.null(sim$cardiacOutput) && length(sim$cardiacOutput) == 1) sim$cardiacOutput
    else if (is.null(sim$bodySteps) && !is.null(sim$Qco)) sim$Qco else bodies[[i]]$Q_cardiac)
  taken <- lapply(stats::setNames(setdiff(shown, "oxygen"), setdiff(shown, "oxygen")), function(g) {
    y <- sim$state[[g]]
    blood <- perBody(function(b) {
      props <- gasPropertiesOf(b)
      props$lambda_blood[props$gas == g] * (1 - gasShunt(b))
    })
    blood * Qco * perRow(function(i) (y[i, 2] - gasMixedVenous(y[i, ], bodies[[i]])) / 100) / lungs
  })
  # The carbon dioxide leaves in ALL the gas exhaled, E = VA + max(-u, 0)
  # (coupledProp() in R/advanceClosedFormGas.R): while the blood gives back
  # more gas than it takes (u < 0, nitrous oxide's washout) the gas pushed
  # out of the alveoli carries carbon dioxide to the absorber too.  u is the
  # agents' uptake plus the oxygen consumed less the carbon dioxide excreted,
  # solved with E as the engine solves it, the change in what the alveolar
  # gas holds left out (Devin's review of PR 1188).
  agents <- if (length(taken) > 0) Reduce(`+`, taken) else rep(0, n)
  absorbed <- perRow(function(i) {
    VA <- (1 - gasDeadSpace(bodies[[i]], deadSpace)) * sim$ventilation[[i]]
    perLitre <- gasStpdFactor(bodies[[i]]$temperature) / 1000 / lungs[[i]] *
      gasCO2Excretion(sim$carbonDioxide[i, 1], bodies[[i]], 1)
    u0 <- agents[[i]] + oxygenUsed[[i]] - perLitre * VA
    u <- if (u0 >= 0 || perLitre >= 1) u0 else u0 / (1 - perLitre)
    perLitre * (VA + max(-u, 0))
  })
  taken <- lapply(taken, function(x) x * toFlowmeter)
  loss <- c(list(oxygen = oxygenUsed * toFlowmeter, carbonDioxide = absorbed * toFlowmeter), taken)
  # Nothing leaves a circle the patient is not breathing from: before the
  # ventilator starts, or with the ventilation at 0 (the same audit)
  still <- !(sim$ventilation > 0)
  loss <- lapply(loss, function(x) { x[still] <- 0; x })

  list(time = sim$timeLine, gases = gases,
       mac = if (length(setdiff(shown, "oxygen")) > 0) gasEndTidalMac(sim) else rep(0, n),
       temperature = vapply(bodies, function(b)
         if (is.null(b$temperature)) PHYSIOLOGY_TEMPERATURE_DEFAULT else b$temperature, numeric(1)),
       etCO2 = bloodGases$PETCO2,
       spo2 = if (is.null(oxygen)) NULL else oxygen$SaO2,
       paO2 = if (is.null(oxygen)) NULL else oxygen$shown,
       ventilation = sim$ventilation,
       # The carbon dioxide the absorber takes is not a loss from the circle:
       # the patient put it there.  The patient's net uptake is the oxygen and
       # the agents less the carbon dioxide excreted, the absorber takes that
       # carbon dioxide, and the two cancel, so what the fresh gas must
       # replace is the oxygen consumed and the agents taken up.  That is the
       # flow below which the engine's circuit runs short (gasCircuitBlend():
       # Q < u + MV cE), 0.27 L/min where the sum with the carbon dioxide read
       # 0.48 (Devin's round-5 audit, V-01).  The carbon dioxide absorbed
       # stays among the parts, shown and not added.
       loss = loss, lossTotal = Reduce(`+`, loss[names(loss) != "carbonDioxide"]))
}

#' The summed end-tidal MAC of a run, as the plot's MAC panel shows it
#'
#' The alveolar MAC with the alveolar dead space's share of the inspired MAC
#' (\code{gasEndTidalShown()}; MAC is linear in the tensions), each agent's
#' MAC at the patient's age and the temperature in force.
#' @param sim \code{simulateGases()}'s value
#' @returns one value per row of the time line
#' @keywords internal
gasEndTidalMac <- function(sim)
{
  n <- length(sim$timeLine)
  bodies <- if (is.null(sim$bodySteps)) list(sim$body) else sim$bodySteps$body
  bodyRow <- if (is.null(sim$bodyRow)) rep(1L, n) else sim$bodyRow
  alveolar <- gasMacSum(sim$state, 2L, bodyRow, bodies, sim$age)
  if (isTRUE(sim$body$volumesAsStated)) return(alveolar)
  # the inspired gas on the alveolar gas's scale (gasInspiredOn())
  inspiredState <- sim$state
  for (g in names(inspiredState))
    inspiredState[[g]][, 1] <- gasInspiredOn(sim, g, "alveolar")
  d <- gasAlveolarDeadSpace(gasDeadSpaceRows(sim))
  if (!is.null(sim$ventilation)) d[!(sim$ventilation > 0)] <- 0
  (1 - d) * alveolar + d * gasMacSum(inspiredState, 1L, bodyRow, bodies, sim$age)
}

#' The machine's settings in force at given times
#'
#' Each flowmeter's flow and each vaporizer's setting as entered in the dose
#' table (never multiplied by the engine's expansion: what the user sees is
#' what the user set), the ventilation set and whether it is compensated.
#'
#' @param split the gas rows by setting (\code{gasSplitSettings()})
#' @param times minutes
#' @param volatile the volatile agents of the run
#' @returns a list: \code{flows} (nitrousOxide, air, oxygen), \code{freshGas}
#'   (their total), \code{vaporizers} (by agent), \code{ventilationSet},
#'   \code{compensated}
#' @keywords internal
gasMachineSettings <- function(split, times, volatile = character(0))
{
  at <- function(setting) vapply(times, function(t) settingAt(split[[setting]], t), numeric(1))
  flows <- lapply(stats::setNames(nm = c("nitrousOxide", "air", "oxygen")), at)
  list(flows = flows, freshGas = Reduce(`+`, flows),
       vaporizers = lapply(stats::setNames(nm = volatile), at),
       ventilationSet = at("ventilation"),
       compensated = at(GAS_COMPENSATED_SETTING) > 0)
}
