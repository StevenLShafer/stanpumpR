# -----------------------------------------------------------------------------
# Provenance
# ----------
# Drafted by Claude Code (Claude Opus 5), 2026-09-02, at the request of
# Steven L. Shafer.  Implements the GasMan(R)-style inhaled-gas model described
# in R/gasProperties.R.  Nothing here comes from GasMan's binary or UI; some
# specific defaults (cardiac output and ventilation scaling,
# R/gasProperties.R) are read from the GasDoc.cpp/gasman_api SOURCE FILES
# GasMan's authors released under GPL-3.0 at github.com/rasman/gasmanonline,
# as noted where each is used.  That repository also holds the desktop and web
# application's source (src/gasman_main), so GasMan is not closed source, as
# this header said until 2026-11-23. The rest of
# the structure here follows the peer-reviewed literature, not any GasMan
# source.
#
# STATUS: run and verified on R 4.6.1 by tests/testthat/test-gas-engine.R --
# the closed-form advance agrees with an independent RK4 integration of the same
# ODEs, single-compartment analytic limits are reproduced, and steady states
# match hand calculation. Also run against GasMan's own C++ (built from the
# released gasmanonline/gasman_api source, commit d3a2dd3) on five scenarios:
# worst difference 2.9% of peak against GasMan C++ and well under 1% against
# the analytic limit (`inst/validation/VALIDATION.md`, "Run against GasMan
# itself"), for both the semi-closed and ideal circuits. Still untested: the
# open and closed circuits, liquid injection, flush, agents other than
# sevoflurane/isoflurane/desflurane/nitrous oxide, and the web/desktop editions
# (only the API build was run).
# -----------------------------------------------------------------------------
#
# THE EQUATIONS
# =============
#
# (The equations of this header are the base engine's.  As built since, the
# tissues are fed ARTERIAL blood, (1 - s) alveolar + s mixed venous for a
# shunt s, the alveolar uptake is by (1 - s) Qco, the fresh gas carries the
# humidity ratio, and carbon dioxide is a state: gasSystemSoluble(),
# gasArterial(), R/gasCarbonDioxide.R, and the whole statement in
# docs/gas-engine-mathematics.tex.)
#
# State, per soluble gas i (nitrous oxide, sevoflurane, isoflurane,
# desflurane, nitrogen),
# all as gas tensions in % of 1 atmosphere:
#
#     y_i = [ F_circ , F_alv , F_brain , F_muscle , F_fat ]
#
# Segment inputs, held constant between dose-table change points:
#
#     Q    = Q_air + Q_O2 + Q_N2O           total fresh gas flow, L/min
#     MV                                    minute ventilation, L/min: what the
#                                           user enters as "ventilation"
#     VA   = MV (1 - d)                     alveolar ventilation, L/min, with
#                                           d the dead-space fraction, 0.3
#     Qco                                   cardiac output, L/min
#     F_fgf,i                               fresh-gas fraction of gas i, %
#
# Fresh gas composition.  The vaporisers add vapour to the fresh gas stream, so
# the carrier gases are diluted by the vapour they displace:
#
#     carrier    = 1 - (F_vap,sevo + F_vap,iso)/100
#     F_fgf,O2   = 100 * carrier * (Q_O2 + 0.2093 Q_air) / Q
#     F_fgf,N2   = 100 * carrier * (0.7807 Q_air)        / Q
#     F_fgf,N2O  = 100 * carrier * (Q_N2O)               / Q
#     F_fgf,sevo = F_vap,sevo         (already a % of 1 atm)
#
# 0.2093 + 0.7807 is 0.99, not 1 (AIR_FRACTION_O2 and AIR_FRACTION_N2 in
# gasProperties.R).  The remaining 1% of air, mostly argon, is not carried:
# it is neither lumped into nitrogen nor normalised away.  An air flow counts
# in full in Q but puts only 99% of itself into the carried fractions, and the
# initial state (room air) is 78.07% nitrogen and 20.93% oxygen, summing to 99.
#
# The vapour displaces carrier gas within Q; it does not add to Q.  GasMan has
# an option (off by default) that instead adds the vapour's own volume, raising
# the effective fresh gas flow by 1 / (1 - F_vap/100).  That option has no
# counterpart here.  (Both notes: Claude Code, 2026-10-09,
# from audit findings F08 and F13.)
#
# (1) CIRCUIT.  Two models, chosen by the `circuit` argument.
#
#     "ideal" -- THE DEFAULT since 2026-10-05, at Shafer's direction: "the ideal
#     circuit is real life".  A circle system's valves keep exhaled gas out of
#     the inspiratory limb, so every litre of fresh gas is inspired and exhaled
#     gas only makes up the shortfall:
#
#         Q >= MV:   F_circ = F_fgf                           no rebreathing
#         Q <  MV:   F_circ = f F_fgf + (1 - f) F_alv,        f = Q / (VA + Q d)
#
#     There is a threshold at Q = MV, the MINUTE ventilation, above which the
#     patient inspires fresh gas and nothing else, and there is no circuit
#     volume and so no lag.  (With the uptake coupling and oxygen consumption
#     on, as they are by default, (4a) below moves the threshold to
#     Q = MV + max(u, 0), u the summed uptake; gasCircuitBlend() is the rule
#     the engine runs.  Q = MV is the u = 0 case and the usual rule of thumb.)
#
#     Where f comes from.  Below the threshold the patient inspires all the
#     fresh gas and makes up the rest with exhaled gas:
#         MV F_circ = Q F_fgf + (MV - Q) F_exhaled.
#     Exhaled gas is not alveolar gas.  A fraction d of every breath only
#     reaches the dead space and comes back unchanged, so
#         MV F_exhaled = VA F_alv + d MV F_circ.
#     Eliminating F_exhaled gives the line above; f rises from 0 at Q = 0 to
#     exactly 1 at Q = MV.
#
#     With d = 0 this is GasMan's "Ideal" circuit (GasDoc.cpp, IDEAL_CKT),
#     whose threshold is at Q = VA because GasMan has no dead space: its
#     ventilation IS alveolar ventilation.  The dead space, and with it the
#     threshold at minute ventilation, is stanpumpR's (Shafer, 2026-10-05: "the
#     user sets minute ventilation, not alveolar ventilation ... set dead space
#     at 30% of minute ventilation").  Pass deadSpace = 0 to compare with
#     GasMan.
#
#     Reference supplied by Shafer: Feldman JM, Lampotang S, Hendrickx J.  Is
#     rebreathing prevented when FGF equals MV?  APSF, 20 October 2022.
#     https://www.apsf.org/article/is-rebreathing-prevented-when-fgf-equals-mv/
#     It supports the threshold as a rule of thumb, and adds two cautions that
#     this model does not capture: the real threshold sits slightly above or
#     below minute ventilation depending on the workstation, and after a change
#     of setting the gas already in the circuit takes a little time to mix out.
#     The article's threshold is MINUTE ventilation, which is where this model
#     puts it.
#
#     F_circ is then not a
#     state but a function of F_alv, and substituting it into (2) leaves a
#     four-state system per gas; the circuit entry of the state vector is filled
#     in afterwards so that everything downstream still finds it.
#
#     "semi-closed" -- GasMan's own default, and this engine's until that date.
#     The whole circuit is ONE WELL-MIXED VOLUME: fresh gas enters at the
#     flowmeter/vaporiser composition and is vented at circuit
#     composition; exhaled gas returns at alveolar composition.
#
#         V_circ dF_circ/dt = Q (F_fgf - F_circ) + VA (F_alv - F_circ)
#
#     At steady state F_circ = (Q F_fgf + VA F_alv) / (Q + VA), a smooth
#     weighted average with no threshold at Q = VA: because fresh and exhaled
#     gas are stirred together before any is vented, some fresh gas is always
#     thrown away and some exhaled gas always rebreathed, at any flow.  With
#     Q = VA the patient still inspires half exhaled gas.  The two models agree
#     as Q -> 0 and differ most at Q = VA.  Kept for comparison with GasMan.
#
# (2) ALVEOLAR, soluble gases.  Ventilation exchanges with the circuit; blood
#     removes gas in proportion to the alveolar-to-mixed-venous gradient.
#     Mixed venous tension is the blood-flow-weighted mean of tissue tensions:
#
#         F_v = f_brain F_brain + f_muscle F_muscle + f_fat F_fat
#
#         V_alv dF_alv/dt = VA (F_circ - F_alv) - lambda_b Qco (F_alv - F_v)
#
#     One well-mixed lung, ventilation and perfusion matched throughout.  A
#     real lung's ventilation-perfusion scatter lowers arterial tension below
#     alveolar for the more soluble agents (Peyton; Gemini's gas-engine audit
#     of 2026-11-23, E-02 and F-04; ChatGPT's, F-01).  DECIDED (Shafer,
#     2026-11-25): the single mixed lung stays.  He accepts Peyton's
#     measurements ("data are data") but has concerns about his mathematics of
#     uptake and distribution, so Peyton's papers (PMIDs 11408406, 11408407,
#     11408408, 18292675, 21270630; papers/pending-work.csv) are to be read and
#     his model checked FIRST, and a two-region lung is built only if that
#     mathematics checks out.  One point for the check: 11408408's abstract says
#     models built on the expired and on the inspired distribution of alveolar
#     ventilation give quantitatively different arterial oxygen tensions.
#
# (3) TISSUES, t in {brain, muscle, fat}, flow-limited (perfusion-limited).
#     Tissue capacity is V_t * lambda_t/gas; delivery is Q_t * lambda_b/gas
#     times the arterial-to-tissue gradient, with Q_t = f_t * Qco:
#
#         V_t lambda_t/gas dF_t/dt = Q_t lambda_b/gas (F_alv - F_t)
#
# (4) OXYGEN is gas phase only -- it is consumed metabolically and binds
#     haemoglobin nonlinearly, so it has no partition coefficient and no tissue
#     compartment.  A constant sink VO2 (L/min) removes volume from the
#     alveolar gas.  This sink exists whether or not nitrous oxide is present.
#     VO2 here is gasOxygenUptake(body): the body's oxygen consumption, an
#     STPD volume, at body temperature in the engine's unit of pressure,
#     1.21 times it at 37 C (gasStpdFactor(), 2026-11-28; until then the
#     STPD volume was subtracted unconverted).
#
#         V_circ dF_circ/dt = Q (F_fgf - F_circ) + VA (F_alv - F_circ)
#         V_alv  dF_alv/dt  = VA (F_circ - F_alv) - 100 VO2
#
#     At steady state this gives F_alv,O2 = F_circ,O2 - 100 VO2 / VA, about
#     14% on room air at 4 L/min -- the correct alveolar oxygen tension falls
#     out of the mass balance rather than being asserted.
#
# (4a) OXYGEN AND THE GAS VOLUME (2026-10-05; `oxygenUptake`, on by default).
#     The sink above removes oxygen from the oxygen fraction but not from the
#     VOLUME, so with nothing else done the fractions stop adding up: 0.3 L/min
#     of oxygen with 1 L/min of nitrous oxide settled at 5% oxygen, 74% nitrous
#     oxide and no nitrogen.  Oxygen consumed is volume lost, exactly as agent
#     taken up is, and it enters the same coupling term, with carbon dioxide
#     accounted for where it actually goes:
#
#       * In the ALVEOLI, carbon dioxide replaces most of the oxygen taken up.
#         Alveolar gas therefore shrinks by VO2 - VCO2 = VO2 (1 - RQ), and that
#         is what is added to the summed uptake u of the other gases.
#       * Carbon dioxide was not carried as a gas until 2026-11-29: its
#         alveolar fraction was taken at its steady value, 100 VCO2 / VA
#         (about 5%), so the fractions that ARE carried sum to 100 less that
#         in the alveoli.  It is now a state of its own (R/gasCarbonDioxide.R)
#         and its excretion, not its production, enters here; GasMan's mode
#         keeps the steady value.
#       * In the CIRCUIT, the absorber strips the carbon dioxide from the
#         exhaled gas that is rebreathed.  That gas shrinks by the carbon
#         dioxide it held, c_E = VCO2 / MV of its volume, and the fractions of
#         everything else in it rise to match; inspired gas sums to 100.
#
#     The ideal-circuit blend becomes, with u+ the uptake when positive,
#         Q >= MV + u+ :  F_circ = F_fgf
#         otherwise    :  F_circ = f F_fgf + g F_alv
#             k = (MV + u+ - Q) / (MV (1 - c_E))      rebreathed, per unit exhaled
#             f = Q / D,   g = k VA / D,   D = (MV + u+) - k (MV - VA)
#     which is the earlier f = Q / (VA + Q d), g = 1 - f when u and c_E are zero.
#     The patient now inspires MV + u+ and exhales MV, so the fresh gas flow
#     that stops rebreathing is the minute ventilation plus what is taken up.
#
#     THE CLOSED CIRCUIT (Carbon's third UI audit, 2026-11-15, H2).  k is the
#     share of the exhaled gas that is rebreathed, so it cannot exceed one.
#     It does when Q < u+ + VCO2 (= u+ + c_E MV): the fresh gas no longer
#     covers what the patient takes up, oxygen included.  Every litre exhaled
#     is then rebreathed, nothing is vented, and the circuit still falls short;
#     a real reservoir bag empties.  Until this date k was left above one, so
#     more gas was rebreathed than was exhaled, at the exhaled composition:
#     gas made from nothing.  With no oxygen flow (Q = 0) and 4.6 L/min of
#     ventilation at 70 kg it made 0.25 L/min, the oxygen consumed; nitrogen
#     rose past 100% of an atmosphere in the first minutes, the uptake
#     coupling then fed on it (make-up gas at more than 100% adds more than
#     it replaces), alveolar nitrogen reached 142% on a day's plot, and on a
#     three-day plot the states overflowed and the gas panels vanished
#     ("missing value where TRUE/FALSE needed").  Now k is held at one and the
#     alveoli receive only what the circuit has, the fresh gas and the
#     rebreathed gas less the dead space's share,
#         Q + MV (1 - c_E) - (MV - VA) = Q + VA - VCO2,
#     whose composition is F_circ = (Q F_fgf + VA F_alv) / (Q + VA - VCO2).
#     Each gas then gains only what the fresh gas brings and loses only what
#     the blood takes up: the circuit and the patient are one closed system,
#     and nothing is created.  The volume deficit is not modelled (the
#     alveolar volume is fixed), so it appears as tensions summing to less
#     than an atmosphere rather than as a bag emptying.  The same holds in
#     apnoea (MV = 0), where the alveoli draw the uptake from the fresh gas as
#     far as it goes and no further.  gasCircuitBlend() returns the share of
#     the alveoli's demand that the circuit meets as `supply`.
#
#     On emergence (u < 0) the alveoli push gas out, -u L/min at alveolar
#     composition, and that gas is in the circuit too.  Below the threshold
#     the circuit vents it first, rebreathing the exhaled gas, and vents more
#     than it in all (Q - VCO2 - u >= -u while k <= 1).  Once the circuit is
#     closed that is no longer so: everything exhaled is rebreathed, and the
#     pushed-out gas is rebreathed as far as the shortfall needs,
#         r = min(MV + u+ - Q - MV (1 - c_E), -u)     (u+ = 0 here),
#     only the rest, -u - r = max(0, Q - VCO2 - u), being vented, which is
#     the circuit's surplus and nothing while it is short.  The alveoli then
#     receive D = Q + VA - VCO2 + r, at
#         F_circ = (Q F_fgf + (VA + r) F_alv) / D,
#     all of VA again (supply 1) while the pushed-out gas covers the
#     shortfall.  Until 2026-11-15 r was zero, so all of the pushed-out gas
#     was vented, and a washout of nitrous oxide into a closed circuit lost
#     every gas at -u times its alveolar tension, though nothing left the
#     circuit (CodeRabbit on PR #730).  The change is confined to k > 1 with
#     u < 0, and is continuous at k = 1, where r is zero.
#
#     In the steady state the gas vented is the fresh gas less the oxygen
#     consumed: with 0.3 + 1.0 L/min in and 0.21 L/min consumed, 1.09 L/min
#     leaves as 92% nitrous oxide and 8% oxygen (dry, carbon dioxide aside).
#
#     GasMan does none of this: it has no oxygen.  Pass oxygenUptake = FALSE to
#     compare with it.
#
# (5) MAC, summed over the potent agents, using the ALVEOLAR tension and the
#     age-adjusted MAC (at the body temperature in force):
#
#         MAC_total = sum_i F_alveolar,i / MAC_i(age)
#
#     MAC is defined at the end-tidal concentration, so this is the summed
#     end-tidal MAC (see "(5) MAC" in the loop below, which says why).  Until
#     2026-11-24 this header said the brain (vessel-rich) tension, which an
#     earlier version used (Gemini's gas-engine audit of 2026-11-23, C-04).
#     DECIDED (Shafer, 2026-11-25; C-04, D-05): the MAC panel's "effect
#     site" line is the summed brain (vessel-rich group) MAC,
#     sum_i F_brain,i / MAC_i(age), built the same day (gasBrainMac(), read
#     by gasDrugEntries()); its "plasma" line, the end-tidal MAC, and the time
#     until threshold, read off end-tidal, were left unchanged that day.
#     Shafer: "I think Ted Eger would have approved."  Until then both lines
#     were the end-tidal MAC.  With the default line types (plasma blank,
#     effect site solid) the panel shows the brain MAC, as an agent's panel
#     shows its brain tension.
#     DECIDED (Shafer, 2027-01-02: "Switch MAC to brain"): the panel's time
#     until threshold reads the brain MAC too (macRecoveryTime() in
#     R/gasRecovery.R, which says what it read before and by how much the two
#     differ).  The series this engine returns as Drug "MAC" is still the
#     end-tidal MAC: it is what a machine displays (R/gasMachine.R) and what
#     the gas API's MAC column is documented as.
#
# LINEARITY AND THE METHOD OF SOLUTION
# ====================================
# For fixed (Q, VA, Qco) every equation above is linear in the state, so each
# segment is
#         dy/dt = A y + b
# with A and b constant.  This has the exact solution
#         y(t+dt) = e^{A dt} y(t) + A^{-1}(e^{A dt} - I) b
# obtained here in one step from the augmented matrix
#         M = [[A, b], [0, 0]]
#         expm(M dt) = [[ e^{A dt} , A^{-1}(e^{A dt}-I) b ],
#                       [ 0        , 1                    ]]
# a form that stays correct when A is singular.  No numerical ODE solver is
# used, preserving the closed-form invariant of the rest of the package.
#
# Note what is and is not linear.  The VAPORISER SETTING enters only b, so
# doubling it doubles the whole trajectory, brain compartment included.  FRESH
# GAS FLOW AND VENTILATION enter A: they change the eigenvalues, hence the
# shape of the curve and not merely its scale.  That is why no coefficient can
# be precomputed and then scaled by a rate, the way p_coef_infusion_l1 is for
# intravenous drugs -- A must be re-exponentiated whenever those settings
# change.  Since they are piecewise-constant values the user types into the
# dose table, the segments are known in advance and no iteration is required.
#
# The gases are independent of one another GIVEN Q and VA, so the full system is
# block diagonal and each gas is advanced as its own 5x5 (2x2 for oxygen).  They
# are still coupled through the dose table, because total fresh gas flow is the
# sum of the air, oxygen and nitrous oxide rows -- which is why they must be
# simulated as one group and cannot be diffed drug by drug the way
# processdoseTable() diffs the intravenous drugs.
#
# The one term that would break linearity is the volume change from bulk gas
# uptake -- the concentration and second gas effect.  It is NOT implemented
# here yet.
#
# UPDATE (2026-10-09, Claude Code, from audit finding F07):
# that sentence is historical.  The term is implemented (`uptakeEffect`, on by
# default), and it does break linearity: the summed uptake depends on the
# state.  The engine keeps each SUB-STEP linear by holding the summed uptake
# (and the ideal-circuit blend that depends on it) at its value at the start of
# the sub-step, advances the sub-step exactly by matrix exponential, and
# recomputes the uptake for the next one.  Propagation within a sub-step is
# exact; the coupling between sub-steps is first order in dt.  The result is
# therefore NOT independent of the step size.  Until 2026-11-23 the step was
# set by `resolution` alone (about maximum / 600 by default), and measured
# against the same engine at a 40-fold finer step it gave under 0.003
# percentage points in the scenarios without nitrous oxide but, with 4 L/min
# nitrous oxide in 6 L/min, first plotted alveolar values low by about 1.5% of
# their value on a 60-minute plot, 6% on 240 minutes and 13% on 1440, fading
# below 1% within 1, 2 and 12 minutes.  Since 2026-11-23 (ChatGPT's gas-engine
# audit, A-03) the sub-steps start at GAS_STEP_FIRST (0.01 minute) at each
# change of setting and grow by GAS_STEP_GROWTH (1.1) until they reach
# maximum / resolution (gasSubSteps()), so each is about a tenth of the time
# since the change.  Measured against a reference starting at 0.0005 minute
# and growing by 1.02 to a twentieth of the plot's step, in that induction,
# its emergence, and the same in a 4 kg infant, on plots of an hour, a day
# and a week: the largest error at any plotted point was 0.36% of the reading
# (0.59% in the infant; 0.67% at 0.136 minute in a 3-month-old 4 kg infant at
# its default 0.67 L/min against a finer reference, ChatGPT's round-2 gas
# audit, B-01), against 1.6%, 13.4% and 6.3% before, for 15 to 130
# more steps than the 601.  In the audit's matched ideal-circuit sevoflurane case the
# 30-minute alveolar value moves from 1.71176014% with 31 steps to
# 1.71178091% with 2401, against 1.71178112% from an independent ODE solver.
# See the Integration section of inst/app-help/models/gas-engine.md.
#
# CORRECTION (2026-09-03): an earlier version of this comment said it was
# unresolved whether GasMan models it, and a later one said GasMan does not.
# Both were wrong.  GasMan does model it, in GasDoc.cpp::Calc, under the names
# "uptake effect" and "Correct for constant lung capacity" rather than
# "concentration effect" -- which is why a grep for the usual term found
# nothing and produced the wrong conclusion:
#
#     if (samp.m_bUptEnb) {
#         if (fTotUptake > 0.0F)  f += fResults[CKT] * fTotUptake;   // inducing
#         else                    f += fResults[ALV] * fTotUptake;   // emerging
#     }
#     fTarget[ALV] = f / g;
#
# and fTotUptake is summed across ALL gases before being handed to each one, so
# nitrous oxide's uptake augments a volatile's alveolar tension.  That is the
# second gas effect, and it is on by default (m_bRtnEnb = m_bUptEnb = true).
#
# It must therefore be implemented for the GasMan baseline to be a baseline.
# -----------------------------------------------------------------------------


#' Matrix exponential by scaling and squaring with a \[6/6\] Pade approximant
#'
#' Written out rather than taken from a package, to keep the engine
#' dependency-free in the same spirit as \code{cube.R}.
#'
#' @param A a square numeric matrix
#' @returns the matrix exponential of \code{A}
#' @keywords internal
expmPade <- function(A)
{
  n <- nrow(A)
  normA <- max(rowSums(abs(A)))
  # a rate that is not finite names itself here, not as seq_len(Inf) below
  # (Devin's audit for Charles Minto)
  if (!is.finite(normA)) stop("The gas engine's rate matrix is not finite.", call. = FALSE)
  if (normA == 0) return(diag(n))

  # Scale so that the norm of A/2^s is comfortably below 1, where the Pade
  # approximant is accurate, then undo the scaling by repeated squaring.
  s  <- max(0, ceiling(log2(normA)) + 1)
  As <- A / 2^s

  I  <- diag(n)
  N  <- I
  D  <- I
  Ak <- I
  ck <- 1
  q  <- 6
  for (k in 1:q)
  {
    ck <- ck * (q - k + 1) / ((2 * q - k + 1) * k)
    Ak <- Ak %*% As
    N  <- N + ck * Ak
    D  <- D + (-1)^k * ck * Ak
  }
  E <- solve(D, N)

  for (i in seq_len(s)) E <- E %*% E
  E
}


# -----------------------------------------------------------------------------
# The uptake coupling: the concentration and second gas effect
# -----------------------------------------------------------------------------
# Gas taken up by blood leaves a volume deficit in the alveolus.  On induction
# that deficit draws replacement gas in from the circuit, concentrating whatever
# else is there; on emergence the flow reverses.  Because the deficit is summed
# over ALL gases, nitrous oxide's uptake augments a volatile's alveolar tension.
# That is the second gas effect, and GasMan models it (m_bUptEnb, defaulting
# true) -- see the note at the head of this file.
#
# Uptake of gas i into tissue t, in L/min, is the volume the tissue gains:
#
#     V_t * lambda_t/gas * dF_t/dt / 100
#       = V_t * lambda_t/gas * k_t * (F_alv - F_t) / 100
#       = Q_t * lambda_blood * (F_alv - F_t) / 100        since k_t = Q_t*lb/(V_t*ltg)
#
# Summing over the three tissue groups collapses to the classical Fick form
#
#     uptake_i = lambda_blood,i * Qco * (F_alv,i - F_ven,i) / 100
#
# with F_ven the blood-flow-weighted mean tissue tension.  The /100 is because
# tensions are carried as percent of one atmosphere.
#
# NOTE ON OXYGEN.  Oxygen is carried here as a two-state gas with no tissue
# compartments, so it contributes nothing to the sum, and it does not RECEIVE
# the term either.  GasMan does not model oxygen at all, so there is no
# reference for what it should do, and applying the correction to it would be an
# untestable deviation.  Physically the volume loss must concentrate alveolar
# oxygen as well, so this is a known simplification rather than a settled
# question -- revisit it once the soluble gases are validated.

#' Blood-flow-weighted mixed venous tension for one soluble gas
#'
#' @param y state vector for one soluble gas, \code{[circ, alv, brain, muscle, fat]}
#' @param body geometry from \code{getGasBody()}
#' @returns mixed venous tension, percent of one atmosphere
gasMixedVenous <- function(y, body)
{
  sum(y[3:gasStateCount(body)] * gasTissueShares(body))
}


#' The tissue groups of the gas body, in state order
#'
#' States 3, 4 and 5 are the vessel-rich group, muscle and fat.  When the
#' cardiac-output slider has moved (\code{gasBodyPhysiology()}), the brain and
#' heart are state 3 -- still the effect site, reported as "Brain" -- and the
#' rest of the vessel-rich group is a sixth state, so that the flow the brain
#' keeps in a low output is not spread over the kidneys, liver and gut.  Its
#' tissue:gas partition coefficient is the vessel-rich group's.
#'
#' @param body output of \code{getGasBody()}, possibly through
#'   \code{gasBodyPhysiology()}
#' @returns \code{gasTissueShares()}: the share of cardiac output of each;
#'   \code{gasTissueVolumes()}: their volumes, L; \code{gasStateCount()}: the
#'   number of states of a soluble gas, 5 or 6
#' @keywords internal
gasTissueShares <- function(body)
{
  f <- c(brain = body$f_brain, muscle = body$f_muscle, fat = body$f_fat)
  if (!is.null(body$f_vrgRest)) f <- c(f, vrgRest = body$f_vrgRest)
  f
}

#' @rdname gasTissueShares
#' @keywords internal
gasTissueVolumes <- function(body)
{
  v <- c(brain = body$V_brain, muscle = body$V_muscle, fat = body$V_fat)
  if (!is.null(body$f_vrgRest)) v <- c(v, vrgRest = body$V_vrgRest)
  v
}

#' @rdname gasTissueShares
#' @keywords internal
gasStateCount <- function(body) 2L + length(gasTissueShares(body))


#' Total uptake summed over every soluble gas
#'
#' GasMan's \code{fTotUptake}: positive while gas is being taken up, negative
#' during washout.  Oxygen is excluded -- see the note above.
#'
#' @param state named list of per-gas state vectors
#' @param props gas property table from \code{getGasProperties()}
#' @param body geometry from \code{getGasBody()}
#' @param Qco cardiac output, L/min
#' @returns total uptake in L/min, at the ambient pressure of the body's
#'   altitude
gasTotalUptake <- function(state, props, body, Qco)
{
  total <- 0
  for (g in props$gas)
  {
    if (g == "oxygen") next
    y  <- state[[g]]
    lb <- props$lambda_blood[props$gas == g]
    total <- total + lb * (1 - gasShunt(body)) * Qco *
      (y[[2]] - gasMixedVenous(y, body)) / 100
  }
  # A volume in the lungs at the body's altitude: the same amount takes up
  # more room where the dry gases share less pressure (gasLungPressureRatio())
  total / gasLungPressureRatio(body)
}


#' Fraction of inspired gas that is fresh gas, for the ideal circuit
#'
#' One when fresh gas flow meets or exceeds MINUTE ventilation -- no rebreathing
#' -- and \code{Q / (VA + Q d)} below that, with \code{d = 1 - VA / MV} the
#' dead-space fraction; see the file header for the derivation.  With no dead
#' space this is \code{Q / VA}, GasMan's ideal circuit.  Always one for an open
#' circuit.
#'
#' @param Q total fresh gas flow, L/min
#' @param VA alveolar ventilation, L/min
#' @param circuit "ideal" or "open"
#' @param MV minute ventilation, L/min; defaults to \code{VA}, i.e. no dead space
#' @returns a number between 0 and 1
#' @keywords internal
gasFreshFraction <- function(Q, VA, circuit = "ideal", MV = VA)
{
  gasCircuitBlend(Q, VA, MV, circuit)$fresh
}


#' Inspired gas in the ideal circuit, as a blend of fresh and alveolar gas
#'
#' \code{F_circ = fresh * F_fgf + alveolar * F_alv}.  See (1) and (4a) in the
#' file header.  With no uptake and no carbon dioxide the two weights sum to
#' one; with carbon dioxide absorbed from the rebreathed gas they sum to a
#' little more, because the alveolar fractions they multiply sum to a little
#' less than 100.
#'
#' @param Q total fresh gas flow, L/min
#' @param VA alveolar ventilation, L/min
#' @param MV minute ventilation, L/min
#' @param circuit "ideal" or "open"
#' @param u summed uptake of gas from the alveoli, L/min; only a positive value
#'   adds to what is inspired.  A negative value is gas pushed out of the
#'   alveoli, which a closed circuit rebreathes as far as its shortfall needs.
#' @param cE carbon dioxide as a fraction of exhaled gas, removed from whatever
#'   is rebreathed.  Capped at \code{GAS_MAX_EXHALED_CO2}, which keeps the blend
#'   physical at any ventilation.
#' @returns a list with \code{fresh} and \code{alveolar}, the composition of
#'   what is inspired, and \code{supply}, the share of what the alveoli draw
#'   from the circuit (\code{VA + u+}) that it can give them: one, unless the
#'   fresh gas is less than the uptake and the carbon dioxide absorbed, when
#'   the circuit is closed and the gas pushed out of the alveoli (a negative
#'   \code{u}) does not make up the difference (see THE CLOSED CIRCUIT in the
#'   file header)
#' @keywords internal
gasCircuitBlend <- function(Q, VA, MV = VA, circuit = "ideal", u = 0, cE = 0, parts = FALSE)
{
  # the three weights alone unless the reservoir's parts are asked for
  if (!parts) return(gasCircuitBlend(Q, VA, MV, circuit, u, cE, parts = TRUE)[c("fresh", "alveolar", "supply")])
  inspired <- MV + max(u, 0)
  if (circuit == "open" || Q >= inspired)
    return(list(fresh = 1, alveolar = 0, supply = 1, k = 0,
                W = MV * (1 - min(max(cE, 0), GAS_MAX_EXHALED_CO2)), pushedBack = 0,
                total = inspired))
  # Apnoea: nothing is exhaled, so the uptake is drawn from the fresh gas,
  # and only as far as it goes.  Until 2026-11-15 the whole uptake was drawn
  # at the fresh gas's composition whatever the flow, so with no flow a
  # vaporiser's setting was drawn into the lungs from nowhere (Carbon's third
  # UI audit, 2026-11-15, H2).
  if (MV <= 0)
    return(list(fresh = 1, alveolar = 0, supply = Q / inspired, k = 0, W = 0,
                pushedBack = 0, total = Q))
  cE <- min(max(cE, 0), GAS_MAX_EXHALED_CO2)
  k <- (inspired - Q) / (MV * (1 - cE))
  supply <- 1
  # The gas pushed out of the alveoli and rebreathed, L/min: none unless the
  # circuit is closed (below).
  pushedBack <- 0
  if (k <= 1) {
    D <- inspired - k * (MV - VA)
  } else {
    # k is the share of the exhaled gas rebreathed.  Above one the circuit is
    # closed: all of it is rebreathed (THE CLOSED CIRCUIT in the file header;
    # Carbon's third UI audit, 2026-11-15, H2).  When the summed uptake is
    # negative, the gas pushed out of the alveoli, -u, is in the circuit too,
    # and is rebreathed as far as the shortfall needs; only what is left of
    # it is vented.  Until 2026-11-15 all of it was vented, so a washout into
    # a closed circuit lost gas that went nowhere (CodeRabbit on PR #730).
    # What reaches the alveoli is what there is, Q + VA - VCO2 plus the gas
    # pushed back, at most the VA + u+ they draw.
    k <- 1
    pushedBack <- min(inspired - Q - MV * (1 - cE), max(-u, 0))
    D <- Q + MV * (1 - cE) - (MV - VA) + pushedBack
    supply <- D / (VA + max(u, 0))
  }
  # With cE capped and the dead space under half of the minute ventilation, D
  # is positive; this is a guard against a future change to either, not a
  # branch that runs.
  if (D <= 0) stop("ventilation and dead space do not permit a physical circuit blend")
  # `k`, `W` (the exhaled gas less its carbon dioxide, L/min), `pushedBack`
  # and `total` (the volume inspired, Q + k W + pushedBack) are the parts the
  # circle's reservoir is built from (gasCircleRows())
  W <- MV * (1 - cE)
  list(fresh = Q / D, alveolar = (k * VA + pushedBack) / D, supply = supply,
       k = k, W = W, pushedBack = pushedBack, total = Q + k * W + pushedBack)
}

#' The fresh gas's share of the whole breath, without a reservoir
#'
#' \code{gasCircuitBlend()}'s \code{fresh} is the weight of the fresh gas in
#' the alveolar balance, the dead space's rebreathed gas eliminated from its
#' denominator, so with dead space it is more than the fresh gas's share of
#' the volume inspired; with the circle's reservoir \code{gasCircleRows()}'s
#' weight is already that share.  The Ventilation panel's rebreathed line is
#' one less this (Devin's review of PR 1171: 48 per cent was reported where
#' 57 per cent of the breath was rebreathed, at 2.26 of 5.25 L/min and a dead
#' space of 30 per cent with no reservoir).
#'
#' @param bl \code{gasCircuitBlend(parts = TRUE)}'s value
#' @param Q the fresh gas flow, L/min
#' @returns the share, 0 to 1; 1 where nothing is inspired
#' @keywords internal
gasInspiredFresh <- function(bl, Q)
  if (is.null(bl$total) || !is.finite(bl$total) || bl$total <= 0) 1 else min(Q / bl$total, 1)

#' The volume of the circle's reservoir of exhaled gas, liters
#'
#' @param body a gas body
#' @returns \code{body$circleVolume}, 0 without one
#' @keywords internal
gasCircleVolume <- function(body)
{
  v <- body$circleVolume
  if (is.null(v) || !is.finite(v) || v <= 0) 0 else v
}

#' The alveolar and reservoir rows of a circle with a reservoir
#'
#' THE RESERVOIR (Steven L. Shafer, 2026-12-01: "during exhalation the fresh
#' gas pushes backwards towards the ventilator.  Gas in the ventilator is
#' therefore pushed out ... The net effect is that fresh gas isn't exactly
#' 'mixed'.  Rather, the design is that the fresh gas is preferentially
#' administered to the patient").  The fresh gas goes to the patient first,
#' exactly as in the ideal circuit; what the circle's volume holds is the
#' exhaled gas waiting to be rebreathed, a well-mixed reservoir of volume
#' \code{Vr} that the rebreathed share and the vent both draw from.  So a
#' change at the vaporizer still reaches the inspired gas at once through the
#' fresh gas, and the rebreathed part follows with a time constant of the
#' reservoir's volume over the exhaled flow.
#'
#' With c the reservoir's tension (as it left the lungs, less its carbon
#' dioxide), W the exhaled gas less its carbon dioxide, k the share of it
#' rebreathed, VD the dead space ventilation and T = Q + k W + pushedBack the
#' volume inspired, the inspired gas in the lungs is
#'   I = (Q F_fgf h + k W c + pushedBack F_alv) / T,
#' the alveoli receive the volume \code{Vin} of it, and
#'   Vr dc/dt = (VA + p) F_alv + VD I - (W + p) c:
#' the alveolar gas and the dead space's unchanged inspired gas come in, and
#' W leaves, k of it to the patient and the rest to the scavenger; p is the
#' gas pushed out of the alveoli while the summed uptake is negative, less
#' what a closed circuit sends straight back (0 otherwise).  As Vr goes to
#' 0 with p = 0, c = (VA F_alv + VD I) / W and the inspired gas is the ideal
#' circuit's (\code{gasCircuitBlend()}), which the tests hold it to; with
#' p > 0 the two differ a little, the ideal circuit venting the pushed-out
#' gas unmixed (CodeRabbit on PR 1176).
#'
#' @param bl \code{gasCircuitBlend()}'s value
#' @param Q,VA,MV fresh gas, alveolar and minute ventilation, L/min
#' @param u the summed uptake, L/min
#' @param Ffgf the fresh gas's tension of this gas
#' @param h the humidity ratio
#' @param Va,Vr the alveolar and the reservoir volume, L
#' @returns the weights of the circuit's entry (\code{fresh}, \code{reservoir},
#'   \code{alveolar}) and the coefficients of the alveolar row
#'   (\code{a22}, \code{a2r}, \code{b2}) and the reservoir row (\code{ar2},
#'   \code{arr}, \code{br})
#' @keywords internal
gasCircleRows <- function(bl, Q, VA, MV, u, Ffgf, h, Va, Vr)
{
  VD <- MV - VA
  Vin <- (VA + max(u, 0)) * bl$supply
  rebreathed <- bl$k * bl$W
  # The gas pushed out of the alveoli while the summed uptake is negative
  # (emergence from nitrous oxide) is exhaled into the reservoir with the
  # rest, less what a closed circuit sends straight back, and as much more
  # leaves the reservoir.  Until 2026-12-02 it passed the reservoir by while
  # its carbon dioxide was still taken from W, so the reservoir's gases
  # summed to 100.4% of the pressure available for some minutes after
  # nitrous oxide was turned off (Gemini's round-4 audit, A-01).
  pushedOut <- max(max(-u, 0) - bl$pushedBack, 0)
  if (rebreathed <= 0 && bl$pushedBack <= 0) {
    w <- c(fresh = 1, reservoir = 0, alveolar = 0)
  } else {
    w <- c(fresh = Q, reservoir = rebreathed, alveolar = bl$pushedBack) / bl$total
  }
  list(fresh = w[["fresh"]], reservoir = w[["reservoir"]], alveolar = w[["alveolar"]],
       a22 = Vin * w[["alveolar"]] / Va,
       a2r = Vin * w[["reservoir"]] / Va,
       b2  = Vin * w[["fresh"]] * Ffgf * h / Va,
       ar2 = (VA + pushedOut + VD * w[["alveolar"]]) / Vr,
       arr = (VD * w[["reservoir"]] - bl$W - pushedOut) / Vr,
       br  = VD * w[["fresh"]] * Ffgf * h / Vr)
}


#' System matrix and forcing vector for one soluble gas
#'
#' Implements equations (1), (2) and (3) of the header for the state ordering
#' \code{c(F_circ, F_alv, F_brain, F_muscle, F_fat)}.
#'
#' @param props one row of \code{getGasProperties()}
#' @param body output of \code{getGasBody()}
#' @param Q total fresh gas flow, L/min
#' @param VA alveolar ventilation, L/min
#' @param Qco cardiac output, L/min
#' @param Ffgf fresh-gas fraction of this gas, percent of 1 atm
#' @param totUptake summed uptake of all the gases, L/min, for the coupling
#' @param circuit "ideal" (the default), "semi-closed" or "open"; see the
#'   header.  "open" is the ideal circuit with no rebreathing whatever the flow.
#' @param MV minute ventilation, L/min, which sets where rebreathing stops in
#'   the ideal circuit.  Defaults to \code{VA}: no dead space.
#' @param cE carbon dioxide as a fraction of exhaled gas, absorbed from whatever
#'   is rebreathed; see \code{gasCircuitBlend()}
#' @returns a list with \code{A} (5x5, or 6x6 with the vessel-rich group
#'   split; see \code{gasTissueShares()}), \code{b} and, for the ideal
#'   and open circuits, \code{fresh} and \code{alveolar}: the weights from
#'   which the circuit tension is \code{fresh * Ffgf + alveolar * F_alv}.  They
#'   are NULL for the semi-closed circuit, whose tension is a state.
#' @keywords internal
gasSystemSoluble <- function(props, body, Q, VA, Qco, Ffgf, totUptake = 0,
                             circuit = c("ideal", "semi-closed", "open"),
                             MV = VA, cE = 0)
{
  circuit <- match.arg(circuit)
  lb  <- props$lambda_blood
  ltg <- gasPartitionTissueGas(props)

  Vc <- body$V_circuit
  Va <- body$V_alveolar

  # Blood flow to each tissue group, and the tissue rate constants
  # Q_t * lambda_b / (V_t * lambda_t/gas).  The rest of the vessel-rich group,
  # when it is split from the brain and heart, has the vessel-rich partition.
  shares <- gasTissueShares(body)
  n <- 2L + length(shares)
  partition <- c(brain = ltg[["brain"]], muscle = ltg[["muscle"]],
                 fat = ltg[["fat"]], vrgRest = ltg[["brain"]])[names(shares)]
  k <- shares * Qco * lb / (gasTissueVolumes(body) * partition)
  # An endobronchial tube (R/endobronchial.R): the share `sh` of cardiac
  # output passes the unventilated lung and takes up nothing
  sh <- gasShunt(body)
  lungFlow <- (1 - sh) * Qco

  A <- matrix(0, n, n)

  # (1) circuit.  On EMERGENCE (totUptake < 0) alveolar gas is displaced back
  # into the circuit, which GasMan models by subtracting the term from the
  # circuit numerator:  if (tot_uptake < 0) f <- f - tot_uptake * ALV.  There is
  # no matching term on induction, when make-up gas flows the other way.
  A[1, 1] <- -(Q + VA) / Vc
  A[1, 2] <-  VA / Vc
  if (totUptake < 0) A[1, 2] <- A[1, 2] - totUptake / Vc

  # (2) alveolar.  The mixed-venous term redistributes lambda_b * Qco across the
  # three tissue states in proportion to their share of cardiac output.
  A[2, 1] <-  VA / Va
  A[2, 2] <- -(VA + lb * lungFlow) / Va
  A[2, 3:n] <- lb * lungFlow * shares / Va

  # (3) tissues, fed by arterial blood: (1 - sh) alveolar and sh mixed venous
  for (j in seq_along(k)) {
    A[2 + j, 2] <- k[[j]] * (1 - sh)
    if (sh > 0) A[2 + j, 3:n] <- A[2 + j, 3:n] + k[[j]] * sh * shares
    A[2 + j, 2 + j] <- A[2 + j, 2 + j] - k[[j]]
  }

  # The uptake coupling.  GasMan's Calc adds this to the alveolar numerator:
  #
  #     if (fTotUptake > 0) f += fResults[CKT] * fTotUptake;   // inducing
  #     else                f += fResults[ALV] * fTotUptake;   // emerging
  #
  # so on induction the make-up volume is drawn from the CIRCUIT and the term is
  # proportional to the circuit tension; on emergence alveolar gas is pushed out
  # and the term is proportional to the alveolar tension.  Either way it is
  # linear in the state, so it modifies A rather than b, and with totUptake held
  # fixed across a sub-step the system stays linear and the matrix exponential
  # stays exact over that step.
  if (totUptake > 0) {
    A[2, 1] <- A[2, 1] + totUptake / Va
  } else if (totUptake < 0) {
    A[2, 2] <- A[2, 2] + totUptake / Va
  }

  b <- c(Q * Ffgf / Vc, rep(0, n - 1))

  if (circuit == "semi-closed")
    return(list(A = A, b = b, fresh = NULL, alveolar = NULL))

  # IDEAL (or open) CIRCUIT.  The circuit tension is not a state but
  #     F_circ = f F_fgf + (1 - f) F_alv.
  # Everything the alveolus takes from the circuit -- ventilation, plus the
  # make-up gas drawn in when uptake is positive -- is A[2, 1], already
  # assembled above.  Substituting F_circ splits it: the fresh-gas share becomes
  # a constant inflow, and the rebreathed share comes straight back as alveolar
  # gas.  The circuit row and column are then empty, so the propagator leaves
  # that entry alone and the caller sets it from the line above.
  # When the fresh gas falls short of the uptake the circuit is closed, and the
  # alveoli receive only the share `supply` of what they draw: the rest does
  # not exist (THE CLOSED CIRCUIT in the file header).
  bl <- gasCircuitBlend(Q, VA, MV, circuit, totUptake, cE, parts = TRUE)
  # The circle's reservoir of exhaled gas (gasCircleRows()): one more state,
  # the last, which the rebreathed gas is drawn from in place of the alveoli
  Vr <- if (circuit == "ideal") gasCircleVolume(body) else 0
  if (Vr > 0) {
    rows <- gasCircleRows(bl, Q, VA, MV, totUptake, Ffgf, gasHumidityRatio(body), Va, Vr)
    A[1, ] <- 0
    A[, 1] <- 0
    A <- rbind(cbind(A, 0), 0)
    r <- n + 1L
    A[2, 2] <- A[2, 2] + rows$a22
    A[2, r] <- rows$a2r
    A[r, 2] <- rows$ar2
    A[r, r] <- rows$arr
    return(list(A = A, b = c(0, rows$b2, rep(0, n - 2), rows$br),
                fresh = rows$fresh, alveolar = rows$alveolar, reservoir = rows$reservoir))
  }
  fromCircuit <- A[2, 1] * bl$supply
  A[2, 2] <- A[2, 2] + fromCircuit * bl$alveolar
  A[1, ] <- 0
  A[, 1] <- 0
  # The fresh gas humidified in the airway at the body's altitude
  # (gasHumidityRatio(), R/altitude.R; exactly 1 at sea level)
  b <- c(0, fromCircuit * bl$fresh * Ffgf * gasHumidityRatio(body), rep(0, n - 2))

  list(A = A, b = b, fresh = bl$fresh, alveolar = bl$alveolar,
       inspiredFresh = gasInspiredFresh(bl, Q))
}


#' System matrix and forcing vector for oxygen
#'
#' Implements equation (4) for the state ordering \code{c(F_circ, F_alv)}.
#'
#' @param body output of \code{getGasBody()}
#' @param Q total fresh gas flow, L/min
#' @param VA alveolar ventilation, L/min
#' @param Ffgf fresh-gas oxygen fraction, percent of 1 atm
#' @param circuit "ideal" (the default), "semi-closed" or "open"
#' @param MV minute ventilation, L/min; defaults to \code{VA}, no dead space
#' @param totUptake summed uptake of gas from the alveoli, L/min.  Oxygen takes
#'   the same coupling as the soluble gases: make-up gas drawn in when it is
#'   positive, alveolar gas pushed out when it is negative.
#' @param cE carbon dioxide as a fraction of exhaled gas; see
#'   \code{gasCircuitBlend()}
#' @param sink the oxygen the lungs give up to the blood, L/min; NULL for the
#'   consumption (\code{gasOxygenUptake()}), which it is at a steady state.
#'   With the venous oxygen store the engine passes what the blood takes over
#'   the sub-step (\code{gasVenousOxygenStep()})
#' @param store NULL, or the venous pool to solve with the lungs
#'   (\code{gasOxygenWithStore()}), which then replaces \code{sink} in the
#'   alveolar row
#' @returns a list with \code{A} (2x2), \code{b} (length 2), \code{fresh} and
#'   \code{alveolar}, as for \code{gasSystemSoluble()}
#' @keywords internal
gasSystemOxygen <- function(body, Q, VA, Ffgf,
                            circuit = c("ideal", "semi-closed", "open"),
                            MV = VA, totUptake = 0, cE = 0, sink = NULL, store = NULL)
{
  circuit <- match.arg(circuit)
  Vc <- body$V_circuit
  Va <- body$V_alveolar
  # What the lungs give up to the blood, L/min: the consumption, or with the
  # venous oxygen store what the caller found the blood to take
  if (is.null(sink)) sink <- gasOxygenUptake(body)

  # What the alveolus draws from the circuit, and what uptake pushes back out.
  fromCircuit <- (VA + max(totUptake, 0)) / Va
  pushedOut   <- min(totUptake, 0) / Va

  if (circuit != "semi-closed")
  {
    # Ideal circuit: F_circ = f F_fgf + (1 - f) F_alv, so the alveolus sees
    #     V_alv dF_alv/dt = VA f (F_fgf - F_alv) - 100 VO2.
    # Below Q = MV the rebreathed share returns the patient's own oxygen-poor
    # gas.  With no dead space the steady state is F_fgf - 100 VO2 / Q: what is
    # delivered less what is consumed, as it must be.
    bl <- gasCircuitBlend(Q, VA, MV, circuit, totUptake, cE, parts = TRUE)
    # A closed circuit gives the alveoli only what it has (`supply`, THE
    # CLOSED CIRCUIT in the file header): oxygen then gains what the fresh
    # gas brings and loses what is consumed, and no more.
    Vr <- if (circuit == "ideal") gasCircleVolume(body) else 0
    if (Vr > 0) {
      rows <- gasCircleRows(bl, Q, VA, MV, totUptake, Ffgf, gasHumidityRatio(body), Va, Vr)
      A <- matrix(0, 3, 3)
      A[2, 2] <- -VA / Va + rows$a22 + pushedOut
      A[2, 3] <- rows$a2r
      A[3, 2] <- rows$ar2
      A[3, 3] <- rows$arr
      sys <- list(A = A, b = c(0, rows$b2 - 100 * sink / Va, rows$br),
                  fresh = rows$fresh, alveolar = rows$alveolar, reservoir = rows$reservoir)
      return(gasOxygenWithStore(sys, store, sink, Va))
    }
    fromCircuit <- fromCircuit * bl$supply
    A <- matrix(0, 2, 2)
    A[2, 2] <- -VA / Va + fromCircuit * bl$alveolar + pushedOut
    b <- c(0, fromCircuit * bl$fresh * Ffgf * gasHumidityRatio(body) -
             100 * sink / Va)
    return(gasOxygenWithStore(
      list(A = A, b = b, fresh = bl$fresh, alveolar = bl$alveolar,
           inspiredFresh = gasInspiredFresh(bl, Q)), store, sink, Va))
  }

  A <- matrix(0, 2, 2)
  A[1, 1] <- -(Q + VA) / Vc
  A[1, 2] <-  VA / Vc - min(totUptake, 0) / Vc
  A[2, 1] <-  fromCircuit
  A[2, 2] <- -VA / Va + pushedOut

  # Metabolic consumption is a constant volume sink, so it enters b, not A.
  # The factor of 100 converts L/min of oxygen into percent of alveolar volume.
  b <- c(Q * Ffgf / Vc, -100 * sink / Va)

  list(A = A, b = b, fresh = NULL, alveolar = NULL)
}


#' The oxygen system with the venous pool as one more state
#'
#' The lungs' oxygen and the venous pool's are solved TOGETHER over a
#' sub-step.  The blood takes \code{flow (Cc - Cv)} from the lungs, with the
#' end-capillary content linear in the alveolar oxygen about its value at
#' the start, \code{Cc = c0 + slope (F - F0)}: the alveolar row loses that
#' in place of the constant sink, and the pool, the last state, gains it and
#' loses the consumption.  Held explicitly over the step, as the first
#' version did (the end-capillary content fixed, the pool's mean uptake as
#' the lungs' sink), the two overcorrected each other once the step passed
#' about a minute on the steep part of the dissociation curve: on air at
#' 4,000 m a 12-hour plot swung between 0 and 80% saturation and stopped
#' for hypoxia at settings a 4-hour plot settled at 69% (Devin's review of
#' PR 1180).  Solved together the linear system is stable at any step.
#' @param sys the oxygen system without the pool
#' @param store NULL, or a list: \code{flow} (dL/min through the ventilated
#'   lung), \code{volume} (the pool's, dL), \code{c0} and \code{slope} (the
#'   end-capillary content at the alveolar oxygen \code{F0}, mL/dL, and its
#'   slope per unit of the engine's tension), \code{VO2} (mL/min),
#'   \code{litres} (the engine's litres per mL of oxygen), and
#'   \code{emptied}: TRUE for a pool held at 0, the tissues taking all the
#'   blood brings
#' @param sink the constant sink the system was built with, L/min
#' @param Va the alveolar volume, L
#' @returns the system, with one more state where there is a store
#' @keywords internal
gasOxygenWithStore <- function(sys, store, sink, Va)
{
  if (is.null(store)) return(sys)
  n <- nrow(sys$A)
  A <- rbind(cbind(sys$A, 0), 0)
  b <- c(sys$b, 0)
  v <- n + 1L
  gain <- 100 * store$litres * store$flow / Va     # tension per (mL/dL) per min
  fixed <- store$c0 - store$slope * store$F0
  # the alveolar row: the constant sink out, the blood's uptake in its place
  b[2] <- b[2] + 100 * sink / Va - gain * fixed
  A[2, 2] <- A[2, 2] - gain * store$slope
  if (!isTRUE(store$emptied)) {
    A[2, v] <- gain
    A[v, 2] <- store$flow * store$slope / store$volume
    A[v, v] <- -store$flow / store$volume
    b[v] <- (store$flow * fixed - store$VO2) / store$volume
  }
  sys$A <- A
  sys$b <- b
  sys$store <- TRUE
  sys
}


#' Advance one linear segment exactly
#'
#' Solves \code{dy/dt = A y + b} over \code{dt} by the augmented-matrix form
#' described in the header, which stays correct when \code{A} is singular.
#'
#' @param y state vector at the start of the segment
#' @param A system matrix
#' @param b forcing vector
#' @param dt segment length in minutes
#' @returns the state vector at the end of the segment
#' @keywords internal
advanceGasSegment <- function(y, A, b, dt)
{
  if (dt <= 0) return(y)
  n <- length(y)
  M <- matrix(0, n + 1, n + 1)
  M[1:n, 1:n]   <- A
  M[1:n, n + 1] <- b
  E <- expmPade(M * dt)
  as.vector(E[1:n, 1:n] %*% y + E[1:n, n + 1])
}


#' Build a reusable propagator for a linear segment
#'
#' Returns the pair \code{(P, q)} such that \code{y(t+dt) = P y(t) + q} for
#' \code{dy/dt = A y + b}.  Because \code{P} and \code{q} depend only on
#' \code{(A, b, dt)} and not on the state, one propagator can be built per
#' interval and applied repeatedly across a uniform sub-grid -- which is what
#' keeps the engine fast enough to re-run on every dose-table edit.
#'
#' @param A system matrix
#' @param b forcing vector
#' @param dt step length in minutes
#' @returns list with \code{P} (matrix) and \code{q} (vector)
#' @keywords internal
gasPropagator <- function(A, b, dt)
{
  n <- length(b)
  M <- matrix(0, n + 1, n + 1)
  M[1:n, 1:n]   <- A
  M[1:n, n + 1] <- b
  E <- expmPade(M * dt)
  list(P = E[1:n, 1:n, drop = FALSE], q = E[1:n, n + 1])
}


#' Value of a step-function dose-table setting at a given time
#'
#' Fresh gas flows, vaporiser settings and ventilation all persist until
#' changed, exactly as an infusion rate does.  Before the first entry the
#' setting is zero.
#'
#' @param doseRows data frame with \code{Time} and \code{Dose} for one setting,
#'   or NULL
#' @param t time in minutes
#' @returns the value in force at \code{t}
#' @keywords internal
settingAt <- function(doseRows, t)
{
  if (is.null(doseRows) || nrow(doseRows) == 0) return(0)
  use <- which(doseRows$Time <= t + 1e-9)
  if (length(use) == 0) return(0)
  doseRows$Dose[use[length(use)]]
}


#' Settings in force at a given time, and the derived fresh-gas composition
#'
#' Collects the six dose-table settings and turns the three flowmeter rows plus
#' the two vaporiser rows into the fresh-gas fractions of equation set (0).
#'
#' @param split list of per-setting data frames, from \code{split()} on Drug
#' @param t time in minutes
#' @param deadSpace dead space as a fraction of minute ventilation.  The
#'   "ventilation" row of the dose table is MINUTE ventilation, and alveolar
#'   ventilation is \code{MV * (1 - deadSpace)}.  Zero makes the row alveolar
#'   ventilation, as it is in GasMan.
#' @param ratio the barometric pressure as a fraction of a sea-level
#'   atmosphere (\code{gasPressureRatio()}, R/altitude.R).  The fresh gas is
#'   returned as partial pressures in % of a standard atmosphere (760 mmHg): a flowmeter
#'   gas at \code{ratio} times its fraction, a variable-bypass vaporizer at its
#'   dial, and the desflurane vaporizer, which delivers volume percent, at
#'   \code{ratio} times its dial.
#' @param expansion litres in the lungs per litre at the flowmeters
#'   (\code{gasFreshGasExpansion()}); the total flow is returned times it, the
#'   fractions being unchanged
#' @param inspiratory the share of the breath that is inspiration, I / (I + E)
#'   (\code{gasInspiratoryFraction()}): the fresh gas that enters the circuit
#'   during inspiration goes to the patient with the ventilator's tidal
#'   volume, so the delivered minute ventilation is the ventilation row plus
#'   this share of the fresh gas flow.  0, the default, is no coupling, as in
#'   GasMan.  With fresh gas compensation (a ventilation row in
#'   \code{GAS_VENTILATION_FGC_UNITS}) the ventilation is delivered as set,
#'   but never less than this share of the fresh gas: a ventilator can take
#'   its own stroke down to nothing and no further, so the fresh gas that
#'   arrives during inspiration is the least it can deliver (Steven L.
#'   Shafer, 2026-12-02, "Do both: the FGC limit and the physical
#'   vaporizer").
#' @param vapourAdds if TRUE the vaporizers add their vapour to the carrier
#'   gas the flowmeters meter, as a vaporizer downstream of the flowmeters
#'   does, so the fresh gas is the flowmeters' total over the carrier's share
#'   of it, Q / (1 - g) with g the vapours' fraction (\code{gasVapourAdds()};
#'   Shafer, 2026-12-02).  FALSE, the default, is GasMan's reading and the
#'   engine's until then: the flowmeters' total is the fresh gas and the
#'   vapour displaces carrier within it.  The fresh gas's composition is the
#'   same either way.
#' @returns a list with total fresh gas flow \code{Q}, the delivered minute
#'   ventilation \code{MV}, the alveolar ventilation \code{VA} it gives, the
#'   ventilator's setting \code{MVset}, the fresh-gas partial pressures, and
#'   \code{flowmeters}, the carrier flow the flowmeters read (in the same
#'   litres as \code{Q})
#' @keywords internal
gasSettingsAt <- function(split, t, deadSpace = GAS_DEAD_SPACE_FRACTION,
                          ratio = 1, expansion = 1, inspiratory = 0, vapourAdds = FALSE)
{
  Q_air  <- settingAt(split[["air"]],          t)
  Q_O2   <- settingAt(split[["oxygen"]],       t)
  Q_N2O  <- settingAt(split[["nitrousOxide"]], t)
  MVset  <- settingAt(split[["ventilation"]],  t)

  # Every volatile agent in the properties table has its vaporiser read here,
  # rather than from a hardcoded list.  Adding desflurane to the table
  # previously meant remembering to add it here too, and forgetting produced a
  # subscript error rather than a wrong number -- loud, but avoidable.  Nitrous
  # oxide is excluded because it arrives through a flowmeter, not a vaporiser.
  volatiles <- setdiff(potentAgents(), "nitrousOxide")
  F_vap <- vapply(volatiles, function(g) settingAt(split[[g]], t), numeric(1))

  Q <- Q_air + Q_O2 + Q_N2O
  # Fresh gas compensation (the ventilation row's unit, gasSplitSettings()):
  # the ventilation is delivered as set, whatever the fresh gas
  compensated <- settingAt(split[[GAS_COMPENSATED_SETTING]], t) > 0

  # Vapour displaces carrier gas.  At 2% sevoflurane this is a 2% correction;
  # small, but free to include and it keeps the fractions summing to 100.
  # Vaporisers that together exceed 100% have no physical fresh gas: the
  # carrier would be negative, and clipping it to zero (as this did until
  # 2026-10-12) left the fractions summing past 100.  The dose table is
  # checked by gasVaporiserProblems() before it gets here; this is the
  # engine's own refusal.
  # The dial's partial pressure (R/altitude.R): a variable-bypass vaporizer
  # keeps it at any altitude, the desflurane vaporizer keeps its volume percent
  vpv <- intersect(names(F_vap), ALTITUDE_VOLUME_PERCENT_VAPORIZERS)
  F_vap[vpv] <- F_vap[vpv] * ratio
  if (sum(F_vap) > 100 * ratio + 1e-9) {
    stop(sprintf("the vaporisers together are set to %s%% at %s min; the fresh gas cannot be more than 100%% vapour",
                 format(sum(F_vap)), format(t)))
  }
  # The vapour's share of the fresh gas is its partial pressure over the
  # ambient pressure; the carrier gases share the rest of the ambient pressure.
  carrier <- 1 - sum(F_vap) / (100 * ratio)
  if (carrier < 0) carrier <- 0

  # The vaporizers add their vapour to the carrier (vapourAdds): the fresh
  # gas is the flowmeters' total over the carrier's share of it.  Vaporizers
  # that leave the carrier no share have no fresh gas flow to give.
  flowmeters <- Q
  if (vapourAdds && Q > 0) {
    if (carrier < 1e-6)
      stop(sprintf("the vaporisers together are set to %s%% at %s min; the fresh gas cannot be all vapour",
                   format(sum(F_vap)), format(t)))
    Q <- Q / carrier
  }

  # Fresh gas adds to the delivered ventilation (Shafer, 2026-11-27; Cicman
  # 1993: the valve to the scavenger is shut through inspiration, so the
  # fresh gas entering then goes to the patient with the bellows' tidal
  # volume).  Both in the lungs' litres.
  # Only while the ventilator is cycling: before its first row, or with the
  # ventilation set to 0, there is no inspiration for the fresh gas to join
  # (Devin's review of PR 1029)
  # With fresh gas compensation the ventilator takes that much off its own
  # stroke, down to nothing: the ventilation is the setting, or the fresh
  # gas entering during inspiration where that is more
  joins <- inspiratory * Q * expansion
  MV <- if (MVset <= 0) MVset else if (compensated) max(MVset, joins) else MVset + joins
  VA <- MV * (1 - deadSpace)

  # (each flowmeter gas's share of the carrier the flowmeters meter)
  if (flowmeters > 0)
  {
    Ffgf <- c(
      oxygen       = 100 * ratio * carrier * (Q_O2 + AIR_FRACTION_O2 * Q_air) / flowmeters,
      nitrogen     = 100 * ratio * carrier * (AIR_FRACTION_N2 * Q_air) / flowmeters,
      nitrousOxide = 100 * ratio * carrier * Q_N2O / flowmeters
    )
  } else {
    Ffgf <- c(oxygen = 0, nitrogen = 0, nitrousOxide = 0)
  }
  for (g in volatiles) Ffgf[[g]] <- F_vap[[g]]

  list(Q = Q * expansion, VA = VA, MV = MV, MVset = MVset, Ffgf = Ffgf,
       compensated = compensated, flowmeters = flowmeters * expansion)
}


#' The gas rows of a dose table, split by setting
#'
#' Time-ordered rows per setting, as \code{settingAt()} reads them.  Where
#' the rows carry their \code{Units}, the ventilation's are read into a
#' setting of their own, \code{GAS_COMPENSATED_SETTING}: 1 from a row in
#' \code{GAS_VENTILATION_FGC_UNITS}, "L/min (FGC)", 0 from one in L/min.
#' With fresh gas compensation the ventilator delivers the ventilation set
#' and the fresh gas adds nothing to it (Steven L. Shafer, 2026-12-01: "Can
#' 'Fresh Gas Compensation' be a switch that is turned on and off? Maybe it
#' can be part of the 'dose' field for the ventilator ... so we don't need to
#' add more click boxes to the UI").  Rows without units are not compensated.
#'
#' @param gasDose the gas rows: Time, Drug, Dose and optionally Units
#' @returns a list of data frames named by setting
#' @keywords internal
gasSplitSettings <- function(gasDose)
{
  gasDose <- gasDose[order(gasDose$Time), , drop = FALSE]
  by <- split(gasDose, gasDose$Drug)
  v <- by[["ventilation"]]
  if (!is.null(v) && nrow(v) > 0 && !is.null(v$Units)) {
    v$Dose <- as.numeric(as.character(v$Units) %in% GAS_VENTILATION_FGC_UNITS)
    by[[GAS_COMPENSATED_SETTING]] <- v
  }
  by
}
GAS_COMPENSATED_SETTING <- "ventilationCompensated"


#' Vaporiser settings that together exceed 100%
#'
#' At every time a vaporiser setting changes, the settings then in force for
#' all the volatile agents are summed; a sum above 100% is a fresh gas that
#' cannot exist (there would be no carrier left), and the engine refuses it.
#' The app shows these as a notification, so that the gas curves do not simply
#' vanish.  Rows for a single agent at one time keep the last one, as the
#' engine does.
#'
#' @param doseTable a dose table with \code{Drug}, \code{Time} (minutes, or
#'   anything \code{as.numeric()} reads) and \code{Dose}; non-gas rows and
#'   blank rows are ignored
#' @param altitude metres above sea level, 0 to 7000 (\code{ALTITUDE_DEFAULT},
#'   0, by default; outside that range is an error).  The settings are checked
#'   as the engine applies them at that altitude (\code{gasSettingsAt()}): a
#'   variable-bypass vaporiser's dial is its partial pressure in % of a
#'   standard atmosphere, the desflurane vaporiser's dial is a volume percent
#'   and is scaled by the pressure ratio (\code{pressureRatio()}), and the sum
#'   may not exceed the ambient pressure, 100% times that ratio.
#' @param vapourAdds TRUE (the app's engine) to report settings that are all
#'   of the fresh gas while a carrier flows, which a vaporizer that adds its
#'   vapour to the carrier cannot make; FALSE for GasMan's reading, in which
#'   the vapour displaces the carrier
#' @returns a character vector of messages, one per offending time, empty when
#'   the settings are possible
#' @export
gasVaporiserProblems <- function(doseTable, altitude = ALTITUDE_DEFAULT, vapourAdds = TRUE)
{
  # At altitude the engine holds the vapour to the ambient pressure, a
  # desflurane vaporizer's dial scaled by it (gasSettingsAt()), so the check
  # does too: checked at sea level, settings the engine then refused at
  # altitude made the gas curves vanish without a word (Carbon's second
  # repository audit, 2026-11-19, A2-F23).
  ratio <- pressureRatio(altitude)
  if (is.null(doseTable) || nrow(doseTable) == 0) return(character(0))
  volatiles <- setdiff(potentAgents(), "nitrousOxide")
  drug <- as.character(doseTable$Drug)
  rows <- doseTable[drug %in% volatiles, , drop = FALSE]
  if (nrow(rows) == 0) return(character(0))
  rows <- data.frame(
    Time = suppressWarnings(as.numeric(as.character(rows$Time))),
    Drug = as.character(rows$Drug),
    Dose = suppressWarnings(as.numeric(as.character(rows$Dose))),
    stringsAsFactors = FALSE
  )
  rows <- rows[!is.na(rows$Time) & !is.na(rows$Dose), , drop = FALSE]
  if (nrow(rows) == 0) return(character(0))
  rows <- rows[order(rows$Time), , drop = FALSE]
  split <- split(rows, rows$Drug)
  # The flowmeters' rows, read the same way: whether a carrier is flowing
  flows <- doseTable[drug %in% c("oxygen", "air", "nitrousOxide"), , drop = FALSE]
  flows <- data.frame(
    Time = suppressWarnings(as.numeric(as.character(flows$Time))),
    Drug = as.character(flows$Drug),
    Dose = suppressWarnings(as.numeric(as.character(flows$Dose))),
    stringsAsFactors = FALSE
  )
  flows <- flows[!is.na(flows$Time) & !is.na(flows$Dose), , drop = FALSE]
  flows <- flows[order(flows$Time), , drop = FALSE]
  carriers <- split(flows, flows$Drug)
  problems <- character(0)
  for (t in sort(unique(c(rows$Time, if (vapourAdds) flows$Time)))) {
    dial <- vapply(split, function(d) settingAt(d, t), numeric(1))
    vpv <- names(dial) %in% ALTITUDE_VOLUME_PERCENT_VAPORIZERS
    total <- sum(dial[!vpv]) + sum(dial[vpv]) * ratio
    # All vapour with a carrier flowing is refused too: the vaporizers add
    # their vapour to the carrier, which would then be no share of an
    # infinite flow (gasSettingsAt(vapourAdds = TRUE); Devin's review of PR
    # 1171: the engine refused it and this check did not, so the gas curves
    # went with no reason given)
    flowing <- vapourAdds && any(vapply(carriers, function(d) settingAt(d, t), numeric(1)) > 0)
    if (flowing && abs(total - 100 * ratio) <= 1e-4 * ratio) {
      problems <- c(problems, sprintf(
        "At %s min the vaporisers together are set to all of the fresh gas; a vaporizer adds its vapour to the carrier gas, so the fresh gas cannot be all vapour, and the gases are not simulated until one of them is lowered.",
        format(t)))
    } else if (total > 100 * ratio + 1e-9) {
      problems <- c(problems, if (ratio == 1) sprintf(
        "At %s min the vaporisers together are set to %s%%; the fresh gas cannot be more than 100%% vapour, so the gases are not simulated until one of them is lowered.",
        format(t), format(sum(dial))) else sprintf(
        "At %s min the vaporisers together give a partial pressure of %s%% of a standard atmosphere (760 mmHg), above the ambient %s%% at %s m; the fresh gas cannot be more than 100%% vapour, so the gases are not simulated until one of them is lowered.",
        format(t), format(signif(total, 3)), format(signif(100 * ratio, 3)), format(altitude)))
    }
  }
  problems
}


#' The first sub-step after a change of setting, minutes, and the factor by
#' which each sub-step after it is longer, until the plot's own step is
#' reached (gasSubSteps())
#' @noRd
GAS_STEP_FIRST <- 0.01
GAS_STEP_GROWTH <- 1.1


#' Sub-steps of one interval of constant settings
#'
#' The coupled advance holds the summed uptake at its value at the start of
#' each sub-step, which is first order in the sub-step's length, and the
#' uptake changes fastest just after a change of setting: a nitrous oxide
#' wash-in starts with none in the lungs, so a first step held at that uptake
#' takes up none at all.  So the sub-steps start at \code{first} and grow by
#' \code{growth} until they reach \code{dtNominal}, the plot's own step, which
#' takes the rest of the interval.  Each sub-step is then a fixed share of the
#' time since the change (a tenth, at the default growth), and the error a
#' fixed share of the reading, whatever the plot's length.  Until 2026-11-23
#' every sub-step was \code{dtNominal}, the plot's length over 600, so a 24-hour
#' plot stepped 2.4 minutes from the start of a nitrous oxide induction and
#' read 13 per cent low at its first point (ChatGPT's gas-engine audit of
#' 2026-11-23, A-03).
#'
#' @param len the interval's length, minutes
#' @param dtNominal the plot's step, \code{maximum / resolution}
#' @param graded FALSE for uniform steps, as the uncoupled advance needs (one
#'   propagator serves them all, and it is exact at any step)
#' @param first,growth the first sub-step and the factor between sub-steps;
#'   an interval that continues a ramp the one before it did not finish (a row
#'   that repeats the settings in force) starts at the step that ramp would
#'   have taken next
#' @returns the sub-steps' lengths, summing to \code{len}; where the interval
#'   ends before the ramp reaches \code{dtNominal}, the attribute
#'   \code{nextStep} is the step the ramp would take next
#' @keywords internal
gasSubSteps <- function(len, dtNominal, graded = TRUE,
                        first = GAS_STEP_FIRST, growth = GAS_STEP_GROWTH)
{
  if (!graded || dtNominal <= first) {
    # ceiling() here too: the coupled engine takes uniform steps after its
    # ramp, and round() gave a 0.149-minute interval one step of 0.149 at a
    # plot step of 0.1 (CodeRabbit on PR #864)
    n <- max(1, ceiling(len / dtNominal - 1e-9))
    return(rep(len / n, n))
  }
  h <- numeric(0)
  elapsed <- 0
  step <- first
  while (step < dtNominal && elapsed + step < len) {
    h <- c(h, step)
    elapsed <- elapsed + step
    step <- step * growth
  }
  rest <- len - elapsed
  # ceiling(), not round(): no step after the ramp is longer than the plot's
  # (round() let one reach 1.5 times it, 0.1495 at an interval of 1.133
  # minutes on a 60-minute plot; CodeRabbit on PR #858)
  n <- max(1, ceiling(rest / dtNominal - 1e-9))
  out <- c(h, rep(rest / n, n))
  if (step < dtNominal) attr(out, "nextStep") <- step
  out
}


#' Simulate the inhaled gases in a circle breathing system
#'
#' Closed-form solution of the GasMan(R)-style model documented at the top of
#' this file.  All the gases are simulated together, because they share one
#' breathing circuit and one alveolar ventilation: the total fresh gas flow is
#' the sum of the air, oxygen and nitrous oxide rows, so changing any one of
#' them changes every gas trajectory.
#'
#' @param gasDose data frame of dose-table rows for the gases, with columns
#'   \code{Time} (minutes), \code{Drug} (one of air, oxygen, nitrousOxide,
#'   sevoflurane, isoflurane, ventilation) and \code{Dose} (L/min for the
#'   flows and ventilation, percent of 1 atm for the vaporisers).  Each row is
#'   a setting that persists until the next row for the same drug.
#' @param weight patient weight in kg
#' @param age patient age in years, used for the age adjustment of MAC
#' @param maximum length of the simulation in minutes
#' @param body geometry and flows, from \code{getGasBody()}.  Defaults to the
#'   weight-scaled standard.
#' @param cardiacOutput cardiac output in L/min.  Defaults to the covariate
#'   value in \code{body} (GasMan's 5 L/min at 70 kg, allometric).  Accepted per call so that a
#'   time-varying cardiac output can be added later without changing the
#'   engine; note that letting it vary would logically require the intravenous
#'   pharmacokinetics to respond to it as well, which stanpumpR does not model.
#' @param resolution about the number of output time points: the plot's
#'   sub-step is \code{maximum / resolution}.  With \code{uptakeEffect} TRUE
#'   the sub-steps start shorter at each change of setting and grow to it
#'   (\code{gasSubSteps()}), which adds a few dozen points per change; the
#'   error, first order in the sub-step, is then about the same on any plot
#'   length (see the file header).
#' @param uptakeEffect if TRUE (the default, as in GasMan, whose m_bUptEnb
#'   defaults true), couple the gases through their summed uptake, giving the
#'   concentration and second gas effect.  Set FALSE to isolate that term: with
#'   it off the gases do not influence one another at all, which is what makes
#'   the effect measurable as a difference rather than asserted.
#' @param circuit "ideal", the default: no rebreathing once fresh gas flow
#'   reaches minute ventilation, and no circuit volume.  "semi-closed":
#'   GasMan's default, the circuit as one well-mixed volume, kept for the
#'   GasMan validation and not offered by the app; it takes no humidity
#'   correction at altitude (R/altitude.R), so at 7000 m its end-tidal tension
#'   settles about 10% above the ideal circuit's (Gemini's gas-engine audit of
#'   2026-11-23, A-04).  See the file header.
#' @param volumeConversion TRUE (the default) expands the fresh gas from the
#'   flowmeters' conditions to the lungs' and converts the oxygen consumed
#'   from STPD (\code{gasFreshGasExpansion()}, \code{gasStpdFactor()}); FALSE
#'   takes every volume litre for litre, as GasMan does and as this engine did
#'   until 2026-11-28.  The semi-closed circuit is always FALSE.
#' @param bodySteps NULL, or \code{gasBodySteps()}'s list of bodies and the
#'   times from which each is in force (physiology events): the body, its gas
#'   properties, pressure, humidity and cardiac output are switched at each,
#'   the agent carried across (\code{gasStateAcrossBodies()},
#'   \code{gasStateAcrossPressure()}); the result
#'   then carries \code{bodySteps} and \code{bodyRow}, the body of each row
#'   (a step's time appears twice, before and after it)
#' @param oxygenUptake if TRUE (the default), oxygen consumed shrinks the gas
#'   volume: its net volume, after the carbon dioxide that replaces it in the
#'   alveoli, joins the summed uptake that couples the gases, oxygen itself
#'   takes that coupling, and the absorber removes carbon dioxide from
#'   rebreathed gas.  See (4a) in the file header.  FALSE restores the earlier
#'   behaviour, in which oxygen was a sink with no effect on volume; GasMan has
#'   no oxygen, so comparisons with it pass FALSE.  Has no effect when
#'   \code{uptakeEffect} is FALSE, and is switched off for the semi-closed
#'   circuit, whose well-mixed-box model has no carbon dioxide absorber to put
#'   the volume balance in: that circuit exists only for comparison with
#'   GasMan, which has no oxygen.
#' @param deadSpace dead space as a fraction of minute ventilation, 0.3 by
#'   default.  The "ventilation" rows are minute ventilation; alveolar
#'   ventilation is that times \code{1 - deadSpace}.  Pass 0 to treat the rows
#'   as alveolar ventilation, as GasMan does.
#'
#' @param start NULL, or the \code{endState} an earlier run returned: the run
#'   resumes from it, at its time, on the same dose table and physiology
#'   events.  It is the uninterrupted run exactly where that time is one of
#'   the uninterrupted run's change points (a dose row or a physiology step)
#'   and both runs take the same \code{step}.
#' @param step the plot's step, minutes, which the sub-steps grow to; NULL
#'   for \code{maximum / resolution}.  Two runs to be joined take the same.
#'
#' @returns a list with \code{results}, a tidy data frame of
#'   \code{Drug, Time, Site, Y} matching the shape returned by
#'   \code{simCpCe()}, where \code{Site} is "Alveolar" or "Brain" and MAC
#'   appears as \code{Drug == "MAC"}; \code{state}, the full state
#'   trajectory as a matrix, for testing; and \code{endState}, everything the
#'   engine carries at the run's end, for a later run's \code{start}.
#'
#' @export
advanceClosedFormGas <- function(
  gasDose,
  weight = 70,
  age = 50,
  maximum = 60,
  body = NULL,
  cardiacOutput = NULL,
  resolution = 601,
  uptakeEffect = TRUE,
  circuit = c("ideal", "semi-closed"),
  deadSpace = GAS_DEAD_SPACE_FRACTION,
  oxygenUptake = TRUE,
  bodySteps = NULL,
  volumeConversion = TRUE,
  start = NULL,
  step = NULL
)
{
  circuit <- match.arg(circuit)
  # Physiology events (R/physiologyEvents.R): a body in force from each of
  # bodySteps$time, the first at 0 (gasBodySteps()).  The body, and with it
  # the gas properties, the pressure, the humidity and the cardiac output,
  # are switched at each step, the agent in each tissue carried across
  # (gasStateAcrossBodies()).
  if (!is.null(bodySteps)) body <- bodySteps$body[[1]]
  # The semi-closed circuit is GasMan's mixing box, kept for comparison with a
  # program that has no oxygen.  It has no absorber in its volume balance, so
  # the oxygen volume model is not applied to it rather than applied wrongly.
  if (circuit == "semi-closed") oxygenUptake <- FALSE
  if (is.null(body)) body <- getGasBody(weight)
  # Volumes litre for litre, as GasMan takes them: the fresh gas not expanded
  # to body conditions, the oxygen consumed not converted from STPD
  # (gasFreshGasExpansion()).  Always so for GasMan's own circuit.
  if (!isTRUE(volumeConversion) || circuit == "semi-closed") {
    body$volumesAsStated <- TRUE
    if (!is.null(bodySteps))
      bodySteps$body <- lapply(bodySteps$body, function(b) { b$volumesAsStated <- TRUE; b })
  }
  Qco <- if (is.null(cardiacOutput)) body$Q_cardiac else cardiacOutput

  # The partition coefficients and MAC at the body's temperature
  # (gasPropertiesAt(); 37 C unless the temperature slider has set one).
  props <- gasPropertiesOf(body)

  # Split the dose table by setting.  Rows for a setting must be time-ordered
  # for settingAt() to pick the last one in force.
  if (is.null(gasDose) || nrow(gasDose) == 0)
  {
    gasDose <- data.frame(Time = numeric(0), Drug = character(0),
                          Dose = numeric(0), stringsAsFactors = FALSE)
  }
  gasDose <- gasDose[order(gasDose$Time), , drop = FALSE]
  bySetting <- gasSplitSettings(gasDose)

  # Change points partition the simulation into intervals over which the
  # settings, and therefore A and b, are constant.  Within an interval the
  # output grid is made UNIFORM, so a single propagator can be built once and
  # then applied repeatedly.  That is the difference between one matrix
  # exponential per interval per gas and one per plotted point -- roughly a
  # hundredfold, which matters because this runs on every dose-table keystroke.
  changes <- sort(unique(c(0, gasDose$Time, bodySteps$time, maximum)))
  changes <- changes[changes >= 0 & changes <= maximum]
  # The semi-closed circuit is GasMan's, kept only for the comparison with
  # GasMan; the app never runs it.  So it takes no physiology GasMan lacks
  # (Steven Shafer, 2026-11-26: "we should not permit it to reflect any
  # physiology not available to GasMan"), which ChatGPT's round-2 gas audit
  # (B-02) found where a step in altitude created gas with no source, 2.37 L
  # of nitrogen at no flow from 3000 m to sea level.
  if (circuit == "semi-closed") {
    inRun <- if (is.null(bodySteps)) list(body) else bodySteps$body[bodySteps$time <= maximum]
    problems <- unique(unlist(lapply(inRun, gasNotGasMansBody)))
    if (length(problems) > 0)
      stop("The semi-closed circuit is GasMan's, kept only for the comparison with ",
           "GasMan, and takes no physiology GasMan lacks (here ",
           paste(problems, collapse = ", "), "). Use the ideal circuit, the default.",
           call. = FALSE)
  }
  bodyIndex <- 1L
  if (length(changes) < 2) changes <- c(0, maximum)

  # Initial conditions: patient and circuit equilibrated with room air.  The
  # alveolar oxygen tension relaxes from the inspired value to its steady state
  # within the first minute or so, on the FRC/VA time constant.
  # Room air is a fraction of the ambient pressure, humidified in the airway
  # (R/altitude.R).
  ratio <- gasPressureRatio(body)
  humid <- gasHumidityRatio(body)
  solubleGases <- props$gas[props$soluble]
  state <- list()
  for (g in solubleGases)
  {
    init <- if (g == "nitrogen") AIR_FRACTION_N2 * 100 * ratio * humid else 0
    state[[g]] <- rep(init, gasStateCount(body))
  }
  state[["oxygen"]] <- rep(AIR_FRACTION_O2 * 100 * ratio * humid, 2)
  # Carbon dioxide, a state of its own with the body's stores
  # (R/gasCarbonDioxide.R): the alveolar tension and each tissue group's, in
  # mmHg.  Not in GasMan's mode or with its circuit, which keep the steady
  # value.
  co2 <- if (gasCO2IsState(body) && circuit != "semi-closed")
    gasCO2Start(body, if (is.null(cardiacOutput)) body$Q_cardiac else cardiacOutput, weight)
  else NULL
  co2Record <- if (is.null(co2)) NULL else matrix(co2, nrow = 1, dimnames = list(NULL, names(co2)))
  # The lungs start with alveolar gas, not room air: the carbon dioxide is
  # there in place of that much oxygen, so that the alveolar gases sum to the
  # pressure there is (R/gasCarbonDioxide.R, THE START)
  if (!is.null(co2))
    state[["oxygen"]][2] <- max(0, state[["oxygen"]][2] - 100 * co2[[1]] / GAS_ALVEOLAR_TORR)
  # The oxygen stored in venous blood (R/arterialOxygen.R, THE OXYGEN STORED
  # IN VENOUS BLOOD): one state, the venous pool's content, starting in step
  # with the lungs.  With the carbon dioxide state only, whose arterial
  # tension the dissociation curve is read at.
  arterialCO2 <- function() sum(gasCO2System(body, 0, Qco, weight)$arterial * co2)
  # (and with the uptake coupling: uncoupled, the engine keeps its constant
  # sink and the steady-state arterial oxygen; Devin's review of PR 1180)
  o2v <- if (!is.null(co2) && oxygenUptake && uptakeEffect && gasOxygenIsStored(body))
    gasVenousOxygenStart(gasEndCapillaryContent(state[["oxygen"]][2], body, arterialCO2()),
                         body, Qco)
  else NULL
  o2vRecord <- o2v
  # The delivered minute ventilation at each recorded row, L/min: what says
  # whether there is an end-tidal sample to read
  mvRecord <- NA_real_
  # The share of the inspired gas that is gas already exhaled (the circle's
  # reservoir and what the alveoli push back), the rest being fresh gas
  rebreathedRecord <- NA_real_
  rebreathedOf <- function(p)
    if (circuit == "semi-closed" || is.null(p) || is.null(p$fresh)) NA_real_
    else min(max(1 - (if (is.null(p$inspiredFresh)) p$fresh else p$inspiredFresh), 0), 1)

  times  <- 0
  # The body in force at each recorded row (physiology events)
  bodyRow <- 1L
  record <- list()
  for (g in props$gas) record[[g]] <- matrix(state[[g]], nrow = 1)
  # The fresh gas's own part of each row's circuit entry (ideal circuit: the
  # entry is f F_fgf + (1 - f) F_alv, the first counted dry at the ambient
  # pressure and the second as it left the lungs, humidified), for a reader
  # that shows the inspired gas on one basis (gasInspiredParts(); Devin's
  # review of PR 1154).  NA where the entry is all one kind.
  freshRecord <- list()
  for (g in props$gas) freshRecord[[g]] <- NA_real_
  # The circle's reservoir of exhaled gas (gasCircleRows()), one tension per
  # gas, starting on the room air the circuit holds; NULL without one
  reservoir <- NULL
  if (circuit == "ideal" && gasCircleVolume(body) > 0)
    reservoir <- stats::setNames(lapply(props$gas, function(g) record[[g]][1, 1]), props$gas)
  reservoirRecord <- if (is.null(reservoir)) NULL else lapply(reservoir, function(x) x)
  # The circuit's entry from a propagator's weights
  entryOf <- function(p, alveolar, held)
    p$fresh * p$Ffgf + p$alveolar * alveolar +
      (if (is.null(p$reservoir)) 0 else p$reservoir * held)

  # The last change point is the end of the plot: no interval starts there,
  # but a physiology step at it is still taken, below, so the plot's last
  # point reads after it, as an intravenous drug's does.  Until 2026-11-23 the
  # loop stopped one point short and such a step was never taken (ChatGPT's
  # gas-engine audit of 2026-11-23, C-02).
  lastSettings <- NULL
  lastBody <- bodyIndex
  # BEFORE THE VENTILATOR STARTS the patient is breathing room air (Steven L.
  # Shafer, 2026-12-02: "Yes, the patient is breathing room air whenever the
  # ventilator starts.  That was the whole idea of starting with arterial
  # CO2 = 40").  The engine has no spontaneous ventilation, so until the
  # first ventilation row above 0 the lungs, the blood and the stores are
  # held as the run starts them: on room air, at an arterial carbon dioxide
  # of 40 mmHg.  Until then a ventilation that started after time 0 left the
  # patient apnoeic before it, and the simulation stopped for hypoxia within
  # the minute (Gemini's round-4 audit, C-02d).  Not in GasMan's mode, and
  # not for a table with no ventilation at all, which is apnoea as before,
  # nor for a ventilator set to 0 at time 0, which is apnoea from 0: only a
  # table with no ventilation row at or before time 0 has a ventilator that
  # starts later (Gemini's GasEngineR audit, G1-01: a ventilator turned to 0
  # at 0 and back on at 2 minutes rewrote the apnoea as room air and moved
  # SpO2 from 51% to 96% at once)
  ventilatorStart <- NULL
  if (!isTRUE(body$volumesAsStated) && circuit != "semi-closed") {
    rows <- gasDose$Drug == "ventilation" & !is.na(gasDose$Dose)
    on <- gasDose$Time[rows & gasDose$Dose > 0]
    if (length(on) > 0 && min(on) > 0 && !any(gasDose$Time[rows] <= 0))
      ventilatorStart <- min(on)
  }
  # The next step of a ramp an interval did not finish, NULL once finished
  rampStep <- NULL
  # The propagators for one sub-step: buildProp() from a given uptake,
  # coupledProp() from the state at the sub-step's start.  Each reads the
  # settings `s` and the body, properties and flows in force when it is
  # called (the loop below sets them).
  buildProp <- function(totUptake, oxygenTotUptake = 0, cE = 0, dt, oxygenSink = NULL,
                        oxygenStore = NULL, only = props$gas)
  {
    pr <- list()
    for (g in only)
    {
      if (g == "oxygen")
      {
        sys <- gasSystemOxygen(body, s$Q, s$VA, s$Ffgf[["oxygen"]], circuit, s$MV,
                               oxygenTotUptake, cE, sink = oxygenSink, store = oxygenStore)
      } else {
        sys <- gasSystemSoluble(props[props$gas == g, ], body,
                                s$Q, s$VA, Qco, s$Ffgf[[g]], totUptake, circuit,
                                s$MV, cE)
      }
      pr[[g]] <- gasPropagator(sys$A, sys$b, dt)
      # Ideal circuit: remember how to fill in the circuit tension, which is
      # a function of the alveolar tension rather than a state.
      pr[[g]]$fresh    <- sys$fresh
      pr[[g]]$inspiredFresh <- sys$inspiredFresh
      pr[[g]]$alveolar <- sys$alveolar
      pr[[g]]$reservoir <- sys$reservoir
      pr[[g]]$store <- sys$store
      pr[[g]]$Ffgf     <- s$Ffgf[[g]]
    }
    pr
  }

  # The propagators for one sub-step, from the state at its start.
  coupledProp <- function(state, dt, emptied = FALSE)
  {
    u <- gasTotalUptake(state, props, body, Qco)
    if (!oxygenUptake) return(buildProp(u, dt = dt))

    # Oxygen consumed is volume lost: VO2 from the system, of which carbon
    # dioxide gives VCO2 back to the alveoli and the absorber then takes it
    # from the rebreathed gas.  All of it stops if the oxygen has run out.
    # KNOWN APPROXIMATION (ChatGPT's gas-engine audit of 2026-11-23, A-02):
    # this is decided at the start of the step, while the oxygen equation
    # keeps its sink and is floored at zero after it.  So once a supply
    # below VO2 has emptied the lungs, the oxygen that arrives is consumed
    # (the floor) but the volume it frees and the carbon dioxide it makes
    # are left out here: with 0.1 L/min of oxygen, 0.02 L/min of net
    # volume and 0.08 L/min of carbon dioxide, against an alveolar
    # ventilation of 4.2.  It arises only in a patient with no oxygen,
    # and is left as it is.
    consuming <- state[["oxygen"]][2] > 0
    # VO2 is a sea-level volume; at altitude the same oxygen is 1/r the
    # ambient volume, and the carbon dioxide 1/r the share of the exhaled
    # gas (R/altitude.R).
    VO2  <- if (consuming) gasOxygenUptake(body) / gasLungPressureRatio(body) else 0
    # With the venous store the lungs give up what the blood takes over this
    # sub-step, the consumption plus what the venous pool gains
    # (gasVenousOxygenStep()), which is the consumption only at a steady
    # state; it may be negative, venous blood giving oxygen back to lungs
    # that hold less.
    sink <- NULL
    store <- NULL
    if (!is.null(o2v)) {
      paco2 <- arterialCO2()
      F0 <- state[["oxygen"]][2]
      c0 <- gasEndCapillaryContent(F0, body, paco2)
      # the content curve's slope at the alveolar oxygen, per unit of tension
      h <- max(1e-3, 1e-4 * F0)
      slope <- (gasEndCapillaryContent(F0 + h, body, paco2) -
                  gasEndCapillaryContent(max(F0 - h, 0), body, paco2)) / (F0 + h - max(F0 - h, 0))
      VO2ml <- 1000 * gasOxygenConsumption(body)
      store <- list(flow = 10 * Qco * (1 - gasShunt(body)), volume = gasVenousBloodVolume(body),
                    c0 = c0, slope = max(slope, 0), F0 = F0, VO2 = VO2ml,
                    litres = gasOxygenUptake(body) / VO2ml, emptied = emptied)
      # For the volume the other gases share (the summed uptake), the mean
      # uptake of this sub-step with the end-capillary content held: the
      # consumption plus what the pool gains (gasVenousOxygenStep()), bounded
      # however long the step.  The oxygen row itself is solved with the pool.
      # (With the pool held empty this is the consumption, though the lungs
      # then give up less, what the blood can carry.  The carbon dioxide
      # produced is still the metabolism's, so counting less oxygen than
      # that against the gas volume made a closed circuit with no fresh gas
      # vent nitrogen: tried on CodeRabbit's suggestion in PR 1180 and taken
      # back.  The state is past the hypoxia stop, where the app simulates
      # nothing.)
      sink <- gasOxygenUptake(body) * gasVenousOxygenStep(o2v, c0, body, Qco, dt)$uptake / VO2ml
      VO2 <- sink / gasLungPressureRatio(body)
    }
    # The carbon dioxide exhaled is what the state excretes, gamma VA P_A
    # (gasCO2Excretion()), in the same volume as VO2: more than is produced
    # while hyperventilation empties the stores, less while they fill.
    # Without the state (GasMan's mode) it is the production.
    if (is.null(co2)) {
      VCO2 <- gasRespiratoryQuotient(body) * VO2
      u <- u + VO2 - VCO2
      return(buildProp(u, u, if (s$MV > 0) min(VCO2 / s$MV, GAS_MAX_EXHALED_CO2) else 0,
                       dt = dt))
    }
    # With the state, the carbon dioxide shares the alveolar gas's volume
    # with every other gas (the round-3 audits of 2026-11-30: Devin D-01,
    # ChatGPT E-01, Gemini D-01; Shafer, 2026-12-01: "CO2 adds to the volume
    # of expired gas").  Two things follow.  What enters the gas volume is
    # the carbon dioxide leaving the BLOOD for the alveolar gas, J, the
    # amount exhaled plus the change in what the alveolar gas holds,
    #   J = gamma E P_A + gamma V_A dP_A/dt,
    # not the amount exhaled alone; and it is exhaled in the volume that
    # leaves the alveoli, E = VA + max(-u, 0), the ventilation plus the gas
    # the blood is giving back, as every other gas is.  With
    # C_L dP_A/dt = S - gamma E P_A (S the blood's term, gasCO2System()),
    #   J = a E + b0,  a = c gamma P_A (1 - gamma V_A / C_L),
    #                  b0 = c gamma V_A S / C_L,
    # c the conversion from mL STPD to the engine's litres, and
    # u = uptake + VO2 - J is solved with E: u0 = uptake + VO2 - a VA - b0
    # where that is not negative, u0 / (1 - a) where it is.  The alveolar
    # gases, carbon dioxide included, then keep the pressure available.
    uAgents <- u
    finish <- function(VO2, sink, only = props$gas) {
    u <- uAgents
    toLitres <- gasStpdFactor(body$temperature) / 1000 / gasLungPressureRatio(body)
    system <- gasCO2System(body, s$VA, Qco, weight)
    stores <- gasCO2Stores(body, weight)
    gamma <- gasCO2GasCapacity(body)
    P <- co2[[1]]
    blood <- stores$CL * sum(system$A[1, ] * co2) + gamma * s$VA * P
    share <- gamma * body$V_alveolar / stores$CL
    a <- toLitres * gamma * P * (1 - share)
    b0 <- toLitres * share * blood
    u0 <- u + VO2 - a * s$VA - b0
    u <- if (u0 >= 0 || a >= 1) u0 else u0 / (1 - a)
    exhaled <- s$VA + max(-u, 0)
    VCO2 <- toLitres * gasCO2Excretion(P, body, exhaled)
    # As a fraction of the minute ventilation, which is how the circuit
    # blend counts what the absorber takes (gasCircuitBlend()): all of the
    # carbon dioxide exhaled, that in the gas pushed out included, so a
    # closed circuit vents only its surplus and conserves every other gas
    prop <- buildProp(u, u, if (s$MV > 0) min(VCO2 / s$MV, GAS_MAX_EXHALED_CO2) else 0,
                      dt = dt, oxygenSink = sink, oxygenStore = store, only = only)
    attr(prop, "exhaledVA") <- exhaled
    prop
    }
    if (is.null(store) || emptied || !(dt > 0)) return(finish(VO2, sink))
    # Two passes, so that the volume the other gases share is the oxygen the
    # lungs really give up over this sub-step.  The first, with the estimate
    # above, advances oxygen and the pool alone; what the pool gained and the
    # consumption are the uptake, and the second builds every gas with it.
    # (With the estimate alone the oxygen removed and the volume replaced
    # differed, and at 5,000 m and 0.5 L/min the alveolar gases summed 0.008%
    # of an atmosphere short of the pressure available.)
    first <- finish(VO2, sink, only = "oxygen")[["oxygen"]]
    y <- c(state[["oxygen"]], if (!is.null(reservoir)) reservoir[["oxygen"]], o2v)
    after <- max(as.vector(first$P %*% y + first$q)[length(y)], 0)
    taken <- store$VO2 + store$volume * (after - o2v) / dt       # mL/min
    sink <- store$litres * taken
    finish(sink / gasLungPressureRatio(body), sink)
  }

  # The plot's step, which the sub-steps grow to (gasSubSteps())
  dtNominal <- if (is.null(step)) maximum / resolution else step
  # A run of no length (the hypoxia stop at time 0, simulationMaximum())
  # advances no interval, so its derived step of 0 is not refused; a step
  # given is (Devin's and CodeRabbit's reviews of PR 1206)
  if (!is.null(step) || maximum > 0) {
    if (!(is.numeric(dtNominal) && length(dtNominal) == 1 && is.finite(dtNominal) && dtNominal > 0))
      stop("step must be one number above 0.", call. = FALSE)
  }

  # RESUMING FROM A SAVED STATE (Steven L. Shafer, 2026-12-07, the first step
  # of the real-time gas simulator: "Go ahead with step 1").  `start` is the
  # `endState` an earlier run returned: everything the engine carries from
  # one interval to the next (each gas's states, the circle's reservoir, the
  # carbon dioxide stores, the venous oxygen pool, the body in force, the
  # settings last read and how far the step ramp had grown), at the time
  # that run ended.  The run then starts there, on the same dose table and
  # physiology events, and is the uninterrupted run's exactly where the
  # resumed time is one of the uninterrupted run's change points (a dose row
  # or a physiology step) and both take the same `step`: the sub-steps of
  # an interval depend on the interval, so resuming inside one splits it.
  if (!is.null(start)) {
    if (!inherits(start, "gasEngineState"))
      stop("start must be the endState of an earlier run.", call. = FALSE)
    if (!identical(start$circuit, circuit))
      stop("start was saved with the ", start$circuit, " circuit.", call. = FALSE)
    if (!(start$time >= 0 && start$time < maximum))
      stop("start's time must be before maximum.", call. = FALSE)
    if (!is.null(bodySteps) != !is.null(start$bodyIndex) ||
        (!is.null(bodySteps) && start$bodyIndex > length(bodySteps$body)))
      stop("start was saved with other physiology events.", call. = FALSE)
    if (!is.null(bodySteps)) {
      bodyIndex <- start$bodyIndex
      body <- bodySteps$body[[bodyIndex]]
      if (!isTRUE(volumeConversion) || circuit == "semi-closed") body$volumesAsStated <- TRUE
      props <- gasPropertiesOf(body)
      ratio <- gasPressureRatio(body)
      humid <- gasHumidityRatio(body)
      Qco <- if (is.null(cardiacOutput)) body$Q_cardiac else cardiacOutput
    }
    # (each gas's states as many as this run's: a step in cardiac output
    # splits the vessel-rich group in every body, gasBodySteps())
    if (!setequal(names(start$state), props$gas) ||
        any(vapply(props$gas, function(g) length(start$state[[g]]) != length(state[[g]]), TRUE)) ||
        (!is.null(start$co2) && length(start$co2) != length(co2)) ||
        is.null(start$co2) != is.null(co2) || is.null(start$o2v) != is.null(o2v) ||
        is.null(start$reservoir) != is.null(reservoir))
      stop("start was saved from a different run (its gases or states differ).", call. = FALSE)
    state <- start$state[props$gas]
    co2 <- start$co2
    o2v <- start$o2v
    reservoir <- start$reservoir
    lastSettings <- start$lastSettings
    lastBody <- start$lastBody
    rampStep <- start$rampStep
    # The record starts with the state saved
    times <- start$time
    bodyRow <- bodyIndex
    for (g in props$gas) record[[g]] <- matrix(state[[g]], nrow = 1)
    # The saved sample's own readings: its fresh gas's part of the circuit's
    # entry, the share rebreathed and the ventilation delivered, which the
    # next interval's settings do not give (Devin's and CodeRabbit's reviews
    # of PR 1206)
    saved <- function(x) if (is.numeric(x) && length(x) == 1) x else NA_real_
    for (g in props$gas) freshRecord[[g]] <- saved(start$fresh[[g]])
    rebreathedRecord <- saved(start$rebreathed)
    mvRecord <- saved(start$mv)
    co2Record <- if (is.null(co2)) NULL else matrix(co2, nrow = 1, dimnames = list(NULL, names(co2)))
    o2vRecord <- o2v
    reservoirRecord <- if (is.null(reservoir)) NULL else lapply(reservoir, function(x) x)
    changes <- c(start$time, changes[changes > start$time])
  }

  for (iv in seq_along(changes))
  {
    t0  <- changes[iv]

    # A physiology step at t0: the new body, the agent in each compartment
    # carried across
    if (!is.null(bodySteps)) {
      k <- findInterval(t0, bodySteps$time)
      if (k != bodyIndex) {
        newBody <- bodySteps$body[[k]]
        newProps <- gasPropertiesOf(newBody)
        state <- gasStateAcrossBodies(state, props, newProps,
                                      gasMachineLitres(body) / gasMachineLitres(newBody))
        from <- body
        body <- newBody
        props <- newProps
        ratio <- gasPressureRatio(body)
        humid <- gasHumidityRatio(body)
        Qco <- if (is.null(cardiacOutput)) body$Q_cardiac else cardiacOutput
        bodyIndex <- k
        # Carbon dioxide's blood and tissue tensions are as read at 37 C, so
        # they are carried as they are.  The alveolar tension is in vivo: at
        # a step in temperature the capillary blood keeps its content, so its
        # tension at the new temperature, and the alveolar gas in equilibrium
        # with it, is the old one times the ratio of the temperature factors
        # (gasCO2TemperatureFactor()), and the arterial tension as read at
        # 37 C is continuous across the step; at a fall in pressure the gas
        # phase loses its share (gasCO2AcrossPressure()).  Before the gases'
        # own step, whose inspired gas takes the excretion (CodeRabbit on
        # PR 1047: after it, the step's row took the old tension's, 24% too
        # much at a cooling to 32 C).
        # What the alveolar carbon dioxide would be after the step if it
        # went as the other alveolar gases go (gasStateAcrossPressure(): out
        # in proportion at a fall in the lungs' dry gas pressure, unchanged
        # at a rise), and what it is; the difference is room the other gases
        # give up or take (below)
        co2Room <- 0
        if (!is.null(co2)) {
          dryFrom <- gasPressureRatio(from) * gasHumidityRatio(from)
          dryTo <- gasPressureRatio(body) * gasHumidityRatio(body)
          asTheOthers <- co2[[1]] * min(1, dryTo / dryFrom)
          co2[1] <- gasCO2AcrossPressure(co2[[1]], from, body, weight) *
            gasCO2TemperatureFactor(from) / gasCO2TemperatureFactor(body)
          co2Room <- asTheOthers - co2[[1]]
        }
        # The ideal and open circuits hold no gas, so at a rise in pressure
        # the only gas there is to draw is fresh gas, in the share of the
        # inspired gas it makes up after the step (gasCircuitBlend()): all of
        # the rise where the flow covers what the lungs draw, none of it at no
        # flow, as gas the circuit cannot supply does not exist in the engine
        # (THE CLOSED CIRCUIT in the header).  Until this was found, a
        # vaporiser's setting was drawn at no flow, where gasSettingsAt()
        # gives every flowmeter gas 0 and the vaporiser its setting, so the
        # lungs drew 2% sevoflurane and nothing else (CodeRabbit on PR #864).
        drawn <- NULL
        stepProp <- function(st)
          if (uptakeEffect) coupledProp(st, 1) else buildProp(0, dt = 1)
        if (circuit != "semi-closed") {
          s <- gasSettingsAt(bySetting, t0, gasDeadSpace(body, deadSpace), ratio, gasFreshGasExpansion(body),
                             gasInspiratoryFraction(body), gasVapourAdds(body))
          p0 <- stepProp(state)
          drawn <- vapply(props$gas, function(g) {
            p <- p0[[g]]
            # No flow, nothing drawn: in apnoea gasCircuitBlend() calls the
            # inspired gas all fresh whatever the flow (CodeRabbit on PR #864)
            if (is.null(p$fresh)) NA_real_
            else if (s$Q <= 0) 0
            else p$fresh * p$Ffgf / ratio
          }, numeric(1))
        }
        # Before the ventilator starts the patient is breathing room air, not
        # the machine's gas: a rise in the lungs' dry gas pressure draws room
        # air, whatever the flowmeters and the vaporizer are set to (Devin's
        # review of PR 1180: a cooling at 2 minutes drew 2% sevoflurane into
        # lungs whose ventilator started at 5)
        unventilated <- !is.null(ventilatorStart) && t0 < ventilatorStart
        roomAir <- stats::setNames(rep(0, length(props$gas)), props$gas)
        roomAir[["nitrogen"]] <- AIR_FRACTION_N2 * 100
        roomAir[["oxygen"]] <- AIR_FRACTION_O2 * 100
        if (unventilated) drawn <- roomAir
        state <- gasStateAcrossPressure(state, from, body, circuit, inspired = drawn)
        # The reservoir at a step in the lungs' dry gas pressure, as the
        # lungs are taken (gasStateAcrossPressure()): where the pressure
        # falls, gas leaves at its composition and every tension falls with
        # it; where it rises the reservoir keeps what it holds, since
        # nothing has been delivered to fill it (Devin's review of PR 1161:
        # scaled up, a descent added 19 mL of sevoflurane to 40 with the
        # vaporizer off).  The exhaled gas refills it over the next minutes.
        if (!is.null(reservoir)) {
          dry <- gasPressureRatio(body) * gasHumidityRatio(body) /
            (gasPressureRatio(from) * gasHumidityRatio(from))
          # A step in temperature changes the litres the reservoir's volume
          # is counted in (gasMachineLitres(): its tensions are the lungs'
          # unit).  Cooling makes a litre hold more, so a tension held would
          # be agent that was never delivered (0.85 mL of sevoflurane, 1.6%
          # of what a reservoir held, at 37 to 32 C with the vaporizer off:
          # ChatGPT's round-5 audit, M-02); the reservoir keeps its
          # molecules, as the tissues do (gasStateAcrossBodies()), and the
          # exhaled gas refills it.  Warming, gas leaves at its composition
          # and the tensions stay.
          molecules <- gasMachineLitres(from) / gasMachineLitres(body)
          keep <- min(dry, 1) * min(molecules, 1)
          if (keep < 1) for (g in names(reservoir)) reservoir[[g]] <- reservoir[[g]] * keep
        }
        # The venous pool at a step in the haemoglobin.  Its state is a
        # CONTENT (mL/dL), and the Haemoglobin slider is the blood diluted or
        # concentrated: the saturation is what the blood keeps, so the content
        # goes with the haemoglobin.  Carried unchanged from 15 to 7 g/dL the
        # pool held 15.6 mL/dL in blood that can carry 9.4, the shunted blood
        # brought more oxygen than the end-capillary blood has, and the
        # arterial tension read 540 mmHg at a 10% shunt and 1,266 with an
        # endobronchial tube, above the alveolar 349 (Gemini's round-5 audit,
        # E-01).  The dissolved part, under 1% of it, is scaled with the rest.
        if (!is.null(o2v)) {
          hbOf <- function(b) if (is.null(b$haemoglobin)) ARTERIAL_OXYGEN_HAEMOGLOBIN else b$haemoglobin
          if (hbOf(body) != hbOf(from)) o2v <- o2v * hbOf(body) / hbOf(from)
        }
        # At a fall in pressure the alveolar gases leave at their composition,
        # but the arterial blood then returns part of the carbon dioxide the
        # gas lost (gasCO2AcrossPressure()), and that much more of the other
        # gases leaves with it, so that the alveolar gases still sum to the
        # pressure there is (CodeRabbit on PR 1047: at an ascent to 5000 m
        # they summed to 14 mmHg more)
        # The same holds for a step in temperature, and for both together:
        # carbon dioxide's alveolar tension steps by its own rule, and the
        # other gases make up the difference from the pressure there is,
        # leaving at their composition where there is too much and drawn at
        # the inspired composition where there is too little (CodeRabbit on
        # PR 1047, twice)
        if (co2Room != 0) {
          others <- sum(vapply(state, function(y) y[[2]], numeric(1))) / 100 * GAS_ALVEOLAR_TORR
          if (co2Room < 0 && others > -co2Room) {
            for (g in names(state)) state[[g]][2] <- state[[g]][2] * (1 + co2Room / others)
          } else if (co2Room > 0 && !is.null(drawn)) {
            for (g in names(state)) if (!is.na(drawn[g]))
              state[[g]][2] <- state[[g]][2] + unname(drawn[g]) * co2Room / GAS_ALVEOLAR_TORR
          }
        }
        # Their entry, the inspired gas, is set from the settings and the
        # body in force after the step, as each sub-step sets it, so the
        # step's row and a step at the end of the plot read it too
        # (CodeRabbit on PR #864: on an ascent to 5000 m the row kept the
        # sea-level oxygen, 98% where the fresh gas is 53%).
        if (circuit != "semi-closed") {
          p0 <- stepProp(state)
          for (g in props$gas)
            if (!is.null(p0[[g]]$fresh))
              state[[g]][1] <- if (unventilated)
                roomAir[[g]] * gasPressureRatio(body) * gasHumidityRatio(body)
              else entryOf(p0[[g]], state[[g]][2], reservoir[[g]])
        }
        # The record shows the step: the same time, the carried state
        times <- c(times, t0)
        bodyRow <- c(bodyRow, k)
        for (g in props$gas) record[[g]] <- rbind(record[[g]], state[[g]])
        if (!is.null(reservoir))
          for (g in props$gas) reservoirRecord[[g]] <- c(reservoirRecord[[g]], reservoir[[g]])
        for (g in props$gas) freshRecord[[g]] <- c(freshRecord[[g]],
          if (circuit != "semi-closed" && !is.null(p0[[g]]$fresh)) p0[[g]]$fresh * p0[[g]]$Ffgf
          else NA_real_)
        rebreathedRecord <- c(rebreathedRecord, rebreathedOf(p0[[props$gas[1]]]))
        if (!is.null(co2)) co2Record <- rbind(co2Record, co2)
        if (!is.null(o2v)) o2vRecord <- c(o2vRecord, o2v)
        # The ventilation after the step: its settings were read just above
        # (a step at the very end of the plot has no interval to take it
        # from; CodeRabbit on PR 1047)
        mvRecord <- c(mvRecord, if (circuit != "semi-closed") s$MV else NA_real_)
      }
    }
    if (iv == length(changes)) break

    t1  <- changes[iv + 1]
    len <- t1 - t0
    if (len <= 0) next

    # Enough sub-steps to draw a smooth curve, proportional to the share of the
    # simulation this interval occupies.  With uptakeEffect = FALSE accuracy
    # does not depend on this: the advance is exact at every step size.  With
    # the uptake coupling on (the default) it does: the coupling is frozen per
    # sub-step (below), so the sub-step also sets the accuracy, first order in
    # dt, and the sub-steps start short at each change of setting and grow
    # (gasSubSteps()), so the accuracy no longer depends on the plot's length.
    # See the UPDATE in the file header for measured sizes.
    # Settings are read at the START of the interval and held across it, which
    # is what makes the interval linear -- apart from the uptake coupling,
    # which is linearised per sub-step below.
    s <- gasSettingsAt(bySetting, t0, gasDeadSpace(body, deadSpace), ratio, gasFreshGasExpansion(body),
                       gasInspiratoryFraction(body), gasVapourAdds(body))

    # The sub-steps restart short only where something changed: a row that
    # repeats the settings in force carries on where the steps were, inside
    # the ramp or at the plot's step.  Until 2026-11-24 such a row inside the
    # ramp jumped to the plot's step (CodeRabbit on PR #858: a row repeating
    # nitrous oxide at 2 minutes of a day's plot took the first half hour's
    # error from 0.43 to 4.5 per cent).
    # (the rows recorded before this interval's settings were read, the
    # first and a physiology step's, are at its ventilation)
    mvRecord[is.na(mvRecord)] <- s$MV
    changed <- is.null(lastSettings) || !identical(s, lastSettings) ||
      bodyIndex != lastBody
    lastSettings <- s
    lastBody <- bodyIndex
    if (changed) rampStep <- GAS_STEP_FIRST
    steps <- gasSubSteps(len, dtNominal,
                         graded = uptakeEffect && !is.null(rampStep),
                         first = if (is.null(rampStep)) GAS_STEP_FIRST else rampStep)
    rampStep <- attr(steps, "nextStep")
    steps <- as.vector(steps)
    nSub <- length(steps)

    # Build one propagator per gas for this interval: y <- P y + q.
    #
    # Without the uptake coupling the gases are independent and the system is
    # constant across the whole interval, so the propagators are built once.
    # With it they are coupled through totUptake, which depends on the state, so
    # the system is no longer linear over the interval and the propagators are
    # rebuilt every sub-step from the state at the START of that step.
    #
    # That is GasMan's own treatment -- it freezes fTotUptake per tick too --
    # but the propagation WITHIN each step stays exact here where GasMan
    # splits.  This removes GasMan's splitting error but not the error of
    # freezing the coupling, which is first order in dt: the sub-step is exact
    # for the frozen coefficients, not for the coupled equations.  (An earlier
    # version of this comment called the result "strictly more accurate" and
    # step-independent; neither was shown, and the second is false -- audit
    # finding F07.)  The two engines converge as dt shrinks rather than
    # agreeing digit-for-digit at any fixed dt.
    # (buildProp() and coupledProp(), defined before the loop, read the
    # settings `s` and the body in force when they are called.)

    # Uncoupled, the steps are uniform (gasSubSteps()) and one propagator
    # serves them all
    prop <- if (uptakeEffect) NULL else buildProp(0, dt = steps[[1]])

    stepStates <- list()
    for (g in props$gas) stepStates[[g]] <- matrix(NA_real_, nSub, length(state[[g]]))
    stepFresh <- stats::setNames(lapply(props$gas, function(g) rep(NA_real_, nSub)), props$gas)
    stepReservoir <- stats::setNames(lapply(props$gas, function(g) rep(NA_real_, nSub)), props$gas)
    stepRebreathed <- rep(NA_real_, nSub)
    # Carbon dioxide: linear over the interval (the flows are fixed), so one
    # propagator per distinct sub-step length
    stepCO2 <- if (is.null(co2)) NULL else matrix(NA_real_, nSub, length(co2))
    stepO2v <- rep(NA_real_, nSub)
    co2System <- if (is.null(co2)) NULL else gasCO2System(body, s$VA, Qco, weight)
    co2Props <- list()

    holding <- !is.null(ventilatorStart) && t0 < ventilatorStart
    for (k in seq_len(nSub))
    {
      if (holding) {
        # breathing room air: nothing moves (BEFORE THE VENTILATOR STARTS)
        for (g in props$gas) {
          stepStates[[g]][k, ] <- state[[g]]
          if (!is.null(reservoir)) stepReservoir[[g]][k] <- reservoir[[g]]
        }
        if (!is.null(co2)) stepCO2[k, ] <- co2
        if (!is.null(o2v)) stepO2v[k] <- o2v
        next
      }
      if (uptakeEffect) prop <- coupledProp(state, steps[[k]])
      # The venous pool cannot go below empty.  Where the step would take it
      # there (the tissues consuming more than the blood brings), the step is
      # taken again with the pool held empty and the lungs giving up only
      # what the blood can carry, flow x end-capillary content (Devin's
      # review of PR 1180: the lungs were charged the whole consumption).
      if (!is.null(o2v) && isTRUE(prop[["oxygen"]]$store)) {
        po <- prop[["oxygen"]]
        y <- c(state[["oxygen"]], if (!is.null(reservoir)) reservoir[["oxygen"]], o2v)
        if (as.vector(po$P %*% y + po$q)[length(y)] < 0) {
          prop <- coupledProp(state, steps[[k]], emptied = TRUE)
          # ... and the pool ends the step empty
          o2v <- 0
        }
      }

      # Every gas advances from the state at the start of the sub-step, so the
      # update is simultaneous rather than sequential and no gas sees another's
      # new value within a step.
      newState <- state
      for (g in props$gas)
      {
        # oxygen's venous pool rides as its last state (gasOxygenWithStore())
        pooled <- g == "oxygen" && isTRUE(prop[[g]]$store)
        tail <- if (pooled) o2v else NULL
        if (is.null(reservoir)) {
          y <- as.vector(prop[[g]]$P %*% c(state[[g]], tail) + prop[[g]]$q)
          m <- length(state[[g]])
          newState[[g]] <- y[seq_len(m)]
          if (pooled) o2v <- max(y[m + 1L], 0)
        } else {
          # with the reservoir as the state after the gas's own (gasCircleRows())
          y <- as.vector(prop[[g]]$P %*% c(state[[g]], reservoir[[g]], tail) + prop[[g]]$q)
          m <- length(state[[g]])
          newState[[g]] <- y[seq_len(m)]
          reservoir[[g]] <- max(y[m + 1L], 0)
          stepReservoir[[g]][k] <- reservoir[[g]]
          if (pooled) o2v <- max(y[m + 2L], 0)
        }

        # Ideal circuit: F_circ = f F_fgf + (1 - f) F_alv, set from the new
        # alveolar tension.
        if (!is.null(prop[[g]]$fresh))
        {
          newState[[g]][1] <- entryOf(prop[[g]], newState[[g]][2], reservoir[[g]])
          stepFresh[[g]][k] <- prop[[g]]$fresh * prop[[g]]$Ffgf
          if (g == props$gas[1]) stepRebreathed[k] <- rebreathedOf(prop[[g]])
        }

        # Oxygen cannot go negative (Shafer, 2026-10-05).  Metabolic consumption
        # is modelled as a constant sink, which is right while there is oxygen
        # to consume but, unchecked, drives the fraction below zero whenever
        # supply cannot meet demand (apnea, or a hypoxic mixture).  Flooring at
        # zero after each sub-step is the statement that consumption stops when
        # nothing is left.  The linear advance within the sub-step is unchanged,
        # so a run that never reaches zero is unaffected to the last digit.
        # (Claude Code, Claude Fable 5.1; verified by test-gas-engine.R.)
        if (g == "oxygen") newState[[g]] <- pmax(newState[[g]], 0)

        stepStates[[g]][k, ] <- newState[[g]]
      }
      state <- newState
      if (!is.null(o2v)) stepO2v[k] <- o2v
      # after the gases, which took the excretion at the sub-step's start
      if (!is.null(co2)) {
        # in the volume the alveoli exhaled over this sub-step: the
        # ventilation, plus the gas the blood gave back (coupledProp())
        exhaled <- attr(prop, "exhaledVA")
        if (is.null(exhaled) || exhaled == s$VA) {
          key <- format(steps[[k]], digits = 15)
          if (is.null(co2Props[[key]]))
            co2Props[[key]] <- gasPropagator(co2System$A, co2System$b, steps[[k]])
          co2Step <- co2Props[[key]]
        } else {
          A <- co2System$A
          A[1, 1] <- A[1, 1] - gasCO2GasCapacity(body) * (exhaled - s$VA) /
            gasCO2Stores(body, weight)$CL
          co2Step <- gasPropagator(A, co2System$b, steps[[k]])
        }
        co2[] <- pmax(as.vector(co2Step$P %*% co2 + co2Step$q), 0)
        stepCO2[k, ] <- co2
      }
    }

    # The last sub-step's end is t1 itself, not a sum that rounding moves
    times <- c(times, t0 + cumsum(steps)[-nSub], t1)
    bodyRow <- c(bodyRow, rep(bodyIndex, nSub))
    for (g in props$gas) record[[g]] <- rbind(record[[g]], stepStates[[g]])
    for (g in props$gas) freshRecord[[g]] <- c(freshRecord[[g]], stepFresh[[g]])
    rebreathedRecord <- c(rebreathedRecord, stepRebreathed)
    if (!is.null(reservoir))
      for (g in props$gas) reservoirRecord[[g]] <- c(reservoirRecord[[g]], stepReservoir[[g]])
    if (!is.null(co2)) co2Record <- rbind(co2Record, stepCO2)
    if (!is.null(o2v)) o2vRecord <- c(o2vRecord, stepO2v)
    mvRecord <- c(mvRecord, rep(s$MV, nSub))
  }

  timeLine <- times
  nT  <- length(timeLine)
  out <- record

  # Assemble the reported series.  Alveolar tension is state 2 for every gas;
  # brain (vessel-rich group) tension is state 3 for the soluble gases.
  results <- data.frame()
  for (g in props$gas)
  {
    results <- rbind(results, data.frame(
      Drug = g, Time = timeLine, Site = "Alveolar", Y = out[[g]][, 2],
      stringsAsFactors = FALSE))
    if (g != "oxygen")
      results <- rbind(results, data.frame(
        Drug = g, Time = timeLine, Site = "Brain", Y = out[[g]][, 3],
        stringsAsFactors = FALSE))
  }

  # (5) MAC, from the ALVEOLAR tension -- state 2, not the brain state 3.
  #
  # Minimum Alveolar Concentration is alveolar by definition, it is what is
  # clinically titrated to, and it is what GasMan itself reports: its CSV
  # export writes GetALV(fMin, ng) / m_fMAC.  An earlier version of this file
  # used the brain tension, which lags alveolar and is not what MAC means.
  #
  # Two things here are stanpumpR's, with no GasMan counterpart to be faithful
  # to.  GasMan emits ONE ROW PER AGENT, each with its own MAC column, and
  # never sums them; additive MAC across agents is ours.  And GasMan uses
  # m_fMAC raw, with no age term, so macForAge() is ours too -- a validation run
  # against GasMan output must use the reference age.
  # MAC at each row's body temperature (physiology events step it)
  rowBodies <- if (is.null(bodySteps)) list(body) else bodySteps$body
  macTotal <- gasMacSum(out, 2L, bodyRow, rowBodies, age)
  results <- rbind(results, data.frame(
    Drug = "MAC", Time = timeLine, Site = "MAC", Y = macTotal,
    stringsAsFactors = FALSE))

  # The body, circuit and patient go with the states, so a reader of them (the
  # Visualizer's gas run, R/viewerRun.R) knows each compartment's capacity
  # without rebuilding them.
  # Qco is the cardiac output the simulation ran on, an explicit override
  # included, so the washout runs on the same flows (gasWashout()); deadSpace
  # the share of minute ventilation that did not reach the alveoli, so the
  # Visualizer can say the alveolar ventilation the engine ran on.
  # With physiology events, `body` and `Qco` are those in force at time 0,
  # and `bodySteps` the rest (gasWashout() works through them)
  if (!is.null(bodySteps)) {
    # The body in force at time 0: an event at time 0 is in force from it
    # (the gas typical band reads it; ChatGPT's review of PR #796, finding 9)
    body <- bodySteps$body[[max(1L, findInterval(0, bodySteps$time))]]
    Qco <- if (is.null(cardiacOutput)) body$Q_cardiac else cardiacOutput
  }
  # Everything the engine carries from one interval to the next, at the run's
  # end, for a later run to resume from (`start`, above)
  endState <- structure(list(
    time = utils::tail(timeLine, 1), circuit = circuit,
    state = state, co2 = co2, o2v = o2v, reservoir = reservoir,
    bodyIndex = if (is.null(bodySteps)) NULL else bodyIndex,
    lastSettings = lastSettings, lastBody = lastBody, rampStep = rampStep,
    fresh = lapply(freshRecord, function(x) utils::tail(x, 1)),
    rebreathed = utils::tail(rebreathedRecord, 1), mv = utils::tail(mvRecord, 1)),
    class = "gasEngineState")
  list(results = results, state = out, timeLine = timeLine, freshEntry = freshRecord,
       endState = endState,
       # the circle's reservoir of exhaled gas at each time, by gas (NULL
       # without one)
       reservoir = reservoirRecord,
       # the share of the inspired gas that was already exhaled, 0 to 1, at
       # each time (the first row takes the second's; NA with the semi-closed
       # circuit, whose inspired gas is its box's)
       rebreathed = {
         if (length(rebreathedRecord) > 1 && is.na(rebreathedRecord[1]))
           rebreathedRecord[1] <- rebreathedRecord[2]
         rebreathedRecord
       },
       body = body, circuit = circuit, weight = weight, age = age, Qco = Qco,
       deadSpace = deadSpace, bodySteps = bodySteps, bodyRow = bodyRow,
       cardiacOutput = cardiacOutput,
       # The carbon dioxide state at each time (gasCarbonDioxide() reads it)
       carbonDioxide = co2Record,
       # the venous pool's oxygen content at each time, mL/dL (NULL without
       # the store)
       venousOxygen = o2vRecord,
       # The delivered minute ventilation at each time, L/min (a step at the
       # very end of the plot keeps the last interval's)
       ventilation = {
         if (anyNA(mvRecord)) mvRecord[is.na(mvRecord)] <-
           if (all(is.na(mvRecord))) 0 else utils::tail(mvRecord[!is.na(mvRecord)], 1)
         mvRecord
       })
}

#' Summed MAC multiples of one state of every potent agent
#'
#' Each potent agent's tension divided by its MAC at the patient's age and
#' the body temperature in force at each row, summed over the agents.
#' Column 2, the alveolar tension, is the engine's MAC series; column 3, the
#' brain (vessel-rich group), is the MAC panel's effect-site line
#' (\code{gasBrainMac()}).
#'
#' @param state named list of state matrices, one per gas, a row per time
#' @param column the state's column: 2 alveolar, 3 brain
#' @param bodyRow the body in force at each row (an index into \code{bodies})
#' @param bodies the gas bodies
#' @param age years
#' @returns the summed MAC multiple at each row
#' @keywords internal
gasMacSum <- function(state, column, bodyRow, bodies, age)
{
  total <- rep(0, length(bodyRow))
  for (k in unique(bodyRow))
  {
    rows <- which(bodyRow == k)
    pk <- gasPropertiesOf(bodies[[k]])
    for (g in intersect(pk$gas[pk$potent], names(state)))
      total[rows] <- total[rows] +
        state[[g]][rows, column] / macForAge(pk$MAC40[pk$gas == g], age)
  }
  total
}

#' The summed brain MAC of a run
#'
#' The MAC panel's dashed "effect site" line: the sum over the potent agents
#' of each one's brain (vessel-rich group) tension over its MAC, where the
#' solid line sums the alveolar tensions.  Shafer, 2026-11-25 (Gemini's
#' gas-engine audit, C-04 and D-05): "I think Ted Eger would have approved."
#' With cardiac output off normal, state 3 is the brain and heart alone
#' (\code{gasTissueShares()}), the effect site.
#'
#' @param sim \code{advanceClosedFormGas()}'s value
#' @returns a data frame of Time and Y, one row per time of the run
#' @keywords internal
gasBrainMac <- function(sim)
{
  bodies <- if (is.null(sim$bodySteps)) list(sim$body) else sim$bodySteps$body
  bodyRow <- if (is.null(sim$bodyRow)) rep(1L, length(sim$timeLine)) else sim$bodyRow
  data.frame(Time = sim$timeLine,
             Y = gasMacSum(sim$state, 3L, bodyRow, bodies, sim$age))
}

#' The agent carried across a change of body temperature
#'
#' A physiology event steps the body at a time (R/physiologyEvents.R).  What
#' is conserved is the amount of agent in each compartment.  In a gas phase
#' (the circuit and the alveoli) the amount is the partial pressure times
#' the volume, and neither the volume nor the partial pressure changes with
#' a step in cardiac output or temperature (a step in altitude moves gas in
#' or out of them, \code{gasStateAcrossPressure()}, which the engine applies
#' after this).  In a tissue the amount is the partial pressure times the
#' volume times the tissue:gas partition coefficient, which temperature
#' changes (gasPropertiesAt()), so the tension steps by the ratio of the old
#' coefficient to the new: a cooled tissue holds the same agent at a lower
#' tension.  A change of cardiac output changes only flows; the tissue
#' volumes are the same in every body of one run (gasBodySteps() splits the
#' vessel-rich group in all of them or none).  An endobronchial tube halves
#' the alveolar volume the engine ventilates: the gas of the lung it closes
#' is trapped and not followed, and the lung it reopens returns at the
#' ventilated lung's tension (R/endobronchial.R says the trapped gas is not
#' modelled).  Oxygen and nitrogen's tissue coefficients do not change with
#' temperature (gasPropertiesAt() changes the volatile agents' and nitrous
#' oxide's), so nitrogen's tissue tensions move only by \code{molecules},
#' below; oxygen has no tissue states.
#'
#' The tissue's capacity is a volume of gas at the body's own temperature, so
#' the same capacity times tension is fewer molecules in a warmer tissue.
#' \code{molecules} carries that: the old body's \code{gasMachineLitres()}
#' over the new one's, (273.15 + T_new) / (273.15 + T_old), which keeps the
#' agent itself across a step in temperature (3\% from 37 to 28 C).  Until
#' 2026-11-28 the capacity times tension was kept, and a cooled patient gained
#' that 3\% of every tissue's agent (Devin's review of PR 1013, reproduced).
#'
#' @param state named list of state vectors, one per gas
#' @param from,to gasPropertiesAt() tables of the two bodies
#' @param molecules the old body's litres at the machine per litre in the
#'   lungs over the new body's; 1 where the temperature does not step
#' @returns the state in the new body
#' @keywords internal
gasStateAcrossBodies <- function(state, from, to, molecules = 1)
{
  for (g in names(state)) {
    if (g == "oxygen") next
    a <- from[from$gas == g, ]
    b <- to[to$gas == g, ]
    if (nrow(a) != 1 || nrow(b) != 1) next
    la <- gasPartitionTissueGas(a)
    lb <- gasPartitionTissueGas(b)
    y <- state[[g]]
    n <- length(y)
    tissues <- c("brain", "muscle", "fat", "brain")[seq_len(n - 2L)]
    y[3:n] <- y[3:n] * unname(la[tissues] / lb[tissues]) * molecules
    state[[g]] <- y
  }
  state
}

#' The gas phases carried across a change of barometric pressure
#'
#' The circuit's and the alveoli's tensions are partial pressures relative to
#' sea level (R/altitude.R): the circuit's dry gas totals \code{100 r}, r the
#' barometric pressure over a standard atmosphere (\code{gasPressureRatio()}),
#' and the alveoli's, humidified, \code{100 r h} (\code{gasHumidityRatio()}),
#' that is \code{100 (P - 47) / (760 - 47)}.  At a step in altitude the
#' lungs and the circuit keep their volume.  Where the pressure falls, gas
#' leaves each of them at its own composition, so every tension is scaled by
#' the new total over the old.  Where it rises, gas enters: the alveoli keep
#' what they hold and draw in gas to make up the difference.  The
#' semi-closed circuit, GasMan's, is not stepped: \code{advanceClosedFormGas()}
#' refuses a step in altitude with it (Steven Shafer, 2026-11-26; ChatGPT's
#' round-2 gas audit, B-02), since GasMan has no altitude and scaling its
#' stored gas up created gas with no source.  The ideal and open circuits
#' hold no gas, so the only gas the lungs can
#' draw is fresh gas at the new pressure, in the share of the inspired gas it
#' makes up (\code{gasCircuitBlend()}; the engine computes it,
#' \code{inspired}): all of the rise where the flow covers what they draw,
#' none at no flow, where the vaporiser therefore adds nothing.  Their entry,
#' the inspired gas, which the engine sets from the settings in force after
#' the step, is not scaled (scaled, a 2% sevoflurane vaporiser read 3.77% for
#' one row at a descent from 5000 m; CodeRabbit on PR #864).
#' Dissolved agent does not move at the step (tissue tensions are
#' unchanged).  Until 2026-11-24 the gas phases kept their tensions, so just
#' after a step from sea level to 5000 m the alveolar gases summed to 94% of
#' a standard atmosphere where at most 52% fits, and the alveolar oxygen read
#' twice what the new pressure allows (Gemini's gas-engine audit of
#' 2026-11-23, C-07).
#'
#' @param state named list of state vectors, one per gas (circuit first,
#'   alveoli second)
#' @param from,to the bodies before and after the step
#' @param circuit the breathing circuit ("ideal", "semi-closed" or "open")
#' @param inspired for the ideal and open circuits, by gas, what the lungs
#'   draw in where the pressure rises, as percent of the gas drawn: the fresh
#'   gas's composition times its share of the inspired gas after the step,
#'   so less than 100 in all where the flow does not cover the draw.  NULL
#'   draws the circuit's own gas.
#' @returns the state after the step
#' @keywords internal
gasStateAcrossPressure <- function(state, from, to, circuit = "ideal", inspired = NULL)
{
  r1 <- gasPressureRatio(from)
  r2 <- gasPressureRatio(to)
  # The dry gas pressure in the lungs: it steps with the altitude and, since
  # the water vapour follows body temperature (gasWaterVapourPressure()),
  # with the temperature too, by 1.6% from 37 to 32 C
  a1 <- r1 * gasHumidityRatio(from)
  a2 <- r2 * gasHumidityRatio(to)
  if (isTRUE(all.equal(a1, a2, tolerance = 1e-12))) return(state)
  # The semi-closed circuit never steps the altitude: advanceClosedFormGas()
  # refuses it (Steven Shafer, 2026-11-26; ChatGPT's round-2 gas audit,
  # B-02).  Scaling its stored gas up at a rise in pressure, as this did,
  # created gas with no source: 2.37 L of nitrogen at no flow from 3000 m to
  # sea level.
  if (circuit == "semi-closed")
    stop("gasStateAcrossPressure(): the semi-closed circuit does not step the altitude",
         call. = FALSE)
  for (g in names(state)) {
    y <- state[[g]]
    # The composition of the gas drawn in, as a fraction of its dry gas (x 100)
    drawn <- if (is.null(inspired) || is.na(inspired[g])) y[1] / r1 else unname(inspired[g])
    y[2] <- if (a2 < a1) y[2] * a2 / a1 else y[2] + drawn * (a2 - a1)
    state[[g]] <- y
  }
  state
}

#' What a gas body carries that GasMan's does not
#'
#' The semi-closed circuit takes only GasMan's body (Steven Shafer,
#' 2026-11-26; \code{advanceClosedFormGas()}): no temperature but 37 C, no
#' altitude, no endobronchial tube, no cardiac-output slider (a cardiac output
#' given as GasMan's own setting, \code{simulateGases(cardiacOutput =)}, is
#' GasMan's), no haemoglobin but the default, and GasMan's linear scaling by
#' weight, not body composition (the 70 kg, 170 cm, 35-year-old man, whose
#' composed body is GasMan's standard, is GasMan's).
#'
#' @param body a gas body
#' @returns the names of what the body carries that GasMan's does not, or
#'   NULL
#' @keywords internal
gasNotGasMansBody <- function(body)
{
  out <- character(0)
  if (!is.null(body$temperature) && body$temperature != 37) out <- c(out, "body temperature")
  if (!is.null(body$altitude) && body$altitude != ALTITUDE_DEFAULT) out <- c(out, "altitude")
  if (isTRUE(body$endobronchial)) out <- c(out, "endobronchial intubation")
  else if (gasShunt(body) > 0) out <- c(out, "a shunt")
  if (!is.null(body$V_vrgRest) || (!is.null(body$cardiac) && body$cardiac != 1))
    out <- c(out, "the cardiac-output slider")
  if (!is.null(body$haemoglobin) && body$haemoglobin != ARTERIAL_OXYGEN_HAEMOGLOBIN)
    out <- c(out, "haemoglobin")
  if (!is.null(body$metabolism) && body$metabolism != GAS_METABOLISM_DEFAULT)
    out <- c(out, "the metabolism slider")
  if (!is.null(body$respiratoryQuotient) && body$respiratoryQuotient != GAS_RESPIRATORY_QUOTIENT)
    out <- c(out, "a respiratory quotient")
  # no carbon dioxide state there for a pH to be read from (Gemini's round-3
  # audit, B-01)
  if (!is.null(body$bicarbonate) && body$bicarbonate != GAS_BICARBONATE_DEFAULT)
    out <- c(out, "a bicarbonate")
  if (!is.null(body$deadSpace)) out <- c(out, "a dead space")
  if (!is.null(body$composition) &&
      !isTRUE(all.equal(unname(body$composition), c(1, 1))))
    out <- c(out, "body composition (GasMan scales linearly with weight)")
  if (length(out) == 0) NULL else out
}

#' The bodies of a gas run with physiology events
#'
#' @param weight patient weight, kg
#' @param events physiologyEventsFrom()'s data frame, at least one row
#' @param base the patient's body before physiology (getGasBody()), by
#'   default GasMan's linear scaling of \code{weight}
#' @param metabolicOutput whether a state's cardiac output follows its
#'   metabolism (gasBodyMetabolism(); FALSE in GasMan's mode)
#' @param anesthesiaShunt the shunt of a state without the tube whose shunt
#'   is the default: 10%, or 0 in GasMan's mode (Devin's review of PR 1022:
#'   with events the zero-shunt default reached only the body the events
#'   replace)
#' @returns list(time, body): normal physiology from 0 and each event's from
#'   its time.  If any body has cardiac output off normal, every body splits
#'   the vessel-rich group (gasBodyPhysiology(split = TRUE)), so the states
#'   are the same in all of them.  A body in force for no time (normal
#'   physiology when an event is at 0, or an event at the same time as the
#'   next) is left out: until 2026-11-24 the run started in the normal body
#'   whatever an event at 0 said, so its lungs started at sea-level room air
#'   at 5000 m (752 Torr where the ambient pressure is 420), its first time
#'   was recorded twice, and the Visualizer refused a run whose temperature
#'   was 30 C throughout as one whose temperature changed (Gemini's
#'   gas-engine audit of 2026-11-23, C-07).
#' @keywords internal
gasBodySteps <- function(weight, events, base = getGasBody(weight),
                         anesthesiaShunt = GAS_SHUNT_ANESTHESIA, metabolicOutput = TRUE)
{
  states <- physiologyEventStates(events)
  split <- any(vapply(states, function(x) x[["cardiac"]] != 1, TRUE))
  bodies <- lapply(states, function(x) {
    body <- gasBodyPhysiology(base, x[["cardiac"]], split = split)
    if (x[["temperature"]] != 37) body$temperature <- unname(x[["temperature"]])
    if (x[["altitude"]] != ALTITUDE_DEFAULT) body$altitude <- unname(x[["altitude"]])
    tube <- x[["endobronchial"]] == 1
    # Without the tube a state at the default shunt takes the run's own:
    # none in GasMan's mode (simulateGases())
    shunt <- if (!tube && x[["shunt"]] == GAS_SHUNT_ANESTHESIA) anesthesiaShunt else x[["shunt"]]
    body <- gasBodyEndobronchial(body, tube, shunt)
    if (x[["haemoglobin"]] != ARTERIAL_OXYGEN_HAEMOGLOBIN)
      body$haemoglobin <- unname(x[["haemoglobin"]])
    # each state's metabolism, and with it its cardiac output
    # (gasBodyMetabolism())
    body <- gasBodyMetabolism(body, x[["metabolism"]], output = metabolicOutput)
    if (x[["respiratoryQuotient"]] != GAS_RESPIRATORY_QUOTIENT)
      body$respiratoryQuotient <- unname(x[["respiratoryQuotient"]])
    if (x[["bicarbonate"]] != GAS_BICARBONATE_DEFAULT)
      body$bicarbonate <- unname(x[["bicarbonate"]])
    # the dead space (gasDeadSpace(); Shafer, 2026-12-07)
    if (abs(x[["deadSpace"]] - GAS_DEAD_SPACE_FRACTION) > 1e-12)
      body$deadSpace <- unname(x[["deadSpace"]])
    body
  })
  time <- c(0, events$Time)
  keep <- c(time[-1] > time[-length(time)], TRUE)
  list(time = time[keep], body = bodies[keep])
}

# The checks simulateGases() makes of what a caller hands it (the app's own
# inputs are held to range before they get here)
gasCheckRun <- function(gasDose, weight, age, height, cardiacOutput, deadSpace)
{
  one <- function(x) is.numeric(x) && length(x) == 1 && !is.na(x)
  if (!one(weight) || !is.finite(weight) || weight <= 0)
    stop("Invalid weight: ", format(weight), " (a number of kg above 0)", call. = FALSE)
  if (!one(age) || !is.finite(age) || age < 0)
    stop("Invalid age: ", format(age), " (a number of years, 0 or more)", call. = FALSE)
  if (!is.null(height) && !(length(height) == 1 && is.na(height)) &&
      (!one(height) || !is.finite(height) || height <= 0))
    stop("Invalid height: ", format(height), " (a number of cm above 0)", call. = FALSE)
  if (!is.null(cardiacOutput) && (!one(cardiacOutput) || !is.finite(cardiacOutput) || cardiacOutput <= 0))
    stop("Invalid cardiac output: ", format(cardiacOutput), " (L/min, above 0)", call. = FALSE)
  if (!one(deadSpace) || deadSpace < 0 || deadSpace >= 1)
    stop("Invalid dead space: ", format(deadSpace), " (a fraction of each breath, 0 to below 1)",
         call. = FALSE)
  bad <- !is.finite(gasDose$Time) | !is.finite(gasDose$Dose) | gasDose$Dose < 0
  if (any(bad))
    stop("Invalid gas row: ", gasDose$Drug[bad][1], " ", format(gasDose$Dose[bad][1]),
         " at ", format(gasDose$Time[bad][1]), " (a setting of 0 or more at a finite time)",
         call. = FALSE)
  invisible(TRUE)
}


#' Simulate every inhaled gas in a dose table as one coupled group
#'
#' The gases share one breathing circuit and one alveolar ventilation, so they
#' cannot be simulated -- or cached -- drug by drug the way the intravenous
#' drugs are.  Total fresh gas flow is the sum of the air, oxygen and nitrous
#' oxide rows, so changing any one of them changes every gas trajectory.  This
#' function therefore takes the whole dose table and simulates all of the gas
#' rows together in a single call.
#'
#' The gas rows must also be kept away from \code{recalculatePK()} and
#' \code{simCpCe()}: the former would call \code{eval(call("air", ...))} and
#' fail, since the gases have no \code{drugs_*.R} covariate function, and the
#' latter converts every dose to a mass, which a gas tension is not.
#'
#' @param doseTable a cleaned dose table with \code{Drug}, \code{Time} in
#'   minutes, and \code{Dose}.  Non-gas rows are ignored.
#' @param weight patient weight in kg
#' @param age patient age in years
#' @param maximum simulation length in minutes
#' @param cardiacOutput optional override in L/min; defaults to GasMan's 5 L/min at 70 kg, scaled by (weight/70)^0.75
#' @param physiology NULL, or the physiology sliders' factors (see
#'   \code{getDrugPK()}); only \code{cardiac} acts on the gases, through
#'   \code{gasBodyPhysiology()}: cardiac output and its split among the tissue
#'   groups
#' @param temperature NULL (37 C), or the body temperature in C, which sets
#'   the agents' solubility and MAC (\code{gasPropertiesAt()}); kept in the
#'   body as \code{temperature}
#' @param altitude NULL (sea level), or metres above sea level (0 to 7000),
#'   kept in the body as \code{altitude}; the barometric pressure it sets
#'   (\code{barometricPressure()}, R/altitude.R) changes the fresh gas, room
#'   air and the volume taken up, not the potency
#' @param endobronchial TRUE for an endobronchial tube: one lung ventilated,
#'   the other perfused and shunting (\code{gasBodyEndobronchial()},
#'   R/endobronchial.R)
#' @param physiologyEvents NULL, or physiologyEventsFrom()'s data frame
#'   (R/physiologyEvents.R): with any row, physiology is normal from time 0
#'   and each event's from its time (cardiac output, temperature, altitude
#'   and intubation, \code{gasBodySteps()}), the agent in each compartment
#'   carried across each step, and \code{physiology}, \code{temperature},
#'   \code{altitude}, \code{endobronchial}, \code{haemoglobin} and
#'   \code{shunt} are not used
#' @param haemoglobin NULL (15 g/dL), or the haemoglobin, g/dL, of the
#'   arterial oxygen read off the run (\code{gasArterialOxygen()},
#'   R/arterialOxygen.R), kept in the body as \code{haemoglobin}.  The engine
#'   reads it too: three times it is the haematocrit, with which each volatile
#'   agent's blood:gas coefficient moves (\code{gasPropertiesOf()})
#' @param shunt the share of cardiac output that passes no ventilated
#'   alveoli, 0 to 0.5, for every gas (R/endobronchial.R).  NULL is the
#'   default: 0.1, the shunt under anesthesia, without an endobronchial tube
#'   and 0.5 with one; 0 with the semi-closed circuit or
#'   \code{volumeConversion = FALSE}, GasMan having no shunt
#' @param height,sex the patient's height (cm) and sex, which with \code{age}
#'   scale the compartments by body composition (getGasBody()); NULL for
#'   GasMan's linear scaling in weight
#' @param volumeConversion as in \code{advanceClosedFormGas()}; FALSE to compare
#'   with GasMan
#' @param ieRatio the I:E ratio as the expiratory part to one of inspiration
#'   (1, 1.5, 2, 3 or 4; NULL for the default 1:2), one for the whole run:
#'   the delivered ventilation is the ventilation row plus I / (I + E) of the
#'   fresh gas flow.  No fresh gas is added with the semi-closed circuit or
#'   \code{volumeConversion = FALSE}, as in GasMan.
#' @param metabolism oxygen consumption as a multiple of normal, 0.5 to 2
#'   (\code{checkMetabolism()}); NULL for normal.  Body temperature acts on it
#'   too, a Q10 of 2 (\code{gasMetabolicFactor()}).  Not in GasMan's mode.
#' @param oxygenStore FALSE for a run without the oxygen stored in venous
#'   blood, the lungs giving up the consumption alone
#' @param circleVolume the volume of the circle's reservoir of exhaled gas, L
#'   (\code{gasCircleRows()}): NULL is \code{GAS_CIRCLE_VOLUME} with the
#'   ideal circuit and none in GasMan's mode (\code{volumeConversion = FALSE})
#'   or with its circuit; 0 is the ideal circuit with no volume
#' @param bicarbonate plasma bicarbonate, 20 to 32 mEq/L (24 by default), from
#'   which the pH that \code{gasCarbonDioxide()} reports is computed
#' @param respiratoryQuotient carbon dioxide produced per oxygen consumed, 0.7
#'   to 1.0; NULL for 0.8
#' @param adjustToFFM FALSE for GasMan's linear scaling whatever is given
#'   (the Patient Profile's fat-free-mass switch)
#' @param uptakeEffect,circuit,deadSpace,oxygenUptake,start,step passed to
#'   \code{advanceClosedFormGas()}
#' @param parameters NULL, or the caller's own values of the model's
#'   parameters, a named list or vector (\code{GAS_PARAMETERS}: the body's
#'   volumes, flows, oxygen consumption and dead space, and each gas's
#'   blood:gas and tissue:gas coefficients and MAC at age 40 and 37 C, named
#'   \code{"<coefficient>.<gas>"}), replacing the patient's: what
#'   \code{simulateGasesBatch()} runs a population through
#'
#' @returns \code{NULL} if the dose table contains no gases, otherwise the list
#'   returned by \code{advanceClosedFormGas()}
#' @export
simulateGases <- function(doseTable, weight = 70, age = 50, maximum = 60,
                          cardiacOutput = NULL, uptakeEffect = TRUE,
                          circuit = c("ideal", "semi-closed"),
                          deadSpace = GAS_DEAD_SPACE_FRACTION,
                          oxygenUptake = TRUE,
                          # Appended after the pre-existing arguments, so a
                          # positional call keeps its binding (exported).
                          physiology = NULL, temperature = NULL,
                          altitude = NULL, endobronchial = FALSE,
                          physiologyEvents = NULL, haemoglobin = NULL,
                          shunt = NULL, height = NULL, sex = NULL,
                          adjustToFFM = TRUE, volumeConversion = TRUE,
                          ieRatio = NULL, metabolism = NULL,
                          respiratoryQuotient = NULL, bicarbonate = NULL,
                          circleVolume = NULL, oxygenStore = TRUE,
                          start = NULL, step = NULL, parameters = NULL)
{
  circuit <- match.arg(circuit)
  if (is.null(doseTable) || nrow(doseTable) == 0) return(NULL)

  gasRows <- doseTable[isGasDrug(doseTable$Drug), , drop = FALSE]
  if (nrow(gasRows) == 0) return(NULL)

  gasDose <- data.frame(
    Time = as.numeric(gasRows$Time),
    Drug = as.character(gasRows$Drug),
    Dose = as.numeric(gasRows$Dose),
    stringsAsFactors = FALSE
  )
  # the ventilation's unit says whether the fresh gas is compensated for
  # (gasSplitSettings())
  if (!is.null(gasRows$Units)) gasDose$Units <- as.character(gasRows$Units)
  gasDose <- gasDose[!is.na(gasDose$Time) & !is.na(gasDose$Dose), , drop = FALSE]
  if (nrow(gasDose) == 0) return(NULL)
  # An exported entry point: what the app never sends is refused here rather
  # than run (Devin's audit for Charles Minto, 2026-12-09: a ventilation of
  # -6 L/min or a cardiac output of -5 ran to tensions of 1e8 %, a height of
  # -170 cm was read as 170, a weight of 0 stopped with "missing value where
  # TRUE/FALSE needed", and physiology = c(temperature = 32) was ignored)
  gasCheckRun(gasDose, weight, age, height, cardiacOutput, deadSpace)
  # (not with physiology events, where physiology and temperature are unused;
  # CodeRabbit on PR 1251)
  noEvents <- !(is.data.frame(physiologyEvents) && nrow(physiologyEvents) > 0)
  if (noEvents && "temperature" %in% names(unlist(physiology))) {
    t <- checkPhysiology(physiology)[["temperature"]]
    if (is.null(temperature)) temperature <- t
    else if (abs(checkBodyTemperature(temperature) - t) > 1e-9)
      stop("Two body temperatures were given: ", format(temperature), " and ", format(t),
           " in physiology", call. = FALSE)
  }

  # The body scaled to the patient (getGasBody(): by body composition when
  # height, age and sex are given, GasMan's linear scaling otherwise)
  base <- getGasBody(weight, height = height, age = age, sex = sex,
                     adjustToFFM = adjustToFFM)
  # A caller's own values of the body's volumes, flows, oxygen consumption,
  # dead space and the gases' coefficients (the gas engine API,
  # R/gasEngineApi.R), which the physiology then moves as it moves the
  # patient's own
  # The dead space among them is the run's own dead space, the deadSpace
  # argument, so it reaches every circuit by one path (GasMan's well-mixed
  # circuit takes it there and refuses a body carrying one; Devin on PR 1227)
  parameters <- checkGasParameters(parameters)
  if ("deadSpace" %in% names(parameters)) {
    deadSpace <- parameters[["deadSpace"]]
    parameters <- parameters[names(parameters) != "deadSpace"]
  }
  base <- gasApplyParameters(base, parameters)
  body <- gasBodyPhysiology(base, checkPhysiology(physiology)[["cardiac"]])
  temperature <- checkBodyTemperature(temperature)
  if (temperature != 37) body$temperature <- temperature
  altitude <- checkAltitude(altitude)
  if (altitude != ALTITUDE_DEFAULT) body$altitude <- altitude
  # The shunt (R/endobronchial.R): 10% under anesthesia and 50% with an
  # endobronchial tube unless one is given; none in GasMan's mode, GasMan
  # having no shunt
  gasMans <- is.null(shunt) && (circuit == "semi-closed" || !isTRUE(volumeConversion))
  if (gasMans) shunt <- 0
  body <- gasBodyEndobronchial(body, endobronchial, shunt)
  # The haemoglobin of the arterial oxygen (R/arterialOxygen.R); the engine
  # itself does not read it
  haemoglobin <- checkHaemoglobin(haemoglobin)
  if (haemoglobin != ARTERIAL_OXYGEN_HAEMOGLOBIN) body$haemoglobin <- haemoglobin
  # Metabolism and the respiratory quotient (R/gasProperties.R): oxygen
  # consumption and carbon dioxide production
  # and, with the slider's metabolism, the cardiac output
  # (gasBodyMetabolism(); not in GasMan's mode, which takes no metabolism)
  metabolism <- checkMetabolism(metabolism)
  asStated <- circuit == "semi-closed" || !isTRUE(volumeConversion)
  body <- gasBodyMetabolism(body, metabolism, output = !asStated)
  respiratoryQuotient <- checkRespiratoryQuotient(respiratoryQuotient)
  if (respiratoryQuotient != GAS_RESPIRATORY_QUOTIENT) body$respiratoryQuotient <- respiratoryQuotient
  # With physiology events, normal physiology from 0 and each event's from
  # its time; the other physiology arguments are not used
  # (R/physiologyEvents.R)
  bodySteps <- if (is.data.frame(physiologyEvents) && nrow(physiologyEvents) > 0)
    gasBodySteps(weight, physiologyEvents, base,
                 anesthesiaShunt = if (gasMans) 0 else GAS_SHUNT_ANESTHESIA,
                 metabolicOutput = !asStated)
  # The I:E ratio, one for the whole run: the fresh gas's inspiratory share
  # adds to the delivered ventilation (gasInspiratoryFraction())
  body$ieRatio <- checkIERatio(ieRatio)
  if (!is.null(bodySteps))
    bodySteps$body <- lapply(bodySteps$body, function(b) { b$ieRatio <- body$ieRatio; b })
  # A state at the default dead space is at 30%, not at the run's own: the
  # engine reads a body's dead space and falls back to the run's
  # (gasDeadSpace()), so with a dead space given for the run and a later event
  # returning to 30% that event would keep the run's (Devin on PR 1224)
  # Without events the body carries the run's own, so that what reads the
  # run's body (the time until threshold, gasWashout(); the Visualizer's
  # physiology line) reads the dead space the engine ran on (CodeRabbit on PR
  # 1224).  GasMan's semi-closed circuit takes the argument as it always has.
  if (circuit != "semi-closed" && abs(deadSpace - GAS_DEAD_SPACE_FRACTION) > 1e-12) {
    if (is.null(bodySteps)) body$deadSpace <- deadSpace
    else bodySteps$body <- lapply(bodySteps$body, function(b) {
      if (is.null(b$deadSpace)) b$deadSpace <- GAS_DEAD_SPACE_FRACTION
      b
    })
  }
  # The circle's reservoir of exhaled gas (gasCircleRows()): the app's ideal
  # circuit has GAS_CIRCLE_VOLUME; GasMan's mode and its circuit have none
  circleVolume <- checkCircleVolume(
    if (is.null(circleVolume))
      (if (circuit == "ideal" && isTRUE(volumeConversion)) GAS_CIRCLE_VOLUME else 0)
    else circleVolume)
  if (circleVolume > 0 && circuit != "ideal")
    stop("The circle's reservoir is the ideal circuit's.", call. = FALSE)
  if (circleVolume > 0) {
    body$circleVolume <- circleVolume
    if (!is.null(bodySteps))
      bodySteps$body <- lapply(bodySteps$body, function(b) { b$circleVolume <- circleVolume; b })
  }
  # The oxygen stored in venous blood (R/arterialOxygen.R): with the app's
  # circuit; GasMan's mode and its circuit have none
  if (isTRUE(oxygenStore) && circuit == "ideal" && isTRUE(volumeConversion)) {
    body$oxygenStore <- TRUE
    if (!is.null(bodySteps))
      bodySteps$body <- lapply(bodySteps$body, function(b) { b$oxygenStore <- TRUE; b })
  }
  # The bicarbonate the pH is computed from (R/gasCarbonDioxide.R), and
  # through the pH the oxygen dissociation curve; it changes no gas.  With
  # physiology events each state carries its own (gasBodySteps()), as it does
  # the metabolism
  bicarbonate <- checkBicarbonate(bicarbonate)
  if (bicarbonate != GAS_BICARBONATE_DEFAULT) body$bicarbonate <- bicarbonate

  sim <- advanceClosedFormGas(
    gasDose,
    weight        = weight,
    body          = body,
    age           = age,
    maximum       = maximum,
    cardiacOutput = cardiacOutput,
    uptakeEffect  = uptakeEffect,
    circuit       = circuit,
    deadSpace     = deadSpace,
    oxygenUptake  = oxygenUptake,
    bodySteps     = bodySteps,
    volumeConversion = volumeConversion,
    start         = start,
    step          = step
  )
  if (!is.null(bodySteps)) sim$physiologyEvents <- physiologyEvents
  sim
}
