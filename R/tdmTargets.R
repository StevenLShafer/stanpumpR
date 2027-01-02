# -----------------------------------------------------------------------------
# Recorded dosing targets that a therapeutic range cannot carry
# -----------------------------------------------------------------------------
# Built 2027-01-01 at the request of Steven L. Shafer, who asked for teaching
# cases of four monitored drugs, vancomycin among them, and, told that
# TDMEngineR did not offer vancomycin because its target is an area under the
# curve and no therapeutic range is drawn for it, chose "Offer it in
# TDMEngineR", with an AUC over 24 hours of 400 to 600 mg.h/L as its default
# target.  That is [decision 1] of docs/tdm-dose-schedule.md ("A targets
# table") taken for vancomycin, and the "others in later" path of decision 2
# of docs/tdm-engine-r.md.
#
# WHAT THIS IS
# ============
# The shaded band on a drug's panel is a concentration (the Lower, Upper and
# Typical columns of the Drug Library), so it can carry a therapeutic range
# that is a concentration at a stated time: a trough, a level 12 hours after
# a dose.  Some drugs are dosed to something a band cannot carry, an area
# under the curve above all.  inst/extdata/tdmTargets.csv records such a
# target, one row per drug, with where it was read.  Two things read it:
#
#   tdmScheduleTargetDefault() (R/tdm-schedule.R): Suggest a schedule opens
#     with the recorded target, as it opens with the therapeutic range of a
#     drug that has one drawn.  stanpumpR's dialog, TDMEngineR's and the
#     schedule endpoint share that function, so all three start from it.
#   tdmEngineDrugChoices() (R/tdmEngineApp.R): TDMEngineR offers a drug with
#     a recorded target beside the drugs with a range drawn.
#
# A drug with a therapeutic range DRAWN keeps its range as its default
# target: a row here for such a drug is not read (tdmScheduleTargetDefault()).
#
# WHAT IT IS NOT
# ==============
# It draws nothing.  A target here is not a band: the panel of a drug
# offered through this table shades no therapeutic range on TDMEngineR's page
# (tdmEngineBand()), since whatever band the Drug Library holds for it is
# something else (vancomycin's is free drug at the MBC of the common
# pathogens, R/antibioticMbc.R).
#
# THE COLUMNS
# ===========
# drug          the stanpumpR drug name
# metric        what the target is read as, one of TDM_SCHEDULE_METRICS'
#               values ("auc24", "trough", "after", "average", "curve";
#               never "auc", a course's area, whose length is the patient's
#               course and not a property of the drug)
# value         the target; lower, upper its band.  For "auc24" an area, the
#               drug's concentration units times hours; otherwise a
#               concentration
# after_hours   for "after", the hours after each dose; otherwise blank
# concentration_units  the Drug Library code ("mcg", "ng") the three numbers
#               are stated in.  The Drug Library can switch a drug between
#               mcg/mL and ng/mL, and the numbers are converted to the units
#               the session shows (tdmScheduleTargetDefault()); read
#               unconverted, a target would be a thousandfold out, which is
#               what the `units` of a model's own band are declared for
#               (modelBandForRow(), R/therapeuticRanges.R)
# use           the patients and the use the target is for, in words a
#               dialog can show
# source, source_doi  where it was read
# verification  how: TDM_TARGET_READ's values are used, anything else
#               ("pending_verification") is recorded and NOT used, as
#               therapeuticRanges.csv and pkVariability.csv gate theirs.
#               "read_in_source" is a number read in the source itself where
#               the source was not read whole; the notes say what was read
# notes         what the number is and is not, and whose any choice in it is
#
# A target is read, never recalled: a row is written from the source, or from
# a digest card that read it there, and says which.  The CSV is edited by
# hand.  Tests: test-tdm-targets.R.
# -----------------------------------------------------------------------------

# The verifications a target is used with
TDM_TARGET_READ <- c("read_full_text", "read_in_source")
# What a recorded target may be read as: TDM_SCHEDULE_METRICS' values but a
# course's area (R/constants.R, which is read before this file)
TDM_TARGET_METRICS <- setdiff(unname(TDM_SCHEDULE_METRICS), "auc")

# The recorded dosing targets: the table, with its numbers as numbers.
# `verified` keeps only the rows read in their source (TDM_TARGET_READ),
# which are the ones used.
tdmTargets <- function(verified = TRUE)
{
  x <- utils::read.csv(system.file("extdata", "tdmTargets.csv", package = "stanpumpR"),
                       stringsAsFactors = FALSE, na.strings = c("NA", ""))
  for (column in c("value", "lower", "upper", "after_hours"))
    x[[column]] <- suppressWarnings(as.numeric(x[[column]]))
  if (verified) x <- x[x$verification %in% TDM_TARGET_READ, , drop = FALSE]
  x
}

# One drug's recorded dosing target: its row as a list, or NULL where none
# was read in a source or the row cannot be used (an unknown reading, a
# target that is not a number above 0, a band its target is outside, a level
# after each dose with no time)
tdmTarget <- function(drug)
{
  if (!is.character(drug) || length(drug) != 1 || is.na(drug)) return(NULL)
  x <- tdmTargets()
  i <- match(drug, x$drug)
  if (is.na(i)) return(NULL)
  row <- as.list(x[i, ])
  usable <- isTRUE(row$metric %in% TDM_TARGET_METRICS) &&
    isTRUE(is.finite(row$value) && row$value > 0) &&
    isTRUE(is.na(row$lower) || (row$lower > 0 && row$lower <= row$value)) &&
    isTRUE(is.na(row$upper) || row$upper >= row$value) &&
    isTRUE(row$metric != "after" || (is.finite(row$after_hours) && row$after_hours > 0))
  if (usable) row else NULL
}

# The drugs with a recorded dosing target that can be used
tdmTargetDrugs <- function()
{
  drugs <- unique(as.character(tdmTargets()$drug))
  drugs[vapply(drugs, function(d) !is.null(tdmTarget(d)), logical(1))]
}
