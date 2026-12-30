# -----------------------------------------------------------------------------
# Therapeutic reference ranges
# -----------------------------------------------------------------------------
# Drafted by Claude Code, 2026-10-19, at the request of Steven L. Shafer.
#
# The shaded band on a drug's panel (the Lower, Upper and Typical columns of
# drugDefaults_global.csv) is the drug's therapeutic reference range wherever
# one is established for the analyte the model plots.  The range itself, and
# where it came from, are recorded in inst/extdata/therapeuticRanges.csv: one
# row per drug, giving the analyte the range is for (a parent, or a parent
# plus metabolite), the matrix and sampling time, the limits, the laboratory
# alert level and level of recommendation for TDM, the source and
# how far it was read, the range it replaced, what the FDA or EMA product
# information says, and a band_status (THERAPEUTIC_RANGE_STATUSES) saying
# whether the band draws it and, if not, why.  Every drug in
# THERAPEUTIC_RANGE_CATEGORIES (every category) has a row; test-therapeutic-ranges.R holds the
# band columns to the registry.  The CSV is edited by hand.
# -----------------------------------------------------------------------------

#' The therapeutic reference range registry
#'
#' @returns a data frame read from \code{inst/extdata/therapeuticRanges.csv}
#' @keywords internal
therapeuticRanges <- function()
  utils::read.csv(
    system.file("extdata", "therapeuticRanges.csv", package = "stanpumpR"),
    stringsAsFactors = FALSE, na.strings = "NA")

#' One drug's therapeutic reference range
#'
#' @param drug a drug name
#' @returns the drug's registry row as a list, or NULL if it has none
#' @keywords internal
therapeuticRange <- function(drug)
{
  x <- therapeuticRanges()
  i <- match(drug, x$drug)
  if (is.na(i)) return(NULL)
  as.list(x[i, ])
}

#' One line describing a drug's therapeutic range, for its help page
#'
#' @param r a registry row from \code{therapeuticRange()}
#' @returns a character string
#' @keywords internal
therapeuticRangeSummary <- function(r)
{
  limits <- sprintf("%s to %s %s", helpFormatNumber(r$lower), helpFormatNumber(r$upper), r$units)
  what <- paste0(r$analyte, if (nzchar(r$sampling)) paste0(", ", r$sampling) else "",
                 if (!is.na(r$alert_level))
                   sprintf("; laboratory alert level %s %s", helpFormatNumber(r$alert_level), r$units)
                 else "")
  switch(r$band_status,
    drawn = sprintf("%s (%s); %s", limits, what, r$source),
    drawn_on_metabolite = sprintf("%s (%s), drawn on the %s row; %s",
                                  limits, what, r$band_drug, r$source),
    sum_not_drawn = sprintf("%s for %s, so not drawn on either row; %s", limits, what, r$source),
    pending_verification = sprintf("Not drawn: not yet verified in a primary source (%s)", r$source),
    not_applicable = sprintf("Not drawn: %s", r$notes),
    band_differs = sprintf("%s (%s; %s), not the band drawn: %s", limits, what, r$source, r$notes),
    library_band = sprintf("None established (%s); the band drawn is the library's own: %s",
                           r$source, r$notes),
    library_band_in_population = sprintf(
      "None established (%s); %s is the library's own band, drawn for part of this drug's population: %s",
      r$source, limits, r$notes),
    none_established = sprintf("None established (%s)", r$source)
  )
}

# -----------------------------------------------------------------------------
# A MODEL-SUPPLIED BAND, IN THE UNITS THE ROW IS SHOWING
# -----------------------------------------------------------------------------
# `band_status` `library_band_in_population` leaves the library row's band
# empty and has the MODEL return the window for the patients it applies to, as
# `X$band` (caffeine below term postmenstrual age).  getDrugPK() resolves that
# band through this function, which keeps two rules.
#
# 1. THE BAND IS CONVERTED TO THE UNITS THE ROW IS SHOWING.  A model states its
#    band on one basis and the Drug Library can switch the drug's concentration
#    units under it, which converts the ROW's own Lower/Upper/Typical
#    (drugLibraryRescaleThresholds()) and cannot touch a constant in a model
#    file.  Switching caffeine to ng/mL therefore left the band at 5-20 while
#    simCpCe() scaled the curve by 1,000 -- the very thousandfold error the
#    `band` field was written to avoid.  So a band must declare `units`, and a
#    model that omits them is a programming error and stops here rather than
#    drawing a band on an unknown basis.
#
# 2. A ROW THE USER HAS EDITED GOVERNS.  A band typed into the Drug Library is
#    what the clinician means to see, and for these drugs the shipped row is
#    empty by construction, so any value in it is an edit (or a link's).
#    Without this the edit was accepted and silently ignored.
#
# Both were found by Devin's review of PR #1470, which posted two minutes after
# that pull request was merged (AGENTS.md, rule 8 of "Several sessions run at
# once": leave the draft before the last CI run, not at merge time).
modelBandForRow <- function(band, drugDefaults)
{
  if (is.null(band)) return(NULL)
  if (is.null(band$units) || !nzchar(as.character(band$units)))
    stop("A model's `band` must declare the `units` its values are stated in.",
         call. = FALSE)
  if (rowCarriesBand(drugDefaults)) return(NULL)
  scale <- mcgPerMlScale(band$units) / mcgPerMlScale(drugDefaults$Concentration.Units)
  list(lower   = band$lower   * scale,
       typical = band$typical * scale,
       upper   = band$upper   * scale)
}

# Whether a library row states a band of its own: any of the three present,
# finite and above zero.  The shipped row of a `library_band_in_population`
# drug is 0/0/0, so this answers TRUE only for an edited row.
rowCarriesBand <- function(drugDefaults)
{
  values <- suppressWarnings(as.numeric(c(
    drugDefaults$Lower, drugDefaults$Typical, drugDefaults$Upper)))
  any(is.finite(values) & values > 0)
}
