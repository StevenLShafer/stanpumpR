# -----------------------------------------------------------------------------
# Generated blocks inside hand-written help pages
# -----------------------------------------------------------------------------
# Provenance
# ----------
# Claude Code, 2026-10-09, at the request of Steven L.
# Shafer, after an audit found the hand-written route table on the absorption
# page listing fewer drugs than the dose table offers by mouth, by injection
# into muscle or by nasal spray.  Verified by tests/testthat/test-help-content.R.
#
# A hand-written page (inst/app-help/<id>.md) may hold a line that is nothing but
#
#     <!-- generated: NAME -->
#
# and helpPageHTML() replaces it, before rendering, with the Markdown that
# HELP_GENERATED_BLOCKS[[NAME]] builds from the code.  A fact the code owns --
# which drugs offer which routes -- is then stated from the code and cannot
# drift from it, while the prose around it stays hand-written.  Viewed as raw
# Markdown (on GitHub, say) the marker is an invisible comment.
#
# Adding a block: write a function of `drugDefaults` that returns Markdown, add
# it to HELP_GENERATED_BLOCKS, and put the marker in the page.  An unknown name
# is an error, so the "every page renders" test catches a misspelt marker.
# -----------------------------------------------------------------------------

HELP_GENERATED_MARKER <-
  "^[[:space:]]*<!--[[:space:]]*generated:[[:space:]]*([A-Za-z0-9_-]+)[[:space:]]*-->[[:space:]]*$"

#' Replace each generated-block marker in a page's Markdown with its block
#'
#' @param text the page's Markdown, one string
#' @param drugDefaults the drug library, passed to each block's builder
#' @returns `text` with every marker line replaced
#' @noRd
helpExpandGenerated <- function(text, drugDefaults = getDrugDefaultsGlobal()) {
  if (is.null(text) || !nzchar(text)) return(text)
  lines <- strsplit(text, "\n", fixed = TRUE)[[1]]
  hit <- grepl(HELP_GENERATED_MARKER, lines)
  if (!any(hit)) return(text)
  for (i in which(hit)) {
    name <- sub(HELP_GENERATED_MARKER, "\\1", lines[i])
    build <- HELP_GENERATED_BLOCKS[[name]]
    if (is.null(build)) stop("Unknown generated help block: ", name)
    lines[i] <- build(drugDefaults)
  }
  paste(lines, collapse = "\n")
}

#' The extravascular routes each drug offers, from its units
#'
#' One entry per drug with a PO, SL, IM, IN or RA unit in `drugDefaults_global.csv`,
#' the same Units the dose table's selector offers.  Each route lists that
#' route's units without their repeating forms (`mg PO bid` is `mg PO` given
#' on a schedule), with a note when a unit is a rate (`mg/day PO`, a constant
#' daily input with no depot) or when the drug's model declares saturable oral
#' absorption (an `oralSaturation` or `sublingualSaturation` block).
#'
#' @param drugDefaults the drug library
#' @returns a list with one element per such drug, in library order: a list of
#'   `drug`, `iv` (TRUE when the drug is also given intravenously) and, named
#'   PO, SL, IM, IN, SC and RA, a list of `units` (empty when the route is not offered) and
#'   `notes`
#' @noRd
helpRouteInventory <- function(drugDefaults = getDrugDefaultsGlobal()) {
  adult <- helpReferencePatients()[1, ]
  extravascular <- c(ROUTE_PO, ROUTE_SL, ROUTE_IM, ROUTE_IN, ROUTE_RA, ROUTE_SC, ROUTE_TD)
  rows <- lapply(seq_len(nrow(drugDefaults)), function(i) {
    row <- drugDefaults[i, ]
    if (isGasDrug(row$Drug)) return(NULL)
    units <- unique(scheduleBaseUnit(helpDrugUnits(row)))
    route <- doseRoute(units)
    if (!any(route %in% extravascular)) return(NULL)
    model <- helpDrugModelOutput(row$Drug, adult)
    satNote <- function(sat) if (!is.null(sat)) switch(oralSaturationForm(sat),
      saturable = "saturable absorption",
      rising    = "bioavailability rises with dose",
      power     = "exposure more than dose-proportional",
      reduction = "bioavailability falls with dose",
      exponential = "bioavailability falls with dose",
      step      = "bioavailability steps with dose")
    notes <- list(PO = satNote(model$oralSaturation), SL = satNote(model$sublingualSaturation))
    byRoute <- lapply(stats::setNames(extravascular, extravascular), function(r) {
      u <- units[route == r]
      list(units = u,
           notes = c(if (any(isRateUnit(u)))
                       if (r == ROUTE_RA) "continuous infusion into the depot"
                       else if (r == ROUTE_SC) "insulin pump: continuous infusion into the depot"
                       else if (r == ROUTE_TD) "patch: delivery into the skin while it is worn"
                       else "constant daily rate, no depot",
                     if (length(u) > 0) notes[[r]]))
    })
    c(list(drug = row$Drug, iv = any(route == ROUTE_IV)), byRoute)
  })
  rows[!vapply(rows, is.null, logical(1))]
}

#' The route table on the absorption page, as Markdown
#' @noRd
helpRouteTableMarkdown <- function(drugDefaults = getDrugDefaultsGlobal()) {
  cell <- function(x) {
    if (length(x$units) == 0) return("\u2014")
    paste0(paste0("`", x$units, "`", collapse = ", "),
           if (length(x$notes) > 0) paste0(" (", paste(x$notes, collapse = "; "), ")") else "")
  }
  body <- vapply(helpRouteInventory(drugDefaults), function(d) {
    sprintf("| [%s](help:drugs/%s) | %s | %s | %s | %s | %s | %s | %s | %s |", helpDrugTitle(d$drug), d$drug,
            cell(d[[ROUTE_PO]]), cell(d[[ROUTE_SL]]), cell(d[[ROUTE_IM]]), cell(d[[ROUTE_IN]]),
            cell(d[[ROUTE_RA]]), cell(d[[ROUTE_SC]]), cell(d[[ROUTE_TD]]), if (d$iv) "yes" else "no")
  }, character(1))
  paste(c(paste("| Drug | Oral (PO) | Sublingual (SL) | Intramuscular (IM) | Intranasal (IN) |",
                "Regional anesthesia (RA) | Subcutaneous (SC) | Transdermal (TD) | Also intravenous |"),
          "|---|---|---|---|---|---|---|---|---|",
          body), collapse = "\n")
}

#' The Schnider and Minto models at the reference patients, as Markdown
#'
#' One table per alternative model (R/alternativeModels.R): the volumes,
#' clearances, ke0 and time to peak effect getDrugPK() computes from the model
#' at each of the help's reference patients, beside the library's own values
#' for the same patient, so the page states what the code computes.  A
#' patient for whom the model is not defined (a negative clearance) is
#' listed with the reason instead of numbers.
#' @noRd
helpAlternativeModelTableMarkdown <- function(drugDefaults = getDrugDefaultsGlobal()) {
  patients <- helpReferencePatients()
  num <- function(x, digits = 3) if (is.null(x) || is.na(x)) "\u2014" else helpFormatNumber(x, digits)
  # This block is the Minto / Schnider help page's table, so it covers that
  # group's drugs only; the Hamberg companion has its own hand-written page.
  tables <- vapply(companionGroupDrugs("mintoSchnider"), function(drug) {
    spec <- ALTERNATIVE_MODELS[[drug]]
    row <- drugDefaults[drugDefaults$Drug == drug, ][1, ]
    lines <- vapply(seq_len(nrow(patients)), function(i) {
      p <- patients[i, ]
      patient <- sprintf("%s (%s y, %s kg, %s cm, %s)", p$label,
                         helpFormatNumber(p$age), p$weight, p$height, p$sex)
      problem <- alternativeModelProblem(drug, p$weight, p$height, p$age, p$sex)
      own <- helpDrugPK(drug, p, drugDefaults)
      ownSet <- if (is.null(own)) NULL else own$PK[[PK_EVENT_DEFAULT]]
      ownText <- if (is.null(ownSet)) "\u2014" else
        sprintf("CL1 %s L/min, V1 %s L, ke0 %s/min", num(ownSet$cl1), num(ownSet$v1), num(ownSet$ke0))
      if (!is.null(problem)) {
        return(sprintf("| %s | not defined: %s | | | | | | | | %s |", patient,
                       sub(" Only the library's model is shown\\.$", "", sub("^.*patient: ", "", problem)),
                       ownText))
      }
      entry <- alternativeModelEntry(drug, p$weight, p$height, p$age, p$sex, row)
      k <- entry$PK[[PK_EVENT_DEFAULT]]
      sprintf("| %s | %s | %s | %s | %s | %s | %s | %s | %s | %s |", patient,
              num(k$v1), num(k$v2), num(k$v3), num(k$cl1), num(k$cl2), num(k$cl3),
              num(k$ke0), num(entry$tPeak), ownText)
    }, character(1))
    paste(c(
      sprintf("**%s: the %s model**", helpDrugTitle(drug), spec$label),
      "",
      "| Patient | V1 (L) | V2 (L) | V3 (L) | CL1 (L/min) | CL2 (L/min) | CL3 (L/min) | ke0 (1/min) | tPeak (min) | Library model, same patient |",
      "|---|---|---|---|---|---|---|---|---|---|",
      lines,
      ""
    ), collapse = "\n")
  }, character(1))
  paste(tables, collapse = "\n")
}

#' The reference parturient at which the pregnancy factors are measured
#' @noRd
helpPregnancyPatient <- function() {
  list(age = 30, weight = 70, height = 165, sex = SEX_FEMALE)
}

#' What the literature says of each drug in pregnancy, as Markdown
#'
#' One table per group of the pregnancy registry (pregnancyFindings(),
#' R/pregnancy.R).  The adjusted drugs carry what each model applies and the
#' ratio of its elimination clearance and central volume with the Pregnant
#' field on to off, measured from the model itself at helpPregnancyPatient()
#' with a blank creatinine; the others carry the finding, except the drugs
#' with no data, which are listed.  Each drug's own page has its full row
#' (helpDrugPregnancyHTML()).  The page states what the code computes, and
#' test-pregnancy.R checks the groups against the models.
#' @noRd
helpPregnancyTableMarkdown <- function(drugDefaults = getDrugDefaultsGlobal()) {
  findings <- pregnancyFindings()
  findings <- findings[findings$drug %in% drugDefaults$Drug, ]
  p <- helpPregnancyPatient()
  ratios <- function(drug) {
    row <- drugDefaults[drugDefaults$Drug == drug, ][1, ]
    set <- function(pregnant) getDrugPK(drug, p$weight, p$height, p$age, p$sex, row,
                                        pregnant = pregnant)$PK[[PK_EVENT_DEFAULT]]
    on <- set(TRUE)
    off <- set(FALSE)
    sprintf("%s | %s", helpFormatNumber(on$cl1 / off$cl1), helpFormatNumber(on$v1 / off$v1))
  }
  link <- function(drug) sprintf("[%s](help:drugs/%s)", helpDrugTitle(drug), drug)
  source <- function(r) {
    label <- helpPregnancySourceShort(r$source)
    if (nzchar(r$source_url) && nzchar(label)) sprintf("[%s](%s)", label, r$source_url) else label
  }
  evidence <- function(r) {
    paste(c(if (nzchar(r$design)) r$design, if (!is.na(r$n)) sprintf("n = %s", r$n),
            if (nzchar(r$confidence)) sprintf("%s confidence", r$confidence)), collapse = "; ")
  }
  cell <- function(x) gsub("|", "\\|", helpPregnancyEscape(x), fixed = TRUE)
  section <- function(group, heading, intro, columns, cells) {
    rows <- findings[findings$group == group, ]
    if (nrow(rows) == 0) return(character(0))
    c(sprintf("**%s**", heading), "", intro, "",
      sprintf("| %s |", paste(columns, collapse = " | ")),
      sprintf("|%s", strrep("---|", length(columns))),
      vapply(seq_len(nrow(rows)), function(i) cells(rows[i, ]), character(1)),
      "")
  }
  patient <- sprintf("%s years, %s kg, %s cm", p$age, p$weight, p$height)
  unknown <- findings$drug[findings$group == "unknown"]
  c(
    section("applied", "Adjusted when Pregnant is ticked",
            sprintf(paste("The CL1 and V1 ratios are measured from the model itself: its elimination clearance",
                          "and its central volume with the field on, divided by the same with it off, for a",
                          "woman of %s with the serum creatinine left blank. Each drug's page gives the",
                          "finding in full."), patient),
            c("Drug", "What the model applies", "CL1 ratio", "V1 ratio", "Evidence", "Source"),
            function(r) sprintf("| %s | %s | %s | %s | %s |", link(r$drug), cell(r$applied),
                                ratios(r$drug), cell(evidence(r)), source(r))),
    section("unquantified", "Changed in pregnancy, but not by an amount the library can apply: not adjusted",
            "The direction of the change is known, or it was measured too weakly to apply (a handful of women, no comparison group, or a PBPK prediction alone). Each finding says which.",
            c("Drug", "What is known"),
            function(r) sprintf("| %s | %s |", link(r$drug), cell(r$finding))),
    section("unchanged", "Studied in pregnancy, with no meaningful change: not adjusted",
            "The studies found no pharmacokinetic change worth applying.",
            c("Drug", "What is known"),
            function(r) sprintf("| %s | %s |", link(r$drug), cell(r$finding))),
    section("source_pregnant", "Fitted in pregnant women: not adjusted",
            "The model's own source population was pregnant, so the model already describes a pregnant woman.",
            c("Drug", "What is known"),
            function(r) sprintf("| %s | %s |", link(r$drug), cell(r$finding))),
    section("not_applicable", "Nothing to apply",
            "Pediatric models, drugs contraindicated in pregnancy with no data, and the inhaled anesthetics, whose change in pregnancy is a lower MAC (a pharmacodynamic change, recorded and not applied).",
            c("Drug", "What is known"),
            function(r) sprintf("| %s | %s |", link(r$drug), cell(r$finding))),
    if (length(unknown) > 0) c(
      "**No human pharmacokinetic data in pregnancy: not adjusted**", "",
      paste0("No study of the drug's pharmacokinetics in pregnant women was found for ",
             paste(vapply(unknown, link, character(1)), collapse = ", "),
             ". Each drug's page says what was searched for and what is known of its route of elimination."),
      "")
  ) |> paste(collapse = "\n")
}

#' The pharmacokinetics of every illicit-drug research model, at one patient
#'
#' These models differ from one another more than the rest of the library does
#' — one compartment or two, linear elimination or saturable, a parent or a
#' metabolite plotted, apparent parameters or absolute — and the thing a reader
#' most often wants is to compare them. Each drug's own page carries its
#' parameters at six reference patients; this is the one-screen summary, built
#' from the models so that it cannot drift from them.
#'
#' Everything is evaluated at the reference adult with the fat-free-mass switch
#' as the app ships it, which is why a value here may differ slightly from the
#' published number its page quotes.
#'
#' @param drugDefaults the drug library
#' @returns one Markdown table, as a single string
#' @noRd
helpIllicitPKTableMarkdown <- function(drugDefaults = getDrugDefaultsGlobal()) {
  drugs <- illicitDrugNames(drugDefaults)
  p <- helpReferencePatients()[1, ]
  columns <- c("Drug", "Plotted", "Structure", "V1 (L)", "Elimination",
               "Absorption", "Half-life")
  cells <- function(drug) {
    row <- drugDefaults[drugDefaults$Drug == drug, ][1, ]
    X <- getDrugPK(drug, p$weight, p$height, p$age, p$sex, row)
    set <- X$PK[[PK_EVENT_DEFAULT]]
    mm <- X$michaelisMenten
    units <- helpDrugUnits(row)
    # Two compartments can come from v2 or, on the saturable engine, from the
    # pair of distribution rate constants.
    peripheral <- isTRUE(set$v2 > 1) ||
      (!is.null(mm) && !is.null(mm$k23) && !is.null(mm$k32))
    structure <- paste0(if (peripheral) "Two compartments" else "One compartment",
                        if (!is.null(mm)) ", saturable" else "")
    elimination <- if (!is.null(mm)) {
      sprintf("Vmax %s mg/min, Km %s %s", helpFormatNumber(mm$vmax),
              helpFormatNumber(mm$km), helpConcentrationUnits(row$Concentration.Units))
    } else {
      sprintf("CL %s L/min", helpFormatNumber(set$cl1))
    }
    # The route actually offered, and the rate constant that drives it.
    route <- unique(doseRoute(units))
    # One absorption constant per extravascular route the drug offers.  Keep
    # this in step with DOSE_ROUTES: a route missing here reads as no
    # absorption at all rather than as an error.
    kaOf <- function(r) set[[routeKaField(r)]]
    kas <- unlist(lapply(route, kaOf))
    kas <- kas[!is.na(kas) & kas > 0]
    routes <- paste(route, collapse = ", ")
    absorption <- if (length(kas) == 0) {
      "\u2014"
    } else if (length(unique(round(kas, 9))) > 1) {
      # Each route absorbs at its own rate; one number here would be a lie.
      sprintf("%s, each at its own rate", routes)
    } else {
      sprintf("%s, ka %s /h (t&frac12; %s min)", routes,
              helpFormatNumber(kas[1] * 60), helpFormatNumber(log(2) / kas[1]))
    }
    # For a saturable drug the terminal half-life is not a constant; say so
    # rather than printing the limit as though it were one.
    halfLife <- if (!is.null(mm)) "Not fixed: rises with the dose" else {
      k <- set$cl1 / set$v1
      sprintf("%s min", helpFormatNumber(log(2) / k))
    }
    sprintf("| [%s](help:drugs/%s) | %s | %s | %s | %s | %s | %s |",
            drug, drug, helpIllicitAnalyte(drug),
            structure, helpFormatNumber(set$v1), elimination, absorption, halfLife)
  }
  paste(c(
    sprintf("| %s |", paste(columns, collapse = " | ")),
    sprintf("|%s", strrep("---|", length(columns))),
    vapply(drugs, cells, character(1))
  ), collapse = "\n")
}

#' What each illicit-drug model plots, where the drug and the analyte differ
#' @noRd
helpIllicitAnalyte <- function(drug) {
  registry <- illicitRouteRegistry()
  rows <- registry[registry$drug == drug & registry$offered == "yes", ]
  if (nrow(rows) == 0) return("\u2014")
  paste(unique(rows$analyte), collapse = ", ")
}

#' The James lean body mass against the Al-Sallami fat-free mass, as a figure
#'
#' An inline SVG line chart for the Open TCI page (inst/app-help/opentci.md) and
#' the obesity scenario: both measures of body size for one woman across
#' weight, drawn from lbmJames() and ffmAlSallami() themselves, with the James
#' peak and zero found from the function rather than quoted, the value the
#' models read past the peak (lbmJamesCapped(), dashed), and the pumps' BMI
#' limit for women shaded.  The block is one HTML block with no blank line, so
#' commonmark passes it through whole.
#'
#' @param drugDefaults unused; every block takes it
#' @returns the figure, as one HTML string
#' @noRd
helpJamesLBMFigure <- function(drugDefaults = NULL) {
  height <- 160; age <- 40; sex <- SEX_FEMALE
  bmiLimit <- 35    # the pumps' limit for the Schnider and Minto models in women
  weights <- seq(40, 200, by = 1)
  james <- vapply(weights, lbmJames, numeric(1), height = height, sex = sex)
  capped <- vapply(weights, lbmJamesCapped, numeric(1), height = height, sex = sex)
  ffm <- vapply(weights, ffmAlSallami, numeric(1), height = height, age = age, sex = sex)
  lbm <- function(w) lbmJames(w, height, sex)
  peak <- stats::optimize(lbm, c(40, 200), maximum = TRUE, tol = 1e-8)$maximum
  zero <- stats::uniroot(lbm, c(peak, 400), tol = 1e-8)$root
  bmi <- function(w) w / (height / 100)^2
  limitWeight <- bmiLimit * (height / 100)^2

  # Plot area, in SVG units
  W <- 640; H <- 360; left <- 56; right <- 30; top <- 16; bottom <- 64
  xr <- c(40, 200); yr <- c(-20, 70)
  sx <- function(x) left + (x - xr[1]) / diff(xr) * (W - left - right)
  sy <- function(y) H - bottom - (y - yr[1]) / diff(yr) * (H - top - bottom)
  f <- function(v) sprintf("%.1f", v)
  path <- function(x, y) paste0("M", paste(f(sx(x)), f(sy(y)), sep = ",", collapse = " L"))

  xTicks <- seq(40, 200, by = 20)
  yTicks <- seq(-20, 70, by = 10)
  grid <- c(
    sprintf('<line x1="%s" y1="%s" x2="%s" y2="%s" stroke="#e3e8ec"/>',
            f(sx(xr[1])), f(sy(yTicks)), f(sx(xr[2])), f(sy(yTicks))),
    sprintf('<line x1="%s" y1="%s" x2="%s" y2="%s" stroke="#4a5764"/>',
            f(sx(xr[1])), f(sy(0)), f(sx(xr[2])), f(sy(0))),
    sprintf('<text x="%s" y="%s" text-anchor="end" dominant-baseline="middle">%d</text>',
            f(sx(xr[1]) - 6), f(sy(yTicks)), as.integer(yTicks)),
    sprintf('<text x="%s" y="%s" text-anchor="middle">%d</text>',
            f(sx(xTicks)), f(sy(yr[1]) + 16), as.integer(xTicks)),
    sprintf('<text x="%s" y="%s" text-anchor="middle" fill="#7b8a8b">BMI %d</text>',
            f(sx(xTicks)), f(sy(yr[1]) + 30), as.integer(round(bmi(xTicks))))
  )
  band <- sprintf(paste0(
    '<rect x="%s" y="%s" width="%s" height="%s" fill="#f4f6f8"/>',
    '<text x="%s" y="%s" fill="#7b8a8b">Above BMI %d: past the pumps\' limit for women</text>'),
    f(sx(limitWeight)), f(top), f(sx(xr[2]) - sx(limitWeight)), f(sy(yr[1]) - top),
    f(sx(limitWeight) + 6), f(sy(yr[1]) - 8), bmiLimit)
  marks <- c(
    sprintf('<circle cx="%s" cy="%s" r="4" fill="#c0392b"/>', f(sx(peak)), f(sy(lbm(peak)))),
    sprintf('<text x="%s" y="%s" text-anchor="middle" fill="#c0392b">Peak, %s kg at BMI %s</text>',
            f(sx(peak) + 8), f(sy(lbm(peak)) + 36), helpFormatNumber(lbm(peak)),
            helpFormatNumber(bmi(peak))),
    sprintf('<circle cx="%s" cy="%s" r="4" fill="#c0392b"/>', f(sx(zero)), f(sy(0))),
    sprintf('<text x="%s" y="%s" text-anchor="end" fill="#c0392b">Zero at BMI %s</text>',
            f(sx(zero) - 8), f(sy(0) + 16), helpFormatNumber(bmi(zero)))
  )
  # Past the peak the models read the dashed line, not the parabola
  beyond <- weights >= peak
  lines <- c(
    sprintf('<path d="%s" fill="none" stroke="#2c3e50" stroke-width="2.5"/>', path(weights, ffm)),
    sprintf('<path d="%s" fill="none" stroke="#c0392b" stroke-width="2.5"/>', path(weights, james)),
    sprintf('<path d="%s" fill="none" stroke="#c0392b" stroke-width="2.5" stroke-dasharray="7,5"/>',
            path(weights[beyond], capped[beyond])),
    # The legend sits above the lines, left of the shaded band
    sprintf(paste0('<line x1="%s" y1="%s" x2="%s" y2="%s" stroke="%s" stroke-width="2.5"%s/>',
                   '<text x="%s" y="%s" dominant-baseline="middle" fill="%s">%s</text>'),
            f(sx(xr[1]) + 10), c(30, 48, 66), f(sx(xr[1]) + 34), c(30, 48, 66),
            c("#c0392b", "#c0392b", "#2c3e50"), c("", ' stroke-dasharray="7,5"', ""),
            f(sx(xr[1]) + 40), c(30, 48, 66), c("#c0392b", "#c0392b", "#2c3e50"),
            c("James lean body mass", "Held at its peak, as the models read it", "Al-Sallami fat-free mass"))
  )
  axes <- c(
    sprintf('<text x="%s" y="%s" text-anchor="middle">Weight (kg)</text>',
            f((sx(xr[1]) + sx(xr[2])) / 2), f(H - 8)),
    sprintf('<text transform="translate(14,%s) rotate(-90)" text-anchor="middle">Body size measure (kg)</text>',
            f((sy(yr[1]) + sy(yr[2])) / 2))
  )
  label <- sprintf(paste(
    "James lean body mass and Al-Sallami fat-free mass of a %d-year-old woman, %d cm tall,",
    "from 40 to 200 kg. The James value peaks at %s kg at a BMI of %s and is zero at a BMI of %s;",
    "the models hold it at the peak past it; the fat-free mass rises at every weight."),
    age, height, helpFormatNumber(lbm(peak)), helpFormatNumber(bmi(peak)), helpFormatNumber(bmi(zero)))
  svg <- c(
    sprintf('<svg viewBox="0 0 %d %d" role="img" aria-label="%s" font-size="12" font-family="inherit" style="width:100%%;max-width:640px;height:auto">',
            W, H, label),
    band, grid, lines, marks, axes, "</svg>")
  paste(c(
    '<figure class="help-figure">',
    svg,
    sprintf(paste(
      "<figcaption>Lean body mass of a %d-year-old woman, %d cm tall, by the James equation",
      "(used by the Schnider and Minto models), the value those models read past its peak",
      "(dashed: held at the peak), and the Al-Sallami fat-free mass (used by Eleveld's).",
      "Drawn by stanpumpR from the same functions its models call.</figcaption>"),
      age, height),
    "</figure>"
  ), collapse = "\n")
}

#' The vasoactive registry as a Markdown table
#'
#' Like every builder in \code{HELP_GENERATED_BLOCKS}, it is called with the
#' drug library as its first argument (\code{helpExpandGenerated()}), which it
#' does not need; the registry comes second.  Taken first, the registry was
#' the drug library, and the page's tables came out empty.
#'
#' One row per drug and candidate source in
#' \code{inst/extdata/vasoactiveRegistry.csv}: what it is, whether it is in
#' the library, and what stands in the way if it is not.  Built from the
#' registry so the help cannot drift from it.
#' @noRd
helpVasoactiveRegistryMarkdown <- function(drugDefaults = NULL, registry = vasoactiveRegistry()) {
  status <- c(implemented = "In the library",
              needs_full_text = "Needs the paper",
              complete_not_implemented = "Read; not offered",
              no_suitable_model = "No usable model")
  read <- c(full_text = "full text", abstract = "abstract", none = "citation only")
  registry <- registry[order(tolower(registry$drug),
                             match(registry$readiness, names(status))), ]
  drugCell <- ifelse(
    is.na(registry$stanpumpr_drug), registry$drug,
    sprintf("[%s](help:drugs/%s)", registry$drug, registry$stanpumpr_drug))
  # "Abboud 2009": the first author's surname and the year of publication
  short <- paste(sub("^(.+?) [A-Z][A-Za-z]{0,2}[,. ].*$", "\\1", registry$source),
                 sub(";$", "", regmatches(registry$source,
                                          regexpr("(19|20)[0-9]{2};", registry$source))))
  rows <- sprintf("| %s | %s | %s (%s) | [%s](%s) | %s |",
                  drugCell, status[registry$readiness], registry$population,
                  read[registry$evidence_read],
                  short, registry$source_url,
                  registry$blocking_issue)
  paste(c("| Drug | Status | Population (what was read) | Source | Notes |",
          "|---|---|---|---|---|", rows), collapse = "\n")
}

#' The papers that would unblock a vasoactive model, as a Markdown list
#' @noRd
helpVasoactiveToObtainMarkdown <- function(drugDefaults = NULL, registry = vasoactiveRegistry()) {
  want <- registry[!is.na(registry$to_obtain) & nzchar(registry$to_obtain), ]
  want <- want[order(want$readiness != "needs_full_text", tolower(want$drug)), ]
  paste(sprintf("- **%s**%s: %s", want$drug,
                ifelse(want$readiness == "implemented",
                       " (in the library, to confirm)", ""),
                want$to_obtain), collapse = "\n")
}

#' The Parkinson's disease product summary as Markdown tables, one per class
#'
#' Built from \code{parkinsonsProducts()} so the help cannot drift from it.
#' @noRd
helpParkinsonsProductsMarkdown <- function(drugDefaults = NULL, products = parkinsonsProducts()) {
  cell <- function(x) ifelse(is.na(x), "", gsub("\\|", "/", x))
  name <- ifelse(is.na(products$stanpumpr_drug), products$product,
                 sprintf("%s ([model](help:drugs/%s))", products$product,
                         products$stanpumpr_drug))
  name <- ifelse(is.na(products$label_url), name,
                 sprintf("%s, [US label](%s)", name, products$label_url))
  classes <- unique(products$drug_class)
  paste(vapply(classes, function(cls) {
    p <- products$drug_class == cls
    rows <- sprintf("| %s | %s | %s | %s | %s | %s | %s |",
                    name[p], cell(products$tmax[p]), cell(products$half_life[p]),
                    cell(products$peak_effect[p]), cell(products$therapeutic_range[p]),
                    cell(products$covariates[p]), cell(products$genotype[p]))
    paste(c(sprintf("#### %s", tools::toTitleCase(cls)), "",
            "| Product | Time to peak concentration | Half-life | Onset and peak effect | Therapeutic range | Covariates | Genotype |",
            "|---|---|---|---|---|---|---|", rows), collapse = "\n")
  }, character(1)), collapse = "\n\n")
}

#' The Parkinson's disease model registry as a Markdown table
#' @noRd
helpParkinsonsRegistryMarkdown <- function(drugDefaults = NULL, registry = parkinsonsRegistry()) {
  status <- c(implemented = "In the library",
              complete_not_implemented = "Read; not offered",
              needs_full_text = "Needs the paper",
              needs_engine = "Needs an engine feature",
              no_suitable_model = "No usable model")
  read <- c(full_text = "full text", abstract = "abstract",
            label_only = "label", none = "citation only")
  registry <- registry[order(tolower(registry$drug),
                             match(registry$readiness, names(status))), ]
  drugCell <- ifelse(
    is.na(registry$stanpumpr_drug), registry$drug,
    sprintf("[%s](help:drugs/%s)", registry$drug, registry$stanpumpr_drug))
  rows <- sprintf("| %s | %s | %s (%s) | [source](%s) | %s |",
                  drugCell, status[registry$readiness], registry$population,
                  read[registry$evidence_read], registry$source_url,
                  gsub("\\|", "/", registry$blocking_issue))
  paste(c("| Drug | Status | Population (what was read) | Source | Notes |",
          "|---|---|---|---|---|", rows), collapse = "\n")
}

#' The papers that would unblock a Parkinson's disease model, as a list
#' @noRd
helpParkinsonsToObtainMarkdown <- function(drugDefaults = NULL, registry = parkinsonsRegistry()) {
  want <- registry[!is.na(registry$to_obtain) & nzchar(registry$to_obtain), ]
  want <- want[order(want$readiness != "needs_full_text", tolower(want$drug)), ]
  paste(sprintf("- **%s**%s: %s", want$drug,
                ifelse(want$readiness == "implemented",
                       " (in the library, to confirm)", ""),
                want$to_obtain), collapse = "\n")
}

#' The chemotherapy model registry as a Markdown table
#'
#' Built from \code{chemotherapyRegistry()} so the help cannot drift from it.
#' @noRd
helpChemotherapyRegistryMarkdown <- function(drugDefaults = NULL, registry = chemotherapyRegistry()) {
  status <- c(implemented = "In the library",
              complete_not_implemented = "Read; not offered",
              needs_full_text = "Needs the paper",
              needs_engine = "Needs an engine feature",
              no_source_identified = "No source found")
  engine <- c(linear = "linear", linear_metabolite = "linear, with a metabolite",
              michaelis_menten = "saturable elimination",
              new_engine = "a mechanism the engine lacks", unknown = "not known")
  wave <- c(first = 1, second = 2, expansion = 3)
  registry <- registry[order(wave[registry$wave], tolower(registry$drug),
                             registry$product, registry$model_id), ]
  drugCell <- ifelse(
    is.na(registry$stanpumpr_drug), registry$drug,
    sprintf("[%s](help:drugs/%s)", registry$drug, registry$stanpumpr_drug))
  source <- ifelse(is.na(registry$source_url), "",
                   sprintf("[source](%s)", registry$source_url))
  cell <- function(x) gsub("\\|", "/", x)
  rows <- sprintf("| %s | %s | %s | %s | %s | %s | %s |",
                  drugCell, cell(registry$product), cell(registry$population),
                  cell(registry$structure), engine[registry$engine],
                  status[registry$readiness], source)
  paste(c("| Drug | Product | Population | Structure (from the abstract) | Engine | Status | Source |",
          "|---|---|---|---|---|---|---|", rows), collapse = "\n")
}

#' The papers that would unblock a chemotherapy model, as a list, first wave first
#' @noRd
helpChemotherapyToObtainMarkdown <- function(drugDefaults = NULL, registry = chemotherapyRegistry()) {
  want <- registry[!is.na(registry$to_obtain) & nzchar(registry$to_obtain), ]
  wave <- c(first = 1, second = 2, expansion = 3)
  want <- want[order(wave[want$wave], tolower(want$drug)), ]
  want <- want[!duplicated(want$to_obtain), ]
  paste(sprintf("- **%s**: %s", want$drug, want$to_obtain), collapse = "\n")
}

#' The antibiotics' MBC bands, one row per antibiotic, as a Markdown table
#'
#' From \code{antibioticMbcBand()} (R/antibioticMbc.R) and the band the
#' library ships, which the tests hold equal.
#' @noRd
helpAntibioticMbcBandMarkdown <- function(drugDefaults = getDrugDefaultsGlobal()) {
  # A drug whose band is a trough range (antibioticTroughBands()), or which
  # has no band (antibioticNoBands()), has no MBC row; its own page and the
  # antibiotics page say why.
  drugs <- antibioticMbcBandDrugs()
  rows <- vapply(drugs, function(d) {
    b <- antibioticMbcBand(d)
    m <- antibioticMic(d)
    dd <- drugDefaults[drugDefaults$Drug == d, ]
    sprintf("| [%s](help:drugs/%s) | %s | %s / %s / %s | %s to %s (typical %s) %s |",
            d, d, b$principal,
            helpFormatNumber(b$free[["lower"]]), helpFormatNumber(b$free[["typical"]]),
            helpFormatNumber(b$free[["upper"]]),
            helpFormatNumber(dd$Lower), helpFormatNumber(dd$Upper), helpFormatNumber(dd$Typical),
            m$Plotted)
  }, character(1))
  paste(c("| Antibiotic | Principal pathogen | Free MBC, mg/L: lower / typical / upper | Band on the curve, mcg/mL |",
          "|---|---|---|---|", rows), collapse = "\n")
}

# The Patient Profile fields whose readers the help's "field-readers-table"
# lists, in the order the Cautions page discusses them, with the label the
# table shows (Pregnant and the baseline osmolality are not in
# PATIENT_FIELD_LABELS, which names the fields that carry a reader tooltip).
HELP_FIELD_READER_ROWS <- c(
  pregnant       = "Pregnant",
  creatinine     = "Serum creatinine",
  gestationalAge = "Gestational age at birth",
  albumin        = "Serum albumin",
  ast            = "Serum AST",
  pulmonaryHypertension = "Pulmonary hypertension",
  heartFailure   = "Heart failure",
  infection      = "Infection",
  race           = "Race",
  ethnicity      = "Hispanic or Latino",
  factorVIIIBaseline = "Factor VIII baseline",
  factorIIBaseline = "Factor II baseline",
  factorVIIBaseline = "Factor VII baseline",
  factorIXBaseline = "Factor IX baseline",
  factorXBaseline = "Factor X baseline",
  fibrinogenBaseline = "Fibrinogen baseline",
  igGBaseline = "IgG baseline",
  antithrombinBaseline = "Antithrombin baseline",
  vonWillebrandFactorBaseline = "VWF:RCo baseline",
  osmolality     = "Baseline serum osmolality",
  cyp2d6         = "CYP 2D6",
  cyp2c19        = "CYP 2C19",
  cyp2c9         = "CYP 2C9",
  cyp2b6         = "CYP 2B6",
  vkorc1         = "VKORC1",
  cyp4f2         = "CYP4F2"
)

#' The help's table of which drugs read each Patient Profile field
#'
#' One row per field in `HELP_FIELD_READER_ROWS`, the readers taken from the
#' model signatures (`patientFieldReaders()`), so the table cannot drift from
#' the code as models gain or lose a covariate.  Each drug links to its help
#' page; a note from `PATIENT_FIELD_READER_NOTES` follows it in parentheses.
#' The generated block `field-readers-table`.
#'
#' @param drugDefaults the drug table (`getDrugDefaultsGlobal()`).
#' @return a Markdown table.
#' @noRd
helpFieldReadersTableMarkdown <- function(drugDefaults = getDrugDefaultsGlobal()) {
  rows <- vapply(names(HELP_FIELD_READER_ROWS), function(arg) {
    readers <- patientFieldReaders(arg, drugDefaults)
    notes <- PATIENT_FIELD_READER_NOTES[[arg]]
    named <- vapply(readers, function(drug) {
      link <- sprintf("[%s](help:drugs/%s)", drug, drug)
      if (drug %in% names(notes)) sprintf("%s (%s)", link, notes[[drug]]) else link
    }, character(1), USE.NAMES = FALSE)
    sprintf("| %s | %d | %s |", HELP_FIELD_READER_ROWS[[arg]], length(readers),
            if (length(named)) paste(named, collapse = ", ") else "none")
  }, character(1))
  paste(c("| Field | Drugs | Read by |", "|---|---|---|", rows), collapse = "\n")
}


#' Inverse Gaussian absorption: three input shapes and what they produce
#'
#' Two stacked panels for inst/app-help/models/inverse-gaussian.md, drawn from
#' igDensity() and igAbsorptionConc() themselves rather than from stored
#' numbers: the top panel is the absorption density at three shape parameters,
#' the bottom the plasma curve each produces through one disposition.  The
#' mean is fixed at 1, so the time axis is in multiples of the mean absorption
#' time and a reader scales it to their own drug by multiplying.
#'
#' The three lambdas straddle the engine's branch: with this disposition the
#' fast exponent puts lambda 1 and 4 on the complex branch and lambda 16 on
#' the real one, so the figure exercises both every time the page renders.
#'
#' The block is one HTML block with no blank line, so commonmark passes it
#' through whole.
#'
#' @param drugDefaults unused; every block takes it
#' @returns the figure, as one HTML string
#' @noRd
helpIGAbsorptionFigure <- function(drugDefaults = NULL) {
  mu      <- 1                      # the mean is 1: time is in multiples of it
  lambdas <- c(1, 4, 16)
  cols    <- c("#2c3e50", "#c0392b", "#0072b2")
  # One illustrative disposition in the same time unit: a fast distribution
  # phase and a slow terminal one, per unit of mean absorption time.
  A <- c(0.6, 0.4); k <- c(2.5, 0.15)

  ts   <- seq(0.02, 4, by = 0.02)
  dens <- lapply(lambdas, function(l) igDensity(ts, mu, l))
  conc <- lapply(lambdas, function(l) igAbsorptionConc(ts, A, k, mu, l))

  W <- 640; H <- 456; left <- 52; right <- 14
  xr <- c(0, 4); yrA <- c(0, 1.8); yrB <- c(0, 0.6)
  topA <- 34; botA <- 198; topB <- 268; botB <- 408
  f  <- function(v) sprintf("%.1f", v)
  sx <- function(x) left + (x - xr[1]) / diff(xr) * (W - left - right)
  sA <- function(y) botA - (y - yrA[1]) / diff(yrA) * (botA - topA)
  sB <- function(y) botB - (y - yrB[1]) / diff(yrB) * (botB - topB)
  pA <- function(x, y) paste0("M", paste(f(sx(x)), f(sA(y)), sep = ",", collapse = " L"))
  pB <- function(x, y) paste0("M", paste(f(sx(x)), f(sB(y)), sep = ",", collapse = " L"))

  xTicks <- 0:4; yTicksA <- c(0, 0.5, 1, 1.5); yTicksB <- c(0, 0.2, 0.4, 0.6)
  frame <- function(sy, yTicks, bot) c(
    sprintf('<line x1="%s" y1="%s" x2="%s" y2="%s" stroke="#e3e8ec"/>',
            f(sx(xr[1])), f(sy(yTicks)), f(sx(xr[2])), f(sy(yTicks))),
    sprintf('<line x1="%s" y1="%s" x2="%s" y2="%s" stroke="#4a5764"/>',
            f(sx(xr[1])), f(sy(yTicks[1])), f(sx(xr[2])), f(sy(yTicks[1]))),
    sprintf('<text x="%s" y="%s" text-anchor="end" dominant-baseline="middle">%s</text>',
            f(sx(xr[1]) - 6), f(sy(yTicks)), helpFormatNumber(yTicks)),
    sprintf('<text x="%s" y="%s" text-anchor="middle">%d</text>',
            f(sx(xTicks)), f(bot + 16), as.integer(xTicks)))

  curves <- c(
    unlist(Map(function(y, col) sprintf(
      '<path d="%s" fill="none" stroke="%s" stroke-width="2.5"/>', pA(ts, y), col),
      dens, cols)),
    unlist(Map(function(y, col) sprintf(
      '<path d="%s" fill="none" stroke="%s" stroke-width="2.5"/>', pB(ts, y), col),
      conc, cols)))

  legend <- sprintf(paste0(
    '<line x1="%s" y1="%s" x2="%s" y2="%s" stroke="%s" stroke-width="2.5"/>',
    '<text x="%s" y="%s" dominant-baseline="middle" fill="%s">',
    'shape %d &#8212; CV %s</text>'),
    f(sx(2.55)), topA + c(6, 24, 42), f(sx(2.55) + 24), topA + c(6, 24, 42), cols,
    f(sx(2.55) + 30), topA + c(6, 24, 42), cols,
    as.integer(lambdas), helpFormatNumber(sqrt(mu / lambdas)))

  titles <- c(
    sprintf('<text x="%s" y="%s" font-weight="600">%s</text>',
            f(left), f(topA - 14),
            "The absorption density, mean fixed at 1"),
    sprintf('<text x="%s" y="%s" font-weight="600">%s</text>',
            f(left), f(topB - 14),
            "The plasma curve each one produces, through one disposition"),
    sprintf('<text x="%s" y="%s" text-anchor="middle">%s</text>',
            f((sx(xr[1]) + sx(xr[2])) / 2), f(H - 10),
            "Time, in multiples of the mean absorption time"),
    sprintf('<text transform="translate(13,%s) rotate(-90)" text-anchor="middle">Fraction per unit time</text>',
            f((sA(yrA[1]) + sA(yrA[2])) / 2)),
    sprintf('<text transform="translate(13,%s) rotate(-90)" text-anchor="middle">Concentration</text>',
            f((sB(yrB[1]) + sB(yrB[2])) / 2)))

  label <- paste(
    "Three inverse Gaussian absorption densities with a mean of 1 and shape",
    "parameters 1, 4 and 16, and the plasma concentration each produces",
    "through one two-exponential disposition. The smaller the shape",
    "parameter, the more spread out and right-skewed the absorption; all",
    "three plasma curves decay onto the same terminal line.")
  svg <- c(
    sprintf(paste0('<svg viewBox="0 0 %d %d" role="img" aria-label="%s" font-size="12" ',
                   'font-family="inherit" style="width:100%%;max-width:640px;height:auto">'),
            W, H, label),
    frame(sA, yTicksA, botA), frame(sB, yTicksB, botB),
    curves, legend, titles, "</svg>")
  paste(c(
    '<figure class="help-figure">',
    svg,
    paste("<figcaption>Inverse Gaussian absorption with the mean set to 1, at",
          "three shape parameters: the input shape above, and below the plasma",
          "curve each produces through the same disposition. Drawn by stanpumpR",
          "from the same functions an inverse Gaussian model would call.",
          "</figcaption>"),
    "</figure>"
  ), collapse = "\n")
}


#' The three models of the Duzitol editorial, built, as a Markdown table
#'
#' For inst/app-help/models/why-simulate.md: Table 1's six numbers per model, the
#' three-compartment model threeCompartmentFromHalfLives() builds from them,
#' and the 50% and 80% decrement times after a steady-state infusion
#' (R/duzitol.R), beside the 50% times the editorial printed.  One column per
#' model, so the three can be read across.
#'
#' @param drugDefaults unused; every block takes it
#' @returns a Markdown table
#' @noRd
helpDuzitolModelTableMarkdown <- function(drugDefaults = NULL) {
  ms <- duzitolModels()
  tab <- DUZITOL_TABLE
  col <- function(get) vapply(seq_along(ms), function(i) get(ms[[i]], tab[i, ]), character(1))
  num <- function(x, digits = 3) helpFormatNumber(x, digits)
  rows <- list(
    c("**Table 1, as printed**", "", "", ""),
    c("Half-lives (min)", col(function(m, t) paste(num(t$t1), num(t$t2), num(t$t3), sep = ", "))),
    c("Metabolic clearance (L/min)", col(function(m, t) num(t$CL))),
    c("V1 (L)", col(function(m, t) num(t$V1))),
    c("Vdss (L)", col(function(m, t) num(t$Vss))),
    c("**The model they imply**", "", "", ""),
    c("V2, V3 (L)", col(function(m, t) paste(num(m$v2), num(m$v3), sep = ", "))),
    c("CL2, CL3 (L/min)", col(function(m, t) paste(num(m$cl2), num(m$cl3), sep = ", "))),
    c("k10 (1/min)", col(function(m, t) num(m$k10))),
    c("k21, k31 (1/min)", col(function(m, t) paste(num(m$k21), num(m$k31), sep = ", "))),
    c("**After a steady-state infusion**", "", "", ""),
    c("Share of the concentration in each exponential, fastest first",
      col(function(m, t) paste0(round(100 * heldInfusionCoefficients(m, Inf)), "%", collapse = ", "))),
    c("50% decrement (min)", col(function(m, t) num(heldInfusionDecrementTime(m, Inf)))),
    c("50% decrement in the editorial (min)", col(function(m, t) num(t$decrement50))),
    c("80% decrement (min)", col(function(m, t) num(heldInfusionDecrementTime(m, Inf, 0.8))))
  )
  paste(c(
    paste0("| | ", paste(tab$model, collapse = " | "), " |"),
    "|---|---|---|---|",
    vapply(rows, function(r) paste0("| ", paste(r, collapse = " | "), " |"), character(1))
  ), collapse = "\n")
}

#' The Duzitol editorial's three models, simulated, as a figure
#'
#' Two stacked panels for inst/app-help/models/why-simulate.md, drawn from
#' R/duzitol.R rather than from stored numbers: above, the context-sensitive
#' half-time (the 50% decrement time after an infusion that held the plasma
#' concentration constant) against the length of the infusion, 0 to 600 min,
#' as the editorial's Figure 1 plots it; below, the plasma concentration
#' after stopping a steady-state infusion, with the 50% and 20% lines, where
#' the order of the three models changes.  One HTML block with no blank line,
#' so commonmark passes it through whole.
#'
#' @param drugDefaults unused; every block takes it
#' @returns the figure, as one HTML string
#' @noRd
helpDuzitolFigure <- function(drugDefaults = NULL) {
  ms   <- duzitolModels()
  cols <- c("#2c3e50", "#c0392b", "#0072b2")
  durations <- seq(0, 600, by = 5)
  csht <- lapply(ms, function(m)
    vapply(durations, function(d) heldInfusionDecrementTime(m, d), numeric(1)))
  after <- seq(0, 300, by = 1)
  fall  <- lapply(ms, function(m) 100 * plasmaAfterHeldInfusion(m, Inf, after))

  W <- 640; H <- 520; left <- 52; right <- 14
  xrA <- c(0, 600); yrA <- c(0, 50); xrB <- c(0, 300); yrB <- c(0, 100)
  topA <- 34; botA <- 214; topB <- 292; botB <- 470
  f   <- function(v) sprintf("%.1f", v)
  sxA <- function(x) left + (x - xrA[1]) / diff(xrA) * (W - left - right)
  sxB <- function(x) left + (x - xrB[1]) / diff(xrB) * (W - left - right)
  sA  <- function(y) botA - (y - yrA[1]) / diff(yrA) * (botA - topA)
  sB  <- function(y) botB - (y - yrB[1]) / diff(yrB) * (botB - topB)
  pA  <- function(x, y) paste0("M", paste(f(sxA(x)), f(sA(y)), sep = ",", collapse = " L"))
  pB  <- function(x, y) paste0("M", paste(f(sxB(x)), f(sB(y)), sep = ",", collapse = " L"))

  frame <- function(sx, xr, xTicks, sy, yTicks, bot) c(
    sprintf('<line x1="%s" y1="%s" x2="%s" y2="%s" stroke="#e3e8ec"/>',
            f(sx(xr[1])), f(sy(yTicks)), f(sx(xr[2])), f(sy(yTicks))),
    sprintf('<line x1="%s" y1="%s" x2="%s" y2="%s" stroke="#4a5764"/>',
            f(sx(xr[1])), f(sy(yTicks[1])), f(sx(xr[2])), f(sy(yTicks[1]))),
    sprintf('<text x="%s" y="%s" text-anchor="end" dominant-baseline="middle">%d</text>',
            f(sx(xr[1]) - 6), f(sy(yTicks)), as.integer(yTicks)),
    sprintf('<text x="%s" y="%s" text-anchor="middle">%d</text>',
            f(sx(xTicks)), f(bot + 16), as.integer(xTicks)))

  # Labels where no curve runs: above the 50% line once every curve is below
  # it, below the 20% line before any curve reaches it
  thresholds <- sprintf(paste0(
    '<line x1="%s" y1="%s" x2="%s" y2="%s" stroke="#7b8a8b" stroke-dasharray="5,4"/>',
    '<text x="%s" y="%s" fill="#7b8a8b">%s</text>'),
    f(sxB(xrB[1])), f(sB(c(50, 20))), f(sxB(xrB[2])), f(sB(c(50, 20))),
    f(sxB(c(60, 4))), f(sB(c(50, 20)) + c(-5, 14)), c("50% decrement", "80% decrement"))

  curves <- c(
    unlist(Map(function(y, col) sprintf(
      '<path d="%s" fill="none" stroke="%s" stroke-width="2.5"/>', pA(durations, y), col),
      csht, cols)),
    unlist(Map(function(y, col) sprintf(
      '<path d="%s" fill="none" stroke="%s" stroke-width="2.5"/>', pB(after, y), col),
      fall, cols)))

  # The legend sits in the gap between the curves on the right
  legendY <- f(sA(c(35, 30.5, 26)))
  legend <- sprintf(paste0(
    '<line x1="%s" y1="%s" x2="%s" y2="%s" stroke="%s" stroke-width="2.5"/>',
    '<text x="%s" y="%s" dominant-baseline="middle" fill="%s">%s</text>'),
    f(sxA(330)), legendY, f(sxA(330) + 24), legendY, cols,
    f(sxA(330) + 30), legendY, cols, names(ms))

  titles <- c(
    sprintf('<text x="%s" y="%s" font-weight="600">%s</text>', f(left), f(topA - 14),
            "Context-sensitive half-time: plasma held constant by TCI, then stopped"),
    sprintf('<text x="%s" y="%s" font-weight="600">%s</text>', f(left), f(topB - 14),
            "Plasma concentration after stopping a steady-state infusion"),
    sprintf('<text x="%s" y="%s" text-anchor="middle">%s</text>',
            f((sxA(xrA[1]) + sxA(xrA[2])) / 2), f(botA + 34),
            "Duration of the infusion (min)"),
    sprintf('<text x="%s" y="%s" text-anchor="middle">%s</text>',
            f((sxB(xrB[1]) + sxB(xrB[2])) / 2), f(H - 10),
            "Time since the infusion stopped (min)"),
    sprintf('<text transform="translate(13,%s) rotate(-90)" text-anchor="middle">Half-time (min)</text>',
            f((sA(yrA[1]) + sA(yrA[2])) / 2)),
    sprintf('<text transform="translate(13,%s) rotate(-90)" text-anchor="middle">%% of maintained</text>',
            f((sB(yrB[1]) + sB(yrB[2])) / 2)))

  ss50 <- vapply(ms, heldInfusionDecrementTime, numeric(1), duration = Inf)
  label <- paste0(
    "Context-sensitive half-times of the three models of the Duzitol editorial, ",
    "for infusions of 0 to 600 minutes, and the plasma concentration after ",
    "stopping a steady-state infusion. After a steady-state infusion the 50% ",
    "decrement takes ", helpFormatNumber(ss50[1]), " minutes for Duzitol in normal subjects, ",
    helpFormatNumber(ss50[2]), " in hepatic failure and ", helpFormatNumber(ss50[3]),
    " for propofol: hepatic failure, whose half-lives are four times longer, is the fastest.")
  svg <- c(
    sprintf(paste0('<svg viewBox="0 0 %d %d" role="img" aria-label="%s" font-size="12" ',
                   'font-family="inherit" style="width:100%%;max-width:640px;height:auto">'),
            W, H, label),
    frame(sxA, xrA, seq(0, 600, by = 100), sA, seq(0, 50, by = 10), botA),
    frame(sxB, xrB, seq(0, 300, by = 50), sB, seq(0, 100, by = 20), botB),
    thresholds, curves, legend, titles, "</svg>")
  paste(c(
    '<figure class="help-figure">',
    svg,
    paste("<figcaption>The three models of Table 1 of Shafer and Stanski's 1992 editorial,",
          "built from the table's six numbers each and simulated. Above, the time for the",
          "plasma concentration to fall by half after a target-controlled infusion held it",
          "constant for the time on the axis; below, the fall after a steady-state infusion.",
          "Drawn by stanpumpR from the same three-compartment algebra the page's appendix",
          "derives.</figcaption>"),
    "</figure>"
  ), collapse = "\n")
}

HELP_GENERATED_BLOCKS <- list(
  "duzitol-model-table" = helpDuzitolModelTableMarkdown,
  "duzitol-figure" = helpDuzitolFigure,
  "route-table" = helpRouteTableMarkdown,
  "ig-absorption-figure" = helpIGAbsorptionFigure,
  "minto-schnider-table" = helpAlternativeModelTableMarkdown,
  "pregnancy-table" = helpPregnancyTableMarkdown,
  "illicit-pk-table" = helpIllicitPKTableMarkdown,
  "james-lbm-figure" = helpJamesLBMFigure,
  "vasoactive-registry-table" = helpVasoactiveRegistryMarkdown,
  "vasoactive-to-obtain" = helpVasoactiveToObtainMarkdown,
  "parkinsons-products-table" = helpParkinsonsProductsMarkdown,
  "parkinsons-registry-table" = helpParkinsonsRegistryMarkdown,
  "parkinsons-to-obtain" = helpParkinsonsToObtainMarkdown,
  "chemotherapy-registry-table" = helpChemotherapyRegistryMarkdown,
  "chemotherapy-to-obtain" = helpChemotherapyToObtainMarkdown,
  "antibiotic-mbc-table" = helpAntibioticMbcBandMarkdown,
  "antiseizure-interaction-table" = helpAntiseizureInteractionTableMarkdown,
  "antiseizure-interaction-sources" = helpAntiseizureInteractionSourcesMarkdown,
  "field-readers-table" = helpFieldReadersTableMarkdown,
  "pk-converter" = helpPKConverterHTML,
  "pd-adaptation-table" = function(...) helpPdAdaptationTableMarkdown(),
  "pd-effect-table" = function(...) helpPdEffectTableMarkdown(),
  "physiology-table" = function(...) helpPhysiologyTableMarkdown(),
  "physiology-ke0-figure" = function(...) helpPhysiologyKe0Figure(),
  "physiology-ke0-table" = function(...) helpPhysiologyKe0Table(),
  "physiology-propofol-table" = function(...) helpPhysiologyPropofolTable(),
  "physiology-gas-table" = function(...) helpPhysiologyGasTable(),
  "physiology-temperature-table" = function(...) helpPhysiologyTemperatureTable(),
  "physiology-altitude-table" = function(...) helpPhysiologyAltitudeTable(),
  "gas-greenhouse-table" = helpGasGreenhouseTableMarkdown,
  # The mannitol teaching scenarios in reading order (R/help-scenarios.R,
  # which loads after this file, so the name is looked up when the block is
  # built)
  "mannitol-scenarios" = function(...) helpMannitolScenariosMarkdown()
)
