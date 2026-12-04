# The drugs the simulator opens with
#
# Drafted by Claude Code, 2026-10-07, at the request of Steven L. Shafer;
# tests/testthat/test-startup-drugs.R.
#
# The drug library has grown well beyond anaesthesia, so the app no longer
# presumes which drugs to show.  A fresh session opens with an empty dose table
# and a menu of the drugs, one group of checkboxes per category (the Category
# column of drugDefaults_global.csv, in DRUG_CATEGORIES order).  The library is
# too large to show at once, so each category is a collapsed <details> section
# that opens to its drugs, and nothing is ticked.  Each chosen drug gets a
# zero-dose row at time 0, so ticking the four drugs the app used to open with
# (STARTUP_DRUGS_DEFAULT) gives the dose table it used to open with
# (doseTableInit).
#
# The menu is not shown when the URL restores a bookmark whose dose table has
# drugs in it.  It is shown from the server as the session starts, without
# waiting on the browser, so it does not depend on app.js being current.  When
# the welcome dialog is due (app.js decides, from a cookie), its text is added
# to the top of the open menu rather than replacing it.

#' Does a restore context carry a stanpumpR bookmark?
#'
#' Shiny restores from any query string, so a bare `?debug=1` "restores" too,
#' with nothing in it.  Only a URL holding a dose table is a bookmark.
#'
#' @param values the restore context's values: `session$restoreContext$values`
#'   (an environment) or the `state$values` list passed to `onRestored()`
#' @noRd
isBookmarkRestore <- function(values) {
  # A dose table is a list of columns: a link whose DT is a string or a
  # number is not a bookmark (it ended the session at startup until
  # 2026-11-02, R/bookmark-restore.R)
  !is.null(values) && is.list(values$DT)
}

#' Does the session open on the startup menu?
#'
#' Yes, unless it restores a bookmark with a drug in its dose table.  The URL
#' is rewritten on every change, so reloading the page while the menu is open,
#' or after deleting every dose, gives a bookmark with an empty dose table, and
#' that is a fresh start too.
#' @noRd
opensOnStartupMenu <- function(values) {
  if (!isBookmarkRestore(values)) return(TRUE)
  !any(nzchar(as.character(unlist(values$DT$Drug))))
}

#' Input id of one category's checkbox group in the startup menu
#' @noRd
startupDrugInputId <- function(category) {
  paste0("startupDrugs_", match(category, DRUG_CATEGORIES))
}

#' The drugs the startup menu offers, by category
#'
#' @param drugDefaults the drug library
#' @returns a named list, one character vector of drug names for each category
#'   that has any, in DRUG_CATEGORIES order, each sorted by displayed name.  A
#'   drug with no category, or one not in DRUG_CATEGORIES, is not offered.  The
#'   illicit-drug category (ILLICIT_DRUG_CATEGORY) is left out: those are opt-in
#'   research models (R/illicit-drugs.R), never ticked at startup.
#' @noRd
startupDrugChoices <- function(drugDefaults = getDrugDefaultsGlobal()) {
  if (is.null(drugDefaults$Category)) return(list())
  categories <- setdiff(DRUG_CATEGORIES, ILLICIT_DRUG_CATEGORY)
  category <- as.character(drugDefaults$Category)
  choices <- lapply(categories, function(cat) {
    drugs <- drugDefaults$Drug[!is.na(category) & category == cat]
    extra <- STARTUP_EXTRA_CHOICES[[cat]]
    drugs <- c(drugs, extra[extra %in% drugDefaults$Drug])
    drugs[order(tolower(helpDrugTitle(drugs)))]
  })
  names(choices) <- categories
  choices[lengths(choices) > 0]
}

#' Every drug the startup menu offers, in one alphabetical list
#'
#' The "All drugs" view of the menu (Steven L. Shafer, 2026-12-04: some drugs
#' are hidden in the "Other" category, and one list in alphabetical order
#' makes them easier to find).  The same drugs as the categories, by displayed
#' name.
#' @param choices startupDrugChoices()
#' @noRd
startupAllDrugs <- function(choices) {
  drugs <- unique(unlist(choices, use.names = FALSE))
  if (length(drugs) == 0) return(character(0))
  drugs[order(tolower(helpDrugTitle(drugs)))]
}

#' The drugs ticked in the startup menu, from either view
#'
#' The two views' boxes are kept in step by app.js, so either holds the
#' choice; their union is read, so a tick still counts if the script did not
#' copy it across.
#' @param input the session's input
#' @noRd
startupChosenDrugs <- function(input) {
  ids <- c(startupDrugInputId(DRUG_CATEGORIES), STARTUP_ALL_DRUGS_INPUT)
  unique(unlist(lapply(ids, function(id) input[[id]]), use.names = FALSE))
}

#' The dose table for the drugs chosen in the startup menu
#'
#' One row per chosen drug, at time 0 with a dose of 0, in its Default.Units
#' (two rows for the drugs in STARTUP_UNITS), in the menu's order, then
#' STARTUP_BLANK_ROWS blank rows to type into.
#'
#' An inhaled agent's fresh gas (air at the ventilator's rate) and its
#' ventilation row are added by the dose table's gas rules, as for any gas
#' entered by hand (ensureGasAir(), ensureGasVentilation(); Shafer,
#' 2026-11-29).  Until then an agent brought an oxygen row with a blank flow.
#'
#' @param drugs the chosen drug names.  They come from the browser, so anything
#'   the menu does not offer is dropped.
#' @param drugDefaults the drug library
#' @returns a dose table with character columns, as the app holds it
#' @noRd
startupDoseTable <- function(drugs, drugDefaults = getDrugDefaultsGlobal()) {
  offered <- unique(unlist(startupDrugChoices(drugDefaults), use.names = FALSE))
  drugs <- offered[offered %in% drugs]

  rows <- lapply(drugs, function(drug) {
    units <- STARTUP_UNITS[[drug]]
    if (is.null(units)) {
      units <- as.character(drugDefaults$Default.Units[drugDefaults$Drug == drug])
    }
    data.frame(Drug = drug, Time = "0", Dose = "0", Units = units)
  })
  blanks <- doseTableNewRow[rep(1, STARTUP_BLANK_ROWS), ]
  dt <- do.call(rbind, c(rows, list(blanks)))
  rownames(dt) <- NULL
  dt
}

#' What stanpumpR is, and is not: the text of the welcome dialog
#' @noRd
welcomeText <- function() {
  tagList(
    p(
      "stanpumpR, derived from the original STANPUMP program developed at
      Stanford University,  performs pharmacokinetic simulations
      based on mathematical models published in the peer-reviewed
      literature. stanpumpR is intended to help clinicians and investigators
      better understand the mathematical implications of published models.
      stanpumpR is only an advisory program. How these models are applied to
      individual patients is a matter of clinical judgment by the health care
      provider."
    ),
    p("stanpumpR does not collect any protected healthcare information.")
  )
}

#' The startup menu
#'
#' Three buttons at the top (Steven L. Shafer, 2026-12-04): **Drugs by
#' category**, the view it opens in, **All drugs**, every drug it offers in
#' one alphabetical list of checkboxes, and **Start**.  The two views are two
#' sets of checkboxes, one shown at a time (app.js switches them and keeps a
#' drug's boxes in step); the server reads both (startupChosenDrugs()).
#'
#' In the category view, one collapsed section per category, its summary
#' giving the category and how many drugs it holds; app.js adds how many are
#' ticked (startupDrugTickedCount()), which the menu does without.
#'
#' @param choices startupDrugChoices()
#' @param selected the drugs ticked when it opens: none, unless a caller says
#' @returns a modalDialog().  It has no close button and ignores Escape and
#'   clicks outside: Start is how it closes.  `output$startup_welcome` is a
#'   placeholder, filled with the welcome text when that is due.
#' @noRd
startupDrugModal <- function(choices, selected = character(0)) {
  groups <- lapply(names(choices), function(category) {
    drugs <- choices[[category]]
    ticked <- intersect(selected, drugs)
    tags$details(
      class = "startup-drug-group",
      # A category with a drug ticked opens, so the tick is not hidden
      open = if (length(ticked) > 0) NA,
      tags$summary(
        tags$span(class = "startup-drug-category", category),
        tags$span(class = "startup-drug-count", length(drugs)),
        tags$span(class = "startup-drug-ticked",
                  if (length(ticked) > 0) paste(length(ticked), "ticked"))
      ),
      checkboxGroupInput(
        inputId = startupDrugInputId(category),
        label = NULL,
        choices = stats::setNames(drugs, helpDrugTitle(drugs)),
        selected = ticked
      )
    )
  })

  allDrugs <- startupAllDrugs(choices)
  viewButton <- function(view, label, active) {
    tags$button(
      type = "button",
      class = paste("btn btn-outline-primary startup-view-button", if (active) "active"),
      `data-startup-view` = view,
      `aria-pressed` = if (active) "true" else "false",
      label
    )
  }

  modalDialog(
    title = "Welcome to stanpumpR",
    div(
      class = "startup-drug-buttons",
      div(
        class = "btn-group", role = "group", `aria-label` = "How the drugs are listed",
        viewButton("category", "Drugs by Category", TRUE),
        viewButton("all", "All Drugs", FALSE)
      ),
      actionButton("startup_ok", "Start", class = "btn-primary")
    ),
    uiOutput("startup_welcome"),
    p(
      class = "startup-drug-lead",
      tags$strong("Choose the drugs to display."),
      "Open a category to tick its drugs, or choose All Drugs for one
      alphabetical list. Each starts with a dose of 0 at time 0, ready to
      edit. Any drug can be added to the dose table later, and Start with
      nothing ticked gives an empty dose table."
    ),
    div(class = "startup-drug-groups startup-drug-view", `data-startup-view` = "category", groups),
    div(
      class = "startup-drug-all startup-drug-view", `data-startup-view` = "all",
      style = "display: none;",
      checkboxGroupInput(
        inputId = STARTUP_ALL_DRUGS_INPUT,
        label = NULL,
        choices = stats::setNames(allDrugs, helpDrugTitle(allDrugs)),
        selected = intersect(allDrugs, selected)
      )
    ),
    footer = NULL,
    easyClose = FALSE,
    size = "l"
  )
}

#' The welcome text as it appears inside the startup menu, with the tour
#' @noRd
startupWelcomeUI <- function() {
  div(
    class = "startup-welcome",
    welcomeText(),
    actionButton(
      "startup_tour", "Take the tour",
      icon = icon("circle-question"),
      class = "btn-outline-primary btn-sm"
    )
  )
}
