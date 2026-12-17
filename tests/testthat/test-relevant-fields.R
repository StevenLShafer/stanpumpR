# The Patient Profile and Graph Options show only the controls that apply to
# the drugs in the dose table (relevantFields() in R/patient-fields.R), and
# the Opioid tolerance field raises every opioid's MEAC (recalculatePK()).

test_that("with no drug, no optional control is shown", {
  shown <- relevantFields(character(0))
  expect_named(shown, RELEVANT_FIELDS)
  expect_false(any(shown))
  expect_false(any(relevantFields(c("", NA))))
})

test_that("each control follows the drugs it applies to", {
  shown <- relevantFields(c("fentanyl", "propofol"))
  expect_true(all(shown[c("opioidTolerance", "showMEAC", "plotMEAC", "plotInteraction",
                          "mintoSchnider")]))
  expect_false(any(shown[c("osmolality", "opioidMacInteraction", "hamberg", "cyp4f2",
                           ASM_INTERACTIONS_INPUT)]))

  # An opioid without a MEAC still counts (codeine is in the Opioids
  # category), and the field its model reads appears
  shown <- relevantFields("codeine")
  expect_true(shown[["opioidTolerance"]])
  expect_true(shown[["cyp2d6"]])
  expect_false(shown[["plotInteraction"]])

  expect_true(relevantFields("mannitol")[["osmolality"]])
  expect_true(relevantFields(c("sevoflurane", "fentanyl"))[["opioidMacInteraction"]])
  expect_false(relevantFields("sevoflurane")[["opioidMacInteraction"]])
  # a carrier gas has no MAC for the opioid to interact with
  expect_false(relevantFields(c("oxygen", "air", "fentanyl"))[["opioidMacInteraction"]])
  expect_true(all(relevantFields("warfarin")[c("vkorc1", "cyp4f2", "hamberg")]))
  expect_true(relevantFields("carbamazepine")[[ASM_INTERACTIONS_INPUT]])
  expect_true(relevantFields("methadone")[["cyp2b6"]])
})

test_that("a covariate field is shown exactly for the drugs whose model reads it", {
  dd <- getDrugDefaultsGlobal()
  # Infection was built ahead of its first reader (R/infection.R), so no drug
  # shows it yet; test-infection.R checks it with a model of its own.  Once a
  # drug reads it, this test takes it like any other field.
  waiting <- c(if (length(patientFieldReaders("infection", dd)) == 0) "infection",
               if (length(patientFieldReaders("ethnicity", dd)) == 0) "ethnicity")
  for (field in setdiff(names(PATIENT_FIELD_LABELS), waiting)) {
    readers <- patientFieldReaders(field, dd)
    expect_true(length(readers) > 0, info = field)
    expect_true(relevantFields(readers[1], dd)[[field]], info = field)
    others <- setdiff(dd$Drug, readers)[1:5]
    expect_false(relevantFields(others, dd)[[field]], info = field)
  }
})

test_that("a parent shows the fields its metabolite's model reads", {
  # remdesivir does not read the serum creatinine; the GS-441524 it forms does
  # (Devin's review of PR 1122)
  dd <- getDrugDefaultsGlobal()
  expect_false("remdesivir" %in% patientFieldReaders("creatinine", dd))
  expect_true("remdesivirGS441524" %in% patientFieldReaders("creatinine", dd))
  expect_true(relevantFields("remdesivir", dd)[["creatinine"]])
  expect_true(relevantFields("esketamine", dd)[["race"]])
  expect_false(relevantFields("propofol", dd)[["creatinine"]])
})

test_that("every hideable control is wrapped where the server can find it", {
  # app_ui() uses numericInput(updateOn = ), which needs shiny 1.10
  skip_if_not_installed("shiny", "1.10.0")
  oldConfig <- .sprglobals$config
  .sprglobals$config <- DEFAULT_CONFIG
  on.exit(.sprglobals$config <- oldConfig)
  html <- as.character(htmltools::renderTags(app_ui()(list()))$html)
  for (field in setdiff(RELEVANT_FIELDS, c("plotMEAC", "plotInteraction")))
    expect_match(html, sprintf('id="field_%s"', field), fixed = TRUE, info = field)
  expect_match(html, 'id="opioidTolerance"', fixed = TRUE)
  # The Additional plots are in Graph Options, no longer a panel of their own
  expect_match(html, "Additional plots", fixed = TRUE)
  expect_no_match(html, "Additional Plots", fixed = TRUE)
  # every sidebar tooltip is on a question-mark icon, none on a whole control
  count <- function(pattern) lengths(regmatches(html, gregexpr(pattern, html, fixed = TRUE)))
  expect_gt(count('class="field-help"'), 0)
  expect_equal(count("<bslib-tooltip"), count('class="field-help"'))
})

test_that("the tooltips show on hover only, so a click does not pin them", {
  tip <- hoverTooltip(shiny::span("x"), "tip")
  expect_match(as.character(tip), "&quot;trigger&quot;:&quot;hover&quot;", fixed = TRUE)
})

test_that("a control's tip sits on a question-mark icon beside its label", {
  # a checkbox: the icon follows the label, so clicking it does not tick the box
  box <- htmltools::tagQuery(fieldHelp(shiny::checkboxInput("a", "A"), "tip"))
  expect_equal(box$find(".checkbox > bslib-tooltip > .field-help")$length(), 1)
  expect_equal(box$resetSelected()$find("label .field-help")$length(), 0)
  # any other control: the icon is inside its label
  sel <- htmltools::tagQuery(fieldHelp(shiny::selectInput("b", "B", "x"), "tip"))
  expect_equal(sel$find(".control-label bslib-tooltip > .field-help")$length(), 1)
  expect_match(as.character(sel$allTags()), "&quot;trigger&quot;:&quot;hover&quot;", fixed = TRUE)
  # the control itself is not inside the tooltip
  expect_equal(sel$resetSelected()$find("bslib-tooltip select")$length(), 0)
  expect_error(fieldHelp(shiny::span("no label"), "tip"), "no label")
})

test_that("opioid tolerance multiplies every opioid's MEAC, band and threshold by its factor", {
  dd <- getDrugDefaultsGlobal()
  DT <- data.frame(Drug = c("fentanyl", "propofol"), Time = 0, Dose = 1,
                   Units = c("mcg", "mg"))
  meac <- function(tolerance) {
    drugs <- recalculatePK(NULL, dd, DT, 40, 70, 170, "male",
                           opioidTolerance = tolerance)
    c(fentanyl = drugs$fentanyl$MEAC, propofol = drugs$propofol$MEAC)
  }
  base <- dd$MEAC[dd$Drug == "fentanyl"]
  expect_equal(meac("none"), c(fentanyl = base, propofol = 0))
  expect_equal(meac("mild"), c(fentanyl = 1.5 * base, propofol = 0))
  expect_equal(meac("somewhat"), c(fentanyl = 2 * base, propofol = 0))
  expect_equal(meac("high"), c(fentanyl = 3 * base, propofol = 0))
  # the default is no tolerance
  expect_equal(recalculatePK(NULL, dd, DT, 40, 70, 170, "male")$fentanyl$MEAC, base)
  # the band and the time-until-threshold value rise with the MEAC; a drug
  # without a MEAC (propofol here) keeps its own
  row <- dd[dd$Drug == "fentanyl", ]
  high <- recalculatePK(NULL, dd, DT, 40, 70, 170, "male", opioidTolerance = "high")
  expect_equal(c(high$fentanyl$lowerTypical, high$fentanyl$typical,
                 high$fentanyl$upperTypical, high$fentanyl$endCe),
               3 * c(row$Lower, row$Typical, row$Upper, row$endCe))
  prop <- dd[dd$Drug == "propofol", ]
  expect_equal(c(high$propofol$lowerTypical, high$propofol$endCe), c(prop$Lower, prop$endCe))
  # codeine, an opioid without a MEAC, keeps its display band
  cod <- recalculatePK(NULL, dd, data.frame(Drug = "codeine", Time = 0, Dose = 30,
                                            Units = "mg PO"),
                       40, 70, 170, "male", opioidTolerance = "high")$codeine
  expect_equal(cod$upperTypical, dd$Upper[dd$Drug == "codeine"])
  # but the morphine it forms is scaled, like any opioid with a MEAC
  morph <- recalculatePK(NULL, dd, data.frame(Drug = "codeine", Time = 0, Dose = 30,
                                              Units = "mg PO"),
                         40, 70, 170, "male", opioidTolerance = "high")$morphine
  expect_equal(morph$MEAC, 3 * dd$MEAC[dd$Drug == "morphine"])
  expect_error(meac("extreme"))
})
