app_ui <- function() {
  # Inline script: every "<" is written as \u003c, the same string to
  # JavaScript, so no value in the drug table can close the script element
  # (the external security audit of 2026-11-02).
  js_drug_defaults <- paste0("var drug_defaults=",
                             gsub("<", "\\u003c", jsonlite::toJSON(getDrugDefaultsGlobal()), fixed = TRUE))
  config <- .sprglobals$config

  stanpumpr_theme <- bslib::bs_theme(
    version = 5,
    bootswatch = "flatly",
    primary = "#2c3e50",
    secondary = "#7b8a8b",
    base_font = bslib::font_google("Inter"),
    heading_font = bslib::font_google("Public Sans")
  )

  page <- function(request) {
    # The Time units, Max time and Time Display choices depend on one another,
    # and a restored bookmark's selections must be among the choices built
    # here: selectize ignores a selection it has no option for.  A bookmark
    # made before there were time units has none: it opens in days if its Max
    # time was more than a day (and the server converts its dose table).
    timeUnit0 <- bookmarkTimeUnit(shiny::restoreInput("timeUnits", NULL),
                                  shiny::restoreInput("maximum", TIME_MAXIMUM_DEFAULT))
    maximum0 <- snapMaximum(shiny::restoreInput("maximum", TIME_MAXIMUM_DEFAULT), timeUnit0)
    minimum0 <- snapMinimum(shiny::restoreInput("minimum", 0), maximum0, timeUnit0)
    slider0 <- timeSliderRange(timeUnit0)

    bslib::page_navbar(
      id = "mainNav",
      title = span(config$title, class = if (config$long_title) "title-long"),
      theme = stanpumpr_theme,

      header = tags$head(
        tags$meta(
          `http-equiv` = "Content-Security-Policy",
          content = paste(
            "default-src 'self';",
            "script-src 'self' 'unsafe-inline' 'unsafe-eval';",  # many htmlwidgets use inline scripts
            "style-src 'self' 'unsafe-inline';",
            "img-src 'self' data:;",
            "font-src 'self' data:;",
            # 'self' alone unless a deployment notice is polled, and then that
            # one origin as well: the browser applies this before the
            # response's CORS headers, so without it the notice's fetch never
            # leaves the page (R/session-restore.R, deployNoticeOrigin()).
            paste0("connect-src 'self'",
                   if (!is.null(deployNoticeOrigin(config)))
                     paste0(" ", deployNoticeOrigin(config)), ";"),
            "object-src 'none';",
            "base-uri 'self';",
            # No form posts anywhere else (2026-11-02).  frame-ancestors, the
            # one that would govern framing, is ignored in a meta tag; it needs
            # an HTTP header, which shinyapps.io does not let an app set.
            "form-action 'self';"
          )
        ),
        # A bookmark's address carries the regimen and the patient's
        # covariates: send it to no other site as the Referer (2026-11-02).
        tags$meta(name = "referrer", content = "same-origin"),
        shinyjs::useShinyjs(),
        tags$script(src = "stanpumpr-assets/app.js"),
        # The parameter converter on the help page models/pk-converter
        tags$script(src = "stanpumpr-assets/pk-convert.js"),
        tags$script(HTML(js_drug_defaults)),
        # grid-funs.js, dose-grid.js and table-grid.js come with the dose
        # grid (gridDependency(), R/table-grid.R)
        # The Visualizer's popup (the Edit doses dialog's button)
        tags$script(src = "stanpumpr-assets/viewer-launch.js"),
        tags$link(href = "stanpumpr-assets/app.css", rel = "stylesheet")
      ),

      bslib::nav_panel(
        "Simulator",
        icon = icon("chart-line"),
        bslib::layout_sidebar(
          # The options, in a sidebar that its arrow collapses; open on a desktop
          # (closed on a phone), as the dose table's sidebar at the right is.
          # On a phone its arrow shares one row with the dose table's
          # (.simulator-main in app.css; layout_sidebar() puts the class on
          # its main area).
          class = "simulator-main",
          sidebar = bslib::sidebar(
            width = 300,
            resizable = FALSE,
            open = "desktop",
            bslib::accordion(
              open = FALSE,

              bslib::accordion_panel(
                "Patient Profile",
                icon = icon("user-injured"),

                # No min or max: the browser reads them in whatever unit the
                # box is SHOWING, and the selector beside it may be months, so
                # MAX_AGE blocked every age above 90 MONTHS -- 7.5 years.  The
                # range is checkNumericCovariates()'s to enforce, in the unit
                # the user is typing (covariateRangeMessage()).
                numericInput(
                  inputId = "age",
                  label = "Age",
                  value = defaultAge
                ) |>
                  inputWithChoices(
                    c("yr" = UNIT_YEAR, "mo" = UNIT_MONTH),
                    inputId = "ageUnit",
                    selected = defaultAgeUnit
                  ) |>
                  addInputAttributes(
                    # The ceiling IS enforced here, because MAX_AGE is the
                    # HIPAA threshold and the point is that an identifying age
                    # is never typed at all -- but in the box's own unit, 90
                    # years being 1080 months.  The clamp read the number as
                    # years whatever the selector said, so a 100-month-old (8
                    # years 4 months) was silently rewritten to 90 months, 7
                    # years 6 months: a change to the patient, not a refusal.
                    # An unreadable selector falls back to years, which is the
                    # safe direction for a privacy clamp and is what it did.
                    oninput = glue::glue(
                      "var u = document.getElementById('ageUnit'); ",
                      "var f = u ? parseFloat(u.value) : 1; ",
                      "if (!(f > 0)) {{ f = 1; }} ",
                      # Floored, because UNIT_MONTH is 0.08333333 and not
                      # exactly a twelfth, so the bare quotient put
                      # "1080.0000432000018" in the box.  Flooring also keeps
                      # the cap strictly inside the limit rather than a
                      # rounding step outside it.
                      "var cap = Math.floor({MAX_AGE} / f); ",
                      "if (this.value > cap) {{ this.value = cap; }}"
                    )
                  ),

                conditionalPanel(
                  # ... and the note is about the age, not about the number in
                  # the box: in months it appeared at 90 months and told the
                  # user a seven-year-old was identifiable
                  # The clamp's own test, so the note appears exactly when the
                  # clamp bites.  Comparing the age in YEARS instead reads
                  # 1080 months as 89.9999964 -- UNIT_MONTH being 0.08333333
                  # -- so at the cap in months, which is where the note has
                  # something to explain, it stayed hidden.
                  glue::glue("input.age >= Math.floor({MAX_AGE} / input.ageUnit)"),
                  div(
                    class = "info-note",
                    icon("circle-info"),
                    glue::glue("An age of {MAX_AGE} or above is PHI. Ages > {MAX_AGE} are entered as {MAX_AGE}.")
                  )
                ),

                # No min or max, for the reason given at the age box above:
                # with lb selected MAX_WEIGHT stopped the box at 500 lb, which
                # is 227 kg, so a 250 kg patient (551 lb) could not be entered
                # although the program accepts 500 kg
                numericInput(
                  inputId = "weight",
                  label = "Weight",
                  value = defaultWeight
                ) |>
                  inputWithChoices(
                    c("kg" = UNIT_KG, "lb" = UNIT_LB),
                    inputId = "weightUnit",
                    selected = defaultWeightUnit
                  ),

                # Most models scale to the patient's fat-free mass rather than to
                # total body weight; see docs/weight-adjustment.md.
                fieldHelp(
                  checkboxInput(
                    inputId = "adjustToFFM",
                    label = "Adjust weight to fat-free mass",
                    value = TRUE
                  ),
                  # Says WHY first: Dennis Fisher (2026-10-08) found that the
                  # box did not explain why one would tick it.
                  paste(
                    "Why: drug clearance follows lean tissue, not fat. A 120 kg",
                    "patient does not clear drug 1.7 times as fast as a 70 kg",
                    "patient, because most of the extra weight is fat, so scaling",
                    "a model by total body weight overpredicts clearance in an",
                    "obese patient and suggests too much drug. Ticked (the",
                    "default), the models without a body-size covariate of their",
                    "own are scaled to the patient's fat-free mass, calculated",
                    "from weight, height, age and sex (Al-Sallami et al., Clin",
                    "Pharmacokinet 2015). Unticked,",
                    "each model scales as it was published. Doses entered per kg",
                    "always use total body weight. Models with their own size",
                    "covariate, such as propofol and remifentanil, are not",
                    "affected. The inhaled anesthetics' tissue groups follow",
                    "fat-free and fat mass when ticked, and weight, as GasMan",
                    "scales them, when unticked.",
                    "See Help: Scaling to fat-free mass."
                  ),
                  placement = "right"
                ),

                # No min or max here: the browser reads them in the box's
                # OWN unit, and the selector beside it may be inches, so a
                # centimetre bound becomes an inch bound.  That was harmless
                # while the lower bound was 10 (10 in is 25 cm); at 20 it
                # clamps a premature infant's 18 in up to 20 in, and the
                # simulation then runs on 50.8 cm rather than 45.7 (Devin's
                # review of PR 1304).  The range is the server's to enforce,
                # which it does in whichever unit is showing
                # (checkNumericCovariates(), covariateRangeMessage()).
                #
                # Weight and age carry the same unit-blind limits above, and
                # they are wrong in the same way: with lb selected the
                # weight box stops at 500 lb, which is 227 kg, not the 500
                # kg the server allows.  Left as they are, no ruling having
                # been made on them and nothing here having changed them.
                numericInput(
                  inputId = "height",
                  label = "Height",
                  value = defaultHeight
                ) |>
                  inputWithChoices(
                    c("in" = UNIT_INCH, "cm" = UNIT_CM),
                    inputId = "heightUnit",
                    selected = defaultHeightUnit
                  ),

                shinyWidgets::radioGroupButtons(
                  inputId = "sex", label = "Sex",
                  choiceNames = list(span(icon("mars"), "Male"), span(icon("venus"), "Female")),
                  choiceValues = SEX_VALUES,
                  justified = TRUE,
                  selected = defaultSex
                ),

                # Derived, not entered: the body surface area a per-m2 dose
                # uses and the BMI, from the weight and height above
                # (bodySizeSummary(), R/bsa-dosing.R; Shafer, 2026-11-23).
                div(
                  class = "info-note derived-body-size",
                  icon("calculator"),
                  uiOutput("bodySize", inline = TRUE)
                ),

                # Read only by the models whose source has a race or Hispanic
                # ethnicity term (R/race.R; Steven L. Shafer, 2026-11-29), so
                # each is shown only while such a drug is in the dose table.
                # "Not entered" is each model's own reference group.
                relevantField("race", fieldHelp(
                  selectInput(
                    inputId = "race",
                    label = "Race",
                    choices = RACE_LABELS,
                    selected = RACE_DEFAULT
                  ),
                  patientFieldTooltip("race"),
                  placement = "right"
                )),
                relevantField("ethnicity", fieldHelp(
                  selectInput(
                    inputId = "ethnicity",
                    label = "Hispanic or Latino",
                    choices = ETHNICITY_LABELS,
                    selected = ETHNICITY_DEFAULT
                  ),
                  patientFieldTooltip("ethnicity"),
                  placement = "right"
                )),

                # Read only by the models with a measured change in pregnancy
                # (R/pregnancy.R; the help's Pregnancy page lists them).
                # Offered for a woman of PREGNANCY_MIN_AGE to PREGNANCY_MAX_AGE
                # years, whatever unit the age is entered in; the server
                # applies the same rule (pregnancyPossible()), so a control
                # hidden by a change of age or sex leaves the flag off.
                relevantField("pregnant", conditionalPanel(
                  condition = sprintf(
                    "input.age && input.ageUnit && input.sex == 'female' && (input.age * input.ageUnit) >= %s && (input.age * input.ageUnit) < %s",
                    PREGNANCY_MIN_AGE, PREGNANCY_MAX_AGE
                  ),
                  fieldHelp(
                    shinyWidgets::radioGroupButtons(
                      inputId = "pregnant",
                      label = "Pregnant",
                      choiceNames = list(
                        span(icon("check"), "Yes"),
                        span(icon("xmark"), "No")
                      ),
                      choiceValues = c(TRUE, FALSE),
                      justified = TRUE,
                      selected = FALSE
                    ),
                    paste(
                      "Applies the pharmacokinetic changes of late pregnancy",
                      "(third trimester and term) to every drug whose change",
                      "has been measured, each from its own source, and the",
                      "50% rise in filtration to the renal models when the",
                      "creatinine is blank. Every other drug is unchanged;",
                      "each drug's Help page says what is known of it in",
                      "pregnancy."
                    ),
                    placement = "right"
                  )
                )),

                # Read only by the models of a drug given both for pulmonary
                # arterial hypertension and for something else (sildenafil,
                # tadalafil; R/pulmonaryHypertension.R), so shown only while
                # one is in the dose table (Steven L. Shafer, 2026-11-17).
                relevantField("pulmonaryHypertension", fieldHelp(
                  shinyWidgets::radioGroupButtons(
                    inputId = "pulmonaryHypertension",
                    label = "Pulmonary hypertension",
                    choiceNames = list(
                      span(icon("check"), "Yes"),
                      span(icon("xmark"), "No")
                    ),
                    choiceValues = c(TRUE, FALSE),
                    justified = TRUE,
                    selected = FALSE
                  ),
                  patientFieldTooltip("pulmonaryHypertension"),
                  placement = "right"
                )),

                # Read only by the models that fitted heart failure (ampicillin,
                # whose clearance it roughly halves; R/heartFailure.R), so shown
                # only while one is in the dose table (Steven L. Shafer,
                # 2026-12-31).
                relevantField("heartFailure", fieldHelp(
                  shinyWidgets::radioGroupButtons(
                    inputId = "heartFailure",
                    label = "Heart failure",
                    choiceNames = list(
                      span(icon("check"), "Yes"),
                      span(icon("xmark"), "No")
                    ),
                    choiceValues = c(TRUE, FALSE),
                    justified = TRUE,
                    selected = FALSE
                  ),
                  patientFieldTooltip("heartFailure"),
                  placement = "right"
                )),

                # Read only by the models with an infection term (R/infection.R;
                # Steven L. Shafer, 2026-11-18), so shown only while one is in
                # the dose table.
                relevantField("infection", fieldHelp(
                  selectInput(
                    inputId = "infection",
                    label = "Infection",
                    choices = INFECTION_LABELS,
                    selected = INFECTION_DEFAULT
                  ),
                  patientFieldTooltip("infection"),
                  placement = "right"
                )),

                # Each opioid's MEAC times 1, 1.5, 2 or 3
                # (OPIOID_TOLERANCE_FACTORS; recalculatePK()).
                relevantField("opioidTolerance", fieldHelp(
                  selectInput(
                    inputId = "opioidTolerance",
                    label = "Opioid tolerance",
                    c("None"            = "none",
                      "Mild"            = "mild",
                      "Somewhat"        = "somewhat",
                      "Highly tolerant" = "high"),
                    selected = OPIOID_TOLERANCE_DEFAULT
                  ),
                  paste(
                    "Multiplies each opioid's MEAC by 1 (none), 1.5 (mild),",
                    "2 (somewhat) or 3 (highly tolerant), so the % MEAC panel",
                    "and overlay, the propofol-opioid interaction and the",
                    "opioid-MAC interaction treat the opioid as less effective.",
                    "For an opioid with a MEAC, its shaded band and its time",
                    "until threshold rise by the same factor; one without a",
                    "MEAC (codeine, tramadol, buprenorphine) is unchanged, its",
                    "active metabolite is scaled."
                  ),
                  placement = "right"
                )),

                # The four pharmacogenetic fields and the serum creatinine
                # each carry a hover tip naming the drugs that read them,
                # built from the model signatures (R/patient-fields.R), so
                # the tips follow the code.
                #
                # Four categories, not three, and named the way the
                # genotyping laboratories report them.  Codeine is the first
                # drug whose kinetics read this, so it is no longer disabled.
                relevantField("cyp2d6", fieldHelp(
                  selectInput(
                    inputId = "cyp2d6",
                    label = "CYP 2D6",
                    c("Ultrarapid"   = CYP2D6_ULTRARAPID,
                      "Normal"       = CYP2D6_NORMAL,
                      "Intermediate" = CYP2D6_INTERMEDIATE,
                      "Poor"         = CYP2D6_POOR),
                    selected = CYP2D6_DEFAULT
                  ),
                  patientFieldTooltip("cyp2d6"),
                  placement = "right"
                )),

                # Read by escitalopram and citalopram, whose published
                # clearances differ by CYP2C19 phenotype.  The five CPIC terms.
                relevantField("cyp2c19", fieldHelp(
                  selectInput(
                    inputId = "cyp2c19",
                    label = "CYP 2C19",
                    c("Ultrarapid"   = CYP2C19_ULTRARAPID,
                      "Rapid"        = CYP2C19_RAPID,
                      "Normal"       = CYP2C19_NORMAL,
                      "Intermediate" = CYP2C19_INTERMEDIATE,
                      "Poor"         = CYP2C19_POOR),
                    selected = CYP2C19_DEFAULT
                  ),
                  patientFieldTooltip("cyp2c19"),
                  placement = "right"
                )),

                # Read by phenytoin, whose maximal elimination rate depends on
                # CYP2C9 diplotype, read by meloxicam and phenytoin (see
                # CYP2C9_VALUES in R/constants.R).  *1/*1 is the reference.
                relevantField("cyp2c9", fieldHelp(
                  selectInput(
                    inputId = "cyp2c9",
                    label = "CYP 2C9",
                    CYP2C9_VALUES,
                    selected = CYP2C9_DEFAULT
                  ),
                  patientFieldTooltip("cyp2c9"),
                  placement = "right"
                )),

                # Read by methadone, whose non-renal clearance of each
                # enantiomer depends on CYP2B6 (R/drugs_methadone.R).  The five
                # CPIC categories; "normal" (*1/*1) is the reference.
                relevantField("cyp2b6", fieldHelp(
                  selectInput(
                    inputId = "cyp2b6",
                    label = "CYP 2B6",
                    c("Ultrarapid"   = CYP2B6_ULTRARAPID,
                      "Rapid"        = CYP2B6_RAPID,
                      "Normal"       = CYP2B6_NORMAL,
                      "Intermediate" = CYP2B6_INTERMEDIATE,
                      "Poor"         = CYP2B6_POOR),
                    selected = CYP2B6_DEFAULT
                  ),
                  patientFieldTooltip("cyp2b6"),
                  placement = "right"
                )),

                # Read by the vitamin-K antagonists: the -1639G>A genotype sets
                # the sensitivity (the S-warfarin C50 / EC50).  GG is the
                # wild-type reference, but the field DEFAULTS to AA, the most
                # sensitive genotype (see VKORC1_DEFAULT in R/constants.R for
                # why, and for the ancestry distribution).
                relevantField("vkorc1", fieldHelp(
                  selectInput(
                    inputId = "vkorc1",
                    label = "VKORC1",
                    VKORC1_VALUES,
                    selected = VKORC1_DEFAULT
                  ),
                  patientFieldTooltip("vkorc1"),
                  placement = "right"
                )),

                # Read by the library warfarin: a C allele of rs2108622 lowers
                # the S-warfarin C50.  CC, the most sensitive genotype, is the
                # default (see CYP4F2_DEFAULT in R/constants.R for why).
                relevantField("cyp4f2", fieldHelp(
                  selectInput(
                    inputId = "cyp4f2",
                    label = "CYP4F2",
                    CYP4F2_VALUES,
                    selected = CYP4F2_DEFAULT
                  ),
                  patientFieldTooltip("cyp4f2"),
                  placement = "right"
                )),

                # Read only by the osmotic agents (mannitol), which plot the
                # serum osmolality they produce on top of this baseline.
                relevantField("osmolality", fieldHelp(
                  numericInput(
                    inputId = "osmolality",
                    label = "Baseline serum osmolality (mOsm/kg)",
                    value = OSMOLALITY_DEFAULT,
                    min = MIN_OSMOLALITY,
                    max = MAX_OSMOLALITY,
                    step = 1
                  ),
                  paste(
                    "The patient's measured serum osmolality before any",
                    "mannitol. Mannitol is plotted as the predicted serum",
                    "osmolality: this baseline plus the rise mannitol causes."
                  ),
                  placement = "right"
                )),

                # Read only by the models that name `creatinine` in their
                # signature (the hover tip and the help's Cautions page list
                # them, and tests keep both complete).  Blank means an assumed
                # normal creatinine for the patient's age and sex; see
                # R/renalFunction.R.
                relevantField("creatinine", fieldHelp(
                  blankableNumericInput(
                    inputId = "creatinine",
                    label = "Serum creatinine (mg/dL)",
                    value = NA,
                    min = MIN_CREATININE,
                    max = MAX_CREATININE,
                    step = 0.1
                  ),
                  patientFieldTooltip("creatinine"),
                  placement = "right"
                )),

                # Read only by the neonatal models that name `gestationalAge`
                # (dobutamineNeonatal), whose clearance matures with
                # postmenstrual age, the gestational age at birth plus the
                # postnatal age.  Blank means a term birth (40 weeks).
                relevantField("gestationalAge", fieldHelp(
                  blankableNumericInput(
                    inputId = "gestationalAge",
                    label = "Gestational age at birth (weeks)",
                    value = NA,
                    min = MIN_GESTATIONAL_AGE,
                    max = MAX_GESTATIONAL_AGE,
                    step = 0.5
                  ),
                  patientFieldTooltip("gestationalAge"),
                  placement = "right"
                )),

                # Read only by the models that name `albumin` (methotrexate,
                # methotrexatePediatric, docetaxel).  Blank means each model's own
                # reference albumin.
                relevantField("albumin", fieldHelp(
                  blankableNumericInput(
                    inputId = "albumin",
                    label = "Serum albumin (g/dL)",
                    value = NA,
                    min = MIN_ALBUMIN,
                    max = MAX_ALBUMIN,
                    step = 0.1
                  ),
                  patientFieldTooltip("albumin"),
                  placement = "right"
                )),

                # Read only by the models that name `ast` (epirubicin).  Blank
                # means each model's own reference AST.
                relevantField("ast", fieldHelp(
                  blankableNumericInput(
                    inputId = "ast",
                    label = "Serum AST (U/L)",
                    value = NA,
                    min = MIN_AST,
                    max = MAX_AST,
                    step = 1
                  ),
                  patientFieldTooltip("ast"),
                  placement = "right"
                )),

                # The patient's own clotting-factor activity, one field per
                # factor, each read only by the concentrates that name it
                # (R/factorBaselines.R).  Blank means the model's source
                # population's baseline.
                factorBaselineInputs()
              ),

              bslib::accordion_panel(
                "Graph Options",
                icon = icon("sliders"),
                # The units used outside the United States
                # (R/internationalUnits.R; Shafer, 2026-12-16).  A display
                # option: it changes what the plot, the hovers, the gas panels
                # and the fields that ask for a laboratory value are labelled
                # in, and nothing the engines compute.
                fieldHelp(
                  checkboxInput(
                    inputId = INTERNATIONAL_UNITS_INPUT,
                    label = INTERNATIONAL_UNITS_LABEL,
                    value = FALSE
                  ),
                  paste(
                    "Show the units most of the world uses instead of the",
                    "United States': partial pressures in kPa rather than",
                    "mmHg, so a carbon dioxide of 40 mmHg reads 5.3 kPa;",
                    "concentrations as mg/L and \u00b5g/L, which are the same",
                    "numbers as mcg/mL and ng/mL; serum creatinine in",
                    "\u00b5mol/L, albumin and haemoglobin in g/L; and, for a",
                    "drug whose concentration is reported in molar units,",
                    "\u00b5mol/L or nmol/L. It changes only what is shown and",
                    "what a field asks you to type: no model, parameter or",
                    "simulation changes. Help: Units."
                  ),
                  placement = "right"
                ),
                selectInput("typical", "Show typical", c("<none>" = "none", "Mid", "Range"), selected = "Range"),
                selectInput("normalization", "Normalize to", c("<none>" = NORMALIZE_NONE, "Peak plasma", "Peak effect site")),
                lineTypeSelector(
                  inputId = "plasmaLinetype",
                  label = "Plasma line",
                  selected = "blank"
                ),
                lineTypeSelector(
                  inputId = "effectsiteLinetype",
                  label = "Effect site line",
                  selected = "solid"
                ),
                # The same line type for both draws two curves that cannot be
                # told apart (Dennis Fisher, 2026-10-08).  Said, not refused:
                # under normalization one of them is blanked anyway, and both
                # blank is a deliberate request for an empty plot
                # (simulationPlot()).
                conditionalPanel(
                  condition = paste(
                    "input.normalization === 'none' &&",
                    "input.plasmaLinetype === input.effectsiteLinetype &&",
                    "input.plasmaLinetype !== 'blank'"
                  ),
                  div(
                    id = "linetype-same-note",
                    class = "info-note",
                    icon("circle-info"),
                    LINETYPE_SAME_MESSAGE
                  )
                ),
                sliderInput("yaxisHeight", "Y axis height", MIN_YAXIS_HEIGHT, MAX_YAXIS_HEIGHT, 200, ticks = FALSE),
                conditionalPanel(
                  condition = "input.normalization === 'none'",
                  # The threshold is defined where the box is (Dennis Fisher,
                  # 2026-10-08: "Threshold is not defined"); the full account
                  # is inst/app-help/models/recovery.md.
                  fieldHelp(
                    checkboxInput(
                      "showThreshold",
                      "Time until threshold",
                      value = FALSE
                    ),
                    paste(
                      "For each drug, how long its concentration would take to",
                      "fall to the drug's threshold if all delivery stopped at",
                      "that moment, drawn as a thin black line read against the",
                      "labels at the panel's right-hand edge. The threshold is a",
                      "concentration set for each drug: the MEAC for an opioid,",
                      "1 mcg/mL for propofol and rocuronium, a tenth of the",
                      "age-adjusted MAC for a volatile agent, for an antibiotic the",
                      "level at which free drug equals the MIC of its main organism,",
                      "and for many other drugs the lower end of the typical range.",
                      "It is timed on the effect site where the model has one, on",
                      "plasma otherwise. A drug with no threshold has no line.",
                      "See or change the thresholds under Settings > Drug",
                      "Thresholds; Help: Time until threshold explains them."
                    ),
                    placement = "right"
                  ),
                  # Each opioid's % MEAC on its own panel, on one scale shared
                  # by all of them, read at the right-hand edge where the time
                  # until threshold's labels go; ticking either unticks the
                  # other (R/meacOverlay.R).
                  relevantField("showMEAC", fieldHelp(
                    checkboxInput(
                      "showMEAC",
                      "% MEAC on opioid panels",
                      value = FALSE
                    ),
                    paste(
                      "Draw each opioid's effect-site concentration as a",
                      "percentage of its MEAC on that opioid's panel, read at",
                      "the right-hand edge. One scale is shared by every opioid",
                      "panel, set by the highest % MEAC any of them reaches, so",
                      "the line that rises highest is the opioid carrying the",
                      "analgesia. Cannot be shown with Time until threshold."
                    ),
                    placement = "right"
                  )),
                  # V2 and V3 (an inhaled agent's muscle and fat groups) and
                  # the depot of an absorbed dose, each a panel of its own
                  # directly under the drug's (R/compartments.R).
                  fieldHelp(
                    checkboxInput(
                      "showCompartments",
                      "Peripheral compartments",
                      value = FALSE
                    ),
                    paste(
                      "Under each drug's panel, which is the plasma (V1), draw",
                      "the concentrations in its peripheral compartments, V2",
                      "and V3, or for an inhaled agent the muscle (MRG) and fat",
                      "(FG) groups, and, for a dose given by mouth, under the",
                      "tongue, intramuscularly, intranasally, subcutaneously or",
                      "by tissue injection, the amount still in the depot."
                    ),
                    placement = "right"
                  ),
                  # A panel under each drug that loses its effect over time,
                  # from 100% down (R/pdAdaptation.R); shown only while such
                  # a drug is drawn (relevantFields()).
                  relevantField("showAdaptation", fieldHelp(
                    checkboxInput(
                      "showAdaptation",
                      "Tolerance and tachyphylaxis",
                      value = FALSE
                    ),
                    paste(
                      "Under each drug whose effect fades with continued",
                      "exposure, draw what is left of its potency (or, for",
                      "an attenuation, its effect) compared with a",
                      "drug-naive patient. The concentration is unchanged;",
                      "like wind chill, the drug works as though it were",
                      "lower. Only drugs with a published model are drawn."
                    ),
                    placement = "right"
                  )),
                  # The arterial pH of a ventilated run (gasBloodGasEntries();
                  # Shafer, 2026-11-28).  Until 2026-12-04 it added the oxygen
                  # saturation too, which is now always drawn (SpO2)
                  relevantField("showBloodGases", fieldHelp(
                    checkboxInput(
                      "showBloodGases",
                      "Arterial pH",
                      value = FALSE
                    ),
                    paste(
                      "Add a panel to a ventilated patient's plot, under the",
                      "carbon dioxide panel that is always drawn: the arterial",
                      "pH. It follows the ventilation, the fresh gas flow and",
                      "the Physiology settings (metabolism, respiratory",
                      "quotient, bicarbonate, shunt, haemoglobin, temperature).",
                      "SpO2 has a panel of its own whenever oxygen is drawn."
                    ),
                    placement = "right"
                  )),
                  # The pH-stat display, shown only while the temperature is
                  # off 37 C (app_server()); it asks before it turns on
                  shinyjs::hidden(div(id = "field_phStat", fieldHelp(
                    checkboxInput("phStat", "pH-stat display", value = FALSE),
                    paste(
                      "Show the arterial carbon dioxide, pH and oxygen tension",
                      "corrected to the patient's temperature, in place of the",
                      "values a blood gas machine reads at 37 \u00b0C",
                      "(alpha-stat, which is recommended). It changes only",
                      "what is shown."
                    ),
                    placement = "right"
                  ))),
                  # A panel under each drug with a published concentration-
                  # effect model, 0 to 100% of its maximal effect
                  # (R/pdEffect.R); shown only while such a drug is drawn.
                  relevantField("showEffect", fieldHelp(
                    checkboxInput(
                      "showEffect",
                      "% effect",
                      value = FALSE
                    ),
                    paste(
                      "Under each drug with a published concentration-effect",
                      "model, draw its effect as a percentage of the maximal",
                      "effect, 0 to 100%, so the plot does not depend on the",
                      "patient's baseline. Only drugs with a published model",
                      "are drawn."
                    ),
                    placement = "right"
                  )),
                  # The share of patients like this one who are at or above the
                  # drug's threshold (R/targetAttainment.R); shown only while a
                  # drug whose published variability has been read is drawn.
                  relevantField("showTargetAttainment", fieldHelp(
                    checkboxInput(
                      "showTargetAttainment",
                      "Probability of target attainment",
                      value = FALSE
                    ),
                    paste(
                      "Under each drug whose published between-patient",
                      "variability has been read in its source, draw the share",
                      "of patients like this one whose concentration is at or",
                      "above the drug's own threshold, and say above the plot",
                      "when a redose is needed to hold",
                      paste0(round(100 * TARGET_ATTAINMENT_PROBABILITY), "%."),
                      "It samples the model once per patient, so it takes a",
                      "few seconds to draw."
                    ),
                    placement = "right"
                  ))
                ),
                conditionalPanel(
                  condition = sprintf("!(input.showThreshold || input.showMEAC || output.adaptationDrawn || output.effectDrawn || output.targetAttainmentDrawn || input.addedPlots.includes('%s') || input.addedPlots.includes('%s'))", PLOT_ID_EVENTS, PLOT_ID_INTERACTION),
                  checkboxInput(
                    inputId = "logY",
                    label = "Log Y axis",
                    value = FALSE
                  )
                ),
                # Opioids lower MAC.  When ticked, the MAC series is reported in
                # multiples of the opioid-reduced MAC; see R/opioidMacInteraction.R.
                relevantField("opioidMacInteraction", checkboxInput(
                  inputId = "opioidMacInteraction",
                  label = "Include opioid - MAC interaction",
                  value = FALSE
                )),
                # Buprenorphine / opioid-receptor interaction: one physical
                # occupancy drives ventilation and analgesia; see
                # R/opioidReceptorInteraction.R.  Shown only while a mu partial
                # agonist or antagonist (buprenorphine, naloxone) is drawn.
                relevantField(OPIOID_RECEPTOR_INPUT, fieldHelp(
                  checkboxInput(
                    inputId = OPIOID_RECEPTOR_INPUT,
                    label = "Buprenorphine / opioid-receptor interaction",
                    value = FALSE
                  ),
                  paste(
                    "With buprenorphine or an opioid antagonist in the table,",
                    "add panels for physical mu-receptor occupancy (competition",
                    "and blockade), ventilatory depression (with buprenorphine's",
                    "ceiling) and analgesia in MEAC-equivalents, and an",
                    "available-drive line on the % MEAC panel."
                  ),
                  placement = "right"
                )),
                # PROTOTYPE sliders (Shafer, 2026-11-20): the two inter-patient
                # axes the source papers' random effects identify.  Sensitivity
                # is a continuous theta offset on the receptor panels (one
                # physical occupancy, so the same axis as tolerance); onset/
                # offset multiplies buprenorphine's biophase tPeak (ke0).
                relevantField(OPIOID_SENSITIVITY_INPUT, fieldHelp(
                  sliderInput(
                    inputId = OPIOID_SENSITIVITY_INPUT,
                    label = "Opioid sensitivity (more <-> less)",
                    min = OPIOID_SENSITIVITY_MIN, max = OPIOID_SENSITIVITY_MAX,
                    value = OPIOID_SENSITIVITY_DEFAULT, step = 0.1
                  ),
                  paste(
                    "Shifts where the patient sits on the occupancy-response",
                    "axis: left = more sensitive (potency up), right = less",
                    "sensitive / more tolerant. +/-1 is about x/divide 3 in",
                    "potency, the span of the naive-to-chronic shift and the",
                    "fitted between-patient variability. Moves the receptor",
                    "panels on the same axis as Opioid tolerance."
                  ),
                  placement = "right"
                )),
                relevantField(BUPRENORPHINE_OFFSET_INPUT, fieldHelp(
                  sliderInput(
                    inputId = BUPRENORPHINE_OFFSET_INPUT,
                    label = "Buprenorphine onset/offset (faster <-> slower)",
                    min = BUPRENORPHINE_OFFSET_MIN, max = BUPRENORPHINE_OFFSET_MAX,
                    value = BUPRENORPHINE_OFFSET_DEFAULT, step = 0.1
                  ),
                  paste(
                    "Scales buprenorphine's biophase equilibration (tPeak/ke0),",
                    "the rate-limiting step for its slow onset AND offset",
                    "(Yassen 2006/2007: brain distribution, not receptor",
                    "dissociation). >1 slower, <1 faster; the fitted ke0",
                    "variability is about 50-85%. Changes every buprenorphine",
                    "panel, not only the interaction panels."
                  ),
                  placement = "right"
                )),
                # The Schnider propofol and Minto remifentanil models, the
                # models in most TCI pumps, run beside the library's Eleveld
                # models and drawn as a second line in the same panels
                # (R/alternativeModels.R).  The server enables the box while
                # propofol or remifentanil is in the dose table.
                relevantField("mintoSchnider", fieldHelp(
                  checkboxInput(
                    inputId = "mintoSchnider",
                    label = ALTERNATIVE_MODELS_LABEL,
                    value = FALSE
                  ) |>
                    shinyjs::disabled(),
                  paste(
                    "Also run the Schnider (1998) propofol and Minto (1997)",
                    "remifentanil models, the models in most TCI pumps, and",
                    "draw them beside the Eleveld curves as a second line in",
                    "the drug's panel. Under a target-controlled infusion the",
                    "second model drives a pump of its own, drawn as a second",
                    "line in the TCI rate panel. Time until threshold stays on",
                    "the Eleveld model. Available when propofol or remifentanil",
                    "is in the dose table."
                  ),
                  placement = "right"
                )),
                # The Hamberg (2007) warfarin genotype model runs beside the
                # library's (Xue) model as a second INR line in warfarin's
                # panel (R/alternativeModels.R).  The server enables the box
                # while warfarin is in the dose table.
                relevantField("hamberg", fieldHelp(
                  checkboxInput(
                    inputId = "hamberg",
                    label = COMPANION_MODEL_GROUPS$hamberg$label,
                    value = FALSE
                  ) |>
                    shinyjs::disabled(),
                  paste(
                    "Also run the Hamberg (2007) warfarin model, built to show",
                    "how age, CYP2C9 and VKORC1 genotype shape the INR, and",
                    "draw it beside the library's INR curve as a second line.",
                    "Set the CYP2C9 and VKORC1 fields in the Patient Profile.",
                    "A research and teaching model, not dosing guidance.",
                    "Available when warfarin is in the dose table."
                  ),
                  placement = "right"
                )),
                # The pharmacokinetic interactions among the antiseizure drugs
                # (R/antiseizureInteractions.R): induction, inhibition and
                # carbamazepine's autoinduction.  The server enables the box
                # while the dose table holds an interacting pair, or
                # carbamazepine.
                relevantField(ASM_INTERACTIONS_INPUT, fieldHelp(
                  checkboxInput(
                    inputId = ASM_INTERACTIONS_INPUT,
                    label = "Include antiseizure drug interactions",
                    # Checked by default (Steven L. Shafer, 2026-10-28): the box
                    # starts disabled and has no effect until the dose table
                    # holds an interacting pair, at which point the server
                    # enables it and the interactions apply without the user
                    # having to find and tick this option.
                    value = TRUE
                  ) |>
                    shinyjs::disabled(),
                  paste(
                    "Apply the pharmacokinetic interactions among the",
                    "antiseizure drugs: enzyme induction by carbamazepine,",
                    "phenytoin and phenobarbital (which builds and fades over",
                    "about two weeks), inhibition by valproate, carbamazepine's",
                    "induction of its own metabolism, and valproate's",
                    "displacement of phenytoin. Each drug changed is drawn",
                    "beside its own curve without interactions. Available when",
                    "the dose table holds an interacting pair, or carbamazepine."
                  ),
                  placement = "right"
                )),
                # Formerly a panel of its own (moved here 2026-10-28).  The
                # server hides the MEAC choice unless an opioid is dosed and
                # the Interaction choice unless propofol and an opioid are.
                checkboxGroupInput(
                  inputId = "addedPlots",
                  label = "Additional plots",
                  choices = c(PLOT_ID_MEAC, PLOT_ID_INTERACTION, PLOT_ID_EVENTS)
                )
              ),

              # The physiology sliders (R/physiology.R): liver, renal,
              # cardiac output and GI absorption, as multiples of normal.
              physiologyPanel(),

              # The time settings, with the length of the plot (Max time).
              # The header reads the units and display out while the panel is
              # closed: "Time (hours, Actual time)".
              bslib::accordion_panel(
                span(
                  "Time",
                  textOutput("timeSummary", inline = TRUE) |>
                    htmltools::tagAppendAttributes(class = "small text-muted")
                ),
                value = "time",
                icon = icon("clock"),

                # Time units: what a number typed in the dose table means, and
                # the unit of the time axis.  Changing it converts the dose
                # table (R/utils-time.R).  Actual (clock) time is offered for
                # minutes and hours only.
                selectizeInput(
                  "timeUnits",
                  "Time units",
                  stats::setNames(names(TIME_UNITS), tools::toTitleCase(names(TIME_UNITS))),
                  selected = timeUnit0,
                  options = list(dropdownParent = "body")
                ),
                # The window plotted: how far the simulation runs (Max time)
                # and where the axis starts (Min time).  Both hold minutes,
                # shown in the Time units by app.js; the server resets their
                # range and step when the unit changes (syncTimeSliders()).
                sliderInput(
                  inputId = "maximum",
                  label = "Max time",
                  min = slider0$step,
                  max = slider0$max,
                  value = maximum0,
                  step = slider0$step,
                  ticks = FALSE
                ),
                sliderInput(
                  inputId = "minimum",
                  label = "Min time",
                  min = slider0$min,
                  max = slider0$max,
                  value = minimum0,
                  step = slider0$step,
                  ticks = FALSE
                ),
                selectizeInput(
                  "timeMode",
                  "Time Display",
                  timeModeChoices(timeUnit0),
                  selected = TIME_MODE_DEFAULT,
                  options = list(dropdownParent = "body")
                ),
                conditionalPanel(
                  sprintf(
                    "input.timeMode == 'clock' && %s.indexOf(input.timeUnits) >= 0",
                    jsonlite::toJSON(CLOCK_TIME_UNITS)
                  ),
                  textInput("referenceTime", "Procedure start", placeholder = "HH:MM")
                )
              ),

              # The dose table's options, so the table's own sidebar holds
              # nothing but the table.
              bslib::accordion_panel(
                "Dose table",
                icon = icon("syringe"),
                # Opt-in for the drug-of-abuse research models (off by
                # default); when on, they are offered in the dose table and
                # the Add a dose dialog, with their names shown in red.
                fieldHelp(
                  checkboxInput(
                    "showIllicitDrugs",
                    "Show illicit drugs",
                    value = FALSE
                  ),
                  paste(
                    "Show evidence-labelled research models of drugs of",
                    "abuse (for example cocaine or psilocybin). Off by default. These",
                    "are plasma-exposure estimates for research, not dosing",
                    "advice or safety thresholds."
                  ),
                  placement = "right"
                ),
                actionLink("setTarget", "Suggest Dosing")
              ),

              # Measured concentrations individualize the drugs'
              # pharmacokinetics (R/bayesian.R, R/bayesian-server.R): the
              # maximum a posteriori estimate of each measured drug's
              # clearance and volume.  A complete row updates the drug as it
              # is entered.
              bslib::accordion_panel(
                "Therapeutic Drug Monitoring",
                value = "bayes",
                icon = icon("vial"),
                tags$p(
                  class = "small text-muted mb-2",
                  "Enter measured concentrations to adjust each drug's clearance and volume to",
                  "the patient (maximum a posteriori Bayesian estimate). The model's own curve",
                  "stays on the plot, lighter, as \"(population)\".",
                  tags$a(href = "#", `data-help-page` = "models/bayesian", "More...")
                ),
                uiOutput("bayesTableUI"),
                # One between-patient variability for each factor the update
                # estimates (R/bayesian.R).  The clearance's keeps the input
                # ID the single slider had, so a link made before the split
                # still reads (bayesVolumeFromLink(), R/bayesian-server.R).
                fieldHelp(
                  sliderInput(
                    "bayesPKVariability",
                    "Between-patient variability, clearance (CV %)",
                    min = BAYES_PK_VARIABILITY_MIN,
                    max = BAYES_PK_VARIABILITY_MAX,
                    value = BAYES_PK_VARIABILITY_DEFAULT,
                    step = BAYES_PK_VARIABILITY_STEP,
                    post = "%",
                    ticks = FALSE
                  ),
                  paste(
                    "How far this patient's clearance may be from the model's typical patient:",
                    "the coefficient of variation of a log-normal distribution, so 0.5 and 2",
                    "times the model are equally likely. Larger lets the measurements move",
                    "the clearance further."
                  ),
                  placement = "right"
                ),
                fieldHelp(
                  sliderInput(
                    "bayesVolumeVariability",
                    "Between-patient variability, volume (CV %)",
                    min = BAYES_VOLUME_VARIABILITY_MIN,
                    max = BAYES_VOLUME_VARIABILITY_MAX,
                    value = BAYES_VOLUME_VARIABILITY_DEFAULT,
                    step = BAYES_VOLUME_VARIABILITY_STEP,
                    post = "%",
                    ticks = FALSE
                  ),
                  paste(
                    "How far this patient's volumes may be from the model's typical patient.",
                    "The volume factor moves every volume and the clearances between compartments together.",
                    "Log-normal, as the clearance's. Larger lets the measurements move the volume further."
                  ),
                  placement = "right"
                ),
                fieldHelp(
                  sliderInput(
                    "bayesResidualVariability",
                    "Within-patient variability (CV %)",
                    min = BAYES_RESIDUAL_VARIABILITY_MIN,
                    max = BAYES_RESIDUAL_VARIABILITY_MAX,
                    value = BAYES_RESIDUAL_VARIABILITY_DEFAULT,
                    step = BAYES_RESIDUAL_VARIABILITY_STEP,
                    post = "%",
                    ticks = FALSE
                  ),
                  paste(
                    "How far a measurement may be from this patient's own predicted concentration (the residual):",
                    "the assay, and errors in the recorded dose and sample times and in the model.",
                    "Log-normal, as the between-patient variabilities. Larger trusts each measurement less."
                  ),
                  placement = "right"
                ),
                uiOutput("bayesSummary"),
                # A dose schedule for the patient the update fitted
                # (R/tdm-schedule.R, docs/tdm-dose-schedule.md)
                tags$div(
                  class = "mb-2",
                  actionButton("tdmScheduleOpen", "Suggest a schedule...",
                               class = "btn-sm btn-outline-primary")
                ),
                actionLink("bayesClear", "Clear measurements")
              ),

              # The simulation as files: each downloaded on its own, or all
              # three emailed (R/sendSlide.R writes them; app_server()'s
              # exportDownload() and the email observer send them).  Named
              # Email Slide until 2026-11-15, when it only emailed.
              bslib::accordion_panel(
                "Export",
                value = "export",
                icon = icon("file-export"),
                tags$h6("Download", class = "mb-2"),
                div(
                  class = "d-grid gap-2 mb-3",
                  downloadButton("exportPowerPoint", "PowerPoint (.pptx)",
                                 icon = icon("file-powerpoint"), class = "btn-outline-primary btn-sm text-start"),
                  downloadButton("exportSpreadsheet", "Spreadsheet (.xlsx)",
                                 icon = icon("file-excel"), class = "btn-outline-primary btn-sm text-start"),
                  downloadButton("exportImage", "Image (.png)",
                                 icon = icon("file-image"), class = "btn-outline-primary btn-sm text-start")
                ),
                # The case in GasEngineR, the real-time gas simulator
                # (R/gasEngineLink.R): this page's own query string, which
                # is its bookmark, carried to GasEngineR's address
                # (app.js), shown where config.yml names that address
                if (gasEngineUrlAccepted(config$gas_engine_url)) {
                  tagList(
                    tags$h6("GasEngineR", class = "mb-2"),
                    div(
                      class = "d-grid gap-2 mb-1",
                      tags$a(id = "gasEngineLink", href = config$gas_engine_url, target = "_blank",
                             rel = "noopener", `data-base` = config$gas_engine_url,
                             class = "btn btn-outline-primary btn-sm text-start",
                             icon("lungs"), "Continue in GasEngineR")
                    ),
                    p(class = "small text-muted mb-3",
                      "The patient, the gases and the physiology events, run live on an anesthesia machine.")
                  )
                },
                tags$h6("Email", class = "mb-2"),
                if (!emailAvailable(config)) {
                  div(
                    class = "info-note mt-0",
                    icon("circle-info"),
                    EMAIL_UNAVAILABLE_MESSAGE
                  )
                } else {
                  tagList(
                    tags$p(class = "micro text-muted mb-2",
                           "All three files, with a link that reopens this simulation."),
                    # No comment box (Steven L. Shafer, 2026-12-30): whatever
                    # was typed there was sent, from stanpumpR's own
                    # account, in the body of the email, so it was a way to
                    # make stanpumpR mail a patient's identity to anybody.
                    # See generateBodyText() in R/sendSlide.R; do not add a
                    # free-text field to this form.
                    textInput("recipient", NULL, "", placeholder = "Enter email address"),
                    actionButton("sendSlide", "Send", icon = icon("envelope"), class = "btn-primary")
                  )
                }
              )
            )
          ),

          # The plot, with the dose table in a sidebar at its right that its
          # arrow collapses (open on a desktop, closed on a phone), so the plot
          # can have the whole width once the doses are in.  That sidebar holds
          # the table and its Apply, Undo and Redo buttons and nothing else:
          # the time settings and the table's options are panels of the left
          # sidebar.  The table fills the sidebar's height and scrolls inside
          # it (.dose-sidebar in app.css).
          bslib::layout_sidebar(
            fillable = TRUE,
            border = FALSE,
            padding = 0,
            sidebar = bslib::sidebar(
              position = "right",
              # The dose grid's columns are fitted to it (grids.css)
              width = 450,
              open = "desktop",
              class = "dose-sidebar",
              title = span(
                icon("syringe"), "Doses",
                # "(times in days)": the unit of the times in the table
                textOutput("doseTimeUnits", inline = TRUE) |>
                  htmltools::tagAppendAttributes(class = "small text-muted")
              ),

              # the dose grid (R/dose-grid.R, inst/www/dose-grid.js)
              doseGridInput("doseGrid", applyButton = "dosetable_apply"),

              div(
                class = "d-grid mt-2",
                style = "grid-template-columns: 1fr auto auto; gap: 0.25rem",
                actionButton("dosetable_apply", "Apply Changes", icon = icon("circle-check"), class = "btn-primary my-0 btn-lg"),
                actionButton("dosetable_undo", NULL, icon = icon("undo"), title = "Undo", class = "my-0 btn-lg btn-outline-primary"),
                actionButton("dosetable_redo", NULL, icon = icon("redo"), title = "Redo", class = "my-0 btn-lg btn-outline-primary")
              )
            ),

            bslib::card(
              id = "plotContainer",
              class = "overflow-hidden",
              uiOutput("hypoxiaNotice"),
              plotOutput(
                outputId = "PlotSimulation",
                width = "100%",
                height = "auto",
                click = clickOpts("plot_click"),
                dblclick = dblclickOpts("plot_dblclick"),
                hover = hoverOpts(
                  id = "plot_hover",
                  delay = 500,
                  delayType = "debounce",
                  clip = FALSE,
                  nullOutside = FALSE
                )
              ) |>
                shinycssloaders::withSpinner(hide.ui = FALSE) |>
                bslib::as_fill_carrier(),  # TODO this is a temporary hack until shinycssloaders v > 1.1.0 is released
              uiOutput("hover_info"),

              # The footer is the plot's lower-left corner: the Add new drug
              # button opens the Add a dose dialog for a drug not yet in the
              # table (input$addNewDrug observer in app_server.R), so a drug
              # can be added without going back to the dose table; the hint
              # text follows it (.plot-footer in app.css).
              bslib::card_footer(
                class = "plot-footer small text-muted",
                actionButton(
                  "addNewDrug", "Add new drug",
                  icon = icon("plus"),
                  class = "btn-sm btn-outline-primary"
                ),
                # The Visualizer, for the plotted drugs it can draw (none: no
                # button; one: a button; several: a list that drops up).
                uiOutput("viewerButtonUI", inline = TRUE),
                span("Hover for precise concentration. Click to add new dose. Double click to edit or delete a drug's doses."),
                # The build the figures above were drawn by (stanpumpRBuild()),
                # so a screenshot a user sends with a problem names the code
                # that drew it.  It is the same label the Source link carries
                # as a tooltip, and the same one withBuildStamp() prints on
                # the exported PNG and on every PowerPoint slide.  It does not
                # name the CASE: the patient and dose table travel in the
                # bookmark link, which is what reproduces a report exactly.
                span(stanpumpRBuild()$label, class = "build-stamp")
              )
            )
          ),

          bslib::accordion(
            open = FALSE,
            bslib::accordion_panel(
              "References",
              icon = icon("book"),
              uiOutput("drug_references", class = "small")
            )
          ),

          bslib::accordion(
            id = "debug_area",
            open = FALSE,
            bslib::accordion_panel(
              "Debug Section",
              icon = icon("terminal"),
              bslib::layout_columns(
                div(
                  div("Log", class = "debug_section_head"),
                  div(
                    "Debug level", nbsp,
                    selectInput("debug_level", NULL, width = 100, selectize = FALSE,
                                choices = c("Normal" = DEBUG_LEVEL_NORMAL,
                                            "Verbose" = DEBUG_LEVEL_VERBOSE)) |>
                      inlineUI()
                  ),
                  verbatimTextOutput("logContent")
                ),
                div(
                  div("Profiler", class = "debug_section_head"),
                  div(
                    "Only show functions taking longer than", nbsp,
                    numericInput("profiler_threshold", NULL, min = 0, max = 1000,
                                 value = 100, width = 40, updateOn = "blur") |>
                      inlineUI() |>
                      attachClass("no-spinners"),
                    nbsp, "milliseconds"
                  ),
                  verbatimTextOutput("profiling")
                )
              )
            )
          ) |> shinyjs::hidden()
        )
      ),

      # GasEngineR, the real-time gas simulator, beside the Simulator in a
      # tab of its own (Steven L. Shafer, 2026-12-08: "add a link to
      # GasEngineR.io in the top line, next to simulator"): the address
      # config.yml names (gas_engine_url, the production deploy's
      # GASENGINE_URL), the same the Export panel's link carries the case
      # to, and no link where there is none (NULL, which page_navbar()
      # leaves out).
      gasEngineNavItem(config$gas_engine_url),

      # Single Paper Review: one manuscript reviewed by Claude and checked in
      # stanpumpR.  See R/paper-review-app.R and docs/paper-review.md.
      paperReviewNavPanel(),

      # The help: pages in inst/app-help plus pages generated from the drug library
      # and the teaching scenarios.  See R/help-content.R.
      helpNavPanel(),

      bslib::nav_spacer(),
      bslib::nav_menu(
        "Settings",
        icon = icon("gear"),
        bslib::nav_item(
          actionLink(
            "editDrugs",
            "Drug Library",
            icon = icon("fas fa-capsules")
          )
        ),
        bslib::nav_item(
          actionLink(
            "editThresholds",
            "Drug Thresholds",
            icon = icon("fas fa-bullseye")
          )
        )
      ),
      bslib::nav_item(
        tags$a(
          icon("github"),
          "Source",
          href = config$source_link,
          target = "_blank",
          rel = "noopener noreferrer",
          # The installed version and commit, as a tooltip (stanpumpRBuild())
          title = stanpumpRBuild()$label
        )
      ),

      # The audit's button that ends the session on purpose (R/self-test.R),
      # or NULL -- which page_navbar() leaves out -- on every deployment that
      # has not asked for it, production included.
      selfTestNavItem(config)
    )
  }

  # A bookmark link is untrusted input (R/bookmark-restore.R).  Each input
  # restores itself (shiny::restoreInput()) as the page is built, and a value
  # no control takes -- a list or a vector where a checkbox, a choice or a
  # number goes -- stopped the build: the link was answered with Shiny's bare
  # HTTP 500.  Carbon's UI audit of 2026-11-14 (F5) found Max time and Min
  # time; every checkbox, several choices and the email boxes did the same.
  # Such a link is answered with a page that says so and links to the app
  # without it.  Only a request that restores a bookmark is caught: an error
  # building the plain page is a fault in this code, and is not disguised.
  function(request) {
    if (!isBookmarkQuery(request$QUERY_STRING)) return(withoutFormRestore(page(request)))
    tryCatch({
      if (!restoredTextReadable(BOOKMARK_TEXT_INPUTS)) stop("unreadable text input")
      withoutFormRestore(page(request))
    }, error = function(e) unreadableLinkResponse())
  }
}

# The browser's own restore of form fields is turned off on every control.
# On Back or Forward the browser puts back the values its controls held when
# the page was left, matched to the controls by their order in the page; but
# selectize rebuilds every select and Shiny adds and removes controls as it
# runs, so the values landed on the wrong controls: after following a help
# page's link out of the app and pressing Back, the Time Display came back as
# Actual time and the Procedure start as "0", and the plot was replaced by a
# clock-time error (Devin's browser QA of PR 1043, 2026-11-29, reproduced in
# headless Chromium).  The page is rebuilt from its address instead, which
# is the bookmark of what was shown, as it is when the link is opened afresh.
# autocomplete = "off" is what tells the browser not to restore a control.
withoutFormRestore <- function(ui) {
  q <- htmltools::tagQuery(ui)
  # one selector at a time: tagQuery takes no selector list ("a, b").  A
  # control that sets autocomplete itself (the help search) keeps its own:
  # addAttrs() would append, giving "off off".
  off <- function(el, i) {
    if (is.null(el$attribs$autocomplete)) el$attribs$autocomplete <- "off"
  }
  for (selector in c("input", "select", "textarea")) {
    q$resetSelected()$filter(selector)$each(off)   # a control at the top
    q$resetSelected()$find(selector)$each(off)     # and every one below it
  }
  q$allTags()
}

# The page's text inputs.  A text area restores whatever the link holds as
# its content, and one holding a list or a vector fails only when Shiny
# writes the page, after app_ui()'s function has returned, so these are read
# first (the bookmark fuzz of 2026-11-14 found the email's comment box, the
# one text area the page was built with, which was removed on 2026-12-30;
# the text boxes are still read here, which costs nothing and holds for a
# text area added later)
BOOKMARK_TEXT_INPUTS <- c("referenceTime", "recipient")

# Is each of `ids` that a link restores one value?  Reading a value here
# leaves it for the input itself (shiny::restoreInput() marks it used only
# once the session starts).
restoredTextReadable <- function(ids) {
  all(vapply(ids, function(id) {
    value <- shiny::restoreInput(id, NULL)
    is.null(value) || (is.atomic(value) && length(value) == 1)
  }, logical(1)))
}

# Does a query string restore a bookmark (Shiny's _inputs_ or _values_)?
isBookmarkQuery <- function(query) {
  is.character(query) && length(query) == 1 && grepl("(^|[?&])_(inputs|values)_(&|=|$)", query)
}

# The answer to a link whose bookmark the page cannot be built from
unreadableLinkResponse <- function() {
  shiny::httpResponse(
    status = 400L,
    content_type = "text/html; charset=UTF-8",
    content = paste0(
      "<!DOCTYPE html><html lang=\"en\"><head><meta charset=\"utf-8\">",
      "<title>stanpumpR: this link could not be opened</title></head>",
      "<body style=\"font-family: sans-serif; max-width: 40em; margin: 3em auto;\">",
      "<h1>This link could not be opened</h1>",
      "<p>Part of the link is not a setting stanpumpR saved, so the page could ",
      "not be built from it. The link may have been altered or cut short.</p>",
      "<p><a href=\"./\">Open stanpumpR without it</a></p>",
      "</body></html>"
    )
  )
}
