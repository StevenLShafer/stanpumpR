# TDMEngineR's drug link (R/tdmEngineApp.R; Steven L. Shafer, 2026-12-31):
# "?drug=<name>" in the page's address opens the page as that drug's edition,
# as AmiodaroneR is amiodarone's.  The edition is made from data: the drug
# fixed, its sliders at the drug's own variability where the registry has it
# (inst/extdata/pkVariability.csv), its teaching cases as examples.  A name
# the page does not offer is said on the page, and never replaced by another.
#
# What only a browser can show, the page's shell replaced with no sight of
# TDMEngineR's own first, is tests/playwright/tdm-drug-link.test.js.

# testServer() reads the locals of the server function it is given, so the
# edition is made that function's own default (test-amiodarone-app.R)
linkServer <- function(drug) {
  server <- tdmEngineServer
  formals(server)$edition <- bquote(tdmEngineDrugEdition(.(drug)))
  server
}

# The text of a notice as a browser shows it: its tags gone, and every run of
# blanks, line ends included, one blank
linkNoticeText <- function(notice)
  trimws(gsub("\\s+", " ", gsub("<[^>]+>", "", as.character(notice))))

# No blank between a link and the punctuation after it.  htmltools writes a
# tag's children a line each, which a browser shows as a blank: "tacrolimus ?"
linkPunctuated <- function(html) !grepl("</a>\\s+[?.,:;]", as.character(html))

# One drug's rows for a registry that stands in for the package's
linkRegistry <- function(drug, parameter, value, scale = "cv_percent",
                         verification = "read_full_text", source = "A paper 2020, Table 2") {
  data.frame(drug = drug, parameter = parameter, value = value, scale = scale,
             printed_as = parameter, source = source, pmid = 1,
             verification = verification, notes = "", stringsAsFactors = FALSE)
}

# ---- The address ---------------------------------------------------------

test_that("the address names a drug, none, or one that cannot be read", {
  asked <- tdmEngineLinkAsked
  expect_identical(asked("?drug=tacrolimus"), "tacrolimus")
  expect_identical(asked("?x=1&drug=Tacrolimus&y=2"), "Tacrolimus")
  expect_identical(asked("?drug=%20warfarin%20"), "warfarin")
  # an encoded key is the key, as Shiny reads a query string
  expect_identical(asked("?%64rug=warfarin"), "warfarin")
  expect_identical(TDM_LINK_PARAMETER, "drug")

  # No drug named: TDMEngineR's own page, and nothing said
  for (none in list(NULL, "", "?", "?x=1", "?drug=", "?drug", "?drug=%20", NA_character_,
                    42, TRUE, c("?drug=a", "?drug=b"), list("?drug=a")))
    expect_null(asked(none))

  # Named in a way that cannot be read: twice, with a NUL, not UTF-8, or in
  # an address longer than the page reads
  long <- paste0("?drug=", strrep("a", TDM_LINK_SEARCH_MAX))
  for (bad in c("?drug=a&drug=b", "?drug=a%00b", "?drug=%ff%fe", long))
    expect_identical(asked(bad), NA_character_, info = substr(bad, 1, 30))

  # A value with an "=" of its own.  Shiny's reader cuts a pair at every "="
  # and keeps the piece after the first, so these came back as warfarin and
  # opened warfarin's page (Devin's review of PR 1502)
  expect_identical(shiny::parseQueryString("?drug=warfarin=tacrolimus")$drug, "warfarin")
  for (bad in c("?drug=warfarin=tacrolimus", "?drug=warfarin=", "?drug==warfarin",
                "?x=1&drug=warfarin=tacrolimus&y=2", "?%64rug=warfarin=x", "?drug=warfarin=="))
    expect_identical(asked(bad), NA_character_, info = bad)
  # written as an encoded character it is part of the value, which is then no
  # name; and an "=" in another parameter's value is nothing to this one
  expect_identical(asked("?drug=warfarin%3Dtacrolimus"), "warfarin=tacrolimus")
  expect_identical(asked("?x=a=b&drug=warfarin"), "warfarin")
  expect_identical(asked("?drug=warfarin&x=a=b=c"), "warfarin")
  # the longest address it reads
  fits <- paste0("?drug=", strrep("a", TDM_LINK_SEARCH_MAX - nchar("?drug=")))
  expect_identical(nchar(fits), as.integer(TDM_LINK_SEARCH_MAX))
  expect_identical(asked(fits), strrep("a", TDM_LINK_SEARCH_MAX - nchar("?drug=")))

  # An address that cannot be read and never mentions a drug is no link: the
  # page has nothing to say about it
  expect_null(asked(paste0("?x=", strrep("a", TDM_LINK_SEARCH_MAX))))
  expect_null(asked("?x=a%00b"))

  # The address is read pair by pair, the drug's pair being the one whose
  # DECODED name is the parameter's.  Read whole by Shiny's reader, one piece
  # that could not be decoded failed all of it, and whether a drug was named
  # was then guessed from the letters "drug" (CodeRabbit's review of PR 1502):
  expect_error(shiny::parseQueryString("?%64rug=a%00b"))
  # an encoded name with a value that cannot be decoded is unreadable, as the
  # plain name with that value is, where it opened the page with nothing said
  expect_identical(asked("?%64rug=a%00b"), NA_character_)
  expect_identical(asked("?drug=a%00b"), NA_character_)
  # another parameter's unreadable value is nothing to the drug's
  expect_identical(asked("?x=a%00b&drug=warfarin"), "warfarin")
  expect_identical(asked("?drug=warfarin&x=%ff%fe"), "warfarin")
  # twice is twice, however each is written
  expect_identical(asked("?drug=a&%64rug=b"), NA_character_)
  # a name that cannot be decoded is not the drug's
  expect_null(asked("?dr%00ug=warfarin"))
  # the parameter's name is in small letters, and a pair is cut at "&" only
  expect_null(asked("?DRUG=warfarin"))
  expect_null(asked("?drug[]=warfarin"))
  expect_identical(asked("?&&drug=warfarin&&"), "warfarin")
  expect_identical(asked("drug=warfarin"), "warfarin")
  # "+" is a blank, as in every query string
  expect_identical(asked("?drug=war+farin"), "war farin")

  # one piece, decoded as Shiny decodes it, or NA
  expect_identical(tdmEngineLinkDecode("warfarin"), "warfarin")
  expect_identical(tdmEngineLinkDecode("%64rug"), "drug")
  expect_identical(tdmEngineLinkDecode("a+b%20c"), "a b c")
  expect_identical(tdmEngineLinkDecode(""), "")
  for (bad in c("a%00b", "%ff%fe", "\xff"))
    expect_identical(tdmEngineLinkDecode(bad), NA_character_, info = bad)
  # the cost of the longest address it reads is small
  crowded <- paste0("?", strrep("%61=%62&", 250), "drug=warfarin")
  expect_lte(nchar(crowded), TDM_LINK_SEARCH_MAX)
  expect_identical(asked(crowded), "warfarin")
})

test_that("a name is the drug it spells, whatever its capitals, and never a near one", {
  offered <- tdmEngineDrugChoices()
  expect_identical(tdmEngineLinkMatch("tacrolimus", offered), "tacrolimus")
  expect_identical(tdmEngineLinkMatch("TACROLIMUS", offered), "tacrolimus")
  expect_identical(tdmEngineLinkMatch("heparincpb", offered), "heparinCPB")
  # one letter out, a part of a name, a name with a blank: none is the drug
  for (near in list("tacrolimis", "tacrolimu", "tacrolimuss", "lithium", "levo", "warfarin ",
                    "war farin", "", NA_character_, NULL, c("warfarin", "digoxin")))
    expect_null(tdmEngineLinkMatch(near, offered))

  # Capitals alone single out a name, since no two of the library's differ
  # only in them; and every name is one a link can carry and the page show
  all <- as.character(getDrugDefaultsGlobal()$Drug)
  expect_equal(anyDuplicated(tolower(all)), 0L)
  expect_true(all(vapply(all, tdmEngineLinkNameShaped, logical(1))))
  expect_lte(max(nchar(all)), TDM_LINK_NAME_MAX)

  # What is name-shaped: letters and digits from a letter, and no longer
  expect_true(tdmEngineLinkNameShaped(strrep("a", TDM_LINK_NAME_MAX)))
  for (not in list(strrep("a", TDM_LINK_NAME_MAX + 1), "1abc", "a b", "a-b", "a.b", "a<b", "a\"b",
                   "caf\u00e9", "", NA_character_, NULL, 7))
    expect_false(tdmEngineLinkNameShaped(not))
})

# ---- A drug's page -------------------------------------------------------

test_that("every drug the page offers opens by its link, as its own edition", {
  offered <- tdmEngineDrugChoices()
  made <- names(tdmEngineDrugEditions())
  expect_true(all(made %in% offered))
  for (drug in offered) {
    link <- tdmEngineLink(paste0("?drug=", toupper(drug)), "https://stanpumpr.io/")
    expect_identical(link$drug, drug, info = drug)
    expect_null(link$notice, info = drug)
    expect_identical(link$edition$drug, drug, info = drug)
    shell <- as.character(tdmEngineShell(link$edition))
    # no control chooses the drug, so nothing a browser sends can change it
    expect_false(grepl('id="tdmDrug"', shell, fixed = TRUE), info = drug)
    expect_false(grepl('id="tdmLinkNotice"', shell, fixed = TRUE), info = drug)
    if (drug %in% made) next
    expect_identical(link$edition$name, paste0("TDMEngineR: ", drug))
    expect_match(shell, paste0("Therapeutic drug monitoring for ", drug, ". "), fixed = TRUE)
    expect_match(shell, paste0('href="https://stanpumpr.io/?help=drugs/', drug, '"'), fixed = TRUE)
    # and the way back to the page that offers every drug
    expect_match(shell, 'href="./"', fixed = TRUE)
    # everything else is TDMEngineR's own, so the fit and the schedule are
    own <- tdmEngineEdition()
    for (field in c("units", "lengths", "longest", "ahead", "patient", "band", "scheduleStep",
                    "scheduleLevels", "levelUnit", "summary"))
      expect_identical(link$edition[[field]], own[[field]], info = paste(drug, field))
  }
})

test_that("amiodarone's link opens AmiodaroneR's own page", {
  link <- tdmEngineLink("?drug=Amiodarone", "https://stanpumpr.io/")
  expect_identical(link$drug, "amiodarone")
  expect_identical(link$edition$name, "AmiodaroneR")
  expect_identical(as.character(tdmEngineShell(link$edition)),
                   as.character(tdmEngineShell(amiodaroneEdition("https://stanpumpr.io/"))))
  expect_identical(link$edition$longest, amiodaroneAppLongest())
  expect_identical(link$edition$units, c("days", "weeks"))
  # the address it is given for stanpumpR reaches the edition
  elsewhere <- tdmEngineLink("?drug=amiodarone", "https://example.org/app/")
  expect_match(as.character(tdmEngineShell(elsewhere$edition)),
               "https://example.org/app/?help=drugs/amiodarone", fixed = TRUE)
})

test_that("a drug page's address for stanpumpR loses its query and is the help page's", {
  about <- as.character(tdmEngineDrugAbout("tacrolimus", "https://example.org/app/?x=1#y"))
  expect_match(about, 'href="https://example.org/app/?help=drugs/tacrolimus"', fixed = TRUE)
  expect_match(about, 'rel="noopener noreferrer"', fixed = TRUE)
  # a link's full stop follows it with no blank between
  expect_true(linkPunctuated(about))
  expect_match(about, "TDMEngineR for another drug</a>.", fixed = TRUE)
})

# ---- The starting priors -------------------------------------------------

test_that("a drug's page starts at its own variability where the registry has it", {
  rows <- linkRegistry("tacrolimus", c("cl1", "v1", "v2", "residual_proportional"),
                       c(41.6, 0.09, 80, 18.4),
                       c("cv_percent", "omega_variance", "cv_percent", "cv_percent"))
  testthat::local_mocked_bindings(pkVariabilityTable = function() rows)
  p <- tdmEnginePriors("tacrolimus")
  # v1 is on the variance scale: an SD of 0.3, a CV of 100 sqrt(exp(0.09) - 1)
  expect_equal(100 * sqrt(exp(0.09) - 1), 30.69, tolerance = 1e-3)
  expect_identical(p$variability, list(clearance = 42, volume = 31, residual = 18))
  expect_identical(p$step, list(between = 1, residual = 1))
  expect_identical(names(p$own), c("clearance", "volume", "residual"))
  expect_identical(p$own$volume$parameter, "v1")
  expect_false(p$own$volume$capped)

  e <- tdmEngineDrugEdition("tacrolimus")
  expect_identical(e$variability, p$variability)
  expect_identical(e$variabilityStep, p$step)
  expect_identical(e$variabilityNote, paste0(
    "These start at tacrolimus's own values: 42% between patients on clearance, 31% between ",
    "patients on volume and 18% within a patient. Source: A paper 2020, Table 2."))
  shell <- as.character(tdmEngineShell(e))
  for (slider in list(c("tdmPkCV", 42), c("tdmVolCV", 31), c("tdmResCV", 18))) {
    tag <- regmatches(shell, regexpr(sprintf('<input[^>]*id="%s"[^>]*>', slider[1]), shell))
    expect_match(tag, sprintf('data-from="%s"', slider[2]), fixed = TRUE)
    expect_match(tag, 'data-step="1"', fixed = TRUE)
    expect_match(tag, sprintf('data-max="%d"', TDM_VARIABILITY_SLIDER_MAX), fixed = TRUE)
  }
  expect_match(shell, "These start at tacrolimus's own values", fixed = TRUE)

  # the same case fitted on that page is fitted with those priors
  s <- helpScenarioById("tacrolimus-trough-guided")
  patient <- s$patient[c("age", "weight", "height", "sex", "adjustToFFM")]
  fitted <- function(v) tdmEngineFit("tacrolimus", patient, s$doses, observations = s$measurements,
    pkVariability = v$clearance, volumeVariability = v$volume, residualVariability = v$residual,
    maximum = s$options$maximum)$drugs$tacrolimus$bayesian
  own <- fitted(p$variability)
  general <- fitted(tdmEngineEdition()$variability)
  expect_false(isTRUE(all.equal(own$clearance, general$clearance, tolerance = 1e-3)))
})

test_that("the volume starts from the central volume's, or the first volume term a source gives", {
  prior <- function(parameters, values) {
    rows <- linkRegistry("tacrolimus", parameters, values)
    testthat::local_mocked_bindings(pkVariabilityTable = function() rows)
    tdmEnginePriors("tacrolimus")
  }
  expect_identical(PK_PRIOR_VOLUME_ORDER, c("v1", "v2", "v3", "cl2", "cl3"))
  expect_identical(PK_PRIOR_CLEARANCE_PARAMETER, "cl1")
  # every volume term given, in any order of rows: the central volume's
  all <- prior(c("cl3", "cl2", "v3", "v2", "v1", "cl1"), c(11, 12, 13, 14, 15, 16))
  expect_identical(all$variability$volume, 15)
  expect_identical(all$variability$clearance, 16)
  expect_identical(all$own$volume$parameter, "v1")
  # none on the central volume: the next in the order
  expect_identical(prior(c("cl2", "v2", "cl1"), c(12, 14, 16))$own$volume$parameter, "v2")
  expect_identical(prior(c("cl3", "cl2", "v3"), c(11, 12, 13))$own$volume$parameter, "v3")
  expect_identical(prior(c("cl3", "cl2"), c(11, 12))$own$volume$parameter, "cl2")
  expect_identical(prior("cl3", 11)$variability$volume, 11)
  # an intercompartmental clearance is never the clearance's
  expect_identical(prior(c("cl2", "cl3"), c(12, 11))$variability$clearance,
                   BAYES_PK_VARIABILITY_DEFAULT)
})

test_that("what the registry has not starts at the general value, and the page says which", {
  rows <- linkRegistry("tacrolimus", "cl1", 26.4)
  testthat::local_mocked_bindings(pkVariabilityTable = function() rows)
  p <- tdmEnginePriors("tacrolimus")
  expect_identical(p$variability, list(clearance = 26, volume = BAYES_VOLUME_VARIABILITY_DEFAULT,
                                       residual = BAYES_RESIDUAL_VARIABILITY_DEFAULT))
  expect_identical(p$step, list(between = 1, residual = BAYES_RESIDUAL_VARIABILITY_STEP))
  expect_identical(tdmEnginePriorNote("tacrolimus", p), paste0(
    "These start at tacrolimus's own values: 26% between patients on clearance. No value of its ",
    "own is recorded for the variability between patients on volume and within a patient, which ",
    "start at the general values. Source: A paper 2020, Table 2."))

  # one missing
  rows <- linkRegistry("tacrolimus", c("cl1", "residual_proportional"), c(26.4, 20))
  testthat::local_mocked_bindings(pkVariabilityTable = function() rows)
  expect_match(tdmEnginePriorNote("tacrolimus"), paste0(
    "26% between patients on clearance and 20% within a patient. No value of its own is recorded ",
    "for the variability between patients on volume, which starts at the general value. Source"),
    fixed = TRUE)
})

test_that("a drug with no rows opens at TDMEngineR's general values, and says so", {
  # the package's own registry: tacrolimus has no row today
  expect_false("tacrolimus" %in% pkVariabilityTable()$drug)
  p <- tdmEnginePriors("tacrolimus")
  own <- tdmEngineEdition()
  expect_identical(p$variability, own$variability)
  expect_identical(p$step, own$variabilityStep)
  expect_length(p$own, 0)
  e <- tdmEngineDrugEdition("tacrolimus")
  expect_identical(e$variability, own$variability)
  expect_identical(e$variabilityNote, paste0(
    "These are TDMEngineR's general starting values, the medians of the models in stanpumpR's ",
    "library: no variability of tacrolimus's own model is recorded yet."))
})

test_that("a registry value is held to what a slider shows, and the page says where it was", {
  rows <- linkRegistry("tacrolimus", c("cl1", "v1", "residual_proportional"), c(0.2, 250, 100.4))
  testthat::local_mocked_bindings(pkVariabilityTable = function() rows)
  p <- tdmEnginePriors("tacrolimus")
  expect_identical(p$variability, list(clearance = 1, volume = TDM_VARIABILITY_SLIDER_MAX, residual = 100))
  expect_identical(c(p$own$clearance$capped, p$own$volume$capped, p$own$residual$capped),
                   c(FALSE, TRUE, FALSE))
  expect_match(tdmEnginePriorNote("tacrolimus", p),
               "Recorded as 250% between patients on volume; a slider stops at 100.", fixed = TRUE)
  # an edition takes them: every value is one its sliders can hold
  e <- tdmEngineDrugEdition("tacrolimus")
  expect_true(all(unlist(e$variability) >= 1 & unlist(e$variability) <= TDM_VARIABILITY_SLIDER_MAX))
})

test_that("only a row read in a source, or this project's re-estimate, starts a slider", {
  rows <- linkRegistry("tacrolimus", c("cl1", "v1"), c(30, 40), verification = "pending_verification")
  testthat::local_mocked_bindings(pkVariabilityTable = function() rows)
  expect_null(pkVariabilityPrior("tacrolimus"))
  expect_length(tdmEnginePriors("tacrolimus")$own, 0)

  for (label in c(PK_VARIABILITY_READ, PK_VARIABILITY_REESTIMATED)) {
    rows$verification <- label
    testthat::local_mocked_bindings(pkVariabilityTable = function() rows)
    expect_identical(tdmEnginePriors("tacrolimus")$variability$clearance, 30, info = label)
  }
  expect_identical(PK_VARIABILITY_PRIOR, c("read_full_text", "read_abstract", "reestimated"))

  # a registry that cannot be read costs the page its own values, not the page
  rows <- rbind(linkRegistry("tacrolimus", "cl1", 30), linkRegistry("tacrolimus", "cl1", 31))
  testthat::local_mocked_bindings(pkVariabilityTable = function() rows)
  expect_error(pkVariabilityPrior("tacrolimus"), "more than once")
  expect_identical(tdmEnginePriors("tacrolimus")$variability, tdmEngineEdition()$variability)
  expect_identical(tdmEngineLink("?drug=tacrolimus")$drug, "tacrolimus")
})

test_that("a registry drug the page offers opens with the registry's own rows", {
  # The package's registry today, with gentamicin's rows given to a drug the
  # page offers: the page's sliders are those rows, converted as the update
  # reads a CV (36.3%, 32.4% and a 30.6% proportional residual)
  rows <- pkVariabilityTable()
  rows <- rows[rows$drug == "gentamicin", ]
  expect_gt(nrow(rows), 0)
  rows$drug <- "digoxin"
  testthat::local_mocked_bindings(pkVariabilityTable = function() rows)
  e <- tdmEngineLink("?drug=digoxin")$edition
  expect_identical(e$variability, list(clearance = 36, volume = 32, residual = 31))
  expect_match(e$variabilityNote, "Smit 2020", fixed = TRUE)
})

test_that("every drug of the registry that the page offers is opened with its rows", {
  # Held for the registry as it stands and as it grows: a drug with usable
  # rows that TDMEngineR offers starts at them, computed here from the rows
  # themselves.  Today that is amiodarone, whose page is AmiodaroneR's.
  registry <- pkVariabilityTable()
  usable <- unique(registry$drug[registry$verification %in% PK_VARIABILITY_PRIOR])
  both <- intersect(usable, tdmEngineDrugChoices())
  expect_true("amiodarone" %in% both)
  logSd <- function(row) switch(row$scale, cv_percent = sqrt(log(1 + (row$value / 100)^2)),
                                omega_sd = row$value, omega_variance = sqrt(row$value))
  shown <- function(rows, parameters) {
    for (parameter in parameters) {
      row <- rows[rows$parameter == parameter, ]
      if (nrow(row) == 1)
        return(min(max(round(100 * sqrt(exp(logSd(row)^2) - 1)), 1), TDM_VARIABILITY_SLIDER_MAX))
    }
    NULL
  }
  for (drug in both) {
    rows <- registry[registry$drug == drug & registry$verification %in% PK_VARIABILITY_PRIOR, ]
    own <- tdmEngineEdition()$variability
    expected <- list(clearance = shown(rows, "cl1"),
                     volume = shown(rows, c("v1", "v2", "v3", "cl2", "cl3")),
                     residual = shown(rows, "residual_proportional"))
    for (what in names(expected)) if (is.null(expected[[what]])) expected[[what]] <- own[[what]]
    expect_identical(tdmEngineLink(paste0("?drug=", drug))$edition$variability, expected, info = drug)
  }
})

# ---- Its teaching cases --------------------------------------------------

test_that("a drug's teaching cases with levels are its examples", {
  offered <- tdmEngineDrugChoices()
  cases <- lapply(stats::setNames(offered, offered), tdmEngineDrugExamples)
  with <- names(cases)[lengths(cases) > 0]
  expect_true(all(c("amiodarone", "cyclosporine", "everolimus", "sirolimus", "tacrolimus",
                    "voriconazole", "warfarin") %in% with))
  for (drug in with) for (example in cases[[drug]]) {
    s <- helpScenarioById(example$id)
    expect_true(all(as.character(s$doses$Drug) == drug), info = example$id)
    expect_gt(nrow(example$levels), 0)
    expect_identical(example$label, s$title)
  }
  # the generated page offers them, and one without a case has no Examples
  e <- tdmEngineDrugEdition("tacrolimus")
  expect_identical(vapply(e$examples, function(x) x$id, character(1)), "tacrolimus-trough-guided")
  expect_match(as.character(tdmEngineShell(e)), 'id="tdmExampleLoad"', fixed = TRUE)
  none <- setdiff(offered, with)[1]
  expect_null(tdmEngineDrugEdition(none)$examples)
  expect_false(grepl('id="tdmExampleLoad"', as.character(tdmEngineShell(tdmEngineDrugEdition(none))),
                     fixed = TRUE))
})

test_that("an example is its scenario's own patient: the covariates the model reads go with it", {
  # The page's fields as loading the example leaves them, read as the page
  # reads them (tdmEnginePatient()), against the scenario's whole patient
  asPage <- function(example) {
    fields <- list(tdmWeight = example$patient$weight, tdmHeight = example$patient$height,
                   tdmAge = example$patient$age, tdmSex = example$patient$sex,
                   tdmAdjustToFFM = example$patient$adjustToFFM)
    for (field in names(example$covariates))
      fields[paste0("tdmCov_", field)] <- list(example$covariates[[field]])
    fields
  }
  fitOf <- function(drug, patient, s)
    tdmEngineFit(drug, patient, s$doses, observations = s$measurements,
                 maximum = s$options$maximum)$drugs[[drug]]$bayesian
  checked <- 0
  for (drug in c("cyclosporine", "everolimus", "sirolimus", "tacrolimus", "voriconazole", "warfarin")) {
    for (example in tdmEngineDrugExamples(drug)) {
      s <- helpScenarioById(example$id)
      # every covariate the model reads is set by the example
      expect_setequal(as.character(names(example$covariates)), tdmEngineCovariates(drug))
      whole <- s$patient[!vapply(s$patient, is.null, logical(1))]
      whole <- whole[names(whole) %in% names(formals(recalculatePK))]
      onPage <- fitOf(drug, tdmEnginePatient(asPage(example), drug), s)
      scenario <- fitOf(drug, whole, s)
      expect_equal(onPage$clearance, scenario$clearance, tolerance = 1e-9, info = example$id)
      expect_equal(onPage$volume, scenario$volume, tolerance = 1e-9, info = example$id)
      checked <- checked + 1
    }
  }
  expect_gte(checked, 6)

  # voriconazole's case is an intermediate CYP2C19 metabolizer, and loaded as
  # the page's default, a normal one, it would be another patient
  v <- tdmEngineDrugExamples("voriconazole")[[1]]
  expect_identical(v$covariates, list(cyp2c19 = "intermediate"))
  s <- helpScenarioById(v$id)
  asDefault <- v; asDefault$covariates$cyp2c19 <- CYP2C19_DEFAULT
  intermediate <- fitOf("voriconazole", tdmEnginePatient(asPage(v), "voriconazole"), s)
  normal <- fitOf("voriconazole", tdmEnginePatient(asPage(asDefault), "voriconazole"), s)
  expect_equal_rounded(0.56, intermediate$clearance, 0.01)
  expect_gt(abs(normal$clearance - intermediate$clearance), 0.05)
})

test_that("a field is set as the page holds it, and a scenario with a laboratory number is not offered", {
  # a choice as its value, Pregnant a logical, pulmonary hypertension yes or
  # no, and a laboratory field the scenario leaves blank emptied
  expect_identical(tdmEngineExampleCovariates(list(pregnant = FALSE), "tacrolimus"),
                   list(pregnant = FALSE))
  expect_identical(tdmEngineExampleCovariates(list(pregnant = TRUE), "tacrolimus"),
                   list(pregnant = TRUE))
  expect_identical(tdmEngineExampleCovariates(list(), "tacrolimus"), list(pregnant = FALSE))
  expect_identical(tdmEngineExampleCovariates(list(cyp2c9 = "*1/*3", vkorc1 = "GA"), "warfarin"),
                   list(cyp2c9 = "*1/*3", vkorc1 = "GA"))
  expect_length(tdmEngineExampleCovariates(list(cyp2c19 = "poor"), "amiodarone"), 0)

  reads <- function(field) Filter(function(d) field %in% tdmEngineCovariates(d), tdmEngineDrugChoices())
  renal <- reads("creatinine")[1]
  expect_false(is.na(renal))
  blank <- tdmEngineExampleCovariates(list(creatinine = NULL), renal)
  expect_true(is.numeric(blank$creatinine) && is.na(blank$creatinine))
  expect_null(tdmEngineExampleCovariates(list(creatinine = 1.3), renal))
  ph <- reads("pulmonaryHypertension")
  if (length(ph)) {
    expect_identical(tdmEngineExampleCovariates(list(pulmonaryHypertension = TRUE), ph[1])$pulmonaryHypertension, "yes")
    expect_identical(tdmEngineExampleCovariates(list(pulmonaryHypertension = FALSE), ph[1])$pulmonaryHypertension, "no")
  }
  # mycophenolate's teaching case gives a creatinine and an albumin, which the
  # loader cannot write in the page's units: it is no example
  expect_true(all(c("creatinine", "albumin") %in% tdmEngineCovariates("mycophenolate")))
  expect_false(is.null(helpScenarioById("mycophenolate-auc-guided")$patient$creatinine))
  expect_null(tdmEngineScenarioExample("mycophenolate-auc-guided", "mycophenolate"))
  expect_identical(TDM_EXAMPLE_NUMBER_FIELDS, c("creatinine", "albumin", "ast", "gestationalAge"))
})

test_that("a case is shown in a unit whose plot holds it", {
  own <- tdmEngineEdition()
  tac <- tdmEngineDrugExamples("tacrolimus")[[1]]
  # its trough is on the fifth day, and TDMEngineR opens in hours, whose plot
  # ends at a day
  expect_gt(max(tac$levels$Time), 4 * 1440)
  expect_equal(max(tdmEngineLengths(own, "hours")), 1440)
  expect_identical(own$unit, "hours")
  expect_identical(tdmEngineExampleUnit(tac, own, "hours"), "days")
  expect_identical(tdmEngineExampleUnit(tac, own, "minutes"), "days")
  expect_identical(tdmEngineExampleUnit(tac, own, "days"), "days")
  expect_identical(tdmEngineExampleUnit(tac, own, "weeks"), "weeks")
  # a case of a day stays in hours
  short <- tac; short$levels$Time <- 600; short$doses$Time <- 0
  expect_identical(tdmEngineExampleUnit(short, own, "hours"), "hours")
  # one no unit holds stays where the page is
  long <- tac; long$levels$Time <- 2 * 365 * 1440
  expect_identical(tdmEngineExampleUnit(long, own, "hours"), "hours")

  # so a drug whose case runs a week opens in days, and one with no case in hours
  expect_identical(tdmEngineDrugEdition("tacrolimus")$unit, "days")
  expect_length(tdmEngineDrugExamples("clozapine"), 0)
  expect_identical(tdmEngineDrugEdition("clozapine")$unit, "hours")
  # AmiodaroneR's units hold every case it has: it is never moved
  ed <- amiodaroneEdition()
  for (example in ed$examples) for (unit in ed$units)
    expect_identical(tdmEngineExampleUnit(example, ed, unit), unit)
})

test_that("loading a case waits for the unit it needs and for its covariates", {
  example <- tdmEngineDrugExamples("voriconazole")[[1]]
  shiny::testServer(linkServer("voriconazole"), {
    session$setInputs(
      tdmWeight = example$patient$weight, tdmHeight = example$patient$height,
      tdmAge = example$patient$age, tdmSex = example$patient$sex,
      tdmAdjustToFFM = example$patient$adjustToFFM, tdmCov_cyp2c19 = CYP2C19_DEFAULT,
      tdmUnit = "hours", tdmPkCV = 35, tdmVolCV = 35, tdmResCV = 23,
      tdmDoses = list(rows = list()), tdmLevels = list(rows = list()))
    expect_identical(drug(), "voriconazole")
    # a forged choice of drug changes nothing
    session$setInputs(tdmDrug = "warfarin")
    expect_identical(drug(), "voriconazole")

    session$setInputs(tdmExample = example$id, tdmExampleLoad = 1)
    # the four fields hold the patient, but the page is in hours and the
    # metabolizer field at its default: nothing is placed, so nothing is fitted
    expect_null(doseTable())
    session$setInputs(tdmUnit = "days")
    expect_null(doseTable())
    session$setInputs(tdmCov_cyp2c19 = "intermediate")
    expect_equal(nrow(doseTable()), nrow(example$doses))
    expect_equal(observations()$Time, example$levels$Time)
    expect_equal_rounded(0.56, fit()$drugs$voriconazole$bayesian$clearance, 0.01)
    expect_match(as.character(output$tdmExampleNote$html), substr(example$summary, 1, 30), fixed = TRUE)
  })

  # a unit that never arrives: given up, as a patient's field is
  shiny::testServer(linkServer("voriconazole"), {
    session$setInputs(
      tdmWeight = example$patient$weight, tdmHeight = example$patient$height,
      tdmAge = example$patient$age, tdmSex = example$patient$sex,
      tdmAdjustToFFM = example$patient$adjustToFFM, tdmCov_cyp2c19 = "intermediate",
      tdmUnit = "hours", tdmPkCV = 35, tdmVolCV = 35, tdmResCV = 23,
      tdmDoses = list(rows = list()), tdmLevels = list(rows = list()))
    session$setInputs(tdmExample = example$id, tdmExampleLoad = 1)
    session$elapse(TDM_EXAMPLE_WAIT_MS + 400)
    expect_null(doseTable())
    expect_match(as.character(output$tdmExampleNote$html), "The example was not loaded", fixed = TRUE)
  })
})

# ---- A name the page has not ---------------------------------------------

test_that("a misspelled name is said, with the nearest the page has, and never opened", {
  typo <- tdmEngineLink("?drug=tacrolimis")
  expect_null(typo$drug)
  expect_null(typo$edition)
  expect_identical(linkNoticeText(typo$notice), paste(
    "TDMEngineR has no drug named \"tacrolimis\". Did you mean tacrolimus?",
    "Choose a drug below."))
  expect_true(linkPunctuated(typo$notice))
  expect_match(as.character(typo$notice), "tacrolimus</a>?", fixed = TRUE)
  expect_match(as.character(typo$notice), '<a href="?drug=tacrolimus">tacrolimus</a>', fixed = TRUE)
  expect_match(as.character(typo$notice), 'role="alert"', fixed = TRUE)

  # a part of a name: each drug it is part of, the one it starts first
  expect_identical(tdmEngineLinkSuggestions("lithium", tdmEngineDrugChoices()), "lithiumCarbonate")
  levo <- tdmEngineLinkSuggestions("levo", tdmEngineDrugChoices())
  expect_setequal(levo, c("levodopa", "levodopaSimon", "levodopaIntestinalGel",
                          "levodopaEntacaponeIntestinalGel"))
  expect_identical(levo[1], "levodopa")
  expect_lte(length(tdmEngineLinkSuggestions("a", tdmEngineDrugChoices())), TDM_LINK_SUGGESTIONS)
  expect_match(linkNoticeText(tdmEngineLink("?drug=levo")$notice),
               "Did you mean levodopa, levodopaSimon, levodopaIntestinalGel or levodopaEntacaponeIntestinalGel?",
               fixed = TRUE)
  expect_true(linkPunctuated(tdmEngineLink("?drug=levo")$notice))
  # nothing near: nothing suggested
  expect_identical(linkNoticeText(tdmEngineLink("?drug=zzzzzz")$notice),
                   "TDMEngineR has no drug named \"zzzzzz\". Choose a drug below.")
  expect_length(tdmEngineLinkSuggestions("zz", tdmEngineDrugChoices()), 0)
})

test_that("a drug of the library that the page does not offer is said to be one", {
  # Shafer's own example, as he wrote it and as he meant it
  expect_false("cefazolin" %in% tdmEngineDrugChoices())
  expect_true("cefazolin" %in% visibleDrugNames(FALSE))
  typed <- tdmEngineLink("?drug=cefazolim", "https://stanpumpr.io/")
  expect_null(typed$edition)
  expect_identical(linkNoticeText(typed$notice), paste(
    "TDMEngineR has no drug named \"cefazolim\". The nearest name in stanpumpR's library is",
    "cefazolin, which TDMEngineR does not offer: no therapeutic range is drawn and no dosing",
    "target is recorded for it. stanpumpR's Therapeutic Drug Monitoring panel fits measured",
    "levels of any drug in its library: stanpumpR. Choose a drug below."))
  expect_true(linkPunctuated(typed$notice))
  meant <- tdmEngineLink("?drug=Cefazolin", "https://stanpumpr.io/?x=1")
  expect_null(meant$edition)
  expect_identical(linkNoticeText(meant$notice), paste(
    "TDMEngineR does not offer cefazolin. cefazolin is in stanpumpR's library, but no",
    "therapeutic range is drawn and no dosing target is recorded for it. TDMEngineR offers the",
    "drugs that have a therapeutic range to read a level against, and those with a dosing target",
    "recorded in its place. stanpumpR's Therapeutic Drug Monitoring panel fits measured levels of",
    "any drug in its library: stanpumpR. Choose a drug below."))
  expect_true(linkPunctuated(meant$notice))
  expect_match(as.character(meant$notice), 'href="https://stanpumpr.io/"', fixed = TRUE)
  # no link opens what the page does not offer
  expect_false(grepl("?drug=cefazolin", as.character(meant$notice), fixed = TRUE))
  expect_false(grepl("?drug=cefazolin", as.character(typed$notice), fixed = TRUE))

  # heparin is not offered, and heparinCPB is
  expect_match(linkNoticeText(tdmEngineLink("?drug=heparin")$notice),
               "TDMEngineR does not offer heparin\\. .* It does offer heparinCPB\\. ")
  expect_true(linkPunctuated(tdmEngineLink("?drug=heparin")$notice))
  # a far name of the library is not put forward for a near miss of nothing
  expect_false(grepl("codeine", linkNoticeText(tdmEngineLink("?drug=cocaine")$notice), fixed = TRUE))
  # a model the program chooses for the patient, and a hidden drug, are no drugs here
  for (hidden in c("etoposideDuong", "cocaine"))
    expect_match(linkNoticeText(tdmEngineLink(paste0("?drug=", hidden))$notice),
                 paste0("TDMEngineR has no drug named \"", hidden, "\"."), fixed = TRUE)
})

test_that("a name is shown back only where it is name-shaped, and as text", {
  unreadable <- "This link names a drug in a way TDMEngineR cannot read. Choose a drug below."
  hostile <- c(
    "?drug=%3Cscript%3Ealert(1)%3C/script%3E",
    "?drug=%3Cimg%20src%3Dx%20onerror%3Dalert(1)%3E",
    "?drug=Your%20account%20is%20locked.%20Call%20555-0100",
    "?drug=warfarin%22%20onmouseover%3D%22alert(1)",
    "?drug=javascript:alert(1)",
    "?drug=a&drug=b",
    "?drug=a%00b",
    "?drug=%ff%fe",
    "?drug=warfarin=tacrolimus",
    "?drug=warfarin=",
    "?drug=warfarin%3Dtacrolimus",
    "?%64rug=a%00b",
    paste0("?drug=", strrep("a", TDM_LINK_NAME_MAX + 1)),
    paste0("?drug=", strrep("a", 5000)))
  for (search in hostile) {
    link <- tdmEngineLink(search)
    expect_null(link$drug, info = substr(search, 1, 40))
    expect_null(link$edition, info = substr(search, 1, 40))
    expect_identical(linkNoticeText(link$notice), unreadable, info = substr(search, 1, 40))
    html <- as.character(link$notice)
    # nothing of the address is in the page: no tag, no handler, no words of the sender's
    for (piece in c("script", "onerror", "onmouseover", "javascript", "alert(", "locked", "555", "aaaa"))
      expect_false(grepl(piece, html, fixed = TRUE), info = paste(substr(search, 1, 40), piece))
  }
  # a name-shaped one is shown, between quotes, and is text: it has no
  # character a browser reads as markup
  shown <- as.character(tdmEngineLink(paste0("?drug=", strrep("Q", TDM_LINK_NAME_MAX)))$notice)
  expect_match(shown, paste0("named \"", strrep("Q", TDM_LINK_NAME_MAX), "\"."), fixed = TRUE)
})

# ---- The server ----------------------------------------------------------

test_that("the server shows a drug's edition for its link, and TDMEngineR's own otherwise", {
  shown <- list()
  show <- function(session, edition, linked)
    shown[[length(shown) + 1]] <<- list(name = edition$name, drug = edition$drug, linked = linked)
  # testServer() takes a server function's own defaults, not arguments
  appServer <- function(search) {
    server <- tdmEngineAppServer
    formals(server)$show <- show
    if (!missing(search)) formals(server)["search"] <- list(search)
    server
  }

  shiny::testServer(appServer("?drug=Tacrolimus"), {
    expect_true(linked)
    expect_identical(edition$drug, "tacrolimus")
    expect_null(output$tdmLinkNotice)
  })
  expect_identical(shown[[1]], list(name = "TDMEngineR: tacrolimus", drug = "tacrolimus", linked = TRUE))

  shiny::testServer(appServer("?drug=cefazolim"), {
    expect_false(linked)
    expect_null(edition$drug)
    expect_match(as.character(output$tdmLinkNotice$html), "TDMEngineR has no drug named", fixed = TRUE)
  })
  expect_identical(shown[[2]], list(name = "TDMEngineR", drug = NULL, linked = FALSE))

  # no drug named, and the address a test session has by default
  for (search in list("", "?x=1", NULL)) {
    shiny::testServer(appServer(search), {
      expect_false(linked)
      expect_null(output$tdmLinkNotice)
    })
  }
  shiny::testServer(appServer(), {
    expect_identical(search, "?mocksearch=1")
    expect_false(linked)
  })
  expect_length(shown, 6)
  expect_true(all(!vapply(shown[-1], function(x) x$linked, logical(1))))

  # reading the address cannot end the session: whatever goes wrong, the page is TDMEngineR's
  testthat::local_mocked_bindings(tdmEngineLink = function(...) stop("a fault in the reader"))
  shiny::testServer(appServer("?drug=tacrolimus"), {
    expect_false(linked)
    expect_null(edition$drug)
  })
})

test_that("showing an edition replaces the page's shell, then tells the page which it is", {
  sent <- list()
  session <- list(
    sendRemoveUI = function(selector, multiple) sent[[length(sent) + 1]] <<- list("remove", selector),
    sendInsertUI = function(selector, multiple, where, content)
      sent[[length(sent) + 1]] <<- list("insert", selector, where, content$html),
    sendCustomMessage = function(type, message) sent[[length(sent) + 1]] <<- list("message", type, message))
  edition <- tdmEngineDrugEdition("tacrolimus")
  tdmEngineShowEdition(session, edition, TRUE)
  expect_identical(vapply(sent, function(x) x[[1]], character(1)), c("remove", "insert", "message"))
  expect_identical(sent[[1]][[2]], ".tdm-shell")
  expect_identical(sent[[2]][2:3], list("#tdm-busy", "afterEnd"))
  expect_match(as.character(sent[[2]][[4]]), 'class="tdm-shell"', fixed = TRUE)
  expect_match(as.character(sent[[2]][[4]]), "TDMEngineR: tacrolimus", fixed = TRUE)
  expect_identical(sent[[3]][2:3], list("tdm-link", list(title = "TDMEngineR: tacrolimus")))

  # with no drug named nothing is replaced, and the page is still told
  sent <- list()
  tdmEngineShowEdition(session, tdmEngineEdition(), FALSE)
  expect_length(sent, 1)
  expect_identical(sent[[1]], list("message", "tdm-link", list(title = "")))
})

# ---- The page ------------------------------------------------------------

test_that("TDMEngineR's page reads a link, and an edition served alone does not", {
  page <- htmltools::renderTags(tdmEngineUI())
  whole <- paste(page$head, page$html)
  # the script that hides the shell while a named drug is waited for, and shows it
  expect_match(whole, "tdm-link-pending", fixed = TRUE)
  expect_match(whole, "addCustomMessageHandler('tdm-link'", fixed = TRUE)
  # it reads the parameter's name decoded, as the server does, so that every
  # address the server opens a drug for is one the page hides its shell for
  expect_match(whole, sprintf("new URLSearchParams(window.location.search).getAll('%s')",
                              TDM_LINK_PARAMETER), fixed = TRUE)
  expect_match(whole, sprintf("[?&]%s=[^&#]", TDM_LINK_PARAMETER), fixed = TRUE)
  expect_match(whole, "html.tdm-link-pending .tdm-shell { visibility: hidden; }", fixed = TRUE)
  expect_match(whole, "setTimeout(settle, 10000)", fixed = TRUE)
  expect_match(page$html, 'id="tdmLinkNotice"', fixed = TRUE)
  expect_match(page$html, 'id="tdmDrugLink"', fixed = TRUE)
  # one shell, directly after the cover the server puts an edition's after
  expect_length(gregexpr('class="tdm-shell"', page$html, fixed = TRUE)[[1]], 1)
  expect_match(page$html, '<div id="tdm-busy">.*?</div>\\s*</div>\\s*<div class="tdm-shell">')
  # the page is the head and that shell
  squashed <- function(html) gsub("\\s+", " ", as.character(html))
  expect_match(squashed(page$html), squashed(tdmEngineShell()), fixed = TRUE)

  # AmiodaroneR, an app of its own, has no server that answers the script:
  # its page has none of it
  alone <- htmltools::renderTags(tdmEngineUI(amiodaroneEdition()))
  for (piece in c("tdm-link", "tdmLinkNotice", "tdmDrugLink"))
    expect_false(grepl(piece, paste(alone$head, alone$html), fixed = TRUE), info = piece)
})

test_that("the page that offers every drug links to the page for the one chosen", {
  server <- tdmEngineServer
  shiny::testServer(server, {
    session$setInputs(tdmDrug = "tacrolimus")
    link <- as.character(output$tdmDrugLink$html)
    expect_match(link, '<a href="?drug=tacrolimus">A page for tacrolimus alone</a>:', fixed = TRUE)
    session$setInputs(tdmDrug = "digoxinIV")
    expect_match(as.character(output$tdmDrugLink$html), 'href="?drug=digoxinIV"', fixed = TRUE)
    # a forged choice is no drug, and gets no link
    session$setInputs(tdmDrug = "<script>")
    expect_null(output$tdmDrugLink)
    # and the link opens what it names
    expect_identical(tdmEngineLink("?drug=digoxinIV")$drug, "digoxinIV")
  })
  # a drug's own page has no such link: its drug is not chosen
  shiny::testServer(linkServer("tacrolimus"), expect_error(output$tdmDrugLink))
})
