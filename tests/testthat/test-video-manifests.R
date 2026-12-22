# The video series' episode manifests (videos/, docs/video-series.md) name
# scenarios, drugs, units and UI labels by hand, and a rename leaves an episode
# asserting something the program no longer does -- the stale-video problem the
# generated pipeline exists to solve.  These tests are the half of that
# promise that runs in the ordinary suite: when the program moves under an
# episode, the suite goes red and names the episode to re-render.
#
# `node videos/build/build.mjs --check` runs the same checks for the build;
# this file is what makes them unmissable.
#
# videos/ is not part of the installed package, so these skip under R CMD
# check and are run from the checkout by the Source-checkout tests step of
# .github/workflows/check-standard.yaml (test-agent-docs.R's lesson, learned
# twice: a test that only skips is a test that never ran).

# `%||%` is in base only from R 4.4, and DESCRIPTION declares R >= 4.1, so
# define it here rather than fail with "could not find function" on an older R.
`%||%` <- function(x, y) if (is.null(x)) y else x

videoRoot <- function() {
  root <- normalizePath(file.path(testthat::test_path(), "..", ".."), mustWork = FALSE)
  if (!dir.exists(file.path(root, "videos", "episodes")) || !dir.exists(file.path(root, "R")))
    testthat::skip("not a source checkout")
  root
}

# An episode is a storyboard: Markdown with YAML frontmatter, read by
# videos/build/storyboard.mjs.  These tests read it through that one parser
# rather than reimplementing it here -- node is present wherever the browser
# suites run, and the CI job that runs this file has it.
videoManifests <- function(root) {
  files <- list.files(file.path(root, "videos", "episodes"), pattern = "[.]md$",
                      full.names = TRUE)
  if (!length(files)) return(list())
  node <- Sys.which("node")
  if (!nzchar(node)) testthat::skip("node is needed to read the storyboards")
  reader <- file.path(root, "videos", "build", "storyboard.mjs")
  out <- lapply(files, function(f) {
    json <- suppressWarnings(system2(node, c(shQuote(reader), "--json", shQuote(f)),
                                     stdout = TRUE, stderr = FALSE))
    json <- json[!grepl("^Warning message", json)]
    text <- paste(json, collapse = "
")
    if (!nzchar(trimws(text)))
      stop("could not read the storyboard ", basename(f))
    jsonlite::fromJSON(text, simplifyVector = FALSE)
  })
  stats::setNames(out, basename(files))
}

# Every string a scene asserts exists in the program, as videos/build/manifest.mjs
# collects them (uiStrings()).  Kept in step by eye: the node checks and these
# are deliberately two readings of one rule.
videoUiStrings <- function(manifest) {
  out <- list()
  for (scene in manifest$scenes) {
    add <- function(kind, value) {
      if (!is.null(value) && nzchar(value))
        out[[length(out) + 1]] <<- list(scene = scene$id, kind = kind, value = as.character(value))
    }
    add("click", scene$click$label)
    add("field", scene$field$label)
    for (key in c("highlight", "hover", "open_help")) {
      add("drug", scene[[key]]$panel)
      add("drug", scene[[key]]$drug)
    }
    add("drug", scene$add_dose$drug)
    add("units", scene$add_dose$units)
  }
  out
}

videoWords <- function(text) {
  if (is.null(text)) return(0L)
  length(strsplit(trimws(text), "\\s+")[[1]])
}

VIDEO_WORDS_PER_MINUTE <- 140   # videos/build/manifest.mjs keeps the same figure

VIDEO_PREREQUISITE_PHRASES <- c(
  "as we saw", "as we discussed", "in the previous episode", "in the last episode",
  "if you watched", "earlier in this series", "as you will remember from",
  "in episode"
)

test_that("every manifest loads and declares the fields the build needs", {
  root <- videoRoot()
  manifests <- videoManifests(root)
  expect_gt(length(manifests), 0)
  for (name in names(manifests)) {
    m <- manifests[[name]]
    for (field in c("episode", "slug", "title", "track", "scenes")) {
      expect_true(!is.null(m[[field]]), info = paste(name, "has no", field))
    }
    ids <- vapply(m$scenes, function(s) as.character(s$id %||% ""), character(1))
    expect_false(any(!nzchar(ids)), info = paste(name, "has a scene with no id"))
    expect_equal(anyDuplicated(ids), 0, info = paste(name, "repeats a scene id"))
    for (scene in m$scenes) {
      expect_true(nzchar(scene$narration %||% ""),
                  info = paste(name, "scene", scene$id, "has no narration"))
    }
  }
})

test_that("every scenario an episode loads is a live scenario", {
  root <- videoRoot()
  live <- vapply(helpScenarios(), function(s) s$id, character(1))
  for (name in names(videoManifests(root))) {
    m <- videoManifests(root)[[name]]
    if (!is.null(m$scenario)) {
      expect_true(m$scenario %in% live,
                  info = paste(name, "loads scenario", m$scenario, "which no longer exists"))
    }
    for (scene in m$scenes) {
      open <- scene$open %||% ""
      hit <- regmatches(open, regexpr("(?<=scenario=)[^&]+", open, perl = TRUE))
      if (length(hit) && nzchar(hit)) {
        expect_true(hit %in% live,
                    info = paste(name, "scene", scene$id, "opens scenario", hit,
                                 "which no longer exists"))
      }
    }
  }
})

test_that("every drug and unit a scene names is in the library and doseable", {
  root <- videoRoot()
  drugTable <- getDrugDefaultsGlobal(expand = FALSE)
  for (name in names(videoManifests(root))) {
    m <- videoManifests(root)[[name]]
    strings <- videoUiStrings(m)
    for (s in strings) {
      if (s$kind == "drug") {
        row <- drugTable[drugTable$Drug == s$value, , drop = FALSE]
        expect_equal(nrow(row), 1L,
                     info = paste(name, "scene", s$scene, "names drug", s$value))
        if (nrow(row) == 1L) {
          expect_true(nzchar(row$Category[[1]] %||% ""),
                      info = paste(name, "scene", s$scene, "doses", s$value,
                                   "which has no Category and cannot be entered"))
        }
      }
    }
    # The units belong to the row the scene ADDS, not to the first drug it
    # names: a scene that highlights propofol and adds fentanyl was checking
    # fentanyl's units against propofol's (CodeRabbit, PR #1250).
    for (scene in m$scenes) {
      added <- scene$add_dose
      if (is.null(added$units) || is.null(added$drug)) next
      row <- drugTable[drugTable$Drug == added$drug, , drop = FALSE]
      if (!nrow(row)) next
      offered <- trimws(strsplit(as.character(row$Units[[1]]), ",")[[1]])
      expect_true(added$units %in% offered,
                  info = paste(name, "scene", scene$id, "gives", added$drug, "in",
                               added$units, "which is not among its Units"))
    }
  }
})

test_that("every UI label a scene clicks exists in the app's source", {
  root <- videoRoot()
  files <- c(list.files(file.path(root, "R"), pattern = "[.]R$", full.names = TRUE),
             list.files(file.path(root, "inst", "www"), pattern = "[.]js$", full.names = TRUE))
  source <- paste(unlist(lapply(files, readLines, warn = FALSE, encoding = "UTF-8")),
                  collapse = "\n")
  for (name in names(videoManifests(root))) {
    for (s in videoUiStrings(videoManifests(root)[[name]])) {
      if (!s$kind %in% c("click", "field")) next
      expect_true(grepl(s$value, source, fixed = TRUE),
                  info = paste(name, "scene", s$scene, "names", shQuote(s$value),
                               "which appears nowhere in R/ or inst/www/"))
    }
  }
})

test_that("every number spoken is resolved from the program, not typed", {
  root <- videoRoot()
  drugTable <- getDrugDefaultsGlobal(expand = FALSE)
  for (name in names(videoManifests(root))) {
    m <- videoManifests(root)[[name]]
    declared <- names(m$values %||% list())
    used <- character(0)
    for (scene in m$scenes) {
      text <- scene$narration %||% ""
      tokens <- regmatches(text, gregexpr("\\{\\{\\s*[A-Za-z0-9_]+\\s*\\}\\}", text))[[1]]
      tokens <- gsub("[{} ]", "", tokens)
      used <- c(used, tokens)
      for (token in tokens) {
        expect_true(token %in% declared,
                    info = paste(name, "scene", scene$id, "uses {{", token,
                                 "}} which is not declared in values:"))
      }
    }
    for (value in declared) {
      spec <- m$values[[value]]
      expect_true(value %in% used,
                  info = paste(name, "declares values.", value, "and never uses it"))
      expect_true((spec$from %||% "") %in%
                    c("drug", "library", "dose", "scenario", "engine"),
                  info = paste(name, "values.", value, "has an unknown `from`"))
      # What the spec points AT, so a stale column cannot pass CI and fail
      # only at the render (CodeRabbit, PR #1250).
      if (identical(spec$from, "library")) {
        expect_true((spec$column %||% "") %in% names(drugTable),
                    info = paste(name, "values.", value, "reads column",
                                 spec$column, "which drugDefaults_global.csv",
                                 "does not have"))
      }
      if (identical(spec$from, "scenario")) {
        expect_true(!is.null(m$scenario),
                    info = paste(name, "values.", value, "reads the scenario's",
                                 "patient, but the episode loads no scenario"))
        expect_true((spec$field %||% "") %in%
                      c("weight", "height", "age", "sex", "creatinine",
                        "albumin", "ast"),
                    info = paste(name, "values.", value, "reads patient field",
                                 spec$field, "which is not one of the",
                                 "scenario's covariates"))
      }
      if (spec$from %in% c("library", "drug", "dose", "engine")) {
        expect_true((spec$drug %||% "") %in% drugTable$Drug,
                    info = paste(name, "values.", value, "reads drug",
                                 spec$drug, "which is not in the library"))
      }
      # An engine value names a COLUMN of the scenario's own simulation, and
      # nothing in the manifest can say whether that column still exists: a
      # rename in simCpCe() would pass every other check here and fail at the
      # render.  The package is loaded, so simulate the scenario and look.
      if (identical(spec$from, "engine")) {
        expect_true(!is.null(m$scenario),
                    info = paste(name, "values.", value, "reads the engine,",
                                 "but the episode loads no scenario"))
        s <- Find(function(x) identical(x$id, m$scenario), helpScenarios())
        expect_true(!is.null(s),
                    info = paste(name, "values.", value, "names scenario",
                                 m$scenario, "which does not exist"))
        if (!is.null(s)) {
          doses <- cleanDoseTable(helpScenarioDoseTable(s, blankRows = 0))
          unit <- timeFormat(s$options$timeUnits, "relative")[["unit"]]
          doses$Time <- displayTimeToMinutes(doses$Time, REFERENCE_TIME_NONE, unit)
          run <- simulateDrugsWithCovariates(
            dose = doses, events = helpScenarioEventTable(s),
            weight = s$patient$weight, height = s$patient$height,
            age = s$patient$age, sex = s$patient$sex,
            maximum = s$options$maximum, plotRecovery = TRUE
          )
          entry <- run[[spec$drug %||% ""]]
          expect_true(!is.null(entry) && !is.null(entry$wide),
                      info = paste(name, "values.", value, "reads drug",
                                   spec$drug, "which the scenario does not simulate"))
          if (!is.null(entry) && !is.null(entry$wide)) {
            expect_true((spec$field %||% "") %in% names(entry$wide),
                        info = paste(name, "values.", value, "reads engine column",
                                     spec$field, "which the simulation does not have"))
            # And it must be a number: a column of NA would reach the
            # narration as an empty gap where its figure should be.
            if ((spec$field %||% "") %in% names(entry$wide)) {
              column <- entry$wide[[spec$field]]
              expect_true(any(is.finite(column)),
                          info = paste(name, "values.", value, "reads engine column",
                                       spec$field, "which holds no finite value"))
            }
          }
        }
      }
      # A stale PK field cannot be checked from the manifest alone, and the
      # node checks catch it only at the values stage; here the package is
      # loaded, so build the drug and look (CodeRabbit, PR #1250).
      if (identical(spec$from, "drug") && (spec$drug %||% "") %in% drugTable$Drug) {
        pk <- getDrugPK(drug = spec$drug, weight = 70, height = 170,
                        age = 40, sex = SEX_MALE)
        expect_true(!is.null(pk[[spec$field %||% ""]]),
                    info = paste(name, "values.", value, "reads PK field",
                                 spec$field, "which", spec$drug,
                                 "no longer has"))
      }
    }
  }
})

test_that("every help page and segment a storyboard cites still exists", {
  root <- videoRoot()
  for (name in names(videoManifests(root))) {
    m <- videoManifests(root)[[name]]
    docs <- unlist(m$documents)
    expect_true(length(docs) > 0,
                info = paste(name, "cites no documents:"))
    for (doc in docs) {
      # "page" or "page#segment": each video links to the segment of the help
      # it teaches (Shafer, 2026-12-09).  helpPageHeadings() gives the anchors
      # the renderer itself assigns, so this is the authoritative check.
      parts <- strsplit(doc, "#", fixed = TRUE)[[1]]
      page <- parts[[1]]
      expect_true(file.exists(file.path(root, "inst", "app-help", paste0(page, ".md"))),
                  info = paste(name, "cites documentation", page,
                               "which is not a page in inst/app-help/"))
      if (length(parts) > 1) {
        anchors <- helpPageHeadings(page)$anchor
        expect_true(parts[[2]] %in% anchors,
                    info = paste(name, "cites segment", doc,
                                 "and that page has no such heading"))
      }
    }
  }
})

test_that("every episode discloses conflicts and closes with thanks and an address", {
  root <- videoRoot()
  for (name in names(videoManifests(root))) {
    m <- videoManifests(root)[[name]]
    scenes <- m$scenes
    expect_true(length(scenes) > 0, info = paste(name, "has no scenes"))
    if (!length(scenes)) next
    first <- scenes[[1]]
    expect_true(grepl("conflicts? of interest", first$narration %||% "",
                      ignore.case = TRUE),
                info = paste(name, "opens with scene", first$id,
                             "and declares no conflict of interest"))
    last <- scenes[[length(scenes)]]
    closing <- paste(last$narration %||% "", last$onScreen %||% "")
    expect_true(grepl("thank you", closing, ignore.case = TRUE),
                info = paste(name, "closes with scene", last$id,
                             "without thanking the viewer"))
    expect_true(grepl("steven.shafer@stanford.edu", closing, fixed = TRUE),
                info = paste(name, "closes without the address for comments"))
  }
})

test_that("each episode fits its runtime contract and stands alone", {
  root <- videoRoot()
  for (name in names(videoManifests(root))) {
    m <- videoManifests(root)[[name]]
    limit <- as.numeric(m$runtime_max_minutes %||% m$runtime_target_minutes %||% 15)
    spoken <- sum(vapply(m$scenes, function(s) videoWords(s$narration), numeric(1)))
    pauses <- sum(vapply(m$scenes, function(s) as.numeric(s$pause_after %||% 0), numeric(1)))
    minutes <- spoken / VIDEO_WORDS_PER_MINUTE + pauses / 60
    # Fifteen minutes is a ceiling, not a target: shorter is a virtue
    # (Shafer, 2026-12-09), so there is nothing to check at the lower end.
    expect_lte(minutes, limit,
               label = paste(name, "runs about", round(minutes, 1),
                             "min against its", limit, "min ceiling; split it"))

    if (!identical(m$standalone, FALSE)) {
      for (scene in m$scenes) {
        text <- tolower(scene$narration %||% "")
        for (phrase in VIDEO_PREREQUISITE_PHRASES) {
          expect_false(grepl(phrase, text, fixed = TRUE),
                       info = paste(name, "scene", scene$id, "says", shQuote(phrase),
                                    "- a standalone episode may invite the viewer",
                                    "to another, never require one"))
        }
      }
    }
  }
})
