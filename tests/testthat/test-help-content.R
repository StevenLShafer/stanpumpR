# The help system: registry, Markdown rendering, links and search.
# See R/help-content.R.

test_that("the page registry is well formed", {
  reg <- helpPageRegistry()
  expect_true(nrow(reg) > 50)
  expect_false(any(duplicated(reg$id)))
  expect_true(all(reg$section %in% names(HELP_SECTIONS)))
  expect_true(all(nzchar(reg$title)))
  expect_identical(reg$sectionTitle, unname(HELP_SECTIONS[reg$section]))
  # The sidebar order is by section
  expect_identical(unique(reg$section), names(HELP_SECTIONS)[names(HELP_SECTIONS) %in% reg$section])
  expect_equal(reg$id[1], "home")
})

test_that("every static page has a Markdown file and every file is reachable", {
  static <- helpStaticPages()
  generated <- c("drugs/index", "scenarios/index", "references")
  for (id in setdiff(static$id, generated)) {
    expect_true(helpHasMarkdown(id), info = paste("missing inst/app-help/", id, ".md"))
  }
  reg <- helpPageRegistry()
  for (id in helpMarkdownIds()) {
    reachable <- id %in% reg$id ||
      (startsWith(id, "drugs/") && paste0(id) %in% reg$id) ||
      (startsWith(id, "scenarios/") && id %in% reg$id)
    expect_true(reachable, info = paste("orphan help file:", id))
  }
})

test_that("Markdown files start at a second-level heading or body text, not an h1", {
  for (id in helpMarkdownIds()) {
    text <- helpReadMarkdown(id)
    # Comments inside fenced code blocks are not headings
    text <- gsub("```.*?```", "", text, perl = TRUE)
    text <- gsub("(?s)```.*?```", "", text, perl = TRUE)
    expect_false(grepl("(^|\n)# ", text), info = paste(id, "has an h1; the registry supplies the title"))
  }
})

test_that("every page renders", {
  reg <- helpPageRegistry()
  for (id in reg$id) {
    html <- helpPageHTML(id)
    expect_type(html, "character")
    expect_length(html, 1)
    expect_true(nchar(html) > 50, info = paste("page", id, "is nearly empty"))
    # Each written heading the quick index holds opens the page at a heading
    # of the same words: its own, or one the code built earlier on the page
    # (a drug page's "Active metabolite")
    toc <- helpHeadingIds(html)$toc
    headings <- helpPageHeadings(id)
    at <- match(headings$anchor, toc$id)
    expect_false(anyNA(at), info = paste(id, "has a heading anchor not on the page:",
                                         paste(headings$anchor[is.na(at)], collapse = ", ")))
    if (!anyNA(at) && length(at) > 0) {
      expect_identical(unname(vapply(toc$text[at], helpSlug, "")),
                       unname(vapply(headings$text, helpSlug, "")),
                       info = paste(id, "opens a heading at another section"))
    }
    ui <- helpPageUI(id)
    expect_s3_class(ui, "shiny.tag")
    # A title may carry an investigator or GasMan link ("Pollak's regimen")
    rendered <- gsub("<a [^>]*>|</a>", "", as.character(ui))
    expect_true(grepl(reg$title[reg$id == id], rendered, fixed = TRUE),
                info = paste("title missing from", id))
  }
})

test_that("every help: and scenario: link in the Markdown resolves", {
  reg <- helpPageRegistry()
  scenarioIds <- helpScenarioIds()
  for (id in helpMarkdownIds()) {
    targets <- helpLinkTargets(helpReadMarkdown(id))
    for (t in targets$pages) {
      expect_true(t %in% reg$id, info = sprintf("%s links to unknown page '%s'", id, t))
    }
    for (t in targets$scenarios) {
      expect_true(t %in% scenarioIds, info = sprintf("%s links to unknown scenario '%s'", id, t))
    }
  }
})

test_that("every screenshot the help references ships with the package", {
  www <- system.file("www", package = "stanpumpR")
  found <- 0
  for (id in helpMarkdownIds()) {
    text <- helpReadMarkdown(id)
    refs <- regmatches(text, gregexpr("stanpumpr-assets/[A-Za-z0-9_./-]+", text))[[1]]
    for (r in unique(refs)) {
      found <- found + 1
      expect_true(file.exists(file.path(www, sub("^stanpumpr-assets/", "", r))),
                  info = sprintf("%s references missing image %s", id, r))
    }
  }
  expect_gt(found, 0)
  # and the figures render as figures, not escaped text
  html <- helpPageHTML("quick-start")
  expect_match(html, '<figure class="help-figure', fixed = TRUE)
  expect_match(html, '<img src="stanpumpr-assets/help/quick-start-doses.png"', fixed = TRUE)
})

test_that("help links become data attributes and external links open in a new tab", {
  html <- helpMarkdownToHTML("See [propofol](help:drugs/propofol), [load](scenario:propofol-bolus) and [PubMed](https://pubmed.ncbi.nlm.nih.gov/1/).")
  expect_match(html, 'href="#" data-help-page="drugs/propofol"', fixed = TRUE)
  expect_match(html, 'data-help-scenario="propofol-bolus"', fixed = TRUE)
  expect_match(html, 'href="https://pubmed.ncbi.nlm.nih.gov/1/" target="_blank" rel="noreferrer"', fixed = TRUE)
  expect_false(grepl("help:", html, fixed = TRUE))
})

test_that("GitHub-flavoured tables render", {
  html <- helpMarkdownToHTML("| a | b |\n|---|---|\n| 1 | 2 |")
  expect_match(html, "<table>")
  expect_match(html, "<td>2</td>")
})

test_that("headings get ids and a table of contents", {
  out <- helpHeadingIds("<h2>First thing</h2><p>x</p><h2>Second &amp; last</h2><h3>Sub</h3><h2>First thing</h2>")
  expect_equal(out$toc$id, c("first-thing", "second-last", "sub", "first-thing-2"))
  expect_equal(out$toc$level, c(2L, 2L, 3L, 2L))
  expect_match(out$html, '<h2 id="first-thing">First thing</h2>', fixed = TRUE)
  expect_match(out$html, '<h2 id="first-thing-2">First thing</h2>', fixed = TRUE)
  expect_match(out$html, '<h3 id="sub">Sub</h3>', fixed = TRUE)
})

test_that("pages with three or more sections show a table of contents", {
  ui <- as.character(helpPageUI("dose-table"))
  expect_match(ui, "help-toc", fixed = TRUE)
  expect_match(ui, 'href="#columns"', fixed = TRUE)
})

test_that("an unknown page gives the not-found page, not an error", {
  expect_false(helpPageExists("no/such/page"))
  expect_false(helpPageExists(c("home", "faq")))
  expect_false(helpPageExists(NA_character_))
  ui <- as.character(helpPageUI("../../etc/passwd"))
  expect_match(ui, "Page not found", fixed = TRUE)
  expect_match(ui, "etc/passwd", fixed = TRUE)
  expect_false(grepl("<script", ui, fixed = TRUE))
  ui <- as.character(helpPageUI("<script>alert(1)</script>"))
  expect_false(grepl("<script>", ui, fixed = TRUE))
})

test_that("plain text stripping decodes entities and collapses whitespace", {
  expect_equal(helpPlainText("<p>a &amp; b</p>\n\n<p>c&nbsp;d</p>"), "a & b c d")
  expect_equal(helpSlug("The effect site &amp; ke0!"), "the-effect-site-ke0")
})

test_that("search finds pages and ranks title matches first", {
  index <- helpSearchIndex()
  expect_true(all(nchar(index$text) > 0))

  hits <- helpSearch("propofol", index)
  expect_true(nrow(hits) > 3)
  expect_equal(hits$id[1], "drugs/propofol")
  expect_true("models/interaction" %in% hits$id)
  expect_true(all(nzchar(hits$snippet[hits$id != "drugs/propofol"]) | hits$tier[hits$id != "drugs/propofol"] >= 3))

  expect_equal(nrow(helpSearch("Eleveld", index)), nrow(helpSearch("eleveld", index)))
  expect_true("drugs/remifentanil" %in% helpSearch("Kim", index)$id)
})

test_that("search finds the drugs and the gas engine without fitting every drug model", {
  # Fitting every model at the reference patients made the first search take
  # half a minute, so long that it looked broken; the index reads a drug
  # page's words (title, units, citation, narrative) without fitting.
  local({
    fits <- 0
    local_mocked_bindings(getDrugPK = function(...) {
      fits <<- fits + 1
      stop("the search fitted a model")
    })
    text <- helpPageSearchText("drugs/remifentanil")
    expect_equal(fits, 0)
    expect_match(text, "Remifentanil", fixed = TRUE)
    expect_match(text, "mcg/kg/min", fixed = TRUE)
    expect_match(text, "Kim", fixed = TRUE)
    expect_match(helpPageSearchText("drugs/index"), "Sevoflurane", fixed = TRUE)
  })

  index <- helpSearchIndex()
  expect_equal(helpSearch("sevoflurane", index)$id[1], "drugs/sevoflurane")
  gasman <- helpSearch("GasMan", index)$id
  expect_true(all(c("models/gas-differences", "models/gas-engine", "drugs/sevoflurane") %in% gasman))
})

test_that("search reads the written pages without building their generated blocks", {
  # The physiology page's generated tables took 24 s of a first search of 36 s,
  # and the bibliography, which runs every model at six patients, 4.7 s
  # (2026-11-28); the index reads only the words written for each page.
  local({
    local_mocked_bindings(
      helpExpandGenerated = function(...) stop("the search built a generated block"),
      helpReferencesHTML = function(...) stop("the search built the bibliography"))
    expect_match(helpPageSearchText("models/physiology"), "altitude", ignore.case = TRUE)
    expect_false(grepl("generated:", helpPageSearchText("models/pregnancy"), fixed = TRUE))
    expect_true(nzchar(helpPageSearchText("references")))
  })
  index <- helpSearchIndex()
  expect_true("models/physiology" %in% helpSearch("altitude", index)$id)
  expect_true("references" %in% helpSearch("Pharmacokinetic models in the drug library", index)$id)
})

test_that("search is safe with short, empty and regex-like terms", {
  index <- helpSearchIndex()
  expect_equal(nrow(helpSearch("", index)), 0)
  expect_equal(nrow(helpSearch("p", index)), 0)
  expect_equal(nrow(helpSearch(NULL, index)), 0)
  expect_equal(nrow(helpSearch("xyzzyqwv", index)), 0)
  expect_equal(nrow(helpSearch("(", index)), 0)
  expect_error(helpSearch(".*[", index), NA)
  expect_true(nrow(helpSearch("mcg/kg/min", index)) > 0)
  expect_true(nrow(helpSearch("1:30", index)) > 0)
})

test_that("search results render with highlighted snippets", {
  hits <- helpSearch("laryngoscopy", helpSearchIndex())
  ui <- as.character(helpSearchResultsUI("laryngoscopy", hits))
  expect_match(ui, "<mark>laryngoscopy</mark>", fixed = TRUE)
  expect_match(ui, 'data-help-page="models/interaction"', fixed = TRUE)
  none <- as.character(helpSearchResultsUI("qqqq", hits[0, ]))
  expect_match(ui, "match", fixed = TRUE)
  expect_match(none, "Nothing found", fixed = TRUE)
})

test_that("highlighting marks the term on the plain text, not inside HTML entities", {
  expect_equal(helpHighlight("a & amp b", "amp"), "a &amp; <mark>amp</mark> b")
  expect_equal(helpHighlight("Propofol and propofol", "propofol"),
               "<mark>Propofol</mark> and <mark>propofol</mark>")
  expect_equal(helpHighlight("x < y", "lt"), "x &lt; y")
  expect_equal(helpHighlight("1:30 or 1:30", "1:30"), "<mark>1:30</mark> or <mark>1:30</mark>")
  expect_equal(helpHighlight("none here", "zzz"), "none here")
})

test_that("the sidebar lists every page once and marks the current one", {
  reg <- helpPageRegistry()
  nav <- as.character(helpSidebarNav(reg, "models/effect-site"))
  for (id in reg$id) {
    expect_equal(lengths(regmatches(nav, gregexpr(sprintf('data-help-page="%s"', id), nav, fixed = TRUE))), 1,
                 info = id)
  }
  expect_match(nav, 'aria-current="page"', fixed = TRUE)
  expect_equal(lengths(regmatches(nav, gregexpr('aria-current="page"', nav, fixed = TRUE))), 1)
  # The current page's section and "Getting started" are open; the drug list is not
  expect_match(nav, "<details class=\"help-nav-section\" open>\\s*<summary>\\s*Models and methods")
  expect_false(grepl("<details class=\"help-nav-section\" open>\\s*<summary>\\s*Drug library", nav))
})

test_that("the drug library lists its drugs alphabetically, whatever the CSV order", {
  dd <- getDrugDefaultsGlobal()
  sorted <- function(x) identical(x, x[order(tolower(x), x, method = "radix")])
  titles <- function(reg) reg$title[reg$section == "drugs" & reg$id != "drugs/index"]

  # The sidebar, after the "All drugs" page
  reg <- helpPageRegistry(dd)
  drugIds <- reg$id[reg$section == "drugs"]
  expect_equal(drugIds[1], "drugs/index")
  expect_true(sorted(titles(reg)))
  expect_setequal(titles(reg), helpDrugTitle(dd$Drug))

  # Still sorted when the CSV is shuffled or a drug is appended at the end
  shuffled <- dd[rev(seq_len(nrow(dd))), ]
  expect_true(sorted(titles(helpPageRegistry(shuffled))))
  appended <- rbind(dd, transform(dd[dd$Drug == "propofol", ], Drug = "aardvarkine"))
  expect_equal(titles(helpPageRegistry(appended))[1], "Aardvarkine")

  # Each table on the "All drugs" page
  html <- helpDrugIndexHTML(shuffled)
  tables <- regmatches(html, gregexpr("<tbody>.*?</tbody>", html))[[1]]
  expect_length(tables, 2)
  for (tb in tables) {
    linked <- regmatches(tb, gregexpr('<tr><td><a href="#" data-help-page="drugs/[^"]+">', tb))[[1]]
    drugs <- sub('.*drugs/([^"]+)">$', "\\1", linked)
    expect_gt(length(drugs), 1)
    expect_true(sorted(helpDrugTitle(drugs)))
  }
})

test_that("the Help panel UI builds", {
  ui <- as.character(helpNavPanel())
  expect_match(ui, "help_search", fixed = TRUE)
  expect_match(ui, "help_content", fixed = TRUE)
  expect_match(ui, "help_nav", fixed = TRUE)
})

test_that("help inputs are excluded from URL bookmarks", {
  expect_true(all(c("mainNav", "help_goto", "help_search", "help_scenario_load") %in% bookmarksToExclude))
})

test_that("formatting helpers are tidy", {
  expect_equal(helpFormatNumber(c(1234.5678, 0.000123456, NA, 0, Inf)),
               c("1,230", "0.000123", "—", "0", "—"))
  expect_equal(helpReferenceShort("Minto CF et al., Anesthesiology 1997;86:10-23. https://pubmed.ncbi.nlm.nih.gov/9009935/"),
               "Minto CF et al., Anesthesiology 1997;86:10-23.")
  expect_equal(helpDrugTitle(c("nitrousOxide", "propofol")), c("Nitrous Oxide", "Propofol"))
  expect_match(helpPageLink("faq"), '<a href="#" data-help-page="faq">Frequently asked questions</a>', fixed = TRUE)
})

test_that("a generated-block marker is replaced, and an unknown one is an error", {
  text <- "Before.\n\n<!-- generated: route-table -->\n\nAfter."
  out <- helpExpandGenerated(text)
  expect_false(grepl("<!--", out, fixed = TRUE))
  expect_match(out, "| Drug | Oral (PO) |", fixed = TRUE)
  expect_match(out, "^Before\\.")
  expect_match(out, "After\\.$")
  expect_identical(helpExpandGenerated("No marker here."), "No marker here.")
  expect_error(helpExpandGenerated("<!-- generated: no-such-block -->"), "no-such-block")
})

# The Open TCI page's figure is drawn from lbmJames() and ffmAlSallami(), so
# its marked peak and zero are the function's, not quoted numbers: the James
# lean body mass of a woman peaks at a BMI of 36.1 and is zero at 72.3,
# whatever her height.
test_that("the Open TCI page draws the James parabola from the model", {
  html <- helpPageHTML("opentci")
  expect_false(grepl("<!--", html, fixed = TRUE))
  expect_match(html, "<figure class=\"help-figure\">\n<svg", fixed = FALSE)
  expect_match(html, "Peak, 49.5 kg at BMI 36.1", fixed = TRUE)
  expect_match(html, "Zero at BMI 72.3", fixed = TRUE)
  expect_match(html, "Above BMI 35", fixed = TRUE)
  # One HTML block: commonmark wraps nothing inside the figure in a paragraph
  figure <- regmatches(html, regexpr("(?s)<figure.*?</figure>", html, perl = TRUE))
  expect_false(grepl("<p>", sub("(?s)<figcaption>.*", "", figure, perl = TRUE), fixed = TRUE))
  # The investigator pass links the caption's names but not the SVG's labels
  ui <- as.character(helpPageUI("opentci"))
  svg <- regmatches(ui, regexpr("(?s)<svg.*?</svg>", ui, perl = TRUE))
  expect_false(grepl("investigator-link", svg, fixed = TRUE))
  expect_match(ui, "<figcaption>.*investigator-link.*</figcaption>")
  # The history page links to it
  expect_true("opentci" %in% helpLinkTargets(helpReadMarkdown("history"))$pages)
})

# The absorption page's route table is generated from the drug library.  This
# checks the rendered page against the library independently of the generator:
# every drug offering a PO, IM or IN unit has a row, each route's cell lists
# exactly the units offered for that route (repeating forms aside), and no
# other drug is listed.  An audit found the hand-written table it replaced
# missing ten of the drug-route pairs on offer.
test_that("the absorption page lists every oral, intramuscular and intranasal unit offered", {
  dd <- getDrugDefaultsGlobal()
  html <- helpPageHTML("models/absorption")
  tables <- regmatches(html, gregexpr("(?s)<table>.*?</table>", html, perl = TRUE))[[1]]
  routeTable <- tables[grepl("Intranasal (IN)", tables, fixed = TRUE)]
  expect_length(routeTable, 1)
  rows <- regmatches(routeTable, gregexpr("(?s)<tr>.*?</tr>", routeTable, perl = TRUE))[[1]][-1]
  cells <- lapply(rows, function(r) {
    td <- regmatches(r, gregexpr("(?s)<td[^>]*>.*?</td>", r, perl = TRUE))[[1]]
    trimws(gsub("<[^>]+>", "", td))
  })
  listed <- vapply(cells, `[`, "", 1)
  unitsIn <- function(cell) {
    cell <- trimws(sub("\\s*\\(.*\\)$", "", cell))
    if (cell %in% c("", "—")) character(0) else strsplit(cell, ", ", fixed = TRUE)[[1]]
  }

  column <- c(PO = 2, SL = 3, IM = 4, IN = 5, RA = 6, SC = 7, TD = 8)
  expected <- character(0)
  for (i in seq_len(nrow(dd))) {
    units <- dd$Units[[i]]
    units <- units[!is.na(units) & nzchar(units)]
    units <- unique(sub(" (qd|bid|tid|qid|q4h|qam|qpm|qwk|q2wk|q4wk)$", "", units))
    route <- doseRoute(units)
    if (!any(route %in% names(column))) next
    title <- helpDrugTitle(dd$Drug[i])
    expected <- c(expected, title)
    row <- which(listed == title)
    expect_length(row, 1)
    if (length(row) != 1) next
    for (r in names(column)) {
      expect_setequal(unitsIn(cells[[row]][column[[r]]]), units[route == r])
    }
  }
  expect_setequal(listed, expected)

  # The qualifications the old hand-written table carried are still there
  cellOf <- function(drug, r) cells[[which(listed == helpDrugTitle(drug))]][column[[r]]]
  expect_match(cellOf("gabapentin", "PO"), "saturable absorption", fixed = TRUE)
  expect_match(cellOf("amiodarone", "PO"), "constant daily rate", fixed = TRUE)
  expect_false(grepl("saturable", cellOf("oxycodone", "PO"), fixed = TRUE))
  expect_match(cellOf("insulinLispro", "SC"), "insulin pump", fixed = TRUE)
})

# The Cautions page tells the user which drugs each Patient Profile field
# reaches.  A model that names the field in its signature must be in the
# list, or the user is told the field has no effect when it does (an audit of
# 2026-10-12 found three renal drugs and three CYP2D6 drugs missing).
test_that("the cautions page names every model that reads a patient field", {
  text <- tolower(helpPlainText(helpMarkdownToHTML(helpExpandGenerated(
    paste(readLines(system.file("app-help", "cautions.md", package = "stanpumpR"), warn = FALSE),
          collapse = "\n")))))
  # Infection was built ahead of its first reader (R/infection.R), so it has
  # none yet; once a drug reads it, this test takes it like any other field
  waiting <- c(if (length(patientFieldReaders("infection")) == 0) "infection",
               if (length(patientFieldReaders("ethnicity")) == 0) "ethnicity")
  for (arg in setdiff(names(HELP_FIELD_READER_ROWS), waiting)) {
    # a candidate model is read through its drug's name (R/modelSelection.R)
    drugs <- setdiff(getDrugDefaultsGlobal()$Drug, modelCandidates())
    readers <- Filter(function(drug) helpDrugDeclares(drug, arg), drugs)
    expect_gt(length(readers), 0, label = arg)
    for (drug in readers) {
      # by its name or, for a camel-case name, the title the help shows
      # ("magnesiumSulfate" is "Magnesium Sulfate")
      expect_true(grepl(tolower(drug), text, fixed = TRUE) ||
                    grepl(tolower(helpDrugTitle(drug)), text, fixed = TRUE),
                  info = paste(drug, "reads", arg, "but the cautions page does not say so"))
    }
  }
})

# The table is generated from the model signatures; this holds it to them
# row by row, so a field added to the Patient Profile without a row, or a row
# whose count disagrees with its readers, fails here.
test_that("the field-readers table has one row per field, counted from the models", {
  page <- paste(readLines(system.file("app-help", "cautions.md", package = "stanpumpR"),
                          warn = FALSE), collapse = "\n")
  expect_match(page, "<!-- generated: field-readers-table -->", fixed = TRUE)
  table <- helpFieldReadersTableMarkdown()
  lines <- strsplit(table, "\n", fixed = TRUE)[[1]][-(1:2)]
  # the table's fields are the tooltip's plus the two read without a tip,
  # so a field added to the Patient Profile cannot be left out of the table
  expect_setequal(names(HELP_FIELD_READER_ROWS),
                  c(names(PATIENT_FIELD_LABELS), "pregnant", "osmolality"))
  expect_length(lines, length(HELP_FIELD_READER_ROWS))
  for (i in seq_along(HELP_FIELD_READER_ROWS)) {
    arg <- names(HELP_FIELD_READER_ROWS)[i]
    cells <- trimws(strsplit(lines[i], "|", fixed = TRUE)[[1]])[-1]
    expect_equal(cells[1], HELP_FIELD_READER_ROWS[[arg]])
    readers <- patientFieldReaders(arg)
    expect_equal(as.integer(cells[2]), length(readers), info = arg)
    for (drug in readers)
      expect_match(cells[3], sprintf("(help:drugs/%s)", drug), fixed = TRUE,
                   info = paste(arg, drug))
  }
})

# The genotype paragraphs of the covariates page explain each enzyme's
# effect drug by drug, so unlike the patient profile and the glossary they
# still name the readers; this keeps them complete.
test_that("the covariates page's genotype paragraphs name every reader", {
  lines <- readLines(system.file("app-help", "models", "covariates.md", package = "stanpumpR"),
                     warn = FALSE)
  leads <- c(cyp2d6 = "**CYP2D6 phenotype**", cyp2c19 = "**CYP2C19 phenotype**",
             cyp2c9 = "**CYP2C9 diplotype**", cyp2b6 = "**CYP2B6 phenotype**")
  for (field in names(leads)) {
    paragraph <- tolower(lines[startsWith(lines, leads[[field]])])
    expect_length(paragraph, 1)
    for (drug in patientFieldReaders(field))
      expect_true(grepl(tolower(drug), paragraph, fixed = TRUE) ||
                    grepl(tolower(helpDrugTitle(drug)), paragraph, fixed = TRUE),
                  info = paste(drug, "reads", field, "but covariates.md does not say so"))
  }
})
