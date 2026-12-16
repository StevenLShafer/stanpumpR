# Build inst/extdata/doseStrengths.csv: the strengths a patient can actually be given, by drug and route.
#
# Steven L. Shafer, 2026-12-15 (typed in the TDM session, relayed to the Paper management session): "scan the
# package inserts and prepare a file of all doses sizes for all drugs where dose size is an integer of available
# doses. IV drugs can be given in non integer units, but other drugs are constrained be integer units."  Suggest a
# schedule (R/tdm-schedule.R) rounds each dose to a step; decision 6 of docs/tdm-dose-schedule.md asks whether the
# steps should come from the labels.  This file answers it for every route but IV: a dose by mouth, under the
# tongue, by injection from a prefilled device or through the skin is a sum of whole units of the marketed
# strengths.  Nothing in the app reads it yet.
#
# WHERE THE STRENGTHS COME FROM.  Each label's own Structured Product Labeling (SPL), the XML that FDA holds and
# DailyMed serves, from which the PDF in papers/labels/ is rendered.  Its product data elements give every product's
# dosage form, route, the strength of each active ingredient (numerator and denominator: 25 mg per 1 tablet, 5 mg
# per 1 mL) and the basis of that strength (classCode ACTIB: the ingredient as named; ACTIM: the active moiety, the
# substance being a salt), and for a tablet its score count (SPLSCORE, 2 for a single score line).  So nothing here
# is typed from memory or from a PDF's text layer.
#   1. A drug's labels are its rows of inst/extdata/fdaLabels.csv (status `label`).  A `dailymed` row carries its
#      set id; an `archive` or `drugsatfda` row is matched to a set id through openFDA by its application number,
#      the most recent SPL of that application.  The SPL used can therefore be newer than the archived PDF: its
#      set id and version are recorded, and the strengths are those marketed now.
#   2. A route the drug's own labels do not cover (an oral form of a drug whose model, and so whose label, is
#      intravenous) is looked up on openFDA by the labels' generic name and the route, preferring an NDA or BLA
#      (the reference product) to an ANDA, the most recent first.  Such a row says `source: openfda search`.
#   3. A route still without a product is a row with `status: label_not_obtained` and the reason.
#
# WHAT IS NOT HERE.  The label's maximum single and daily dose (section 2) is prose, not product data, so
# `max_dose` is left blank.  Whether a label permits splitting a scored tablet is in its text; `divisible` here is
# the score count and the form only.
#
# PENS.  A multi-dose pen's dial step and its largest single injection are in the label's text (section 2 and the
# Instructions for Use), not its product data, so they were read from each label PDF in papers/labels/ and typed into
# PEN_DEVICES below, one row per device (Steven L. Shafer, 2026-12-15, relayed by the TDM session: "Yes on the pen
# dose": a pen gives any multiple of its dial step up to its label maximum).  Each becomes a row with dosage_form
# `pen`, the device in `product`, and two numeric columns the schedule's rounding reads, `pen_step` and `pen_max`,
# blank on every other row.  Both are in the drug's own dose unit (Apokyn in mg, its 0.1 mL dial being 1 mg), and an
# insulin's are its literal dial units: the U-200 Tresiba FlexTouch steps 2 units, not 1 rescaled by concentration.
# A fixed-dose pen (Byetta, each Mounjaro KwikPen, the 1 mg and 2 mg Ozempic pens) has pen_step = pen_max, the one
# dose it gives; the Ozempic pen that gives 0.25 mg or 0.5 mg, a set of two fixed doses, has both blank and says so.
# A single-dose pen (Trulicity, Mounjaro's single-dose pens) is already a whole unit and is not listed.  A pen whose
# label is not in papers/labels/ (the insulin glargine pens, Lantus and Toujeo: papers/pending-work.csv) is left out
# rather than guessed.  So is Soliqua 100/33's, whose label is here (the TDM session, 2026-12-15: "leave it out, with
# a note"): it dials in 1-unit steps from 15 to 60 units of insulin glargine, and (1) it is a fixed-ratio combination
# (100 U glargine and 33 mcg lixisenatide per mL), so a row of lixisenatide would imply it can be dosed alone on this
# pen; (2) its 15-unit minimum is a floor pen_step and pen_max cannot express, they meaning step, 2 step, ... up to
# max; and (3) in lixisenatide's dose unit a unit is 0.33 mcg and 60 units 19.8 mcg, which the label rounds to 20, not
# a whole number of steps.  A pen with a real dose floor would need a pen_min column; nothing needs one yet.
#
# Rerun:  Rscript data-raw/doseStrengths.R [--refresh]   (network: api.fda.gov and dailymed.nlm.nih.gov).  Every
# response is cached under DOSE_STRENGTHS_CACHE (default %LOCALAPPDATA%/stanpumpR-spl-cache) and reused for
# DOSE_STRENGTHS_MAX_AGE_DAYS (default 30); --refresh downloads everything again.  A request that fails is never read
# as "no product": the route is written `fetch_failed`, the failures are listed, and the script exits with status 1.

`%||%` <- function(a, b) if (is.null(a)) b else a

suppressPackageStartupMessages({
  library(xml2)
  library(jsonlite)
})

root <- if (file.exists("DESCRIPTION")) "." else ".."
dd <- read.csv(file.path(root, "inst/extdata/drugDefaults_global.csv"), stringsAsFactors = FALSE, check.names = FALSE)
dd <- dd[!is.na(dd$Category) & nzchar(trimws(dd$Category)), ]
fl <- read.csv(file.path(root, "inst/extdata/fdaLabels.csv"), stringsAsFactors = FALSE, colClasses = "character")
cache <- Sys.getenv("DOSE_STRENGTHS_CACHE",
                    file.path(Sys.getenv("LOCALAPPDATA", tempdir()), "stanpumpR-spl-cache"))
dir.create(cache, showWarnings = FALSE, recursive = TRUE)
ns <- c(v = "urn:hl7-org:v3")
# a combination product (Coartem, Zosyn) is dosed as the product, so its rows are multi-ingredient; every other
# drug takes single-ingredient products only (liraglutide's search also finds Xultophy, with insulin degludec)
cp <- readLines(file.path(root, "R/combination-products.R"), warn = FALSE)
# the components each combination is dosed in: its `shares` or `mg` vector (Paxlovid: nirmatrelvir only)
COMBINATION_COMPONENTS <- local({
  env <- new.env()
  eval(parse(text = paste(cp, collapse = "\n")), envir = env)
  lapply(get("COMBINATION_PRODUCTS", envir = env), function(x) names(x$shares %||% x$mg))
})
COMBINATIONS <- sub("^\\s*([A-Za-z0-9]+)\\s*=\\s*list\\(.*$", "\\1",
                    grep("^  [A-Za-z0-9]+ = list\\(", cp, value = TRUE))

# ------------------------------------------------------------------ routes from the Units column
SCHEDULES <- c("qd", "bid", "tid", "qid", "q4h", "qam", "qpm", "qwk", "q2wk", "q4wk")
ROUTE_WORDS <- c("PO", "SL", "IM", "IN", "SC", "RA", "TD")

unitRoute <- function(u) {
  w <- strsplit(trimws(u), "\\s+")[[1]]
  r <- intersect(w, ROUTE_WORDS)
  if (length(r)) r[1] else "IV"
}

unitForm <- function(u) {
  w <- toupper(strsplit(trimws(u), "\\s+")[[1]])
  if (any(w %in% c("ER", "XR"))) return("extended")
  if ("DR" %in% w) return("delayed")
  if ("LIQUID" %in% w) return("liquid")
  if ("TABLET" %in% w) return("tablet")
  "any"
}

# the SPL's route and form, in stanpumpR's words
SPL_ROUTE <- c(ORAL = "PO", ENTERAL = "PO", "PERCUTANEOUS ENDOSCOPIC GASTROSTOMY" = "PO", SUBLINGUAL = "SL", BUCCAL = "SL", INTRAMUSCULAR = "IM", NASAL = "IN",
               SUBCUTANEOUS = "SC", TRANSDERMAL = "TD", INTRAVENOUS = "IV", EPIDURAL = "RA", INFILTRATION = "RA",
               PERINEURAL = "RA", INTRATHECAL = "RA", INTRACAUDAL = "RA", "INTRA-ARTICULAR" = "RA",
               SUBMUCOSAL = "RA", INTRADERMAL = "RA")

formClass <- function(form) {
  f <- toupper(form)
  if (grepl("INJECTION|INJECTABLE", f)) return("injection")
  # a capsule or tablet is a whole unit whatever it holds ("CAPSULE, LIQUID FILLED"; CodeRabbit, PR #1331)
  if (grepl("^(CAPSULE|TABLET)", f))
    return(if (grepl("EXTENDED RELEASE|PROLONGED|SUSTAINED", f)) "extended" else
           if (grepl("DELAYED RELEASE|ENTERIC", f)) "delayed" else "immediate")
  if (grepl("EXTENDED RELEASE|PROLONGED|SUSTAINED", f)) return("extended")
  if (grepl("DELAYED RELEASE|ENTERIC", f)) return("delayed")
  if (grepl("SOLUTION|SUSPENSION|ELIXIR|SYRUP|LIQUID|EMULSION|CONCENTRATE|DROPS", f) &&
      !grepl("FOR SUSPENSION|FOR SOLUTION", f)) return("liquid")
  "immediate"
}

# ------------------------------------------------------------------ network, cached
REFRESH <- "--refresh" %in% commandArgs(trailingOnly = TRUE)
MAX_AGE_DAYS <- as.numeric(Sys.getenv("DOSE_STRENGTHS_MAX_AGE_DAYS", "30"))
failures <- character(0)       # every request that failed; a route searched while one failed is `fetch_failed`
getCached <- function(url, file) {
  path <- file.path(cache, file)
  stale <- !file.exists(path) || file.size(path) == 0 || REFRESH ||
    difftime(Sys.time(), file.mtime(path), units = "days") > MAX_AGE_DAYS
  if (stale) {
    status <- tryCatch({ utils::download.file(url, paste0(path, ".part"), quiet = TRUE, mode = "wb"); "ok" },
                       error = function(e) conditionMessage(e), warning = function(w) conditionMessage(w))
    if (!identical(status, "ok")) {
      unlink(paste0(path, ".part"))
      # openFDA answers a search with no hits with HTTP 404; that is an empty result, not a failure
      if (!grepl("404", status)) failures <<- c(failures, sprintf("%s (%s)", url, status))
      return(NULL)
    }
    file.rename(paste0(path, ".part"), path)
    Sys.sleep(0.25)                      # openFDA allows 240 requests a minute without a key
  }
  path
}

openfda <- function(search, tag) {
  url <- sprintf("https://api.fda.gov/drug/label.json?search=%s&limit=100", utils::URLencode(search, reserved = FALSE))
  p <- getCached(url, sprintf("openfda-%s.json", gsub("[^A-Za-z0-9]+", "_", tag)))
  if (is.null(p)) return(NULL)
  r <- tryCatch(fromJSON(p, simplifyVector = FALSE)$results, error = function(e) NULL)
  if (!length(r)) return(NULL)
  r
}

rankResults <- function(res, preferReference = TRUE) {
  if (!length(res)) return(list())
  app <- vapply(res, function(r) paste(unlist(r$openfda$application_number), collapse = " "), "")
  eff <- vapply(res, function(r) if (is.null(r$effective_time)) "" else r$effective_time, "")
  ref <- grepl("NDA|BLA", app) & !grepl("^ANDA", app)
  res[order(-(ref & preferReference), -as.numeric(substr(paste0(eff, "00000000"), 1, 8)))]
}

pickLatest <- function(res, preferReference = TRUE) {
  if (!length(res)) return(NULL)
  app <- vapply(res, function(r) paste(unlist(r$openfda$application_number), collapse = " "), "")
  eff <- vapply(res, function(r) if (is.null(r$effective_time)) "" else r$effective_time, "")
  ref <- grepl("NDA|BLA", app) & !grepl("^ANDA", app)
  o <- order(-(ref & preferReference), -as.numeric(substr(paste0(eff, "00000000"), 1, 8)))
  res[[o[1]]]
}

# An application's SPLs include repackagers', which list a subset of its strengths (Eliquis's NDA 202155 has one with
# a single strength; the Dilantin SPL revised most, version 11, is A-S Medication's with only the 100 mg capsule).
# A repackager cannot add a strength, so the union of the application's SPLs is what it markets; only SPLs published
# in the last RECENT_YEARS count, so that a strength since discontinued does not return from an old repackager
# listing, and at most MAX_SPLS of them, the most recent first.
RECENT_YEARS <- 5
MAX_SPLS <- 15
setidsForApplication <- function(app) {
  a <- gsub("\\s+", "", app)
  if (!nzchar(a)) return(character(0))
  p <- getCached(sprintf("https://dailymed.nlm.nih.gov/dailymed/services/v2/spls.json?application_number=%s&pagesize=100", a),
                 sprintf("dm-app-%s.json", a))
  if (is.null(p)) return(character(0))
  d <- tryCatch(fromJSON(p, simplifyVector = FALSE)$data, error = function(e) NULL)
  if (!length(d)) return(character(0))
  when <- as.Date(vapply(d, function(x) x$published_date %||% "", ""), format = "%b %d, %Y")
  keep <- !is.na(when) & when >= Sys.Date() - 365.25 * RECENT_YEARS
  if (!any(keep)) keep <- seq_along(d) == which.max(when)
  o <- order(when, decreasing = TRUE)
  o <- o[keep[o]]
  vapply(d[head(o, MAX_SPLS)], function(x) x$setid, "")
}
setidForApplication <- function(app) {
  a <- gsub("\\s+", "", app)
  if (!nzchar(a)) return(NULL)
  p <- getCached(sprintf("https://dailymed.nlm.nih.gov/dailymed/services/v2/spls.json?application_number=%s&pagesize=100", a),
                 sprintf("dm-app-%s.json", a))
  if (is.null(p)) return(NULL)
  d <- tryCatch(fromJSON(p, simplifyVector = FALSE)$data, error = function(e) NULL)
  if (!length(d)) return(NULL)
  v <- vapply(d, function(x) as.numeric(x$spl_version %||% 0), 0)
  list(setid = d[[which.max(v)]]$setid, generic = character(0))
}

squish <- function(x) gsub("\\s+", " ", trimws(x))
UNIT_NAMES <- c(ug = "mcg", meq = "mEq", "[iU]" = "U", "[IU]" = "IU")
unitName <- function(u) if (!is.na(u) && u %in% names(UNIT_NAMES)) unname(UNIT_NAMES[u]) else u

splProducts <- function(setid) {
  p <- getCached(sprintf("https://dailymed.nlm.nih.gov/dailymed/services/v2/spls/%s.xml", setid),
                 sprintf("spl-%s.xml", setid))
  if (is.null(p)) return(NULL)
  doc <- tryCatch(read_xml(p), error = function(e) NULL)
  if (is.null(doc)) return(NULL)
  version <- xml_attr(xml_find_first(doc, "/v:document/v:versionNumber", ns), "value")
  out <- list()
  # every product, and every part of a kit, with the route of the product it belongs to
  for (mp in xml_find_all(doc, "//v:subject/v:manufacturedProduct", ns)) {
    route <- unique(xml_attr(xml_find_all(mp, ".//v:consumedIn//v:routeCode", ns), "displayName"))
    top <- xml_find_first(mp, "./v:manufacturedProduct", ns)
    if (inherits(top, "xml_missing")) next
    nodes <- c(list(top), as.list(xml_find_all(top, ".//v:partProduct", ns)))
    for (j in seq_along(nodes)) {
      pr <- nodes[[j]]
      ings <- xml_find_all(pr, "./v:ingredient[@classCode='ACTIB' or @classCode='ACTIM' or @classCode='ACTIR']", ns)
      ings <- ings[!tolower(xml_attr(xml_find_first(ings, "./v:quantity/v:numerator", ns), "unit")) %in% c("ml", "l")]
      if (!length(ings)) next
      one <- lapply(ings, function(ing) {
        num <- xml_find_first(ing, "./v:quantity/v:numerator", ns)
        den <- xml_find_first(ing, "./v:quantity/v:denominator", ns)
        list(substance = squish(xml_text(xml_find_first(ing, "./v:ingredientSubstance/v:name", ns))),
             moiety = squish(xml_text(xml_find_first(ing, ".//v:activeMoiety/v:activeMoiety/v:name", ns))),
             basis = xml_attr(ing, "classCode"),
             value = squish(xml_attr(num, "value")), unit = unitName(xml_attr(num, "unit")),
             perValue = xml_attr(den, "value"), perUnit = xml_attr(den, "unit"))
      })
      score <- xml_attr(xml_find_first(mp, ".//v:characteristic[v:code/@code='SPLSCORE']/v:value", ns), "value")
      pkg <- unique(xml_attr(xml_find_all(pr, "./v:asContent//v:containerPackagedProduct/v:formCode", ns), "displayName"))
      # the volume in the innermost container ("3 mL in 1 SYRINGE"), to tell a multi-dose pen from a single dose
      vol <- xml_find_first(pr, "./v:asContent/v:quantity/v:numerator", ns)
      volume <- if (!inherits(vol, "xml_missing") && tolower(xml_attr(vol, "unit") %||% "") == "ml")
        suppressWarnings(as.numeric(xml_attr(vol, "value"))) else NA_real_
      out[[length(out) + 1]] <- list(
        product = squish(paste(xml_text(xml_find_all(xml_find_first(pr, "./v:name", ns), ".//text()")), collapse = " ")),
        form = xml_attr(xml_find_first(pr, "./v:formCode", ns), "displayName"),
        route = route, part = j > 1, score = score, package = paste(pkg[!is.na(pkg)], collapse = "; "), volume = volume,
        ingredients = one)
    }
  }
  list(version = version, products = out)
}

# Products a drug's model is NOT (CodeRabbit, PR #1331): the ingredient alone does not tell regular insulin from
# NPH or a premix, all "insulin human".  `require` and `exclude` are matched against the product name and form.
PRODUCT_RULES <- list(
  insulinRegular = list(require = "SOLUTION", exclude = "U-500|70/30|50/50|75/25"),
  insulinRegularU500 = list(require = "U-500"),
  insulinNPH = list(require = "SUSPENSION", exclude = "70/30|50/50|75/25"),
  insulinHumanMix70 = list(require = "70/30"),
  insulinLispro = list(require = "SOLUTION", exclude = "MIX|50/50|75/25"),
  insulinLisproMix75 = list(require = "75/25"),
  insulinLisproMix50 = list(require = "50/50"),
  insulinAspart = list(require = "SOLUTION", exclude = "MIX|70/30"),
  insulinGlargine = list(require = "SOLUTION"),
  insulinDegludec = list(require = "SOLUTION"))
productAllowed <- function(drug, p) {
  r <- PRODUCT_RULES[[drug]]
  if (is.null(r)) return(TRUE)
  txt <- toupper(paste(p$product, p$form))
  (is.null(r$require) || grepl(r$require, txt)) && (is.null(r$exclude) || !grepl(r$exclude, txt))
}

# A short name a clinician recognises, for the pick list Suggest a schedule will show (Shafer, 2026-12-15: "we will
# ask the clinician to click on acceptable dose (e. g. pill) sizes"): "200 mg tablet (scored)", "25 mg ER capsule",
# "5 mg/mL oral solution", "0.25 mg per 0.5 mL injection".
shortForm <- function(form) {
  f <- tolower(form)
  mod <- if (grepl("extended release", f)) "ER " else if (grepl("delayed release", f)) "DR " else
    if (grepl("orally disintegrating", f)) "orally disintegrating " else if (grepl("chewable", f)) "chewable " else ""
  if (grepl("for suspension|for solution", f) && !grepl("^tablet", f))
    return(if (grepl("for solution", f)) "oral solution (reconstituted)" else "oral suspension (reconstituted)")
  base <- sub(",.*$", "", f)
  if (nzchar(mod) && grepl(trimws(mod), base, fixed = TRUE)) mod <- ""
  base <- switch(base,
    "injection" = "injection", "solution" = "oral solution", "suspension" = "oral suspension",
    "tablet" = if (grepl("for suspension", f)) "tablet for suspension" else "tablet",
    "capsule" = "capsule", "patch" = "patch", "spray" = "spray", "film" = "film", base)
  paste0(mod, base)
}

doseLabel <- function(strength, sunit, per, form, score, liquid, names = character(0), route = "PO") {
  v <- strsplit(strength, " \\+ ")[[1]]
  u <- rep(strsplit(sunit, " \\+ ")[[1]], length.out = length(v))
  # a combination names its components, in alphabetical order: "25 mg carbidopa + 100 mg levodopa"
  num <- if (length(v) > 1 && length(names) == length(v)) {
    o <- order(names)
    paste(paste(v[o], u[o], tolower(names[o])), collapse = " + ")
  } else paste(paste(v, u), collapse = " + ")
  perv <- strsplit(per, " ")[[1]]
  sf <- shortForm(form)
  if (route == "IN") sf <- if (grepl("SPRAY", toupper(form))) "nasal spray" else if (liquid) "nasal solution" else "nasal device"
  if (route != "PO") sf <- sub("^oral ", "", sf)
  if (liquid) return(sprintf("%s/%s%s %s", num, if (perv[1] == "1") "" else paste0(perv[1], " "), perv[2], sf))
  if (length(perv) == 2 && toupper(perv[2]) %in% c("ML", "L") )
    return(sprintf("%s per %s %s %s", num, perv[1], perv[2], sf))
  sc <- suppressWarnings(as.integer(score))
  paste0(num, " ", sf, if (!is.na(sc) && sc >= 2 && formClass(form) == "immediate") " (scored)" else "")
}

# Where the label's strength and the drug's dose unit differ in kind (enoxaparin is dosed in IU and labelled in mg),
# or the dose unit names a salt while the label states the active moiety, say so: the dose must be converted.
MASS <- c("g", "mg", "mcg", "ng")
SALTS <- c("sulfate", "citrate", "chloride", "gluconate", "mofetil", "oxybate", "isavuconazonium", "valganciclovir",
           "aminophylline", "PE")
basisFlag <- function(units, sunit, basis) {
  if (!length(units)) return(NULL)
  uw <- unique(vapply(strsplit(units, "[ /]"), `[`, "", 1))
  su <- strsplit(sunit, " \\+ ")[[1]][1]
  if (is.na(su) || !nzchar(su)) return(NULL)
  out <- NULL
  if (any(!(uw %in% MASS & su %in% MASS) & uw != su & !(uw %in% c("tablet", "capsule"))))
    out <- sprintf("[check] dose unit %s, label strength in %s", paste(uw, collapse = "/"), su)
  if (grepl("moiety", basis) && any(vapply(SALTS, function(z) any(grepl(paste0("\\b", z, "\\b"), units)), TRUE)))
    out <- c(out, "[check] the dose unit names a salt; the label states the active moiety")
  out
}

# ------------------------------------------------------------------ build
BASIS <- c(ACTIB = "ingredient as named", ACTIM = "active moiety", ACTIR = "reference substance")
rows <- list()
addRow <- function(...) rows[[length(rows) + 1]] <<- data.frame(..., stringsAsFactors = FALSE)
cleanNum <- function(x) ifelse(is.na(x), "", x)

for (i in seq_len(nrow(dd))) {
  drug <- dd$Drug[i]
  units <- trimws(strsplit(dd$Units[i], ",")[[1]])
  units <- units[nzchar(units) & !grepl("target$", units)]
  routes <- unique(vapply(units, unitRoute, ""))
  if ("IV" %in% routes) {
    addRow(drug = drug, route = "IV", dose_units = paste(units[vapply(units, unitRoute, "") == "IV"], collapse = " | "),
           status = "continuous", label = "any dose (intravenous)", constraint = "continuous", dosage_form = "", product = "", strength = "",
           strength_unit = "", per = "", substance = "", basis = "", scored = "", divisible = "", increment = "",
           max_dose = "", setid = "", spl_version = "", label_file = "", source = "", package = "",
           note = "intravenous: any dose can be drawn up, so no integer constraint")
  }
  nonIV <- setdiff(routes, "IV")
  if (!length(nonIV)) next

  labs <- fl[fl$drug == drug & fl$status == "label", ]
  spls <- list(); generic <- character(0)
  for (k in seq_len(nrow(labs))) {
    sids <- labs$setid[k]
    if (!nzchar(sids)) {
      m <- regmatches(labs$title[k], regexpr("[0-9a-f]{8}-[0-9a-f]{4}-[0-9a-f]{4}-[0-9a-f]{4}-[0-9a-f]{12}", labs$title[k]))
      sids <- c(m, setidsForApplication(labs$application[k]))
    }
    got <- FALSE
    for (sid in unique(sids[nzchar(sids)])) if (is.null(spls[[sid]])) {
      s <- splProducts(sid)
      if (!is.null(s)) { spls[[sid]] <- c(s, list(file = labs$file[k], source = labs$source[k])); got <- TRUE }
    } else got <- TRUE
    # a set id DailyMed no longer serves (Cozaar's, replaced) falls back to its application's current SPLs
    if (!got) for (sid in setidsForApplication(labs$application[k])) if (is.null(spls[[sid]])) {
      s <- splProducts(sid)
      if (!is.null(s)) spls[[sid]] <- c(s, list(file = labs$file[k], source = labs$source[k]))
    }
  }
  for (sid in names(spls)) for (p in spls[[sid]]$products) for (g in p$ingredients)
    generic <- c(generic, if (nzchar(g$moiety)) g$moiety else g$substance)
  generic <- unique(toupper(generic[nzchar(generic)]))

  # the drug's own moiety among the labels' ingredient names: insulinGlargine's only label is Soliqua (insulin
  # glargine with lixisenatide), and a search for lixisenatide is not a search for glargine (Devin, PR #1331)
  squash <- function(x) gsub("[^A-Z]", "", toupper(x))
  own <- generic[vapply(generic, function(g) { a <- squash(g); b <- squash(drug); nzchar(a) &&
    (grepl(a, b, fixed = TRUE) || grepl(b, a, fixed = TRUE) || grepl(squash(sub(" .*", "", g)), b, fixed = TRUE)) }, TRUE)]
  if (drug %in% COMBINATIONS) own <- generic else if (length(own)) generic <- own
  components <- toupper(COMBINATION_COMPONENTS[[drug]] %||% character(0))

  matches <- function(g, names) {
    nm <- toupper(c(g$moiety, g$substance)); nm <- nm[!is.na(nm) & nzchar(nm)]
    any(vapply(names, function(x) any(grepl(x, nm, fixed = TRUE) | vapply(nm, function(n) grepl(n, x, fixed = TRUE), TRUE)), TRUE))
  }

  noUsLabel <- !nrow(labs) && any(fl$drug == drug & fl$status == "no_us_label" &
                                    !grepl("OTC|over the counter|monograph", fl$note, ignore.case = TRUE))
  noUsNote <- if (noUsLabel) fl$note[fl$drug == drug & fl$status == "no_us_label"][1] else ""
  for (rt in nonIV) {
    rtUnits <- units[vapply(units, unitRoute, "") == rt]
    found <- 0
    failedBefore <- length(failures)
    emit <- function(sid, s, how, allowMulti) {
      n <- 0
      for (p in s$products) {
        # "PARENTERAL" (Humulin R) is any of the injection routes
        rts <- toupper(p$route)
        if ("PARENTERAL" %in% rts) rts <- c(setdiff(rts, "PARENTERAL"), "SUBCUTANEOUS", "INTRAMUSCULAR", "INTRAVENOUS")
        spr <- unname(SPL_ROUTE[rts])
        if (!rt %in% spr) next
        if (length(p$ingredients) > 1 && !allowMulti) next
        if (!productAllowed(drug, p)) next
        if (drug %in% COMBINATIONS) {
          # a kit's part that holds none of the components the product is dosed in (Paxlovid's ritonavir tablet;
          # Paxlovid is entered in mg of nirmatrelvir) is not a dose of it
          if (isTRUE(p$part) && length(components) && !any(vapply(p$ingredients, matches, TRUE, components))) next
        } else if (length(generic)) {
          ok <- vapply(p$ingredients, matches, TRUE, generic)
          # a single-ingredient product must be the drug's own; a combination must contain it (levodopa with
          # carbidopa) -- an oral search for acetaminophen also finds Advil Dual Action
          if (if (length(p$ingredients) > 1) !any(ok) else !all(ok)) next
        }
        fc <- formClass(p$form)
        isTablet <- fc == "immediate" && grepl("^TABLET", toupper(p$form))
        served <- rtUnits[vapply(rtUnits, function(u) {
          f <- unitForm(u); f == "any" || f == fc || (f == "tablet" && isTablet) }, TRUE)]
        ing <- p$ingredients
        perv <- strsplit(trimws(paste0(cleanNum(ing[[1]]$perValue), " ", cleanNum(ing[[1]]$perUnit))), " ")[[1]]
        perMl <- length(perv) == 2 && toupper(perv[2]) == "ML"
        perVol <- suppressWarnings(as.numeric(perv[1]))
        pk <- toupper(p$package %||% "")
        vol <- p$volume %||% NA
        single <- grepl("SINGLE-DOSE|SINGLE-USE|UNIT-DOSE", pk) && !grepl("MULTI-DOSE|MULTIPLE-DOSE", pk)
        deviceForm <- grepl("SYRINGE|AUTO-INJECTOR|AUTOINJECTOR|CARTRIDGE|PEN|APPLICATOR", pk)
        # what the patient is given, by route and presentation (Devin, PR #1331): an oral liquid is measured; a
        # nasal product is a device or a spray, a whole unit; an injection is measured from a multi-dose vial or
        # pen (a device holding more than one dose's volume) and a whole unit from a single-dose syringe, pen,
        # auto-injector or vial, or an extended-release depot, whose strength is then the whole presentation's
        if (fc == "injection" || grepl("INJECTION", toupper(p$form))) {
          multi <- grepl("MULTI-DOSE|MULTIPLE-DOSE", pk) ||
            (deviceForm && !single && perMl && !is.na(vol) && !is.na(perVol) && vol > 1.01 * perVol)
          whole <- !multi && (single || deviceForm || grepl("EXTENDED RELEASE", toupper(p$form)) ||
                              !(perMl && perv[1] == "1"))
          liquid <- !whole
        } else if (rt == "IN") {
          # a nasal spray or a single-use nasal device is a whole unit; a solution from a bottle (cocaine's) is measured
          whole <- grepl("SPRAY|INHALANT", toupper(p$form)) || grepl("SPRAY|APPLICATOR|SINGLE-USE|SINGLE-DOSE|UNIT-DOSE|DEVICE", pk)
          liquid <- !whole
        } else {
          # an oral liquid is measured, and so is a powder or granules reconstituted to a strength per mL; a packet
          # or sachet with a strength of its own is a whole unit (CodeRabbit, PR #1331)
          liquid <- rt == "PO" && (fc == "liquid" ||
            (grepl("FOR SUSPENSION|FOR SOLUTION|POWDER|GRANULE", toupper(p$form)) && !grepl("^TABLET", toupper(p$form)) && perMl))
          whole <- !liquid
        }
        # a regional block is drawn by volume from the vial, whatever the vial holds
        if (rt == "RA" && fc == "injection") { liquid <- TRUE; whole <- FALSE }
        strength <- paste(vapply(ing, function(g) cleanNum(g$value), ""), collapse = " + ")
        sunit <- paste(unique(vapply(ing, function(g) cleanNum(g$unit), "")), collapse = " + ")
        per <- paste0(cleanNum(ing[[1]]$perValue), " ", cleanNum(ing[[1]]$perUnit))
        # a whole presentation stated as a concentration (Apretude: 200 mg/mL in a 3 mL vial) is the whole content
        if (whole && fc == "injection" && perMl && perv[1] == "1" && !is.na(vol) && vol > 1.01) {
          strength <- paste(vapply(ing, function(g) format(signif(as.numeric(g$value) * vol, 6), trim = TRUE), ""), collapse = " + ")
          per <- sprintf("%s mL", format(vol, trim = TRUE))
        }
        sc <- suppressWarnings(as.integer(p$score))
        div <- if (liquid || fc == "injection") "" else if (fc %in% c("extended", "delayed")) "no (modified release)" else
          if (!is.na(sc) && sc >= 2) sprintf("scored (%d parts)", sc) else "no score"
        subst <- paste(vapply(ing, function(g) g$substance, ""), collapse = " + ")
        basis <- paste(unique(unname(BASIS[vapply(ing, function(g) g$basis, "")])), collapse = " + ")
        addRow(drug = drug, route = rt, dose_units = paste(served, collapse = " | "), status = "label",
               label = doseLabel(strength, sunit, per, p$form, p$score, liquid,
                                 vapply(ing, function(g) if (!is.na(g$moiety) && nzchar(g$moiety)) g$moiety else g$substance, ""),
                                 route = rt),
               constraint = if (liquid) "measured" else "integer units",
               dosage_form = p$form, product = p$product, strength = strength, strength_unit = sunit, per = per,
               substance = subst, basis = basis, scored = cleanNum(p$score), divisible = div,
               increment = if (liquid) sprintf("%s %s per %s", strength, sunit, per) else "",
               max_dose = "", setid = sid, spl_version = cleanNum(s$version), label_file = s$file %||% "",
               source = how,
               package = p$package %||% "",
               note = paste(c(if (!length(served)) "no dose unit of this route matches this form",
                              basisFlag(served, sunit, basis),
                              if (fc == "injection" && liquid) "a vial or multi-dose pen: the dose is drawn or dialled; the device's dose steps are not in the product data"),
                            collapse = "; "))
        n <- n + 1
      }
      n
    }
    SPLR <- c(PO = "ORAL", SL = "SUBLINGUAL", IM = "INTRAMUSCULAR", IN = "NASAL", SC = "SUBCUTANEOUS",
              TD = "TRANSDERMAL", RA = "EPIDURAL")
    ALIAS <- c(CEFALEXIN = "CEPHALEXIN")
    base <- toupper(sub("^([a-z]+)[A-Z].*$", "\\1", drug))
    names0 <- unique(c(generic, toupper(drug), base))
    names0 <- unique(ifelse(names0 %in% names(ALIAS), ALIAS[names0], names0))
    if (!length(generic)) generic <- names0
    search <- function(allowMulti) {
      n <- 0
      for (g in names0) {
        ranked <- rankResults(openfda(sprintf('openfda.generic_name:"%s" AND openfda.route:"%s"', g, SPLR[[rt]]),
                                      paste0("gen-", g, "-", rt)))
        # the union of the ten best results: the reference product first, then the generics, which are all that
        # is marketed where the brand has gone (metronidazole's tablets)
        single <- vapply(ranked, function(r) !any(grepl(" AND |,", unlist(r$openfda$generic_name))), TRUE)
        use <- if (allowMulti) ranked else ranked[single]
        # a drug with product rules (regular insulin among NPH and the premixes) looks further down the list
        for (r in head(use, if (is.null(PRODUCT_RULES[[drug]])) 10 else 60)) {
          apps <- unlist(r$openfda$application_number)
          for (sidUse in unique(c(if (length(apps)) setidsForApplication(apps[1]), r$set_id))) {
            s <- splProducts(sidUse)
            if (is.null(s)) next
            s$file <- ""
            n <- n + emit(sidUse, s, sprintf("openfda search (%s)", paste(apps, collapse = " ")), allowMulti)
          }
        }
        if (n) break
      }
      n
    }
    # single-ingredient products first, the drug's own labels then the search, and only then combinations, so
    # that Soliqua does not stand for insulin glargine while Basaglar exists (Devin, PR #1331)
    for (allowMulti in unique(c(drug %in% COMBINATIONS, TRUE))) {
      for (sid in names(spls)) found <- found + emit(sid, spls[[sid]], spls[[sid]]$source, allowMulti)
      # a drug the label index records as having no US label (Lecigon's gel, acenocoumarol) is not searched for:
      # a search by its moiety finds other products (Sinemet, Stalevo), not the one modelled
      if (found == 0 && !noUsLabel) found <- search(allowMulti)
      if (found) break
    }
    if (found == 0)
      addRow(drug = drug, route = rt, dose_units = paste(rtUnits, collapse = " | "),
             status = if (length(failures) > failedBefore) "fetch_failed" else "label_not_obtained",
             label = "", constraint = "", dosage_form = "", product = "", strength = "", strength_unit = "", per = "",
             substance = "", basis = "", scored = "", divisible = "", increment = "", max_dose = "", setid = "",
             spl_version = "", label_file = "", source = "", package = "",
             note = if (noUsLabel) sprintf("no US label (inst/extdata/fdaLabels.csv: %s)", noUsNote) else
               sprintf("no US product by this route found in the drug's labels or on openFDA (searched: %s)",
                       paste(names0, collapse = ", ")))
  }
}

out <- do.call(rbind, rows)
out <- out[!duplicated(out[, c("drug", "route", "status", "dosage_form", "strength", "strength_unit", "per")]), ]
# one pick per label a clinician would see ("500 mg tablet" from a coated and an uncoated tablet is one choice)
out <- out[out$status != "label" | !duplicated(out[, c("drug", "route", "label")]), ]

# ------------------------------------------------------------------ pens
# Read from each label PDF (see PENS in the header), quoted or closely paraphrased in `basis_text`.  `kind`: dial (any
# multiple of step up to max), fixed (one dose per injection), set (a small set of fixed doses; step and max blank).
PEN_DEVICES <- read.csv(text = '
drug,product,strength,strength_unit,per,kind,step,max,label_file,basis_text
insulinLispro,Humalog U-100 KwikPen,100,U,1 mL,dial,1,60,NJ_label-humalog_020563_2025-05-07.pdf,"the U-100 KwikPen dials in 1-unit increments and delivers a maximum dose of 60 units per injection"
insulinLispro,Humalog U-100 Tempo Pen,100,U,1 mL,dial,1,60,NJ_label-humalog_020563_2025-05-07.pdf,"the U-100 Tempo Pen dials in 1-unit increments and delivers a maximum dose of 60 units per injection"
insulinLispro,Humalog Junior KwikPen,100,U,1 mL,dial,0.5,30,NJ_label-humalog_020563_2025-05-07.pdf,"the Junior KwikPen dials in 0.5-unit increments; 0.5 to 30 units in a single injection"
insulinLispro,Humalog U-200 KwikPen,200,U,1 mL,dial,1,60,NJ_label-humalog_020563_2025-05-07.pdf,"the U-200 KwikPen dials in 1-unit increments and delivers a maximum dose of 60 units per injection"
insulinLispro,Humalog U-200 Tempo Pen,200,U,1 mL,dial,1,60,NJ_label-humalog_020563_2025-05-07.pdf,"the U-200 Tempo Pen dials in 1-unit increments and delivers a maximum dose of 60 units per injection"
insulinLisproMix50,Humalog Mix50/50 KwikPen,100,U,1 mL,dial,1,60,NJ_label-humalog-mix50-50_021018_2026-08-10.pdf,"dials in 1 unit increments; 1 to 60 units in a single injection"
insulinLisproMix75,Humalog Mix75/25 KwikPen,100,U,1 mL,dial,1,60,NJ_label-humalog-mix75-25_021017_2026-08-10.pdf,"dials in 1 unit increments; 1 to 60 units in a single injection"
insulinHumanMix70,Humulin 70/30 KwikPen,100,U,1 mL,dial,1,60,NJ_label-humulin-70-30_019717_2026-09-02.pdf,"dials in 1 unit increments; 1 to 60 units in a single injection"
insulinNPH,Humulin N KwikPen,100,U,1 mL,dial,1,60,NJ_label-humulin-n_018781_2025-12-31.pdf,"dials in 1 unit increments; 1 to 60 units in a single injection"
insulinRegularU500,Humulin R U-500 KwikPen,500,U,1 mL,dial,5,300,NJ_label-humulin-r-u500_018780_2026-09-02.pdf,"dials in 5 unit increments and delivers a maximum dose of 300 units per injection"
insulinDegludec,Tresiba FlexTouch U-100,100,U,1 mL,dial,1,80,NJ_label-tresiba_203314_2022-07-20.pdf,"delivers doses in 1 unit increments and can deliver up to 80 units in a single injection"
insulinDegludec,Tresiba FlexTouch U-200,200,U,1 mL,dial,2,160,NJ_label-tresiba_203314_2022-07-20.pdf,"delivers doses in 2 unit increments and can deliver up to 160 units in a single injection"
insulinAspart,NovoLog FlexPen,100,U,1 mL,dial,1,60,NJ_label-novolog_020986_2025-01-22.pdf,"select doses from 1 to 60 units in increments of 1 unit"
insulinAspart,NovoLog FlexTouch,100,U,1 mL,dial,1,80,NJ_label-novolog_020986_2025-01-22.pdf,"dials in 1-unit increments; 1 to 80 units in a single injection"
insulinAspartFiasp,Fiasp FlexTouch,100,U,1 mL,dial,1,80,NJ_label-fiasp_208751_2023-07-25.pdf,"dials in 1 unit increments; 1 to 80 units in a single injection"
liraglutide,Victoza pen,6,mg,1 mL,dial,0.6,1.8,NJ_label-victoza_022341_2025-10-15.pdf,"delivers doses of 0.6 mg, 1.2 mg, or 1.8 mg"
liraglutideWatson,Victoza pen,6,mg,1 mL,dial,0.6,1.8,NJ_label-victoza_022341_2025-10-15.pdf,"delivers doses of 0.6 mg, 1.2 mg, or 1.8 mg"
liraglutideOvergaard,Saxenda pen,6,mg,1 mL,dial,0.6,3,NJ_label-saxenda_206321_2026-06-15.pdf,"only doses of 0.6 mg, 1.2 mg, 1.8 mg, 2.4 mg or 3 mg can be selected"
semaglutide,Ozempic pen (0.25 mg or 0.5 mg doses),2,mg,1 pen,set,,,NJ_label-ozempic-injection_209637_2026-06-10.pdf,"only doses of 0.25 mg or 0.5 mg can be selected with the dose selector"
semaglutide,Ozempic pen (1 mg doses),1,mg,1 dose,fixed,1,1,NJ_label-ozempic-injection_209637_2026-06-10.pdf,"pen delivers doses in 1 mg increments only"
semaglutide,Ozempic pen (2 mg doses),2,mg,1 dose,fixed,2,2,NJ_label-ozempic-injection_209637_2026-06-10.pdf,"pen delivers doses in 2 mg increments only"
exenatide,Byetta 5 mcg pen,5,mcg,1 dose,fixed,5,5,NJ_label-byetta_021773_2025-09-08.pdf,"5 mcg per dose, 60 doses per pen"
exenatide,Byetta 10 mcg pen,10,mcg,1 dose,fixed,10,10,NJ_label-byetta_021773_2025-09-08.pdf,"10 mcg per dose, 60 doses per pen"
tirzepatide,Mounjaro KwikPen 2.5 mg per dose,2.5,mg,1 dose,fixed,2.5,2.5,NJ_label-mounjaro_215866_2026-09-02.pdf,"single-patient-use KwikPen, 4 doses of 2.5 mg"
tirzepatide,Mounjaro KwikPen 5 mg per dose,5,mg,1 dose,fixed,5,5,NJ_label-mounjaro_215866_2026-09-02.pdf,"single-patient-use KwikPen, 4 doses of 5 mg"
tirzepatide,Mounjaro KwikPen 7.5 mg per dose,7.5,mg,1 dose,fixed,7.5,7.5,NJ_label-mounjaro_215866_2026-09-02.pdf,"single-patient-use KwikPen, 4 doses of 7.5 mg"
tirzepatide,Mounjaro KwikPen 10 mg per dose,10,mg,1 dose,fixed,10,10,NJ_label-mounjaro_215866_2026-09-02.pdf,"single-patient-use KwikPen, 4 doses of 10 mg"
tirzepatide,Mounjaro KwikPen 12.5 mg per dose,12.5,mg,1 dose,fixed,12.5,12.5,NJ_label-mounjaro_215866_2026-09-02.pdf,"single-patient-use KwikPen, 4 doses of 12.5 mg"
tirzepatide,Mounjaro KwikPen 15 mg per dose,15,mg,1 dose,fixed,15,15,NJ_label-mounjaro_215866_2026-09-02.pdf,"single-patient-use KwikPen, 4 doses of 15 mg"
apomorphine,APOKYN pen,10,mg,1 mL,dial,1,6,NJ_label-apokyn_021264_2024-10-14.pdf,"the dose is dialled in 0.1 mL (1 mg) steps; doses above 0.6 mL (6 mg) are not recommended"
', stringsAsFactors = FALSE, colClasses = c(step = "numeric", max = "numeric"))

# Which SPL a pen row cites.  Not "the first row of the drug from the same PDF": a PDF without a set id of its own is
# attached to every SPL of its application, a repackager's or a generic's among them, which need not describe the
# device (Devin's review of PR 1344: the Humalog pens cited A-S Medication Solutions' generic lispro SPL, which names
# no Tempo Pen, and the Victoza pens Teva's generic liraglutide).  So: the set id fdaLabels.csv records for the PDF,
# or, where it records none, the manufacturer's own SPL named here; and the SPL must name the brand and the device.
PEN_LABEL_SETIDS <- c(
  "NJ_label-humalog_020563_2025-05-07.pdf" = "c8ecbd7a-0e22-4fc7-a503-faa58c1b6f3f",   # Eli Lilly's HUMALOG
  "NJ_label-victoza_022341_2025-10-15.pdf" = "5a9ef4ea-c76a-4d34-a604-27c5b505f5a4")   # Novo Nordisk's VICTOZA
fdaLabelIndex <- utils::read.csv(file.path(root, "inst/extdata/fdaLabels.csv"), stringsAsFactors = FALSE,
                                 colClasses = "character")
penSpl <- function(d) {
  sid <- unique(fdaLabelIndex$setid[fdaLabelIndex$drug == d$drug & fdaLabelIndex$file == d$label_file])
  sid <- sid[nzchar(sid)]
  if (!length(sid)) sid <- unname(PEN_LABEL_SETIDS[d$label_file])
  if (length(sid) != 1 || is.na(sid)) stop(sprintf("PEN_DEVICES: no single SPL for %s's %s", d$drug, d$label_file))
  p <- getCached(sprintf("https://dailymed.nlm.nih.gov/dailymed/services/v2/spls/%s.xml", sid),
                 sprintf("spl-%s.xml", sid))
  if (is.null(p)) stop(sprintf("PEN_DEVICES: could not read SPL %s", sid))
  doc <- read_xml(p)
  text <- tolower(xml_text(doc))
  # the brand (the product's first word) and the device (KwikPen, Tempo Pen, FlexTouch, ...) must both be named
  brand <- tolower(sub(" .*", "", d$product))
  device <- tolower(regmatches(d$product, regexpr("KwikPen|Tempo Pen|Junior|FlexTouch|FlexPen", d$product)))
  for (w in c(brand, device)) {
    if (!grepl(w, text, fixed = TRUE)) stop(sprintf("PEN_DEVICES: SPL %s does not name '%s' (%s)", sid, w, d$product))
  }
  list(setid = sid, version = xml_attr(xml_find_first(doc, "/v:document/v:versionNumber", ns), "value"))
}

out$pen_step <- NA_real_
out$pen_max <- NA_real_
penRows <- do.call(rbind, lapply(seq_len(nrow(PEN_DEVICES)), function(k) {
  d <- PEN_DEVICES[k, ]
  sc <- out[out$drug == d$drug & out$route == "SC" & out$status == "label", ]
  units <- sc$dose_units
  if (!length(units)) stop(sprintf("PEN_DEVICES: %s has no subcutaneous row to take its dose units from", d$drug))
  spl <- penSpl(d)
  fmt <- function(x) format(x, trim = TRUE, drop0trailing = TRUE)
  data.frame(drug = d$drug, route = "SC", dose_units = units[1], status = "label",
             label = switch(d$kind,
               dial = sprintf("%s: %s to %s %s in steps of %s", d$product, fmt(d$step), fmt(d$max), d$strength_unit, fmt(d$step)),
               fixed = sprintf("%s: %s %s per injection", d$product, fmt(d$step), d$strength_unit),
               set = sprintf("%s: a set of fixed doses", d$product)),
             constraint = switch(d$kind, dial = "pen dial", fixed = "fixed-dose pen", set = "fixed doses of a set"),
             dosage_form = "pen", product = d$product, strength = fmt(d$strength), strength_unit = d$strength_unit,
             per = d$per, substance = "", basis = "", scored = "", divisible = "", increment = "", max_dose = "",
             setid = spl$setid, spl_version = spl$version, label_file = d$label_file,
             source = "label text, read from the PDF",
             package = "", note = paste0("label: ", d$basis_text,
               if (d$kind == "set") "; a pen of a set of fixed doses: pen_step and pen_max cannot express it" else ""),
             pen_step = d$step, pen_max = d$max, stringsAsFactors = FALSE)
}))
out <- rbind(out, penRows)
out <- out[order(out$drug, out$route, out$dosage_form, suppressWarnings(as.numeric(sub(" .*", "", out$strength)))), ]
write.csv(out, file.path(root, "inst/extdata/doseStrengths.csv"), row.names = FALSE, na = "")
cat(sprintf("doseStrengths.csv: %d rows, %d drugs; %d rows label_not_obtained, %d fetch_failed\n",
            nrow(out), length(unique(out$drug)), sum(out$status == "label_not_obtained"),
            sum(out$status == "fetch_failed")))
if (length(failures)) {
  cat(sprintf("%d request(s) failed; rerun before committing:\n", length(failures)))
  cat(paste0("  ", unique(failures), "\n"), sep = "")
  quit(status = 1)
}
