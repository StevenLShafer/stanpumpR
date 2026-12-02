# Builds outpatient-nlmixr2lib-priorities.csv at the repository root: the
# outpatient drugs that nlmixr2lib models and stanpumpR lacks, ranked by how
# many people in the US take them (Steven L. Shafer, 2026-12-02: "My goal is to
# prioritize those drugs that will be most important to clinicians and
# patients").
#
# Sources, all public:
# - Use: AHRQ's Medical Expenditure Panel Survey, 2024 Prescribed Medicines
#   file (HC-254A) and 2024 Full Year Consolidated file (HC-256, for the
#   population). A person counts once per ingredient, in any product that
#   contains it, weighted by PERWT24F. The denominator is the US civilian
#   noninstitutionalized population, 339,797,630 in 2024. MEPS reports a drug's
#   name only when enough sampled people take it, so the drugs of
#   docs/nlmixr2lib/candidate-drugs.csv it does not name are left out. The
#   counts reproduce ClinCalc DrugStats', which come from the same file
#   (atorvastatin 29,693,563 against ClinCalc's 29,693,562).
# - Category: the Multum therapeutic class MEPS assigns (TC1, TC1S1), the one
#   most of the drug's users fall in.
# - Rank: ClinCalc DrugStats' 2024 Top 300 (https://clincalc.com/drugstats/
#   Top300Drugs.aspx, CC BY-SA 4.0), where the ingredient is ranked alone.
# - Models: docs/nlmixr2lib/candidate-drugs.csv and models-outside-library.csv,
#   judged by hand in docs/library-expansion/outpatient-priority-judgments.csv
#   (whether a definitive population model exists, the best one, and where
#   stanpumpR's own review stands).
#
# Run from the repository root:
#   LC_ALL=C.UTF-8 Rscript --vanilla data-raw/outpatientPriorities.R
# It downloads about 13 MB from meps.ahrq.gov and clincalc.com into tempdir().

stopifnot(requireNamespace("haven", quietly = TRUE))
tmp <- file.path(tempdir(), "meps")
dir.create(tmp, showWarnings = FALSE)
fetch <- function(url, dest) {
  if (!file.exists(dest)) utils::download.file(url, dest, mode = "wb", quiet = TRUE)
  dest
}
readZipDta <- function(url, cols) {
  z <- fetch(url, file.path(tmp, basename(url)))
  ex <- file.path(tmp, sub("\\.zip$", "", basename(url)))
  utils::unzip(z, exdir = ex)
  f <- list.files(ex, pattern = "\\.dta$", recursive = TRUE, full.names = TRUE)
  f <- f[!grepl("__MACOSX", f)]
  haven::read_dta(f[1], col_select = tidyselect::all_of(cols))
}

POP <- sum(readZipDta("https://meps.ahrq.gov/data_files/pufs/h256/h256dta.zip", "PERWT24F")$PERWT24F)
rx <- readZipDta("https://meps.ahrq.gov/data_files/pufs/h254a/h254adta.zip",
                 c("DUPERSID", "RXDRGNAM", "RXNAME", "RXFORM", "TC1", "TC1S1", "PERWT24F"))
label <- function(x) {
  l <- attr(x, "labels")
  sub("^-?[0-9]+ ", "", names(l)[match(as.numeric(x), l)])
}
rx <- data.frame(id = as.character(rx$DUPERSID), product = as.character(rx$RXDRGNAM),
                 name = toupper(as.character(rx$RXNAME)),
                 form = as.character(rx$RXFORM), tc1 = label(rx$TC1),
                 tc1s1 = label(rx$TC1S1), w = as.numeric(rx$PERWT24F),
                 stringsAsFactors = FALSE)
rx <- rx[rx$w > 0 & rx$product != "-15", ]
keyOf <- function(x) gsub("[^a-z]", "", tolower(x))

# One row per ingredient: a product "A-B" or "A/B/C" counts for each.
parts <- strsplit(rx$product, "[-/]")
long <- rx[rep(seq_len(nrow(rx)), lengths(parts)), ]
long$key <- keyOf(trimws(unlist(parts)))
long <- long[nzchar(long$key), ]
weightedMode <- function(v, w) { t <- tapply(w, v, sum); names(t)[which.max(t)] }
# One row per judged drug, from every MEPS key its judgment names (a drug MEPS
# files under several route-qualified names, "BETAMETHASONE TOPICAL" beside
# "BETAMETHASONE-CLOTRIMAZOLE TOPICAL", is one drug, each person counted once:
# Devin's review of PR 1168), optionally only the products whose name matches
# a pattern (testosterone cypionate among the testosterone products).
summariseUse <- function(keys, pattern = "") {
  z <- long[long$key %in% keys, ]
  if (nzchar(pattern)) z <- z[grepl(pattern, z$name, ignore.case = TRUE), ]
  if (!nrow(z)) return(NULL)
  people <- z[!duplicated(z$id), ]
  forms <- sort(tapply(z$w, z$form, sum), decreasing = TRUE)
  share <- 100 * forms / sum(forms)
  forms <- forms[seq_len(min(2, length(forms)))]
  products <- sort(tapply(z$w, z$product, sum), decreasing = TRUE)
  single <- z[keyOf(z$product) %in% keys, ]
  data.frame(persons = sum(people$w), n = nrow(people),
             single = sum(single$w[!duplicated(single$id)]),
             tc1 = weightedMode(z$tc1, z$w), tc1s1 = weightedMode(z$tc1s1, z$w),
             form = paste(sprintf("%s %.0f%%", tolower(names(forms)), share[names(forms)]), collapse = "; "),
             products = tolower(paste(head(names(products), 3), collapse = "; ")),
             stringsAsFactors = FALSE)
}

page <- paste(readLines(fetch("https://clincalc.com/drugstats/Top300Drugs.aspx",
                              file.path(tmp, "top300.html")), warn = FALSE), collapse = " ")
top <- regmatches(page, gregexpr('<td>[0-9]+</td>\\s*<td><a href="Drugs/[^"]+">[^<]+</a>', page))[[1]]
top <- data.frame(rank = as.integer(sub("<td>([0-9]+)</td>.*", "\\1", top)),
                  key = keyOf(sub('.*">([^<]+)</a>$', "\\1", top)))

j <- read.csv("docs/library-expansion/outpatient-priority-judgments.csv", stringsAsFactors = FALSE)
candidates <- read.csv("docs/nlmixr2lib/candidate-drugs.csv", stringsAsFactors = FALSE)
requests <- read.csv("docs/library-expansion/paper-requests.csv", stringsAsFactors = FALSE)
library_drugs <- tolower(read.csv("inst/extdata/drugDefaults_global.csv")$Drug)
j$product_pattern[is.na(j$product_pattern)] <- ""
keysOf <- strsplit(j$meps_key, ";", fixed = TRUE)
stopifnot(all(unlist(keysOf) %in% long$key), all(j$key %in% candidates$drug),
          !any(j$key %in% library_drugs), !anyDuplicated(j$key))
# Every candidate MEPS names (under its own key, its key less a salt or ester,
# or a route-qualified form of either) has a judgment or a stated exclusion.
excluded <- read.csv("docs/library-expansion/outpatient-priority-exclusions.csv", stringsAsFactors = FALSE)
base <- sub("(topical|ophthalmic|nasal|otic|vaginal|rectal|inhalation|transdermal)$", "", unique(long$key))
stem <- sub("(furoate|propionate|cypionate|mofetil|hydrochloride|sodium)$", "", candidates$drug)
named <- candidates$drug[(candidates$drug %in% base | stem %in% base) & !candidates$drug %in% library_drugs]
unjudged <- setdiff(named, c(j$key, excluded$key))
if (length(unjudged)) stop("MEPS names these candidates, with no judgment or exclusion: ",
                           paste(unjudged, collapse = ", "))
titleCase <- function(x) gsub("(^|[ /;-])([a-z])", "\\1\\U\\2", tolower(x), perl = TRUE)
m <- do.call(rbind, Map(summariseUse, keysOf, ""))
mp <- lapply(seq_along(keysOf), function(i)
  if (nzchar(j$product_pattern[i])) summariseUse(keysOf[[i]], j$product_pattern[i]) else NULL)
out <- data.frame(
  drug = j$drug, nlmixr2lib_key = j$key,
  category = titleCase(m$tc1), subcategory = titleCase(m$tc1s1),
  us_patients_2024 = round(m$persons),
  pct_us_population = round(100 * m$persons / POP, 3),
  us_patients_2024_single_ingredient = round(m$single),
  meps_sample_persons = m$n,
  estimate_precision = ifelse(m$n < 100, "imprecise (fewer than 100 MEPS sample persons)", "adequate"),
  # ClinCalc ranks ingredients, so the drug's own name first (clobetasol, not
  # its MEPS key clobetasoltopical: Devin's review of PR 1179), then its
  # first MEPS key
  clincalc_rank_2024 = ifelse(is.na(match(keyOf(j$drug), top$key)),
                              top$rank[match(vapply(keysOf, `[`, "", 1), top$key)],
                              top$rank[match(keyOf(j$drug), top$key)]),
  main_meps_products = m$products, main_dosage_forms = m$form,
  scope = j$scope, definitive_population_pk_model = j$definitive,
  best_nlmixr2lib_model = j$best_model,
  nlmixr2lib_models = candidates$models[match(j$key, candidates$drug)],
  stanpumpr_status = j$stanpumpr_status, stringsAsFactors = FALSE)
requested <- vapply(j$drug, function(x) {
  r <- requests[tolower(requests$drug) == tolower(x), ]
  if (!nrow(r)) return("")
  paste0("; paper requested: ", paste(unique(paste0(r$first_author, " ", r$year, " (PMID ", r$pmid, ")")), collapse = ", "),
         " (docs/library-expansion/paper-requests.csv)")
}, character(1))
out$stanpumpr_status <- paste0(out$stanpumpr_status, requested)
# Where the library already models the products most users take, count only the rest.
covered <- c(
  dextroamphetamine = "amphetamine-dextroamphetamine (Adderall) is already in the library as mixedAmphetamineSalts",
  ritonavir = "every MEPS ritonavir user took nirmatrelvir-ritonavir (Paxlovid), which is already in the library; ritonavir as an HIV booster is below MEPS reporting")
out$us_patients_not_yet_modelled <- ifelse(out$nlmixr2lib_key %in% names(covered),
                                           out$us_patients_2024_single_ingredient, out$us_patients_2024)
# Where the model describes only some of the ingredient's products, count the
# people who filled one MEPS names as that product, and leave the rest
# (products named only by the ingredient) unallocated.
for (i in which(nzchar(j$product_pattern))) {
  out$us_patients_not_yet_modelled[i] <- if (is.null(mp[[i]])) 0 else round(mp[[i]]$persons)
  out$stanpumpr_status[i] <- paste0(out$stanpumpr_status[i], "; ", j$product_note[i])
}
out$pct_us_population_not_yet_modelled <- round(100 * out$us_patients_not_yet_modelled / POP, 3)
i <- match(names(covered), out$nlmixr2lib_key)
out$stanpumpr_status[i] <- paste0(out$stanpumpr_status[i], "; ", covered)
# Systemic drugs first (topical, inhaled, ophthalmic and vitamins were left out
# of the library on 2026-11-15), then by the people not yet modelled.
out <- out[order(out$scope != "systemic", -out$us_patients_not_yet_modelled), ]
out <- cbind(priority = seq_len(nrow(out)), out)
write.csv(out, "outpatient-nlmixr2lib-priorities.csv", row.names = FALSE, na = "")
message(nrow(out), " drugs written; population ", format(POP, big.mark = ","))
