# The literature corpus of a drug class: every PubMed record a model of the
# class might need, keyed by PMID, with the topics it bears on and whether
# stanpumpR's archive already has a card for it.
#
# Steven L. Shafer, 2026-12-14: an "aspirational" list for a manuscript corpus
# that deeply captures existing knowledge of drug pharmacology, built from
# PubMed queries; the pilot is the antiseizure drugs, then (2026-12-15) the
# transplant immunosuppressants with the mould-active azoles.  Everything in it is a
# lead to a paper, never a value: it is built from titles and indexing, not
# from reading, and a number enters stanpumpR only after it is read in the
# paper (docs/adding-a-drug.md).
#
# Usage (from the repository's root):
#   Rscript --vanilla data-raw/literatureCorpus.R antiseizure
#   Rscript --vanilla data-raw/literatureCorpus.R immunosuppressants
# Writes docs/literature-corpus/<class>/.  Needs eutils.ncbi.nlm.nih.gov; NCBI
# allows three requests a second without a key, which is kept to.  The search
# is dated: a rerun finds what PubMed has indexed since, so the date it ran is
# written into the summary.
#
# Not used for anything: no paper by Gideon Koren (AGENTS.md); a record of his
# is listed with koren = TRUE so that it is never obtained, never silently.

suppressPackageStartupMessages(library(jsonlite))
# Author names are written as UTF-8 whatever the session's locale: in the C
# locale write.csv() wrote "Garc<c3><ad>a" (CodeRabbit on PR 1334).
invisible(Sys.setlocale("LC_CTYPE", "C.UTF-8"))
`%||%` <- function(a, b) if (is.null(a) || !length(a)) b else a
args <- commandArgs(trailingOnly = TRUE)
class <- if (length(args) >= 1) args[1] else "antiseizure"
repo <- normalizePath(if (length(args) >= 2) args[2] else ".", mustWork = TRUE)
source(file.path(repo, "data-raw", "crossCheckHelpers.R"))
outDir <- file.path(repo, "docs", "literature-corpus", class)
dir.create(outDir, recursive = TRUE, showWarnings = FALSE)

# ---- the class ------------------------------------------------------------------

# Each drug: the names a title or abstract uses for it.  The antiseizure list is
# inst/extdata/antiseizureRegistry.csv's moieties, every FDA-approved
# US-available antiseizure ingredient, less corticotropin (no PK to model).
# A record about people treated with the drug, for the names that are mostly
# laboratory work.
CLINICAL <- paste0("(patient*[tiab] OR transplant*[tiab] OR volunteer*[tiab] OR ",
                   "recipient*[tiab] OR subjects[tiab])")
CLASSES <- list(antiseizure = list(
  acetazolamide = "acetazolamide", brivaracetam = "brivaracetam",
  cannabidiol = c("cannabidiol", "Epidiolex"), carbamazepine = "carbamazepine",
  cenobamate = "cenobamate", clobazam = "clobazam", clonazepam = "clonazepam",
  diazepam = "diazepam", valproate = c("valproate", "valproic acid", "divalproex"),
  eslicarbazepine = "eslicarbazepine", ethosuximide = "ethosuximide",
  everolimus = "everolimus", felbamate = "felbamate", fenfluramine = "fenfluramine",
  fosphenytoin = "fosphenytoin", gabapentin = "gabapentin", ganaxolone = "ganaxolone",
  lacosamide = "lacosamide", lamotrigine = "lamotrigine", levetiracetam = "levetiracetam",
  lorazepam = "lorazepam", methsuximide = c("methsuximide", "mesuximide"),
  midazolam = "midazolam", oxcarbazepine = "oxcarbazepine", pentobarbital = "pentobarbital",
  perampanel = "perampanel", phenobarbital = c("phenobarbital", "phenobarbitone"),
  phenytoin = "phenytoin", pregabalin = "pregabalin", primidone = "primidone",
  rufinamide = "rufinamide", stiripentol = "stiripentol", tiagabine = "tiagabine",
  topiramate = "topiramate", vigabatrin = "vigabatrin", zonisamide = "zonisamide"),
# Steven L. Shafer, 2026-12-15, the next class with narrow windows: the
# transplant immunosuppressants, monitored in every patient, cleared by CYP3A
# and P-glycoprotein (mycophenolate by UGT and enterohepatic recirculation),
# with the mould-active azoles searched beside them because they are both
# narrow-window drugs themselves and the immunosuppressants' main inhibitors.
# A name that is mostly laboratory work (rapamycin, FK506, cyclosporin A in
# cell biology) is written as a query of its own, asked only beside a patient
# or a transplant; drugTerm() passes a name in brackets through as written.
  immunosuppressants = list(
    tacrolimus = c("tacrolimus", "Prograf", "Envarsus", "Advagraf",
                   paste0("((FK506[tiab] OR \"FK 506\"[tiab] OR \"FK-506\"[tiab]) AND ", CLINICAL, ")")),
    cyclosporine = c("cyclosporine", "ciclosporin", "Neoral", "Sandimmune",
                     paste0("(cyclosporin[tiab] AND ", CLINICAL, ")")),
    sirolimus = c("sirolimus", "Rapamune", paste0("(rapamycin[tiab] AND ", CLINICAL, ")")),
    everolimus = c("everolimus", "Certican", "Zortress", "Afinitor"),
    mycophenolate = c("mycophenolate", "mycophenolic acid", "CellCept", "Myfortic"),
    voriconazole = c("voriconazole", "Vfend"),
    posaconazole = c("posaconazole", "Noxafil"),
    isavuconazole = c("isavuconazole", "isavuconazonium", "Cresemba")))
# A drug whose literature is mostly about another use is searched within that
# use: everolimus within tuberous sclerosis and epilepsy, the benzodiazepines and
# the barbiturates within seizures, so that midazolam's thousands of anaesthesia
# and CYP3A-probe papers do not swamp the class (they belong to the anaesthesia
# corpus).
CONTEXT <- list(antiseizure = c(
  everolimus = "(epilep*[tiab] OR seizure*[tiab] OR \"tuberous sclerosis\"[tiab])",
  diazepam = "(epilep*[tiab] OR seizure*[tiab] OR \"status epilepticus\"[tiab])",
  lorazepam = "(epilep*[tiab] OR seizure*[tiab] OR \"status epilepticus\"[tiab])",
  midazolam = "(epilep*[tiab] OR seizure*[tiab] OR \"status epilepticus\"[tiab])",
  pentobarbital = "(epilep*[tiab] OR seizure*[tiab] OR \"status epilepticus\"[tiab])",
  acetazolamide = "(epilep*[tiab] OR seizure*[tiab])",
  fenfluramine = "(epilep*[tiab] OR seizure*[tiab] OR Dravet[tiab] OR Lennox[tiab])",
  cannabidiol = "(epilep*[tiab] OR seizure*[tiab] OR Dravet[tiab] OR Lennox[tiab] OR pharmacokinetic*[tiab])"))

# ---- the topics -------------------------------------------------------------------

HUMAN <- "NOT (animals[mh] NOT humans[mh])"
# The genes a class's literature names without saying "polymorphism" or
# "genotype".  P450 oxidoreductase is written out: POR[tiab] matches the
# Spanish and Portuguese "por".
GENES <- list(
  antiseizure = c("\"HLA-B\"", "CYP2C9", "CYP2C19", "CYP3A5", "UGT1A4", "UGT2B7", "ABCB1"),
  immunosuppressants = c("CYP3A5", "CYP3A4", "\"P450 oxidoreductase\"", "ABCB1", "ABCC2", "SLCO1B1", "UGT1A9",
                         "UGT2B7", "IMPDH1", "IMPDH2", "CYP2C19", "CYP2C9", "PXR", "NR1I2"))
PK <- paste0("(pharmacokinetics[mh] OR pharmacokinetic*[tiab] OR clearance[tiab] OR ",
             "\"volume of distribution\"[tiab] OR half-life[tiab] OR bioavailability[tiab])")
# Most topics are asked within pharmacokinetics; genetics, the QT interval and
# monitoring are of interest in themselves (Shafer, 2026-12-14: genetic factors
# on response and safety too, and hERG).
TOPICS <- c(
  popPK = paste0("(\"population pharmacokinetic*\"[tiab] OR NONMEM[tiab] OR ",
                 "\"nonlinear mixed effect*\"[tiab] OR \"mixed-effects model*\"[tiab] OR popPK[tiab])"),
  pk = PK,
  interaction = paste0(PK, " AND (\"drug interactions\"[mh] OR \"drug interaction*\"[tiab] OR ",
                       "\"drug-drug\"[tiab] OR coadministration[tiab] OR co-administration[tiab] OR ",
                       "concomitant[tiab] OR inducer*[tiab] OR induction[tiab] OR inhibition[tiab])"),
  supplementFood = paste0(PK, " AND (herbal[tiab] OR \"dietary supplement*\"[tiab] OR ",
                          "\"dietary supplements\"[mh] OR grapefruit[tiab] OR \"St John*\"[tiab] OR ",
                          "hypericum[tiab] OR ginkgo[tiab] OR \"food effect*\"[tiab] OR fed[tiab] OR ",
                          "\"high-fat\"[tiab] OR alcohol[tiab] OR smok*[tiab])"),
  genetic = paste0("(pharmacogenetics[mh] OR pharmacogenomic*[tiab] OR polymorphism*[tiab] OR ",
                   "genotype*[tiab] OR allele*[tiab] OR ",
                   paste0(GENES[[class]] %||% "CYP3A5", "[tiab]", collapse = " OR "), ")"),
  # pregnancy* and pregnant*, not pregnan*, which matches "pregnane X receptor"
  # (CodeRabbit on PR 1334).
  pregnancy = paste0(PK, " AND (pregnancy[mh] OR pregnancy*[tiab] OR pregnant*[tiab] OR ",
                     "postpartum[tiab] OR lactation[tiab])"),
  pediatric = paste0(PK, " AND (infant[mh] OR child[mh] OR neonat*[tiab] OR pediatric*[tiab] OR ",
                     "paediatric*[tiab] OR adolescen*[tiab])"),
  elderly = paste0(PK, " AND (elderly[tiab] OR \"older adult*\"[tiab] OR geriatric*[tiab] OR \"aged, 80 and over\"[mh])"),
  organImpairment = paste0(PK, " AND (\"renal insufficiency\"[mh] OR \"renal impairment\"[tiab] OR ",
                           "\"kidney failure\"[tiab] OR dialysis[tiab] OR hemodialysis[tiab] OR ",
                           "haemodialysis[tiab] OR \"hepatic impairment\"[tiab] OR \"liver cirrhosis\"[mh] OR ",
                           "\"critically ill\"[tiab] OR ECMO[tiab] OR obes*[tiab])"),
  # Steven L. Shafer, 2026-12-14: the antiseizure drugs "interact with many
  # drugs, and also induce / inhibit their own metabolism"; this corpus is the
  # database for a pharmacokinetic interaction engine built from differential
  # equations.  Autoinduction is often not called an interaction, and the
  # constants a mechanistic model is parameterised with (Ki, Km and Vmax,
  # kinact, an inducer's EC50 and Emax) come mostly from human in-vitro systems,
  # which the pharmacokinetic anchor would drop.
  autoinduction = paste0("(autoinduction[tiab] OR auto-induction[tiab] OR autoinduc*[tiab] OR ",
                         "\"self-induction\"[tiab] OR \"time-dependent clearance\"[tiab] OR ",
                         "\"time-dependent pharmacokinetic*\"[tiab] OR \"enzyme induction\"[mh] OR ",
                         "\"mechanism-based inhibition\"[tiab] OR \"time-dependent inhibition\"[tiab])"),
  enzymeKinetics = paste0("(\"inhibition constant\"[tiab] OR Ki[tiab] OR kinact[tiab] OR ",
                          "\"Michaelis-Menten\"[tiab] OR Km[tiab] OR Vmax[tiab] OR ",
                          "\"microsomes, liver\"[mh] OR \"liver microsomes\"[tiab] OR ",
                          "\"human hepatocytes\"[tiab] OR \"recombinant CYP*\"[tiab] OR ",
                          "\"recombinant UGT*\"[tiab] OR \"in vitro-in vivo extrapolation\"[tiab] OR ",
                          "IVIVE[tiab] OR PBPK[tiab] OR \"physiologically based\"[tiab])"),
  monitoring = paste0("(\"drug monitoring\"[mh] OR \"therapeutic drug monitoring\"[tiab] OR ",
                      "\"reference range*\"[tiab] OR \"therapeutic range*\"[tiab] OR \"serum concentration*\"[tiab])"),
  qtHerg = "(\"long QT syndrome\"[mh] OR QT[tiab] OR QTc[tiab] OR hERG[tiab] OR torsade*[tiab])")
# A record's priority: a population model first, then what a model would need
# beyond its typical patient, then the rest.
WEIGHT <- c(popPK = 4, pk = 1, interaction = 2, supplementFood = 2, genetic = 2, pregnancy = 2,
            pediatric = 2, elderly = 1, organImpairment = 2, autoinduction = 2, enzymeKinetics = 2,
            monitoring = 1, qtHerg = 1)

# Tiers, for obtaining the papers in an order the interaction engine can use:
# 1, a population model that bears on interactions, autoinduction or the
# patient (genetics, pregnancy, children, the elderly, organ impairment); 2, any
# other population model; 3, autoinduction or enzyme kinetics without one; 4,
# interactions, genetics, special populations; 5, the rest.  A review falls one
# tier, it being where the primary papers are found rather than one of them.
corpusTier <- function(topics, review) {
  has <- function(p) grepl(p, topics)
  special <- "interaction|autoinduction|enzymeKinetics|genetic|pregnancy|pediatric|elderly|organImpairment"
  tier <- ifelse(has("popPK") & has(special), 1L,
          ifelse(has("popPK"), 2L,
          ifelse(has("autoinduction|enzymeKinetics"), 3L,
          ifelse(has("interaction|genetic|pregnancy|pediatric|elderly|organImpairment|supplementFood"), 4L, 5L))))
  pmin(tier + as.integer(review), 5L)
}

# ---- E-utilities --------------------------------------------------------------------

EUTILS <- "https://eutils.ncbi.nlm.nih.gov/entrez/eutils/"
lastCall <- 0
eutils <- function(what, body) {
  wait <- 0.36 - (as.numeric(Sys.time()) - lastCall)
  if (wait > 0) Sys.sleep(wait)
  for (attempt in 1:5) {
    out <- tryCatch({
      h <- curl::new_handle()
      curl::handle_setform(h, .list = lapply(c(body, tool = "stanpumpR", retmode = "json"), as.character))
      r <- curl::curl_fetch_memory(paste0(EUTILS, what), handle = h)
      if (r$status_code != 200) stop("HTTP ", r$status_code)
      fromJSON(rawToChar(r$content), simplifyVector = FALSE)
    }, error = function(e) e)
    lastCall <<- as.numeric(Sys.time())
    if (!inherits(out, "error")) return(out)
    Sys.sleep(2^attempt)
  }
  stop("E-utilities failed: ", conditionMessage(out))
}
# Every PMID of a query: esearch returns at most 9,999 a call, so a larger set
# is split by publication year, halving the span it was searched over until
# each part fits (CodeRabbit on PR 1328: the fixed spans were applied again to
# a span that was itself too large, which never shrank).  A single year still
# too large keeps its first 9,999 records and says so with a warning.
searchAll <- function(term, from = 1800, to = as.integer(format(Sys.Date(), "%Y")) + 1) {
  query <- if (from == 1800 && to == as.integer(format(Sys.Date(), "%Y")) + 1) term else
    sprintf("(%s) AND %d:%d[dp]", term, from, to)
  n <- as.integer(eutils("esearch.fcgi", list(db = "pubmed", term = query, retmax = 0))$esearchresult$count)
  if (n == 0) return(character())
  if (n < 9999)
    return(unlist(eutils("esearch.fcgi", list(db = "pubmed", term = query, retmax = 9999))$esearchresult$idlist))
  if (from >= to) {
    warning(sprintf("%d records in %d alone; only the first 9,999 are kept: %s", n, from, term))
    return(unlist(eutils("esearch.fcgi", list(db = "pubmed", term = query, retmax = 9999))$esearchresult$idlist))
  }
  mid <- (from + to) %/% 2
  unique(c(searchAll(term, from, mid), searchAll(term, mid + 1, to)))
}
drugTerm <- function(names) paste0("(", paste(ifelse(startsWith(names, "("), names,
                                                     paste0("\"", names, "\"[tiab]")),
                                              collapse = " OR "), ")")

# ---- search --------------------------------------------------------------------------

# LITERATURE_CORPUS_CACHE names a file that keeps what PubMed returned, so a
# change to the scoring, the tiers or the cross-references reruns in seconds;
# delete the file to search afresh.
cacheFile <- Sys.getenv("LITERATURE_CORPUS_CACHE")
cached <- nzchar(cacheFile) && file.exists(cacheFile)
drugs <- CLASSES[[class]]
if (is.null(drugs)) stop("no class ", class, "; the classes are ", paste(names(CLASSES), collapse = ", "))
context <- CONTEXT[[class]]
# The cache records its class, and one for another class is refused (Devin's
# review of PR 1334: a cache path kept while switching class wrote one class's
# search under the other's name).  A cache from before the class was recorded
# is accepted only when its drugs are exactly this class's.
if (cached) { cache <- readRDS(cacheFile)
  cacheClass <- cache$class %||% if (setequal(cache$counts$drug, names(drugs))) class else NA_character_
  if (!identical(cacheClass, class))
    stop(cacheFile, " holds the search of class ", cache$class %||% "unrecorded, with other drugs",
         ", not ", class, "; name another LITERATURE_CORPUS_CACHE file")
  hits <- cache$hits; counts <- cache$counts; meta <- cache$meta
  searchedOn <- cache$searchedOn; message("read the search of ", searchedOn, " from ", cacheFile) } else {
searchedOn <- format(Sys.Date())
hits <- list()
counts <- list()
for (d in names(drugs)) {
  base <- drugTerm(drugs[[d]])
  if (!is.null(context) && d %in% names(context)) base <- paste(base, "AND", context[[d]])
  base <- paste(base, HUMAN)
  row <- c(drug = d)
  for (t in names(TOPICS)) {
    ids <- searchAll(paste(base, "AND", TOPICS[[t]]))
    row[t] <- length(ids)
    if (length(ids)) hits[[length(hits) + 1]] <- data.frame(pmid = ids, drug = d, topic = t,
                                                            stringsAsFactors = FALSE)
  }
  counts[[d]] <- row
  message(d, ": ", paste(names(row)[-1], row[-1], sep = "=", collapse = " "))
}
hits <- unique(do.call(rbind, hits))
counts <- as.data.frame(do.call(rbind, counts), stringsAsFactors = FALSE)
for (t in names(TOPICS)) counts[[t]] <- as.integer(counts[[t]])

# ---- what each record is ---------------------------------------------------------------

pmids <- unique(hits$pmid)
message("fetching ", length(pmids), " records")
meta <- list()
for (chunk in split(pmids, ceiling(seq_along(pmids) / 200))) {
  res <- eutils("esummary.fcgi", list(db = "pubmed", id = paste(chunk, collapse = ",")))$result
  for (id in res$uids) {
    r <- res[[id]]
    ids <- r$articleids
    doi <- vapply(ids, function(a) if (identical(a$idtype, "doi")) a$value else NA_character_, character(1))
    pmc <- vapply(ids, function(a) if (identical(a$idtype, "pmc")) a$value else NA_character_, character(1))
    authors <- vapply(r$authors, function(a) a$name %||% "", character(1))
    meta[[id]] <- data.frame(
      pmid = id, year = substr(r$pubdate %||% "", 1, 4),
      firstAuthor = if (length(authors)) authors[1] else "",
      koren = any(grepl("^Koren G\\b", authors)),
      title = substr(r$title %||% "", 1, 300), journal = r$source %||% "",
      pubtypes = paste(unlist(r$pubtype), collapse = "; "),
      doi = normaliseDoi(na.omit(doi)[1]), pmcid = na.omit(pmc)[1] %||% NA_character_,
      stringsAsFactors = FALSE)
  }
}
meta <- do.call(rbind, meta)
if (nzchar(cacheFile)) saveRDS(list(class = class, hits = hits, counts = counts, meta = meta,
                                           searchedOn = searchedOn), cacheFile)
}

# ---- what stanpumpR already has --------------------------------------------------------

cards <- readDigestCards(repo)
pending <- read.csv(file.path(repo, "papers", "pending-work.csv"), stringsAsFactors = FALSE)
nlmixrCsv <- function(f) read.csv(file.path(repo, "docs", "nlmixr2lib", f), stringsAsFactors = FALSE)
# A paper nlmixr2lib transcribed: one it shares with stanpumpR (by its card) or
# one on a library drug that has no card yet.
# And any paper behind one of its lists: interactions, genetics, the QT
# interval, autoinduction (data-raw/nlmixr2libVariabilityInteractions.R).
# The same lists the class's nlmixr2lib.csv reads below, so that the two never
# disagree about one paper (Devin's review of PR 1334: Zhao 2010's mycophenolate
# model, listed only among the models outside the library, was found by the
# class export and not flagged here).
nlmixrLists <- c("candidate-papers.csv", "interactions.csv", "pd-interactions.csv",
                 "genetic-covariates.csv", "qt-herg.csv", "autoinduction.csv", "larger-studies.csv",
                 "variability.csv", "models-outside-library.csv")
# Matched by PMID or by DOI, since many of nlmixr2lib's papers carry only a DOI
# (Hussein 1997's lamotrigine; Devin on PR 1328).
nlmixrTables <- lapply(nlmixrLists, function(f)
  if (file.exists(file.path(repo, "docs", "nlmixr2lib", f))) nlmixrCsv(f))
sharedCards <- cards[cards$stem %in% nlmixrCsv("shared-papers.csv")$card, ]
nlmixr <- unique(c(sharedCards$pmid, unlist(lapply(nlmixrTables, function(t) as.character(t$pmid)))))
nlmixr <- nlmixr[!is.na(nlmixr) & nzchar(nlmixr)]
nlmixrDoi <- unique(normaliseDoi(c(sharedCards$doi, unlist(lapply(nlmixrTables, function(t) as.character(t$doi))))))
nlmixrDoi <- nlmixrDoi[!is.na(nlmixrDoi) & nzchar(nlmixrDoi)]

by <- split(hits, hits$pmid)
corpus <- data.frame(
  pmid = names(by),
  drugs = vapply(by, function(h) paste(sort(unique(h$drug)), collapse = ";"), character(1)),
  topics = vapply(by, function(h) paste(names(TOPICS)[names(TOPICS) %in% h$topic], collapse = ";"),
                  character(1)),
  score = vapply(by, function(h) sum(WEIGHT[unique(h$topic)]), numeric(1)),
  stringsAsFactors = FALSE)
corpus <- merge(corpus, meta, by = "pmid", all.x = TRUE)
corpus$review <- grepl("Review|Meta-Analysis|Systematic", corpus$pubtypes)
# A case report by its publication type, or by its title where PubMed has not
# yet indexed the type (CodeRabbit on PR 1334: nine reached to-obtain.csv).
corpus$caseReport <- grepl("Case Reports", corpus$pubtypes) |
  grepl("\\bcase reports?\\b|\\ba case of\\b", corpus$title, ignore.case = TRUE)
corpus$card <- cards$stem[match(corpus$pmid, cards$pmid)]
noCard <- is.na(corpus$card) & !is.na(corpus$doi)
corpus$card[noCard] <- cards$stem[match(corpus$doi[noCard], cards$doi)]
corpus$pendingWork <- corpus$pmid %in% as.character(pending$pmid)
corpus$nlmixr2lib <- corpus$pmid %in% as.character(nlmixr) |
  (!is.na(corpus$doi) & corpus$doi %in% nlmixrDoi)
corpus$tier <- corpusTier(corpus$topics, corpus$review)
corpus <- corpus[order(corpus$tier, -corpus$score, corpus$pmid), ]
cols <- c("pmid", "doi", "pmcid", "year", "firstAuthor", "title", "journal", "drugs", "topics",
          "tier", "score", "review", "caseReport", "koren", "card", "pendingWork", "nlmixr2lib", "pubtypes")
corpus <- corpus[, cols]
rownames(corpus) <- NULL
utils::write.csv(corpus, file.path(outDir, "corpus.csv"), row.names = FALSE, na = "", fileEncoding = "UTF-8")

# What nlmixr2lib holds for the class: every row of its lists that names one of
# the class's drugs, as a model of the drug, a victim or perpetrator, a genetic
# covariate, autoinduction, a pharmacodynamic interaction or the QT interval
# (data-raw/nlmixr2libVariabilityInteractions.R and nlmixr2libCrossCheck.R).
# Leads to the papers, like everything here; the values are read in the paper.
NLMIXR_DETAIL <- c("variability.csv" = "cardRecordsVariability", "interactions.csv" = "description",
                   "genetic-covariates.csv" = "description", "autoinduction.csv" = "kind",
                   "pd-interactions.csv" = "interaction", "qt-herg.csv" = "form",
                   "candidate-papers.csv" = "disease", "larger-studies.csv" = "n",
                   "models-outside-library.csv" = "disease")
plainNames <- function(d) c(d, drugs[[d]][!startsWith(drugs[[d]], "(")])
nlmixrClass <- list()
for (f in names(NLMIXR_DETAIL)) {
  if (!file.exists(file.path(repo, "docs", "nlmixr2lib", f))) next
  t <- nlmixrCsv(f)
  text <- do.call(paste, c(t, sep = " "))
  if (f == "variability.csv") t <- t[!duplicated(t[, c("drug", "model")]), ]
  if (f == "variability.csv") text <- do.call(paste, c(t, sep = " "))
  named <- vapply(names(drugs), function(d)
    grepl(paste0("\\b(", paste(plainNames(d), collapse = "|"), ")\\b"), text, ignore.case = TRUE),
    logical(nrow(t)))
  if (!is.matrix(named)) named <- matrix(named, nrow = nrow(t))
  keep <- rowSums(named) > 0
  if (!any(keep)) next
  col <- function(x) if (x %in% names(t)) as.character(t[[x]][keep]) else rep(NA_character_, sum(keep))
  nlmixrClass[[f]] <- data.frame(
    list = sub("\\.csv$", "", f),
    drugs = apply(named[keep, , drop = FALSE], 1, function(r) paste(names(drugs)[r], collapse = ";")),
    model = col("model"), detail = substr(col(NLMIXR_DETAIL[[f]]), 1, 300), card = col("card"),
    doi = col("doi"), pmid = col("pmid"), reference = substr(col("reference"), 1, 300),
    stringsAsFactors = FALSE)
}
nlmixrClass <- if (length(nlmixrClass)) do.call(rbind, nlmixrClass) else
  data.frame(list = character(), drugs = character(), model = character(), detail = character(),
             card = character(), doi = character(), pmid = character(), reference = character())
# A blank DOI normalises to NA, which %in% would match to any record without a
# DOI (Devin's review of PR 1334), so only a DOI that is there is compared.
nlmixrDoiClass <- normaliseDoi(nlmixrClass$doi)
nlmixrClass$inCorpus <- (!is.na(nlmixrClass$pmid) & nzchar(nlmixrClass$pmid) &
                           nlmixrClass$pmid %in% corpus$pmid) |
  (!is.na(nlmixrDoiClass) & nlmixrDoiClass %in% corpus$doi[!is.na(corpus$doi)])
# A model whose reference names Gideon Koren (docs/nlmixr2lib/koren-models.csv,
# from nlmixr2libVariabilityInteractions.R), flagged as the corpus flags his
# records: never obtained, never used.
korenFile <- file.path(repo, "docs", "nlmixr2lib", "koren-models.csv")
korenModels <- if (file.exists(korenFile)) read.csv(korenFile, stringsAsFactors = FALSE)$model else character()
nlmixrClass$koren <- nlmixrClass$model %in% korenModels |
  grepl("\\bKoren G\\b|Gideon Koren", nlmixrClass$reference)
rownames(nlmixrClass) <- NULL
utils::write.csv(nlmixrClass, file.path(outDir, "nlmixr2lib.csv"), row.names = FALSE, na = "", fileEncoding = "UTF-8")

# By drug and topic: how many records PubMed holds, and how many have a card.
carded <- hits$pmid %in% corpus$pmid[!is.na(corpus$card)]
coverage <- counts
for (t in names(TOPICS)) coverage[[paste0(t, "_carded")]] <- vapply(coverage$drug, function(d)
  sum(carded[hits$drug == d & hits$topic == t]), integer(1))
coverage$records <- vapply(coverage$drug, function(d) length(unique(hits$pmid[hits$drug == d])), integer(1))
coverage$carded <- vapply(coverage$drug, function(d)
  length(unique(hits$pmid[hits$drug == d & carded])), integer(1))
utils::write.csv(coverage, file.path(outDir, "coverage.csv"), row.names = FALSE)

# The first papers to obtain: a population model, or two of the topics a model
# needs beyond its typical patient, with no card, not a case report, not Koren.
toObtain <- corpus[is.na(corpus$card) & !corpus$koren & !corpus$caseReport &
                     (grepl("popPK", corpus$topics) | corpus$score >= 5), ]
toObtain <- toObtain[order(toObtain$tier, -toObtain$score), ]
utils::write.csv(toObtain, file.path(outDir, "to-obtain.csv"), row.names = FALSE, na = "", fileEncoding = "UTF-8")

today <- searchedOn
md <- c(
  sprintf("# The %s literature corpus", class), "",
  sprintf("Generated by `data-raw/literatureCorpus.R %s` on %s from PubMed's E-utilities. Do not edit by hand;", class, today),
  "rerun the script. Every row is a lead to a paper, never a value: the corpus is built from titles and",
  "indexing, not from reading, and a number enters stanpumpR only after it is read in the paper.", "",
  "## Counts", "",
  sprintf("- Records: %d, for %d drugs. With a digest card: %d. In nlmixr2lib: %d. Reviews: %d. Case reports: %d.",
          nrow(corpus), nrow(counts), sum(!is.na(corpus$card)), sum(corpus$nlmixr2lib),
          sum(corpus$review), sum(corpus$caseReport)),
  sprintf("- Population models (`popPK`): %d, of which %d have a card.",
          sum(grepl("popPK", corpus$topics)), sum(grepl("popPK", corpus$topics) & !is.na(corpus$card))),
  sprintf("- First to obtain (`to-obtain.csv`: a population model, or a score of 5 or more, with no card, no case report): %d.",
          nrow(toObtain)),
  sprintf("- By Gideon Koren, listed and never to be used: %d.", sum(corpus$koren)),
  sprintf("- To obtain by tier: %s. Tier 1 is a population model bearing on interactions, autoinduction or the patient; 2 any other population model; 3 autoinduction or enzyme kinetics; 4 interactions, genetics and special populations; 5 the rest. A review falls one tier.",
          paste(sprintf("tier %d %d", 1:5, tabulate(toObtain$tier, 5)), collapse = ", ")),
  sprintf("- With a free copy in PubMed Central: %d of those to obtain.", sum(!is.na(toObtain$pmcid) & nzchar(toObtain$pmcid))), "",
  "## In nlmixr2lib", "",
  "`nlmixr2lib.csv` lists every row of nlmixr2lib's lists (`docs/nlmixr2lib/`) that names a drug of the class. Each row leads to a paper; a value is read in that paper, never taken from nlmixr2lib.", "",
  "| list | rows | models | with a card | not in the PubMed corpus | Koren, never used |", "|---|---|---|---|---|---|",
  vapply(unique(nlmixrClass$list), function(l) { x <- nlmixrClass[nlmixrClass$list == l, ]
    sprintf("| %s | %d | %d | %d | %d | %d |", l, nrow(x), length(unique(x$model)),
            sum(!is.na(x$card) & nzchar(x$card)), sum(!x$inCorpus), sum(x$koren)) }, character(1)), "",
  "## By drug", "",
  "Records PubMed holds for each topic, and in brackets how many of them have a digest card.", "",
  paste0("| drug | records | ", paste(names(TOPICS), collapse = " | "), " |"),
  paste0("|", paste(rep("---", length(TOPICS) + 2), collapse = "|"), "|"),
  vapply(seq_len(nrow(coverage)), function(i) paste0(
    "| ", coverage$drug[i], " | ", coverage$records[i], " (", coverage$carded[i], ") | ",
    paste(sprintf("%d (%d)", unlist(coverage[i, names(TOPICS)]),
                  unlist(coverage[i, paste0(names(TOPICS), "_carded")])), collapse = " | "), " |"),
    character(1)), "")
writeLines(md, file.path(outDir, "summary.md"), useBytes = TRUE)
message("wrote ", outDir)
