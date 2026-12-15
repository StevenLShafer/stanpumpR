# Variability and drug interactions in nlmixr2lib: leads for stanpumpR.
#
# A companion to data-raw/nlmixr2libCrossCheck.R, run after it, against the
# same nlmixr2lib clone.  It reads nlmixr2lib's DATA only and none of its code:
# the model files are parsed, and only literal values are evaluated
# (docs/nlmixr2lib/README.md).  It answers two more questions:
#
#   4. Variability.  For each model of a drug in stanpumpR's Drug Library, the
#      between-subject (IIV) and between-occasion (IOV) variances and the
#      residual error that nlmixr2lib transcribed, and whether stanpumpR's
#      digest card for the paper already records the paper's own variability
#      (the card's "### Variability" section; papers/digests/README.md, the
#      rule of 2026-12-09).  (variability.csv, one row per term)
#   5. Interactions.  Every covariate that is another drug given with the
#      modelled one (a co-medication, an inhibitor or an inducer), the
#      parameters it acts on, the estimates nlmixr2lib transcribed and the
#      model() line that applies them.  (interactions.csv, one row per
#      co-medication covariate of a model)
#
# Every number here is a LEAD, never a value for a model.  A variance or an
# interaction enters stanpumpR only after it has been read in the paper itself,
# with the table or page cited (AGENTS.md: "Other libraries' transcriptions
# ... are leads").  The coefficient of variation given for a variance assumes
# the eta enters exponentially on a log-named parameter (lcl + etalcl), which
# is how nlmixr2lib writes most models; the model() line decides.
#
# Usage (base R only):
#   LC_ALL=C Rscript --vanilla data-raw/nlmixr2libCrossCheck.R <clone> .
#   LC_ALL=C Rscript --vanilla data-raw/nlmixr2libVariabilityInteractions.R <clone> .
# It reads the cross-check's shared-papers.csv, candidate-papers.csv and
# models-outside-library.csv for which model is of which drug, and rewrites
# variability.csv, interactions.csv, larger-studies.csv,
# paper-management-handoff.csv and variability-interactions.md.

args <- commandArgs(trailingOnly = TRUE)
if (length(args) < 1) stop("usage: nlmixr2libVariabilityInteractions.R <nlmixr2lib clone> [<stanpumpR repo>]")
libDir <- normalizePath(args[1], mustWork = TRUE)
repo <- normalizePath(if (length(args) >= 2) args[2] else ".", mustWork = TRUE)
scriptDir <- dirname(normalizePath(sub("^--file=", "",
  grep("^--file=", commandArgs(FALSE), value = TRUE)[1])))
source(file.path(scriptDir, "crossCheckHelpers.R"))
outDir <- file.path(repo, "docs", "nlmixr2lib")

gitOne <- function(dir, format) {
  out <- tryCatch(suppressWarnings(system2("git", c("-C", shQuote(dir), "log", "-1",
                                                   shQuote(format)), stdout = TRUE,
                                           stderr = FALSE)),
                  error = function(e) character())
  if (length(out) && nzchar(out[1])) out[1] else "?"
}
libCommit <- gitOne(libDir, "--format=%h %cs")
repoCommit <- gitOne(repo, "--format=%h")

# ---- reading a model file without running it ---------------------------------

# Only literal values are evaluated (as in nlmixr2libCrossCheck.R): numbers,
# strings, c(), list(), paste() and arithmetic.  Anything else is refused.
SAFE_FUNCTIONS <- list(
  c = c, list = list, paste = paste, paste0 = paste0, log = log, exp = exp,
  sqrt = sqrt, `-` = `-`, `+` = `+`, `*` = `*`, `/` = `/`, `^` = `^`,
  `(` = function(x) x, fixed = function(...) c(...), fix = function(...) c(...),
  as.integer = as.integer, as.numeric = as.numeric,
  logit = function(p) log(p / (1 - p)), expit = function(x) 1 / (1 + exp(-x)),
  log10 = log10
)
safeEval <- function(expr) {
  if (is.null(expr) || is.atomic(expr)) return(expr)
  if (is.name(expr)) {
    name <- as.character(expr)
    if (name %in% c("TRUE", "FALSE", "T", "F")) return(name %in% c("TRUE", "T"))
    if (name %in% c("NA", "NULL")) return(NULL)
    if (name == "pi") return(pi)
    if (name == "Inf") return(Inf)
    stop("name ", name)
  }
  if (is.call(expr)) {
    fn <- as.character(expr[[1]])[1]
    if (!fn %in% names(SAFE_FUNCTIONS)) stop("call ", fn)
    argList <- lapply(as.list(expr)[-1], function(a)
      if (missing(a)) NULL else safeEval(a))
    return(do.call(SAFE_FUNCTIONS[[fn]], argList))
  }
  stop("unsupported")
}
tryEval <- function(expr) tryCatch(safeEval(expr), error = function(e) NULL)

isCallTo <- function(x, names) is.call(x) && as.character(x[[1]])[1] %in% names
unfix <- function(x) if (isCallTo(x, c("fixed", "fix")) && length(x) >= 2) x[[2]] else x

# The names on the left of a block omega (etalcl + etalvc ~ c(...)), in order.
plusNames <- function(x) {
  if (is.name(x)) return(as.character(x))
  if (isCallTo(x, "+") && length(x) == 3) return(c(plusNames(x[[2]]), plusNames(x[[3]])))
  character()
}

RESIDUAL_PATTERN <- "(^|_)(prop|add|exp|log|ln)Sd|^sigma|Sd_|^lprop|^ladd|^propSd|^addSd"

readModel <- function(path) {
  exprs <- tryCatch(parse(path, keep.source = TRUE), error = function(e) NULL)
  if (is.null(exprs) || !length(exprs)) return(NULL)
  lines <- readLines(path, warn = FALSE, encoding = "UTF-8")
  fun <- exprs[[1]]
  if (!is.call(fun) || length(fun) < 3) return(NULL)
  fnDef <- fun[[3]]
  if (!isCallTo(fnDef, "function")) return(NULL)
  body <- fnDef[[3]]
  bodyRefs <- attr(body, "srcref")
  stmts <- as.list(body)[-1]
  fields <- list()
  iniBlock <- NULL
  modelLines <- character()
  for (i in seq_along(stmts)) {
    s <- stmts[[i]]
    if (isCallTo(s, c("<-", "=")) && is.name(s[[2]])) {
      fields[[as.character(s[[2]])]] <- tryEval(s[[3]])
    } else if (isCallTo(s, "ini")) {
      iniBlock <- s[[2]]
    } else if (isCallTo(s, "model") && !is.null(bodyRefs) && length(bodyRefs) >= i + 1) {
      r <- bodyRefs[[i + 1]]
      modelLines <- lines[r[1]:r[3]]
    }
  }
  estimates <- list()
  variability <- list()
  if (isCallTo(iniBlock, "{")) {
    refs <- attr(iniBlock, "srcref")
    ini <- as.list(iniBlock)[-1]
    for (k in seq_along(ini)) {
      s <- ini[[k]]
      if (!is.call(s)) next
      lineNo <- if (!is.null(refs) && length(refs) >= k + 1) refs[[k + 1]][1] else NA
      text <- if (is.na(lineNo)) "" else lines[lineNo]
      label <- sub('.*label\\("([^"]*)"\\).*', "\\1", text)
      if (identical(label, text)) label <- ""
      if (isCallTo(s, c("<-", "=")) && is.name(s[[2]])) {
        fixedEstimate <- isCallTo(s[[3]], c("fixed", "fix"))
        rhs <- unfix(s[[3]])
        if (isCallTo(rhs, "c") && length(rhs) %in% c(3, 4)) rhs <- rhs[[3]]
        transform <- "none"
        if (isCallTo(rhs, c("log", "logit")) && length(rhs) == 2) {
          transform <- as.character(rhs[[1]])[1]
          rhs <- rhs[[2]]
        }
        v <- tryEval(rhs)
        estimates[[length(estimates) + 1]] <- data.frame(
          parameter = as.character(s[[2]]),
          printed = if (is.numeric(v) && length(v) == 1) v else NA_real_,
          transform = transform, fixed = fixedEstimate, label = label,
          stringsAsFactors = FALSE)
      } else if (isCallTo(s, "~") && length(s) == 3) {
        nm <- plusNames(s[[2]])
        v <- tryEval(unfix(s[[3]]))
        if (!length(nm) || !is.numeric(v)) next
        fixed <- isCallTo(s[[3]], c("fixed", "fix"))
        if (length(nm) == 1 && length(v) == 1) {
          diag <- v
          block <- FALSE
        } else if (length(v) == length(nm) * (length(nm) + 1) / 2) {
          # Lower triangle by rows: the diagonal is at 1, 3, 6, 10, ...
          diag <- v[cumsum(seq_along(nm))]
          block <- TRUE
        } else next
        variability[[length(variability) + 1]] <- data.frame(
          term = nm, variance = diag, fixed = fixed, block = block,
          blockOf = if (block) paste(nm, collapse = "+") else "",
          stringsAsFactors = FALSE)
      }
    }
  }
  list(fields = fields,
       estimates = if (length(estimates)) do.call(rbind, estimates) else NULL,
       variability = if (length(variability)) do.call(rbind, variability) else NULL,
       modelLines = modelLines)
}

# ---- which model is of which drug ---------------------------------------------

readCsv <- function(name) utils::read.csv(file.path(outDir, name), stringsAsFactors = FALSE,
                                          na.strings = "")
shared <- readCsv("shared-papers.csv")
candidatePapers <- readCsv("candidate-papers.csv")
outside <- readCsv("models-outside-library.csv")
drugOf <- rbind(
  data.frame(model = shared$model, drug = shared$libraryDrug, inLibrary = TRUE,
             card = shared$card, inUse = shared$closestModelOfPaper & shared$implementedDrug,
             stringsAsFactors = FALSE),
  data.frame(model = candidatePapers$model, drug = candidatePapers$libraryDrug,
             inLibrary = TRUE, card = NA_character_, inUse = FALSE, stringsAsFactors = FALSE),
  data.frame(model = outside$model, drug = outside$drug, inLibrary = FALSE,
             card = NA_character_, inUse = FALSE, stringsAsFactors = FALSE))
drugOf$inLibrary[is.na(drugOf$drug)] <- FALSE
# The cross-check's closest model of a paper can be a fit in another species
# (Oggianu 2023: the mouse fit matched more of trazodone's numbers than the
# human fit stanpumpR uses).  Choose each paper's model among its human fits
# (Devin's review of PR 1302).
speciesOf <- function(stem) {
  path <- file.path(libDir, "inst", "modeldb", "specificDrugs", paste0(stem, ".R"))
  line <- grep("^\\s*species\\s*=", readLines(path, warn = FALSE), value = TRUE)
  if (length(line)) line[1] else ""
}
shared$human <- vapply(shared$model, function(m)
  !grepl("species", s <- speciesOf(m)) || grepl("human", s, ignore.case = TRUE), logical(1))
paperKey <- ifelse(!is.na(shared$card), shared$card, shared$citation)
humanBest <- ave(ifelse(shared$human, shared$matchedShare, -1), paperKey,
                 FUN = function(x) seq_along(x) == which.max(x))
inUseHuman <- shared$model[as.logical(humanBest) & shared$human & shared$implementedDrug]
drugOf$inUse <- drugOf$model %in% inUseHuman
drugOf <- drugOf[!duplicated(drugOf$model), ]

library <- readLibraryDrugs(repo)
keys <- libraryDrugKeys(library$drug)
keys <- keys[nchar(keys$key) >= 4, ]

cardHasVariability <- function(stem) {
  if (is.na(stem) || !nzchar(stem)) return(NA)
  path <- file.path(repo, "papers", "digests", paste0(stem, ".md"))
  if (!file.exists(path)) return(NA)
  any(grepl("^### Variability", readLines(path, warn = FALSE, encoding = "UTF-8")))
}

# ---- read every model ----------------------------------------------------------

modelDir <- file.path(libDir, "inst", "modeldb", "specificDrugs")
files <- sort(list.files(modelDir, pattern = "\\.R$", full.names = TRUE))
message("reading ", length(files), " nlmixr2lib models from ", modelDir)

CONMED_NAME <- "CONMED|COMED|COADMIN|INHIB|INDUC|BOOST"
# Whole words: "inhibitory" (a minimum inhibitory concentration, a property of
# the patient's bacterial isolate) is no co-medication (Devin on PR 1324).
CONMED_TEXT <- paste0("(?i)concomitant|co-?administ|co-?medicat|\\binducers?\\b|\\binhibitors?\\b|",
                      "given with|taken with|in combination with")

asText <- function(x) {
  x <- unlist(x)
  if (!length(x)) return("")
  paste(as.character(x), collapse = " ")
}
NOT_A_COMEDICATION <- paste0("(?i)^ADA_|^MIC(_|$)|minimum inhibitory|antibod|alloantibod|neutrali[sz]ing|bethesda|",
                             "treatment-arm|arm indicator|assigned to the|monotherapy arm")
CLASS_TOKENS <- c("conmed", "comed", "con", "med", "coadmin", "cyp3a4", "cyp3a", "cyp2c9",
                  "cyp2c19", "cyp2d6", "cyp1a2", "inh", "inhib", "inhibitor", "inhibited", "ind",
                  "inducer", "induc", "strong", "mod", "moderate", "weak", "pgp", "bcrp", "oat",
                  "oatp", "ugt", "ugt1a9", "ces1", "azole", "azoles", "steroid", "steroids",
                  "nsaid", "ppi", "aed", "aeds", "eiaed", "nnrti", "ccb", "diuretic", "statin",
                  "mono", "era", "pde5i", "boosted", "protease", "agonist", "dose", "auc",
                  "conc", "md", "iv", "oral", "cc", "any", "ge2", "n", "t", "trt", "prior",
                  "last", "hom", "het", "ml", "um", "ngml", "unbound", "medium", "cell",
                  "antiretroviral", "lipid", "adverse", "birthcontrol", "efflux", "ras")
CLASS_PHRASES <- paste0("(?i)calcium[- ]channel|dopamine[- ]?agonists?|dopaminergic|",
                        "clotting[- ]factors?|coagulation[- ]factors?|\\bfactor\\b|CCB\\b|DOPA_AGONIST")
# The abbreviations nlmixr2lib's covariate names use for drugs the library
# holds (CONMED_VPA, CONMED_CBZ): only those that name one drug.
ABBREVIATIONS <- c(
  vpa = "valproate", valproicacid = "valproate", cbz = "carbamazepine",
  pht = "phenytoin", pb = "phenobarbital", lev = "levetiracetam", ltg = "lamotrigine",
  tpm = "topiramate", zns = "zonisamide", czp = "clonazepam", lcm = "lacosamide",
  esl = "eslicarbazepine", mtx = "methotrexate", amio = "amiodarone", efv = "efavirenz",
  nvp = "nevirapine", lpv = "lopinavir", atv = "atazanavir", drv = "darunavir",
  tdf = "tenofovir", taf = "tenofoviralafenamide", csa = "cyclosporine",
  spiron = "spironolactone", vori = "voriconazole", posa = "posaconazole",
  fluvox = "fluvoxamine", sevo = "sevoflurane", mpa = "mycophenolate",
  "5fu" = "fluorouracil", dex = "dexamethasone", mp = "methylprednisolone")
cvPercent <- function(variance) round(100 * sqrt(exp(variance) - 1), 1)

# The estimates a model applies to one covariate, read off the model() lines
# that use it: the estimate written next to it (e_x * COV, COV * e_x,
# e_x^COV), else one whose name shares a token with it, else every candidate
# marked unresolved.  The same rules the co-medication rows use below.
covariateEffect <- function(cn, m) {
  used <- grep(paste0("\\b", cn, "\\b"), m$modelLines, value = TRUE, perl = TRUE)
  used <- trimws(sub("#.*$", "", used))
  used <- used[nzchar(used)]
  ids <- unique(unlist(regmatches(used, gregexpr("[A-Za-z_][A-Za-z0-9_.]*", used))))
  est <- m$estimates
  if (is.null(est)) return(list(effect = NULL, used = used))
  covTokens <- setdiff(tolower(strsplit(cn, "_")[[1]]), c("conmed", "comed", "con", "med", ""))
  effect <- est[est$parameter %in% ids & !grepl("^eta", est$parameter) &
                  (grepl("^e_", est$parameter) |
                     vapply(est$parameter, function(x)
                       any(tolower(strsplit(x, "_")[[1]]) %in% covTokens), logical(1))), , drop = FALSE]
  if (!nrow(effect)) return(list(effect = effect, used = used))
  adjacent <- vapply(effect$parameter, function(x) any(grepl(paste0(
    "\\b", x, "\\s*[*^]\\s*\\(?\\s*", cn, "\\b|\\b", cn, "\\s*\\)?\\s*\\*\\s*", x, "\\b(?!\\s*\\^)"),
    used, perl = TRUE)), logical(1))
  shares <- vapply(effect$parameter, function(x) {
    tok <- tolower(strsplit(x, "_")[[1]])
    any(tok %in% covTokens) || any(nchar(tok) >= 3 & vapply(tok, function(t)
      any(startsWith(covTokens, t)), logical(1)))
  }, logical(1))
  if (any(adjacent)) effect <- effect[adjacent, , drop = FALSE]
  else if (any(shares)) effect <- effect[shares, , drop = FALSE]
  else effect$parameter <- paste0("unresolved: ", effect$parameter)
  list(effect = effect, used = used)
}

# Genetic factors in disposition (Steven L. Shafer, 2026-12-14: "We will need
# to incorporate genetic variants in any large pharmacokinetic interaction
# model we build"): a covariate naming a gene, a variant or a metaboliser
# phenotype, that is not a co-medication.
GENETIC <- paste0("(?i)\\bcyp[0-9]|cyp[0-9][a-z][0-9]|ugt[0-9]|slco|oatp|abcb1|abcg2|abcc[0-9]|mdr1|",
                  "vkorc|nat2|tpmt|nudt15|dpyd|\\bhla|genotyp|polymorph|allel|metaboli[sz]er|",
                  "\\brs[0-9]{3,}|ces1|fmo3|\\bcomt|\\bgst[a-z]|apoe|g6pd|ryr1|oprm1|ifnl|haplotyp|",
                  "pgx|pharmacogen")
geneticRows <- list()
fmtEffect <- function(e) paste(sprintf("%s = %s%s", e$parameter,
  ifelse(e$transform == "none", "", paste0(e$transform, " ")), signif(e$printed, 4)), collapse = "; ")

variabilityRows <- list()
interactionRows <- list()
modelN <- c()
for (f in files) {
  stem <- sub("\\.R$", "", basename(f))
  who <- drugOf[drugOf$model == stem, ]
  if (!nrow(who)) next  # not in humans, or not a drug the cross-check placed
  m <- readModel(f)
  if (is.null(m)) next
  # A paper may hold fits in several species (Oggianu 2023: mouse and human);
  # only a human fit is a lead for stanpumpR (Devin's review of PR 1302).
  species <- asText(m$fields$population$species)
  if (nzchar(species) && !grepl("human", species, ignore.case = TRUE)) next
  reference <- asText(m$fields$reference)
  doi <- regmatches(reference, regexpr("10\\.[0-9]{4,9}/[^[:space:]\"]+", reference))
  doi <- if (length(doi)) normaliseDoi(doi) else NA_character_
  pmid <- regmatches(reference, regexpr("(?i)PMID:?\\s*[0-9]+", reference, perl = TRUE))
  pmid <- if (length(pmid)) gsub("[^0-9]", "", pmid) else NA_character_
  n <- asText(m$fields$population$n_subjects)
  modelN[stem] <- suppressWarnings(as.numeric(sub("^[^0-9]*([0-9]+).*$", "\\1", n)))

  # 4. variability, for drugs the library holds.
  if (who$inLibrary) {
    rows <- list()
    if (!is.null(m$variability)) {
      v <- m$variability
      kind <- ifelse(grepl("iov|bov|occ", v$term, ignore.case = TRUE), "IOV", "IIV")
      onParameter <- sub("^eta(iov_?|bov_?)?", "", v$term)
      logScale <- grepl("^l", onParameter) & !grepl("^logit", onParameter)
      rows[[1]] <- data.frame(
        kind = kind, term = v$term, parameter = onParameter, value = v$variance,
        scale = "omega^2", cvPercent = ifelse(logScale & v$variance >= 0, cvPercent(v$variance), NA),
        fixed = v$fixed, block = v$blockOf, stringsAsFactors = FALSE)
    }
    e <- m$estimates
    if (!is.null(e)) {
      res <- e[grepl(RESIDUAL_PATTERN, e$parameter), , drop = FALSE]
      if (nrow(res)) rows[[2]] <- data.frame(
        kind = "residual", term = res$parameter, parameter = res$label, value = res$printed,
        # readModel() takes log(0.2) apart, so `printed` is the SD itself
        # whichever way it was written (CodeRabbit on PR 1302).
        scale = ifelse(res$transform == "log", "SD (written as its log)", "SD"), cvPercent = NA,
        fixed = res$fixed, block = "", stringsAsFactors = FALSE)
    }
    if (length(rows)) {
      r <- do.call(rbind, rows)
      variabilityRows[[stem]] <- cbind(
        drug = who$drug, model = stem, inUse = who$inUse, card = who$card,
        cardRecordsVariability = cardHasVariability(who$card), n = n,
        doi = doi, pmid = pmid, r, stringsAsFactors = FALSE)
    }
  }

  # 5. co-medications, for every human model.
  cov <- m$fields$covariateData
  if (is.list(cov) && length(cov) && !is.null(names(cov))) {
    for (cn in names(cov)) {
      info <- cov[[cn]]
      desc <- if (is.list(info)) asText(info$description) else ""
      notes <- if (is.list(info)) asText(info$notes) else ""
      isComed <- grepl(CONMED_NAME, cn) || grepl(CONMED_TEXT, desc, perl = TRUE)
      # A dose or concentration of another drug (DOSE_RIFAMPICIN_MG,
      # CONC_VORI_NGML) is an exposure, whose description names the enzyme it
      # acts through: an interaction where it says so, never a genetic factor
      # (Devin on PR 1324).
      exposure <- grepl("(?i)^(dose|conc|auc|cp|css|cavg|cmin|ctrough)_", cn, perl = TRUE)
      isComed <- isComed || (exposure && grepl("(?i)induc|inhibit|concomitant|co-?administ",
                                               desc, perl = TRUE))
      # A "genotype not measured" indicator is not a genetic effect.
      if (!isComed && !exposure && !grepl("(?i)_missing$|_unknown$|_nm$", cn, perl = TRUE) &&
          grepl(GENETIC, paste(cn, desc), perl = TRUE)) {
        ge <- covariateEffect(cn, m)
        geneticRows[[paste(stem, cn)]] <- data.frame(
          drug = who$drug, inLibrary = who$inLibrary, inUse = who$inUse, model = stem,
          covariate = cn, description = substr(desc, 1, 300),
          effects = if (is.null(ge$effect) || !nrow(ge$effect)) "" else
            substr(fmtEffect(ge$effect), 1, 300),
          appliedAs = substr(paste(ge$used, collapse = " | "), 1, 300),
          n = n, card = who$card, doi = doi, pmid = pmid,
          reference = substr(reference, 1, 300), stringsAsFactors = FALSE)
      }
      if (!isComed) next
      # Not a drug given alongside: an antibody to the drug (factor VIII
      # inhibitors, ADA) or a study's treatment arm (Devin's review of PR 1302).
      if (grepl(NOT_A_COMEDICATION, paste(cn, desc), perl = TRUE)) next
      used <- grep(paste0("\\b", cn, "\\b"), m$modelLines, value = TRUE, perl = TRUE)
      used <- trimws(sub("#.*$", "", used))
      used <- used[nzchar(used)]
      ids <- unique(unlist(regmatches(used, gregexpr("[A-Za-z_][A-Za-z0-9_.]*", used))))
      est <- m$estimates
      effect <- if (is.null(est)) est else
        est[est$parameter %in% ids & !grepl("^eta", est$parameter) &
              (grepl("^e_|conmed|inhib|induc|comed", est$parameter, ignore.case = TRUE) |
                 grepl(tolower(gsub("_", "", cn)), tolower(gsub("_", "", est$parameter)),
                       fixed = TRUE)), , drop = FALSE]
      # A model() line often applies several covariates at once
      # (cl <- exp(lcl + e_age_cl * ... + e_amio_cl * CONMED_AMIO)); keep the
      # estimates that share a token with the covariate's own name where any
      # do, so the age term is not read as amiodarone's.
      if (!is.null(effect) && nrow(effect)) {
        covTokens <- setdiff(tolower(strsplit(cn, "_")[[1]]),
                             c("conmed", "comed", "con", "med", ""))
        # An estimate's token matches a covariate token it equals or
        # abbreviates (e_ari_cl for CONMED_ARIPIPRAZOLE, e_par_cl for
        # CONMED_PAROXETINE; Devin's review of PR 1302).
        matchesCov <- function(tok) any(tok %in% covTokens) ||
          any(nchar(tok) >= 3 & vapply(tok, function(t)
            any(startsWith(covTokens, t)), logical(1)))
        shares <- vapply(effect$parameter, function(x)
          matchesCov(tolower(strsplit(x, "_")[[1]])), logical(1))
        # An estimate written next to the covariate (e_x * COV, COV * e_x,
        # e_x^COV) is the covariate's own, whatever its name (CodeRabbit on PR
        # 1302: Zhang 2019's e_ecog_cl_time_max shares the line with
        # e_ipico_cl_time_max * CONMED_IPI_ANY).
        adjacent <- vapply(effect$parameter, function(x) any(grepl(paste0(
          "\\b", x, "\\s*[*^]\\s*\\(?\\s*", cn, "\\b|\\b", cn, "\\s*\\)?\\s*\\*\\s*", x, "\\b(?!\\s*\\^)"),
          used, perl = TRUE)), logical(1))
        if (any(adjacent)) {
          effect <- effect[adjacent, , drop = FALSE]
        } else if (any(shares)) {
          effect <- effect[shares, , drop = FALSE]
        } else {
          # Nothing ties an estimate to the covariate: say so rather than
          # report the line's other estimates as its effect.
          effect$parameter <- paste0("unresolved: ", effect$parameter)
        }
      }
      # Drug names in the covariate's name and description, less the phrases
      # that name a class rather than a drug the library holds (a calcium
      # channel blocker is not calcium; a dopamine agonist is not dopamine).
      text <- gsub(CLASS_PHRASES, " ", paste(cn, desc), perl = TRUE)
      words <- tolower(unlist(strsplit(text, "[^A-Za-z0-9]+")))
      words <- c(words, paste0(words[-length(words)], words[-1]))  # valproic acid
      words <- ifelse(words %in% names(ABBREVIATIONS), ABBREVIATIONS[words], words)
      words <- unique(normaliseDrugToken(words))
      words <- words[nchar(words) >= 4]
      perpetrators <- unique(keys$drug[keys$key %in% words])
      # The covariate's own name decides where it names a drug: a description
      # may list a regimen's other drugs or a comparator (Shukla 2020's
      # CONMED_CLOFARABINE, "busulfan + fludarabine + clofarabine"; CodeRabbit
      # on PR 1302).  The description is read only for a name of class words
      # alone (CONMED_CYP3A4_INH_STRONG, CONMED_AZOLE).
      rawName <- setdiff(tolower(strsplit(cn, "_")[[1]]), CLASS_TOKENS)
      nameWords <- ifelse(rawName %in% names(ABBREVIATIONS), ABBREVIATIONS[rawName], rawName)
      nameWords <- normaliseDrugToken(nameWords[nchar(nameWords) >= 3])
      fromName <- unique(keys$drug[keys$key %in% nameWords])
      descWords <- unique(tolower(unlist(strsplit(desc, "[^A-Za-z0-9]+"))))
      # A name word spelled out in the description that is no library drug is
      # a drug the library lacks (clofarabine): the covariate is that drug,
      # whatever else the description lists.  An abbreviation the description
      # does not spell (DOPA, GEN, PRED) leaves the description to name it.
      namesOther <- any(nchar(rawName) >= 6 & rawName %in% descWords &
                          !(normaliseDrugToken(rawName) %in% keys$key))
      if (length(fromName) || namesOther) perpetrators <- fromName
      perpetrators <- setdiff(perpetrators, if (who$inLibrary) strsplit(who$drug, ";")[[1]])
      interactionRows[[paste(stem, cn)]] <- data.frame(
        victim = who$drug, victimInLibrary = who$inLibrary, model = stem,
        covariate = cn, description = substr(desc, 1, 300),
        perpetratorInLibrary = paste(perpetrators, collapse = ";"),
        effects = if (is.null(effect) || !nrow(effect)) "" else
          paste(sprintf("%s = %s%s", effect$parameter,
                        ifelse(effect$transform == "none", "", paste0(effect$transform, " ")),
                        signif(effect$printed, 4)), collapse = "; "),
        effectLabels = if (is.null(effect) || !nrow(effect)) "" else
          substr(paste(effect$label, collapse = " | "), 1, 400),
        appliedAs = substr(paste(used, collapse = " | "), 1, 400),
        n = n, card = who$card, doi = doi, pmid = pmid,
        reference = substr(reference, 1, 300), stringsAsFactors = FALSE)
    }
  }
}
variability <- do.call(rbind, variabilityRows)
interactions <- do.call(rbind, interactionRows)
rownames(variability) <- NULL
rownames(interactions) <- NULL
variability <- variability[order(!variability$inUse, variability$drug, variability$model,
                                 variability$kind), ]
# The pairs stanpumpR's antiseizure interaction table already carries, and
# whether this paper is among its sources.
asm <- utils::read.csv(file.path(repo, "inst", "extdata", "antiseizureInteractions.csv"),
                       stringsAsFactors = FALSE, colClasses = "character")
interactions$inStanpumpR <- vapply(seq_len(nrow(interactions)), function(i) {
  victims <- strsplit(interactions$victim[i], ";")[[1]]
  perps <- strsplit(interactions$perpetratorInLibrary[i], ";")[[1]]
  hit <- asm[asm$victim %in% victims & asm$perpetrator %in% perps, ]
  if (!nrow(hit)) return("")
  same <- (!is.na(interactions$doi[i]) & tolower(hit$doi) == tolower(interactions$doi[i])) |
    (!is.na(interactions$pmid[i]) & hit$pmid == interactions$pmid[i])
  paste0(paste(unique(hit$status), collapse = "/"), if (any(same, na.rm = TRUE)) ", this paper" else "")
}, character(1))
interactions$bothInLibrary <- interactions$victimInLibrary & nzchar(interactions$perpetratorInLibrary)
interactions <- interactions[order(!interactions$bothInLibrary, !interactions$victimInLibrary,
                                   interactions$victim, interactions$model), ]

# 6. Larger studies.  A paper on a drug stanpumpR has, with no digest card,
# that studied at least twice as many subjects (and at least 100) as the
# largest paper the drug's code names.  The model selector prefers the source
# fitted to more patients (R/modelSelection.R), so each is a candidate source
# where its population is the patient's.  Mechanistic, meta-analytic, animal
# and response-only models are left out: they are not population PK sources.
NOT_A_PK_SOURCE <- paste0("(?i)qsp|mbma|pbpk|mouse|_rat|monkey|_dog|_pd$|response|dropout|",
                          "seizure|hba1c|qtc|_anc|_plt|_ttp|acr[0-9]|das28|headache|",
                          "dizziness|somnolence|sodium$|_ssf|survival|tumou?r")
inUseN <- vapply(split(names(modelN), drugOf$drug[match(names(modelN), drugOf$model)]),
                 function(ms) {
                   ms <- ms[ms %in% drugOf$model[drugOf$inUse]]
                   if (!length(ms) || all(is.na(modelN[ms]))) NA_real_ else max(modelN[ms], na.rm = TRUE)
                 }, numeric(1))
larger <- candidatePapers[!grepl(NOT_A_PK_SOURCE, candidatePapers$model, perl = TRUE) &
                            !grepl("(?i)simulat|virtual", candidatePapers$disease, perl = TRUE), ]
larger$n <- suppressWarnings(as.numeric(sub("^[^0-9]*([0-9]+).*$", "\\1", larger$nSubjects)))
larger$largestCodedN <- inUseN[larger$libraryDrug]
larger <- larger[!is.na(larger$n) & !is.na(larger$largestCodedN) & larger$n >= 100 &
                   larger$n >= 2 * larger$largestCodedN, ]
larger <- larger[order(-larger$n / larger$largestCodedN), c(
  "libraryDrug", "model", "n", "largestCodedN", "ageRange", "disease", "doi", "pmid", "reference")]
utils::write.csv(larger, file.path(outDir, "larger-studies.csv"), row.names = FALSE, na = "")
message("wrote larger-studies.csv (", nrow(larger), " rows)")

utils::write.csv(variability, file.path(outDir, "variability.csv"), row.names = FALSE, na = "")
utils::write.csv(interactions, file.path(outDir, "interactions.csv"), row.names = FALSE, na = "")
genetic <- do.call(rbind, geneticRows)
rownames(genetic) <- NULL
genetic <- genetic[order(!genetic$inLibrary, !genetic$inUse, genetic$drug, genetic$model), ]
utils::write.csv(genetic, file.path(outDir, "genetic-covariates.csv"), row.names = FALSE, na = "")
message("wrote genetic-covariates.csv (", nrow(genetic), " rows)")
message("wrote variability.csv (", nrow(variability), " rows), interactions.csv (",
        nrow(interactions), " rows)")

# ---- 7. pharmacodynamic interactions ---------------------------------------------

# Two forms (Steven L. Shafer, 2026-12-14).  A model whose one effect is driven
# by two drugs' concentrations (a response surface: propofol and remifentanil
# on BIS, with a Greco or other interaction term) has a potency parameter per
# drug or an interaction parameter; the co-medication search above does not see
# it, both drugs being modelled.  And a co-medication covariate that acts on a
# pharmacodynamic parameter (sevoflurane on rocuronium's ke0 and EC50).
POTENCY_PARAM <- "^l?(ec50|ic50|c50|ce50|cp50|u50|ed50)(_|$)"
INTERACTION_PARAM <- paste0("(?i)greco|^int$|^int_|_int$|interaction|synerg|antagon|^psi",
                            "|^(alpha|beta|theta|lambda)_?int")
# Read each effect's name word by word (e_conmed_ppi_logitfdepot): it acts on
# a pharmacodynamic parameter where a word is a potency, an efficacy, a
# baseline, a slope, a turnover, an effect-site rate, a hazard or the logit of
# a response.  Whole words, not a substring of the name: "logit" matched the
# logit of a bioavailability (Devin on PR 1324).  An effect named only for an
# enzyme, a Km, a Vmax or a rate constant is pharmacokinetic and stays out.
PD_TARGET <- paste0("(?i)^(ec50|ic50|emax|imax|e0|ke0|kin|kout|slope|base|baseline|rbase|pmax|",
                    "hill|gamma|u50|bmax|edrug|logit|haz)$")
isPdEffect <- function(effects) vapply(strsplit(effects, "; ", fixed = TRUE), function(x) {
  words <- unlist(strsplit(tolower(sub(" =.*", "", x)), "_", fixed = TRUE))
  any(grepl(PD_TARGET, words, perl = TRUE))
}, logical(1))
cardsAll <- readDigestCards(repo)
cardFor <- function(doi, pmid) {
  hit <- character()
  if (!is.na(doi)) hit <- cardsAll$stem[!is.na(cardsAll$doi) & cardsAll$doi == doi]
  if (!length(hit) && !is.na(pmid)) hit <- cardsAll$stem[!is.na(cardsAll$pmid) & cardsAll$pmid == pmid]
  if (length(hit)) hit[1] else NA_character_
}
fmt <- function(e) if (is.null(e) || !nrow(e)) "" else
  paste(sprintf("%s = %s%s", e$parameter, ifelse(e$transform == "none", "", paste0(e$transform, " ")),
                signif(e$printed, 4)), collapse = "; ")
NOT_HUMAN_FIT <- "(?i)mouse|_rat(_|$)|invitro|in_vitro|_static_|cyno|_dog|_pig|_sheep|_monkey|_cell"
DRUG_VOCABULARY <- unique(c(keys$key, normaliseDrugToken(readCsv("candidate-drugs.csv")$drug),
                            normaliseDrugToken(unname(ABBREVIATIONS))))
# A route or tissue is no second drug (Ruppel's led50_lung, inhaled insulin
# against subcutaneous; Devin on PR 1324).
NOT_A_DRUG <- c("lung", "oral", "nasal", "rectal", "inhaled", "intravenous", "subcutaneous",
                "topical", "buccal", "dermal", "skin", "plasma", "blood", "brain", "liver")
DRUG_VOCABULARY <- setdiff(DRUG_VOCABULARY[nchar(DRUG_VOCABULARY) >= 4], NOT_A_DRUG)
# Whether a potency parameter acts on a pharmacokinetic quantity: the statement
# that uses it (the nearest line above with an assignment, for an expression
# that runs over several lines) assigns a clearance or rate.  Vellinga 2025's
# remifentanil IC50 inhibits CNS 7054's clearance, a pharmacokinetic
# interaction, beside the same fit's effect models (Devin on PR 1324).
COMBINATION_TEXT <- paste0("(?i)combin|co-?administ|concomitant|coadministered|interaction|",
                           "synerg|additiv|with and without|with or without|in the presence of|",
                           "\\bplus\\b|together|response surface|greco|co-?medicat")
ALTERNATIVES_TEXT <- "(?i)at most one\\b|mutually exclusive (treatment|drug|exposure)|only one .{0,40}non-?zero"
PK_LHS <- "(?i)(^|_)(cl[a-z0-9]*|kel|ka|k[0-9]{2}|q[0-9]?|inh)(_|$)"
potencyOnPK <- function(text, param) {
  bare <- sub("^l", "", param)
  pat <- paste0("\\b", bare, "\\b")
  at <- grep(pat, text, perl = TRUE)
  lhs <- character()
  for (i in at) {
    j <- i
    while (j > 1 && !grepl("<-", text[j], fixed = TRUE)) j <- j - 1
    l <- trimws(sub("<-.*", "", text[j]))
    if (!identical(l, bare) && !identical(l, param)) lhs <- c(lhs, l)
  }
  length(lhs) > 0 && all(grepl(PK_LHS, lhs, perl = TRUE))
}
pdFiles <- sort(c(files, list.files(file.path(libDir, "inst", "modeldb", "pharmacodynamics"),
                                    pattern = "\\.R$", full.names = TRUE)))
`%||%` <- function(a, b) if (is.null(a)) b else a
pdRows <- list()
for (f in pdFiles) {
  m <- readModel(f)
  if (is.null(m) || is.null(m$estimates)) next
  species <- asText(m$fields$population$species)
  if (nzchar(species) && !grepl("human", species, ignore.case = TRUE)) next
  e <- m$estimates
  pot <- e[grepl(POTENCY_PARAM, e$parameter, ignore.case = TRUE), , drop = FALSE]
  inter <- e[grepl(INTERACTION_PARAM, e$parameter, perl = TRUE), , drop = FALSE]
  stem <- sub("\\.R$", "", basename(f))
  text <- readLines(f, warn = FALSE)
  # A potency named for its endpoint is no second drug: Visscher 2025's
  # lec50_calcium is PTH's potency on calcium excretion, its label saying so
  # (CodeRabbit on PR 1324).  Checked before the split into pharmacodynamic and
  # pharmacokinetic potencies, so neither form takes it.
  endpointNamed <- vapply(seq_len(nrow(pot)), function(i) {
    d <- sub(POTENCY_PARAM, "", tolower(pot$parameter[i]), perl = TRUE)
    nzchar(d) && grepl(paste0("(?i)\\b", d, "\\s+(effect|response|excretion|level|lowering|change)"),
                       ifelse(is.na(pot$label[i]), "", pot$label[i]), perl = TRUE)
  }, logical(1))
  pot <- pot[!endpointNamed, , drop = FALSE]
  onPK <- vapply(pot$parameter, function(p) potencyOnPK(text, p), logical(1))
  pkPot <- pot[onPK, , drop = FALSE]
  pot <- pot[!onPK, , drop = FALSE]
  drugsOf <- unique(sub(POTENCY_PARAM, "", tolower(pot$parameter), perl = TRUE))
  pkDrugsOf <- unique(sub(POTENCY_PARAM, "", tolower(pkPot$parameter), perl = TRUE))
  # Fits in other species or in vitro are not leads for stanpumpR.
  if (grepl(NOT_HUMAN_FIT, stem, perl = TRUE)) next
  parts <- strsplit(stem, "_")[[1]]
  yearAt <- which(grepl("^[0-9]{4}[a-z]?$", parts))[1]
  tokens <- if (is.na(yearAt)) parts[-1] else parts[-seq_len(yearAt)]
  # A second DRUG, not a second endpoint, genotype or metabolite of one drug:
  # a potency parameter named for a drug other than the model's first, or two
  # drugs in the model's name with an interaction term or two potencies.
  fileDrugs <- unique(normaliseDrugToken(tokens))
  fileDrugs <- fileDrugs[fileDrugs %in% DRUG_VOCABULARY]
  potencyDrugs <- unique(normaliseDrugToken(unlist(strsplit(drugsOf, "_"))))
  potencyDrugs <- setdiff(potencyDrugs[potencyDrugs %in% DRUG_VOCABULARY], fileDrugs[1])
  # Drug-specific potencies alone are no combination: a class meta-analysis
  # gives each drug of a class its own EC50 with one drug per arm (Yao 2023's
  # SGLT2 inhibitors, "at most ONE"; CodeRabbit on PR 1324).  A potency named
  # for another drug counts only where the model says the drugs are given
  # together, and never in a model of alternatives; so do two drugs named in
  # the model's file with two potencies (CodeRabbit on PR 1324).
  desc <- asText(m$fields$description)
  alternatives <- grepl("(?i)\\bmbma\\b|meta-analys", paste(stem, desc), perl = TRUE) ||
    any(grepl(ALTERNATIVES_TEXT, text, perl = TRUE))
  together <- nrow(inter) > 0 || grepl(COMBINATION_TEXT, desc, perl = TRUE)
  # Two drugs the model's name carries are together where its description joins
  # them ("propofol and remifentanil", "ceftazidime-avibactam", "efavirenz +
  # tenofovir"); "febuxostat ... or allopurinol" are alternatives.
  named <- unique(tolower(tokens[normaliseDrugToken(tokens) %in% fileDrugs]))
  joined <- length(named) >= 2 && any(vapply(seq_along(named), function(i) any(vapply(
    named[-i], function(o) grepl(paste0("(?i)\\b", named[i], "\\s*(\\+|-|/|\\band\\b|\\bwith\\b)\\s*",
                                        o, "\\b"), desc, perl = TRUE), logical(1))), logical(1)))
  twoDrugs <- !alternatives &&
    ((length(potencyDrugs) >= 1 && together) ||
       (length(fileDrugs) >= 2 && (nrow(inter) > 0 || length(drugsOf) >= 2) && (together || joined)))
  pkDrugs <- unique(normaliseDrugToken(unlist(strsplit(pkDrugsOf, "_"))))
  pkDrugs <- setdiff(pkDrugs[pkDrugs %in% DRUG_VOCABULARY], fileDrugs[1])
  onlyPK <- !twoDrugs && length(pkDrugs) >= 1
  if (!twoDrugs && !onlyPK) next
  if (onlyPK) pot <- pkPot
  lib <- unique(keys$drug[keys$key %in% normaliseDrugToken(c(tokens, drugsOf, pkDrugsOf))])
  reference <- asText(m$fields$reference)
  doi <- regmatches(reference, regexpr("10\\.[0-9]{4,9}/[^[:space:]\"]+", reference))
  doi <- if (length(doi)) normaliseDoi(doi) else NA_character_
  pmid <- regmatches(reference, regexpr("(?i)PMID:?\\s*[0-9]+", reference, perl = TRUE))
  pmid <- if (length(pmid)) gsub("[^0-9]", "", pmid) else NA_character_
  pdRows[[stem]] <- data.frame(
    form = if (onlyPK) "one drug's concentration on the other's pharmacokinetics" else
      "two drugs in one effect model", model = stem,
    folder = basename(dirname(f)), drugs = paste(tokens, collapse = "_"),
    libraryDrugs = paste(lib, collapse = ";"),
    potency = substr(fmt(pot), 1, 300), interaction = substr(fmt(inter), 1, 300),
    description = substr(desc, 1, 300),
    n = asText(m$fields$population$n_subjects), card = cardFor(doi, pmid),
    doi = doi, pmid = pmid, reference = substr(reference, 1, 300), stringsAsFactors = FALSE)
}
pdCov <- interactions[nzchar(interactions$effects) & isPdEffect(interactions$effects) &
                        !grepl("unresolved:", interactions$effects), ]
pdInteractions <- rbind(
  do.call(rbind, pdRows),
  if (nrow(pdCov)) data.frame(
    form = "co-medication covariate on a pharmacodynamic parameter", model = pdCov$model,
    folder = "specificDrugs", drugs = pdCov$victim,
    libraryDrugs = paste(ifelse(pdCov$victimInLibrary, pdCov$victim, ""),
                         pdCov$perpetratorInLibrary, sep = ";"),
    potency = "", interaction = substr(pdCov$effects, 1, 300),
    description = paste0(pdCov$covariate, ": ", substr(pdCov$description, 1, 250)),
    n = pdCov$n, card = pdCov$card, doi = pdCov$doi, pmid = pdCov$pmid,
    reference = pdCov$reference, stringsAsFactors = FALSE))
pdInteractions$libraryDrugs <- gsub("^;+|;+$", "", gsub(";;+", ";", pdInteractions$libraryDrugs))
pdInteractions <- pdInteractions[order(!nzchar(pdInteractions$libraryDrugs), pdInteractions$form,
                                       pdInteractions$model), ]
rownames(pdInteractions) <- NULL
utils::write.csv(pdInteractions, file.path(outDir, "pd-interactions.csv"), row.names = FALSE, na = "")
message("wrote pd-interactions.csv (", nrow(pdInteractions), " rows)")

# ---- 8. covariate effects stanpumpR does not apply -------------------------------

# In the papers behind the models stanpumpR runs, every covariate effect
# nlmixr2lib transcribed (an e_ estimate) whose number is not in the model's
# code: either the card records it and the model holds the covariate at its
# reference (its header should say why), or neither card nor code has it and
# the card should record it.  A lead, as everything here: a number not found
# can be a different parameterisation of a covariate the model does apply.
sharedParams <- readCsv("shared-parameters.csv")
inUseModels <- drugOf$model[drugOf$inUse]
cov <- sharedParams[sharedParams$model %in% inUseModels & grepl("^e_", sharedParams$parameter) &
                      !sharedParams$residual & is.na(sharedParams$inCode), ]
cov$status <- ifelse(is.na(cov$inCard), "in neither card nor code",
                     "recorded on the card, not in the code")
cov$drug <- drugOf$drug[match(cov$model, drugOf$model)]
# The cross-check searched the files its card names, which for a paper cited
# by two drugs can be the other drug's (Stillemans 2021b: rosuvastatin's file,
# where darunavir's holds both numbers; Devin on PR 1324).  Search the drug's
# own model file as well before calling a number absent.
numberIn <- function(x, files) {
  files <- files[file.exists(files)]
  if (!length(files) || is.na(x)) return(FALSE)
  text <- paste(unlist(lapply(files, readLines, warn = FALSE)), collapse = "\n")
  v <- format(abs(x), scientific = FALSE, drop0trailing = TRUE, trim = TRUE)
  # A number of one or two figures (0.2, 0.25) turns up by chance: tocilizumab's
  # 0.2 is its assay's LLOQ.  Only three figures or more count as found.
  if (nchar(gsub("^[0.]+|\\.", "", v)) < 3) return(FALSE)
  grepl(paste0("(?<![0-9.])", gsub(".", "\\.", v, fixed = TRUE), "(?![0-9])"), text, perl = TRUE)
}
ownFiles <- lapply(seq_len(nrow(cov)), function(i) file.path(repo, unique(c(
  file.path("R", paste0("drugs_", cov$drug[i], ".R")),
  if (!is.na(cov$codeFiles[i])) strsplit(cov$codeFiles[i], ";", fixed = TRUE)[[1]]))))
cov <- cov[!vapply(seq_len(nrow(cov)), function(i) numberIn(cov$printed[i], ownFiles[[i]]),
                   logical(1)), ]
covariatesNotApplied <- cov[order(cov$drug, cov$model, cov$status),
                            c("drug", "model", "card", "parameter", "label", "printed", "transform",
                              "status", "source", "codeFiles")]
utils::write.csv(covariatesNotApplied, file.path(outDir, "covariates-not-applied.csv"),
                 row.names = FALSE, na = "")
message("wrote covariates-not-applied.csv (", nrow(covariatesNotApplied), " rows)")

# ---- 9. the QT interval and hERG -----------------------------------------------

# Steven L. Shafer, 2026-12-14: "It is probably also worth capturing any effect
# on hERG, since this is a constant worry of the FDA ... if two drugs [that]
# reduce hERG are given concurrently, perhaps stanpumpR should know that."  A
# model whose endpoint is the QT interval or hERG (a concentration-QTc model, a
# thorough QT study's fit), or a model whose description reports a QT finding.
# "Qt" alone is a tissue's blood flow in the PBPK models, so the pattern asks for
# the interval by name.
QT_TEXT <- paste0("QTc|dQT|ddQT|QT interval|QT prolong|QT/RR|hERG|HERG|IKr|",
                  "[Tt]orsade|[Pp]roarrhythm|_QT|QT_")
QT_ENDPOINT <- "(?i)(^|_)d{0,2}qtc?[a-z]*(_|$)|herg"
QT_PARAM <- "(?i)slope|qt|herg|ikr|emax|ec50|ic50|beta|alpha"
qtFiles <- sort(list.files(file.path(libDir, "inst", "modeldb"), pattern = "\\.R$",
                           full.names = TRUE, recursive = TRUE))
qtRows <- list()
for (f in qtFiles) {
  text <- paste(readLines(f, warn = FALSE), collapse = "\n")
  if (!grepl(QT_TEXT, text, perl = TRUE)) next
  stem <- sub("\\.R$", "", basename(f))
  if (grepl(NOT_HUMAN_FIT, stem, perl = TRUE)) next
  m <- readModel(f)
  if (is.null(m)) next
  species <- asText(m$fields$population$species)
  if (nzchar(species) && !grepl("human", species, ignore.case = TRUE)) next
  desc <- asText(m$fields$description)
  parts <- strsplit(stem, "_")[[1]]
  yearAt <- which(grepl("^[0-9]{4}[a-z]?$", parts))[1]
  tokens <- if (is.na(yearAt)) parts[-1] else parts[-seq_len(yearAt)]
  # The endpoint is the QT interval where the model's name says so or where it
  # fits QT observations (Davis 2008's QT ~, Hong 2015's QTc ~; CodeRabbit on
  # PR 1324).
  endpoint <- grepl(QT_ENDPOINT, paste(tokens, collapse = "_"), perl = TRUE) ||
    any(grepl("(?i)^\\s*d{0,2}qtc?[a-z0-9_]*\\s*~", strsplit(text, "\n", fixed = TRUE)[[1]],
              perl = TRUE))
  # Where the model only mentions the QT interval, the sentence that does.
  sentences <- unlist(strsplit(desc, "(?<=[.;])\\s+", perl = TRUE))
  said <- sentences[grepl(QT_TEXT, sentences, perl = TRUE)]
  e <- m$estimates
  est <- if (is.null(e)) NULL else e[grepl(QT_PARAM, e$parameter, perl = TRUE), , drop = FALSE]
  lib <- unique(keys$drug[keys$key %in% normaliseDrugToken(tokens)])
  reference <- asText(m$fields$reference)
  doi <- regmatches(reference, regexpr("10\\.[0-9]{4,9}/[^[:space:]\"]+", reference))
  doi <- if (length(doi)) normaliseDoi(doi) else NA_character_
  pmid <- regmatches(reference, regexpr("(?i)PMID:?\\s*[0-9]+", reference, perl = TRUE))
  pmid <- if (length(pmid)) gsub("[^0-9]", "", pmid) else NA_character_
  qtRows[[stem]] <- data.frame(
    form = if (endpoint) "QT or hERG endpoint model" else "mentions a QT or hERG finding",
    model = stem, folder = basename(dirname(f)), drugs = paste(tokens, collapse = "_"),
    libraryDrugs = paste(lib, collapse = ";"),
    estimates = substr(fmt(est), 1, 300),
    said = substr(paste(said, collapse = " "), 1, 300),
    n = asText(m$fields$population$n_subjects), card = cardFor(doi, pmid),
    doi = doi, pmid = pmid, reference = substr(reference, 1, 300), stringsAsFactors = FALSE)
}
qtHerg <- do.call(rbind, qtRows)
qtHerg <- qtHerg[order(!nzchar(qtHerg$libraryDrugs), qtHerg$form, qtHerg$model), ]
rownames(qtHerg) <- NULL
utils::write.csv(qtHerg, file.path(outDir, "qt-herg.csv"), row.names = FALSE, na = "")
message("wrote qt-herg.csv (", nrow(qtHerg), " rows)")

# ---- 10. autoinduction and time-dependent clearance -----------------------------

# Steven L. Shafer, 2026-12-14: the antiseizure drugs "induce / inhibit their
# own metabolism", and autoinduction "is exactly what needs to be in the model"
# of the pharmacokinetic interaction engine.  Every human model whose text
# describes a clearance that changes with the drug's own exposure or with time,
# sorted by its kind: induction of an enzyme (autoinduction, an enzyme pool or
# turnover, de-induction), mechanism-based (time-dependent) inhibition, and the
# rest, mostly antibodies whose clearance falls as the target is consumed,
# which is not an enzyme's doing and is listed but not handed on.
AUTO_TEXT <- paste0("(?i)autoinduc|auto-induc|self-induc|auto-?inhibit|self-inhibit|enzyme turnover|",
                    "enzyme pool|\\bkenz|kdeg_?enz|time-dependent (total )?clearance|",
                    "time-varying (total )?clearance|inhibition compartment|mechanism-based inhibit|",
                    "time-dependent inhibit|",
                    "kinact|induction half|de-?induction|enzyme induction")
AUTO_PARAM <- "(?i)enz|kdeg|kin$|^kin|ind|emax|ec50|ic50|kinact|^ki$|_ki$|tdcl|tcl|kdecay|ktime|lambda|imax|inh|t50|kdes"
# What a model does, read from its own model block rather than its prose (Devin
# on PR 1328: Freyer's text names an autoinduction its extraction removed,
# Demin's kinact is target binding, Zhou's names an induction arm it omits, and
# Bae's enzyme turnover is inhibited, not induced).  A clearance (cl, kel, k10,
# vmax, an intrinsic clearance) is followed through the variables it is built
# from; it changes when it reaches a state that is not a pharmacokinetic
# compartment (an enzyme pool, an inhibition or effect compartment), time, or
# the dose.  The direction is read from the description's sentences that are
# not negated.
PK_STATE <- "(?i)^(central|centr|depot|peripheral|periph|transit|gut|absorption|isf)[0-9_a-z]*$"
autoDrivers <- function(code) {
  joined <- paste(code, collapse = "\n")
  states <- unique(gsub("^d/dt\\(|\\)$", "", regmatches(joined, gregexpr("d/dt\\([A-Za-z0-9_.]+\\)", joined))[[1]]))
  hit <- regmatches(code, regexec("^\\s*([A-Za-z.][A-Za-z0-9_.]*)\\s*(<-|=)\\s*(.*)$", code))
  hit <- hit[lengths(hit) == 4]
  rhs <- tapply(vapply(hit, `[`, "", 4), vapply(hit, `[`, "", 2), paste, collapse = " ")
  tokensOf <- function(x) unique(regmatches(x, gregexpr("[A-Za-z.][A-Za-z0-9_.]*", x))[[1]])
  clearance <- names(rhs)[grepl("(?i)^(cl|kel|k10|k20|vmax|clint)([._0-9a-z]*)$", names(rhs))]
  # The elimination term of a central compartment's equation, where the change
  # is often applied (Kerbusch's -cl * enz_pool * Cc, Mockeliunas's
  # -kel * central * inh): its other factors join the clearance.  Only the terms
  # that carry a clearance, so a target-binding term is not taken (Demin).
  dd <- regmatches(code, regexec("^\\s*d/dt\\((central[A-Za-z0-9_.]*)\\)\\s*(<-|=)\\s*(.*)$", code))
  dd <- as.character(unlist(lapply(dd[lengths(dd) == 4], `[`, 4)))
  terms <- if (length(dd)) unlist(strsplit(dd, "(?<![eE])[+-]", perl = TRUE)) else character()
  terms <- terms[grepl("(?i)\\b(cl|kel|k10|k20|vmax|clint)[._0-9a-z]*\\b", terms, perl = TRUE)]
  clearance <- unique(c(clearance, unlist(lapply(terms, tokensOf))))
  seen <- character(); todo <- clearance
  for (depth in 1:5) {
    todo <- setdiff(todo, seen); if (!length(todo)) break
    seen <- c(seen, todo)
    todo <- unique(unlist(lapply(todo, function(v) if (v %in% names(rhs)) tokensOf(rhs[[v]]))))
  }
  tokens <- unique(c(seen, todo))
  c(state = any(tokens %in% states[!grepl(PK_STATE, states)]),
    time = any(tokens %in% c("t", "time", "TIME", "tad")) || any(grepl("(?i)t50$|kdes|_time$|^tdcl", tokens)),
    dose = any(grepl("(?i)^(dose|amt)", tokens)),
    # A covariate named for the mechanism (Yip 2021's AUTOIND_STATUS).
    covariate = any(grepl("(?i)autoind|induc|^ind_|inhib", tokens)))
}
autoKind <- function(m, desc) {
  if (grepl("(?i)^\\s*in vitro", desc, perl = TRUE)) return("in vitro enzyme kinetics")
  drivers <- autoDrivers(m$modelLines)
  if (!any(drivers)) return("mentioned, not in the model's equations")
  # A keyword counts unless a negation stands in the few words before it
  # (Freyer's "autoinduction ... is also not represented" is caught by the
  # equations; Zhou's omitted arm here).  The specific terms decide first:
  # Svensson's "inhibition" belongs to its bacterial kill, not its clearance.
  said <- function(pattern) {
    at <- gregexpr(pattern, desc, perl = TRUE)[[1]]
    if (at[1] < 0) return(FALSE)
    any(vapply(at, function(i) !grepl("(?i)\\b(not|no|without|omit\\w*|absent|collapsed|instead|excluded|removed)\\b",
                                       substr(desc, max(1, i - 60), i - 1), perl = TRUE), logical(1)))
  }
  autoInduces <- said("(?i)autoinduc|auto-induc|self-induc")
  autoInhibits <- said("(?i)auto-?inhibit|self-inhibit")
  induces <- autoInduces || (!autoInhibits && said("(?i)induc"))
  inhibits <- autoInhibits || (!autoInduces && said("(?i)inhibit|inactivat|kinact|suppress"))
  if (induces && !inhibits) return("enzyme induction (autoinduction)")
  if (inhibits && !induces) return("inhibition of its own clearance")
  if (induces && inhibits) return("induction and inhibition")
  if (drivers[["dose"]] && !drivers[["state"]]) return("dose-dependent clearance")
  "time-dependent clearance"
}
autoRows <- list()
for (f in qtFiles) {
  text <- paste(readLines(f, warn = FALSE), collapse = "\n")
  if (!grepl(AUTO_TEXT, text, perl = TRUE)) next
  stem <- sub("\\.R$", "", basename(f))
  if (grepl(NOT_HUMAN_FIT, stem, perl = TRUE)) next
  m <- readModel(f)
  if (is.null(m)) next
  species <- asText(m$fields$population$species)
  if (nzchar(species) && !grepl("human", species, ignore.case = TRUE)) next
  desc0 <- asText(m$fields$description)
  kind <- autoKind(m, desc0)
  desc <- asText(m$fields$description)
  sentences <- unlist(strsplit(desc, "(?<=[.;])\\s+", perl = TRUE))
  said <- sentences[grepl(AUTO_TEXT, sentences, perl = TRUE)]
  parts <- strsplit(stem, "_")[[1]]
  yearAt <- which(grepl("^[0-9]{4}[a-z]?$", parts))[1]
  tokens <- if (is.na(yearAt)) parts[-1] else parts[-seq_len(yearAt)]
  e <- m$estimates
  est <- if (is.null(e)) NULL else e[grepl(AUTO_PARAM, e$parameter, perl = TRUE), , drop = FALSE]
  lib <- unique(keys$drug[keys$key %in% normaliseDrugToken(tokens)])
  reference <- asText(m$fields$reference)
  doi <- regmatches(reference, regexpr("10\\.[0-9]{4,9}/[^[:space:]\"]+", reference))
  doi <- if (length(doi)) normaliseDoi(doi) else NA_character_
  pmid <- regmatches(reference, regexpr("(?i)PMID:?\\s*[0-9]+", reference, perl = TRUE))
  pmid <- if (length(pmid)) gsub("[^0-9]", "", pmid) else NA_character_
  autoRows[[stem]] <- data.frame(
    kind = kind, model = stem, folder = basename(dirname(f)), drugs = paste(tokens, collapse = "_"),
    libraryDrugs = paste(lib, collapse = ";"),
    estimates = substr(fmt(est), 1, 300),
    said = substr(paste(said, collapse = " "), 1, 300),
    n = asText(m$fields$population$n_subjects), card = cardFor(doi, pmid),
    doi = doi, pmid = pmid, reference = substr(reference, 1, 300), stringsAsFactors = FALSE)
}
autoinduction <- do.call(rbind, autoRows)
autoinduction <- autoinduction[order(!nzchar(autoinduction$libraryDrugs), autoinduction$kind,
                                     autoinduction$model), ]
rownames(autoinduction) <- NULL
utils::write.csv(autoinduction, file.path(outDir, "autoinduction.csv"), row.names = FALSE, na = "")
message("wrote autoinduction.csv (", nrow(autoinduction), " rows)")

# ---- summary -------------------------------------------------------------------

md <- function(df, cols) {
  if (!nrow(df)) return("(none)")
  cells <- vapply(cols, function(c) gsub("\\|", "/", gsub("\n", " ", as.character(df[[c]]))),
                  character(nrow(df)))
  if (is.null(dim(cells))) cells <- matrix(cells, nrow = 1)
  c(paste0("| ", paste(cols, collapse = " | "), " |"),
    paste0("|", paste(rep("---", length(cols)), collapse = "|"), "|"),
    apply(cells, 1, function(r) paste0("| ", paste(ifelse(is.na(r), "", r), collapse = " | "), " |")))
}

inUse <- variability[variability$inUse, ]
inUseModels <- unique(inUse[, c("drug", "model", "card", "cardRecordsVariability", "doi", "pmid")])
inUseModels$iiv <- vapply(inUseModels$model, function(x) {
  # A variance fixed at 0 is no variability: nlmixr2lib writes it so where
  # the paper estimated none, or reported none.
  r <- inUse[inUse$model == x & inUse$kind == "IIV" & !(inUse$fixed & inUse$value == 0), ]
  paste(sprintf("%s %s", r$parameter, ifelse(is.na(r$cvPercent), signif(r$value, 3),
                                              paste0(r$cvPercent, "%"))), collapse = "; ")
}, character(1))
inUseModels$iov <- vapply(inUseModels$model, function(x) sum(inUse$model == x & inUse$kind == "IOV"),
                          integer(1))
inUseModels$residual <- vapply(inUseModels$model, function(x) {
  r <- inUse[inUse$model == x & inUse$kind == "residual", ]
  paste(sprintf("%s %s", r$term, ifelse(r$fixed & r$value == 0, "not reported",
                                         signif(r$value, 3))), collapse = "; ")
}, character(1))
toRecord <- inUseModels[!(inUseModels$cardRecordsVariability %in% TRUE), ]

both <- interactions[interactions$bothInLibrary, ]
victimOnly <- interactions[interactions$victimInLibrary & !interactions$bothInLibrary, ]

lines <- c(
  "# nlmixr2lib: variability and drug interactions",
  "",
  sprintf("Generated by `data-raw/nlmixr2libVariabilityInteractions.R` against nlmixr2lib (commit %s) and stanpumpR %s.",
          libCommit, repoCommit),
  "Do not edit by hand; rerun the script after `data-raw/nlmixr2libCrossCheck.R`.  Every number is a lead for the",
  "paper, never a value for a model: it enters stanpumpR only after it is read in the paper, with its table or page.",
  "A CV is `100 sqrt(exp(omega^2) - 1)`, which assumes the eta enters exponentially on a log-named parameter.",
  "",
  "## Counts",
  "",
  sprintf("- Variability terms transcribed for models of Drug Library drugs: %d, in %d models of %d drugs.",
          nrow(variability), length(unique(variability$model)), length(unique(variability$drug))),
  sprintf("- Of those, the model of the paper behind a model stanpumpR runs: %d models; their card records the paper's variability for %d of them.",
          nrow(inUseModels), sum(inUseModels$cardRecordsVariability %in% TRUE)),
  sprintf("- Co-medication covariates: %d, in %d models.  Victim in the Drug Library: %d; victim and perpetrator both in it: %d.",
          nrow(interactions), length(unique(interactions$model)),
          sum(interactions$victimInLibrary), nrow(both)),
  "",
  sprintf("- Pharmacodynamic interactions: %d models with two drugs in one effect model (%d naming a Drug Library drug); %d co-medication covariates on a pharmacodynamic parameter (%d naming one).  Beside them, %d models of two drugs where one's concentration changes the other's pharmacokinetics (%d naming a Drug Library drug).",
          sum(pdInteractions$form == "two drugs in one effect model"),
          sum(pdInteractions$form == "two drugs in one effect model" & nzchar(pdInteractions$libraryDrugs)),
          sum(pdInteractions$form == "co-medication covariate on a pharmacodynamic parameter"),
          sum(pdInteractions$form == "co-medication covariate on a pharmacodynamic parameter" &
                nzchar(pdInteractions$libraryDrugs)),
          sum(grepl("pharmacokinetics", pdInteractions$form)),
          sum(grepl("pharmacokinetics", pdInteractions$form) & nzchar(pdInteractions$libraryDrugs))),
  sprintf("- Genetic covariates (a gene, variant or metaboliser phenotype): %d, in %d models; on a Drug Library drug: %d, in the papers an implemented drug names: %d (`genetic-covariates.csv`).",
          nrow(genetic), length(unique(genetic$model)), sum(genetic$inLibrary), sum(genetic$inUse)),
  sprintf("- Covariate effects in papers an implemented drug names (its source or a cross-check) whose number is not in the code: %d (%d recorded on the card, %d in neither), for %d drugs (`covariates-not-applied.csv`).",
          nrow(covariatesNotApplied), sum(covariatesNotApplied$status != "in neither card nor code"),
          sum(covariatesNotApplied$status == "in neither card nor code"),
          length(unique(covariatesNotApplied$drug))),
  sprintf("- The QT interval and hERG: %d models (%d with the QT interval or hERG as their endpoint), %d naming a Drug Library drug (`qt-herg.csv`).",
          nrow(qtHerg), sum(qtHerg$form == "QT or hERG endpoint model"), sum(nzchar(qtHerg$libraryDrugs))),
  sprintf("- Autoinduction and time-dependent clearance: %d models (`autoinduction.csv`), by what the model's equations do: %s; naming a Drug Library drug: %d.",
          nrow(autoinduction),
          paste(sprintf("%s %d", names(table(autoinduction$kind)), as.integer(table(autoinduction$kind))), collapse = ", "),
          sum(nzchar(autoinduction$libraryDrugs))),
  "",
  "## Clearance that changes with exposure or time, a Drug Library drug named",
  "",
  md(autoinduction[nzchar(autoinduction$libraryDrugs), ],
     c("model", "libraryDrugs", "kind", "estimates", "card", "doi")),
  "",
  "## The QT interval and hERG, a Drug Library drug named",
  "",
  md(qtHerg[nzchar(qtHerg$libraryDrugs), ], c("model", "libraryDrugs", "form", "estimates", "card", "doi")),
  "",
  "## Two drugs in one effect model, a Drug Library drug among them",
  "",
  md(pdInteractions[pdInteractions$form == "two drugs in one effect model" &
                      nzchar(pdInteractions$libraryDrugs), ],
     c("model", "libraryDrugs", "potency", "interaction", "card", "doi")),
  "",
  "## Variability of the models stanpumpR runs, not yet recorded on their cards",
  "",
  "The paper is the source of a model stanpumpR runs (the cross-check's closest model of a shared paper, for an",
  "implemented drug), and its digest card has no `### Variability` section.  Read the paper and its supplement and",
  "record what they print (papers/digests/README.md).",
  "",
  md(toRecord[order(toRecord$drug), ], c("drug", "model", "card", "iiv", "iov", "residual")),
  "",
  "## Interactions where both drugs are in the Drug Library",
  "",
  md(both, c("victim", "perpetratorInLibrary", "inStanpumpR", "model", "covariate", "effects", "doi")),
  ""
)
writeLines(lines, file.path(outDir, "variability-interactions.md"), useBytes = TRUE)
message("wrote variability-interactions.md")

# ---- the handoff to Paper Management ------------------------------------------

# Steven L. Shafer, 2026-12-13: the papers to obtain, and the cards to re-read
# for variability and interactions, each to be written into its digest.  A
# paper without a card may still be in the archive, unread: Paper Management
# checks before obtaining it.
firstDrug <- function(d) sub(";.*", "", d)
handoffRow <- function(action, reason, drug, doi, pmid, card, model, detail)
  data.frame(action = action, reason = reason, drug = firstDrug(drug), doi = tolower(doi),
             pmid = pmid, card = card, nlmixr2libModel = model, detail = detail,
             stringsAsFactors = FALSE)
uncited <- shared[is.na(shared$card) & shared$implementedDrug & shared$closestModelOfPaper, ]
toRead <- variability[variability$inUse & !is.na(variability$card) &
                        !(variability$cardRecordsVariability %in% TRUE), ]
xRead <- interactions[!is.na(interactions$card) & interactions$victimInLibrary, ]
xGet <- interactions[is.na(interactions$card) & interactions$victimInLibrary, ]
byCard <- function(d, detail) do.call(rbind, lapply(split(d, d$card), function(g)
  handoffRow("reread", NA, g$drug[1] %||% g$victim[1], g$doi[1], g$pmid[1], g$card[1],
             paste(unique(g$model), collapse = ";"), detail(g))))
handoff <- rbind(
  handoffRow("download", "source_of_a_stanpumpR_model_no_card", uncited$libraryDrug,
             sub("^doi:", "", uncited$citation), NA, NA, uncited$model,
             paste("cited in", uncited$codeFiles, "with no digest card")),
  handoffRow("download", "larger_study_than_the_drug_s_own", larger$libraryDrug, larger$doi,
             larger$pmid, NA, larger$model,
             paste0(larger$n, " subjects against ", larger$largestCodedN, "; ",
                    substr(larger$disease, 1, 120))),
  handoffRow("download", "interaction_covariate", xGet$victim, xGet$doi, xGet$pmid, NA, xGet$model,
             paste0(xGet$covariate, ": ", substr(xGet$description, 1, 120),
                    ifelse(nzchar(xGet$effects), paste0(" [", substr(xGet$effects, 1, 80), "]"), ""))),
  transform(byCard(toRead, function(g) paste0("nlmixr2lib transcribed ", sum(g$kind == "IIV"),
                                              " IIV, ", sum(g$kind == "IOV"), " IOV, ",
                                              sum(g$kind == "residual"), " residual terms")),
            reason = "variability"),
  transform(byCard(transform(xRead, drug = victim), function(g)
    substr(paste(unique(g$covariate), collapse = "; "), 1, 200)), reason = "interaction_covariate"))
pdLib <- pdInteractions[nzchar(pdInteractions$libraryDrugs), ]
pdGet <- pdLib[is.na(pdLib$card), ]
pdRead <- pdLib[!is.na(pdLib$card), ]
covRead <- covariatesNotApplied[covariatesNotApplied$status == "in neither card nor code" &
                                  !is.na(covariatesNotApplied$card), ]
handoff <- rbind(handoff,
  if (nrow(pdGet)) handoffRow(rep("download", nrow(pdGet)), rep("pd_interaction", nrow(pdGet)), pdGet$libraryDrugs,
             pdGet$doi, pdGet$pmid, NA, pdGet$model,
             paste0(pdGet$form, ": ", substr(paste(pdGet$potency, pdGet$interaction), 1, 160))),
  if (nrow(pdRead)) transform(byCard(transform(pdRead, drug = libraryDrugs), function(g)
    substr(paste0(g$form[1], ": ", paste(g$potency, g$interaction, collapse = " | ")), 1, 200)),
    reason = "pd_interaction"),
  if (nrow(covRead)) transform(byCard(transform(covRead, doi = NA, pmid = NA), function(g)
    substr(paste("covariate effects the card does not record:", paste(g$parameter, collapse = ", ")),
           1, 200)), reason = "covariate_not_recorded"))
geneLib <- genetic[genetic$inLibrary, ]
geneGet <- geneLib[is.na(geneLib$card), ]
geneRead <- geneLib[!is.na(geneLib$card), ]
handoff <- rbind(handoff,
  if (nrow(geneGet)) handoffRow(rep("download", nrow(geneGet)), rep("genetic_covariate", nrow(geneGet)), geneGet$drug,
             geneGet$doi, geneGet$pmid, NA, geneGet$model,
             paste0(geneGet$covariate, ": ", substr(geneGet$description, 1, 120),
                    ifelse(nzchar(geneGet$effects), paste0(" [", substr(geneGet$effects, 1, 80), "]"), ""))),
  if (nrow(geneRead)) transform(byCard(geneRead, function(g)
    substr(paste(unique(g$covariate), collapse = "; "), 1, 200)), reason = "genetic_covariate"))
qtLib <- qtHerg[nzchar(qtHerg$libraryDrugs), ]
qtGet <- qtLib[is.na(qtLib$card), ]
qtRead <- qtLib[!is.na(qtLib$card), ]
handoff <- rbind(handoff,
  if (nrow(qtGet)) handoffRow(rep("download", nrow(qtGet)), rep("qt_herg", nrow(qtGet)), qtGet$libraryDrugs,
             qtGet$doi, qtGet$pmid, NA, qtGet$model,
             paste0(qtGet$form, ": ", substr(paste(qtGet$estimates, qtGet$said), 1, 160))),
  if (nrow(qtRead)) transform(byCard(transform(qtRead, drug = libraryDrugs), function(g)
    substr(paste0(g$form[1], ": ", paste(g$model, collapse = "; ")), 1, 200)), reason = "qt_herg"))
# Every kind, for a Drug Library drug: a paper whose extraction left the
# mechanism out may still quantify it (Freyer's day-1 and day-2 clearances),
# and its kind says so.
autoLib <- autoinduction[nzchar(autoinduction$libraryDrugs), ]
autoGet <- autoLib[is.na(autoLib$card), ]
autoRead <- autoLib[!is.na(autoLib$card), ]
handoff <- rbind(handoff,
  if (nrow(autoGet)) handoffRow(rep("download", nrow(autoGet)), rep("autoinduction", nrow(autoGet)), autoGet$libraryDrugs,
             autoGet$doi, autoGet$pmid, NA, autoGet$model,
             paste0(autoGet$kind, ": ", substr(paste(autoGet$estimates, autoGet$said), 1, 160))),
  if (nrow(autoRead)) transform(byCard(transform(autoRead, drug = libraryDrugs), function(g)
    substr(paste0(g$kind[1], ": ", paste(g$model, collapse = "; ")), 1, 200)), reason = "autoinduction"))
# No paper by Gideon Koren is obtained or used (AGENTS.md), and nlmixr2lib's
# rows carry no author list of their own, so a model whose reference names him
# is found in its file and its rows dropped here (Devin's review of PR 1334:
# Cirrincione-Dall 2011's tacrolimus poster was asked for).  "Koren G" alone,
# not every Koren: Koren MJ's olpasiran trial is another man's.
KOREN <- "\\bKoren G\\b|Gideon Koren"
korenModels <- sub("\\.R$", "", basename(files))[vapply(files, function(f) {
  m <- readModel(f)
  !is.null(m) && grepl(KOREN, asText(m$fields$reference))
}, logical(1))]
korenRow <- vapply(strsplit(as.character(handoff$nlmixr2libModel), ";"),
                   function(x) any(x %in% korenModels), logical(1))
if (any(korenRow)) message("left out of the handoff, Koren: ",
                           paste(unique(handoff$nlmixr2libModel[korenRow]), collapse = ", "))
handoff <- handoff[!korenRow, ]
utils::write.csv(data.frame(model = korenModels), file.path(outDir, "koren-models.csv"),
                 row.names = FALSE)
handoff <- handoff[order(handoff$action, handoff$reason, handoff$drug), ]
utils::write.csv(handoff, file.path(outDir, "paper-management-handoff.csv"), row.names = FALSE, na = "")
message("wrote paper-management-handoff.csv (", nrow(handoff), " rows)")
