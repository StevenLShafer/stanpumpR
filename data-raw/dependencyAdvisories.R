# -----------------------------------------------------------------------------
# Is any pinned dependency the subject of a published security advisory?
# -----------------------------------------------------------------------------
# Steven L. Shafer, 2026-12-28: "There is a web site that documents whether R
# packages are free of malware.  We used it to identify that handsontable was
# not being updated and could be compromised by malware.  Do we still use
# that?"  Nothing did: the Handsontable check of November 2026
# (docs/grid-replacement.md) was made once, by hand.  This is the routine
# version, run weekly by .github/workflows/dependency-advisories.yaml and on a
# pull request that changes a lockfile.
#
# WHAT IT ASKS, AND OF WHOM
# =========================
# Every package and version the lockfiles pin is looked up in OSV
# (https://osv.dev), the open database of vulnerabilities that gathers GitHub's
# advisories, the R Consortium's advisory database for CRAN and Bioconductor
# (ids RSEC-...) and the others.  Two calls, both public and unauthenticated,
# their shapes read on OSV's own documentation on 2026-12-28:
#
#   POST /v1/querybatch   {"queries": [{"package": {"ecosystem", "name"},
#                          "version"}]}; the results come back in the order
#                          asked, each with the ids of the advisories that
#                          affect that version and nothing else
#   GET  /v1/vulns/<id>   the advisory itself: summary, aliases, withdrawn
#
# Only package names and versions are sent, which the public lockfiles already
# publish.  Nothing of a user, a case or a credential is.
#
# WHAT IT CANNOT SEE.  Read this before reading a green run as "safe".
# ====================================================================
#   * MALWARE AS SUCH.  OSV lists advisories somebody has published.  A package
#     nobody has reported on is absent, not cleared.
#   * A JAVASCRIPT LIBRARY BUNDLED INSIDE AN R PACKAGE, which is the Handsontable
#     case itself: rhandsontable 0.3.8 carried Handsontable 6.2.2, and the
#     advisory (CVE-2021-23446) is against Handsontable on npm, not against
#     rhandsontable on CRAN.  A lookup of renv.lock would have said nothing.
#     Such a library is looked up by hand when a package that draws in the
#     browser is added (docs/security-hardening.md, *Adding something new*).
#   * WHETHER A PACKAGE IS STILL MAINTAINED.  "Frozen since 2018" is not an
#     advisory.
#   * R'S OWN ADVISORIES.  The R Consortium's database is young and small, so
#     for R packages a clean answer is weak evidence; for npm it is strong.
#   * WHAT IS NOT IN A LOCKFILE: the API's container, which installs the
#     current CRAN binaries and not renv.lock's (deploy/cloudrun/Dockerfile),
#     the GitHub Actions the workflows pin, and R itself.
#
# IT FAILS WHEN IT COULD NOT ASK.  A check that passes in silence because the
# network was down is worse than no check, so a request that fails, or an
# answer of the wrong shape or length, stops the run with an error.
#
# AN ADVISORY THAT DOES NOT APPLY is recorded, never ignored in code:
# .github/dependency-advisories-accepted.csv, one row per advisory and package,
# with the reason, who decided and when.  A row there is a security decision,
# so it is Steven L. Shafer's to make, not a session's.  A row that no longer
# matches anything is said, so the list does not silt up.
#
# Base R and jsonlite only; the HTTP calls go through the system's curl.  The
# two calls are arguments (`post`, `get`) so that
# tests/testthat/test-dependency-advisories.R runs the whole check with no
# network.
# -----------------------------------------------------------------------------

DEPENDENCY_ADVISORY_API <- "https://api.osv.dev/v1"

# The lockfiles read, relative to the repository's root.  The workflow's
# pull_request paths are held to this list by the test.
DEPENDENCY_LOCKFILES <- c(
  r = "renv.lock",
  npm = "tools/viewer/build/package-lock.json",
  npm = "videos/build/package-lock.json"
)

DEPENDENCY_ADVISORY_ACCEPTED <- ".github/dependency-advisories-accepted.csv"

# Queries per request.  OSV states no maximum; its paging starts when one
# request's answers pass 3,000 advisories, which a few hundred queries of
# mostly clean packages never approach.
DEPENDENCY_ADVISORY_BATCH <- 250L

DEPENDENCY_ADVISORY_COLUMNS <- c("ecosystem", "name", "version", "lockfile")

# The repositories whose packages are CRAN's: renv writes the repository's NAME
# from the lockfile's own list, and Posit's mirrors have been named each of
# these.
DEPENDENCY_CRAN_REPOSITORIES <- c("CRAN", "RSPM", "PPM", "P3M")

dependencyNone <- function() {
  data.frame(ecosystem = character(0), name = character(0), version = character(0),
             lockfile = character(0), stringsAsFactors = FALSE)
}

# The packages renv.lock pins.  A package from somewhere OSV has no ecosystem
# for (a GitHub remote, a local file) comes back with ecosystem NA: it is
# reported as not checked, never dropped.
dependenciesOfRenvLock <- function(path, lockfile = path) {
  lock <- jsonlite::fromJSON(path, simplifyVector = FALSE)
  packages <- lock[["Packages"]]
  if (!is.list(packages) || length(packages) == 0) stop(lockfile, " names no packages")
  rows <- lapply(names(packages), function(key) {
    p <- packages[[key]]
    one <- function(field) {
      value <- p[[field]]
      if (is.character(value) && length(value) == 1 && !is.na(value)) value else NA_character_
    }
    source <- one("Source")
    repository <- one("Repository")
    ecosystem <- if (identical(source, "Bioconductor")) "Bioconductor"
                 else if (identical(source, "Repository") && repository %in% DEPENDENCY_CRAN_REPOSITORIES) "CRAN"
                 else NA_character_
    name <- one("Package")
    data.frame(ecosystem = ecosystem, name = if (is.na(name)) key else name,
               version = one("Version"), lockfile = lockfile, stringsAsFactors = FALSE)
  })
  out <- do.call(rbind, rows)
  if (anyNA(out$version)) stop(lockfile, " pins no version for: ",
                               paste(out$name[is.na(out$version)], collapse = ", "))
  out
}

# The packages an npm lockfile pins (lockfileVersion 2 or 3: the `packages`
# map, whose keys are paths).  The name is what follows the LAST node_modules/
# (a nested copy, node_modules/a/node_modules/b, is b; a scope is part of the
# name, @scope/b), unless the entry carries a name of its own (an alias).  The
# root entry "" is this project, and a link points at a folder, not a release.
dependenciesOfNpmLock <- function(path, lockfile = path) {
  lock <- jsonlite::fromJSON(path, simplifyVector = FALSE)
  packages <- lock[["packages"]]
  if (!is.list(packages)) stop(lockfile, " has no `packages` map (npm lockfileVersion 2 or 3 is read)")
  keys <- setdiff(names(packages), "")
  rows <- lapply(keys, function(key) {
    p <- packages[[key]]
    if (isTRUE(p[["link"]])) return(NULL)
    name <- p[["name"]]
    if (!is.character(name) || length(name) != 1) name <- sub("^.*node_modules/", "", key)
    version <- p[["version"]]
    if (!is.character(version) || length(version) != 1) stop(lockfile, " pins no version for ", key)
    data.frame(ecosystem = "npm", name = name, version = version, lockfile = lockfile,
               stringsAsFactors = FALSE)
  })
  rows <- rows[!vapply(rows, is.null, logical(1))]
  if (length(rows) == 0) return(dependencyNone())
  unique(do.call(rbind, rows))
}

# Every pinned dependency of the repository at `root`
lockedDependencies <- function(root = ".", lockfiles = DEPENDENCY_LOCKFILES) {
  parts <- lapply(seq_along(lockfiles), function(i) {
    path <- file.path(root, lockfiles[[i]])
    if (!file.exists(path)) stop("lockfile not found: ", lockfiles[[i]])
    switch(names(lockfiles)[i],
           r = dependenciesOfRenvLock(path, lockfiles[[i]]),
           npm = dependenciesOfNpmLock(path, lockfiles[[i]]),
           stop("no reader for a lockfile of kind '", names(lockfiles)[i], "'"))
  })
  out <- do.call(rbind, parts)
  rownames(out) <- NULL
  out
}

# --- the two calls -----------------------------------------------------------

osvCurl <- function(args) {
  # system2() hands its arguments to a shell unquoted, and one of them (the
  # Content-Type header) holds a space
  out <- suppressWarnings(system2("curl", shQuote(c("--silent", "--show-error", "--fail",
                                                    "--max-time", "60", "--retry", "3",
                                                    "--retry-delay", "5", args)),
                                  stdout = TRUE, stderr = TRUE))
  status <- attr(out, "status")
  if (!is.null(status) && status != 0)
    stop("the OSV request failed (curl exit ", status, "): ", paste(out, collapse = " "))
  paste(out, collapse = "\n")
}

# POST one batch of queries; returns the parsed answer
osvPost <- function(queries) {
  body <- tempfile(fileext = ".json")
  on.exit(unlink(body))
  writeLines(jsonlite::toJSON(list(queries = queries), auto_unbox = TRUE), body, useBytes = TRUE)
  jsonlite::fromJSON(osvCurl(c("--request", "POST", "--header", "Content-Type: application/json",
                               "--data-binary", paste0("@", body),
                               paste0(DEPENDENCY_ADVISORY_API, "/querybatch"))),
                     simplifyVector = FALSE)
}

# GET one advisory.  An id is OSV's own, but it reaches a command line, so it
# is held to the characters an id has.
osvGet <- function(id) {
  if (!grepl("^[A-Za-z0-9._:-]+$", id)) stop("not an advisory id: ", id)
  jsonlite::fromJSON(osvCurl(paste0(DEPENDENCY_ADVISORY_API, "/vulns/", id)), simplifyVector = FALSE)
}

# --- asking ------------------------------------------------------------------

# The advisory ids affecting each row of `deps` (a list of character vectors,
# in the rows' order).  A row with no ecosystem is not asked about.
dependencyAdvisoryIds <- function(deps, post = osvPost, batch = DEPENDENCY_ADVISORY_BATCH) {
  ids <- rep(list(character(0)), nrow(deps))
  asked <- which(!is.na(deps$ecosystem))
  if (length(asked) == 0) return(ids)
  for (start in seq(1L, length(asked), by = batch)) {
    rows <- asked[start:min(start + batch - 1L, length(asked))]
    tokens <- rep(NA_character_, length(rows))
    repeat {
      # after the first page, only the queries that said there was more
      ask <- if (all(is.na(tokens))) seq_along(rows) else which(!is.na(tokens))
      queries <- lapply(ask, function(k) {
        i <- rows[k]
        query <- list(package = list(ecosystem = deps$ecosystem[i], name = deps$name[i]),
                      version = deps$version[i])
        if (!is.na(tokens[k])) query$page_token <- tokens[k]
        query
      })
      answer <- post(queries)
      results <- answer[["results"]]
      if (!is.list(results) || length(results) != length(queries))
        stop("OSV answered ", length(results), " results for ", length(queries),
             " queries, so its answers cannot be matched to the packages asked about")
      tokens[] <- NA_character_
      for (k in seq_along(ask)) {
        result <- results[[k]]
        found <- vapply(result[["vulns"]], function(v) {
          id <- v[["id"]]
          if (!is.character(id) || length(id) != 1) stop("OSV returned an advisory without an id")
          id
        }, character(1))
        ids[[rows[ask[k]]]] <- c(ids[[rows[ask[k]]]], found)
        more <- result[["next_page_token"]]
        if (is.character(more) && length(more) == 1 && nzchar(more)) tokens[ask[k]] <- more
      }
      if (all(is.na(tokens))) break
    }
  }
  lapply(ids, unique)
}

# What a report needs of one advisory
dependencyAdvisoryRecord <- function(id, get = osvGet) {
  record <- get(id)
  text <- function(x) if (is.character(x) && length(x) == 1 && !is.na(x)) x else ""
  severity <- text(record[["database_specific"]][["severity"]])
  list(id = id,
       # one line, and no cell separator of the report's table
       summary = trimws(gsub("\\s*[\r\n|]+\\s*", " ", text(record[["summary"]]))),
       aliases = paste(unlist(record[["aliases"]]), collapse = " "),
       severity = severity,
       withdrawn = nzchar(text(record[["withdrawn"]])))
}

# --- the accepted list -------------------------------------------------------

DEPENDENCY_ACCEPTED_COLUMNS <- c("id", "package", "reason", "decided_by", "date")

dependencyAccepted <- function(path) {
  none <- as.data.frame(setNames(rep(list(character(0)), length(DEPENDENCY_ACCEPTED_COLUMNS)),
                                 DEPENDENCY_ACCEPTED_COLUMNS), stringsAsFactors = FALSE)
  if (!file.exists(path)) return(none)
  accepted <- utils::read.csv(path, comment.char = "#", colClasses = "character",
                              stringsAsFactors = FALSE, strip.white = TRUE)
  missing <- setdiff(DEPENDENCY_ACCEPTED_COLUMNS, names(accepted))
  if (length(missing) > 0) stop(path, " lacks the column(s) ", paste(missing, collapse = ", "))
  accepted <- accepted[, DEPENDENCY_ACCEPTED_COLUMNS, drop = FALSE]
  blank <- vapply(seq_len(nrow(accepted)), function(i) any(!nzchar(unlist(accepted[i, ]))), logical(1))
  if (any(blank))
    stop(path, ": every accepted advisory needs an id, a package, a reason, who decided and a date ",
         "(row(s) ", paste(which(blank), collapse = ", "), ")")
  accepted
}

# --- the check ---------------------------------------------------------------

#' Check every pinned dependency against OSV
#'
#' @param root the repository's root
#' @param lockfiles the lockfiles to read, named by kind (`r`, `npm`)
#' @param accepted the accepted list's path, relative to `root`
#' @param post,get the two calls to OSV; tests pass their own
#' @param summary a file to append a Markdown report to (the workflow's
#'   GITHUB_STEP_SUMMARY), or "" for none
#' @returns TRUE when no advisory stands against a pinned dependency, FALSE
#'   when one does; an error when the question could not be asked
checkDependencyAdvisories <- function(root = ".", lockfiles = DEPENDENCY_LOCKFILES,
                                      accepted = DEPENDENCY_ADVISORY_ACCEPTED,
                                      post = osvPost, get = osvGet,
                                      summary = Sys.getenv("GITHUB_STEP_SUMMARY", ""))
{
  deps <- lockedDependencies(root, lockfiles)
  acceptedRows <- dependencyAccepted(file.path(root, accepted))
  ids <- dependencyAdvisoryIds(deps, post = post)

  records <- lapply(setNames(nm = unique(unlist(ids))), dependencyAdvisoryRecord, get = get)
  found <- do.call(rbind, lapply(which(lengths(ids) > 0), function(i) {
    data.frame(deps[rep(i, length(ids[[i]])), DEPENDENCY_ADVISORY_COLUMNS, drop = FALSE],
               id = ids[[i]], stringsAsFactors = FALSE, row.names = NULL)
  }))
  if (is.null(found)) found <- cbind(dependencyNone(), id = character(0))
  found$withdrawn <- vapply(found$id, function(id) records[[id]]$withdrawn, logical(1))
  found <- found[!found$withdrawn, , drop = FALSE]
  # an acceptance names the advisory and the package: by the id or any alias
  isAccepted <- function(id, package) {
    names <- c(id, strsplit(records[[id]]$aliases, " ", fixed = TRUE)[[1]])
    which(acceptedRows$id %in% names & acceptedRows$package == package)
  }
  found$accepted <- vapply(seq_len(nrow(found)),
                           function(i) length(isAccepted(found$id[i], found$name[i])) > 0, logical(1))
  used <- unique(unlist(lapply(seq_len(nrow(found)), function(i) isAccepted(found$id[i], found$name[i]))))
  stale <- acceptedRows[setdiff(seq_len(nrow(acceptedRows)), used), , drop = FALSE]
  unchecked <- deps[is.na(deps$ecosystem), , drop = FALSE]
  open <- found[!found$accepted, , drop = FALSE]

  line <- function(row) {
    record <- records[[row$id]]
    sprintf("| %s | %s | %s | %s | [%s](https://osv.dev/vulnerability/%s) | %s | %s |",
            row$name, row$version, row$ecosystem, row$lockfile, row$id, row$id,
            if (nzchar(record$severity)) record$severity else "-",
            if (nzchar(record$summary)) record$summary else "(no summary)")
  }
  advisoryTable <- function(rows) c(
    "| Package | Version | Ecosystem | Lockfile | Advisory | Severity | Summary |",
    "|---|---|---|---|---|---|---|",
    vapply(seq_len(nrow(rows)), function(i) line(rows[i, ]), character(1)))
  counts <- table(factor(deps$ecosystem, levels = c("CRAN", "Bioconductor", "npm")))
  report <- c(
    "## Dependency advisories",
    "",
    sprintf("Checked %d pinned packages against OSV (%s): %d from CRAN, %d from Bioconductor, %d from npm.",
            sum(counts), format(Sys.Date()), counts[["CRAN"]], counts[["Bioconductor"]], counts[["npm"]]),
    "",
    if (nrow(open) > 0) c(
      sprintf("**%d advisory(ies) stand against a pinned version.**", nrow(open)), "",
      advisoryTable(open), "",
      paste("For each: update the package past the affected versions, or, where the advisory does not",
            "apply to how stanpumpR uses the package, ask Steven L. Shafer whether to record it in",
            paste0("`", accepted, "`.")), "")
    else c("**No advisory stands against a pinned version.**", ""),
    if (any(found$accepted)) c("Accepted, with the reason on record:", "",
                               advisoryTable(found[found$accepted, , drop = FALSE]), ""),
    if (nrow(stale) > 0) c(
      "Accepted rows that match nothing now (the package was updated or removed; the row can go):", "",
      sprintf("- %s for %s", stale$id, stale$package), ""),
    if (nrow(unchecked) > 0) c(
      "Not checked, because OSV has no ecosystem for where they come from:", "",
      sprintf("- %s %s (%s)", unchecked$name, unchecked$version, unchecked$lockfile), ""),
    paste("A clean answer means no PUBLISHED advisory. It does not mean a package is free of malware,",
          "and it says nothing of a JavaScript library bundled inside an R package",
          "(`data-raw/dependencyAdvisories.R`, *What it cannot see*)."))
  cat(report, sep = "\n")
  if (nzchar(summary)) cat(report, "", sep = "\n", file = summary, append = TRUE)
  nrow(open) == 0
}
