# The deployment workflows' security properties (2026-11-02; AGENTS.md,
# Deploy, "Preview security").  .github is not in the built package, so these
# run only from a source checkout (devtools::test()), never under R CMD check.

workflowDir <- function() {
  dir <- testthat::test_path("..", "..", ".github", "workflows")
  if (!dir.exists(dir)) testthat::skip("no .github/workflows (not a source checkout)")
  dir
}

readWorkflow <- function(name) readLines(file.path(workflowDir(), name), warn = FALSE)

# A path bash can read.  On Windows R's own paths carry backslashes, which a
# shell reads as escapes, and a drive letter on PATH is read as the list's own
# separator, so C:/x goes on as /c/x.  Both are the path itself on Linux.
shellPath <- function(p) normalizePath(p, winslash = "/", mustWork = FALSE)
posixPath <- function(p) sub("^([A-Za-z]):/", "/\\1/", shellPath(p))

# The shell preamble a fixture script carries: `dir` first on PATH (so the stub
# `gh` in it wins) and one export per named value.  The variables are exported
# INSIDE the script rather than passed through system2(env=), which on Windows
# sets nothing -- R pastes each name=value onto the command line as a POSIX
# shell would, and with no shell to read them bash takes the first as the name
# of a script to run, so every such case failed there with exit 127.  See the
# longer note in chooseDeploy(), where this was first met.
fixtureEnv <- function(dir, ...) {
  vars <- vapply(list(...), as.character, character(1))
  # An assignment is not field-split, so $PATH needs no quotes of its own.
  c(paste0("PATH=", shQuote(posixPath(dir), type = "sh"), ":$PATH"),
    "export PATH",
    paste0("export ", names(vars), "=", shQuote(unname(vars), type = "sh")))
}

# The indices of one job's lines in a workflow: from its key under jobs: to the
# line before the next job's key.
jobRange <- function(code, name) {
  keys <- grep("^  [A-Za-z0-9_-]+:\\s*$", code)
  keys <- keys[keys > grep("^jobs:", code)[1]]
  start <- grep(paste0("^  ", name, ":\\s*$"), code)
  if (length(start) != 1) return(integer(0))
  end <- c(keys[keys > start], length(code) + 1)[1] - 1
  start:end
}

test_that("every third-party Action is pinned to a full commit SHA", {
  for (f in list.files(workflowDir(), pattern = "\\.ya?ml$")) {
    uses <- grep("^\\s*-?\\s*uses:", readWorkflow(f), value = TRUE)
    refs <- sub(".*uses:\\s*([^ #]+).*", "\\1", uses)
    expect_true(all(grepl("@[0-9a-f]{40}$", refs)),
                info = paste(f, paste(refs[!grepl("@[0-9a-f]{40}$", refs)], collapse = ", ")))
  }
})

test_that("the PR preview holds nothing a PR should not have", {
  deploy <- readWorkflow("shiny-pr-2-deploy.yaml")
  code <- deploy[!grepl("^\\s*#", deploy)]
  # no mail credential reaches the job that runs the PR's code
  expect_false(any(grepl("EMAIL", code)))
  # Never a fork.  Since 2026-12-23 the deploy runs on `workflow_run` of
  # shiny-pr-0-context.yaml, which carries no pull request of its own, so the
  # exclusion is in two halves and both are checked: the `gate` job reads the
  # PR's OWN head repository from the API, and the job that runs the PR's code
  # will not start unless the gate found it in this repository.
  gateJob <- code[jobRange(code, "gate")]
  expect_gt(length(gateJob), 0)
  expect_true(any(grepl('head_repo=$(jq -r \'.head.repo.full_name // ""\' <<<"$pr")',
                        gateJob, fixed = TRUE)))
  expect_true(any(grepl('[ "$head_repo" = "$REPO" ] && internal=true',
                        gateJob, fixed = TRUE)))
  # the gate itself runs none of the PR's code and cannot write
  expect_false(any(grepl("uses:|checkout", gateJob)))
  expect_false(any(grepl("^\\s+[a-z-]+:\\s*write\\s*$", gateJob)))
  # the preview's own shinyapps.io token
  expect_true(any(grepl("name: preview", code, fixed = TRUE)))
  # no manual run (which has no PR to deploy and no fork check)
  expect_false(any(grepl("workflow_dispatch", code, fixed = TRUE)))
  # the job that runs the PR's code cannot write to the repository or the PR
  deployJob <- code[jobRange(code, "deployment-pr")]
  commentJob <- code[jobRange(code, "comment-pr")]
  expect_gt(length(deployJob), 0)
  expect_gt(length(commentJob), 0)
  expect_false(any(grepl("^\\s+[a-z-]+:\\s*write\\s*$", deployJob)))
  expect_true(any(grepl("needs.gate.outputs.internal == 'true'", deployJob, fixed = TRUE)))
  # the address is passed to the script as data, never interpolated into it
  script <- commentJob[seq(grep("script: \\|", commentJob), length(commentJob))]
  expect_false(any(grepl("${{", script, fixed = TRUE)))
})

test_that("the Devin QA notice runs no PR code and alone holds its webhook", {
  deploy <- readWorkflow("shiny-pr-2-deploy.yaml")
  code <- deploy[!grepl("^\\s*#", deploy)]
  at <- jobRange(code, "notify-devin-qa")
  expect_gt(length(at), 0)
  notify <- code[at]
  expect_true(any(grepl("needs: [gate, deployment-pr]", notify, fixed = TRUE)))
  # no checkout and no Action: none of the PR's code, nothing third-party
  expect_false(any(grepl("uses:|checkout", notify)))
  expect_false(any(grepl("^\\s+[a-z-]+:\\s*write\\s*$", notify)))
  # the webhook's secrets are its only ones, and no other job has them
  secrets <- unlist(regmatches(notify, gregexpr("secrets\\.[A-Za-z0-9_]+", notify)))
  expect_setequal(secrets, c("secrets.DEVIN_QA_WEBHOOK_URL", "secrets.DEVIN_QA_WEBHOOK_SECRET"))
  expect_false(any(grepl("DEVIN_QA", code[-at], fixed = TRUE)))
  # everything reaches the script as data, never interpolated into it
  script <- notify[seq(grep("run: \\|", notify), length(notify))]
  expect_false(any(grepl("${{", script, fixed = TRUE)))
  # the address is checked as comment-pr checks it
  expect_true(any(grepl("shinyapps\\.io/[A-Za-z0-9_]+/$", script, fixed = TRUE)))
  # only a 2xx answer is delivery, and a redirect, which would carry the
  # secret header on to wherever it points, is never followed
  expect_true(any(grepl("%{http_code}", script, fixed = TRUE)))
  expect_false(any(grepl("--location|(^|\\s)-L(\\s|$)", script)))
  # a webhook outage never fails the run
  expect_true(any(grepl("continue-on-error: true", notify, fixed = TRUE)))
})

test_that("the preview cleanup uses the preview's token", {
  cleanup <- readWorkflow("shiny-pr-3-cleanup.yaml")
  expect_true(any(grepl("name: preview", cleanup, fixed = TRUE)))
  expect_false(any(grepl("EMAIL", cleanup)))
})

# The carrier (2026-12-23).  GitHub blocks `pull_request_target` on this
# repository, so the privileged half of the preview now runs on `workflow_run`
# of shiny-pr-0-context.yaml, whose file GitHub always takes from the default
# branch.  That makes the carrier the one workflow a FORK pull request can
# make run, so it must hold nothing and run nothing; and it makes the
# `workflow_run` trigger itself a security property, since a privileged
# workflow moved back onto `pull_request` would take its file from the PR.
test_that("the context workflow carries the PR's events and nothing else", {
  ctx <- readWorkflow("shiny-pr-0-context.yaml")
  code <- ctx[!grepl("^\\s*#", ctx)]
  expect_true(any(grepl("^  pull_request:$", code)))
  expect_false(any(grepl("pull_request_target", code, fixed = TRUE)))
  # nothing it could leak, nothing of the PR it could run, no write anywhere
  expect_false(any(grepl("secrets\\.", code)))
  expect_false(any(grepl("uses:|checkout", code)))
  expect_false(any(grepl("^\\s+[a-z-]+:\\s*write\\s*$", code)))
  expect_true(any(grepl("permissions: {}", code, fixed = TRUE)))
  # and the privileged workflows hang off it rather than off the PR
  for (f in c("shiny-pr-2-deploy.yaml", "shiny-pr-3-cleanup.yaml")) {
    w <- readWorkflow(f)
    w <- w[!grepl("^\\s*#", w)]
    expect_true(any(grepl('workflows: ["Shiny PR 0 Context"]', w, fixed = TRUE)), info = f)
    expect_false(any(grepl("pull_request_target", w, fixed = TRUE)), info = f)
  }
  # the triage is the one that may stay on `pull_request`: it acts only on a
  # branch of this repository, which gets the secrets there, and it holds no
  # deploy credential (see its own header)
  triage <- readWorkflow("shiny-pr-1-triage.yaml")
  triage <- triage[!grepl("^\\s*#", triage)]
  expect_false(any(grepl("pull_request_target", triage, fixed = TRUE)))
  expect_true(any(grepl("github.event.pull_request.head.repo.full_name == github.repository",
                        triage, fixed = TRUE)))
  expect_false(any(grepl("SHINY_|EMAIL|DEVIN_QA", triage)))
})

test_that("local environment files are never committed or built", {
  root <- testthat::test_path("..", "..")
  if (!file.exists(file.path(root, ".gitignore"))) testthat::skip("not a source checkout")
  expect_true(".Renviron" %in% trimws(readLines(file.path(root, ".gitignore"), warn = FALSE)))
  expect_true("^\\.Renviron$" %in% readLines(file.path(root, ".Rbuildignore"), warn = FALSE))
})

# Tests that read the source checkout, and the step that runs them
# (2026-12-30).  R CMD check tests the BUILT package from
# <package>.Rcheck/tests/testthat, where two levels up is not the repository:
# a block that reads R/, tools/, .github/, docs/, the README or the root's
# app.R and plumber.R skips there, and runs in CI only if its file is in the
# "Source-checkout tests" step of check-standard.yaml.  That step's comments
# record a file found skipping unseen again and again, the last of them
# failing for a week (test-config-environment.R, 2026-12-30), and a search
# that day found twelve more.  So the list is held to the tests: a test file
# that reaches two levels above tests/testthat is in the step's list, or is
# named below with the reason it need not be.
#
# Reaching two levels up is the signature because it is how every such test
# finds the repository; a test that finds it another way has to be added to
# the pattern.  inst/ is another matter: it is installed, so a test that reads
# it through system.file() runs under the package check.
sourceCheckoutStep <- function() {
  lines <- readWorkflow("check-standard.yaml")
  from <- grep("- name: Source-checkout tests", lines, fixed = TRUE)
  if (length(from) != 1) return(character(0))
  rest <- lines[-seq_len(from)]
  # the step ends where the next step begins, at the step's own indentation
  indent <- sub("-.*$", "", lines[[from]])
  ends <- grep(paste0("^", indent, "- "), rest)
  if (length(ends) > 0) rest <- rest[seq_len(ends[[1]] - 1)]
  rest[!grepl("^\\s*#", rest)]
}

sourceCheckoutListed <- function() {
  unique(unlist(regmatches(sourceCheckoutStep(),
                           gregexpr("test-[A-Za-z0-9_.-]+[.]R", sourceCheckoutStep()))))
}

# Does a file's code reach two levels above its own folder?  The code is
# PARSED, not matched as text (CodeRabbit on PR 1500): a pattern over the
# lines found test_path("..", "..") and "../../R/x.R" and missed the same
# call written with single quotes, or with its two ".." on two lines, so such
# a test would have passed this guard unseen.  Parsed, the quotes and the line
# breaks are gone, and so are the comments, several of which say "../.." only
# to explain why a block skips.
#
# pathUps() counts the ".." components a path-building expression climbs: in
# its string constants, whole or as the segments of a longer path, and in the
# calls nested in its arguments, so file.path(test_path(".."), "..") is two.
# A block joins statements, not path components, so it adds nothing of its
# own and its statements are looked at one by one.  dirname() nested in
# dirname() is the other way up.  An argument left empty, as in x[, 1], is
# never bound to a name here: R reads that as a missing argument and stops.
PATH_BLOCKS <- c("{", "if", "for", "while", "repeat", "function", "switch")

emptyArgument <- function(e, i) identical(e[[i]], quote(expr = ))

pathUps <- function(e) {
  # (NA_character_ is a constant too, and has no components)
  if (is.character(e)) return(sum(unlist(strsplit(e, "[/\\\\]")) == "..", na.rm = TRUE))
  if (!is.call(e)) return(0)
  head <- e[[1]]
  if (is.name(head) && as.character(head) %in% PATH_BLOCKS) return(0)
  ups <- 0
  for (i in seq_along(e)[-1]) if (!emptyArgument(e, i)) ups <- ups + pathUps(e[[i]])
  ups
}

dirnameDepth <- function(e) {
  if (!is.call(e) || length(e) < 2) return(0)
  head <- e[[1]]
  name <- if (is.name(head)) as.character(head)
          else if (is.call(head) && length(head) == 3) as.character(head[[3]])   # base::dirname
          else ""
  if (!identical(name, "dirname")) return(0)
  if (emptyArgument(e, 2)) return(1)
  1 + dirnameDepth(e[[2]])
}

codeReaches <- function(e) {
  if (is.character(e)) return(pathUps(e) >= 2)
  if (is.call(e) && (pathUps(e) >= 2 || dirnameDepth(e) >= 2)) return(TRUE)
  if (is.call(e) || is.pairlist(e) || is.expression(e)) {
    for (i in seq_along(e)) if (!emptyArgument(e, i) && codeReaches(e[[i]])) return(TRUE)
  }
  FALSE
}

reachesCheckout <- function(file) {
  text <- readLines(file, warn = FALSE)
  # cheap first: most files hold neither two dots on their own nor dirname()
  if (!any(grepl("(^|[^.])[.][.]([^.]|$)|dirname", text))) return(FALSE)
  codeReaches(parse(file, keep.source = FALSE, encoding = "UTF-8"))
}

# Test files that reach two levels up and need not be in the step, each with
# its reason.  An entry is a claim about the file, so a file that no longer
# reaches up has to leave this list, and one in the step is not here as well.
SOURCE_CHECKOUT_ELSEWHERE <- c(
  "test-fda-labels.R"      = paste("its block that reads papers/labels is checkFdaLabels()'s check,",
                                   "which .github/workflows/fda-labels.yaml runs from the checkout"),
  "test-help-content.R"    = "the two levels up are a hostile page id it hands the help, not a file it reads",
  "test-coderabbit-858.R"  = "reads inst/validation, which is installed; two levels up is its fallback",
  "test-gas-convergence.R" = "reads inst/validation, which is installed; two levels up is its fallback",
  "test-gas-scenarios.R"   = "reads inst/validation, which is installed; two levels up is its fallback"
)

test_that("a read of the checkout is seen however it is written", {
  reaches <- function(code) codeReaches(parse(text = code, keep.source = FALSE))
  # the forms the tests use
  expect_true(reaches('root <- testthat::test_path("..", "..")'))
  expect_true(reaches('f <- "../../R/app_server.R"'))
  expect_true(reaches('js <- file.path(testthat::test_path(), "..", "..", "tools", "viewer", "src", "units.js")'))
  # the same in single quotes, and with the two components on two lines
  expect_true(reaches("root <- testthat::test_path('..', '..', 'R', 'example.R')"))
  expect_true(reaches('root <- testthat::test_path("..",\n                            "..",\n                            "R")'))
  expect_true(reaches("f <- '../../R/app_server.R'"))
  # built in two steps, on Windows' separator, and by way of dirname()
  expect_true(reaches('f <- file.path(testthat::test_path(".."), "..", "README.md")'))
  expect_true(reaches('f <- "..\\\\..\\\\R\\\\x.R"'))
  expect_true(reaches('root <- dirname(dirname(testthat::test_path()))'))
  expect_true(reaches('root <- base::dirname(dirname(normalizePath(".")))'))
  # inside a test, a function and a default argument
  expect_true(reaches('test_that("x", {\n  f <- file.path(root(), "..", "..")\n  expect_true(TRUE)\n})'))
  expect_true(reaches('root <- function(up = "../..") up'))
  # one level up is the tests folder, not the repository
  expect_false(reaches('f <- testthat::test_path("..", "testthat.R")'))
  expect_false(reaches('d <- dirname(testthat::test_path())'))
  # two statements that each go one level up are not one path
  expect_false(reaches('test_that("x", {\n  a <- test_path("..")\n  b <- file.path(tempdir(), "..")\n})'))
  # a comment does not count, nor the dots of an argument list or an index
  expect_false(reaches('# "../../R/x.R" is not in the built package\nf <- 1'))
  expect_false(reaches('g <- function(...) list(...)\nx <- m[, 1]\ny <- m[1, ]'))
  expect_false(reaches('s <- "a sentence that ends.. and another"'))
})

test_that("a test that reads the source checkout is run from the checkout by CI", {
  dir <- testthat::test_path()
  tests <- list.files(dir, pattern = "^test-.*[.]R$")
  expect_gt(length(tests), 100)   # the folder was read
  reaching <- tests[vapply(file.path(dir, tests), reachesCheckout, logical(1))]
  listed <- sourceCheckoutListed()
  # the step was found and read: these three have been in it since it was written
  expect_true(all(c("test-agent-docs.R", "test-workflow-security.R",
                    "test-carbon-repository-audit.R") %in% listed))
  # the rule: in the step's list, or named above with its reason
  expect_equal(setdiff(reaching, c(listed, names(SOURCE_CHECKOUT_ELSEWHERE))), character(0))
  # the step names files that exist (a renamed test must be renamed there too)
  expect_equal(listed[!file.exists(file.path(dir, listed))], character(0))
  # the exceptions stay true: each still reaches up, none is in the step too,
  # and each says why
  expect_equal(setdiff(names(SOURCE_CHECKOUT_ELSEWHERE), reaching), character(0))
  expect_equal(intersect(names(SOURCE_CHECKOUT_ELSEWHERE), listed), character(0))
  expect_true(all(nzchar(SOURCE_CHECKOUT_ELSEWHERE)))
  expect_false(anyDuplicated(names(SOURCE_CHECKOUT_ELSEWHERE)) > 0)
  # a helper that found the repository for the tests would hide which of them
  # need the checkout, so none does
  helpers <- list.files(dir, pattern = "^(helper|setup).*[.]R$", full.names = TRUE)
  expect_false(any(vapply(helpers, reachesCheckout, logical(1))))
  # and the step still runs each file whole and stops on a failure
  step <- paste(sourceCheckoutStep(), collapse = "\n")
  expect_match(step, "pkgload::load_all", fixed = TRUE)
  expect_match(step, "testthat::test_file", fixed = TRUE)
  expect_match(step, "stop_on_failure = TRUE", fixed = TRUE)
  expect_no_match(step, "desc\\s*=")
})

# The production deploy chooses the newest commit on master whose own check
# has passed (2026-12-09: runs that deployed only a tip whose check had passed
# starved production for hours while pull requests merged faster than the
# check ran).  The step's own script is run here against a fake `gh`.
chooseDeploy <- function(trigger, tip, checks, ahead = TRUE, event = "workflow_run",
                         earlier = list(), manual = character(0),
                         manualSkipped = character(0), fail = "",
                         force = FALSE, expectStatus = 0L) {
  if (!nzchar(Sys.which("bash"))) testthat::skip("no bash")
  # mapfile is Bash 4 (CodeRabbit on PR 1247: macOS's /bin/bash is 3.2)
  if (system2("bash", c("-c", shQuote("type mapfile")), stdout = FALSE, stderr = FALSE) != 0)
    testthat::skip("bash without mapfile")
  doc <- yaml::read_yaml(file.path(workflowDir(), "shiny-deploy-production.yaml"))
  steps <- doc$jobs[["deployment-production"]]$steps
  script <- Filter(function(s) identical(s$name, "Choose the commit to deploy"), steps)[[1]]$run
  dir <- tempfile("deploy"); dir.create(dir)
  # master's commits after the trigger, oldest first; each commit's latest
  # check (one run, attempt 2 where an earlier attempt is given); the
  # commits deployed by hand; `fail`, a request that fails
  shas <- names(checks)
  after <- shas[seq(match(trigger, shas) + 1L, match(tip, shas))]
  # the manual runs: those that deployed, then those that succeeded without
  # deploying, which the chooser must not count (Devin on PR 1259)
  hands <- c(manual, manualSkipped)
  handOk <- c(rep(TRUE, length(manual)), rep(FALSE, length(manualSkipped)))
  handIds <- 900L + seq_along(hands)
  run <- function(s) sprintf("%d %d %s", match(s, shas), if (is.null(earlier[[s]])) 1L else 2L, checks[[s]])
  writeLines(c("#!/usr/bin/env bash",
               "for a in \"$@\"; do case \"$a\" in repos/*) url=$a ;; esac; done",
               "jq=${@: -1}",
               if (nzchar(fail)) sprintf("case \"$url\" in %s) exit 1 ;; esac", fail),
               "case \"$url\" in",
               sprintf("  */commits/master) echo %s ;;", tip),
               "  */compare/*)",
               "    if [ \"$jq\" = .status ]; then",
               sprintf("      echo %s", if (ahead) "ahead" else "diverged"),
               "    else",
               paste0("      printf '%s\\n' ", paste(after, collapse = " ")),
               "    fi ;;",
               paste0("  */shiny-deploy-production.yaml/runs*) printf '%s\\n' ",
                      paste(shQuote(paste(hands, handIds)), collapse = " "), " ;;"),
               vapply(seq_along(hands), function(i)
                 sprintf("  */runs/%d/jobs) printf '%%s\\n' %s ;;", handIds[i],
                         shQuote(paste0("Record the commit being deployed=",
                                        if (handOk[i]) "success" else "skipped"))), ""),
               vapply(shas, function(s)
                 sprintf("  *head_sha=%s\\&*) echo '%s' ;;", s, run(s)), ""),
               vapply(names(earlier), function(s)
                 sprintf("  */runs/%d/attempts/1) echo %s ;;", match(s, shas), earlier[[s]]), ""),
               "esac"),
             file.path(dir, "gh"))
  Sys.chmod(file.path(dir, "gh"), "755")
  out <- file.path(dir, "out"); file.create(out)
  # The variables are exported INSIDE the script, not through system2(env=),
  # which on Windows sets nothing: R pastes each name=value onto the command
  # line as a POSIX shell would, and with no shell to read them bash takes the
  # first as the name of a script to run, so every case of this test failed
  # there with exit 127 ("PATH=...: No such file or directory").  That is also
  # why DEPLOY_STEP, whose value has spaces, had to be quoted into its own
  # name=value string (CI exit 127): one shQuote() per value does it here.
  vars <- c(GITHUB_REPOSITORY = "o/r", GITHUB_EVENT_NAME = event,
            TRIGGER_SHA = trigger, BRANCH = "master", CHECK_WORKFLOW_ID = "1",
            FORCE = tolower(force),
            DEPLOY_STEP = "Record the commit being deployed",
            GITHUB_OUTPUT = shellPath(out),
            GITHUB_ENV = shellPath(file.path(dir, "env")),
            GITHUB_STEP_SUMMARY = shellPath(file.path(dir, "summary")))
  # An assignment is not field-split, so $PATH needs no quotes of its own.
  preamble <- c(paste0("PATH=", shQuote(posixPath(dir), type = "sh"), ":$PATH"),
                "export PATH",
                paste0("export ", names(vars), "=", shQuote(unname(vars), type = "sh")))
  status <- system2("bash", c("-c", shQuote(paste(c(preamble, script), collapse = "\n"))),
                    stdout = FALSE, stderr = FALSE)
  expect_equal(status, expectStatus)
  o <- readLines(out)
  if (!"current=true" %in% o) return(NA_character_)
  sub("^sha=", "", grep("^sha=", o, value = TRUE))
}

test_that("production deploys the newest commit whose own check has passed", {
  skip_if_not_installed("yaml")
  ok <- "completed success"; running <- "in_progress null"; failed <- "completed failure"
  # the tip passed: the tip
  expect_equal(chooseDeploy("a", "c", list(a = ok, b = running, c = ok)), "c")
  # the tip still running, a commit between passed: that one, not the trigger
  expect_equal(chooseDeploy("a", "c", list(a = ok, b = ok, c = running)), "b")
  # nothing after the trigger has passed: the trigger, whose check started the run
  expect_equal(chooseDeploy("a", "c", list(a = ok, b = running, c = running)), "a")
  # a failed commit is never deployed; an older one that passed is
  expect_equal(chooseDeploy("a", "c", list(a = ok, b = ok, c = failed)), "b")
  # the trigger is the tip
  expect_equal(chooseDeploy("c", "c", list(c = ok)), "c")
  # the trigger is no longer on master: nothing
  expect_true(is.na(chooseDeploy("a", "c", list(a = ok, b = ok, c = ok), ahead = FALSE)))
  # never backwards: an older trigger arriving after a newer commit's check
  # passed deploys that newer commit, not itself
  expect_equal(chooseDeploy("a", "d", list(a = ok, b = running, c = ok, d = running)), "c")
  # A manual run deploys the commit it was run on, once that commit's own
  # check has passed (2026-12-10: production is deployed by hand while
  # stanpumpR is tried on Connect Cloud, so an unchecked manual deploy is no
  # longer the rare exception it was).
  expect_equal(chooseDeploy("b", "c", list(a = ok, b = ok, c = ok), event = "workflow_dispatch"), "b")
  # nothing while that check is still running, or if it failed
  expect_true(is.na(chooseDeploy("b", "c", list(a = ok, b = running, c = ok), event = "workflow_dispatch")))
  expect_true(is.na(chooseDeploy("b", "c", list(a = ok, b = failed, c = ok), event = "workflow_dispatch")))
  # unless it is forced, which deploys it unchecked
  expect_equal(chooseDeploy("b", "c", list(a = ok, b = running, c = ok),
                            event = "workflow_dispatch", force = TRUE), "b")
})

# Devin's and CodeRabbit's reviews of PR 1247: a run must never move
# production back past a commit already on it, nor act on a failed request
test_that("production never goes back past a pass being rerun, or a commit deployed by hand", {
  skip_if_not_installed("yaml")
  ok <- "completed success"; running <- "in_progress null"; failed <- "completed failure"
  # b passed and was deployed; its check is being rerun, or the rerun failed
  expect_equal(chooseDeploy("a", "c", list(a = ok, b = running, c = running), earlier = list(b = "success")), "b")
  expect_equal(chooseDeploy("a", "c", list(a = ok, b = failed, c = running), earlier = list(b = "success")), "b")
  # an earlier attempt that failed is no pass
  expect_equal(chooseDeploy("a", "c", list(a = ok, b = running, c = running), earlier = list(b = "failure")), "a")
  # b's check failed and b was deployed by hand: nothing, b stays
  expect_true(is.na(chooseDeploy("a", "c", list(a = ok, b = failed, c = running), manual = "b")))
  # c passed, newer than the hand-deployed b: c
  expect_equal(chooseDeploy("a", "c", list(a = ok, b = failed, c = ok), manual = "b"), "c")
  # Devin on PR 1259: a manual run that succeeded WITHOUT deploying (b's own
  # check had not passed, so it was skipped) is no hand deploy, and must not
  # block an older passing commit from advancing production
  expect_equal(chooseDeploy("a", "c", list(a = ok, b = failed, c = running), manualSkipped = "b"), "a")
  # a SHA with both a skipped run and one that deployed is a hand deploy
  expect_true(is.na(chooseDeploy("a", "c", list(a = ok, b = failed, c = running),
                                 manual = "b", manualSkipped = "b")))
  # a failed request stops the step and deploys nothing
  for (f in c("*/compare/*", "*head_sha=*", "*/shiny-deploy-production.yaml/runs*", "*/attempts/*"))
    expect_true(is.na(chooseDeploy("a", "c", list(a = ok, b = running, c = running),
                                   earlier = list(b = "success"), fail = f, expectStatus = 1L)))
  # including the lookup that confirms a hand deploy
  expect_true(is.na(chooseDeploy("a", "c", list(a = ok, b = failed, c = running),
                                 manual = "b", fail = "*/jobs", expectStatus = 1L)))
})

# The chooser confirms a hand deploy by the name of the step that records one,
# so a rename of that step would silently stop the guard working.
test_that("the chooser's DEPLOY_STEP names the workflow's own deploy step", {
  skip_if_not_installed("yaml")
  doc <- yaml::read_yaml(file.path(workflowDir(), "shiny-deploy-production.yaml"))
  steps <- doc$jobs[["deployment-production"]]$steps
  chooser <- Filter(function(s) identical(s$name, "Choose the commit to deploy"), steps)[[1]]
  name <- chooser$env$DEPLOY_STEP
  expect_true(is.character(name) && length(name) == 1L && nzchar(name))
  expect_true(name %in% vapply(steps, function(s) if (is.null(s$name)) "" else s$name, ""))
  # and that step runs only where the chooser said current=true, which is what
  # makes its conclusion the record of a deploy
  target <- Filter(function(s) identical(s$name, name), steps)[[1]]
  expect_true(grepl("current == 'true'", target[["if"]], fixed = TRUE))
})

# The preview's gate (2026-12-23).  `workflow_run` carries no pull request, so
# the gate job re-reads every fact from the API and everything downstream acts
# on its outputs alone -- including the fork exclusion.  None of that can be
# exercised on GitHub before it is on the default branch, so, as with the
# production deploy's chooser above, the step's own script is run here against
# a fake `gh`.
runGate <- function(workflow = "shiny-pr-2-deploy.yaml", eventPr = "1",
                    headSha = strrep("a", 40), number = 1L, state = "open",
                    headRepo = "StevenLShafer/stanpumpR",
                    labels = c("DEPLOY"), title = "A title",
                    files = c("R/x.R"), filesFail = FALSE, pages = NULL,
                    commits = NULL) {
  if (!nzchar(Sys.which("bash"))) testthat::skip("no bash")
  if (!nzchar(Sys.which("jq"))) testthat::skip("no jq")
  if (!nzchar(Sys.which("openssl"))) testthat::skip("no openssl")
  doc <- yaml::read_yaml(file.path(workflowDir(), workflow))
  steps <- doc$jobs[["gate"]]$steps
  script <- Filter(function(s) identical(s$name, "Resolve the pull request"), steps)[[1]]$run
  dir <- tempfile("gate"); dir.create(dir)
  pr <- list(state = state, title = title,
             head = list(repo = list(full_name = headRepo), sha = headSha),
             labels = lapply(labels, function(l) list(name = l)))
  writeLines(jsonlite::toJSON(pr, auto_unbox = TRUE), file.path(dir, "pr.json"))
  # each page of the PR's files; `pages` overrides `files` to test paging
  # An element of one path is an ordinary change; one of two is a RENAME,
  # c(destination, source), which GitHub returns as a single entry whose
  # `filename` is the destination and `previous_filename` the source.
  entry <- function(f) {
    if (length(f) == 2L) list(filename = f[[1]], previous_filename = f[[2]])
    else list(filename = f[[1]])
  }
  if (is.null(pages)) pages <- list(as.list(files))
  for (i in seq_along(pages)) {
    writeLines(jsonlite::toJSON(lapply(as.list(pages[[i]]), entry), auto_unbox = TRUE),
               file.path(dir, paste0("files", i, ".json")))
  }
  # commits/<sha>/pulls, for the fork path where GitHub populates no PR.
  # `commits` overrides it to put SEVERAL associations on one commit, which is
  # how each gate's preference between them is tested.
  if (is.null(commits)) commits <- list(list(number = number, state = state))
  writeLines(jsonlite::toJSON(commits, auto_unbox = TRUE), file.path(dir, "commits.json"))
  gh <- c("#!/usr/bin/env bash", "set -euo pipefail", "route=\"$2\"", "filter=\"\"",
          "if [ \"${3:-}\" = \"--jq\" ]; then filter=\"$4\"; fi", "body=",
          "case \"$route\" in",
          "  */commits/*/pulls) body=$(cat \"$GATE_DIR/commits.json\") ;;",
          "  */files\\?*page=*) page=\"${route##*page=}\"",
          "     if [ \"${GATE_FILES_FAIL:-}\" = 1 ]; then echo 'not found' >&2; exit 1; fi",
          "     if [ -f \"$GATE_DIR/files$page.json\" ]; then body=$(cat \"$GATE_DIR/files$page.json\"); else body='[]'; fi ;;",
          "  */pulls/*) body=$(cat \"$GATE_DIR/pr.json\") ;;",
          "  *) echo \"unexpected route $route\" >&2; exit 1 ;;",
          "esac",
          "if [ -n \"$filter\" ]; then printf '%s' \"$body\" | jq -r \"$filter\"; else printf '%s' \"$body\"; fi")
  writeLines(gh, file.path(dir, "gh"))
  Sys.chmod(file.path(dir, "gh"), "0755")
  out <- file.path(dir, "out.txt"); file.create(out)
  # Exported INSIDE the script, never through system2(env=), for the reason
  # chooseDeploy() records above: on Windows R pastes each name=value onto the
  # command line, and bash then takes the first as the name of a script to run.
  writeLines(c(fixtureEnv(dir, GATE_DIR = shellPath(dir),
                          GATE_FILES_FAIL = if (filesFail) "1" else "0",
                          GITHUB_OUTPUT = shellPath(out),
                          GH_TOKEN = "x", REPO = "StevenLShafer/stanpumpR",
                          HEAD_SHA = headSha, EVENT_PR = eventPr),
               script),
             file.path(dir, "gate.sh"))
  status <- system2("bash", c(file.path(dir, "gate.sh")),
                    stdout = file.path(dir, "log.txt"), stderr = file.path(dir, "log.txt"))
  lines <- readLines(out, warn = FALSE)
  # plain key=value, plus the title's random-delimiter heredoc
  vals <- list()
  i <- 1L
  while (i <= length(lines)) {
    if (grepl("^[a-z]+<<", lines[i])) {
      key <- sub("<<.*$", "", lines[i]); delim <- sub("^.*<<", "", lines[i])
      j <- which(lines == delim & seq_along(lines) > i)[1]
      vals[[key]] <- paste(lines[seq(i + 1L, j - 1L)], collapse = "\n")
      i <- j + 1L
    } else {
      kv <- sub("=.*$", "", lines[i]); vals[[kv]] <- sub("^[^=]*=", "", lines[i]); i <- i + 1L
    }
  }
  c(vals, list(status = status, log = paste(readLines(file.path(dir, "log.txt"), warn = FALSE),
                                            collapse = "\n")))
}

test_that("the gate admits only an open, labelled, non-fork PR with code in it", {
  ok <- runGate()
  expect_equal(ok$status, 0L)
  expect_equal(ok$number, "1")
  expect_equal(ok$internal, "true")
  expect_equal(ok$state, "open")
  expect_equal(ok$labeled, "true")
  expect_equal(ok$code, "true")

  # a fork is never internal, however it reaches the gate
  fork <- runGate(headRepo = "someone/stanpumpR")
  expect_equal(fork$internal, "false")
  # and a fork's own pull request is still found, GitHub populating none
  forkFound <- runGate(eventPr = "", headRepo = "someone/stanpumpR", number = 7L)
  expect_equal(forkFound$number, "7")
  expect_equal(forkFound$internal, "false")

  # the papers/ rule, which replaced the deploy's paths-ignore
  expect_equal(runGate(files = c("papers/digests/a.md", "papers/b.pdf"))$code, "false")
  expect_equal(runGate(files = c("papers/a.md", "R/x.R"))$code, "true")
  # anything it cannot read in full counts as code, so such a PR deploys
  # rather than being silently skipped
  expect_equal(runGate(filesFail = TRUE)$code, "true")
  expect_equal(runGate(files = character(0))$code, "true")
  expect_equal(runGate(pages = replicate(5, paste0("papers/f", 1:100, ".md"),
                                         simplify = FALSE))$code, "true")
  # a PR whose papers/ files run to exactly one full page is still papers-only
  expect_equal(runGate(pages = list(paste0("papers/f", 1:100, ".md"), "papers/last.md"))$code,
               "false")
  # a rename is one entry, and BOTH of its paths count: moving a package file
  # into papers/ is not a papers-only change (Devin Review on #1384)
  expect_equal(runGate(files = list("papers/note.md",
                                    c("papers/legacy.R", "R/legacy.R")))$code, "true")
  # but a rename WITHIN papers/ still is
  expect_equal(runGate(files = list(c("papers/b.md", "papers/a.md")))$code, "false")
  # and a rename counts as the single entry GitHub paged it as, so a full page
  # of renames inside papers/ does not read as 200 files and truncate
  expect_equal(runGate(pages = list(lapply(1:100, function(i)
                         c(paste0("papers/n", i, ".md"), paste0("papers/o", i, ".md"))),
                       list("papers/last.md")))$code, "false")

  # the other two gates the deploy's `if:` reads
  expect_equal(runGate(state = "closed")$state, "closed")
  expect_equal(runGate(labels = character(0))$labeled, "false")
  expect_equal(runGate(labels = c("other"))$labeled, "false")

  # the PR author's title is carried verbatim, and cannot break the output
  tricky <- 'a "quoted" $PATH `x` title<<EOF'
  expect_equal(runGate(title = tricky)$title, tricky)

  # no pull request for the commit: nothing is deployed and nothing fails
  none <- runGate(eventPr = "", number = NA_integer_)
  expect_equal(none$status, 0L)
  expect_equal(none$number, "")
  expect_equal(none$code, "false")

  # a head SHA that is not a SHA stops the gate
  expect_gt(runGate(headSha = "not-a-sha")$status, 0L)
})

test_that("the cleanup's gate reports a closed, still-labelled PR", {
  closed <- runGate("shiny-pr-3-cleanup.yaml", state = "closed")
  expect_equal(closed$status, 0L)
  expect_equal(closed$number, "1")
  expect_equal(closed$state, "closed")
  expect_equal(closed$labeled, "true")
  # once the label is gone the cleanup cannot run again, so it cannot loop
  expect_equal(runGate("shiny-pr-3-cleanup.yaml", state = "closed",
                       labels = character(0))$labeled, "false")
  # a closed fork PR is still cleaned up: one was deployed before forks
  # stopped being deployed
  expect_equal(runGate("shiny-pr-3-cleanup.yaml", eventPr = "", state = "closed",
                       headRepo = "someone/stanpumpR", number = 9L)$number, "9")

  # One commit on two pull requests: each gate resolves toward the state it
  # acts on, so the cleanup takes the CLOSED one where the deploy takes the
  # open one (CodeRabbit on #1384, which found the cleanup taking .[0] under a
  # comment saying it preferred a closed one).  Listed open-first, so .[0]
  # would answer 4 in both.
  both <- list(list(number = 4L, state = "open"), list(number = 5L, state = "closed"))
  expect_equal(runGate("shiny-pr-3-cleanup.yaml", eventPr = "", state = "closed",
                       commits = both)$number, "5")
  expect_equal(runGate(eventPr = "", commits = both)$number, "4")
})

# The stale-preview guard (Devin Review on #1384).  Under `pull_request_target`
# the deploy runs were created by the push events, so they entered the
# concurrency group in commit order; they are now created when a carrier
# completes, and carriers can finish out of order, so an older commit could
# publish over a newer preview.  The step that stops it is run here too.
runHeadCheck <- function(live, headSha = strrep("a", 40), fails = FALSE) {
  if (!nzchar(Sys.which("bash"))) testthat::skip("no bash")
  doc <- yaml::read_yaml(file.path(workflowDir(), "shiny-pr-2-deploy.yaml"))
  steps <- doc$jobs[["deployment-pr"]]$steps
  step <- Filter(function(s) identical(s$name, "Is this still the pull request's head?"), steps)
  testthat::expect_length(step, 1L)
  dir <- tempfile("head"); dir.create(dir)
  gh <- c("#!/usr/bin/env bash",
          "if [ \"${GH_FAILS:-}\" = 1 ]; then echo 'gh: not found' >&2; exit 1; fi",
          "printf '%s\\n' \"$GH_LIVE\"")
  writeLines(gh, file.path(dir, "gh")); Sys.chmod(file.path(dir, "gh"), "0755")
  out <- file.path(dir, "out.txt"); file.create(out)
  writeLines(c(fixtureEnv(dir, GITHUB_OUTPUT = shellPath(out),
                          GH_LIVE = live, GH_FAILS = if (fails) "1" else "0",
                          HEAD_SHA = headSha, GH_TOKEN = "x",
                          REPO = "StevenLShafer/stanpumpR", PR_NUMBER = "1"),
               step[[1]]$run),
             file.path(dir, "s.sh"))
  status <- system2("bash", c(file.path(dir, "s.sh")),
                    stdout = file.path(dir, "log.txt"), stderr = file.path(dir, "log.txt"))
  lines <- readLines(out, warn = FALSE)
  list(status = status,
       superseded = sub("^superseded=", "", grep("^superseded=", lines, value = TRUE)[1]),
       log = paste(readLines(file.path(dir, "log.txt"), warn = FALSE), collapse = "\n"))
}

test_that("a superseded run does not publish over a newer preview", {
  same <- runHeadCheck(live = strrep("a", 40))
  expect_equal(same$status, 0L)
  expect_equal(same$superseded, "false")

  moved <- runHeadCheck(live = strrep("b", 40))
  expect_equal(moved$status, 0L)
  expect_equal(moved$superseded, "true")

  # fails OPEN, as the Devin QA notice does: a preview lost to a transient API
  # error is the worse of the two, and the race needs two pushes AND an
  # unreadable API
  broken <- runHeadCheck(live = "", fails = TRUE)
  expect_equal(broken$status, 0L)
  expect_equal(broken$superseded, "false")
  expect_true(grepl("Could not read", broken$log))
  # an answer that is not a SHA is not read as a head that moved on.  (The
  # value carries no space: system2(env =) splits one into further arguments,
  # which is this harness's limit, not the step's -- the step tests the whole
  # string against the SHA pattern, so any non-SHA takes the same branch.)
  expect_equal(runHeadCheck(live = "not-a-sha")$superseded, "false")
  expect_equal(runHeadCheck(live = strrep("z", 40))$superseded, "false")

  # and the guard is actually wired to the publish and to what announces it
  deploy <- readWorkflow("shiny-pr-2-deploy.yaml")
  code <- deploy[!grepl("^\\s*#", deploy)]
  doc <- yaml::read_yaml(file.path(workflowDir(), "shiny-pr-2-deploy.yaml"))
  steps <- doc$jobs[["deployment-pr"]]$steps
  guarded <- function(name) {
    s <- Filter(function(x) identical(x$name, name), steps)[[1]]
    identical(s[["if"]], "steps.current.outputs.superseded != 'true'")
  }
  expect_true(guarded("Authorize and deploy app"))
  expect_true(guarded("Preview address"))
  # nothing is announced for a preview that was not published
  for (j in c("comment-pr", "notify-devin-qa")) {
    expect_equal(doc$jobs[[j]][["if"]], "needs.deployment-pr.outputs.url != ''", info = j)
  }
})

# `queue: max`, applied 2026-12-23 once the `workflow_run` move was seen
# working.  The default group holds ONE pending run, so an older commit's
# deploy admitted last CANCELS the newer commit's pending one and is then
# refused by the head check above, leaving the preview a commit behind;
# nothing inside a job can un-cancel a sibling cancelled at queue admission.
# Documented for github.com in github/docs,
# data/reusables/actions/actions-group-concurrency.md, gated on actions-nga
# (data/features/actions-nga.yml: `fpt: '*'`).  NOTE: actionlint 1.7.7 rejects
# `queue` exactly as it rejects an invented key -- a stale schema, not
# evidence.
test_that("the deploy queues pending runs and the cleanup still replaces them", {
  deployDoc <- yaml::read_yaml(file.path(workflowDir(), "shiny-pr-2-deploy.yaml"))
  cleanupDoc <- yaml::read_yaml(file.path(workflowDir(), "shiny-pr-3-cleanup.yaml"))
  deployCc <- deployDoc$jobs[["deployment-pr"]]$concurrency
  cleanupCc <- cleanupDoc$jobs[["cleanup-pr"]]$concurrency

  # one group per PR, shared, so the cleanup always runs after the last deploy
  expect_equal(deployCc$group, cleanupCc$group)
  expect_true(grepl("needs.gate.outputs.number", deployCc$group, fixed = TRUE))

  # the deploy queues instead of replacing
  expect_equal(deployCc$queue, "max")
  # `queue: max` with `cancel-in-progress: true` is a workflow validation
  # error, which would be another silent startup_failure
  expect_false(isTRUE(deployCc[["cancel-in-progress"]]))

  # the cleanup deliberately sets NO queue: the default is what makes it
  # REPLACE a deploy still pending once the PR is closed, which is the reason
  # it shares the group at all.  Leaving the key off also means a `queue`
  # refused as invalid would take the preview and not the removal with it.
  expect_null(cleanupCc$queue)
  expect_false(isTRUE(cleanupCc[["cancel-in-progress"]]))
})

# One comment per PR, updated in place (2026-12-23).  Every push posted another
# "Preview Deployment" comment, so #1386 ended with two identical ones; this is
# older than the `workflow_run` move and is answered as comment-fork answers it.
test_that("the preview comment is updated, not posted again", {
  doc <- yaml::read_yaml(file.path(workflowDir(), "shiny-pr-2-deploy.yaml"))
  steps <- doc$jobs[["comment-pr"]]$steps
  expect_length(steps, 1L)
  script <- steps[[1]]$with$script
  expect_true(nzchar(script))
  # it looks for its own earlier comment and edits that one
  expect_true(grepl("listComments", script, fixed = TRUE))
  expect_true(grepl("updateComment", script, fixed = TRUE))
  # the marker is the body's first line, which only this job writes
  expect_true(grepl("Preview Deployment", script, fixed = TRUE))
  expect_true(grepl("startsWith(marker)", script, fixed = TRUE))
  # and only its OWN comment: a person's that happens to start with the marker
  # is not this job's to edit
  expect_true(grepl("type === 'Bot'", script, fixed = TRUE))
  # every page of them, so an old comment far up a long PR is still found
  expect_true(grepl("github.paginate", script, fixed = TRUE))
  # still passed as data, never interpolated into the script
  expect_false(grepl("${{", script, fixed = TRUE))
  # and it may write to the PR without running any of its code
  job <- doc$jobs[["comment-pr"]]
  expect_equal(job$permissions[["pull-requests"]], "write")
  expect_null(steps[[1]]$run)
})
