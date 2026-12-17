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
  # never a fork
  expect_true(any(grepl("github.event.pull_request.head.repo.full_name == github.repository",
                        code, fixed = TRUE)))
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
  expect_true(any(grepl("needs: deployment-pr", notify, fixed = TRUE)))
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

test_that("local environment files are never committed or built", {
  root <- testthat::test_path("..", "..")
  if (!file.exists(file.path(root, ".gitignore"))) testthat::skip("not a source checkout")
  expect_true(".Renviron" %in% trimws(readLines(file.path(root, ".gitignore"), warn = FALSE)))
  expect_true("^\\.Renviron$" %in% readLines(file.path(root, ".Rbuildignore"), warn = FALSE))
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
