# One switch for the two features that need the mail account: Export's email
# and Single Paper Review's count of the month's reviews (emailAvailable(),
# R/config-environment.R).  Steven L. Shafer, 2026-12-14, after the soak found
# that a deployment there could not count the month's reviews (the cause is
# NOT blocked ports: Posit Support, 2026-12-14, blocks only outbound 25, and
# docs/audits/ui-soak/README.md carries the correction).  A deployment that cannot
# send mail should say so, rather than tell a clinician to ask an
# administrator who could do nothing about it.

# modifyList, not c(): c() appends a second element of the same name and
# $ returns the first, so an override would be silently ignored
working <- function(...) {
  modifyList(list(email_username = "user@example.com", email_password = "secret"), list(...))
}

# Every variable the settings could read is cleared, those given are set, and
# the environment is put back afterwards (as test-config-environment.R does;
# a top-level helper is not shared between test files)
withMailEnv <- function(vars, code) {
  all <- vapply(names(CONFIG_ENV_SETTINGS), configEnvName, "", USE.NAMES = FALSE)
  old <- Sys.getenv(all, unset = NA, names = TRUE)
  on.exit({
    Sys.unsetenv(all)
    kept <- old[!is.na(old)]
    if (length(kept)) do.call(Sys.setenv, as.list(kept))
  }, add = TRUE)
  Sys.unsetenv(all)
  if (length(vars)) do.call(Sys.setenv, as.list(vars))
  force(code)
}

test_that("credentials alone make mail available, as they always did", {
  expect_true(emailAvailable(working()))
  expect_null(emailUnavailableReason(working()))
  # and the setting absent is the same as the setting on: a deployment made
  # before email_enabled existed behaves exactly as it did
  expect_true(emailAvailable(working(email_enabled = TRUE)))
  expect_identical(DEFAULT_CONFIG$email_enabled, TRUE)
})

test_that("email_enabled FALSE withdraws mail without touching the credentials", {
  config <- working(email_enabled = FALSE)
  expect_false(emailAvailable(config))
  # the credentials are untouched: this is a switch, not a deletion, which is
  # what a host that blocks the ports needs
  expect_identical(config$email_username, "user@example.com")
  expect_match(emailUnavailableReason(config), "email_enabled")
})

test_that("a placeholder or a missing credential is not available", {
  # config.yml.sample ships these; a deployment that copied it unchanged used
  # to draw the whole email form and fail at the send
  expect_false(emailAvailable(working(email_username = "<gmail username>")))
  expect_false(emailAvailable(working(email_password = "<gmail app password>")))
  expect_false(emailAvailable(list(email_username = "user@example.com")))
  expect_false(emailAvailable(list(email_username = "user@example.com", email_password = "")))
  expect_false(emailAvailable(list(email_username = NA_character_, email_password = "s")))
  expect_false(emailAvailable(NULL))
  expect_false(emailAvailable("not a list"))
  expect_match(emailUnavailableReason(list()), "email_username")
})

test_that("the shared review count is withdrawn by the same switch", {
  # it reads the Sent folder over IMAP (993), a different port from sending
  # (587), so a deployment that withdraws mail must withdraw the counting too
  # rather than leave it reaching for a port that is not there
  expect_true(paperReviewMailConfigured(working()))
  expect_false(paperReviewMailConfigured(working(email_enabled = FALSE)))
  expect_false(paperReviewMailConfigured(list()))
})

test_that("the setting can come from the content environment", {
  # the point of it: Posit Connect Cloud publishes from git and has no
  # config.yml to write it into
  expect_true("email_enabled" %in% names(CONFIG_ENV_SETTINGS))
  expect_identical(CONFIG_ENV_SETTINGS[["email_enabled"]], "logical")
  withMailEnv(c(STANPUMPR_EMAIL_ENABLED = "false"), {
    config <- configWithEnvironment(list(email_username = "u@e.com", email_password = "s"))
    expect_false(config$email_enabled)
    expect_false(emailAvailable(config))
  })
  # and config.yml still wins where it names it
  withMailEnv(c(STANPUMPR_EMAIL_ENABLED = "false"), {
    config <- configWithEnvironment(working(email_enabled = TRUE))
    expect_true(emailAvailable(config))
  })
})

test_that("the user is told about the deployment, not about an administrator", {
  expect_match(EMAIL_UNAVAILABLE_MESSAGE, "not available on this deployment")
  # the three downloads are unaffected, and the message says so
  expect_match(EMAIL_UNAVAILABLE_MESSAGE, "downloaded")
  expect_false(grepl("admin", EMAIL_UNAVAILABLE_MESSAGE, ignore.case = TRUE))
})
