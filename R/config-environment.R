# config.yml from the environment
#
# config.yml holds the mail password and the operator's Anthropic key, so it
# is not in the repository (.gitignore) and the deploy workflows write it at
# publish time from secrets.  Posit Connect Cloud publishes from git instead:
# it installs the dependencies renv.lock names and runs app.R from the
# checkout, where there is no config.yml and no step that could write one
# (2026-12-10, the first publish there).  Each setting may therefore be given
# as a content environment variable instead, CONFIG_ENV_PREFIX and the
# setting's own name in capitals: STANPUMPR_EMAIL_USERNAME for email_username.
#
# config.yml wins where it names a setting, so a host that has one behaves
# exactly as it did; the environment fills what config.yml does not name, and
# DEFAULT_CONFIG what neither does.
#
# The operator's Anthropic key is deliberately NOT a setting here:
# paperReviewApiKey() has read PAPER_REVIEW_KEY_ENV from the environment since
# the tab was built, ahead of config.yml rather than behind it, and a second
# path to one setting would disagree with the first.

CONFIG_ENV_PREFIX <- "STANPUMPR_"

# Each setting that may come from the environment, and how its text is read.
CONFIG_ENV_SETTINGS <- list(
  title                         = "character",
  long_title                    = "logical",
  source_link                   = "character",
  debug                         = "numeric",
  commit                        = "character",
  email_username                = "character",
  email_password                = "character",
  email_enabled                 = "logical",
  gas_engine_url                = "character",
  deploy_notice_url             = "character",
  public_url                    = "character",
  paper_review_shared_key       = "logical",
  paper_review_shared_key_limit = "numeric",
  paper_review_usage_email      = "character",
  paper_review_usage_mailbox    = "character",
  paper_review_inference_geo    = "character",
  paper_review_download         = "logical",
  session_idle_seconds          = "numeric",
  session_warn_seconds          = "numeric",
  self_test                     = "logical"
)

# Settings the code reads that deliberately do NOT come from here, so that a
# test can tell a deliberate omission from an oversight (Devin on PR 1261
# found two settings missing because they are read through
# paperReviewConfig("<name>") and config.yml.sample does not list them).
#
#   anthropic_api_key  has its own path from the environment (the header).
#   deployed           when the running copy was deployed (deployedAt(),
#                      R/app_globals.R, which says why at length): a deploy
#                      workflow writes it into config.yml at publish time.  A
#                      host with no config.yml has no step that could write a
#                      variable either, so a person would type it, nothing
#                      would rewrite it at the next publish, and it outranks
#                      the checkout's own date: it would freeze at what was
#                      typed and then state a deployment time that is false,
#                      on every figure the program exports.
#
# deployed was read from the day deployedAt() was written (2026-12-23) and was
# not listed here, so the test that holds this list to the code failed from
# then on, unseen: it reads R/, so it skips under R CMD check, and it was not
# among the tests CI runs from the checkout.  It is now
# (.github/workflows/check-standard.yaml).  A setting the code reads belongs
# in CONFIG_ENV_SETTINGS or here, with its reason.
CONFIG_ENV_ELSEWHERE <- c("anthropic_api_key", "deployed")

CONFIG_ENV_TRUE  <- c("true", "t", "yes", "y", "1")
CONFIG_ENV_FALSE <- c("false", "f", "no", "n", "0")

# The variable one setting is read from.  chartr, not toupper(): in a Turkish
# locale toupper("i") is the dotted capital, so toupper("email_username") would
# look for a variable nobody set (Devin on PR 1261; not reproducible on
# Windows, where tr-TR still gives EMAIL_USERNAME, but glibc's tr_TR.UTF-8 does
# it).  These names are ASCII by construction, so an ASCII map is exact.
configEnvName <- function(setting, prefix = CONFIG_ENV_PREFIX)
  paste0(prefix, chartr("abcdefghijklmnopqrstuvwxyz",
                        "ABCDEFGHIJKLMNOPQRSTUVWXYZ", setting))

# One setting's value, or NULL where its variable is unset, empty, or holds
# something that cannot be read as the type the setting takes.  A value that
# cannot be read is said on the log and left out, so the setting falls through
# to config.yml's or the package's rather than reaching the app as NA.
configEnvValue <- function(setting, type, prefix = CONFIG_ENV_PREFIX)
{
  # Trimmed: a secret pasted with a trailing line break or space reaches the
  # variable with it, as it reaches config.yml (paperReviewApiKey()).
  raw <- trimws(Sys.getenv(configEnvName(setting, prefix), ""))
  if (!nzchar(raw)) return(NULL)
  value <- switch(type,
                  character = raw,
                  numeric   = suppressWarnings(as.numeric(raw)),
                  logical   = if (tolower(raw) %in% CONFIG_ENV_TRUE) TRUE
                              else if (tolower(raw) %in% CONFIG_ENV_FALSE) FALSE
                              else NA,
                  stop("Unknown configuration type: ", type))
  if (length(value) != 1 || is.na(value)) {
    message("Configuration: ", configEnvName(setting, prefix),
            " does not read as ", type, " and was left out.")
    return(NULL)
  }
  value
}

# Every setting the environment names, as a config list
configFromEnvironment <- function(settings = CONFIG_ENV_SETTINGS,
                                  prefix = CONFIG_ENV_PREFIX)
{
  out <- list()
  for (setting in names(settings)) {
    value <- configEnvValue(setting, settings[[setting]], prefix)
    if (!is.null(value)) out[[setting]] <- value
  }
  out
}

# config.yml as read, then the environment, then the package's own defaults
configWithEnvironment <- function(config, settings = CONFIG_ENV_SETTINGS,
                                  prefix = CONFIG_ENV_PREFIX)
{
  if (!is.list(config)) config <- list()
  env <- configFromEnvironment(settings, prefix)
  config <- c(config, env[!names(env) %in% names(config)])
  c(config, DEFAULT_CONFIG[!names(DEFAULT_CONFIG) %in% names(config)])
}

# Whether this deployment can send mail: a usable username and password, and
# email_enabled not switched off.  One predicate for both features that need
# the mail account -- Export's email (R/sendSlide.R) and Single Paper Review's
# count of the month's reviews, which reads the Sent folder over IMAP
# (paperReviewMailConfigured()) -- so that one setting withdraws both rather
# than leaving one of them reaching for a port that is not there.
#
# A placeholder counts as missing: config.yml.sample ships
# "<gmail username>", and a deployment that copied it unchanged used to draw
# the whole email form and fail at the send.
emailAvailable <- function(config = .sprglobals$config)
{
  if (!is.list(config)) return(FALSE)
  if (identical(config$email_enabled, FALSE)) return(FALSE)
  ok <- function(x) is.character(x) && length(x) == 1 && !is.na(x) &&
    nzchar(x) && !grepl("^<", x)
  ok(config$email_username) && ok(config$email_password)
}

# Why mail is unavailable, for the server's log at startup: the operator can
# act on this, and the user cannot (EMAIL_UNAVAILABLE_MESSAGE).  NULL where it
# is available.
emailUnavailableReason <- function(config = .sprglobals$config)
{
  if (emailAvailable(config)) return(NULL)
  if (is.list(config) && identical(config$email_enabled, FALSE)) {
    return("Email: withdrawn by email_enabled (Export's email and the shared review count are off).")
  }
  paste("Email: no usable email_username and email_password, so Export's email",
        "and the shared review count are off.  Set them, or set email_enabled",
        "to false to say so deliberately.")
}
