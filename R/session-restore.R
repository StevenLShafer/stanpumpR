####################################################
# stanpumpR                                        #
# Copyright 2019-2026 Steven L. Shafer, MD,        #
# and contributors. MIT License: see LICENSE.md.   #
####################################################

# THE CASE KEPT IN THE BROWSER, AND THE WARNING BEFORE THE SERVER HANGS UP
#
# Steven L. Shafer, 2026-12-08, after Thomas Henthorn reported that a session
# used for teaching in an operating room "gets cut off from the server (happens
# quite frequently)" and that a reload brings it back "only about half the
# time".
#
# Why half the time.  stanpumpR writes the whole case into its own address on
# every change (app_server()'s doBookmark observer, onBookmarked()), so a
# reload of THAT address restores everything.  But stanpumpR.io is not the
# program: it is a page that shows the program in a frame served from
# shinyapps.io, and shinyapps.io's frame script syncs no URL, so the case is
# written into the frame's address while the user's address bar stays at
# stanpumpr.io, empty.  The "Reload" link inside the grey disconnect box
# reloads the frame, at the frame's own address, and the case returns; the
# browser's own reload button, F5, Back, or a tablet discarding and restoring
# the tab reload stanpumpr.io, which carries nothing.  Which of the two the
# user reaches for decides whether the case survives.  (Posit's own
# documentation of the shinyapps.io custom domain says it plainly: "The
# address bar still shows your shinyapps.io domain.")
#
# So the case is kept in the browser's storage as well as in the address, and
# a session that opens cold with a recent case in storage offers to restore
# it.  Storage belongs to the frame, survives a reload of either page, a
# discarded tab, a locked screen and a closed browser, and is not held to
# MAX_BOOKMARK_URL_CHARS.  The restore itself is a navigation to the saved
# bookmark, so it runs the same hardened path a link does
# (restoredDoseTable() and the rest of onRestored(), every value untrusted);
# there is deliberately no second way to load a case.
#
# Why it is not kept on the server: nothing of a session is (the Single Paper
# Review privacy rule, docs/paper-review-privacy.md, and the bookmark design).
# The browser's storage is the user's own machine, holds exactly what the
# address bar and the browser's history already hold, and is cleared by
# clearing site data.
#
# A case too long for the address (MAX_BOOKMARK_URL_CHARS) is NOT saved, and
# the entry kept for this browser is replaced by a tombstone that says so:
# offering a stale copy of a case as though it were current would quietly lose
# every dose added since, which is worse than offering nothing.  An empty dose
# table does not overwrite the entry either, because a session cut off and
# reloaded starts empty, and clearing then would destroy the case the user is
# about to be offered.
#
# THE WARNING.  shinyapps.io closes a browser connection after
# SESSION_IDLE_SECONDS_DEFAULT without traffic from the browser (Posit's
# documented default, 15 minutes); the limit protects worker slots, which are
# shared.  The page therefore counts the time since it last sent anything and,
# SESSION_WARN_SECONDS before the limit, offers "Keep this case open", which
# sends a value and so restarts the server's clock (app.js).  Nothing is sent
# unasked: an unattended session still closes and frees its slot, which is the
# point, and with the restore above it costs the user nothing.  The limit is
# the host's, so config.yml carries it (session_idle_seconds): on Posit
# Connect, whose connection and read timeouts default to an hour and can be
# set to never, it would be raised or turned off (0).

# What the browser is asked to keep of this case: the bookmark to restore it
# by, a label to offer it by, and the number of drugs.  `url` NULL leaves the
# entry alone (nothing worth keeping yet); `tooLong` replaces it with a
# tombstone.
#
# @param url the bookmark onBookmarked() made, without ?debug=
# @param problem bookmarkForAddressBar()'s problem, or NULL
# @param DT the committed dose table
# @returns a list for sendCustomMessage("stanpumpR-save-case", .)
savedCase <- function(url, problem, DT)
{
  if (!is.null(problem)) return(list(url = NULL, tooLong = TRUE))
  drugs <- tableDrugs(DT)
  if (length(drugs) == 0) return(list(url = NULL, tooLong = FALSE))
  list(
    url = as.character(url)[1],
    tooLong = FALSE,
    drugs = length(drugs),
    label = savedCaseLabel(drugs)
  )
}

# How a kept case names itself in the offer: the first SAVED_CASE_LABEL_DRUGS
# drugs, then how many more.
# Did the link this session was restored from carry a case?
#
# The page holds its offer of a kept case until it hears this.  It cannot tell
# from the address: stanpumpR writes its own bookmark there as the session
# starts, and an empty dose table's bookmark still carries a DT of blank rows;
# and the bookmark observer reports that blank table BEFORE onRestored() loads
# the link's doses, so the first save-case message says "empty" even for a
# link that is restoring a case (Devin's review of PR 1252).
#
# Anything may arrive here, a link being untrusted: a DT that is not a list, a
# Drug column that is not text, no DT at all.  None of those is a case.
restoredCase <- function(values)
{
  isTRUE(tryCatch(
    isBookmarkRestore(values) && any(nzchar(as.character(values$DT$Drug))),
    error = function(e) FALSE,
    warning = function(w) FALSE
  ))
}

savedCaseLabel <- function(drugs)
{
  if (length(drugs) == 0) return("")
  shown <- utils::head(drugs, SAVED_CASE_LABEL_DRUGS)
  more <- length(drugs) - length(shown)
  label <- paste(shown, collapse = ", ")
  if (more > 0) label <- paste0(label, " and ", more, " more")
  label
}

# The idle limit this host enforces and how long before it the page warns, in
# seconds, from config.yml.  An idle limit of 0, or one that cannot be read,
# turns the warning off: the page is told nothing and puts up no band, which
# is the right failure for a host whose timeout we do not know (Posit Connect
# with its connection timeout set to never).
keepAliveSettings <- function(config = NULL)
{
  idle <- asScalarNumeric(config$session_idle_seconds)
  if (length(idle) != 1 || !is.finite(idle)) idle <- SESSION_IDLE_SECONDS_DEFAULT
  warn <- asScalarNumeric(config$session_warn_seconds)
  if (length(warn) != 1 || !is.finite(warn)) warn <- SESSION_WARN_SECONDS
  idle <- max(round(idle), 0)
  # The warning is held to half the idle limit, so that it stays a warning at
  # the end of a quiet stretch rather than a band that is up for most of it:
  # the time to answer is then never longer than the quiet stretch before it
  # (at 900 s and 120 s the band appears after 780 s and leaves 120 s to
  # answer).  CodeRabbit on PR 1234 corrected this the other way round.
  warn <- min(max(round(warn), SESSION_WARN_SECONDS_MIN), floor(idle / 2))
  if (idle < SESSION_IDLE_SECONDS_MIN) return(list(idle = 0, warn = 0))
  list(idle = idle, warn = warn)
}

# THE NOTICE BEFORE A DEPLOYMENT
#
# Steven L. Shafer, 2026-12-11, as part of the Posit Connect Cloud soak:
# "work through a mechanism on Posit Connect Cloud for letting users know that
# a new deployment is coming.  Perhaps stanpumpR could check a file on GitHub.
# If the file is present, the message could appear in the UI."
#
# Deploying destroys every live session, on shinyapps.io and on Connect Cloud
# alike (measured on both, 2026-12-10), so a user teaching a case is cut off
# with no warning.  The case itself is safe -- it is kept in the browser, and
# the card that follows offers it back -- but being cut off mid-sentence in an
# operating room is what Thomas Henthorn reported, and a minute's warning
# turns it from a fault into a pause.
#
# The notice is read BY THE BROWSER, from the copy of inst/extdata/deploy.json
# that GitHub serves at raw.githubusercontent.com, and not from the copy
# installed beside the running program.  That is the whole point: a commit to
# master changes what every live session says within one poll, while the
# program itself is untouched.  Reading the installed copy would need a
# deployment to announce a deployment.
#
# It is off unless config.yml (or STANPUMPR_DEPLOY_NOTICE_URL) names the
# address, as gas_engine_url is, so a local run, a test and a PR preview make
# no outbound request at all.  The browser sends no credentials and no
# referrer with it, so nothing of the user or their case reaches GitHub; the
# request says only that somebody, somewhere, is running stanpumpR.
#
# What comes back is untrusted, like every other value from the network: the
# page validates its shape, holds its text to a length and writes it as text
# and never as markup (inst/www/app.js).  A notice left in the file by mistake
# stops warning DEPLOY_NOTICE_TAIL_MS after its time, so a forgotten entry
# cannot nag for ever.

# The address the page polls for a coming deployment, or NULL for none.
#
# Only an https address is allowed, and only one of ordinary length: the
# setting is the operator's, but a setting read from the environment on a host
# we do not control is still worth holding to what it is for, and a page given
# "javascript:..." to fetch would be a hole opened by a typo.
# The origin to allow in the page's connect-src, or NULL where no notice is
# polled.  The page's Content-Security-Policy is `connect-src 'self'`
# (R/app_ui.R, from the external audit of 2026-11-02), which the browser
# enforces BEFORE it looks at the response's CORS headers, so a fetch of
# another origin never leaves the page at all and the band never appeared
# (Devin's review of PR 1268; the CORS end was checked and this end was not).
#
# Only the origin, and only the one the setting itself names, so the policy
# says exactly what is reached and a fork or another host needs no change
# here.  The widening is small and bounded: the host it names serves static
# files over GET and has nothing that accepts or stores what a page sends it,
# and with no setting the policy is unchanged.
deployNoticeOrigin <- function(config = .sprglobals$config)
{
  url <- deployNoticeUrl(config)
  if (is.null(url)) return(NULL)
  # Already held to ^https://[unreserved and sub-delims]+$ by deployNoticeUrl,
  # so the authority is what stands before the first "/", "?" or "#".
  rest <- sub("^https://", "", url)
  authority <- sub("[/?#].*$", "", rest)
  if (!nzchar(authority) || !grepl("^[A-Za-z0-9.-]+(:[0-9]+)?$", authority)) return(NULL)
  paste0("https://", authority)
}

deployNoticeUrl <- function(config = .sprglobals$config)
{
  url <- asScalarString(config$deploy_notice_url)
  if (!nzchar(url) || nchar(url) > DEPLOY_NOTICE_URL_MAX) return(NULL)
  if (!grepl("^https://[A-Za-z0-9._~:/?#@!$&'()*+,;=%-]+$", url)) return(NULL)
  url
}
