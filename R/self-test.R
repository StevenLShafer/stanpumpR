# A button that ends the session on purpose
#
# Steven L. Shafer, 2026-12-10, for the black-box UI audit
# (docs/audits/ui-black-box-audit-prompt.md): "Can we add a button that
# literally fails? Maybe a divide by 0.  Tell the auditor to enter end each
# scenario with the disconnect button and see if it restores properly".
#
# What the button does, and the two things it is NOT.
#
# It is not a division by zero: in R `1/0` is `Inf` and `1L %/% 0L` is `NA`,
# so neither raises a condition and neither ends anything.
#
# It is not an uncaught error in an observer either, although that was the
# first thing tried, because AGENTS.md records it as ending the session.
# MEASURED, with the Shiny this package pins: `stop()` inside an
# observeEvent() handler is logged as "Warning: Error in :" with a traceback
# and the session CARRIES ON -- the page stayed up, the plot stayed drawn,
# and no card appeared.  Whatever was true when that line was written, an
# observer error is not a way to disconnect anybody today.  (The defensive
# code written around that belief is still right; it is the hazard that is
# milder than recorded.)
#
# So the button closes the session, which is what the host itself does when
# it hangs up and what a redeploy does to every session at once.  The
# websocket closes, the page takes its ordinary `shiny:disconnected` path,
# and so shows the same card (caseDisconnectedShow() in inst/www/app.js) and
# makes the same offer of the case back.  That makes this a REAL
# disconnection by the real mechanism rather than a simulation of one, which
# is the whole point: a simulated card would prove nothing about whether a
# case survives a lost connection.  The reason is written to the server's log
# first, so that a deployment with this on leaves a record of why a session
# ended, as a genuine failure would.
#
# Why it exists.  The case kept in the browser (R/session-restore.R) answers
# Thomas Henthorn's report that a session "gets cut off from the server
# (happens quite frequently)" and comes back only about half the time.  Until
# now the only way to see that path was to wait for a real disconnection or
# to redeploy the app, which closes EVERY session at once and so can be done
# only once in an audit.  A button lets an auditor end a case and ask for it
# back as often as it likes -- once per teaching scenario, which is what the
# audit now asks for.
#
# It is off unless a deployment turns it on (`self_test`, FALSE in
# DEFAULT_CONFIG), so it is absent from production and from every local run
# that does not ask for it: a clinician can neither see it nor reach it.  The
# observer is REGISTERED only where the flag is on, so a forged
# `input$selfTestFail` from a browser -- every input being untrusted -- does
# nothing at all anywhere else.

# Whether this deployment offers the button.  Read through isTRUE(), so the
# only thing that turns it on is a genuine TRUE: configWithEnvironment()
# leaves a value it cannot read as its setting's type out altogether, and
# anything else here (NULL, NA, "yes", 1) is off.
selfTestEnabled <- function(config = NULL) isTRUE(config$self_test)

# The failure itself, kept apart from the observer so that a test can drive
# it with a session of its own.  Returns invisibly whether it closed one.
selfTestFailure <- function(session = NULL) {
  message(SELF_TEST_MESSAGE)
  if (is.null(session) || !is.function(session$close)) return(invisible(FALSE))
  session$close()
  invisible(TRUE)
}

# The button, beside the Source link, or NULL where the flag is off --
# page_navbar() leaves a NULL item out, as it does the GasEngineR link.
selfTestNavItem <- function(config = NULL) {
  if (!selfTestEnabled(config)) return(NULL)
  bslib::nav_item(
    actionLink(
      "selfTestFail",
      SELF_TEST_LABEL,
      icon = icon("fas fa-triangle-exclamation"),
      class = "self-test-fail",
      title = SELF_TEST_TOOLTIP
    )
  )
}

# The observer, registered only where the flag is on.
selfTestServer <- function(input, config = NULL, session = NULL) {
  if (!selfTestEnabled(config)) return(invisible(FALSE))
  # ignoreInit, because an actionLink starts at 0 and the observer would
  # otherwise fire as the page opened, ending every session on a self-test
  # deployment at the moment it was loaded.
  shiny::observeEvent(input$selfTestFail, selfTestFailure(session), ignoreInit = TRUE)
  invisible(TRUE)
}
