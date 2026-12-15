# mailcheck: what is actually stopping the mail on this host
#
# A deployment of stanpumpR on Posit Connect Cloud could not count the
# month's Single Paper Review usage, and the inference drawn from that -- the
# mail ports are blocked -- reached Posit Support as a request to open 587.
# Autumn Infandino replied that 587 was never closed: Connect Cloud blocks
# only outbound 25.  So the cause is somewhere else, and nobody has seen the
# error, because stanpumpR reports "This month's reviews could not be counted
# just now" and swallows what curl said.
#
# This app exists to see it.  It carries none of stanpumpR: it is one file,
# base R plus shiny and curl, and it deploys in seconds rather than
# installing a package of several hundred drug models to test two sockets.
#
# IT CLIMBS A LADDER, AND THE RUNG THAT FAILS IS THE ANSWER:
#
#   DNS      the name resolves at all
#   TCP      a socket opens to the port
#   TLS      the handshake completes
#   AUTH     the credentials are accepted
#
# A timeout, a refusal, a certificate error and a login error each point
# somewhere different, which is exactly what Posit asked us to distinguish.
#
# AND IT CARRIES ITS OWN CONTROLS, so that a result can be trusted:
#
#   port 25    Posit says this one IS blocked.  If it is reported open, the
#              harness is lying and nothing else here means anything.
#   HTTPS      known to work on Connect Cloud (the app downloads web fonts).
#              If it fails, the problem is egress in general, not mail.
#
# Without the controls a row of failures could mean a blocked port, a
# sandbox with no outbound sockets at all, or a bug in this file.  With
# them, the shape of the result identifies which.
#
# Credentials come from the content environment, as they do on Connect Cloud
# where there is no config.yml: MAILCHECK_USERNAME and MAILCHECK_PASSWORD,
# falling back to STANPUMPR_EMAIL_USERNAME and STANPUMPR_EMAIL_PASSWORD so
# the soak's own values can be used unchanged.  The password is never shown,
# never logged, and never leaves the R process; only its length and whether
# it contains a space are reported, a Gmail app password being displayed in
# four groups of four and often pasted with the spaces left in.

library(shiny)

MAILCHECK_TIMEOUT <- 15

# --- the rungs ---------------------------------------------------------

# A socket to host:port, or the error as it came.  base::socketConnection is
# used rather than curl so that a bare TCP failure cannot be confused with a
# protocol one: this proves only whether the port answers.
# `greet` only for a port that speaks plaintext first (25 and 587 do).  993
# is implicit TLS and says nothing until the handshake, so reading a line
# there blocks until the socket times out: run here first, it reported
# "connected, no greeting" after 10.15 s, which on a host under suspicion
# would read exactly like a port being swallowed.  A probe whose slowest
# answer is its success is no use for telling a block from a delay.
tcpProbe <- function(host, port, timeout = MAILCHECK_TIMEOUT, greet = TRUE) {
  started <- Sys.time()
  out <- tryCatch({
    con <- socketConnection(host = host, port = port, open = "r+",
                            blocking = TRUE, timeout = timeout)
    on.exit(try(close(con), silent = TRUE), add = TRUE)
    # A greeting proves a real server rather than something that merely
    # accepted the connection; where there is none to wait for, the open
    # socket is the whole of the answer.
    greeting <- if (greet) {
      tryCatch(readLines(con, n = 1, warn = FALSE), error = function(e) character(0))
    } else character(0)
    list(ok = TRUE, detail = if (length(greeting)) greeting[[1]]
                             else if (greet) "(connected, no greeting)"
                             else "(connected; implicit TLS, no plaintext greeting expected)")
  }, error = function(e) list(ok = FALSE, detail = conditionMessage(e)),
     warning = function(w) list(ok = FALSE, detail = conditionMessage(w)))
  out$seconds <- round(as.numeric(difftime(Sys.time(), started, units = "secs")), 2)
  out
}

# The IMAP count stanpumpR makes, with nothing caught: the same URL, the
# same use_ssl, the same SEARCH.  What this returns IS the error Posit asked
# for.
imapProbe <- function(username, password, timeout = MAILCHECK_TIMEOUT) {
  if (!nzchar(username) || !nzchar(password)) {
    return(list(ok = FALSE, detail = "no credentials in the environment"))
  }
  started <- Sys.time()
  out <- tryCatch({
    h <- curl::new_handle()
    curl::handle_setopt(h, username = username, password = password, use_ssl = 3L,
                        customrequest = "SEARCH ALL",
                        connecttimeout = timeout, timeout = timeout)
    res <- curl::curl_fetch_memory("imaps://imap.gmail.com:993/INBOX", handle = h)
    text <- rawToChar(res$content)
    list(ok = TRUE, detail = paste0("status ", res$status_code, "; ",
                                    substr(gsub("[\r\n]+", " ", text), 1, 200)))
  }, error = function(e) list(ok = FALSE, detail = conditionMessage(e)))
  out$seconds <- round(as.numeric(difftime(Sys.time(), started, units = "secs")), 2)
  out
}

# SMTP as far as the login, without sending anything.  curl speaks SMTP, so
# a handle with no recipient authenticates and stops, which separates "587
# refuses us" from "the message could not be built".
smtpProbe <- function(username, password, timeout = MAILCHECK_TIMEOUT) {
  if (!nzchar(username) || !nzchar(password)) {
    return(list(ok = FALSE, detail = "no credentials in the environment"))
  }
  started <- Sys.time()
  out <- tryCatch({
    h <- curl::new_handle()
    curl::handle_setopt(h, username = username, password = password, use_ssl = 3L,
                        connecttimeout = timeout, timeout = timeout)
    res <- curl::curl_fetch_memory("smtp://smtp.gmail.com:587", handle = h)
    list(ok = TRUE, detail = paste0("status ", res$status_code, "; authenticated"))
  }, error = function(e) list(ok = FALSE, detail = conditionMessage(e)))
  out$seconds <- round(as.numeric(difftime(Sys.time(), started, units = "secs")), 2)
  out
}

# The control that must SUCCEED: ordinary outbound HTTPS.
httpsProbe <- function(timeout = MAILCHECK_TIMEOUT) {
  started <- Sys.time()
  out <- tryCatch({
    h <- curl::new_handle()
    curl::handle_setopt(h, connecttimeout = timeout, timeout = timeout, nobody = TRUE)
    res <- curl::curl_fetch_memory("https://www.google.com/generate_204", handle = h)
    list(ok = TRUE, detail = paste("status", res$status_code))
  }, error = function(e) list(ok = FALSE, detail = conditionMessage(e)))
  out$seconds <- round(as.numeric(difftime(Sys.time(), started, units = "secs")), 2)
  out
}

credentials <- function() {
  pick <- function(...) {
    for (name in c(...)) {
      value <- Sys.getenv(name, unset = "")
      if (nzchar(value)) return(list(value = value, from = name))
    }
    list(value = "", from = NA_character_)
  }
  list(username = pick("MAILCHECK_USERNAME", "STANPUMPR_EMAIL_USERNAME"),
       password = pick("MAILCHECK_PASSWORD", "STANPUMPR_EMAIL_PASSWORD"))
}

# What can be said about a password without saying any of it.  A Gmail app
# password is shown as four groups of four and is often pasted with the
# spaces left in, which is a difference between a value typed into a content
# environment by hand and one written from a secret.
passwordShape <- function(password) {
  if (!nzchar(password)) return("absent")
  paste0(nchar(password), " characters",
         if (grepl("[[:space:]]", password)) ", CONTAINS WHITESPACE" else ", no whitespace",
         if (grepl("^<", password)) ", looks like a placeholder" else "")
}

runAll <- function() {
  cred <- credentials()
  user <- cred$username$value
  pass <- cred$password$value
  list(
    env = list(
      username = if (nzchar(user)) user else "(absent)",
      usernameFrom = cred$username$from,
      passwordFrom = cred$password$from,
      password = passwordShape(pass),
      r = R.version.string,
      curl = as.character(utils::packageVersion("curl")),
      libcurl = curl::curl_version()$version,
      ssl = curl::curl_version()$ssl_version,
      host = Sys.info()[["nodename"]]
    ),
    rungs = list(
      "HTTPS (control: must succeed)"      = httpsProbe(),
      "TCP smtp.gmail.com:587"             = tcpProbe("smtp.gmail.com", 587),
      "TCP imap.gmail.com:993"             = tcpProbe("imap.gmail.com", 993, greet = FALSE),
      "TCP smtp.gmail.com:25 (control: Posit blocks this)" = tcpProbe("smtp.gmail.com", 25),
      "SMTP login on 587"                  = smtpProbe(user, pass),
      "IMAP SEARCH on 993"                 = imapProbe(user, pass)
    )
  )
}

report <- function(result) {
  lines <- c("=== environment ===")
  for (name in names(result$env)) {
    lines <- c(lines, sprintf("%-14s %s", name, result$env[[name]]))
  }
  lines <- c(lines, "", "=== the ladder ===")
  for (name in names(result$rungs)) {
    r <- result$rungs[[name]]
    lines <- c(lines, sprintf("%-52s %-5s %5.2fs  %s", name,
                              if (isTRUE(r$ok)) "OK" else "FAIL",
                              if (is.null(r$seconds)) NA_real_ else r$seconds,
                              r$detail))
  }
  lines <- c(lines, "", "=== how to read it ===",
    "The control rows decide whether anything else here can be trusted.",
    "HTTPS must succeed and port 25 must fail; Posit blocks 25 and nothing else.",
    "",
    "If 587 and 993 open but SMTP and IMAP fail, the ports are fine and the",
    "refusal is the mail provider's: an app password rejected from a new",
    "address, or a value that did not survive being typed into the content",
    "environment (see the password line above).",
    "",
    "If 587 and 993 do NOT open while HTTPS does, that is a blocked port and",
    "the detail column is what Posit Support asked for verbatim.")
  paste(lines, collapse = "\n")
}

ui <- fluidPage(
  titlePanel("mailcheck"),
  p("What is actually stopping the mail on this host. Nothing is sent; the",
    "SMTP rung stops at the login. The password is never shown."),
  actionButton("run", "Run the ladder", class = "btn-primary"),
  tags$pre(style = "white-space: pre-wrap; font-size: 12px; margin-top: 1em;",
           textOutput("out", container = tags$code))
)

server <- function(input, output, session) {
  result <- eventReactive(input$run, report(runAll()), ignoreNULL = TRUE)
  output$out <- renderText({
    if (input$run == 0) "Press the button." else result()
  })
}

shinyApp(ui, server)
