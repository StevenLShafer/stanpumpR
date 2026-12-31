# The link an email carries.
#
# The Export panel's email ends with a link that reopens the case.  Until
# 2026-12-30 that link was the session's bookmark as Shiny wrote it (url() in
# app_server()), and a bookmark is made of two things the SENDER'S BROWSER
# supplies:
#
#   - its ADDRESS.  Shiny builds a bookmark's address from what the browser
#     reports of its own location (session$clientData's url_protocol,
#     url_hostname, url_port and url_pathname), and those arrive as ordinary
#     messages from the page, which a page can send with any content.
#     Reproduced in a browser that day: after two such messages the session's
#     link read "http://elsewhere.example:7411/Jane Roe MRN 4471/?...".  In
#     an email that is a link, under the word "stanpumpR" and over the
#     author's name, to a site of the sender's choosing.
#   - its INPUTS.  A bookmark carries every input the browser sent, whether
#     or not the page has a control of that name and whatever the value: a
#     name the page never had, a sentence where a number goes, and the one
#     box on the page that takes typed text all travelled in it.
#
# What a bookmark holds besides (its `_values_`) is written by the server
# from its own state (onBookmark() in app_server()), and one of those was
# not checked either: a measured level's drug is a cell of a grid, and a
# grid's cell is whatever the page sent.
#
# An email is the one place where stanpumpR itself sends something to a
# third party, from its own account and over its author's name, so what it
# carries has to be what the SERVER can vouch for (Steven L. Shafer,
# 2026-12-30, of the comment box: "It's not worth this risk"; then "Yes to
# the follow-up").  emailLink() builds the email's link from two things only:
#
#   - the address this deployment is configured to be reached at
#     (`public_url`, emailLinkBase()), never the browser's report of it;
#   - the parts of the session's bookmark the server has checked: an input
#     only where the page has a control of that name and the value is one
#     that control can hold (a number, a tick, one of its own choices, a
#     time of day in the Procedure start), and a saved value only where the
#     reader that reopens a link accepts it whole (restoredDoseTable() and
#     its kin, which treat a link as untrusted input).
#
# A part is KEPT AS IT WAS WRITTEN or left out; nothing is rewritten, so the
# link is the bookmark's own text less what could not be vouched for, and
# what is left reopens exactly as the same part of the address-bar link
# does.  The address bar, the kept case and "Reload this case" are not
# touched: those are the sender's own browser showing the sender's own
# session.
#
# What this does not close, and cannot: a number.  A dose, a time and a
# covariate are numbers the sender chose, within each field's limits.

# The controls the page is built with, and what each can hold: number inputs
# and sliders (a number), checkboxes (a tick), radio groups and selects (one
# of their own values) and checkbox groups (some of their own values).  Read
# off the page itself, so a control added to the page joins by itself and a
# list kept by hand cannot drift from it.  Text boxes are deliberately not
# among them: the one a link restores, the Procedure start, is read as a
# time of day (emailLinkInputKept()).
#
# Read off the page AS WRITTEN, the HTML a browser is sent, and not off the
# tags it is built from: a select's options are one string inside its tag,
# and a button group's radio inputs (sex, the line types) are written by a
# function that runs only when the page is rendered, so a walk over the tags
# found neither.  htmltools writes "<", ">", "&" and the quotes inside an
# attribute as entities, so an attribute's value ends at its quote and a tag
# at its ">".
pageControlsOf <- function(ui)
{
  html <- paste(as.character(htmltools::renderTags(ui)$html), collapse = "\n")
  entities <- c("&lt;" = "<", "&gt;" = ">", "&quot;" = "\"", "&#39;" = "'", "&amp;" = "&")
  plain <- function(x) {
    for (entity in names(entities)) x <- gsub(entity, entities[[entity]], x, fixed = TRUE)
    x
  }
  found <- function(pattern, x) regmatches(x, gregexpr(pattern, x, perl = TRUE))[[1]]
  # one attribute of a tag as written, or NA
  attribute <- function(tag, name) {
    hit <- regmatches(tag, regexec(paste0("[[:space:]]", name, "=\"([^\"]*)\""), tag))[[1]]
    if (length(hit) < 2) NA_character_ else plain(hit[[2]])
  }
  number <- slider <- checkbox <- character(0)
  choice <- multiple <- list()
  for (tag in found("<input\\b[^>]*>", html)) {
    id <- attribute(tag, "id")
    name <- attribute(tag, "name")
    type <- attribute(tag, "type")
    value <- attribute(tag, "value")
    class <- attribute(tag, "class")
    if (is.na(type)) {
      # sliderInput() writes no type
      if (!is.na(id) && !is.na(class) && grepl("js-range-slider", class, fixed = TRUE))
        slider <- c(slider, id)
    } else if (type == "number") {
      if (!is.na(id)) number <- c(number, id)
    } else if (type == "checkbox") {
      if (!is.na(id)) checkbox <- c(checkbox, id)
      else if (!is.na(name) && !is.na(value)) multiple[[name]] <- c(multiple[[name]], value)
    } else if (type == "radio") {
      if (!is.na(name) && !is.na(value)) choice[[name]] <- c(choice[[name]], value)
    }
  }
  for (select in found("(?s)<select\\b[^>]*>.*?</select>", html)) {
    id <- attribute(sub("(?s)>.*$", ">", select, perl = TRUE), "id")
    if (is.na(id)) next
    values <- vapply(found("<option\\b[^>]*>", select), attribute, "", name = "value",
                     USE.NAMES = FALSE)
    choice[[id]] <- union(choice[[id]], values[!is.na(values)])
  }
  list(number = unique(number), slider = unique(slider), checkbox = unique(checkbox),
       choice = choice, multiple = multiple)
}

# The page's own controls, read once per process (the page takes about two
# seconds to build, and its controls do not change while the process runs).
# Built outside any session, so that no control takes a link's value in
# place of its own, and with the settings a session already has.
pageControlsBuild <- function()
{
  if (is.null(.sprglobals$config)) {
    .sprglobals$config <- DEFAULT_CONFIG
    on.exit(.sprglobals$config <- NULL, add = TRUE)
  }
  pageControlsOf(shiny::withReactiveDomain(NULL, app_ui()(list())))
}
pageControls <- memoise::memoise(function() pageControlsBuild())

# The address the email's link opens: the `public_url` setting, held to the
# shape of a plain web address (a setting read from a host's environment is
# worth holding to what it is for, as deployNoticeUrl() does), or "" for no
# link at all.  Never the address the browser reports (the header).
#
# https, because the case travels in the link: the patient's covariates and
# the doses would cross the network in the clear at the moment the recipient
# opened an http link.  Plain http is taken only for this machine itself
# (localhost, 127.0.0.1), which is a copy somebody runs on their own computer
# (Devin's review of PR 1496).
#
# NO LINK is any value that is not such an address, and the word for it is
# EMAIL_LINK_NONE ("none").  Not the empty string alone: an environment
# variable set to "" reads as unset (configEnvValue()), so on a host with no
# config.yml an empty STANPUMPR_PUBLIC_URL fell through to the default and
# the link was sent all the same (the same review).  "" in config.yml, which
# is kept as written, still means no link.
emailLinkBase <- function(config = .sprglobals$config)
{
  url <- asScalarString(config$public_url)
  if (!nzchar(url) || nchar(url) > EMAIL_LINK_BASE_MAX) return("")
  if (identical(tolower(url), EMAIL_LINK_NONE)) return("")
  if (!grepl("^https?://[A-Za-z0-9.-]+(:[0-9]{1,5})?(/[A-Za-z0-9._~/-]*)?$", url)) return("")
  if (!grepl("^https://", url) &&
      !grepl("^http://(localhost|127[.]0[.]0[.]1)(:[0-9]{1,5})?(/|$)", url)) return("")
  url
}

# One part of a bookmark's query ("name=value", both percent-encoded, the
# value JSON), as the reader of a link reads it: list(name, value), or NULL
# for a part that is not one name and one readable value.
emailLinkPart <- function(part)
{
  parsed <- tryCatch(shiny::parseQueryString(part), error = function(e) NULL)
  if (!is.list(parsed) || length(parsed) != 1L) return(NULL)
  name <- names(parsed)
  json <- parsed[[1]]
  if (!is.character(name) || length(name) != 1L || is.na(name) || !nzchar(name)) return(NULL)
  if (!is.character(json) || length(json) != 1L || is.na(json)) return(NULL)
  # parse_json() reads a string and nothing else (fromJSON() would fetch an
  # address), and only what validate() calls JSON, as Shiny's own reader
  if (!isTRUE(tryCatch(as.logical(jsonlite::validate(json)), error = function(e) FALSE))) return(NULL)
  value <- tryCatch(list(jsonlite::parse_json(json, simplifyVector = TRUE)),
                    error = function(e) NULL)
  if (is.null(value)) return(NULL)
  list(name = name, value = value[[1]])
}

# Is this input one the page has, holding a value its control can hold?
emailLinkInputKept <- function(name, value, controls)
{
  plain <- function(x) is.atomic(x) && !is.factor(x) && !is.null(x)
  if (name %in% controls$number) {
    # an emptied number box is null
    return(is.null(value) || (is.numeric(value) && length(value) == 1L && is.finite(value)))
  }
  if (name %in% controls$slider) {
    return(is.numeric(value) && length(value) %in% 1:2 && all(is.finite(value)))
  }
  if (name %in% controls$checkbox) {
    return(is.logical(value) && length(value) == 1L && !is.na(value))
  }
  if (name %in% names(controls$choice)) {
    return(plain(value) && length(value) == 1L && !is.na(value) &&
             as.character(value) %in% controls$choice[[name]])
  }
  if (name %in% names(controls$multiple)) {
    # nothing ticked is null or an empty list
    if (length(value) == 0) return(TRUE)
    return(is.character(value) && !anyNA(value) && all(value %in% controls$multiple[[name]]))
  }
  # The Procedure start, the one text box a link restores: a time of day
  # (hourMinute()), or it is left out
  if (identical(name, "referenceTime")) {
    return(is.character(value) && length(value) == 1L && isValidReferenceTime(value))
  }
  FALSE
}

# Is this saved value one the server writes (onBookmark() in app_server()),
# and does the reader that reopens a link accept it whole?  Each is asked of
# that reader itself, so the email carries what a link's reader would have
# kept and nothing it would have blanked, dropped or refused.
emailLinkValueKept <- function(name, value, drugDefaults, eventDefaults)
{
  oneNumber <- function(x) is.null(x) || (is.numeric(x) && length(x) == 1L && is.finite(x))
  table <- function(x) is.list(x) && !is.null(names(x))
  switch(
    name,
    DT = table(value) && {
      read <- restoredDoseTable(value, drugDefaults)
      !isTRUE(read$changed) && length(read$notes) == 0
    },
    doseTableFormat = !is.null(parseTimeFormat(value)),
    ET = table(value) && !isTRUE(restoredEventTable(value, eventDefaults, eventTableInit)$changed),
    macThreshold = oneNumber(value),
    ieRatio = oneNumber(value),
    shuntRule = identical(value, SHUNT_BOOKMARK_RULE),
    endCe = is.null(value) || (table(value) && all(names(value) %in% drugDefaults$Drug) &&
                                 all(is.finite(linkNumbers(value)))),
    drugLibrary = is.null(value) || (table(value) && {
      # restoredDrugLibrary() passes over a drug it does not know and a
      # column it does not read; the server writes neither
      drug <- value[["Drug", exact = TRUE]]
      all(names(value) %in% c("Drug", DRUG_LIBRARY_BOOKMARK_COLUMNS)) &&
        is.character(drug) && !anyNA(drug) && all(drug %in% getDrugDefaultsGlobal()$Drug) &&
        length(restoredDrugLibrary(value)$problems) == 0
    }),
    # A measured level's drug is a grid's cell, which is whatever the page
    # sent: here it has to be a drug of the library (the header)
    bayes = table(value) &&
      !isTRUE(restoredBayesObservations(value, drugDefaults$Drug, drugDefaults)$changed),
    FALSE
  )
}

#' The parts of a bookmark's query that an email may carry
#'
#' @param url the session's bookmark, as Shiny wrote it (address and query)
#' @param controls the page's controls (pageControls())
#' @param drugDefaults the session's drug table
#' @param eventDefaults the event table
#' @returns the query to put after "?": the bookmark's own parts, each kept
#'   as written or left out, or "" where the dose table is not among them (a
#'   link without one reopens no case)
#' @noRd
emailLinkQuery <- function(url, controls, drugDefaults, eventDefaults)
{
  url <- asScalarString(url)
  if (!grepl("?", url, fixed = TRUE)) return("")
  parts <- strsplit(sub("^[^?]*[?]", "", url), "&", fixed = TRUE)[[1]]
  section <- ""
  inputs <- values <- character(0)
  hasDoses <- FALSE
  for (part in parts) {
    if (part %in% c("_inputs_", "_inputs_=")) { section <- "inputs"; next }
    if (part %in% c("_values_", "_values_=")) { section <- "values"; next }
    if (!nzchar(section)) next
    read <- emailLinkPart(part)
    if (is.null(read)) next
    kept <- tryCatch(
      if (section == "inputs") emailLinkInputKept(read$name, read$value, controls)
      else emailLinkValueKept(read$name, read$value, drugDefaults, eventDefaults),
      error = function(e) FALSE)
    if (!isTRUE(kept)) next
    if (section == "inputs") {
      inputs <- c(inputs, part)
    } else {
      values <- c(values, part)
      if (identical(read$name, "DT")) hasDoses <- TRUE
    }
  }
  if (!hasDoses) return("")
  paste(c(if (length(inputs) > 0) c("_inputs_", inputs), "_values_", values), collapse = "&")
}

#' The link an email carries
#'
#' @param url the session's bookmark (url() in app_server())
#' @param base the address this deployment is reached at (emailLinkBase())
#' @param controls,drugDefaults,eventDefaults as emailLinkQuery()
#' @returns the link, the plain address where the bookmark has no case the
#'   server can vouch for or the link would be longer than the server opens,
#'   or "" where no address is configured, which the email then says nothing
#'   of (generateBodyText())
#' @noRd
emailLink <- function(url, base = emailLinkBase(), controls = pageControls(),
                      drugDefaults = getDrugDefaultsGlobal(),
                      eventDefaults = getEventDefaults())
{
  if (!nzchar(asScalarString(base))) return("")
  # Whatever goes wrong, the answer is less of a link, never the bookmark
  query <- tryCatch(emailLinkQuery(url, controls, drugDefaults, eventDefaults),
                    error = function(e) "")
  if (!nzchar(query)) return(base)
  link <- paste0(base, "?", query)
  # A link longer than the server opens is answered 414 and reopens nothing
  # (MAX_BOOKMARK_URL_CHARS), so it is not sent: the session's own bookmark is
  # held to that length at its own address (bookmarkForAddressBar()), and this
  # deployment's may be the longer of the two, by up to EMAIL_LINK_BASE_MAX.
  # A case 7,872 characters long at the session's address was 8,031 at a
  # configured one of 181 (CodeRabbit on PR 1496, reproduced first).  Counted
  # in bytes, which is what a request line is measured in and which never
  # fails on text that is not valid in the session's encoding.
  if (nchar(link, type = "bytes") > MAX_BOOKMARK_URL_CHARS) return(base)
  link
}

#' Does an email's link reopen the case?
#'
#' emailLink() answers the configured address alone where it cannot send the
#' case, and that address, which emailLinkBase() holds to one with no query,
#' opens the program with nothing in it.  The email says which it has
#' (generateBodyText()): "you should be able to reload the file" beside a link
#' that reopens nothing is a false statement over the author's name.
#'
#' @param link emailLink()'s answer
#' @returns TRUE where the link carries a case
#' @noRd
emailLinkHasCase <- function(link)
{
  grepl("?", asScalarString(link), fixed = TRUE)
}
