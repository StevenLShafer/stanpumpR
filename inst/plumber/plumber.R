# The stanpumpR simulation API as an HTTP service.  Start it with
# stanpumpR::run_api(); the request and the result are specified in
# inst/apidocs/api.md (served at / here and at https://stanpumpr.io/api), and
# the work is done by apiSimulate() and apiFormatResult() in R/api.R, so this
# file only maps HTTP onto them.

#* @apiTitle stanpumpR simulation API
#* @apiDescription Pharmacokinetic simulation: POST a dose table, the patient's covariates and the length of the simulation to /simulate, and get back the predicted plasma and effect-site concentrations as JSON, CSV, Excel or XML. The full documentation is at https://stanpumpr.io/api and at / on this server.
#* @apiVersion 1

# The body limit is set here, where plumber::pr() reads this file, so that a
# service hosted directly (Posit Connect, Docker) has it as run_api() does.
# A request is a dose table of at most MAX_DOSE_ROWS rows: 1 MB is ample.
plumber::options_plumber(maxRequestSize = 1e6)

# Errors in the request are 400 (or the status apiError() gave), with the
# message as JSON; anything else is a 500 that does not leak internals.
apiFail <- function(res, e) {
  e <- stanpumpR:::apiTimeLimitError(e)
  res$status <- if (inherits(e, "stanpumpr_api_error")) e$status else 500L
  res$setHeader("Content-Type", "application/json")
  message <- if (inherits(e, "stanpumpr_api_error")) {
    conditionMessage(e)
  } else {
    # The detail goes to the server's log, not to the client.
    base::message("stanpumpR API error: ", conditionMessage(e))
    "Internal error while simulating; please report the request that caused it."
  }
  res$body <- as.character(jsonlite::toJSON(list(error = message), auto_unbox = TRUE))
  res
}

# A body sent as application/json is parsed by plumber before /simulate runs,
# so a malformed one fails there and would reach the client as plumber's bare
# 500.  The router's error handler parses it again with apiParseRequest(),
# whose 400 says what is wrong.  (`@parser none` would avoid the first parse,
# but plumber registers that parser with the regex "*", which is not a valid
# pattern, and then fails on every request with a content type.)
#
# The interactive (Swagger) page at /__docs__/ is generated from this file's
# annotations, which cannot describe /simulate's JSON body: on its own it
# shows the endpoint with no request body and only a 200 and a 500, which
# misleads more than it helps.  So it is off unless asked for (run_api(docs =
# TRUE), or plumber::pr_set_docs() by whoever hosts this file), and when it is
# on, /simulate says that its body is a JSON object, lists the statuses it
# returns, and points to the guide served at / (inst/apidocs/api.md), the
# contract.  A full OpenAPI schema will not be written until stanpumpR is
# hosted on a platform that can serve an API, such as Posit Connect: today's
# host, shinyapps.io, serves only the Shiny app, so there is no API service
# for a schema to describe (Steven L. Shafer, 2026-11-02).
#* @plumber
function(pr) {
  pr <- plumber::pr_set_error(pr, function(req, res, err) {
    if (identical(req$PATH_INFO, "/simulate")) {
      parsed <- tryCatch(stanpumpR::apiParseRequest(req$postBody), error = function(e) e)
      if (inherits(parsed, "stanpumpr_api_error")) err <- parsed
    }
    apiFail(res, err)
  })
  # a wrong method is a 405 with its Allow header, and no such path a 404,
  # both as JSON: plumber's own 405 is off where every API shares one router
  # (stanpumpR::apiRouter()), and this handler answers in its place
  pr <- plumber::pr_set_404(pr, stanpumpR:::apiEngineNotFound(pr))
  pr <- plumber::pr_set_docs(pr, FALSE)
  plumber::pr_set_api_spec(pr, function(spec) {
    guide <- paste("The request body and every response are specified in the guide served at /",
                   "on this server (and at https://stanpumpr.io/api); this page does not describe them.")
    op <- spec$paths[["/simulate"]]$post
    if (!is.null(op)) {
      op$description <- guide
      op$requestBody <- list(
        required = TRUE,
        description = "The request: patient, doses, duration and the optional fields, as the guide specifies.",
        content = list("application/json" = list(schema = list(type = "object"))))
      error <- function(what) list(description = what)
      op$responses <- list(
        "200" = list(description = "The simulation, as JSON, CSV, xlsx or XML (see the guide's Formats)."),
        "400" = error("The request is invalid; the JSON body {\"error\": ...} names the field."),
        "413" = error("The body is over 1 MB or was sent chunked (plain text, from the HTTP server)."),
        "415" = error("The body was declared as something other than application/json."),
        "422" = error("The request is valid but could not be simulated, or the result is too large."),
        "500" = error("An unexpected server error."))
      spec$paths[["/simulate"]]$post <- op
    }
    spec
  })
}

apiSend <- function(res, out) {
  # a host that cannot deliver a response this large (Cloud Run: 32 MiB)
  tooLarge <- stanpumpR:::apiResponseTooLarge(out$body)
  if (!is.null(tooLarge)) {
    res$status <- 413L
    res$setHeader("Content-Type", "application/json")
    res$body <- as.character(jsonlite::toJSON(list(error = tooLarge), auto_unbox = TRUE))
    return(res)
  }
  res$status <- 200L
  res$setHeader("Content-Type", out$contentType)
  if (is.raw(out$body)) {
    res$setHeader("Content-Disposition", paste0("attachment; filename=\"", out$filename, "\""))
  }
  res$body <- out$body
  res
}

#* This documentation as a web page (inst/apidocs/api.md)
#* @get /
#* @serializer html
function() {
  stanpumpR::apiDocsHtml()
}

#* Liveness check, with the package and API versions
#* @get /health
#* @serializer unboxedJSON
function() {
  list(status = "ok",
       apiVersion = stanpumpR:::API_VERSION,
       stanpumpRVersion = as.character(utils::packageVersion("stanpumpR")),
       build = stanpumpR:::stanpumpRBuild()$commit)
}

#* The drugs the API can simulate and the dose units each takes
#* @param format json (default) or csv
#* @param allowIllicitDrugs include the opt-in Illicit drugs category (true/false)
#* @get /drugs
function(res, format = "json", allowIllicitDrugs = "false") {
  tryCatch({
    allow <- stanpumpR:::apiFlag(allowIllicitDrugs, "allowIllicitDrugs")
    catalog <- stanpumpR::apiDrugCatalog(allowIllicit = allow)
    format <- stanpumpR:::apiChoice(tolower(format), "format", c("json", "csv"))
    out <- if (format == "csv") {
      list(body = stanpumpR:::apiCsv(catalog), contentType = "text/csv")
    } else {
      # I(): an array for every drug, a one-unit drug's too, which
      # auto_unbox would otherwise write as a bare string.
      catalog$Units <- lapply(strsplit(catalog$Units, ",", fixed = TRUE), I)
      list(body = as.character(jsonlite::toJSON(catalog, dataframe = "rows", auto_unbox = TRUE)),
           contentType = "application/json")
    }
    apiSend(res, out)
  }, error = function(e) apiFail(res, e))
}

#* Simulate a dose table for one patient
#* @param format json (default), csv, xlsx or xml; overrides output.format and the Accept header
#* @param layout long (default: one row per drug and time) or wide (one row per time); CSV and Excel only; overrides output.layout
#* @post /simulate
function(req, res, format = "", layout = "") {
  # The query string is read from req$argsQuery, not from these arguments:
  # plumber also binds a body field to an argument of the same name, so a
  # `format` at the root of the JSON body would otherwise set the format
  # while the response warned that it had been ignored.  The arguments stay
  # for the generated (Swagger) documentation.
  query <- req$argsQuery
  tryCatch({
    # `?format=csv&format=json` took the first without a word (ChatGPT's
    # security audit, 2026-12-26)
    stanpumpR:::apiQueryOnce(query, c("format", "layout"))
    format <- if (is.null(query$format)) "" else as.character(query$format)[1]
    layout <- if (is.null(query$layout)) "" else as.character(query$layout)[1]
    # The body is JSON (the documentation's requests say so); a body declared
    # as anything else -- a browser form's, say -- is refused before it is
    # read.  No declaration at all is still read as JSON.
    type <- req$HTTP_CONTENT_TYPE
    if (is.null(type) || !nzchar(type)) type <- req$CONTENT_TYPE
    if (!is.null(type) && nzchar(type) && !grepl("^\\s*application/json\\s*(;|$)", tolower(type))) {
      stanpumpR:::apiError("Send the request body as application/json (its Content-Type was '",
                           type, "').", status = 415L)
    }
    # the parsing, the simulation and the formatting are the request's work,
    # under the service's time limit where it has one (apiTimeLimited())
    out <- stanpumpR:::apiTimeLimited(function() {
      request <- stanpumpR::apiParseRequest(req$postBody)
      format <- stanpumpR:::apiNegotiateFormat(format, request, req$HTTP_ACCEPT)
      # As for the format, the query parameter wins over the body.
      # (read as every other field is: `request$output` matched a longer name by
      # its start, and missed `Output`; ChatGPT's API audit, 2026-12-26, S6)
      if (!nzchar(layout))
        layout <- stanpumpR:::apiField(stanpumpR:::apiField(request, "output", list()), "layout", "long")
      # Check the format before simulating, so a typo costs nothing.
      stanpumpR:::apiChoice(format, "format", stanpumpR:::API_FORMATS)
      result <- stanpumpR::apiSimulate(request)
      stanpumpR::apiFormatResult(result, format, layout)
    })
    apiSend(res, out)
  }, error = function(e) apiFail(res, e))
}
