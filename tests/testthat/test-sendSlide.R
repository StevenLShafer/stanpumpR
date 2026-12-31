test_that("it generates the email body", {
  recipient <- "test-name@test-domain.com"
  values <- list(
    age = 600,
    ageUnit = 1,
    weight = 150,
    weightUnit = 1,
    height = 67,
    heightUnit = 1,
    sex = "F"
  )
  ageUnit <- "months"
  weightUnit <- "pounds"
  heightUnit <- "inches"
  url <- "http://example.com"
  bodyText <- generateBodyText(values, ageUnit, weightUnit, heightUnit, url)
  # it greets nobody by the address (below), which it is no longer given
  expect_match(bodyText, "<p>Hello,<p>", fixed = TRUE)
  expect_no_match(bodyText, "test-name|test-domain")
  expect_match(bodyText, "The simulation is for a 600 months-old F weighing 150 pounds and 67 inches tall")
  # The address alone reopens no case, and the email says so; it promises a
  # reload only beside a link that carries the case (emailLinkHasCase()).
  expect_match(bodyText, "could not be carried in a link, so the link to <a href=\"http://example.com\">stanpumpR</a> opens the program without it",
               fixed = TRUE)
  expect_no_match(bodyText, "reload the file", fixed = TRUE)
  withCase <- generateBodyText(values, ageUnit, weightUnit, heightUnit, "http://example.com/?_values_&DT=1")
  expect_match(withCase, "reload the file from <a href=\"http://example.com/?_values_&amp;DT=1\">stanpumpR</a>",
               fixed = TRUE)
  expect_no_match(withCase, "could not be carried", fixed = TRUE)
  expect_match(bodyText, "Thank you for using stanpumpR")
  # A caller that predates time units says nothing about the plot's length
  expect_no_match(bodyText, "The plot runs for")
})

test_that("the email and the workbook say what time units the plot was in", {
  # The workbook's times stay in minutes (exportDoseTable(),
  # addDisplayTimeColumn()); the email and the Covariates sheet say how long
  # the plot ran, in the unit it was shown in, and that the minutes have that
  # unit beside them.  52 weeks = 524160 minutes.
  values <- list(age = 50, ageUnit = 1, weight = 70, weightUnit = 1,
                 height = 170, heightUnit = 1, sex = "male",
                 timeUnit = "weeks", maximum = 52 * MINS_PER_WEEK)
  bodyText <- generateBodyText(values, "years", "kilograms", "cms", "http://example.com")
  expect_match(bodyText, "The plot runs for 52 weeks. Times in the workbook are in minutes, each followed by the same time in weeks.", fixed = TRUE)

  expect_equal(plotTimeText(MINS_PER_DAY, "hours"),
               paste0("<p>The plot runs for 24 hours. Times in the workbook are in minutes, ",
                      "each followed by the same time in hours.</p><p>&nbsp;</p>"))
  # In minutes there is no second column to mention
  expect_equal(plotTimeText(60, "minutes"), "<p>The plot runs for 60 minutes.</p><p>&nbsp;</p>")
  expect_equal(plotTimeText(60, NULL), "<p>The plot runs for 60 minutes.</p><p>&nbsp;</p>")
  expect_equal(plotTimeText(NULL, "weeks"), "")

  expect_equal(
    plotTimeSettings(365 * MINS_PER_DAY, "days"),
    data.frame(Covariate = c("Time units", "Max time", "Max time (minutes)"),
               Value = c("days", "365 days", "525600"))
  )
  expect_equal(plotTimeSettings(60, NULL)$Value, c("minutes", "60 minutes", "60"))
  expect_null(plotTimeSettings(NULL, "days"))
})

# The PowerPoint deck: the whole plot on the first slide, then one slide per
# panel, so that a simulation with many drugs is still readable.

slideTestPlot <- function(doseTable, events = data.frame(Time = numeric(0), Event = character(0)),
                          maximum = 60, ...)
{
  local_mocked_bindings(outputComments = function(...) {}, .env = parent.frame())
  defaults <- getDrugDefaultsGlobal(FALSE)
  drugs <- processdoseTable(
    doseTable, events,
    recalculatePK(NULL, defaults, doseTable, 50, 70, 170, "male"),
    maximum, TRUE
  )
  list(
    drugs = drugs,
    plot = simulationPlot(
      drugs = drugs, events = events,
      drugDefaults = defaults, eventDefaults = getEventDefaults(),
      plotRecovery = TRUE, ...
    )
  )
}

panelsOf <- function(plotObject)
{
  as.character(ggplot2::ggplot_build(plotObject)$layout$layout$Wrap)
}

test_that("panelPlots() draws each panel of the plot alone, in the plot's order", {
  doseTable <- data.frame(
    Drug = c("propofol", "fentanyl", "remifentanil", "rocuronium"),
    Time = c(0, 0, 0, 5),
    Dose = c(3, 2, 0.2, 50),
    Units = c("Effect site target", "mcg/kg", "mcg/kg/min", "mg"),
    stringsAsFactors = FALSE
  )
  events <- data.frame(Time = c(5, 30), Event = c("Intubation", "Incision"))
  plotObject <- slideTestPlot(doseTable, events, plotEvents = TRUE,
                              plotMEAC = TRUE, plotInteraction = TRUE)$plot$plotObject

  full <- panelsOf(plotObject)
  expect_length(full, 8)  # four drugs, the TCI rate, % MEAC, p response, Events
  expect_equal(full[8], PLOT_NAME_EVENTS)

  panels <- panelPlots(plotObject)

  # One per panel but the events, in the plot's order, titled by the first
  # line of the strip (the units stay on the strip)
  expect_equal(names(panels), panelTitle(full[-8]))
  # The TCI rate panel directly under its drug's, the other drugs after it
  expect_equal(names(panels)[c(1, 2, 6, 7)],
               c("propofol", "propofol TCI", PLOT_NAME_MEAC, PLOT_NAME_INTERACTION))
  fullBuild <- ggplot2::ggplot_build(plotObject)
  yRange <- function(built, i) built$layout$panel_params[[i]]$y.range
  layerRows <- function(layer, wrap) sum(as.character(layer$data$Wrap) == wrap)
  for (i in seq_along(panels))
  {
    expect_s3_class(panels[[i]], "ggplot")
    expect_equal(panelsOf(panels[[i]]), full[i])
    # Every layer with rows on the panel is kept, cut down to those rows, so
    # the panel is drawn as it was in the full plot; a layer with none is left
    # out (below).  No fixed aspect ratio, so it fills the slide.
    drawn <- vapply(plotObject$layers, layerRows, numeric(1), wrap = full[i])
    expect_length(panels[[i]]$layers, sum(drawn > 0))
    for (layer in panels[[i]]$layers)
    {
      expect_gt(nrow(layer$data), 0)
      expect_true(all(as.character(layer$data$Wrap) == full[i]))
    }
    expect_null(panels[[i]]$theme$aspect.ratio)
    # and the strip at its full size, which the combined plot may have shrunk
    # to fit a short panel (stripTextSize())
    expect_equal(panels[[i]]$theme$strip.text.y$size, STRIP_TEXT_MAX_SIZE)
    # The panel's y axis is the one it had in the full plot.  ggplot draws a
    # layer whose data is empty but whose aesthetics are constants on the
    # first panel regardless: kept, the white rectangle behind the event
    # labels (ymin 0, ymax 1) stretched the TCI rate panel (rates near 0.1)
    # to 1 and blanked the bottom of every panel.
    expect_equal(yRange(ggplot2::ggplot_build(panels[[i]]), 1), yRange(fullBuild, i))
  }
  # The TCI rate panel is the one those constants reached: its rates are well
  # below 1
  expect_lt(yRange(fullBuild, 2)[2], 0.5)

  # The original is untouched: the layers were copied, not edited in place
  expect_equal(panelsOf(plotObject), full)
  # (drawn with the time until threshold, whose labels' width is set aside:
  # simulationPlot())
  expect_equal(plotObject$theme$aspect.ratio, 150 / (600 - THRESHOLD_LABEL_PT))
  expect_gt(nrow(plotObject$layers[[1]]$data), nrow(panels[[1]]$layers[[1]]$data))

  expect_equal(panelTitle(c("propofol\n(mcg/ml)", "% MEAC")), c("propofol", "% MEAC"))
  expect_equal(panelPlots(NULL), list())
  expect_equal(panelPlots(ggplot2::ggplot()), list())
})

test_that("the deck has the whole plot on the first slide and then one slide per panel", {
  doseTable <- data.frame(
    Drug = c("propofol", "fentanyl", "rocuronium"),
    Time = c(0, 0, 0),
    Dose = c(2, 100, 50),
    Units = c("mg/kg", "mcg", "mg"),
    stringsAsFactors = FALSE
  )
  built <- slideTestPlot(doseTable, plotEvents = FALSE)
  values <- list(
    DT = doseTable, url = "http://example.com",
    age = 50, ageUnit = 1, weight = 70, weightUnit = 1, height = 170, heightUnit = 1,
    sex = "male", pregnant = FALSE, adjustToFFM = TRUE,
    osmolality = NULL, creatinine = NULL,
    timeUnit = "minutes", maximum = 60
  )

  # generateEmail() writes into the directory it is given (sendSlide() makes
  # a private one per send and removes it)
  dir <- tempfile("slides-")
  dir.create(dir)
  on.exit(unlink(dir, recursive = TRUE), add = TRUE)
  local_mocked_bindings(outputComments = function(...) {})

  email <- generateEmail(
    values, built$plot$plotObject, built$plot$allResults, built$plot$plotResults,
    height = built$plot$plotHeight, width = 800, slide = 3,
    drugs = built$drugs, dir = dir
  )
  # normalizePath(): on Windows tempfile() writes backslashes and dirname()
  # forward slashes, so the strings differ for one directory
  expect_equal(normalizePath(unique(dirname(c(email$pptxfileName, email$pngfileName, email$xlsxfileName))), winslash = "/"),
               normalizePath(dir, winslash = "/"))
  expect_false(dir.exists("Slides"))
  expect_true(file.exists(email$pptxfileName))
  expect_true(file.exists(email$pngfileName))
  expect_true(file.exists(email$xlsxfileName))

  deck <- officer::read_pptx(email$pptxfileName)
  expect_equal(length(deck), 4)
  titles <- officer::pptx_summary(deck)
  titles <- titles[titles$content_type == "paragraph", ]
  slideTitle <- function(i) titles$text[titles$slide_id == i][1]
  # The text in the slide-number placeholder, found by its shape id
  slideNumber <- function(i) {
    shapes <- officer::slide_summary(deck, i)
    titles$text[titles$slide_id == i & titles$id == shapes$id[shapes$type == "sldNum"]][1]
  }
  expect_match(slideTitle(1), "^stanpumpR simulation on ")
  expect_equal(c(slideTitle(2), slideTitle(3), slideTitle(4)),
               c("propofol", "fentanyl", "rocuronium"))
  # Each slide carries a drawing in the body placeholder (rvg writes the plot
  # as shapes, whose text the summary lists: the x axis title is on each) and
  # the footer fields
  for (i in 1:4)
  {
    shapes <- officer::slide_summary(deck, i)
    expect_true(all(c("title", "body", "dt", "sldNum", "ftr") %in% shapes$type))
    text <- titles$text[titles$slide_id == i]
    expect_true(any(grepl("Time (Minutes)", text, fixed = TRUE)))
    expect_true("From StanpumpR" %in% text)
  }
  # The first slide is numbered by the send, as before; the others by their
  # place in the deck
  expect_equal(c(slideNumber(1), slideNumber(2), slideNumber(4)), c("3", "2", "4"))
})

test_that("the PNG is the plot as the app draws it, at twice the pixels", {
  doseTable <- data.frame(Drug = "propofol", Time = 0, Dose = 2,
                          Units = "mg/kg", stringsAsFactors = FALSE)
  events <- data.frame(Time = numeric(0), Event = character(0))
  plot <- slideTestPlot(doseTable, events)$plot
  # The size in pixels, from the PNG's IHDR chunk
  pngSize <- function(path) {
    header <- readBin(path, "raw", 24)
    rev(readBin(header[17:24], "integer", n = 2, size = 4, endian = "big"))
  }
  file <- writePlotImage(plot$plotObject, tempfile(fileext = ".png"), height = plot$plotHeight, width = 600)
  on.exit(unlink(file), add = TRUE)
  expect_equal(pngSize(file), c(2 * plot$plotHeight, 1200))
  # A plot over 3,600 of the app's pixels (many drugs; a wide screen) is over
  # ggsave()'s 50 inches at 72 dpi, which it refused by default (CodeRabbit,
  # PR #731): drawn, at twice its pixels
  tall <- writePlotImage(plot$plotObject, tempfile(fileext = ".png"), height = 4000, width = 3700)
  on.exit(unlink(tall), add = TRUE)
  expect_equal(pngSize(tall), c(8000, 7400))

  # ggsave() is given the plot itself, laid out for renderPlot()'s 72 dpi,
  # at 72 dpi times the scale, so the drawing is the app's (until
  # 2026-11-15 the email's preview redrew it at 150 dpi in the app's pixels,
  # which clipped the legend of a short plot) -- plus the build that drew it,
  # captioned on by withBuildStamp() since 2026-12-23, so a PNG a user sends
  # back with a problem names the code to reproduce it with.  The caption
  # takes its line from the plot rather than growing the image, which is why
  # the sizes above are unchanged.
  saved <- list()
  local_mocked_bindings(ggsave = function(plot, filename, ...) {
    saved <<- c(list(plot = plot), list(...))
    file.create(filename)
  }, .package = "ggplot2")
  writePlotImage(plot$plotObject, tempfile(fileext = ".png"), height = 300, width = 800)
  expect_equal(saved$plot, withBuildStamp(plot$plotObject))
  expect_equal(saved$plot$labels$caption, stanpumpRBuild()$label)
  expect_identical(saved$plot$layers, plot$plotObject$layers)
  expect_equal(saved[c("dpi", "height", "width", "units", "limitsize")],
               list(dpi = 144, height = 600, width = 1600, units = "px", limitsize = FALSE))
  # less than twice where twice would pass what the device can draw
  writePlotImage(plot$plotObject, tempfile(fileext = ".png"), height = 0.75 * maxPlotDevicePixels(), width = 800)
  expect_equal(saved$height, maxPlotDevicePixels())
  expect_equal(saved$dpi, 72 * 4 / 3)
  # and never less than the app's own pixels
  writePlotImage(plot$plotObject, tempfile(fileext = ".png"), height = 2 * maxPlotDevicePixels(), width = 800)
  expect_equal(saved[c("dpi", "height")], list(dpi = 72, height = 2 * maxPlotDevicePixels()))
})


test_that("simulationPlot() draws a long name broken onto the lines its strip size was fitted to", {
  doseTable <- data.frame(Drug = "levodopaEntacaponeIntestinalGel", Time = 0, Dose = 100,
                          Units = "mg PO", stringsAsFactors = FALSE)
  plotObject <- slideTestPlot(doseTable, width = 800, yAxisHeight = 150)$plot$plotObject
  wrap <- panelsOf(plotObject)
  drawn <- unlist(plotObject$facet$params$labeller(data.frame(Wrap = wrap)))
  expect_match(drawn, "^levodopaEntacapone\nIntestinalGel\n")
  # and the strips are sized for those lines, not the 31-character name
  expect_gt(plotObject$theme$strip.text.y$size, STRIP_TEXT_MIN_SIZE)
})
