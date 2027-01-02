# A strip's text is held inside its panel when the plot is drawn.
#
# On stanpumpR.io in a window 1280 px wide the name beside a one-drug plot
# read "lexmedetomidin" (Devin's browser check of pull request 1512,
# 2027-01-02).  The strips' size is chosen before the plot is built, from an
# estimate of the panels' height and of the text's length, and three things
# were off at once: the page sent the server the width of the plot's card,
# 32 px more than the image the plot is drawn in; the hosts' font (DejaVu
# Sans) is wider than the one the layout was measured in; and the room the
# legend takes is one constant where it runs from 205 to 300 px.
#
# The page now sends the plot's own width (test-plot-width.R), and the strips
# fit their text to the panel AS THEY ARE DRAWN (R/stripFit.R), on whatever
# device draws them.  These tests draw on grDevices::pdf(NULL), which every R
# has and whose font metrics are its own, so they do not depend on which
# fonts the machine running them has: what is held is that the text is
# measured and fitted on the device, whatever the estimate was.

# A device of `width` by `height` pixels at 72 dpi, closed when the caller
# returns, with whatever device was current before put back
localDevice <- function(width, height, env = parent.frame()) {
  before <- grDevices::dev.cur()
  grDevices::pdf(NULL, width = width / 72, height = height / 72)
  mine <- grDevices::dev.cur()
  withr::defer({
    grDevices::dev.off(mine)
    if (before > 1 && before %in% grDevices::dev.list()) grDevices::dev.set(before)
  }, envir = env)
  invisible(mine)
}

# The length of a text at a size, on the current device, in big points
textLength <- function(label, size, rot = 90) {
  grid::convertWidth(grid::grobWidth(grid::textGrob(label, gp = grid::gpar(fontsize = size))),
                     "bigpts", valueOnly = TRUE)
}

# A strip as ggplot2 builds one, near enough: a tree with one turned text
handStrip <- function(label, size = 18, rot = 90) {
  grid::gTree(children = grid::gList(
    grid::gTree(children = grid::gList(
      grid::textGrob(label, rot = rot, gp = grid::gpar(fontsize = size, col = "grey10"))))))
}

# A facet's table as far as fitStripText() reads one: its grobs and their
# names.  (A plain list: the gtable package is ggplot2's, not one the tests
# may call for themselves.)
namedTable <- function(grobs, names) {
  list(grobs = grobs, layout = data.frame(name = names, stringsAsFactors = FALSE))
}

fitPlotDrugs <- function(drugNames) {
  local_mocked_bindings(outputComments = function(...) {}, .env = parent.frame())
  dd <- getDrugDefaultsGlobal(FALSE)
  DT <- data.frame(Drug = drugNames, Time = 0, Dose = 1,
                   Units = vapply(drugNames, function(d) dd$Default.Units[dd$Drug == d], ""),
                   stringsAsFactors = FALSE)
  noEvents <- data.frame(Time = numeric(0), Event = character(0))
  processdoseTable(DT, noEvents, recalculatePK(NULL, dd, DT, 40, 70, 170, "male"), 240, FALSE)
}

# Draw the plot of `drugs`, laid out for `layout` px, on a device `device` px
# wide, and return what each strip did as it was drawn: the size it came at,
# the size it was drawn at, the height of the cell it measured, and the length
# of the longest line of any strip, measured HERE at the size drawn, on the
# device, and not taken from what the fit reckoned.  The panels' heights are
# measured independently off the drawing's own viewports.
drawnStrips <- function(drugs, device, layout = device, yAxisHeight = 200, stripSize = NULL) {
  local_mocked_bindings(outputComments = function(...) {})
  noEvents <- data.frame(Time = numeric(0), Event = character(0))
  p <- simulationPlot(drugs = drugs, events = noEvents, drugDefaults = getDrugDefaultsGlobal(FALSE),
                      eventDefaults = getEventDefaults(), xBreaks = 0:4 * 60, xLabels = 0:4 * 60,
                      xMaximum = 240, plotEvents = FALSE, plasmaLinetype = "dashed",
                      effectsiteLinetype = "solid", yAxisHeight = yAxisHeight, width = layout)
  plotObject <- p$plotObject
  if (!is.null(stripSize))
    plotObject <- plotObject + ggplot2::theme(strip.text.y = ggplot2::element_text(size = stripSize))
  localDevice(device, p$plotHeight)
  calls <- list()
  recording <- TRUE
  real <- fitStripToPanel
  local_mocked_bindings(fitStripToPanel = function(strip, labels, panelPx, ...) {
    fitted <- real(strip, labels, panelPx, ...)
    if (recording) {
      before <- stripTextGrobs(strip)[[1]]
      after <- stripTextGrobs(fitted)[[1]]
      calls[[length(calls) + 1L]] <<- c(
        size = before$gp$fontsize, fitted = after$gp$fontsize, panelPx = panelPx,
        textPx = max(vapply(labels, function(label) {
          grid::convertWidth(grid::grobWidth(grid::textGrob(label, gp = after$gp)),
                             "bigpts", valueOnly = TRUE)
        }, numeric(1))),
        cameAt = max(vapply(labels, function(label) {
          grid::convertWidth(grid::grobWidth(grid::textGrob(label, gp = before$gp)),
                             "bigpts", valueOnly = TRUE)
        }, numeric(1))))
    }
    fitted
  })
  g <- ggplot2::ggplotGrob(plotObject)
  grid::grid.newpage()
  grid::grid.draw(g)
  # The drawing is what is recorded.  Forcing the scene, which is what gives
  # the panels' viewports their names, fits the strips a second time.
  recording <- FALSE
  grid::grid.force()
  listing <- grid::grid.ls(viewports = TRUE, grobs = FALSE, print = FALSE)
  panels <- unique(grep("^panel-[0-9]+-[0-9]+\\.", listing$name, value = TRUE))
  panelPx <- vapply(panels, function(v) {
    grid::seekViewport(v)
    h <- grid::convertHeight(grid::unit(1, "npc"), "bigpts", valueOnly = TRUE)
    grid::upViewport(0)
    h
  }, numeric(1))
  list(strips = as.data.frame(do.call(rbind, calls)), panelPx = unname(panelPx),
       chosen = plotObject$theme$strip.text.y$size)
}


test_that("the fitted size is the size at which the text takes its share of the panel, and no more than it was", {
  # It fits: nothing changes
  expect_equal(stripFitSize(18, 150, 200), 18)
  expect_equal(stripFitSize(18, 0.95 * 200, 200), 18)
  # It does not: the size at which its length is the share of the panel
  fitted <- stripFitSize(18, 163.5, 148.2)
  expect_equal(fitted, 18 * STRIP_PANEL_SHARE * 148.2 / 163.5)
  expect_lt(fitted, 18)
  expect_equal(163.5 * fitted / 18, STRIP_PANEL_SHARE * 148.2)
  expect_equal(stripFitSize(18, 200, 100, share = 1), 9)
  # Never below the floor, and never raised to it
  expect_equal(stripFitSize(18, 1000, 100), STRIP_FIT_MIN_SIZE)
  expect_equal(stripFitSize(4, 1000, 100), 4)
  expect_lt(STRIP_FIT_MIN_SIZE, STRIP_TEXT_MIN_SIZE)
  # Nothing to measure, nothing done
  for (bad in list(NA_real_, 0, -5, Inf, NULL, c(1, 2), "18")) {
    expect_identical(stripFitSize(18, bad, 100), 18)
    expect_identical(stripFitSize(18, 100, bad), 18)
  }
  expect_null(stripFitSize(NULL, 100, 50))
})

test_that("a strip's text is made to fit the panel on the device that draws it", {
  localDevice(400, 400)
  label <- "dexmedetomidine\n(ng/ml)"
  at18 <- textLength(label, 18)
  sizeOf <- function(strip) vapply(stripTextGrobs(strip), function(t) t$gp$fontsize, numeric(1))

  # Room enough: the strip is returned as it came
  roomy <- fitStripToPanel(handStrip(label), label, panelPx = 2 * at18)
  expect_equal(sizeOf(roomy), 18)
  # Too short a panel: the text is drawn at the size at which it fits, and
  # measured there it takes its share of the panel.  (A panel that asks for a
  # whole number of points, 12: the pdf device rounds a font's size to a whole
  # number for its metrics, so only there is its text as long as its size.)
  shortPanel <- at18 * (12 / 18) / STRIP_PANEL_SHARE
  short <- fitStripToPanel(handStrip(label), label, panelPx = shortPanel)
  expect_equal(sizeOf(short), 12)
  expect_equal(textLength(label, sizeOf(short)), STRIP_PANEL_SHARE * shortPanel, tolerance = 1e-6)
  expect_lt(textLength(label, sizeOf(short)), shortPanel)
  # A panel that asks for a size between two whole numbers: by proportion
  # alone the pdf device's text is then still too long, and measured again at
  # the size it was given it is brought inside its share
  between <- fitStripToPanel(handStrip(label), label, panelPx = 0.8 * at18)
  expect_lt(sizeOf(between), 18)
  expect_gt(sizeOf(between), 12)
  expect_lte(textLength(label, sizeOf(between)), STRIP_PANEL_SHARE * 0.8 * at18 * (1 + 1e-6))
  # the rest of the text's graphical parameters are kept
  expect_identical(stripTextGrobs(short)[[1]]$gp$col, "grey10")

  # The longest line of ANY strip sets the size, so every strip is drawn alike:
  # a short name beside a long one takes the long one's size
  labels <- c(label, "propofol\n(mcg/ml)")
  expect_equal(sizeOf(fitStripToPanel(handStrip("propofol\n(mcg/ml)"), labels, shortPanel)),
               sizeOf(short))
  # whichever order the labels come in: grid measures a text grob of several
  # labels as less than its widest, so each is measured on its own
  expect_equal(sizeOf(fitStripToPanel(handStrip(label), rev(labels), shortPanel)), sizeOf(short))
  expect_equal(sizeOf(fitStripToPanel(handStrip(label), labels, shortPanel)), sizeOf(short))
  # alone, the short name fits and is left
  expect_equal(sizeOf(fitStripToPanel(handStrip("propofol\n(mcg/ml)"), "propofol\n(mcg/ml)",
                                      shortPanel)), 18)

  # Text that is not turned along the panel is not the panel's height's to cut
  flat <- fitStripToPanel(handStrip(label, rot = 0), label, panelPx = 0.5 * at18)
  expect_equal(sizeOf(flat), 18)
  # A strip with no text, or no label, is returned as it came
  empty <- grid::gTree(children = grid::gList(grid::rectGrob()))
  expect_identical(fitStripToPanel(empty, label, 50), empty)
  expect_equal(sizeOf(fitStripToPanel(handStrip(label), character(0), 50)), 18)
})

test_that("the strip grob fits its text when it is drawn, in its own cell of the plot", {
  localDevice(400, 400)
  label <- "dexmedetomidine\n(ng/ml)"
  at18 <- textLength(label, 18)
  grob <- stripFitGrob(handStrip(label), label)
  expect_s3_class(grob, "stripFit")
  # the strip is the grob's child before it is drawn too, for whatever reads
  # the plot's grobs
  expect_length(stripTextGrobs(grob), 1)
  sizeIn <- function(heightPx) {
    grid::grid.newpage()
    grid::pushViewport(grid::viewport(width = grid::unit(40, "bigpts"),
                                      height = grid::unit(heightPx, "bigpts")))
    forced <- grid::forceGrob(grob)
    grid::upViewport()
    stripTextGrobs(forced)[[1]]$gp$fontsize
  }
  expect_equal(sizeIn(2 * at18), 18)
  # a cell that asks for a whole number of points, which the pdf device's
  # metrics follow exactly
  expect_equal(sizeIn(at18 * (12 / 18) / STRIP_PANEL_SHARE), 12)
  # and again in a taller cell: the grob itself was not changed by a drawing
  expect_equal(sizeIn(2 * at18), 18)
  expect_equal(stripTextGrobs(grob)[[1]]$gp$fontsize, 18)
})

test_that("only a facet's strips are wrapped, each with every strip's label", {
  table <- namedTable(
    list(handStrip("dexmedetomidine\n(ng/ml)"), handStrip("propofol\n(mcg/ml)"),
         grid::textGrob("axis"), grid::rectGrob()),
    c("strip-l-1", "strip-l-2", "axis-l-1", "panel-2-1"))
  fitted <- fitStripText(table)
  wrapped <- vapply(fitted$grobs, inherits, logical(1), what = "stripFit")
  expect_identical(wrapped, c(TRUE, TRUE, FALSE, FALSE))
  expect_identical(fitted$layout, table$layout)
  for (g in fitted$grobs[wrapped])
    expect_setequal(g$labels, c("dexmedetomidine\n(ng/ml)", "propofol\n(mcg/ml)"))
  # what is not a strip is as it came
  expect_identical(fitted$grobs[!wrapped], table$grobs[3:4])
  # a strip on the right is one too; a strip across the top is not the
  # panel's height's to cut
  sides <- fitStripText(namedTable(list(handStrip("a"), handStrip("b")), c("strip-r-1", "strip-t-1")))
  expect_identical(vapply(sides$grobs, inherits, logical(1), what = "stripFit"), c(TRUE, FALSE))
  # a table with no strip is returned as it came
  bare <- namedTable(list(grid::rectGrob()), "panel-1-1")
  expect_identical(fitStripText(bare), bare)
})

test_that("the plot's strips fit their panels as drawn, whatever width the plot was laid out for", {
  one <- fitPlotDrugs("dexmedetomidine")
  four <- fitPlotDrugs(c("dexmedetomidine", "propofol", "remifentanil", "rocuronium"))
  cases <- list(
    list(drugs = one, device = 464, layout = 464, panels = 1),
    # the card's width, as the page sent it until 2027-01-02: 32 px too many
    list(drugs = one, device = 464, layout = 496, panels = 1),
    list(drugs = one, device = 1104, layout = 1104, panels = 1),
    list(drugs = four, device = 464, layout = 464, panels = 4),
    list(drugs = four, device = 464, layout = 496, panels = 4),
    # and a layout far too wide, which no page sends: the text still fits
    list(drugs = four, device = 400, layout = 700, panels = 4),
    list(drugs = four, device = 1104, layout = 1104, panels = 4)
  )
  for (case in cases) {
    label <- sprintf("%d panels, drawn %d px wide, laid out for %d", case$panels, case$device, case$layout)
    d <- drawnStrips(case$drugs, case$device, case$layout)
    # every strip measured its own cell once as it was drawn, and the cell is
    # as tall as the panel beside it
    expect_equal(nrow(d$strips), case$panels, label = label)
    expect_length(d$panelPx, case$panels)
    expect_equal(sort(d$strips$panelPx), sort(d$panelPx), tolerance = 1e-6, label = label)
    # it started from the size chosen for the layout and never went above it
    expect_equal(unique(d$strips$size), d$chosen, label = label)
    expect_true(all(d$strips$fitted <= d$strips$size), label = label)
    # every strip is drawn at one size, from the longest line of them all
    expect_equal(length(unique(round(d$strips$fitted, 8))), 1L, label = label)
    expect_equal(length(unique(round(d$strips$textPx, 8))), 1L, label = label)
    # and at that size the longest line, measured on the device, is inside the
    # panel with its margin
    expect_true(all(d$strips$textPx <= STRIP_PANEL_SHARE * d$strips$panelPx * (1 + 1e-6)),
                label = label)
    # a text that had room as it came is left at its size
    roomy <- d$strips$cameAt <= STRIP_PANEL_SHARE * d$strips$panelPx
    expect_equal(d$strips$fitted[roomy], d$strips$size[roomy], label = label)
  }
})

test_that("a size the layout chose too large is brought down as the plot is drawn, and one that fits is left", {
  one <- fitPlotDrugs("dexmedetomidine")
  # Far too large a size, whatever the font: the text would be several times
  # the panel's height, and is drawn inside it
  big <- drawnStrips(one, 464, stripSize = 60)
  expect_equal(big$strips$size, 60)
  expect_lt(big$strips$fitted, 60)
  expect_gt(big$strips$cameAt, big$strips$panelPx)
  expect_lte(big$strips$textPx, STRIP_PANEL_SHARE * big$strips$panelPx * (1 + 1e-6))
  # and no smaller than it had to be: within a point of filling its share (the
  # pdf device takes its metrics at whole numbers of points)
  expect_gt(big$strips$textPx, 0.85 * STRIP_PANEL_SHARE * big$strips$panelPx)
  # A size that fits with room to spare is not touched
  small <- drawnStrips(one, 1104, stripSize = 8)
  expect_equal(small$strips$fitted, 8)
  expect_lt(small$strips$textPx, STRIP_PANEL_SHARE * small$strips$panelPx)
})

test_that("the longest line is measured once for a drawing, not once for every strip", {
  localDevice(400, 400)
  labels <- c("dexmedetomidine\n(ng/ml)", "propofol\n(mcg/ml)", "remifentanil\n(ng/ml)")
  gp <- grid::gpar(fontsize = 18)
  plain <- stripTextLength(labels, gp)
  expect_equal(plain, textLength("dexmedetomidine\n(ng/ml)", 18))
  cache <- new.env(parent = emptyenv())
  expect_equal(stripTextLength(labels, gp, cache), plain)
  expect_length(ls(cache), 1L)
  # the answer kept is the answer given, whatever is asked the second time
  expect_equal(stripTextLength("a far longer label than any of the others put together", gp, cache), plain)
  expect_length(ls(cache), 1L)
  # another size is another question
  expect_lt(stripTextLength(labels, grid::gpar(fontsize = 9), cache), plain)
  expect_length(ls(cache), 2L)
  # and so is another device
  localDevice(600, 300)
  expect_equal(stripTextLength(labels, gp, cache), plain)
  expect_length(ls(cache), 3L)

  # Through the strips: three strips of one table share what the first measured
  measured <- 0L
  real <- stripTextLength
  local_mocked_bindings(stripTextLength = function(labels, gp, cache = NULL) {
    if (!is.environment(cache) || length(ls(cache)) == 0L) measured <<- measured + 1L
    real(labels, gp, cache)
  })
  fitted <- fitStripText(namedTable(lapply(labels, handStrip, size = 12),
                                    paste0("strip-l-", seq_along(labels))))
  caches <- lapply(fitted$grobs, function(g) g$cache)
  expect_true(all(vapply(caches, is.environment, logical(1))))
  expect_true(all(vapply(caches, identical, logical(1), caches[[1]])))
  grid::grid.newpage()
  for (g in fitted$grobs) grid::grid.draw(g)
  expect_identical(measured, 1L)
})

test_that("the plot's facet fits the strips and still colors a toxic metabolite's", {
  local_mocked_bindings(outputComments = function(...) {})
  drugs <- fitPlotDrugs("lidocaine")
  expect_true("MEGX" %in% names(drugs))
  noEvents <- data.frame(Time = numeric(0), Event = character(0))
  p <- simulationPlot(drugs = drugs, events = noEvents, drugDefaults = getDrugDefaultsGlobal(FALSE),
                      eventDefaults = getEventDefaults(), xBreaks = 0:4 * 60, xLabels = 0:4 * 60,
                      xMaximum = 240, plotEvents = FALSE, plasmaLinetype = "solid",
                      effectsiteLinetype = "blank", yAxisHeight = 200, width = 800)
  localDevice(800, p$plotHeight)
  g <- ggplot2::ggplotGrob(p$plotObject)
  # every strip of the built plot is one that fits itself, found by walking
  # the plot's grobs as the toxic labels' own test does
  found <- list()
  walk <- function(x) {
    if (inherits(x, "stripFit")) { found[[length(found) + 1L]] <<- x; return(invisible()) }
    if (inherits(x, "gtable")) lapply(x$grobs, walk)
    else if (!is.null(x$children)) lapply(x$children, walk)
    invisible()
  }
  walk(g)
  expect_length(found, length(unique(p$plotResults$Wrap)))
  colors <- vapply(found, function(s) {
    texts <- stripTextGrobs(s)
    paste(unique(vapply(texts, function(t) as.character(t$gp$col), "")), collapse = ",")
  }, "")
  labels <- vapply(found, function(s) paste(stripTextGrobs(s)[[1]]$label, collapse = "\n"), "")
  expect_identical(colors[grepl("^MEGX", labels)], TOXIC_LABEL_COLOUR)
  expect_false(any(colors[!grepl("^MEGX", labels)] == TOXIC_LABEL_COLOUR))
  # and the labeller the other tests read is still the facet's
  expect_true(is.function(p$plotObject$facet$params$labeller))
})
