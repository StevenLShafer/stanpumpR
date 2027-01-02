# -----------------------------------------------------------------------------
# A strip's text is held inside its panel when the plot is drawn
# -----------------------------------------------------------------------------
# The strips on the left of simulationPlot()'s panels name each panel's drug
# and units, turned along the panel and clipped to its height.  Their size is
# chosen before the plot is built (stripTextSize()), from an ESTIMATE of how
# tall the panels will come out and of how long the text is, and where the
# estimate was too generous the ends of the longest name were cut off:
# "dexmedetomidine" read "lexmedetomidin" on stanpumpR.io in a window 1280
# pixels wide (Devin's browser check of pull request 1512, 2027-01-02).
#
# What the estimate cannot know, each measured that day (ggplot2 4.0.5 and
# 3.4.4, ragg, 72 dpi):
#
#   the font.  The layout's constants were measured in a cloud container,
#     whose default sans font is Inter: "dexmedetomidine" is 152 px at 18 pt
#     there.  On the hosts (Posit Connect Cloud, shinyapps.io) it is DejaVu
#     Sans, and 163 px.
#   the legend.  What is not panel across the plot's width was taken as one
#     number (PLOT_FURNITURE_PX, 245).  Measured on the plot's own layout it
#     is 205 px for propofol and remifentanil, 246 with dexmedetomidine in the
#     legend, 255 with eight drugs (wider labels on the Y axis) and 300 for an
#     inhaled agent beside intravenous drugs, whose legend entry is the
#     widest.
#   the width itself.  Until that day the page sent the server the width of
#     the plot's CARD, 32 px more than the image the plot is drawn in
#     (watchPlotWidth() in inst/www/app.js), so every plot was laid out for a
#     width it was not drawn at: at an image of 464 px the panels came out
#     148 px tall where the strips' size had been chosen for 170.  That was
#     the cause of the report, and the page now sends the plot's own width.
#
# Measuring the layout exactly before the plot is built would take a second
# build of the plot (ggplot2::ggplotGrob(), 0.3 to 1 s against the 0.1 s of
# simulationPlot() itself), so the estimate stays an estimate, and the drawing
# settles it: facetFitStrips() wraps each strip in a grob that, AS IT IS
# DRAWN, measures the panel it stands beside and the longest line of any
# strip on the device that is drawing it, in that device's own font, and makes
# the strips' text smaller where it would not fit.  Nothing is estimated
# there, so the text fits on any font, at any width and whatever the legend
# holds, on the screen, in the exported image and on a slide.  It only ever
# shrinks: the size stripTextSize() chose is what the strips' column was laid
# out for.  Every strip takes the same size, from the longest line of them
# all, as stripTextSize() does.
#
# It is done in the facet's draw_panels(), as the toxic metabolites' red
# strips are (facetToxicLabels(), R/toxicMetabolites.R), so the plot stays a
# ggplot and the hover's and the click's coordinates are unchanged.
# (Claude Code, 2027-01-02.)
# -----------------------------------------------------------------------------

#' The size a strip's text is drawn at so that it fits its panel
#'
#' @param size the size the text was laid out at, points
#' @param textPx the longest line's length at that size
#' @param panelPx the panel's height, in the same unit as \code{textPx}
#' @param share the share of the panel's height the text may take
#' @param floor the smallest size the drawing shrinks the text to
#' @returns \code{size} where the text fits (or nothing can be measured), else
#'   the size at which it does, never below \code{floor} and never above
#'   \code{size}
#' @noRd
stripFitSize <- function(size, textPx, panelPx, share = STRIP_PANEL_SHARE,
                         floor = STRIP_FIT_MIN_SIZE) {
  measured <- function(x) is.numeric(x) && length(x) == 1L && is.finite(x) && x > 0
  if (!measured(size) || !measured(textPx) || !measured(panelPx)) return(size)
  room <- share * panelPx
  # within a millionth of its room is in it: a text just fitted, measured
  # again, is not fitted again for the last bit of a floating-point number
  if (textPx <= room * (1 + 1e-6)) return(size)
  max(min(size, floor), size * room / textPx)
}

#' The length of the longest line of some labels, on the device now open
#'
#' Each label is measured on its own: a text grob of several labels is not as
#' wide as its widest (grid gave 77 px for "dexmedetomidine" and "propofol"
#' together, the second one's width, where the first alone is 152).  A label
#' of several lines is as long as its longest line.
#'
#' Every strip of a plot asks the same question as it is drawn, so the answer
#' is kept in \code{cache} (an environment the strips of one built plot
#' share) under the device and the text's graphical parameters: the strips of
#' a plot of every startup drug, 231 of them, would otherwise each measure all
#' 231 labels.
#'
#' @param labels character, the labels
#' @param gp the text's graphical parameters, a \code{grid::gpar()}
#' @param cache an environment to keep the answer in, or NULL
#' @returns the length in big points (pixels at 72 dpi)
#' @noRd
stripTextLength <- function(labels, gp, cache = NULL) {
  key <- NULL
  if (is.environment(cache)) {
    device <- grDevices::dev.cur()
    key <- paste(c(names(device), device, grDevices::dev.size("px"), grDevices::dev.size("in"),
                   vapply(unclass(gp), function(x) paste(format(x, digits = 15), collapse = ","),
                          character(1))), collapse = "|")
    if (exists(key, envir = cache, inherits = FALSE)) return(get(key, envir = cache, inherits = FALSE))
  }
  longest <- max(vapply(labels, function(label) {
    grid::convertWidth(grid::grobWidth(grid::textGrob(label, gp = gp)), "bigpts", valueOnly = TRUE)
  }, numeric(1)))
  if (!is.null(key)) assign(key, longest, envir = cache)
  longest
}

#' Apply a function to every text grob in a grob tree
#'
#' A strip is a gtable whose cells hold the grobs that hold its text, so the
#' tree is walked through a gtable's \code{grobs} and a gTree's
#' \code{children}, as recolourText() walks it.
#' @param g a grob
#' @param f a function of a text grob, returning a grob
#' @returns the tree, with each text grob replaced by what \code{f} gave
#' @noRd
mapStripText <- function(g, f) {
  if (inherits(g, "text")) return(f(g))
  if (inherits(g, "gtable")) {
    g$grobs <- lapply(g$grobs, mapStripText, f = f)
  } else if (!is.null(g$children) && length(g$children) > 0) {
    g$children <- do.call(grid::gList, lapply(g$children, mapStripText, f = f))
  }
  g
}

#' The text grobs of a grob tree, in the order they are met
#' @noRd
stripTextGrobs <- function(g) {
  found <- list()
  mapStripText(g, function(text) {
    found[[length(found) + 1L]] <<- text
    text
  })
  found
}

#' A strip with its text made small enough for a panel of a given height
#'
#' Called as the strip is drawn, with a graphics device open: the text is
#' measured on that device, in its own font.  The size that fits is reckoned
#' from the text's length in proportion, and then the text is measured again
#' at that size, and fitted again where it is still too long: a device need
#' not scale its text exactly with its size (R's pdf device takes its metrics
#' at whole numbers of points, and text of 17.1 pt came out 2 percent longer
#' than the proportion gave).  STRIP_FIT_PASSES bounds it.
#'
#' @param strip a strip's grob
#' @param labels the labels of every strip of the plot: the longest of their
#'   lines sets the size, so that all the strips are drawn alike
#' @param panelPx the height of the strip's panel, big points
#' @param share,floor as for stripFitSize()
#' @param cache an environment the plot's strips share (stripTextLength())
#' @returns the strip, its text at the size that fits
#' @noRd
fitStripToPanel <- function(strip, labels, panelPx, share = STRIP_PANEL_SHARE,
                            floor = STRIP_FIT_MIN_SIZE, cache = NULL) {
  texts <- stripTextGrobs(strip)
  if (length(texts) == 0 || length(labels) == 0) return(strip)
  first <- texts[[1]]
  # Text that is not turned along the panel is not cut by the panel's height
  rot <- if (is.numeric(first$rot) && length(first$rot) == 1L) first$rot else 0
  if (isTRUE(all.equal(rot %% 180, 0))) return(strip)
  size <- first$gp$fontsize
  if (!is.numeric(size) || length(size) != 1L || !is.finite(size) || size <= 0) return(strip)
  gp <- first$gp
  fitted <- size
  for (pass in seq_len(STRIP_FIT_PASSES)) {
    gp$fontsize <- fitted
    smaller <- stripFitSize(fitted, stripTextLength(labels, gp, cache), panelPx, share, floor)
    if (smaller >= fitted) break
    fitted <- smaller
  }
  if (fitted >= size) return(strip)
  mapStripText(strip, function(text) {
    gp <- if (is.null(text$gp)) grid::gpar() else text$gp
    gp$fontsize <- fitted
    text$gp <- gp
    text
  })
}

#' A strip that fits its text to its panel as it is drawn
#'
#' The strip is the grob's only child, so whatever reads the plot's grobs
#' still finds the strip's text; makeContent() puts the fitted strip in its
#' place for the drawing.
#' @param strip a strip's grob
#' @param labels the labels of every strip of the plot
#' @param share,floor as for stripFitSize()
#' @param cache an environment the plot's strips share (stripTextLength())
#' @returns a gTree of class \code{stripFit}
#' @noRd
stripFitGrob <- function(strip, labels, share = STRIP_PANEL_SHARE,
                         floor = STRIP_FIT_MIN_SIZE, cache = NULL) {
  grid::gTree(children = grid::gList(strip), labels = labels, share = share,
              floor = floor, cache = cache, cl = "stripFit")
}

#' Fit a strip's text to its panel as the strip is drawn
#'
#' grid calls this with the strip's own cell of the plot as the viewport,
#' whose height is the panel's.
#' @param x a \code{stripFit} grob (stripFitGrob())
#' @returns the grob, its strip's text at the size that fits
#' @exportS3Method grid::makeContent
#' @noRd
makeContent.stripFit <- function(x) {
  if (length(x$children) == 0) return(x)
  panelPx <- grid::convertHeight(grid::unit(1, "npc"), "bigpts", valueOnly = TRUE)
  strip <- fitStripToPanel(x$children[[1]], x$labels, panelPx, x$share, x$floor, x$cache)
  grid::setChildren(x, grid::gList(strip))
}

#' Wrap the strips of a facet's table so that each fits its text as it is drawn
#'
#' @param table the gtable a FacetGrid's draw_panels() returns
#' @param share,floor as for stripFitSize()
#' @returns the table
#' @noRd
fitStripText <- function(table, share = STRIP_PANEL_SHARE, floor = STRIP_FIT_MIN_SIZE) {
  # One strip per row, named by side and row ("strip-l-3", "strip-r-3")
  hit <- grep("^strip-[lr]-[0-9]+$", table$layout$name)
  if (length(hit) == 0) return(table)
  labels <- unlist(lapply(table$grobs[hit], function(strip) {
    vapply(stripTextGrobs(strip),
           function(text) paste(as.character(text$label), collapse = "\n"), character(1))
  }))
  labels <- unique(labels[!is.na(labels) & nzchar(labels)])
  if (length(labels) == 0) return(table)
  # What the strips measure as they are drawn, kept for the strips after the
  # first (stripTextLength())
  cache <- new.env(parent = emptyenv())
  for (i in hit) table$grobs[[i]] <- stripFitGrob(table$grobs[[i]], labels, share, floor, cache)
  table
}

#' A facet whose strips' text is held inside its panels when it is drawn
#'
#' @param facet a facet, from \code{ggplot2::facet_grid()} (or a child of one,
#'   as facetToxicLabels() returns)
#' @param share,floor as for stripFitSize()
#' @returns a facet, a child of \code{facet}
#' @noRd
facetFitStrips <- function(facet, share = STRIP_PANEL_SHARE, floor = STRIP_FIT_MIN_SIZE) {
  ggplot2::ggproto(NULL, facet,
    draw_panels = function(self, panels, layout, ...) {
      table <- ggplot2::ggproto_parent(facet, self)$draw_panels(panels, layout, ...)
      fitStripText(table, share, floor)
    }
  )
}
