# Set line types for different types of plots

setLinetypes.lineType <- function(plasmaLinetype, effectsiteLinetype) {
  list(plasmaLinetype = plasmaLinetype, effectsiteLinetype = effectsiteLinetype)
}

# The series a normalization is about, drawn whatever the user's own line
# type for it.  Under normalization the program blanks the other series, so
# the one named is all there is to draw, and the user never chose to blank
# it -- "Peak plasma" kept the plasma line type, whose default IS blank
# (plasmaLinetype in every bookmark), so the panel drew nothing at all and
# said nothing: two clicks from a default session (Gemini's round-1 audit of
# the Connect Cloud soak, F-06; Steven L. Shafer, 2026-12-12, "Fix the
# normalize blank plot too").  Not under "none", where both lines are the
# user's to blank.
setLinetypes.drawn <- function(linetype) {
  if (is.null(linetype) || length(linetype) != 1 || is.na(linetype) ||
      !nzchar(linetype) || identical(linetype, "blank")) "solid" else linetype
}

setLinetypes <- function(normalization = NORMALIZE_NONE,dplasmaLinetype,deffectsiteLinetype)
{
  result <- switch(
    normalization,
    "Peak plasma" = setLinetypes.lineType(setLinetypes.drawn(dplasmaLinetype),"blank"),
    "Peak effect site" = setLinetypes.lineType("blank",setLinetypes.drawn(deffectsiteLinetype)),
    "MEAC" = setLinetypes.lineType("blank",setLinetypes.drawn(deffectsiteLinetype)),
    "none" = setLinetypes.lineType(dplasmaLinetype,deffectsiteLinetype)
  )

  if (is.null(result)) {
    result <- setLinetypes.lineType("blank", "solid")
  }

  return(result)
}
