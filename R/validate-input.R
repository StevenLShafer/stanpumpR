# -----------------------------------------------------------------------------
# Reading a typed time or dose
# -----------------------------------------------------------------------------
# validateTime() and validateDose() turn what is typed or pasted into a Time
# or Dose cell, or into a dialog's time or dose field, into the string that is
# stored.  There are three outcomes:
#
#   - a blank entry (empty, white space, NA, NULL) is "0", the value a new row
#     is given;
#   - one number, written in one of the forms below, is that number;
#   - anything else is "", an unfinished cell.  A dose table row with a blank
#     time or dose is ignored by the simulation (cleanDoseTable()), the
#     dialogs that read a time refuse a blank one, and the grid shows the cell
#     empty, so an entry that could not be read is seen to have failed.
#
# "Anything else" includes a dose above MAX_DOSE_VALUE and a time longer than
# MAX_TIME_STRING_LENGTH characters, the limits validateDoseTableInput()
# enforces, and a dose longer than that once written out, the limit
# restoredDoseTable() holds the dose grid's cells to.  Until November 2026
# the first two were let through here and refused only there, which replaced
# the dose grid with an error message and ended the session from any dialog
# that read the table (adversarial UI review, finding 7: a dose of
# 10000000000 in Add a dose); the third was blanked by the server after the
# grid had shown it taken (Carbon's third UI audit, 2026-11-15, M4).
#
# Nothing is guessed at.  Until October 2026 every character that was not a
# digit, a decimal point or (for a time) a colon was deleted and what was left
# was read as a number, which turned one number into another without a word:
# "-5" became 5, "1e3" 13, "1,5" (a decimal comma) 15, "8;30" 830 minutes and
# "8:44 pm" 08:44 (audit finding F01).  Now a minus sign, a letter or unit, a
# second decimal point or colon, or a space or other mark inside the number
# makes the entry unreadable.  Times and doses are never negative.
#
# What is still tidied, because it cannot change the number:
#   - white space and quotation marks around the entry, and a leading "+";
#   - commas between groups of three digits, "1,000" (a comma anywhere else,
#     as in "1,5", makes the entry unreadable);
#   - scientific notation, "1e3" or "2.5E-1", which is written out in full
#     ("1000", "0.25"): the rest of the app reads only plain decimals.
# Otherwise a number is kept as typed ("007", "1.").
#
# A time with a colon is hours and minutes, "H:MM", with digits only on either
# side.  It is written HH:MM, minutes of 60 or more rolling into the hours
# ("0:80" is "01:20").  Whether it is a clock time or an elapsed time depends
# on the time display; see R/utils-time.R.
#
# inst/www/grid-funs.js has the same two functions for the grid, and the two
# must agree: the server checks that every stored time is one validateTime()
# leaves unchanged (validateDoseTableInput()).
# -----------------------------------------------------------------------------

# A number in plain decimal, as validateTime() and validateDose() write one
# that was typed in scientific notation or arrived as a number.  The digits
# and trim are validateTime()'s from before: as.character(1e5) is "1e+05".
plainDecimal <- function(x) {
  format(x, scientific = FALSE, trim = TRUE, digits = 15)
}

# The entry with the white space and quotation marks around it removed.  The
# white space is JavaScript's \s, which takes in the no-break space a
# spreadsheet paste can carry, so that the grid's trimEntry() agrees.
# Written with \x{} escapes, and (*UTF) to read them, so that the pattern is
# the same in any locale.
ENTRY_PADDING <- paste0(
  "[\\s\\x{00A0}\\x{1680}\\x{2000}-\\x{200A}\\x{2028}\\x{2029}\\x{202F}",
  "\\x{205F}\\x{3000}\\x{FEFF}'\"`]"
)
trimEntry <- function(x) {
  gsub(paste0("(*UTF)^", ENTRY_PADDING, "+|", ENTRY_PADDING, "+$"), "", enc2utf8(x), perl = TRUE)
}

# A trimmed entry that is one non-negative number in an accepted form (see
# the header), as the number to store; NA for anything else.
readEntryNumber <- function(x) {
  x <- sub("^\\+", "", x)
  ok <- grepl(
    "^(([0-9]+|[0-9]{1,3}(,[0-9]{3})+)(\\.[0-9]*)?|\\.[0-9]+)([eE][+-]?[0-9]+)?$",
    x, perl = TRUE
  )
  if (!ok) return(NA_character_)
  x <- gsub(",", "", x, fixed = TRUE)
  if (!grepl("[eE]", x)) return(x)
  value <- as.numeric(x)
  if (!is.finite(value)) return(NA_character_)
  plainDecimal(value)
}

# The entry as list(text = ) a single trimmed string ("" when blank), or as
# list(done = ) the result itself when the entry settles it: TRUE or FALSE,
# and a negative or infinite number, are unreadable.  A number arriving as a
# number (a numeric grid column) is written out in plain decimal.
entryString <- function(x) {
  # Not one value (a forged input; "length = 0 in coercion to logical(1)"
  # ended the session: Carbon's second UI audit, 2026-11-15, F4)
  if (!is.null(x) && (length(x) != 1 || is.list(x))) return(list(done = ""))
  if (is.null(x) || is.na(x) || is.nan(x)) return(list(text = ""))
  if (is.factor(x)) x <- as.character(x)
  if (is.logical(x)) return(list(done = ""))  # TRUE or FALSE is not a number
  if (is.numeric(x)) {
    if (!is.finite(x) || x < 0) return(list(done = ""))
    return(list(text = plainDecimal(x)))
  }
  list(text = trimEntry(as.character(x)))
}

# TRUE for an entry that is blank: NULL, NA, or nothing but white space and
# quotation marks.  validateTime() and validateDose() make it "0"; a dialog
# that must not take a cell the grid has cleared for 0 tests for it first.
isBlankEntry <- function(x) {
  if (is.null(x) || length(x) == 0) return(TRUE)
  if (is.na(x)) return(TRUE)
  is.character(x) && !nzchar(trimEntry(x)) ||
    is.factor(x) && !nzchar(trimEntry(as.character(x)))
}

# A dialog's text box checked by `validate` (validateTime(), validateDose()).
# A value no text box sends, a vector (of length 0 too: Carbon's second UI
# audit, 2026-11-15, F4) or a list, which a forged input can be, is
# unreadable (""), so the dialog says so and stays open: the
# validators stop() on it, and an error in an observer ends the session
# (Carbon's UI audit, 2026-11-14, F6).
validateEntry <- function(x, validate)
{
  if (!is.null(x) && (length(x) != 1 || is.list(x))) return("")
  validate(x)
}

# A whole number held in a double, written exactly, zero-padded to `width`.
#
# sprintf("%.0f", x) cannot be trusted for this: on Windows (R 4.6.1, ucrt)
# it prints 9007199254740991 as 9007199254740992 and 999999999999999 with a
# leading zero, though both doubles are exact and identical() says so.  The
# browser's String() writes them correctly, and validateTime() must give the
# same string as inst/www/grid-funs.js, so the two disagreed at the boundary
# (the local Windows suite, 2026-12-08; Linux prints them correctly, which is
# why CI never saw it).  Splitting the number at a thousand million leaves two
# parts that both fit in an integer, which sprintf("%d") writes exactly on
# every platform: a whole number up to 2^53 - 1 has at most 9007199 of the
# upper part.
wholeNumberString <- function(x, width = 1L)
{
  upper <- floor(x / 1e9)
  lower <- x - upper * 1e9
  out <- if (upper > 0) sprintf("%d%09d", as.integer(upper), as.integer(lower))
         else sprintf("%d", as.integer(lower))
  if (nchar(out) < width) out <- paste0(strrep("0", width - nchar(out)), out)
  out
}

# Validate time: a number in the time unit, or H:MM.  See the header.
validateTime <- function(x)
{
  if (length(x) > 1) {
    stop("validateTime can only accept single items, not vectors.")
  }
  entry <- entryString(x)
  if (!is.null(entry$done)) return(entry$done)
  x <- entry$text
  if (x == "") return("0")

  if (grepl(":", x, fixed = TRUE)) {
    x <- sub("^\\+", "", x)
    if (!grepl("^[0-9]*:[0-9]*$", x)) return("")
    colonPosition <- regexpr(":", x, fixed = TRUE)
    HH <- as.numeric(substr(x, 1, colonPosition - 1))
    if (is.na(HH)) HH <- 0
    MM <- as.numeric(substr(x, colonPosition + 1, nchar(x)))
    if (is.na(MM)) MM <- 0
    # force 80 minutes into 1 hour and 20 minutes
    HH <- HH + floor(MM/60)
    MM <- MM %% 60
    # Past 2^53 the hour count is not exact, and inst/www/grid-funs.js refuses
    # it (String() writes "1e+21"): refused here too, so the two agree.
    if (HH > 2^53 - 1) return("")
    # The hour count is written by wholeNumberString(), not by sprintf("%.0f"),
    # which on Windows misprints a large whole number although the number
    # itself is exact (R 4.6.1, ucrt: 9007199254740991 as ...992, and
    # 999999999999999 with a leading zero), where the browser's String() gets
    # it right, so at the boundary the two disagreed.  MM is 0 to 59.
    out <- paste0(wholeNumberString(HH, width = 2), ":", sprintf("%02d", as.integer(MM)))
    return(if (nchar(out) > MAX_TIME_STRING_LENGTH) "" else out)
  }

  out <- readEntryNumber(x)
  if (is.na(out) || nchar(out) > MAX_TIME_STRING_LENGTH) "" else out
}

# Validate dose: a non-negative number, returned as a character string.  See
# the header.  A dose whose stored string is longer than MAX_TIME_STRING_LENGTH
# is refused, the length restoredDoseTable() holds every Dose cell the grid
# sends to: "1e-35", 37 characters written out, was taken here and by the
# grid and then blanked by the server (Carbon's third UI audit, 2026-11-15,
# M4).
validateDose <- function(x)
{
  if (length(x) > 1 || is.list(x)) {
    stop("validateDose can only accept single items.")
  }
  entry <- entryString(x)
  if (!is.null(entry$done)) return(entry$done)
  x <- entry$text
  if (x == "") return("0")

  out <- readEntryNumber(x)
  if (is.na(out) || as.numeric(out) > MAX_DOSE_VALUE || nchar(out) > MAX_TIME_STRING_LENGTH) "" else out
}
