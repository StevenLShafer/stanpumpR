# inst/extdata/doseStrengths.csv (data-raw/doseStrengths.R): the strengths a patient can be given, by drug and
# route, read from each label's Structured Product Labeling (Shafer, 2026-12-15, for Suggest a schedule).

doseStrengthsTable <- function() {
  path <- system.file("extdata", "doseStrengths.csv", package = "stanpumpR")
  skip_if(!nzchar(path), "doseStrengths.csv not installed")
  utils::read.csv(path, stringsAsFactors = FALSE, colClasses = "character")
}

test_that("doseStrengths.csv has its columns", {
  ds <- doseStrengthsTable()
  expect_true(all(c("drug", "route", "dose_units", "status", "label", "constraint", "dosage_form", "strength",
                    "strength_unit", "per", "basis", "scored", "divisible", "increment", "max_dose", "setid",
                    "label_file", "source", "note") %in% names(ds)))
  expect_true(all(ds$status %in% c("continuous", "label", "label_not_obtained")))
})

test_that("every drug a user can dose has a row for every route its units offer", {
  ds <- doseStrengthsTable()
  dd <- utils::read.csv(system.file("extdata", "drugDefaults_global.csv", package = "stanpumpR"),
                        stringsAsFactors = FALSE, check.names = FALSE)
  dd <- dd[!is.na(dd$Category) & nzchar(trimws(dd$Category)), ]
  routeOf <- function(u) {
    w <- strsplit(trimws(u), "\\s+")[[1]]
    r <- intersect(w, c("PO", "SL", "IM", "IN", "SC", "RA", "TD"))
    if (length(r)) r[1] else "IV"
  }
  missing <- character(0)
  for (i in seq_len(nrow(dd))) {
    units <- trimws(strsplit(dd$Units[i], ",")[[1]])
    units <- units[nzchar(units) & !grepl("target$", units)]
    for (rt in unique(vapply(units, routeOf, ""))) {
      if (!any(ds$drug == dd$Drug[i] & ds$route == rt)) missing <- c(missing, paste(dd$Drug[i], rt))
    }
  }
  expect_equal(missing, character(0))
})

test_that("an intravenous row is continuous and names no strength", {
  ds <- doseStrengthsTable()
  iv <- ds[ds$route == "IV", ]
  expect_true(all(iv$status == "continuous" & iv$constraint == "continuous" & iv$strength == ""))
})

test_that("a label row has a positive strength, a set id, and a liquid its increment", {
  ds <- doseStrengthsTable()
  lab <- ds[ds$status == "label", ]
  values <- suppressWarnings(as.numeric(unlist(strsplit(lab$strength, " \\+ "))))
  expect_false(anyNA(values))
  expect_true(all(values > 0))
  expect_true(all(nzchar(lab$setid)))
  expect_true(all(lab$constraint %in% c("integer units", "measured")))
  expect_true(all(nzchar(lab$increment[lab$constraint == "measured"])))
})

test_that("a route with no product says why", {
  ds <- doseStrengthsTable()
  none <- ds[ds$status == "label_not_obtained", ]
  expect_true(all(nzchar(none$note)))
})

# Devin's review of PR 1331: a kit's part is not a dose of the product unless it holds what the product is dosed in;
# a combination never stands for a single moiety while a single-ingredient product exists; and what a patient is
# given follows the route and presentation, not the liquid form alone.
test_that("Paxlovid offers nirmatrelvir tablets only, never the ritonavir tablet", {
  ds <- doseStrengthsTable()
  pax <- ds[ds$drug == "Paxlovid" & ds$status == "label", ]
  expect_gt(nrow(pax), 0)
  expect_true(all(grepl("NIRMATRELVIR", toupper(pax$substance))))
  expect_false(any(grepl("RITONAVIR", toupper(pax$substance))))
})

test_that("insulin glargine is not offered as Soliqua", {
  ds <- doseStrengthsTable()
  gl <- ds[ds$drug == "insulinGlargine" & ds$status == "label", ]
  expect_gt(nrow(gl), 0)
  expect_false(any(grepl("LIXISENATIDE", toupper(gl$substance))))
})

test_that("a single-use nasal device and an extended-release depot vial are whole units", {
  ds <- doseStrengthsTable()
  esk <- ds[ds$drug == "esketamine" & ds$route == "IN" & ds$status == "label", ]
  expect_gt(nrow(esk), 0)
  expect_true(all(esk$constraint == "integer units"))
  expect_false(any(grepl("oral", esk$label)))
  cab <- ds[ds$drug == "cabotegravir" & ds$route == "IM" & ds$status == "label", ]
  expect_gt(nrow(cab), 0)
  expect_true(all(cab$constraint == "integer units"))
  expect_true(any(grepl("^600 mg per 3 mL", cab$label)))
})

test_that("a multi-dose pen or vial is measured", {
  ds <- doseStrengthsTable()
  gl <- ds[ds$drug == "insulinGlargine" & ds$status == "label", ]
  expect_true(all(gl$constraint == "measured"))
})

# CodeRabbit's review of PR 1331.
test_that("a liquid-filled capsule is a whole unit, and a reconstituted oral suspension is measured", {
  ds <- doseStrengthsTable()
  cap <- ds[grepl("^CAPSULE", ds$dosage_form) & ds$status == "label", ]
  expect_true(all(cap$constraint == "integer units"))
  rec <- ds[grepl("FOR SUSPENSION|FOR SOLUTION", ds$dosage_form) & !grepl("^TABLET", ds$dosage_form) &
              grepl("mL$", ds$per) & ds$route == "PO" & ds$status == "label", ]
  expect_gt(nrow(rec), 0)
  expect_true(all(rec$constraint == "measured"))
})

test_that("no product other than an oral one is called oral", {
  ds <- doseStrengthsTable()
  expect_false(any(grepl("oral", ds$label[ds$route != "PO"])))
})

test_that("regular insulin is regular insulin, not NPH, a premix or U-500", {
  ds <- doseStrengthsTable()
  reg <- ds[ds$drug == "insulinRegular" & ds$route == "SC" & ds$status == "label", ]
  expect_gt(nrow(reg), 0)
  expect_false(any(grepl("70/30|U-500|SUSPENSION", toupper(paste(reg$product, reg$dosage_form)))))
})

test_that("no text field carries a line break or a run of spaces, and nothing failed to download", {
  ds <- doseStrengthsTable()
  txt <- unlist(ds[, c("label", "product", "strength", "substance")])
  expect_false(any(grepl("\\s{2,}|\n", txt)))
  expect_false(any(ds$status == "fetch_failed"))
})
