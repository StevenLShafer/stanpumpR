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
  notPen <- lab$dosage_form != "pen"
  expect_true(all(lab$constraint[notPen] %in% c("integer units", "measured")))
  expect_true(all(nzchar(lab$increment[lab$constraint == "measured"])))
})

# Pens: a dial step and a largest injection read from each label PDF (Shafer, 2026-12-15, relayed by the TDM session:
# "Yes on the pen dose"), one row per device, in the drug's own dose unit; the TDM session's rules of the same day.
test_that("a pen row has its dial step and maximum, and no other row has either", {
  ds <- doseStrengthsTable()
  expect_true(all(c("pen_step", "pen_max") %in% names(ds)))
  pen <- ds[ds$dosage_form == "pen", ]
  expect_gt(nrow(pen), 0)
  other <- ds[ds$dosage_form != "pen", ]
  expect_true(all(other$pen_step == "" & other$pen_max == ""))
  expect_true(all(pen$route == "SC" & pen$status == "label" & nzchar(pen$label_file)))
  expect_true(all(pen$constraint %in% c("pen dial", "fixed-dose pen", "fixed doses of a set")))
  # a set of fixed doses (Ozempic's 0.25 mg or 0.5 mg pen) cannot be a step and a maximum, and says so
  set <- pen[pen$constraint == "fixed doses of a set", ]
  expect_true(all(set$pen_step == "" & set$pen_max == "" & grepl("set of fixed doses", set$note)))
  num <- pen[pen$constraint != "fixed doses of a set", ]
  step <- as.numeric(num$pen_step); top <- as.numeric(num$pen_max)
  expect_false(anyNA(c(step, top)))
  expect_true(all(step > 0 & top >= step))
  # the maximum is reached by whole steps
  expect_true(all(abs(top / step - round(top / step)) < 1e-9))
  # a fixed-dose pen gives one dose: its step is its maximum
  fixed <- num$constraint == "fixed-dose pen"
  expect_true(all(step[fixed] == top[fixed]))
})

test_that("pen steps are in the drug's dose unit, and an insulin's are its literal dial units", {
  ds <- doseStrengthsTable()
  pen <- ds[ds$dosage_form == "pen", ]
  row <- function(product) pen[pen$product == product, ]
  # Apokyn's 0.1 mL dial is 1 mg: the columns are in mg, the drug's dose unit, never mL
  ap <- row("APOKYN pen")
  expect_equal(c(as.numeric(ap$pen_step), as.numeric(ap$pen_max)), c(1, 6))
  expect_match(ap$dose_units, "^mg SC")
  # the U-200 FlexTouch dials in 2 units, not 1 rescaled by its concentration
  tr <- row("Tresiba FlexTouch U-200")
  expect_equal(c(as.numeric(tr$pen_step), as.numeric(tr$pen_max)), c(2, 160))
  expect_equal(c(as.numeric(row("Humulin R U-500 KwikPen")$pen_step), as.numeric(row("Humulin R U-500 KwikPen")$pen_max)), c(5, 300))
  expect_equal(as.numeric(row("Humalog Junior KwikPen")$pen_step), 0.5)
  # every pen of a drug dosed in units gives units; every other pen is dosed in mass
  insulin <- grepl("^insulin", pen$drug)
  expect_true(all(grepl("^U SC", pen$dose_units[insulin])))
  expect_true(all(grepl("^(mg|mcg) SC", pen$dose_units[!insulin])))
})

test_that("a pen row's label is one the label index records", {
  ds <- doseStrengthsTable()
  fl <- utils::read.csv(system.file("extdata", "fdaLabels.csv", package = "stanpumpR"), stringsAsFactors = FALSE,
                        colClasses = "character")
  pen <- ds[ds$dosage_form == "pen", ]
  ok <- vapply(seq_len(nrow(pen)), function(k) any(fl$drug == pen$drug[k] & fl$file == pen$label_file[k]), TRUE)
  expect_true(all(ok), info = paste(pen$drug[!ok], pen$label_file[!ok]))
})

# Devin's review of PR 1344: a pen row cited the first SPL sharing its PDF, which for Humalog was A-S Medication
# Solutions' generic lispro SPL (no Tempo Pen in it) and for Victoza Teva's generic liraglutide.
test_that("a pen row cites the manufacturer's SPL the label index records, never a repackager's or a generic's", {
  ds <- doseStrengthsTable()
  fl <- utils::read.csv(system.file("extdata", "fdaLabels.csv", package = "stanpumpR"), stringsAsFactors = FALSE,
                        colClasses = "character")
  pen <- ds[ds$dosage_form == "pen", ]
  expect_true(all(nzchar(pen$setid) & nzchar(pen$spl_version)))
  for (k in seq_len(nrow(pen))) {
    recorded <- fl$setid[fl$drug == pen$drug[k] & fl$file == pen$label_file[k]]
    recorded <- recorded[nzchar(recorded)]
    if (length(recorded)) expect_equal(pen$setid[k], recorded[1], info = pen$product[k])
  }
  expect_true(all(pen$setid[grepl("^Humalog U-|^Humalog Junior", pen$product)] == "c8ecbd7a-0e22-4fc7-a503-faa58c1b6f3f"))
  expect_true(all(pen$setid[pen$product == "Victoza pen"] == "5a9ef4ea-c76a-4d34-a604-27c5b505f5a4"))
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
