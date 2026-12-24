# Suggest a schedule ignores the Physiology panel.  Steven L. Shafer,
# 2026-12-15: "the physiology do not influence TDM. The measured levels
# reflect the patients physiology. A physician can twiddle the sliders to see
# how physiology affects the prediction. However, the prior is the PK model
# only adjusted for patient covariates", then "physiology sliders", and,
# asked whether Suggest a schedule should ignore them too, "Schedule ignores
# sliders".  The fit already did (bayesUpdate()); the schedule is for the
# patient the levels found, at normal physiology (scheduleDrugs() in
# app_server()), and says so while the panel is off normal.

local_mocked_bindings(outputComments = function(...) {})

test_that("a schedule is the same whatever the Physiology panel says, and says it is not used", {
  oldConfig <- .sprglobals$config
  .sprglobals$config <- DEFAULT_CONFIG
  on.exit(.sprglobals$config <- oldConfig)
  inputs <- list(
    timeUnits = "days", timeMode = "relative", referenceTime = "08:00", maximum = "10080",
    plotWidth = 800, yaxisHeight = 200, plasmaLinetype = "solid", effectsiteLinetype = "blank",
    weight = 70, weightUnit = "1", height = 170, heightUnit = "1", age = 60, ageUnit = "1",
    sex = "male", showThreshold = FALSE, normalization = "none", typical = "Range", logY = FALSE
  )
  text <- function(html) gsub("[[:space:]]+", " ", gsub("<[^>]+>", " ", as.character(html)))
  shiny::testServer(app_server, {
    do.call(session$setInputs, inputs)
    dt <- doseTableInit
    dt[1, ] <- list("vancomycin", "0", "1000", "mg bid")
    dt[2:6, ] <- list("", "", "", "")
    setDoseTable(dt, timeFormat("days", "relative"))
    session$flushReact()

    suggest <- function() {
      session$setInputs(tdmScheduleOpen = sample(1e6, 1), tdmScheduleDrug = "vancomycin")
      session$setInputs(tdmScheduleStart = "1.5", tdmScheduleUnits = "mg bid",
                        tdmScheduleLevels = tdmScheduleLevelIndex(MINS_PER_DAY),
                        tdmScheduleMaintenance = "2",
                        tdmScheduleMetric = "trough", tdmScheduleAfter = "",
                        tdmScheduleTarget = "15", tdmScheduleLower = "10", tdmScheduleUpper = "20",
                        tdmScheduleReachBy = "2.5", tdmScheduleHoldTo = "5",
                        tdmScheduleStep = "250", tdmScheduleMax = "")
      session$setInputs(tdmScheduleSuggest = sample(1e6, 1))
      out <- text(output$tdmScheduleResult$html)
      expect_match(out, "From 1.5: ", fixed = TRUE)
      out
    }
    # The schedule's rows, as the dialog lists them
    rows <- function(result) regmatches(result, gregexpr("From [0-9.]+: [0-9.]+ mg bid", result))[[1]]
    levels <- function(rows, seq) list(rows = rows, tag = "days/relative", seq = seq)

    # With no levels, the model's patient for these covariates; then with a
    # level, the patient it finds
    aPriori <- suggest()
    session$setInputs(bayesTable = levels(list(list("vancomycin", "1.4", "25"),
                                                list("", "", "")), 1))
    session$elapse(3000)
    expect_false(is.null(bayesUpdate()$fits$vancomycin))
    fitted <- suggest()
    expect_false(identical(rows(fitted), rows(aPriori)))
    expect_no_match(fitted, "Physiology panel", fixed = TRUE)
    plotted <- drugs()$vancomycin$wide

    # Renal function halved from time 0: the plot shows it, the schedule does not
    applyPhysiologyInputs(session, physiology_renal = log10(0.5))
    session$flushReact()
    expect_false(physiologyIsNormal(physiology()) && nrow(physiologyEvents()) == 0)
    halved <- drugs()$vancomycin$wide
    late <- function(w) stats::approx(w$Time, w$Plasma, 4 * MINS_PER_DAY)$y
    expect_gt(late(halved), 1.2 * late(plotted))
    off <- suggest()
    expect_identical(rows(off), rows(fitted))
    expect_match(off, TDM_SCHEDULE_PHYSIOLOGY_NOTE, fixed = TRUE)

    # A physiology EVENT at a later time must not reach the schedule either,
    # and not only through its settings: its TIMES would put the event
    # engine's segment boundaries inside the schedule's own simulation, so
    # adding an event would move its predicted concentrations although every
    # setting is normal.  The physiology ribbon wants exactly the opposite --
    # the same event structure, so that its comparison differs from the drawn
    # curve only in physiology -- so the two read different fields of the
    # update: the schedule `normalDrugs`, the fit's own and event-free, and
    # the ribbon `ribbonDrugs` (Devin's review of PR 1392, which found the
    # ribbon's entries being handed to scheduleDrugs()).
    # Renal function back to normal at day 3.  It has to DIFFER from what is
    # in force there, or Apply stages no change and records no event: the
    # slider is already at 0.5 from the event at time 0 above.
    applyPhysiologyInputs(session, physiology_renal = 0, time = "3")
    session$flushReact()
    expect_gt(nrow(physiologyEvents()), 0)
    later <- suggest()
    expect_identical(rows(later), rows(fitted))
    expect_match(later, TDM_SCHEDULE_PHYSIOLOGY_NOTE, fixed = TRUE)
    # By its whole name: an entry built through physiologyEventPK() carries
    # the timeline as `physiologyEvents`, and `$physiology` would partially
    # match it
    expect_null(scheduleDrugs()$vancomycin[["physiologyEvents"]])
    expect_null(bayesUpdate()$normalDrugs$vancomycin[["physiologyEvents"]])
    expect_false(is.null(bayesUpdate()[["ribbonDrugs"]]$vancomycin[["physiologyEvents"]]))

    # And with the level removed, the model's patient at normal physiology
    session$setInputs(bayesTable = levels(list(list("", "", "")), 2))
    session$elapse(3000)
    expect_null(bayesUpdate()$fits$vancomycin)
    offPriori <- suggest()
    expect_identical(rows(offPriori), rows(aPriori))
    expect_match(offPriori, TDM_SCHEDULE_PHYSIOLOGY_NOTE, fixed = TRUE)

    # Apply writes the schedule suggested: the panel is not a change of the
    # patient the schedule was computed for
    session$setInputs(tdmScheduleApply = sample(1e6, 1))
    written <- doseTable()
    written <- written[nzchar(written$Drug), ]
    expect_equal(written$Time[2], "1.5")
  })
})
