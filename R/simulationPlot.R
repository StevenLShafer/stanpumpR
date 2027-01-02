# The tallest image renderPlot()'s graphics device draws, in device pixels:
# ragg's when Shiny will use ragg (installed, and shiny.useragg not FALSE),
# else cairo's (MAX_PLOT_DEVICE_PIXELS_RAGG, MAX_PLOT_DEVICE_PIXELS_CAIRO).
maxPlotDevicePixels <- function() {
  ragg <- isTRUE(getOption("shiny.useragg", TRUE)) && requireNamespace("ragg", quietly = TRUE)
  if (ragg) min(MAX_PLOT_DEVICE_PIXELS_RAGG, getOption("ragg.max_dim", MAX_PLOT_DEVICE_PIXELS_RAGG))
  else MAX_PLOT_DEVICE_PIXELS_CAIRO
}

# The unit a drug's panel is plotted in, from its Concentration.Units, as the
# panel's title gives it ("mcg/ml").  Also what the Bayesian Updating panel
# asks a measured concentration to be entered in (R/bayesian-server.R).
plottedUnitText <- function(units, drugs) {
  # Intravenous concentrations are per millilitre; the inhaled gases are a
  # percentage of one atmosphere and MAC equivalents are dimensionless, so
  # neither takes the "/ml" suffix.
  unitText <- paste0(units, "/ml")
  gasRow <- isGasSeries(drugs)
  unitText[gasRow] <- units[gasRow]
  # An osmotic agent is plotted as serum osmolality (drugs_mannitol.R).
  unitText[units == "mOsm"] <- "mOsm/kg"
  # A molar drug (intravenous calcium) is plotted in mmol/L, the change
  # in ionized calcium (drugs_calcium.R).
  unitText[units == "mmol"] <- "mmol/L"
  # Warfarin is plotted as the INR it produces, which has no unit
  # (R/inr.R).
  unitText[units == "INR"] <- "INR"
  # Heparin on bypass is plotted as the activated clotting time it produces,
  # in seconds (R/act.R).
  unitText[units == "ACT"] <- "ACT (s)"
  # A factor concentrate is plotted in IU/dL, % of normal, the patient's own
  # activity included (R/factorBaselines.R).
  unitText[units == "IUdL"] <- "IU/dL"
  # Fibrinogen is plotted in mg/dL, the patient's own included
  unitText[units == "mgdL"] <- "mg/dL"
  # Serum IgG is plotted in g/L, the patient's own included
  unitText[units == "gL"] <- "g/L"
  unitText
}

# Simulation Plot
simulationPlot <- function(
  drugs,
  events,
  drugDefaults,
  eventDefaults,
  xBreaks = c(0:6*10),
  xLabels = c(0:6*10),
  xAxisLabel = "Time (Minutes)",
  xMinimum = NULL,
  xMaximum = NULL,
  plasmaLinetype = "solid",
  effectsiteLinetype = "dashed",
  normalization = c(NORMALIZE_NONE),
  plotMEAC = FALSE,
  plotInteraction = FALSE,
  opioidReceptor = NULL,
  plotCost = FALSE,
  plotEvents = FALSE,
  plotRecovery = FALSE,
  plotMEACOverlay = FALSE,
  plotCompartments = FALSE,
  plotAdaptation = FALSE,
  plotEffect = FALSE,
  targetAttainment = NULL,
  typical = c("Mid"),
  logY = FALSE,
  yAxisHeight = 150,
  width = 800,
  pixelRatio = 1,
  observations = NULL,
  nominal = NULL,
  stopTime = NULL,
  international = FALSE
  )
{
  # Notes on what happens below
  # The time courses for ggplot are held in plotResults
  # "Drug","Time","Y","Site","Wrap","Label"
  # Drug determines the color
  # Y is the value plotted
  # Site determines the linetype
  # Wrap determines the facet that the data will be plotted
  # Label is used for events. Otherwise, it is blank.

  # The following objects are created, and the first three are returned at the end of this function
  # A: plotObject
  # B: plotResults
  # C: allResults
  # D: plotTable
  # E: allEquispace

  outputComments("Entering simulationPlot", level = DEBUG_LEVEL_VERBOSE)

  # The blood gases (gasBloodGasEntries()) are not drawn under normalization:
  # a pH as a percentage of its peak says nothing
  if (!identical(normalization[1], NORMALIZE_NONE) && length(drugs) > 0)
    drugs <- drugs[!isBloodGasSeries(purrr::map_chr(drugs, "drug"))]

  # Nothing to draw: the dose table holds no drug (tableDrugs(),
  # R/drug-pipeline.R), an empty opening table
  if (length(drugs) == 0) return(NULL)

  # Step D1: create plotTable from `drugs`

  plotTable <- as.data.frame(
    cbind(
      purrr::map_chr(drugs, "drug"),
      purrr::map_chr(drugs, "Color"),
      purrr::map_chr(drugs, "Concentration.Units"),
      purrr::map_chr(drugs, \(x) as.character(purrr::pluck(x, "typical"))),
      purrr::map_chr(drugs, \(x) as.character(purrr::pluck(x, "lowerTypical"))),
      purrr::map_chr(drugs, \(x) as.character(purrr::pluck(x, "upperTypical"))),
      purrr::map_chr(drugs, \(x) as.character(purrr::pluck(x, "MEAC"))),
      purrr::map_chr(drugs, \(x) as.character(purrr::pluck(x, "endCe")))
      )
  )

  names(plotTable) <- c("Drug", "drugColor", "Concentration.Units",
                        "typical", "lowerTypical", "upperTypical",
                        "MEAC", "endCe")

  outputComments("plotTable created", level = DEBUG_LEVEL_VERBOSE)

  # Step D1b: set the alternative-model companions aside

  # A companion entry (R/alternativeModels.R: the Schnider propofol or Minto
  # remifentanil model run beside the library's) is drawn as a second line in
  # its PARENT's panel.  plotTable has one row per panel, so the companions
  # come out of it here and are kept for their colours and legend entries;
  # their series take the parent's Wrap at Step C3, and their TCI rates go on
  # the parent's rate panel at Step B4b.  They never reach anything that
  # aggregates over drugs (the MEAC sum, the interaction panel, the recovery
  # overlay), which all read plotTable.
  companionOf <- purrr::map_chr(drugs, \(x) {
    parent <- purrr::pluck(x, "companionOf")
    if (is.null(parent)) NA_character_ else parent
  })
  companions <- data.frame(
    Drug = plotTable$Drug, drugColor = plotTable$drugColor, Parent = companionOf,
    stringsAsFactors = FALSE
  )
  companions <- companions[!is.na(companions$Parent), ]
  plotTable <- plotTable[is.na(companionOf), ]

  # Step C1: create allResults from `drugs`

  allResults <- purrr::map_dfr(drugs, "results")
  # Nothing simulated: said here, before the steps below, which a table of
  # no rows stopped ("replacement has 1 row, data has 0")
  if (nrow(allResults) == 0)
  {
    message("Returning Null, nrow(allResults) == 0")
    return(NULL)
  }

  # Four columns: Drug, Time, Site, Y
  # 8 Sites: Plasma, Effect Site, CpNormCp, CeNormCp, CpNormCe, CeNormCe

  # Step D2: extend plotTable

  plotTable <- plotTable[plotTable$Drug %in% allResults$Drug,]
  # A companion is drawn only beside a parent that is drawn
  companions <- companions[companions$Parent %in% plotTable$Drug &
                           companions$Drug %in% allResults$Drug, ]
  plotTable$typical <- as.numeric(plotTable$typical)
  plotTable$lowerTypical <- as.numeric(plotTable$lowerTypical)
  plotTable$upperTypical <- as.numeric(plotTable$upperTypical)
  plotTable$MEAC  <- as.numeric(plotTable$MEAC)
  plotTable$endCe <- as.numeric(plotTable$endCe)
  plotTable$alpha <- 0.2
  allMax <- purrr::map_dfr(drugs, "max")
  allMax <- allMax[allMax$Drug %in% plotTable$Drug,]

  CROWS <- match(plotTable$Drug, allMax$Drug)
  plotTable$MaxCp <- allMax$Cp[CROWS]
  plotTable$MaxCe <- allMax$Ce[CROWS]
  plotTable$MaxRecovery <- allMax$Recovery[CROWS]

  # Step E1: create allEquispace

  allEquispace  <- purrr::map_dfr(drugs, "equiSpace")
  allEquispace <- allEquispace[allEquispace$Drug %in% plotTable$Drug,]

  # Step C2: check and clean and extend allResults

  # Remove unnecessary rows from allResults and process normalization
  switch(
    normalization,
    "none" = {
      allResults <- allResults[allResults$Site != "CpNormCp" &
                               allResults$Site != "CeNormCp" &
                               allResults$Site != "CpNormCe" &
                               allResults$Site != "CeNormCe",]
    },
    "Peak plasma" = {
      allResults <- allResults[allResults$Site == "CpNormCp" | allResults$Site == "CeNormCp",]
      allResults$Site[allResults$Site == "CpNormCp"] <- "Plasma"
      allResults$Site[allResults$Site == "CeNormCp"] <- "Effect Site"
      plotRecovery <- FALSE
      plotMEAC <- FALSE
      plotMEACOverlay <- FALSE
      plotInteraction <- FALSE
      plotCompartments <- FALSE
      plotAdaptation <- FALSE
      plotEffect <- FALSE
      targetAttainment <- NULL
    },
    "Peak effect site" = {
      allResults <- allResults[allResults$Site == "CpNormCe" | allResults$Site == "CeNormCe",]
      allResults$Site[allResults$Site == "CpNormCe"] <- "Plasma"
      allResults$Site[allResults$Site == "CeNormCe"] <- "Effect Site"
      plotRecovery <- FALSE
      plotMEAC <- FALSE
      plotMEACOverlay <- FALSE
      plotInteraction <- FALSE
      plotCompartments <- FALSE
      plotAdaptation <- FALSE
      plotEffect <- FALSE
      targetAttainment <- NULL
    }
  )

  # The summed toxicity series (lidocaine + MEGX), drawn as a companion in
  # the metabolite's panel against its threshold (R/toxicMetabolites.R).
  # Here, before a blank plasma line removes the parent's plasma rows, and
  # only on the concentration axis.
  toxicSums <- NULL
  if (identical(normalization, "none"))
  {
    toxicSums <- toxicSumSeries(allResults)
    toxicSums$companions <- toxicSums$companions[
      toxicSums$companions$Parent %in% plotTable$Drug, , drop = FALSE]
    if (nrow(toxicSums$companions) > 0)
    {
      keep <- toxicSums$series$Drug %in% toxicSums$companions$Drug
      allResults <- rbind(allResults, toxicSums$series[keep, names(allResults), drop = FALSE])
      companions <- rbind(companions, toxicSums$companions)
    }
  }

  if (!plotRecovery)
    allResults <- allResults[allResults$Site != "Recovery",]

  # The % MEAC overlay and the time until threshold both read against labels
  # at the panel's right-hand edge, so only one is drawn; the app unticks the
  # other when either is ticked (R/meacOverlay.R).
  if (plotRecovery) plotMEACOverlay <- FALSE
  # Nor is a logarithmic axis drawn beside any of them, whose labels and
  # panels are placed on a linear one; the app hides Log Y while they are on
  # (app_ui()) and passes FALSE, and a caller of its own is held to the same
  # rule (Carbon's third UI audit, 2026-11-15, M6)
  # The tolerance and tachyphylaxis panels run from 0 to 100% on a linear
  # axis (R/pdAdaptation.R), so they turn it off too, as do the % effect
  # panels (R/pdEffect.R)
  if (plotRecovery || plotMEACOverlay || plotEvents || plotInteraction || plotAdaptation ||
      plotEffect) logY <- FALSE

  # Step D3: extend plotTable

  # The blood gases (gasBloodGasEntries()) have lines of their own, drawn
  # whatever the plasma and effect-site line types: the end-tidal carbon
  # dioxide is not a plasma concentration, and with the default blank plasma
  # line it would not be drawn at all.  The pH and the saturation are one
  # line each.
  bloodGasRow <- isBloodGasSeries(allResults$Drug)
  if (any(bloodGasRow)) {
    # the ventilation panel's two lines (VENTILATION_SITES)
    ventRow <- allResults$Drug == GAS_BLOOD_GAS_SERIES[["ventilation"]]
    allResults$Site[ventRow & allResults$Site == "Plasma"] <- VENTILATION_SITES[["set"]]
    allResults$Site[ventRow & allResults$Site == "Effect Site"] <- VENTILATION_SITES[["delivered"]]
    co2Row <- allResults$Drug == GAS_BLOOD_GAS_SERIES[["carbonDioxide"]]
    allResults <- allResults[!(bloodGasRow & !co2Row & allResults$Site == "Plasma"), ]
    bloodGasRow <- isBloodGasSeries(allResults$Drug)
    co2Row <- allResults$Drug == GAS_BLOOD_GAS_SERIES[["carbonDioxide"]]
    allResults$Site[co2Row & allResults$Site == "Plasma"] <- BLOOD_GAS_SITES[["endTidal"]]
    allResults$Site[co2Row & allResults$Site == "Effect Site"] <- BLOOD_GAS_SITES[["arterial"]]
    allResults$Site[bloodGasRow & !co2Row & allResults$Site == "Effect Site"] <-
      BLOOD_GAS_SITES[["single"]]
  }

  # Oxygen's two lines likewise (OXYGEN_SITES): with the default blank plasma
  # line only the arterial tension was drawn, which on oxygen with the 10%
  # shunt reads about 62% and looked like the lungs' gas.
  # Since 2026-12-04 the panel draws the inspired oxygen alone (Shafer: "just
  # inspired"): its plasma and effect-site rows, the end-tidal oxygen, are
  # not drawn.
  oxygenRow <- allResults$Drug == "oxygen"
  if (any(oxygenRow) && normalization == NORMALIZE_NONE &&
      any(oxygenRow & allResults$Site == OXYGEN_SITES[["inspired"]]))
    allResults <- allResults[!(oxygenRow & allResults$Site %in% c("Plasma", "Effect Site")), ]

  if (plasmaLinetype == "blank")
  {
    #   cat ("removing plasma concentrations\n")
    # Hiding the plasma line must not hide a drug entirely.
    #
    # A drug with no effect site -- a prodrug such as codeine or tramadol, or
    # one whose potency has not been supplied yet -- carries NA in its
    # effect-site column, and those rows are dropped further down.  Removing
    # its plasma rows here as well would leave it with nothing at all to
    # draw: an empty panel with axes and a typical-range band and no curve.
    # Since the default setting is a blank plasma line, that is what such a
    # drug looked like out of the box.
    #
    # So plasma is removed only from the drugs that have an effect site to
    # show instead.  Note the NA test: the effect-site rows still exist at
    # this point and are dropped later, so their mere presence does not mean
    # the drug has anything to plot.
    # The exception applies only when the effect site is actually being
    # shown.  Blanking BOTH lines is a deliberate request for an empty plot,
    # and forcing plasma back on there would override an explicit choice
    # rather than rescue an accidental one.
    withEffectSite <- if (effectsiteLinetype == "blank") {
      unique(allResults$Drug)
    } else {
      unique(
        allResults$Drug[allResults$Site == "Effect Site" & !is.na(allResults$Y)]
      )
    }
    allResults <- allResults[
      allResults$Site != "Plasma" | !(allResults$Drug %in% withEffectSite),
    ]
    if (any(allResults$Site == "Plasma"))
    {
      # Whatever plasma survived is the only curve those drugs have, so it is
      # drawn rather than blanked, and keeps its own legend entry.
      plasmaLinetype <- "solid"
    } else {
      plasmaLinetype <- NULL
      plotTable$MaxCp <- 0
    }
  }
  if (effectsiteLinetype == "blank")
  {
    allResults <- allResults[allResults$Site != "Effect Site",]
    effectsiteLinetype <- NULL
    plotTable$MaxCe <- 0
  }

  # Both series can be blanked, which is a legitimate request for an empty
  # plot.  Nothing then survives the two filters above, and the assignments
  # below cannot write a length-one value into a zero-row data frame.
  #
  # The zero-row guard at Step C1 cannot catch this: it runs before the
  # linetype filters, when the rows still exist.  Pre-existing rather than new
  # -- master errors here identically -- but nothing exercised the path until
  # a drug appeared that has only one of the two series.
  #
  # Same answer as that earlier guard: nothing to plot is NULL, which
  # output$PlotSimulation already handles.
  if (nrow(allResults) == 0)
  {
    message("Returning Null, both linetypes blank")
    return(NULL)
  }

  allResults$Wrap <- ""
  allResults$Label <- ""

  # The breaks, and everything plotted, are in minutes; xLabels and
  # xAxisLabel say what they are in the display unit (utils-time-display.R).
  # The axis runs to xMaximum, the length of the simulation, rather than to
  # the last break: a tick step need not divide Max time, and 365 days ticked
  # every 30 days would otherwise stop at day 360.  Without xMaximum the last
  # break is the end, as it always was.  Likewise it starts at xMinimum (Min
  # time), which need not be a break, and without it at the first break.
  minimum <- if (is.null(xMinimum)) min(xBreaks) else xMinimum
  maximum <- if (is.null(xMaximum)) max(xBreaks) else xMaximum
  plotTable$xmin <- minimum
  plotTable$xmax <- maximum

  addPlots <- plotMEAC + plotInteraction + plotCost + plotEvents +
    (if (!is.null(opioidReceptor)) 3L else 0L)   # occupancy, ventilatory, analgesia

  # Step D4: finish plotTable apart from extensions below

  # The panel title.  "MAC" is the series' internal name; what is plotted is
  # the alveolar concentration as a multiple of the (age-adjusted) MAC, which
  # changes through the case while MAC itself does not, so the panel says so.
  panelName <- plotTable$Drug
  panelName[panelName == "MAC"] <- "MAC equivalents"
  # The blood gases (gasBloodGasEntries())
  bloodGas <- isBloodGasSeries(panelName)
  panelName[bloodGas] <- GAS_BLOOD_GAS_TITLES[panelName[bloodGas]]
  # The oxygen panel draws the inspired oxygen alone (OXYGEN_SITES), except
  # under normalization, which keeps its end-tidal line
  if (normalization == NORMALIZE_NONE)
    panelName[panelName == "oxygen" &
              plotTable$Drug %in% allResults$Drug[allResults$Site == OXYGEN_SITES[["inspired"]]]] <-
      GAS_OXYGEN_PANEL_TITLE
  # Each drug panel's concentration unit, for the compartment panels below
  panelUnits <- NULL
  # The strips of the inhaled agents' panels, by facet value: the agent, its
  # unit and the compartment drawn ("Sevoflurane %" over "(VRG and Brain)";
  # Shafer, 2027-01-02, R/gasDrugEntries.R).  The facet values themselves are as they
  # were, since the hover and the click read them.
  gasEffectSite <- gasEffectSiteShown(drugs)
  gasStrips <- character(0)

  switch(
    normalization,
    "none" = {
      unitText <- plottedUnitText(plotTable$Concentration.Units, plotTable$Drug)
      panelUnits <- stats::setNames(unitText, plotTable$Drug)
      plotTable$Wrap <- paste0(panelName, "\n(", unitText, ")")
      gasStrips <- gasPanelStrips(plotTable$Drug, plotTable$Wrap, unitText, allResults, gasEffectSite)
      plotTable$ymin <- plotTable$lowerTypical
      plotTable$ymax <- plotTable$upperTypical
      plotTable$y    <- plotTable$typical
    },
    "Peak plasma" = {
      plotTable$Wrap <- paste0(
                          panelName,
                          "\n(% Peak Cp)")
      plotTable$ymin <- 0
      plotTable$ymax <- 0
      plotTable$y    <- 0
    },
    "Peak effect site" = {
      plotTable$Wrap <- paste0(
                          panelName,
                          "\n(% Peak Ce)")
      plotTable$ymin <- 0
      plotTable$ymax <- 0
      plotTable$y    <- 0
    }
  )

  # Step C3: finish allResults

  # Each series goes on its own drug's panel; a companion's on its parent's.
  panelOf <- allResults$Drug
  isCompanion <- panelOf %in% companions$Drug
  panelOf[isCompanion] <- companions$Parent[match(panelOf[isCompanion], companions$Drug)]
  allResults$Wrap <- plotTable$Wrap[match(panelOf, plotTable$Drug)]
  # A companion whose parent is not drawn has no panel to go on
  allResults <- allResults[!is.na(allResults$Wrap), ]

  # Step B1: create plotResults

  plotResults <- allResults[,c("Drug","Time","Y","Site","Wrap","Label")]

  # Step B2 and D5: add MEAC and Interaction

  # Each opioid's % MEAC is also what the overlay at Step A8 draws.
  resultsMEAC <- NULL
  if (plotMEAC | plotInteraction | plotMEACOverlay)
  {
    # Both panels are read on one set of times dense enough to keep each
    # drug's peaks; see R/derivedSeries.R.
    opioids <- plotTable$Drug[!is.na(plotTable$MEAC) & plotTable$MEAC > 0]
    entryOf <- function(drug) purrr::detect(drugs, \(x) identical(x$drug, drug))
    derivedDrugs <- intersect(c(opioids, "propofol"), plotTable$Drug)
    # ... to where the simulation ended: the hypoxia stop, if there is one,
    # past which a derived panel would repeat each drug's last value (Devin's
    # review of PR 1126)
    derivedEnd <- if (!is.null(stopTime) && is.finite(stopTime)) min(maximum, stopTime) else maximum
    derivedTimes <- derivedSeriesTimes(lapply(derivedDrugs, entryOf), derivedEnd)

    # Each opioid as a percentage of its MEAC, and their sum
    resultsMEAC <- purrr::map_dfr(opioids, function(drug) {
      MEAC <- plotTable$MEAC[plotTable$Drug == drug][1]
      data.frame(
        Drug = drug,
        Time = derivedTimes,
        Y = derivedEffectSite(entryOf(drug), derivedTimes) / MEAC * 100,
        Site = "Effect Site",
        Wrap = PLOT_NAME_MEAC,
        Label = ""
      )
    })
    totalMEAC <- data.frame(
      Drug = "total opioid",
      Time = derivedTimes,
      Y = if (length(opioids) > 0) {
        rowSums(matrix(resultsMEAC$Y, nrow = length(derivedTimes)))
      } else {
        rep(0, length(derivedTimes))
      },
      Site = "Effect Site",
      Wrap = PLOT_NAME_MEAC,
      Label = ""
      )
    # MEAC plot
    if (length(opioids) > 0 & plotMEAC)
    {
      # Add data for plot
      plotResults <- rbind(plotResults, resultsMEAC[, names(plotResults)])

      # Add plot to plotTable
      newplotTable <- plotTable[1,]
      newplotTable$Drug <- "total opioid"
      newplotTable$drugColor <- "black"
      newplotTable$Concentration.Units <- "%"
      newplotTable$y <- 120
      newplotTable$ymin <- 80
      newplotTable$ymax <- 200
      newplotTable$Wrap <- PLOT_NAME_MEAC
      newplotTable$endCe <- 0
      # don't care about MEAC, maxCp, or maxCe
      # The row is a copy of the FIRST drug's, and the band is computed from
      # typical later (bands$midLow is typical * 0.95), so a row left as it was
      # copied carries that drug's band into a panel that has none.  The band
      # is drawn in the panel's own colour and may not be visible, but it still
      # sets the panel's scale.  The TCI rate panels below already clear it.
      newplotTable$typical <- 0
      newplotTable$lowerTypical <- 0
      newplotTable$upperTypical <- 0
      plotTable <- rbind(plotTable, newplotTable)

      if (length(opioids) > 1)
      {
        # Add in the total MEAC
        plotResults <- rbind(plotResults, totalMEAC)
      }
    }

    # Step B3 and D6: add Interaction

    if (length(opioids) > 0 & "propofol" %in% plotTable$Drug & plotInteraction)
    {
      Time <- derivedTimes
      # The surface takes propofol in mcg/mL and the opioid as
      # remifentanil-equivalent ng/mL, not % MEAC (R/modelInteraction.R),
      # whatever units the Drug Library shows either drug in
      unitsOf <- function(drug) drugDefaults$Concentration.Units[drugDefaults$Drug == drug][1]
      PropCe <- derivedEffectSite(entryOf("propofol"), derivedTimes) * mcgPerMlScale(unitsOf("propofol"))
      remifentanilMEAC <- suppressWarnings(as.numeric(
        drugDefaults$MEAC[drugDefaults$Drug == "remifentanil"][1])) *
        mcgPerMlScale(unitsOf("remifentanil")) * 1000
      x <- modelInteraction(PropCe,
                            remifentanilEquivalent(totalMEAC$Y, remifentanilMEAC))
      resultsInteraction <- data.frame(
        Drug = PLOT_NAME_INTERACTION,
        Time = Time,
        Y = x$pNR,
        Site = "Effect Site",
        Wrap = PLOT_NAME_INTERACTION,
        Label = ""
        )

      # Add data for plot
      plotResults <- rbind(plotResults, resultsInteraction)

      #Add plot to plotTable
      newplotTable <- plotTable[1,]
      newplotTable$Drug <- PLOT_NAME_INTERACTION
      newplotTable$drugColor <- "blue"
      newplotTable$Concentration.Units <- ""
      newplotTable$y <- 0
      newplotTable$ymin <- 0
      newplotTable$ymax <- 0
      newplotTable$Wrap <- PLOT_NAME_INTERACTION
      # The row is a copy of the FIRST drug's, so every field the band is
      # computed from has to be cleared: bands$midLow is typical * 0.95, so a
      # row left at propofol's typical of 3 is given a band from 2.85 to 3.15.
      # It is drawn in white and cannot be seen, but it still sets the panel's
      # scale, which is how a probability panel came to run from 0 to 3.
      newplotTable$typical <- 0
      newplotTable$lowerTypical <- 0
      newplotTable$upperTypical <- 0
      plotTable <- rbind(plotTable, newplotTable)

      # Add in propofol data.  Exact name, not x$pNRprop: that reads as a
      # partial match on $, which silently resolves to pNRpropofol today but
      # would resolve ambiguously (or warn) if modelInteraction() ever grew a
      # second field with that prefix.
      if (min(x$pNRpropofol) < 1)
      {
        resultsInteractionPropofol <- data.frame(
          Drug = "propofol",
          Time = Time,
          Y = x$pNRpropofol,
          Site = "Effect Site",
          Wrap = PLOT_NAME_INTERACTION,
          Label = ""
          )
        plotResults <- rbind(plotResults, resultsInteractionPropofol)
      }

      # Add in opioid data
      if (min(x$pNRopioid) < 1)
      {
        resultsInteractionOpioid <- data.frame(
          Drug = "All Opioid",
          Time = Time,
          Y = x$pNRopioid,
          Site = "Effect Site",
          Wrap = PLOT_NAME_INTERACTION,
          Label = ""
        )
        plotResults <- rbind(plotResults, resultsInteractionOpioid)

        # Add plot to plotTable
        newplotTable <- plotTable[1,]
        newplotTable$Drug <- "Total Opioid"
        newplotTable$drugColor <- "red"
        newplotTable$Concentration.Units <- ""
        newplotTable$y <- 0
        newplotTable$ymin <- 0
        newplotTable$ymax <- 0
        newplotTable$Wrap <- PLOT_NAME_INTERACTION
        newplotTable$typical <- 0
        newplotTable$lowerTypical <- 0
        newplotTable$upperTypical <- 0
        plotTable <- rbind(plotTable, newplotTable)
      }
    }
  }

  # Buprenorphine / opioid-receptor interaction panels
  # (R/opioidReceptorInteraction.R): one physical occupancy, drawn as occupancy,
  # ventilatory depression and analgesia (MEAC-equivalents).
  if (!is.null(opioidReceptor))
  {
    orT <- opioidReceptor$Time
    orSeries <- function(drug, y, wrap)
      data.frame(Drug = drug, Time = orT, Y = y, Site = "Effect Site",
                 Wrap = wrap, Label = "")
    orPanelRow <- function(drug, color, units, wrap) {
      np <- plotTable[1, ]
      np$Drug <- drug; np$drugColor <- color; np$Concentration.Units <- units
      np$y <- 0; np$ymin <- 0; np$ymax <- 0; np$Wrap <- wrap; np$endCe <- 0
      np$typical <- 0; np$lowerTypical <- 0; np$upperTypical <- 0
      np
    }
    # Occupancy panel: one line per ligand (physical occupancy, %) + free.  The
    # ligand lines reuse the drug names so they inherit each drug's colour.
    for (i in seq_along(opioidReceptor$ligands))
      plotResults <- rbind(plotResults, orSeries(opioidReceptor$ligands[i],
                           opioidReceptor$rho[, i] * 100, PLOT_NAME_OCCUPANCY))
    plotResults <- rbind(plotResults, orSeries(OR_FREE_LABEL,
                         opioidReceptor$rho0 * 100, PLOT_NAME_OCCUPANCY))
    plotTable <- rbind(plotTable, orPanelRow(OR_FREE_LABEL, "grey70", "%", PLOT_NAME_OCCUPANCY))

    # Ventilatory depression panel (% of baseline ventilation lost)
    plotResults <- rbind(plotResults, orSeries(PLOT_NAME_RESP,
                         opioidReceptor$ventilation * 100, PLOT_NAME_RESP))
    plotTable <- rbind(plotTable, orPanelRow(PLOT_NAME_RESP, "firebrick", "%", PLOT_NAME_RESP))

    # Analgesia panel (MEAC-equivalents): total, plus the available-drive odds
    # (the full-agonist-only drive that is getting through the blockade)
    plotResults <- rbind(plotResults, orSeries(PLOT_NAME_ANALGESIA,
                         opioidReceptor$analgesia, PLOT_NAME_ANALGESIA))
    plotTable <- rbind(plotTable, orPanelRow(PLOT_NAME_ANALGESIA, "darkgreen", "MEAC", PLOT_NAME_ANALGESIA))
    if (any(opioidReceptor$availableDrive > 1e-6)) {
      plotResults <- rbind(plotResults, orSeries("available drive",
                           opioidReceptor$availableDrive, PLOT_NAME_ANALGESIA))
      plotTable <- rbind(plotTable, orPanelRow("available drive", "orange", "MEAC", PLOT_NAME_ANALGESIA))
    }
  }

  # Step B4 and D7: add Events

  if (plotEvents)
  {
    if (nrow(events) == 0)
    {
      resultsEvents <- data.frame(
        Drug = PLOT_NAME_EVENTS,
        Time = 0,
        Y = 0.875,
        Site = PLOT_ID_EVENTS,
        Wrap = PLOT_NAME_EVENTS,
        Label = ""
      )
    } else {
      resultsEvents <- data.frame(
        Drug = PLOT_NAME_EVENTS,
        Time = events$Time,
        # (eventLabelY(), which the hover reads too: physiologyEventHover())
        Y = eventLabelY(nrow(events)),
        Site = PLOT_ID_EVENTS,
        Wrap = PLOT_NAME_EVENTS,
        Label = events$Event
      )
    }

    # Add data for plot
    plotResults <- rbind(plotResults, resultsEvents)

    # Add Plot to PlotTable

    newplotTable <- plotTable[1,]
    newplotTable$Drug <- PLOT_ID_EVENTS
    newplotTable$drugColor <- "white"
    newplotTable$Concentration.Units <- ""
    newplotTable$y <- 0
    newplotTable$ymin <- 0
    newplotTable$ymax <- 1
    newplotTable$Wrap <- PLOT_NAME_EVENTS
    newplotTable$alpha <- 1
    newplotTable$endCe <- 0
    # As for the interaction panel above: left at the first drug's typical the
    # Events panel ran from 0 to 3.15, and the four rows of event labels
    # (eventLabelY(), 0.875 down to 0.125) were squeezed into its bottom third,
    # where they overlapped one another.
    newplotTable$typical <- 0
    newplotTable$lowerTypical <- 0
    newplotTable$upperTypical <- 0
    plotTable <- rbind(plotTable, newplotTable)

  }

  # Step B4b and D7b: add the TCI infusion-rate panels

  # One panel per drug under target-controlled infusion, directly below that
  # drug's concentration panel, showing the pump rate the controller ran
  # (tci.R).
  # The series is named "<drug> TCI" so that it can take the drug's colour
  # without colliding with the concentration series; the loading dose is
  # written on the panel as a number rather than drawn, since its rate would
  # flatten the rest of the panel to zero.
  # A companion's pump (the same targets run on the Schnider or Minto model;
  # R/alternativeModels.R) is a second line on the parent's rate panel, in the
  # companion's colour, with its loading dose written below the parent's and
  # named for the model.
  tciRates   <- purrr::map_dfr(drugs, \(x) purrr::pluck(x, "tci", "rates"))
  tciBoluses <- purrr::map_dfr(drugs, \(x) purrr::pluck(x, "tci", "boluses"))
  modelLabel <- purrr::map_chr(drugs, \(x) {
    label <- purrr::pluck(x, "modelLabel")
    if (is.null(label)) "" else label
  })
  names(modelLabel) <- purrr::map_chr(drugs, "drug")
  tciLabels  <- NULL
  if (nrow(tciRates) > 0)
  {
    tciPanel <- tciRates$Drug
    isCompanion <- tciPanel %in% companions$Drug
    tciPanel[isCompanion] <- companions$Parent[match(tciPanel[isCompanion], companions$Drug)]
    keep <- tciPanel %in% plotTable$Drug
    tciRates <- tciRates[keep, ]
    tciPanel <- tciPanel[keep]
    for (drug in unique(tciPanel))
    {
      # The panel's series: the library's own pump first, then its companions'
      series <- unique(tciRates$Drug[tciPanel == drug])
      series <- c(intersect(drug, series), setdiff(series, drug))
      units <- tciRates$Units[tciPanel == drug][1]
      wrap <- paste0(drug, " TCI
(", units, ")")
      top <- 0
      for (s in series)
      {
        r <- tciRates[tciRates$Drug == s, ]
        r <- r[order(r$Time), ]
        # A loading interval is drawn at the rate that follows it; the number
        # on the panel says what was given.
        for (k in rev(which(r$Bolus))) r$Rate[k] <- if (k < nrow(r)) r$Rate[k + 1] else 0
        # Hold the last rate out to the end of the plot.
        r <- rbind(r, r[nrow(r), ])
        # ... or to the hypoxia stop, where the simulation ended (CodeRabbit
        # on PR 1126)
        r$Time[nrow(r)] <- if (!is.null(stopTime) && is.finite(stopTime)) min(maximum, stopTime) else maximum
        top <- max(top, r$Rate)

        plotResults <- rbind(plotResults, data.frame(
          Drug = paste(s, "TCI"), Time = r$Time, Y = r$Rate, Site = "Rate", Wrap = wrap, Label = ""
        ))
      }

      name <- paste(drug, "TCI")
      newplotTable <- plotTable[plotTable$Drug == drug, ][1, ]
      newplotTable$Drug <- name
      newplotTable$Concentration.Units <- units
      newplotTable$typical <- 0
      newplotTable$lowerTypical <- 0
      newplotTable$upperTypical <- 0
      newplotTable$y <- 0
      newplotTable$ymin <- 0
      newplotTable$ymax <- 0
      newplotTable$Wrap <- wrap
      newplotTable$endCe <- 0
      newplotTable$MaxRecovery <- 0
      plotTable <- rbind(plotTable, newplotTable)

      if (top == 0) top <- 1
      for (j in seq_along(series))
      {
        s <- series[j]
        b <- tciBoluses[tciBoluses$Drug == s, ]
        if (nrow(b) == 0) next
        label <- paste(signif(b$Amount, 3), b$Units)
        if (s != drug && nzchar(modelLabel[[s]])) label <- paste0(label, " (", modelLabel[[s]], ")")
        tciLabels <- rbind(tciLabels, data.frame(
          Drug = paste(s, "TCI"),
          Time = b$Time,
          y = top,
          Label = label,
          Wrap = wrap,
          # Each further series' label one label-height below the one before
          vjust = 1 + 1.15 * (j - 1)
        ))
      }
    }
  }

  # Step B4c and D7c: add the compartment panels

  # With "Peripheral compartments" ticked (R/compartments.R), one panel per
  # compartment directly under the drug's own panel, which is V1: V2 and V3
  # (or an inhaled agent's muscle and fat groups, GAS_COMPARTMENTS) in the
  # drug's concentration unit, then the depot of an absorbed dose as an amount.
  # Each series is named "<drug> <compartment>" so that it takes the drug's
  # colour without joining its legend entry, as the TCI rate series do.
  # Not under normalization, which has no peak to scale a compartment by
  # (Step C2 turns it off).
  if (plotCompartments && !is.null(panelUnits))
  {
    for (drug in as.character(plotTable$Drug[plotTable$Drug %in% names(panelUnits)]))
    {
      entry <- purrr::detect(drugs, \(x) identical(x$drug, drug))
      cm <- entry$compartments
      if (is.null(cm) || nrow(cm) == 0) next
      for (comp in intersect(COMPARTMENT_PANELS, names(cm)))
      {
        units <- if (comp == "Depot") {
          depotUnits(entry$Concentration.Units)$units
        } else {
          panelUnits[[drug]]
        }
        if (is.null(units)) next
        name <- paste(drug, comp)
        wrap <- paste0(name, "\n(", units, ")")
        # An inhaled agent's muscle or fat panel says the agent, as its own
        # panel does ("Sevoflurane %" over "(Muscle)")
        if (isGasDrug(drug) && comp %in% GAS_COMPARTMENTS)
          gasStrips[[wrap]] <- gasCompartmentStrip(drug, units, comp)
        keep <- cm$Time <= maximum
        plotResults <- rbind(plotResults, data.frame(
          Drug = name, Time = cm$Time[keep], Y = pmax(cm[[comp]][keep], 0),
          Site = "Compartment", Wrap = wrap, Label = ""
        ))

        newplotTable <- plotTable[plotTable$Drug == drug, ][1, ]
        newplotTable$Drug <- name
        newplotTable$Concentration.Units <- units
        newplotTable$typical <- 0
        newplotTable$lowerTypical <- 0
        newplotTable$upperTypical <- 0
        newplotTable$y <- 0
        newplotTable$ymin <- 0
        newplotTable$ymax <- 0
        newplotTable$MEAC <- 0
        newplotTable$Wrap <- wrap
        newplotTable$endCe <- 0
        newplotTable$MaxRecovery <- 0
        plotTable <- rbind(plotTable, newplotTable)
      }
    }
  }

  # Step B4d and D7d: add the tolerance and tachyphylaxis panels

  # With "Tolerance and tachyphylaxis" ticked (R/pdAdaptation.R), each drug
  # with an applied adaptation row gets a panel directly under its own (and
  # its compartments), "<drug> tachyphylaxis" or "<drug> tolerance": the share
  # of the naive potency (or effect) left, from 100% down.  Read off the drug's own
  # simulated concentrations, so nothing is simulated again.  Not under
  # normalization (Step C2 turns it off).
  if (plotAdaptation && !is.null(panelUnits))
  {
    for (drug in as.character(plotTable$Drug[plotTable$Drug %in% names(panelUnits)]))
    {
      row <- pdAdaptationRow(drug, drugDefaults = drugDefaults)
      if (is.null(row)) next
      entry <- purrr::detect(drugs, \(x) identical(x$drug, drug))
      series <- pdAdaptationSeries(entry, row)
      if (is.null(series)) next
      series <- series[series$Time <= maximum, ]
      name <- pdAdaptationName(drug, row)
      units <- pdAdaptationUnits(row)
      wrap <- paste0(name, "\n(", units, ")")
      plotResults <- rbind(plotResults, data.frame(
        Drug = name, Time = series$Time, Y = series$Y,
        Site = "Compartment", Wrap = wrap, Label = ""
      ))
      newplotTable <- plotTable[plotTable$Drug == drug, ][1, ]
      newplotTable$Drug <- name
      newplotTable$Concentration.Units <- units
      newplotTable$typical <- 0
      newplotTable$lowerTypical <- 0
      newplotTable$upperTypical <- 0
      newplotTable$y <- 0
      newplotTable$ymin <- 0
      newplotTable$ymax <- 0
      newplotTable$MEAC <- 0
      newplotTable$Wrap <- wrap
      newplotTable$endCe <- 0
      newplotTable$MaxRecovery <- 0
      newplotTable$MaxCp <- 100
      newplotTable$MaxCe <- 100
      plotTable <- rbind(plotTable, newplotTable)
    }
  }

  # Step B4e and D7e: add the % effect panels

  # With "% effect" ticked (R/pdEffect.R), each drug with a drawn % effect
  # row gets a panel per endpoint directly under its own (and its
  # compartments and its tolerance panel), "<drug> <endpoint>", in % of
  # maximal effect, 0 to 100%.  Read off the drug's own simulated
  # concentrations, so nothing is simulated again.  Not under normalization
  # (Step C2 turns it off).
  if (plotEffect && !is.null(panelUnits))
  {
    for (drug in as.character(plotTable$Drug[plotTable$Drug %in% names(panelUnits)]))
    {
      rows <- pdEffectRows(drug)
      if (nrow(rows) == 0) next
      entry <- purrr::detect(drugs, \(x) identical(x$drug, drug))
      for (k in seq_len(nrow(rows)))
      {
        row <- rows[k, , drop = FALSE]
        series <- pdEffectSeries(entry, row)
        if (is.null(series)) next
        series <- series[series$Time <= maximum, ]
        name <- pdEffectName(drug, row)
        wrap <- paste0(name, "\n(", PD_EFFECT_UNITS, ")")
        plotResults <- rbind(plotResults, data.frame(
          Drug = name, Time = series$Time, Y = series$Y,
          Site = "Compartment", Wrap = wrap, Label = ""
        ))
        newplotTable <- plotTable[plotTable$Drug == drug, ][1, ]
        newplotTable$Drug <- name
        newplotTable$Concentration.Units <- PD_EFFECT_UNITS
        newplotTable$typical <- 0
        newplotTable$lowerTypical <- 0
        newplotTable$upperTypical <- 0
        newplotTable$y <- 0
        newplotTable$ymin <- 0
        newplotTable$ymax <- 0
        newplotTable$MEAC <- 0
        newplotTable$Wrap <- wrap
        newplotTable$endCe <- 0
        newplotTable$MaxRecovery <- 0
        newplotTable$MaxCp <- 100
        newplotTable$MaxCe <- 100
        plotTable <- rbind(plotTable, newplotTable)
      }
    }
  }

  # Step B4f and D7f: add the probability of target attainment panels

  # With "Probability of target attainment" ticked (R/targetAttainment.R), each
  # drug whose published between-patient variability has been read gets a panel
  # directly under its own, "<drug> target attainment", in % of patients at or
  # above the drug's own threshold, 0 to 100%, banded from
  # TARGET_ATTAINMENT_PROBABILITY to 100%.  Unlike every other derived panel
  # this one is NOT read off the drug's simulated curve: `targetAttainment` is
  # a list of already-computed data frames, one per drug, because each needs a
  # simulation per sampled patient (app_server.R caches them).  Not under
  # normalization (Step C2 turns it off).
  if (length(targetAttainment) > 0 && !is.null(panelUnits))
  {
    for (drug in as.character(plotTable$Drug[plotTable$Drug %in% names(panelUnits)]))
    {
      pta <- targetAttainment[[drug]]
      if (is.null(pta) || nrow(pta) == 0) next
      series <- pta[pta$Time >= minimum & pta$Time <= maximum, ]
      if (nrow(series) == 0) next
      name <- targetAttainmentName(drug)
      wrap <- paste0(name, "\n(", TARGET_ATTAINMENT_UNITS, ")")
      plotResults <- rbind(plotResults, data.frame(
        Drug = name, Time = series$Time, Y = 100 * series$probability,
        Site = "Compartment", Wrap = wrap, Label = ""
      ))
      newplotTable <- plotTable[plotTable$Drug == drug, ][1, ]
      newplotTable$Drug <- name
      newplotTable$Concentration.Units <- TARGET_ATTAINMENT_UNITS
      # The band is a stated range, not 5% about a typical value (the
      # `statedRange` rows of Step B5 below), so `typical` is only its middle
      newplotTable$typical <- mean(TARGET_ATTAINMENT_BAND)
      newplotTable$lowerTypical <- TARGET_ATTAINMENT_BAND[[1]]
      newplotTable$upperTypical <- TARGET_ATTAINMENT_BAND[[2]]
      newplotTable$y <- mean(TARGET_ATTAINMENT_BAND)
      newplotTable$ymin <- TARGET_ATTAINMENT_BAND[[1]]
      newplotTable$ymax <- TARGET_ATTAINMENT_BAND[[2]]
      newplotTable$MEAC <- 0
      newplotTable$Wrap <- wrap
      newplotTable$endCe <- 0
      newplotTable$MaxRecovery <- 0
      newplotTable$MaxCp <- 100
      newplotTable$MaxCe <- 100
      plotTable <- rbind(plotTable, newplotTable)
    }
  }

  # Step B4g and D7g: add the osmolar gap panels

  # An osmotic agent (mannitol) with a measured level gets a panel directly
  # under its own, "<drug> osmolar gap": its level is its osmolar gap, not
  # the serum osmolality its own panel plots, so the levels and the curve
  # they are fitted to are drawn here (R/osmolarGap.R).  The curve is the
  # patient's own gap plus the plasma mannitol, read off the drug's simulated
  # osmolality, so nothing is simulated again; the model's own line, where
  # the levels gave an estimate, is drawn beside it from the same baseline.
  # Not under normalization (Step C2 turns it off), where no level is drawn.
  gapCompanions <- NULL
  gapPanels <- character(0)
  gapObserved <- osmolarGapObservedDrugs(drugs, observations)
  if (length(gapObserved) > 0 && !is.null(panelUnits))
  {
    for (drug in as.character(plotTable$Drug[plotTable$Drug %in%
                                             intersect(names(panelUnits), gapObserved)]))
    {
      entry <- purrr::detect(drugs, \(x) identical(x$drug, drug))
      baseline <- osmolarGapBaselineOf(entry, drugs)
      series <- osmolarGapSeries(entry, baseline)
      if (is.null(series)) next
      series <- series[series$Time <= maximum, ]
      name <- osmolarGapName(drug)
      wrap <- paste0(name, "\n(", plottedUnitText("mOsm", drug), ")")
      plotResults <- rbind(plotResults, data.frame(
        Drug = name, Time = series$Time, Y = series$Y,
        Site = "Compartment", Wrap = wrap, Label = ""
      ))
      newplotTable <- plotTable[plotTable$Drug == drug, ][1, ]
      newplotTable$Drug <- name
      newplotTable$Concentration.Units <- "mOsm"
      newplotTable$typical <- 0
      newplotTable$lowerTypical <- 0
      newplotTable$upperTypical <- 0
      newplotTable$y <- 0
      newplotTable$ymin <- 0
      newplotTable$ymax <- 0
      newplotTable$MEAC <- 0
      newplotTable$Wrap <- wrap
      newplotTable$endCe <- 0
      newplotTable$MaxRecovery <- 0
      plotTable <- rbind(plotTable, newplotTable)
      gapPanels <- c(gapPanels, drug)
      # The drug's companions in the same panel (the model's own line beside
      # the individual's), each in its own colour
      for (k in which(companions$Parent == drug))
      {
        other <- purrr::detect(drugs, \(x) identical(x$drug, companions$Drug[k]))
        otherSeries <- osmolarGapSeries(other, baseline)
        if (is.null(otherSeries)) next
        otherSeries <- otherSeries[otherSeries$Time <= maximum, ]
        otherName <- osmolarGapName(companions$Drug[k])
        plotResults <- rbind(plotResults, data.frame(
          Drug = otherName, Time = otherSeries$Time, Y = otherSeries$Y,
          Site = "Compartment", Wrap = wrap, Label = ""
        ))
        gapCompanions <- rbind(gapCompanions, data.frame(
          Drug = otherName, drugColor = companions$drugColor[k], Parent = name,
          stringsAsFactors = FALSE
        ))
      }
    }
  }

  # The companions' rate series take their colours and legend order from the
  # companion table too, under the parent's rate series
  if (nrow(companions) > 0)
  {
    tciCompanions <- companions
    tciCompanions$Drug <- paste(companions$Drug, "TCI")
    tciCompanions$Parent <- paste(companions$Parent, "TCI")
    companions <- rbind(companions, tciCompanions)
    companions <- companions[companions$Parent %in% plotTable$Drug, ]
  }
  # ... and the companions' osmolar gap series, under the gap panel's own
  if (!is.null(gapCompanions)) companions <- rbind(companions, gapCompanions)

  # Step B5 and D8: finalize plotResults and plotTable

  ##################################################

  # The units used outside the United States (R/internationalUnits.R), once,
  # here: every panel has been added and nothing has been turned into a factor
  # yet, so one conversion serves the plot, the bands and the hover, which
  # reads the plotResults returned below (its values AND the unit, which it
  # takes from the panel's title).  The panels computed above from
  # concentrations -- % MEAC, the interaction, the tolerance and % effect --
  # were computed before it on the values the library holds, and are in per
  # cent or dimensionless, so none of them moves.
  if (isTRUE(international)) {
    converted <- internationalizePanels(plotResults, plotTable, observations,
                                        drugDefaults, nominal)
    plotResults <- converted$plotResults
    plotTable <- converted$plotTable
    observations <- converted$observations
    nominal <- converted$nominal
  }

  plotResults$Site <- factor(plotResults$Site,levels=c("Plasma", "Effect Site", PLOT_ID_EVENTS, "Recovery", "Rate", "Compartment", unname(BLOOD_GAS_SITES), unname(OXYGEN_SITES), unname(VENTILATION_SITES), unname(MAC_AWAKE_SITES)), ordered=TRUE)
  plotResults <- plotResults[!is.na(plotResults$Y),]

  # Convert $Drug and $Wrap to factors to preserve order from plotTable

  # Each drug's TCI rate panel directly under its own concentration panel
  # (propofol, propofol TCI, remifentanil, ...), not after every drug's: a
  # drug added below once pushed the pump away from the curve it ran.  The
  # compartment panels go between the two, directly under the drug's own
  # (propofol, propofol V2, propofol V3, propofol TCI).
  # (pdEffectPanelNames() pads with NA for a drug with fewer endpoints)
  drugPanels <- function(d) {
    if (length(d) == 0) return(character(0))
    p <- c(do.call(rbind, c(list(d),
                            lapply(COMPARTMENT_PANELS, \(comp) paste(d, comp)),
                            list(paste(d, "tolerance"), paste(d, "tachyphylaxis")),
                            pdEffectPanelNames(d),
                            list(targetAttainmentName(d)),
                            list(osmolarGapName(d)),
                            list(paste(d, "TCI")))))
    p[!is.na(p)]
  }
  # The gas engine's panels come first, before any drug (Steven L. Shafer,
  # 2026-12-04: "When the gas engine appears, it will always appear at the
  # top of the graphs, before any drugs are given. The rationale is that for
  # the gas engine to work, you need both ventilation and a gas (air and/or
  # oxygen). Those appear at the top. Then the gas and the resulting MAC
  # value. Then the oxygen results, then the CO2 results."): the ventilation,
  # the flowmeters (air, oxygen, nitrous oxide), each inhaled agent's
  # concentration with its compartments, MAC, the inspired oxygen, the
  # arterial oxygen tension, SpO2, carbon dioxide and the pH (until then the
  # derived panels, MAC and the blood gases, had no place here and were
  # drawn after every drug and the Events panel).
  bg <- GAS_BLOOD_GAS_SERIES
  agents <- drugDefaults$Drug[drugDefaults$Drug %in% potentAgents()]
  gasPanelOrder <- c(bg[["ventilation"]], unname(GAS_FLOW_SERIES), drugPanels(agents), "MAC",
                     drugPanels("oxygen"), bg[["arterialOxygen"]], bg[["saturation"]],
                     bg[["carbonDioxide"]], bg[["pH"]])
  others <- drugDefaults$Drug[!isGasDrug(drugDefaults$Drug)]
  drugFactors <- unique(c(gasPanelOrder, drugPanels(others),
                          "total opioid", PLOT_NAME_INTERACTION, "Recovery", PLOT_NAME_EVENTS))
  plotTable$Factor <- factor(plotTable$Drug, levels = drugFactors, ordered = TRUE)
  # ... and the Events panel last of all (Shafer, 2026-12-04: "Events will
  # appear last"), after the panels with no place above (the opioid
  # receptor's), which are ordered after every named one
  plotTable <- plotTable[order(plotTable$Drug == PLOT_ID_EVENTS, plotTable$Factor), ]

  # Each panel's own series, followed by its companions', so that the legend
  # lists "propofol (Schnider)" under propofol and the colour scale knows
  # every series drawn.
  withCompanions <- function(d) c(d, companions$Drug[companions$Parent == d])
  drugFactors <- c(unlist(lapply(plotTable$Drug, withCompanions)), "Recovery")
  wrapFactors <- plotTable$Wrap
  colorOf <- c(stats::setNames(plotTable$drugColor, plotTable$Drug),
               stats::setNames(companions$drugColor, companions$Drug))
  drugColors <-  c(unname(colorOf[drugFactors[-length(drugFactors)]]), "black")
  # Named, so that a colour scale with explicit breaks (the TCI rate series
  # are kept out of the legend) still colours every series.
  names(drugColors) <- drugFactors

  plotResults$Drug  <- factor(plotResults$Drug,  levels = drugFactors, ordered = TRUE)
  plotTable$Drug    <- factor(plotTable$Drug,    levels = drugFactors, ordered = TRUE)

  plotResults$Wrap  <- factor(plotResults$Wrap, levels=wrapFactors, ordered = TRUE)
  plotTable$Wrap    <- factor(plotTable$Wrap  , levels=wrapFactors, ordered = TRUE)

  ##################################################################################
  # Begin plotting                                                                 #
  ##################################################################################

  linetypes <- c(plasmaLinetype, effectsiteLinetype, "blank", "dotted", "solid", "solid")
  names(linetypes) <- c(
    if (!is.null(plasmaLinetype)) "Plasma",
    if (!is.null(effectsiteLinetype)) "Effect Site",
    PLOT_ID_EVENTS, "Recovery", "Rate", "Compartment"
  )
  # The blood gases' own lines (gasBloodGasEntries())
  linetypes <- c(linetypes, stats::setNames(c("solid", "dashed", "solid"), BLOOD_GAS_SITES))
  linetypes <- c(linetypes, stats::setNames("solid", OXYGEN_SITES))
  linetypes <- c(linetypes, stats::setNames(c("dashed", "solid", "dotted"), VENTILATION_SITES))
  # the MAC panel's agent alone and MAC-awake (macAwakeRisk())
  linetypes <- c(linetypes, stats::setNames(c("dotted", "dashed"), MAC_AWAKE_SITES))

  # Step A1: create plotObject with lines from `plotResults`

  # The "Recovery" rows are the time until threshold in minutes.  They stay in
  # plotResults, which is exported, but are not drawn as a line: they are not a
  # concentration, and drawn on a concentration axis they set the panel's
  # height (84 "ng/ml" for a 250 mcg fentanyl bolus whose effect site peaks
  # at 4), which flattened the concentration curve and then made the overlay
  # in Step A7, scaled to that height, a copy of the stray line.  Step A7
  # draws the time until threshold, scaled to the concentrations, from
  # allEquispace.
  data <- subset(plotResults, Wrap != PLOT_NAME_EVENTS & Site != "Rate" & Site != "Recovery")
  rateData <- subset(plotResults, Site == "Rate")
  # A window that starts after 0 (Min time) is drawn from its start: see
  # seriesFromMinimum().  plotResults itself keeps the whole run.
  data <- seriesFromMinimum(data, minimum, by = c("Drug", "Site", "Wrap"))
  rateData <- seriesFromMinimum(rateData, minimum, by = c("Drug", "Wrap"), step = TRUE)

  if (logY) {
    data <- data[data$Y>0,]
    rateData <- rateData[rateData$Y>0,]
    # With nothing above zero (no dose yet, or none in the window) ggplot
    # failed only when the plot was drawn, outside main_plot()'s handling,
    # and printed its own error in the plot area (Carbon's third UI audit,
    # 2026-11-15, H4); said here, the plot area explains it
    if (nrow(data) == 0)
      stop("A logarithmic axis needs a concentration above zero, and there is none ",
           "in the plotted window. Untick Log Y or enter a dose.", call. = FALSE)
  }
  # On a log axis a panel with nothing above zero (a drug not yet given in
  # the window, a TCI rate panel at 0) kept no data and was dropped, from
  # the plot and the slide, and a band with a zero edge was read as log10(0)
  # (Carbon's fourth UI audit, 2026-11-15, M2): such a panel keeps its place,
  # anchored on one decade and saying why it is empty, and the bands are
  # drawn only where they are above zero.
  emptyLogPanels <- character(0)
  bands <- plotTable
  # The band drawn about the typical value: 5% either way, except for a blood
  # gas (gasBloodGasEntries()), whose band is its normal range (5% about a pH
  # of 7.40 would be 7.03 to 7.77)
  bands$midLow <- bands$typical * 0.95
  bands$midHigh <- bands$typical * 1.05
  # A target attainment panel's band is the share the regimen is held to, up
  # to 100% (TARGET_ATTAINMENT_BAND): like a blood gas's, a stated range and
  # not 5% about a typical value.  Read by its units, as the y floor below
  # reads the tolerance and % effect panels by theirs.
  statedRange <- (isBloodGasSeries(bands$Drug) |
                  bands$Concentration.Units %in% TARGET_ATTAINMENT_UNITS) &
                 normalization == NORMALIZE_NONE
  bands$midLow[statedRange] <- bands$lowerTypical[statedRange]
  bands$midHigh[statedRange] <- bands$upperTypical[statedRange]
  if (logY) {
    wraps <- unique(as.character(plotResults$Wrap[plotResults$Wrap != PLOT_NAME_EVENTS]))
    emptyLogPanels <- setdiff(wraps, unique(as.character(c(data$Wrap, rateData$Wrap))))
    lowest <- tapply(data$Y, as.character(data$Wrap), min)
    floorFor <- function(wrap, top) {
      m <- lowest[as.character(wrap)]
      ifelse(is.na(m), top / 10, pmin(m, top / 10))
    }
    if (identical(typical, "Range")) {
      bands <- bands[is.finite(bands$ymax) & bands$ymax > 0, , drop = FALSE]
      low <- !is.finite(bands$ymin) | bands$ymin <= 0
      bands$ymin[low] <- floorFor(bands$Wrap[low], bands$ymax[low])
    } else if (identical(typical, "Mid")) {
      bands <- bands[is.finite(bands$typical) & bands$typical > 0, , drop = FALSE]
    }
  }

  # The physiology ribbon (R/physiologyRibbon.R; Shafer, 2026-11-25): on the
  # panel of each drug the physiology changes, from its curve at normal
  # physiology to its curve at the physiology given, in place of its band.
  # Not under normalization, where the bands are not drawn either.
  ribbons <- if (identical(normalization, NORMALIZE_NONE))
    physiologyRibbons(data, nominal, plotTable$Drug, plotTable$Wrap, maximum) else NULL
  if (!is.null(ribbons) && nrow(ribbons) > 0) {
    bands <- bands[!bands$Drug %in% ribbons$Drug, , drop = FALSE]
    if (logY) {
      lowestShown <- tapply(data$Y, as.character(data$Wrap), min)
      floorOf <- lowestShown[ribbons$Wrap]
      ribbons$ymin <- pmax(ribbons$ymin, ifelse(is.na(floorOf), ribbons$ymax / 10, floorOf))
      ribbons <- ribbons[ribbons$ymax > 0, , drop = FALSE]
    }
    ribbons$Wrap <- factor(ribbons$Wrap, levels = wrapFactors, ordered = TRUE)
  }

  plotObject <- ggplot2::ggplot()
  if (!is.null(ribbons) && nrow(ribbons) > 0)
    plotObject <- plotObject +
      ggplot2::geom_ribbon(
        data = ribbons,
        # the fill is mapped, to its one label, so that the legend says what
        # the grey is (Shafer, 2026-11-29); every other filled layer keeps
        # show.legend = FALSE, so this is the fill legend's only key
        ggplot2::aes(x = Time, ymin = ymin, ymax = ymax, group = Drug,
                     fill = PHYSIOLOGY_RIBBON_LABEL),
        alpha = PHYSIOLOGY_RIBBON_ALPHA,
        inherit.aes = FALSE,
        show.legend = c(fill = TRUE, colour = FALSE, linetype = FALSE, alpha = FALSE)
      )
  ribbonDrawn <- !is.null(ribbons) && nrow(ribbons) > 0
  plotObject <- plotObject +
    ggplot2::geom_line(
      data = data,
      ggplot2::aes(
        x = Time,
        y = Y,
        color = Drug,
        linetype = Site
      ),
      linewidth=1
    )

  # The pump rate is piecewise constant, so it is drawn as steps; the loading
  # dose is marked and written as a number.
  if (nrow(rateData) > 0)
  {
    plotObject <- plotObject +
      ggplot2::geom_step(
        data = rateData,
        ggplot2::aes(x = Time, y = Y, color = Drug),
        linewidth = 1,
        show.legend = FALSE
      )
  }
  if (!is.null(tciLabels)) tciLabels <- tciLabels[tciLabels$Time >= minimum, , drop = FALSE]
  if (!is.null(tciLabels) && nrow(tciLabels) > 0)
  {
    tciLabels$Wrap <- factor(tciLabels$Wrap, levels = wrapFactors, ordered = TRUE)
    tciLabels$Drug <- factor(tciLabels$Drug, levels = drugFactors, ordered = TRUE)
    plotObject <- plotObject +
      ggplot2::geom_segment(
        data = tciLabels,
        ggplot2::aes(x = Time, xend = Time, y = 0, yend = y, color = Drug),
        linetype = "dashed",
        linewidth = 0.5,
        inherit.aes = FALSE,
        show.legend = FALSE
      ) +
      ggplot2::geom_label(
        data = tciLabels,
        ggplot2::aes(x = Time, y = y, label = Label, vjust = vjust),
        color = "black",
        hjust = -0.05,
        size = 3.5,
        inherit.aes = FALSE,
        show.legend = FALSE,
        label.padding = grid::unit(0.5, "mm")
      )
  }

  # Step A1b: the measured concentrations of the Bayesian update
  # (R/bayesian.R), points on their drug's own panel in the drug's colour.
  # `observations` is Drug, Time (minutes) and Concentration, in the panel's
  # units.  Not under normalization, which plots percentages of a peak.
  if (!is.null(observations) && nrow(observations) > 0 && normalization == NORMALIZE_NONE)
  {
    drawn <- as.character(plotTable$Drug)
    # An osmotic agent's levels are osmolar gaps (R/osmolarGap.R): drawn on
    # its gap panel, and never on its own, whose axis is the serum osmolality.
    # A level the fit set aside as an osmolality is not drawn as a gap either
    observations$Drug <- as.character(observations$Drug)
    isGap <- observations$Drug %in% purrr::map_chr(
      purrr::keep(drugs, \(x) isOsmolarGapDrug(x)), "drug")
    onGapPanel <- isGap & observations$Drug %in% gapPanels &
      !osmolarGapTooHigh(observations$Concentration)
    observations$Drug[onGapPanel] <- osmolarGapName(observations$Drug[onGapPanel])
    observations <- observations[!isGap | onGapPanel, , drop = FALSE]
    points <- observations[observations$Drug %in% drawn &
                           observations$Time >= minimum & observations$Time <= maximum, ,
                           drop = FALSE]
    if (logY) points <- points[points$Concentration > 0, , drop = FALSE]
    if (nrow(points) > 0)
    {
      points$Wrap <- factor(as.character(plotTable$Wrap)[match(points$Drug, drawn)],
                            levels = wrapFactors, ordered = TRUE)
      points$Drug <- factor(points$Drug, levels = drugFactors, ordered = TRUE)
      plotObject <- plotObject +
        ggplot2::geom_point(
          data = points,
          ggplot2::aes(x = Time, y = Concentration, fill = Drug),
          shape = 21, colour = "black", size = 3, stroke = 0.8,
          inherit.aes = FALSE, show.legend = FALSE
        )
    }
  }

  # Step A2: add scales to plotObject

  plotObject <- plotObject +
    ggplot2::coord_cartesian(xlim = c(minimum, maximum), clip="off") +
    ggplot2::scale_x_continuous(expand = c(0,0), breaks = xBreaks, labels = xLabels) +
    ggplot2::scale_color_manual(
      values = drugColors,
      breaks = drugFactors[!grepl(" TCI$", drugFactors) &
                           is.na(compartmentSeries(drugFactors)$drug) &
                           is.na(pdAdaptationSeriesDrug(drugFactors, drugDefaults)) &
                           is.na(pdEffectSeriesDrug(drugFactors)) &
                           is.na(targetAttainmentSeriesDrug(drugFactors, names(targetAttainment))) &
                           # an osmolar gap panel's lines are its drug's
                           is.na(osmolarGapSeriesDrug(drugFactors)) &
                           # a blood gas panel's title says what it is
                           !isBloodGasSeries(drugFactors)],
      # The individualized (posterior) curve reads "<drug> (individual)" in
      # the legend wherever its "<drug> (population)" companion is drawn, so
      # the two Bayesian fits read apart (Steven L. Shafer, 2026-12-16: "add
      # '(individual)' to help clarify the population fit from the individual
      # fit").  Legend text only: the series key, the panel strip and the
      # dose-table drug all stay the drug's own name (bayesianLegendLabels()).
      labels = function(b) bayesianLegendLabels(b, drugFactors)
    ) +
    ggplot2::scale_fill_manual(
      values = c(drugColors, stats::setNames(PHYSIOLOGY_RIBBON_FILL, PHYSIOLOGY_RIBBON_LABEL)),
      breaks = if (ribbonDrawn) PHYSIOLOGY_RIBBON_LABEL else NULL,
      name = PHYSIOLOGY_RIBBON_TITLE) +
    # by name: an unnamed vector is read in the order of the bands drawn,
    # which the physiology ribbon shortens, and a band then took the Events
    # panel's 1 and hid its panel's lines (the Ventilation panel at 32 C;
    # Shafer, 2026-12-04)
    # (unnamed where no band maps it: the "Mid" bands, or every drug's band
    # given way to its ribbon, where named values warn that no level is shared)
    ggplot2::scale_alpha_manual(values = {
      v <- stats::setNames(plotTable$alpha, as.character(plotTable$Drug))
      if (identical(typical, "Range") && any(as.character(bands$Drug) %in% names(v))) v else unname(v)
    }) +
    ggplot2::scale_linetype_manual(
      values = linetypes,
      # an inhaled agent's two lines are its end-tidal gas and its
      # vessel-rich group (Richard Epstein, 2026-12-09; "VRG and Brain", as
      # the strip says, since 2027-01-02, "Brain" until then), named so in the
      # legend:
      # alone, or beside the plasma and effect site of the intravenous drugs
      labels = gasLegendLabels(plotResults, gasEffectSite),
      # the carbon dioxide panel's two lines are named in the legend
      breaks = c("Plasma", "Effect Site",
                 intersect(c(VENTILATION_SITES, OXYGEN_SITES, BLOOD_GAS_SITES[c("endTidal", "arterial")],
                             MAC_AWAKE_SITES),
                           as.character(plotResults$Site))))

  # Step A3: handle logarithmic Y axis

  if (logY)
  {
    plotObject <- plotObject + ggplot2::scale_y_log10()
    if (length(emptyLogPanels) > 0) {
      anchor <- data.frame(Wrap = rep(emptyLogPanels, each = 2), Y = c(0.1, 1))
      note <- data.frame(Wrap = emptyLogPanels, Time = (minimum + maximum) / 2, Y = 0.3,
                         Label = "Nothing above zero in this window")
      if (is.factor(plotResults$Wrap)) {
        anchor$Wrap <- factor(anchor$Wrap, levels = levels(plotResults$Wrap), ordered = TRUE)
        note$Wrap <- factor(note$Wrap, levels = levels(plotResults$Wrap), ordered = TRUE)
      }
      plotObject <- plotObject +
        ggplot2::geom_blank(data = anchor, ggplot2::aes(y = Y), inherit.aes = FALSE) +
        ggplot2::geom_text(data = note, ggplot2::aes(x = Time, y = Y, label = Label),
                           inherit.aes = FALSE, colour = "grey40", size = 3.5)
    }
  } else {
    # Every panel starts at zero, except a serum osmolality panel: anchored
    # at zero, a rise from 280 to 310 mOsm/kg would be a ripple along the top.
    # It starts a little below the lower of the baseline and the typical band
    # instead.  This replaces scale_y_continuous(limits = c(0, NA)), which
    # cannot vary by facet; a blank point at the floor of each panel gives the
    # same zero-anchored axis everywhere else.
    yFloor <- data.frame(Wrap = plotTable$Wrap, Y = 0)
    # Found by the drug, not by the panel's unit, which outside the United
    # States has been relabelled by then (mmol/kg: internationalizePanels()),
    # so that with that box ticked the panel ran from zero after all
    # (2026-12-26).  Its osmolar gap panel does run from zero
    # (R/osmolarGap.R).
    osmoticNames <- purrr::map_chr(
      purrr::keep(drugs, \(x) is.null(x$companionOf) && isOsmolarGapDrug(x)), "drug")
    osmoticRows <- normalization == NORMALIZE_NONE &
      as.character(plotTable$Drug) %in% osmoticNames
    for (i in which(osmoticRows))
    {
      panelY <- plotResults$Y[plotResults$Wrap == plotTable$Wrap[i] &
                              plotResults$Site == "Plasma"]
      lowest <- min(c(panelY, plotTable$ymin[i], plotTable$ymax[i]), na.rm = TRUE)
      yFloor$Y[i] <- 10 * floor((lowest - 5) / 10)
    }
    # A tolerance or tachyphylaxis panel always runs from 0 to 100% (R/pdAdaptation.R),
    # so a small loss is not stretched to fill it
    # And so does a % effect panel (R/pdEffect.R) and a target attainment panel
    # (R/targetAttainment.R), whose 95% band would otherwise sit at the top of
    # a panel stretched to the probabilities reached
    adaptationRows <- plotTable$Concentration.Units %in%
      c(PD_ADAPTATION_UNITS, PD_EFFECT_UNITS, TARGET_ATTAINMENT_UNITS)
    if (any(adaptationRows))
      yFloor <- rbind(yFloor, data.frame(Wrap = plotTable$Wrap[adaptationRows], Y = 100))
    # The arterial pH (gasBloodGasEntries()): from zero, 7.2 to 7.6 would be
    # a ripple along the top.  The panel holds at least 7.3 to 7.5.  And the
    # oxygen saturation (SpO2) runs from 80 to 100%, lower only to show a
    # desaturation below 80, in steps of 5 and never below 50, where the
    # simulation stops (Shafer, 2026-12-04: "the sat panel should probably be
    # drawn from 80 to 100%, only dropping lower to accommodate a
    # desaturation down to 50%"; gasSaturationAxis())
    if (normalization == NORMALIZE_NONE) {
      for (i in which(plotTable$Drug == GAS_BLOOD_GAS_SERIES[["pH"]])) {
        yFloor$Y[i] <- 7.3
        yFloor <- rbind(yFloor, data.frame(Wrap = plotTable$Wrap[i], Y = 7.5))
      }
      for (i in which(plotTable$Drug == GAS_BLOOD_GAS_SERIES[["saturation"]])) {
        yFloor$Y[i] <- gasSaturationAxis(data$Y[as.character(data$Wrap) ==
                                                  as.character(plotTable$Wrap[i])])[1]
        yFloor <- rbind(yFloor, data.frame(Wrap = plotTable$Wrap[i], Y = 100))
      }
    }
    plotObject <- plotObject +
      ggplot2::geom_blank(data = yFloor, ggplot2::aes(y = Y), inherit.aes = FALSE) +
      ggplot2::scale_y_continuous()
  }

  # Step A3: labs and themes

  nFacets <- length(unique(plotResults$Wrap))
  # The time until threshold writes "<- Threshold" just past the right edge of
  # each panel (the panels do not clip), in the margin the legend also uses,
  # and with many drugs the legend, centred on a tall plot, sat on top of
  # them.  Push the legend past them (legend.box.spacing, below) and take the
  # same width out of the width the panels are given, so they keep their
  # height.  renderPlot() draws at its default 72 dpi (app_server.R sets no
  # res), where a point is a pixel.
  thresholdLabelPx <- if (plotRecovery) THRESHOLD_LABEL_PT else 0
  plotWidth <- width
  # Roughly account for the legend and Y axis labels.  Floored, because a
  # narrow pane would otherwise give a negative aspect ratio, or at exactly 200
  # an infinite one, which ggplot cannot draw.
  width <- max(width - 200 - thresholdLabelPx, 100)
  aspect <- yAxisHeight / width
  # A name too long to fit the panel even at the smallest strip size is
  # broken onto more lines (wrapStripLabel()), the same in the sizing and in
  # the strips drawn
  panelPx <- stripPanelPx(yAxisHeight, aspect, plotWidth - thresholdLabelPx)
  stripLabel <- function(wrap) {
    wrap <- as.character(wrap)
    shown <- compartmentPanelLabel(wrap)
    gas <- wrap %in% names(gasStrips)
    shown[gas] <- unname(gasStrips[wrap[gas]])
    wrapStripLabel(shown, stripLineChars(panelPx))
  }
  stripsShown <- stripLabel(as.character(unique(plotTable$Wrap)))
  stripSize <- stripTextSize(
    stripsShown, yAxisHeight, aspect,
    plotWidth - thresholdLabelPx - stripExtraLinesPx(stripsShown))
  height <- yAxisHeight * nFacets + 50
  # The panel height is bounded (MAX_YAXIS_HEIGHT) but the panels add up, and
  # a plot too tall for the graphics device failed while being drawn, as a
  # generic error where the plot should be (maxPlotDevicePixels(), at the
  # browser's pixel ratio).
  limit <- maxPlotDevicePixels()
  if (height * pixelRatio > limit) {
    stop(sprintf(paste0(
      "%d panels of %d pixels would make the plot %s pixels tall, more than the %s ",
      "the graphics device can draw%s. ",
      "Lower the Y axis height, untick Peripheral compartments, or simulate fewer drugs."),
      nFacets, as.integer(yAxisHeight), format(height, big.mark = ","),
      format(floor(limit / pixelRatio), big.mark = ","),
      if (pixelRatio != 1) sprintf(" on a screen of pixel ratio %s", format(pixelRatio)) else ""),
      call. = FALSE)
  }
  plotObject <- plotObject + ggplot2::labs(x = xAxisLabel) +
    ggplot2::theme(aspect.ratio = aspect) +
    ggplot2::theme(legend.text = ggplot2::element_text(size=12)) +
    ggplot2::theme(legend.title = ggplot2::element_text(color="darkblue", size=13, face="bold"))

  # Step A4: add typical values

  switch(
    typical,
    "Range" = {
      plotObject <-
        plotObject +
        ggplot2::geom_rect(
        data=bands,
        ggplot2::aes(
          xmin=xmin,
          xmax=xmax,
          ymin=ymin,
          ymax=ymax,
          fill=Drug,
          alpha = Drug
        ),
        inherit.aes=FALSE,
        show.legend=FALSE
      )
    },
    "Mid" = {
      plotObject <-
        plotObject +
        ggplot2::geom_rect(
          data=bands,
          mapping=ggplot2::aes(
            xmin=xmin,
            xmax=xmax,
            ymin=midLow,
            ymax=midHigh,
            fill=Drug
          ),
          alpha = 0.35,
          linewidth=1,
          inherit.aes=FALSE,
          show.legend=FALSE
        )
    }
  )

  # Step A5: add events (moved to end because the color scheme will change)

  if (plotEvents)
  {
    plotObject <- plotObject +
      ggplot2::geom_rect(
        data = subset(plotResults, Wrap == PLOT_NAME_EVENTS),
        ggplot2::aes(
          xmin = minimum, # xmin,
          xmax = maximum, # xmax,
          ymin = 0, # ymin,
          ymax = 1 # ymax
        ),
        color="white",
        fill = "white",
        alpha = 1,
        inherit.aes = FALSE,
        show.legend = FALSE
      )

    # (nor one after the window: drawn leftwards it would come back into the
    # panel; Devin's review of PR 1189)
    plotLabels <- subset(plotResults, Label != "" & Time >= minimum & Time <= maximum)
    crows <- match(plotLabels$Label, eventDefaults$Event)
    plotLabels$Color <- eventDefaults$Color[crows]

    if (nrow(plotLabels) > 0)
      for (i in 1:nrow(plotLabels))
      {
        plotObject <- plotObject +
          ggplot2::geom_label(
          data = plotLabels[i,],
            mapping = ggplot2::aes(
              x = Time,
              y = Y,
              label = Label
            ),
          color = "black",
          fill = plotLabels$Color[i],
          # (leftwards near the right-hand edge: eventLabelFlipped())
          hjust = if (isTRUE(eventLabelFlipped(plotLabels$Time[i], minimum, maximum))) 1 else 0,
          alpha = 0.25,
          show.legend = FALSE,
          inherit.aes=FALSE,
          label.padding = grid::unit(0.25,"mm"),
          fontface = "bold"
          )
      }
  }

  # The summed toxicity threshold, dashed, in the metabolite's panel
  # (R/toxicMetabolites.R)
  if (identical(normalization, "none"))
  {
    thresholds <- toxicSumThresholds(plotTable, minimum)
    if (!is.null(thresholds))
    {
      thresholds$Wrap <- factor(as.character(thresholds$Wrap), levels = wrapFactors, ordered = TRUE)
      plotObject <- plotObject +
        ggplot2::geom_hline(
          data = thresholds,
          ggplot2::aes(yintercept = threshold),
          color = TOXIC_LABEL_COLOUR,
          linetype = "dashed",
          linewidth = 0.6
        ) +
        ggplot2::geom_text(
          data = thresholds,
          ggplot2::aes(x = Time, y = threshold, label = label),
          color = TOXIC_LABEL_COLOUR,
          hjust = -0.02,
          vjust = -0.4,
          size = 3.5,
          inherit.aes = FALSE,
          show.legend = FALSE
        )
    }
  }

  # Step A6: facet wrap

  # This code should work if facetscales gets fixed
  # scales_y <- sapply(as.character(unique(plotTable$Wrap)), function(x) x = scale_y_continuous())
  # if (plotEvents) scales_y$Events <- scale_y_continuous(labels = NULL)
  # facetToxicLabels(): a toxic metabolite's strip is drawn in red
  # (R/toxicMetabolites.R).
  # Where the simulation stopped for unsustainable hypoxia (hypoxiaStop() in
  # app_server()): a red dashed line in every panel, the curves ending at it.
  # Added after the Events panel's white background, which would cover it
  # (CodeRabbit on PR 1126)
  if (!is.null(stopTime) && is.finite(stopTime) && stopTime >= minimum && stopTime < maximum)
    plotObject <- plotObject +
      ggplot2::geom_vline(xintercept = stopTime, color = TOXIC_LABEL_COLOUR,
                          linetype = "dashed", linewidth = 0.8)

  # facetFitStrips(): each strip's text is held inside its panel as it is
  # drawn, whatever the font and whatever the size chosen above, which is an
  # estimate (R/stripFit.R)
  plotObject <- plotObject +
    facetFitStrips(facetToxicLabels(ggplot2::facet_grid(
      Wrap ~ .,
#      ncol = 1,
      scales="free_y",
      switch = "y",
      # A compartment panel's strip names only its compartment (R/compartments.R)
      labeller = ggplot2::labeller(Wrap = stripLabel),
#      strip.position = "left",
      shrink=FALSE
#      scales = list(y = scales_y)
      ))) +
    ggplot2::ylab(NULL) +
    ggplot2::theme(strip.background = ggplot2::element_blank(),
          strip.placement = "outside",
          strip.text.y = ggplot2::element_text(
            size = stripSize,
            angle = 270
          ),
          axis.text.y = ggplot2::element_text(size = 15),
          panel.spacing = grid::unit(2, "lines"),
          # ggplot's default gap (11 pt), plus room for "<- Threshold"
          legend.box.spacing = grid::unit(11 + thresholdLabelPx, "pt"),
          legend.background = ggplot2::element_blank(),
          legend.box.background = ggplot2::element_blank(),
          legend.key = ggplot2::element_blank()
          )

  # Step A7: add in process plotRecovery

  if (plotRecovery)
  {

    x <- ggplot2::ggplot_build(plotObject)
    recovery <- allEquispace[,c("Drug","Time","Recovery")]
    recovery$Wrap <- ""
    # One row per axis label of every panel with a recovery.  Grown as the
    # panels are visited: a fixed 100 rows overflowed at about twenty drugs
    # over threshold, and the plot was lost.
    recoveryLabelList <- list()
    # Every row of plotTable, in its final order: the TCI rate panels, now
    # sorted in beside their drugs, have no recovery and fall to the else.
    for (i in seq_len(nrow(plotTable)))
    {
      USE <- recovery$Drug == as.character(plotTable$Drug[i])
      if (isTRUE(plotTable$MaxRecovery[i] > 0))
      {
#        labels <- as.numeric(x$layout$panel_params[[i]]$y.labels)
        labels <- as.numeric(stats::na.omit(x$layout$panel_params[[i]]$y$get_labels()))
        nLabels <- length(labels) - 1 # Subtract 1 because 0 is always included
        panelLabels <- data.frame(
          Drug = as.character(plotTable$Drug[i]),
          y = labels,
          new = "",
          x = maximum,
          Wrap = as.character(plotTable$Wrap[i]),
          stringsAsFactors = FALSE
        )
        # The labels are in minutes, hours, days or weeks, whichever suits
        # this panel's longest time (recoveryAxisUnit()), independently of
        # the x axis.  The top of the scale is rounded up to a multiple of
        # nLabels IN THAT UNIT, so the labels are whole numbers of it.  Rounded
        # in minutes instead, a week's horizon over four labels would read
        # 1.75, 3.5, 5.25 and 7 d rather than 2, 4, 6 and 8 d.  In minutes
        # this is exactly the rounding it has always been.
        recoveryUnit <- recoveryAxisUnit(plotTable$MaxRecovery[i])
        maxRecoveryShown <- ceiling(plotTable$MaxRecovery[i] / recoveryUnit$factor / nLabels) * nLabels
        plotTable$MaxRecovery[i] <- maxRecoveryShown * recoveryUnit$factor
#        plotTable$MaxY[i] <- recoveryLabels$y[end]
#        recoveryLabels$new[start:end] <- paste(labels /  plotTable$MaxY[i] * plotTable$MaxRecovery[i], "min")
#        recovery$Recovery[USE] <- recovery$Recovery[USE] / plotTable$MaxRecovery[i] * plotTable$MaxY[i]
#        plotTable does not have MaxY, and it is not needed in the table, so
        MaxYi <- labels[length(labels)]
        panelLabels$new <- paste(labels /  MaxYi * maxRecoveryShown, recoveryUnit$abbreviation)
        recovery$Recovery[USE] <- recovery$Recovery[USE] / plotTable$MaxRecovery[i] * MaxYi
        recovery$Wrap[USE] <- as.character(plotTable$Wrap[i])
        recoveryLabelList[[length(recoveryLabelList) + 1]] <- panelLabels
      } else {
        recovery <- recovery[!USE,]
      }
    }
    recoveryLabels <- if (length(recoveryLabelList)) {
      do.call(rbind, recoveryLabelList)
    } else {
      data.frame(Drug = character(0), y = numeric(0), new = character(0),
                 x = numeric(0), Wrap = character(0), stringsAsFactors = FALSE)
    }

    # `Wrap =`, not `Wrap <-`: the assignment form named the column after the
    # whole expression, and the code below only found it because `$` on a data
    # frame matches partial names.  (Fixed 2026-10-05.)
    # A potent gas's threshold steps with the temperature in force
    # (thresholdSteps(); Shafer, 2026-11-25): the arrow at the right-hand
    # edge points at the one in force there
    endCeSteps <- Filter(Negate(is.null), lapply(drugs, function(x) x$endCeSteps))
    thresholdRects <- thresholdSteps(plotTable$Drug, plotTable$endCe, endCeSteps,
                                     minimum, maximum)
    thresholdRects$Wrap <- plotTable$Wrap[match(thresholdRects$Drug, plotTable$Drug)]
    endCeAtEnd <- vapply(seq_along(plotTable$Drug), function(i) {
      d <- as.character(plotTable$Drug[i])   # a name, not the factor's code
      s <- if (d %in% names(endCeSteps)) endCeSteps[[d]]
      if (is.null(s) || nrow(s) == 0) return(plotTable$endCe[i])
      k <- findInterval(maximum, s$Start)
      if (k < 1) plotTable$endCe[i] else s$endCe[k]
    }, numeric(1))
    arrows <- data.frame(
      Drug = plotTable$Drug,
      y = endCeAtEnd,
      new = "\u2190 Threshold",
      x = maximum,
      Wrap = as.character(plotTable$Wrap)
    )
    # No threshold, no arrow.  Oxygen, the carrier gases and any panel without
    # an endCe would otherwise get one pointing at zero.
    arrows <- arrows[!is.na(arrows$y) & arrows$y > 0, , drop = FALSE]

    recoveryLabels$Wrap <- factor(recoveryLabels$Wrap, levels=wrapFactors, ordered = TRUE)
    recovery$Wrap <- factor(recovery$Wrap, levels=wrapFactors, ordered = TRUE)
    arrows$Wrap   <- factor(arrows$Wrap, levels=wrapFactors, ordered = TRUE)

    # Recovery is missing wherever it could not be computed -- a dose given
    # that has not begun to be absorbed; see pendingDoseTimes().  Break the
    # line there rather than drawing across the gap, which would assert a time
    # for the one stretch that has none.  An explicit group, rather than
    # relying on how the geom happens to treat a missing value.  With nothing
    # missing the group is constant and the line is exactly the one drawn
    # before.
    recovery <- seriesFromMinimum(recovery, minimum, by = c("Drug", "Wrap"), y = "Recovery")
    recovery$Segment <- cumsum(is.na(recovery$Recovery))
    recovery <- recovery[!is.na(recovery$Recovery), , drop = FALSE]

    # Step A7: finish plotObject

    plotObject <- plotObject +
      ggplot2::geom_text(
        data=recoveryLabels,
        mapping=ggplot2::aes(
          x=x,
          y=y,
          label = new
        ),
        color = "black",
        inherit.aes=FALSE,
        show.legend=FALSE,
        hjust = 1.1,
        vjust = -.05,
        size = 3 # font size to mm
      ) +
      ggplot2::geom_text(
        data=arrows,
        mapping=ggplot2::aes(
          x=x,
          y=y,
          label = new
        ),
        color = "black",
        inherit.aes=FALSE,
        show.legend=FALSE,
        hjust = -.05,
        vjust = 0.5,
        size = 3 # font size to mm
      ) +
      ggplot2::geom_rect(
        data=thresholdRects,
        mapping=ggplot2::aes(
          xmin=xmin,
          xmax=xmax,
          ymin=0,
          ymax=endCe
        ),
        fill = "grey",
        alpha = 0.2,
        linewidth=0,
        inherit.aes=FALSE,
        show.legend=FALSE
      ) +
      ggplot2::geom_line(
       data = recovery,
       ggplot2::aes(
         x = Time,
         y = Recovery,
         group = Segment
        ),
       show.legend = FALSE,
       color = "black",
       linetype = "solid",
       linewidth = 0.5
     )
  }

  # Step A8: each opioid's % MEAC on its own panel, on one scale shared by
  # every opioid panel (R/meacOverlay.R)

  if (plotMEACOverlay)
  {
    plotObject <- addMEACOverlay(plotObject,
                                 seriesFromMinimum(resultsMEAC, minimum, by = "Drug"),
                                 plotTable, wrapFactors,
                                 minimum, maximum)
  }

#  plotObject
  outputComments("Exiting simulationPlot", level = DEBUG_LEVEL_VERBOSE)
  return(list(plotObject = plotObject, allResults = allResults, plotResults = plotResults, plotHeight = height))
}


# The rows of a long series inside a window that starts at `minimum` (Min
# time): each series, as grouped by the columns `by`, cut at `minimum`, with a
# point added there so that its line starts at the axis rather than at its
# first point inside.  The added point is interpolated, or for a step series
# (the TCI pump rate) is the value in force.  Needed because the plot's clip
# is off, for the labels at the right-hand edge: a line left running before
# the window would be drawn across the y axis, and its values there would set
# the panel's height.  A window from 0 changes nothing.
seriesFromMinimum <- function(df, minimum, by, y = "Y", step = FALSE)
{
  if (is.null(df) || nrow(df) == 0 || !isTRUE(minimum > 0)) return(df)
  groups <- split(df, interaction(df[by], drop = TRUE), drop = TRUE)
  pieces <- lapply(groups, function(g) {
    g <- g[order(g$Time), , drop = FALSE]
    inside <- g[g$Time >= minimum, , drop = FALSE]
    before <- g[g$Time < minimum, , drop = FALSE]
    if (nrow(before) == 0 || (nrow(inside) > 0 && inside$Time[1] == minimum)) return(inside)
    edge <- before[nrow(before), , drop = FALSE]
    if (!step && nrow(inside) > 0) {
      t0 <- edge$Time
      t1 <- inside$Time[1]
      edge[[y]] <- edge[[y]] + (inside[[y]][1] - edge[[y]]) * (minimum - t0) / (t1 - t0)
    }
    edge$Time <- minimum
    rbind(edge, inside)
  })
  out <- do.call(rbind, pieces)
  rownames(out) <- NULL
  out
}

#' Font size of the panel strips, so that the longest name fits the panel
#'
#' The strips on the left name each panel's drug and units in 18 pt, rotated
#' along the panel, and are clipped to its height: with a long name
#' ("dexmedetomidine", "remifentanil") on a short panel the ends were cut off.
#' This returns 18 where the longest line fits and otherwise the size at which
#' it does, never below STRIP_TEXT_MIN_SIZE.  The panel height is estimated
#' as simulationPlot() will draw it: its fixed aspect ratio times the width
#' left for the panels, and no more than the Y axis height less the gap
#' between panels.
#'
#' It is an estimate, of the panel's height and of the text's length alike
#' (one width for every character, one number for everything beside the
#' panels), and it is what the strips' column is laid out for.  What holds the
#' text inside the panel is the drawing: facetFitStrips() (R/stripFit.R)
#' measures both as the plot is drawn and makes the text smaller where this
#' was too generous.
#'
#' @param labels the strip labels, lines separated by "\n"
#' @param yAxisHeight the Y axis height asked for, px
#' @param aspect the panels' aspect ratio, height over width
#' @param plotWidth the plot's width, px, less anything already set aside
#' @returns a font size in points
#' @noRd
stripTextSize <- function(labels, yAxisHeight, aspect, plotWidth) {
  lines <- unlist(strsplit(as.character(labels), "\n", fixed = TRUE))
  longest <- max(c(nchar(lines), 1L), na.rm = TRUE)
  panelPx <- stripPanelPx(yAxisHeight, aspect, plotWidth)
  fitPx <- STRIP_PANEL_SHARE * panelPx / (longest * STRIP_CHAR_EM)
  # At renderPlot()'s 72 dpi a pixel is a point
  min(STRIP_TEXT_MAX_SIZE, max(STRIP_TEXT_MIN_SIZE, fitPx))
}

#' The width, px, that strips of more than two lines take from the panels
#'
#' PLOT_FURNITURE_PX was measured with strips of two lines.  The strips share
#' one column, as wide as the strip with the most lines, so each line past the
#' second narrows every panel, and with the fixed aspect ratio shortens it:
#' an inhaled agent's strip with both of its lines drawn ("Sevoflurane %",
#' "(End-tidal,", "VRG and Brain)"), or a name broken by wrapStripLabel().
#' simulationPlot() takes this from the width it hands stripTextSize(), so the
#' strips' text is made small enough for the shorter panels.
#' @param labels the strip labels as drawn, lines separated by "\n"
#' @returns pixels, 0 where no strip has more than two lines
#' @noRd
stripExtraLinesPx <- function(labels) {
  lines <- lengths(strsplit(as.character(labels), "\n", fixed = TRUE))
  extra <- max(c(lines, 0L), na.rm = TRUE) - STRIP_LINES_MEASURED
  max(extra, 0) * STRIP_EXTRA_LINE_EM * STRIP_TEXT_MAX_SIZE
}

#' The height of simulationPlot()'s panels, px, as stripTextSize() estimates
#' it: the fixed aspect ratio times the width left for the panels, and no
#' more than the Y axis height less the gap between panels
#' @noRd
stripPanelPx <- function(yAxisHeight, aspect, plotWidth) {
  min(yAxisHeight - PANEL_SPACING_PX,
      aspect * max(plotWidth - PLOT_FURNITURE_PX, 1))
}

#' The most characters a strip line can hold on a panel panelPx tall at the
#' smallest strip size, STRIP_TEXT_MIN_SIZE (at least 1)
#' @noRd
stripLineChars <- function(panelPx) {
  max(1L, floor(STRIP_PANEL_SHARE * panelPx / (STRIP_TEXT_MIN_SIZE * STRIP_CHAR_EM)))
}

#' Break the lines of strip labels that are longer than maxChars
#'
#' A drug name too long for its panel even at STRIP_TEXT_MIN_SIZE
#' ("levodopaEntacaponeIntestinalGel", 31 characters, on a 128 px panel that
#' holds 20) is broken where a word ends: at a space, or between a lower-case
#' letter and the capital that starts the next word of a camel-case name.
#' Words are packed greedily onto lines of at most maxChars; a single word
#' longer than that keeps its own line, never cut.  Lines that fit are left
#' alone.
#' @param labels strip labels, lines separated by "\n"
#' @param maxChars the longest line wanted
#' @returns the labels, with the long lines broken
#' @noRd
wrapStripLabel <- function(labels, maxChars) {
  wrapLine <- function(line) {
    if (nchar(line) <= maxChars) return(line)
    marked <- gsub("([a-z])([A-Z])", "\\1\001\\2", line)
    marked <- gsub(" ", " \001", marked, fixed = TRUE)
    words <- strsplit(marked, "\001", fixed = TRUE)[[1]]
    out <- character(0)
    current <- ""
    for (word in words) {
      if (nzchar(current) && nchar(trimws(paste0(current, word))) > maxChars) {
        out <- c(out, trimws(current))
        current <- word
      } else {
        current <- paste0(current, word)
      }
    }
    paste(c(out, trimws(current)), collapse = "\n")
  }
  vapply(as.character(labels), function(label) {
    lines <- strsplit(label, "\n", fixed = TRUE)[[1]]
    paste(vapply(lines, wrapLine, character(1)), collapse = "\n")
  }, character(1), USE.NAMES = FALSE)
}


# The legend's names of the plasma and effect-site lines, where an inhaled
# agent's (or the MAC panel's) are among them: its end-tidal gas and its
# vessel-rich group, in the words its strip uses (GAS_SITE_NAMES;
# `effectSite` is gasEffectSiteShown()'s, "Brain" where the cardiac output has
# split the group)
gasLegendLabels <- function(plotResults, effectSite = GAS_SITE_NAMES[["Effect Site"]])
{
  drug <- as.character(plotResults$Drug)
  site <- as.character(plotResults$Site)
  lines <- site %in% c("Plasma", "Effect Site")
  gas <- lines & (isGasDrug(drug) | drug == "MAC")
  if (!any(gas)) return(ggplot2::waiver())
  endTidal <- GAS_SITE_NAMES[["Plasma"]]
  names <- if (any(lines & !gas))
    c(Plasma = paste0("Plasma (gas: ", tolower(endTidal), ")"),
      `Effect Site` = paste0("Effect site", gasLegendBreak(effectSite), "(gas: ",
                             gasSiteInSentence(effectSite), ")"))
  else c(Plasma = endTidal, `Effect Site` = effectSite)
  function(breaks) ifelse(breaks %in% names(names), names[breaks], breaks)
}

# Between "Effect site" and its "(gas: ...)" in the legend beside intravenous
# drugs: a space, or a line break where the whole would be the legend's
# widest entry by far.  The legend takes its width from the panels, and
# "Effect site (gas: VRG and brain)" on one line, 32 characters against the
# 23 of "Plasma (gas: end-tidal)", took about a sixth of a 584 px plot's
# panel width (measured 2027-01-02).
GAS_LEGEND_LINE_CHARS <- 24
gasLegendBreak <- function(effectSite)
{
  whole <- paste0("Effect site (gas: ", gasSiteInSentence(effectSite), ")")
  if (nchar(whole) > GAS_LEGEND_LINE_CHARS) "\n" else " "
}
