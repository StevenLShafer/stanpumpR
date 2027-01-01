# -----------------------------------------------------------------------------
# Combination products: one dose-table entry, drawn as its components
# -----------------------------------------------------------------------------
# Steven L. Shafer, 2026-11-24: "For Coartem, both components are active.
# Both should appear. However, for combination products where one of the
# moieties exists solely to change the clinical efficacy of the other
# moiety, only show the clinically active moiety." and, for Coartem, "draw
# both. Build it with Coartem."
#
# A product whose components are each a drug with an effect of its own is
# entered in the dose table under the product's name, in the product's own
# unit (Coartem: tablets of 20 mg artemether and 120 mg lumefantrine), and
# simulated and drawn as its components, each from its own library model, in
# its own panel.  A product with only one active component (Zosyn, Zerbaxa)
# is a product here too, with one component drawn, whose source's model
# carries the effect of the other moiety (docs/library-expansion/README.md, "Which moieties a
# combination product draws").
#
# Where the rows are rewritten.  The committed dose table keeps the product,
# because that is what the user typed: the dose grid, Edit doses, Stop, Skip
# next dose, the export's dose sheet and the bookmark all read it.  What the
# simulation reads is rewritten into one row per component by
# expandCombinationProducts(): in the app at doseTableIV() (R/app_server.R),
# the one feed of drugs(), the Bayesian update and the Visualizer, and in the
# Shiny-free path at the top of simulateDrugsWithCovariates(), which the
# Simulation API also reaches.  A row of 0 (Stop, Skip next dose, a scheduled
# 0 that ends a schedule) becomes a 0 for every component, so the schedule
# rules of R/scheduled.R hold for each.  The schedule's suffix is kept, so
# "4 tablet PO bid" becomes "80 mg PO bid" of artemether and "480 mg PO bid"
# of lumefantrine, which simCpCe() repeats as it does any scheduled dose.
#
# The other way: a click on a component's panel (or on a metabolite of one,
# which formedMetaboliteParent() first maps to its parent) acts on the
# product, through combinationProductOf().
#
# The components have library rows with no dose units and no Category, as a
# metabolite-only drug has, so they are not offered on their own: artemether
# and lumefantrine are given in the United States only as Coartem
# (docs/library-expansion/combination-only.csv).
# -----------------------------------------------------------------------------

#' The combination products whose components are drawn separately
#'
#' Each entry is one of two kinds.  A product dosed in units of its own
#' (Coartem) has `unit`, the word that stands for one unit of the product in
#' its dose units ("tablet" in "tablet PO"), and `components`, mg of each
#' component drug in one unit of the product.  A product labelled and dosed
#' by the combined weight of its ingredients (Zerbaxa: "1.5 g" is 1 g
#' ceftolozane and 0.5 g tazobactam) has `shares`, the fraction of the
#' product's weight that is each drawn component; it is dosed in the
#' ordinary mass units (g, mg/kg, g/hr, and their schedules), each of which
#' its component receives unchanged with the dose times its share.  A
#' product with shares may name its own `doseUnits` (Kcentra: IU/kg and IU of
#' factor IX), with `dosedIn` and `shareUnit` for its messages and help page;
#' its shares are then IU of each component per IU of the dosing factor.
#' Either kind is named by the component's library name.
#'
#' A product with one drawn component (Zerbaxa) is still a product here: its
#' beta-lactamase inhibitor is not drawn (docs/library-expansion/README.md,
#' "Which moieties a combination product draws"), and the expansion is what
#' lets the drug be the product, as Steven L. Shafer named it, while its
#' panel is labelled with the moiety drawn (2026-11-18, "Use Zerbaxa and
#' Avycaz too"; "The PK should be labelled piperacillin", for Zosyn).
#' @keywords internal
COMBINATION_PRODUCTS <- list(
  Coartem = list(
    unit = "tablet",
    # Coartem label, section 11: "Each Coartem Tablet contains 20 mg of
    # artemether and 120 mg of lumefantrine."
    components = c(artemether = 20, lumefantrine = 120)
  ),
  Biktarvy = list(
    unit = "tablet",
    # Biktarvy label (NDA 210251, DailyMed 2026-09-14), section 3: "50 mg of
    # bictegravir (BIC) (equivalent to 52.5 mg of bictegravir sodium), 200 mg
    # of emtricitabine (FTC), and 25 mg of tenofovir alafenamide (TAF)".  All
    # three are drawn, with the tenofovir TAF forms (2026-11-30).  The
    # children's 30/120/15 mg tablet is 0.6 of this one, component for
    # component.
    components = c(bictegravir = 50, emtricitabine = 200, tenofovirAlafenamide = 25)
  ),
  Yaz = list(
    unit = "tablet",
    # Yaz label (NDA 021676, DailyMed 2025-08-14), section 3: "24 light pink
    # tablets, each containing 3 mg drospirenone and 0.02 mg ethinyl
    # estradiol" and four inert tablets.  Both are drawn, each having an
    # effect of its own (R/drugs_ethinylEstradiol.R, Reif 2013; 2026-12-02).
    # An inert tablet is a day with no row, or a 0 that ends the schedule.
    components = c(drospirenone = 3, ethinylEstradiol = 0.02)
  ),
  Yasmin = list(
    unit = "tablet",
    # Yasmin label (NDA 021098, DailyMed 2024-11-22), section 3: 21 active
    # tablets "each containing 3 mg drospirenone and 0.03 mg ethinyl
    # estradiol" and seven inert tablets.  The same models as Yaz, which were
    # fitted at 0.02 mg of ethinyl estradiol and are linear.
    components = c(drospirenone = 3, ethinylEstradiol = 0.03)
  ),
  Zerbaxa = list(
    # Zerbaxa label (NDA 206829, DailyMed 2026-05-28), section 2: "ZERBAXA
    # 1.5 gram (g) (ceftolozane 1 g and tazobactam 0.5 g)"; the pediatric
    # "30 mg/kg ... Provides 20 mg/kg ceftolozane and 10 mg/kg tazobactam".
    # Tazobactam is not drawn.
    shares = c(ceftolozane = 2 / 3)
  ),
  Avycaz = list(
    # Avycaz label (NDA 206494, DailyMed 2026-08-11), section 2: "AVYCAZ 2.5
    # grams (ceftazidime 2 grams and avibactam 0.5 grams)"; the pediatric
    # "62.5 mg/kg (ceftazidime 50 mg/kg and avibactam 12.5 mg/kg)".
    # Avibactam is not drawn.
    shares = c(ceftazidime = 0.8)
  ),
  Unasyn = list(
    # UNASYN label (Roerig/Pfizer, DailyMed setid 155c7ec0, revised 7/2026,
    # read in full), DESCRIPTION: "Each 1.5 g vial contains ampicillin 1 g and
    # sulbactam 0.5 g (equivalent to 1.063 g ampicillin sodium and 0.547 g
    # sulbactam sodium)" and "Each 3 g vial contains ampicillin 2 g and
    # sulbactam 1 g"; DOSAGE AND ADMINISTRATION: "The recommended adult dosage
    # of UNASYN is 1.5 g (ampicillin 1 g and sulbactam 0.5 g) to 3 g
    # (ampicillin 2 g and sulbactam 1 g) every six hours."  The grams are the
    # base, not the sodium salt, so a dose is entered as prescribed.
    # Sulbactam is not drawn: it is a beta-lactamase inhibitor, and the source
    # of the ampicillin model declined to give it a target of its own
    # ("Because sulbactam itself has no antimicrobial effect ... we did not
    # perform PTA for sulbactam", Reeder 2023).  Added 2026-12-31 for the
    # perioperative antibiotic work; R/drugs_ampicillin.R.
    shares = c(ampicillin = 2 / 3),
    # The mass units and their schedules, as any product with shares takes,
    # AND the 15-minute finite infusion, which is how both the label and the
    # source give it ("Immediately after completion of a 15-minute
    # intravenous infusion of UNASYN, peak serum concentrations ... are
    # attained"; Reeder's own infusions were a median 0.25 h).  Entered as a
    # bolus instead, a 2 g dose peaks about 170 mcg/mL against the label's
    # 109 to 150, the whole difference being the fifteen minutes.  The unit
    # passes through to ampicillin with the dose scaled by the share, and
    # expandFiniteInfusions() rewrites it into a g/hr pair afterwards.
    # Written out rather than built from combinationMassUnits(), which loads
    # after this file, as Bactrim's and Kcentra's are.
    doseUnits = c("g", "g q4h", "g qid", "g tid", "g bid", "g qd",
                  "g over 15 min", "g over 15 min q4h", "g over 15 min qid",
                  "g over 15 min tid",
                  "mg", "mg q4h", "mg qid", "mg tid",
                  "mg/kg", "mg/kg q4h", "mg/kg qid", "mg/kg tid",
                  "g/hr", "mg/hr", "mg/kg/hr"),
    dosedIn = paste("grams of the pair (g, mg, mg/kg, g/hr, and g over 15 min),",
                    "of which two thirds is ampicillin"),
    shareUnit = "mg per mg of ampicillin-sulbactam"
  ),
  Zosyn = list(
    # Zosyn label (Zosyn in Galaxy containers, NDA 050750, DailyMed
    # 2023-03-24), section 3: "4.5 g (piperacillin sodium equivalent to 4 g
    # piperacillin and tazobactam sodium equivalent to 0.5 g tazobactam)";
    # section 2.4: "112.5 mg/kg (100 mg piperacillin and 12.5 mg
    # tazobactam)".  Tazobactam is not drawn.  Steven L. Shafer,
    # 2026-11-18: "Call it Zosyn", "The PK should be labelled piperacillin".
    shares = c(piperacillin = 8 / 9)
  ),
  RECARBRIO = list(
    # RECARBRIO label (NDA 212819, DailyMed 2026-10-23), section 2: "1.25
    # grams (imipenem 500 mg, cilastatin 500 mg, relebactam 250 mg)"; the
    # pediatric "37.5 mg/kg ... Provides 15 mg/kg imipenem".  Cilastatin
    # (which only protects imipenem from renal dehydropeptidase) and
    # relebactam (a beta-lactamase inhibitor) are not drawn.  Imipenem is
    # also a drug of its own (PRIMAXIN, dosed in mg of imipenem); a product
    # was added on Shafer's decision of 2026-11-28 so that RECARBRIO is
    # entered as ordered.
    shares = c(imipenem = 0.4)
  ),
  Bactrim = list(
    # Bactrim (sulfamethoxazole and trimethoprim) label, NDA 017377: tablets
    # of 80 mg trimethoprim and 400 mg sulfamethoxazole, and DS tablets of
    # 160 and 800 mg; the injection (ANDA 212231) holds 16 mg/mL of
    # trimethoprim and 80 mg/mL of sulfamethoxazole, and its Table 1 gives
    # the total daily dose "based on trimethoprim content", infused over 60
    # to 90 minutes.  Dosed in mg of trimethoprim, each bringing
    # 5 mg of sulfamethoxazole (Steven L. Shafer, 2026-12-01: "mg of
    # trimethoprim"); both components are drawn, each having an effect of
    # its own.  R/drugs_trimethoprim.R.
    shares = c(trimethoprim = 1, sulfamethoxazole = 5),
    doseUnits = c("mg PO", "mg PO bid", "mg PO qd", "mg", "mg/kg", "mg/hr",
                  "mg/kg/hr", "mg tid", "mg qid", "mg q4h", "mg/kg tid", "mg/kg qid",
                  "mg/kg q4h"),
    dosedIn = "mg of trimethoprim (mg PO, mg, mg/kg, mg/hr, mg/kg/hr)",
    shareUnit = "mg per mg of trimethoprim"
  ),
  Paxlovid = list(
    # Paxlovid label (NDA 217188, DailyMed, revised 2/2026), section 2.2:
    # "300 mg nirmatrelvir (two 150 mg tablets) with 100 mg ritonavir (one
    # 100 mg tablet)", twice daily for 5 days, the dose halved in moderate
    # renal impairment.  It is prescribed and dosed by its nirmatrelvir, so
    # a dose is entered in mg of nirmatrelvir, which nirmatrelvir receives
    # whole.  Ritonavir, which only inhibits nirmatrelvir's metabolism, is
    # not drawn (Steven L. Shafer, 2026-11-24: "paxlovid should only show
    # nirmatrelvir, not ritonivir").
    shares = c(nirmatrelvir = 1),
    doseUnits = c("mg PO", "mg PO bid", "mg PO qd"),
    dosedIn = "mg of nirmatrelvir (mg PO, mg PO bid, mg PO qd)",
    shareUnit = "mg per mg of nirmatrelvir entered"
  ),
  Kaletra = list(
    # Kaletra label (NDA 021906 and 021251, DailyMed, revised 7/2026),
    # section 2.3: "400 mg/100 mg (2 tablets) twice daily" or 800 mg/200 mg
    # once daily, and 500/125 or 520/130 mg twice daily with efavirenz,
    # nevirapine or nelfinavir.  It is prescribed and dosed by its lopinavir,
    # so a dose is entered in mg of lopinavir, which lopinavir receives
    # whole.  Ritonavir, there only to block lopinavir's metabolism, is not
    # drawn (the rule Shafer gave for Paxlovid on 2026-11-24, which
    # docs/library-expansion/README.md states for boosters).
    shares = c(lopinavir = 1),
    doseUnits = c("mg PO", "mg PO bid", "mg PO qd"),
    dosedIn = "mg of lopinavir (mg PO, mg PO bid, mg PO qd)",
    shareUnit = "mg per mg of lopinavir entered"
  ),
  Augmentin = list(
    # Augmentin (amoxicillin/clavulanate potassium) label (USAntibiotics, NDA
    # 050575, rev. 9/2026): adults 500/125 mg every 12 or 8 hours, or
    # 875/125 mg every 12 hours; children by weight in mg/kg of amoxicillin.
    # Prescribed and dosed by its amoxicillin, so a dose is entered in mg of
    # amoxicillin, which amoxicillin receives whole.  Clavulanate, which only
    # protects amoxicillin from beta-lactamases, is not drawn (Steven L.
    # Shafer, 2026-11-23: "Clavulanate isn't given as a drug by itself, so it
    # should not be included in stanpumpR").  R/drugs_amoxicillin.R, whose
    # oral model serves both products.
    shares = c(amoxicillin = 1),
    doseUnits = c("mg PO", "mg PO bid", "mg PO tid", "mg/kg PO", "mg/kg PO bid",
                  "mg/kg PO tid"),
    dosedIn = "mg of amoxicillin (mg PO, mg PO bid, mg PO tid, mg/kg PO, mg/kg PO bid, mg/kg PO tid)",
    shareUnit = "mg per mg of amoxicillin entered"
  ),
  Kcentra = list(
    # Kcentra (four-factor prothrombin complex concentrate, BLA 125421) is
    # dosed in units of factor IX (label section 2, "units/kg of Factor IX");
    # each factor receives its own IU per IU of factor IX, Table 1 of
    # Ostermann 2007, the composition of three batches in IU/mL (Steven L.
    # Shafer, 2026-11-29: "Ostermann Table 1"), R/prothrombinComplex.R.
    # Proteins C and S are not drawn (Shafer, 2026-11-29).  The same numbers
    # are PCC_COMPOSITION (R/prothrombinComplex.R, which loads after this
    # file; test-drugs-kcentra.R holds the two together).
    shares = c(factorII = 31.0, factorVII = 16.2, factorIX = 28.9, factorX = 40.5) / 28.9,
    doseUnits = c("IU/kg", "IU", "IU/kg/hr", "IU/hr"),
    dosedIn = "units of factor IX (IU/kg, IU, IU/kg/hr, IU/hr)",
    shareUnit = "IU per IU of factor IX"
  )
)

#' Is a combination product dosed by the combined weight of its ingredients?
#' @param product a product's name
#' @returns TRUE for a product with `shares` (Zerbaxa), FALSE otherwise
#' @keywords internal
combinationByMass <- function(product)
{
  isTRUE(isCombinationProduct(product)) && !is.null(COMBINATION_PRODUCTS[[product]]$shares)
}

#' How much of each component one unit of the product carries
#'
#' @param product a product's name
#' @returns a named vector: mg per unit of the product (`components`), or
#'   the fraction of the product's weight (`shares`)
#' @keywords internal
combinationAmounts <- function(product)
{
  spec <- COMBINATION_PRODUCTS[[product]]
  if (!is.null(spec$shares)) spec$shares else spec$components
}

#' The mass units a product dosed by weight is offered in, with schedules
#' @keywords internal
combinationMassUnits <- function()
{
  c(bolusUnits, infusionUnits,
    as.vector(outer(bolusUnits, names(SCHEDULE_INTERVALS), paste)))
}

#' The units a product with shares is dosed in
#' @param product a product's name, one with `shares`
#' @returns its own `doseUnits`, or the mass units and their schedules
#' @keywords internal
combinationByMassUnits <- function(product)
{
  own <- COMBINATION_PRODUCTS[[product]]$doseUnits
  if (is.null(own)) combinationMassUnits() else own
}

#' Is this a combination product drawn as its components?
#' @param drug drug names
#' @returns a logical vector
#' @keywords internal
isCombinationProduct <- function(drug)
{
  !is.na(drug) & drug %in% names(COMBINATION_PRODUCTS)
}

#' The component drugs of a combination product
#' @param product a product's name
#' @returns the component drugs' names, or character(0)
#' @keywords internal
combinationComponents <- function(product)
{
  if (length(product) != 1 || !isTRUE(isCombinationProduct(product)))
    return(character(0))
  names(combinationAmounts(product))
}

#' Drug names with each combination product replaced by its components
#'
#' For what asks which drugs are simulated (the Patient Profile fields a
#' drug reads, the drugs a level can be measured for) from the names the
#' user typed.
#' @param drugs drug names
#' @returns the names, products replaced in place, without repeats
#' @keywords internal
combinationExpandDrugNames <- function(drugs)
{
  drugs <- as.character(drugs)
  unique(unlist(lapply(drugs, function(d)
    if (isTRUE(isCombinationProduct(d))) combinationComponents(d) else d),
    use.names = FALSE))
}

#' The combination product a drug is a component of
#'
#' @param drug drug names
#' @returns for each, the product it is a component of, or NA
#' @keywords internal
combinationProductFor <- function(drug)
{
  vapply(as.character(drug), function(d) {
    for (product in names(COMBINATION_PRODUCTS))
      if (isTRUE(d %in% combinationComponents(product))) return(product)
    NA_character_
  }, character(1), USE.NAMES = FALSE)
}

#' The combination product a component was given in
#'
#' @param drug a drug name, as a panel or series names it
#' @param doseTable the dose table the user holds (with products, not
#'   expanded)
#' @returns the product in `doseTable` that `drug` is a component of, where
#'   `drug` is not itself in `doseTable`; otherwise `drug`, unchanged
#' @keywords internal
combinationProductOf <- function(drug, doseTable)
{
  if (length(drug) != 1 || is.na(drug) || is.null(doseTable)) return(drug)
  held <- as.character(doseTable$Drug)
  if (drug %in% held) return(drug)
  for (product in intersect(names(COMBINATION_PRODUCTS), held))
    if (drug %in% combinationComponents(product)) return(product)
  drug
}

#' Is this a unit a combination product can be dosed in?
#'
#' For a product with a unit word, only that word leads it ("tablet PO",
#' "tablet PO bid"): a mass unit would hand each component the product's
#' dose.  For a product dosed by weight (Zerbaxa), the ordinary mass units
#' and their schedules; a TCI target, which names a concentration of no one
#' component, is not one of them.
#' @param product a product's name
#' @param units dose units
#' @returns a logical vector
#' @keywords internal
combinationUnitOk <- function(product, units)
{
  if (combinationByMass(product))
    return(as.character(units) %in%
             combinationByMassUnits(product))
  startsWith(as.character(units), paste0(COMBINATION_PRODUCTS[[product]]$unit, " "))
}

#' What a combination product is dosed in, for a message
#' @param product a product's name
#' @returns e.g. "tablets", or "units of mass (g, mg/kg, g/hr)"
#' @keywords internal
combinationDosedIn <- function(product)
{
  if (combinationByMass(product))
    (if (is.null(COMBINATION_PRODUCTS[[product]]$dosedIn)) "units of mass (g, mg/kg, g/hr)" else
       COMBINATION_PRODUCTS[[product]]$dosedIn) else
    paste0(COMBINATION_PRODUCTS[[product]]$unit, "s")
}

#' Why a unit added to a combination product cannot be simulated, or ""
#'
#' The Drug Library's check of a new unit (drugLibraryUnitProblems()): the
#' product's dose row is expanded and each component must show a
#' concentration.
#' @param product the product's name
#' @param DT a one-row dose table of the product
#' @param library the drug library the simulation reads
#' @param events an empty event table
#' @returns "" when every component moves, else the reason
#' @keywords internal
combinationUnitProblem <- function(product, DT, library, events)
{
  DT <- expandCombinationProducts(DT)
  drugs <- recalculatePK(NULL, library, DT, age = 35, weight = 70, height = 170, sex = "male")
  sims <- processdoseTable(DT, events, drugs, MINS_PER_DAY, FALSE)
  still <- Filter(function(d) !any(is.finite(sims[[d]]$wide$Plasma) & sims[[d]]$wide$Plasma > 0),
                  combinationComponents(product))
  if (length(still)) paste("no concentration of", paste(still, collapse = " or "),
                           "follows a dose") else ""
}

#' A combination product's unit rewritten as its component's
#'
#' "tablet PO" becomes "mg PO" and "tablet PO bid" "mg PO bid": the product's
#' unit word, which leads the unit, is replaced by mg.
#' @param units the product's dose units
#' @param unitWord the product's unit word
#' @returns the component's dose units
#' @keywords internal
combinationComponentUnits <- function(units, unitWord)
{
  units <- as.character(units)
  lead <- paste0(unitWord, " ")
  ok <- startsWith(units, lead)
  units[ok] <- paste0("mg ", substring(units[ok], nchar(lead) + 1L))
  units
}

#' Rewrite each combination product's rows as rows of its components
#'
#' @param DT a dose table (Drug, Time, Dose, Units, and any other columns,
#'   which each component row keeps)
#' @returns the table with every product row replaced by one row per
#'   component, the dose in mg of that component; a table without products
#'   is returned unchanged
#' @keywords internal
expandCombinationProducts <- function(DT)
{
  if (is.null(DT) || !is.data.frame(DT) || nrow(DT) == 0 ||
      !("Drug" %in% names(DT))) return(DT)
  isProduct <- isCombinationProduct(as.character(DT$Drug))
  if (!any(isProduct)) return(DT)

  keep <- DT[!isProduct, , drop = FALSE]
  pieces <- list(keep)
  for (product in unique(as.character(DT$Drug[isProduct])))
  {
    spec <- COMBINATION_PRODUCTS[[product]]
    rows <- DT[!is.na(DT$Drug) & DT$Drug == product, , drop = FALSE]
    # Only the product's own unit word can be split into mg of each component
    wrong <- !(combinationUnitOk(product, rows$Units) %in% TRUE)
    if (any(wrong))
      stop(product, " is dosed in ", combinationDosedIn(product), ", not in ",
           paste(unique(as.character(rows$Units[wrong])), collapse = ", "), ".", call. = FALSE)
    amounts <- combinationAmounts(product)
    for (component in names(amounts))
    {
      part <- rows
      part$Drug <- component
      part$Dose <- as.numeric(rows$Dose) * amounts[[component]]
      # A product dosed by weight hands each component the same unit
      units <- if (combinationByMass(product)) as.character(rows$Units) else
        combinationComponentUnits(rows$Units, spec$unit)
      part$Units <- if (is.factor(rows$Units)) factor(units) else units
      # A product's stop (a 0) at the time a standalone row of the same
      # component restarts the same dosing stream (the same units: Biktarvy
      # "tablet PO qd" becomes "mg PO qd", and tenofovir alafenamide alone is
      # entered "mg PO qd") is dropped.  Switching at day 7 writes both, and
      # the product's 0, sorted after the standalone row, was the last
      # entered at that time and cancelled the new schedule (Devin on #1068);
      # the standalone start already ends the product's schedule
      # (R/scheduled.R).  A standalone row in other units (a one-off oral
      # dose, a bolus beside an infusion) does not end the product's stream,
      # so its stop is kept (CodeRabbit on #1068).  A standalone SCHEDULED
      # start in the same lane (scheduleLane(), R/scheduled.R) restarts the
      # stream too, in other units: Augmentin "0 mg PO bid" beside amoxicillin
      # "500 mg PO tid" at one time share the oral regimen's lane, where the
      # product's stop, the last row at that time, dropped the tid schedule
      # whole (CodeRabbit on #1158).
      starts <- keep[!is.na(keep$Drug) & keep$Drug == component &
                       suppressWarnings(as.numeric(keep$Dose)) > 0, , drop = FALSE]
      sameStream <- function(t, u) {
        a <- suppressWarnings(as.numeric(t))
        b <- suppressWarnings(as.numeric(starts$Time))
        at <- if (is.na(a)) as.character(starts$Time) == as.character(t) else b %in% a
        sameUnits <- as.character(starts$Units) == as.character(u)
        sameLane <- isScheduledUnit(u) & isScheduledUnit(starts$Units) &
          scheduleLane(starts$Units) == scheduleLane(u)
        any(at & (sameUnits | sameLane))
      }
      stopped <- (suppressWarnings(as.numeric(part$Dose)) %in% 0) &
        as.logical(mapply(sameStream, part$Time, part$Units, USE.NAMES = FALSE))
      part <- part[!stopped, , drop = FALSE]
      pieces[[length(pieces) + 1L]] <- part
    }
  }
  out <- do.call(rbind, pieces)
  # Each drug's rows in time order, as doseTableClean() leaves them.
  timeOrder <- suppressWarnings(as.numeric(out$Time))
  out <- out[order(as.character(out$Drug), timeOrder), , drop = FALSE]
  rownames(out) <- NULL
  out
}

#' The drug the Visualizer draws for a dose-table drug
#'
#' A product with one drawn component (Zosyn, Zerbaxa, Avycaz, RECARBRIO) is
#' drawn as that component, so its dose dialog's Visualizer draws the
#' component; any other drug, a product of several components included, is
#' itself.
#' @param drug a dose-table drug's name
#' @returns a drug name
#' @keywords internal
viewerDrawnDrug <- function(drug)
{
  if (length(drug) != 1 || !isTRUE(isCombinationProduct(drug))) return(drug)
  components <- combinationComponents(drug)
  if (length(components) == 1) components else drug
}
