# -----------------------------------------------------------------------------
# Noresketamine (S(+)-norketamine), esketamine's metabolite: Perez-Ruixo 2021
# -----------------------------------------------------------------------------
# Perez-Ruixo C et al.  Clin Pharmacokinet 2021;60:501-516, PMID 33128208;
# see the header of R/drugs_esketamine.R, which builds both moieties from one
# set of parameters (esketamineParameters()).
#
# Formed from esketamine and not dosed: esketamine's hepatic compartment
# converts it at kmet 2.77 /h, and the source fitted it as two compartments
# with APPARENT parameters (Table 3, PDF p9, printed 509): Vcn/F 70.0 L,
# Vpn/F 115 L, CLn/F 38.0 L/h (x 0.81 in Asian patients), Q3/F 26.1 L/h.
# "Apparent" because no noresketamine was given, so the fraction of kmet's
# flux that becomes measured noresketamine is not identified; the curve the
# model draws is what those apparent volumes give with the whole of that
# flux, which is how the source fitted it.
#
# Body size and race as for esketamine (its header).  No band: no
# therapeutic range is established.  On these values its terminal
# half-life is 5.8 h (derived), against the text's 7.5 h, and Table 4's
# 24-hour areas are 29 to 36% below what they give, though its peaks agree
# within 0.4% (R/drugs_esketamine.R, header).
# -----------------------------------------------------------------------------

#' Noresketamine, esketamine's metabolite (Perez-Ruixo 2021)
#'
#' Formed from esketamine and not dosed directly; drawn by the parent's
#' transit chain.  Its own disposition, two compartments with apparent
#' parameters; see the header of \code{R/drugs_noresketamine.R}.
#'
#' @inheritParams esketamine
#' @returns a list in the shape \code{getDrugPK()} expects
#' @export
noresketamine <- function(weight, height, age, sex, adjustToFFM = TRUE,
                          race = RACE_DEFAULT)
{
  m <- esketamineParameters(weight, height, age, sex, adjustToFFM, race)$metabolite
  default <- list(
    v1  = m$v,
    v2  = m$v * m$k12 / m$k21,
    v3  = 1,
    cl1 = m$kel * m$v,
    cl2 = m$k12 * m$v,
    cl3 = 0
  )
  events <- c(PK_EVENT_DEFAULT)
  PK <- sapply(events, function(x) list(get0(x)))

  list(
    PK = PK,
    tPeak = 0,          # no effect site of its own
    MEAC = 0,
    typical = 0,        # no established therapeutic plasma range
    upperTypical = 0,
    lowerTypical = 0,
    reference = paste0(
      "Perez-Ruixo C, Rossenu S, Zannikos P, et al. Population pharmacokinetics ",
      "of esketamine nasal spray and its metabolite noresketamine in healthy ",
      "subjects and patients with treatment-resistant depression. Clin ",
      "Pharmacokinet 2021;60:501-516. THE METABOLITE OF ESKETAMINE, formed and ",
      "not dosed: esketamine's hepatic compartment converts it at 2.77 /h; two ",
      "compartments, apparent: Vcn/F 70.0 L, Vpn/F 115 L, CLn/F 38.0 L/h, Q3/F ",
      "26.1 L/h. https://doi.org/10.1007/s40262-020-00953-4")
  )
}
