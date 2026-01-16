## ================================================================
## Indicators and trends (ebiomass, abi, SSB, biomass excl age-1)
## ================================================================

#' Build indicators and trends from forward-projected stock
#'
#' Computes various biomass indicators (exploitable biomass, SSB, biomass
#' excluding age-1, ABI) and catch/biomass ratios, along with their trends.
#'
#' @param stockFwd FLStock object from forward projection
#' @param eqlObj FLEquilibrium object
#' @param truthDf Data frame with truth/Kobe state information
#'
#' @return List with two data frames: dat (all data) and datTrend (trend data)
#'
#' @export
buildIndicatorsAndTrends = function(stockFwd, eqlObj, truthDf) {
  stockN   = stock.n(stockFwd)
  stockW   = stock.wt(stockFwd)
  catchTot = catch(stockFwd)
  ssbQuant = ssb(stockFwd)

  ageMin = range(stockFwd)["min"]
  ageMax = range(stockFwd)["max"]

  exploitBiomassQuant = ebiomass(stockFwd)

  biomassExclAge1Quant =
    quantSums(stockN[ac((ageMin + 1):ageMax), ] *
              stockW[ac((ageMin + 1):ageMax), ])

  abiQuant = abi(stockFwd, eqlObj)

  catchDf = as.data.frame(catchTot) %>%
    dplyr::group_by(year, iter) %>%
    dplyr::summarise(Icatch = sum(data), .groups = "drop")

  exploitBiomassDf = as.data.frame(exploitBiomassQuant) %>%
    dplyr::rename(exploitBiomass = data) %>%
    dplyr::group_by(year, iter) %>%
    dplyr::summarise(exploitBiomass = sum(exploitBiomass), .groups = "drop")

  ssbDf = as.data.frame(ssbQuant) %>%
    dplyr::rename(ssb = data) %>%
    dplyr::group_by(year, iter) %>%
    dplyr::summarise(ssb = sum(ssb), .groups = "drop")

  biomassExclAge1Df = as.data.frame(biomassExclAge1Quant) %>%
    dplyr::rename(biomassExclAge1 = data) %>%
    dplyr::group_by(year, iter) %>%
    dplyr::summarise(biomassExclAge1 = sum(biomassExclAge1), .groups = "drop")

  abiDf = as.data.frame(abiQuant) %>%
    dplyr::rename(abi = data) %>%
    dplyr::group_by(year, iter) %>%
    dplyr::summarise(abi = sum(abi), .groups = "drop")

  indDf = catchDf %>%
    dplyr::left_join(exploitBiomassDf,  by = c("year", "iter")) %>%
    dplyr::left_join(ssbDf,             by = c("year", "iter")) %>%
    dplyr::left_join(biomassExclAge1Df, by = c("year", "iter")) %>%
    dplyr::left_join(abiDf,             by = c("year", "iter")) %>%
    dplyr::mutate(
      IexploitBiomass   = exploitBiomass,
      Issb              = ssb,
      IbiomassExclAge1  = biomassExclAge1,
      Iabi              = abi,
      CIexploitBiomass  = Icatch / exploitBiomass,
      CIssb             = Icatch / ssb,
      CIbiomassExclAge1 = Icatch / biomassExclAge1,
      CIabi             = Icatch / abi
    )

  indTrendDf = indDf %>%
    dplyr::arrange(iter, year) %>%
    dplyr::group_by(iter) %>%
    dplyr::mutate(
      dIcatch            = Icatch - dplyr::lag(Icatch),
      dIexploitBiomass   = IexploitBiomass - dplyr::lag(IexploitBiomass),
      dIssb              = Issb - dplyr::lag(Issb),
      dIbiomassExclAge1  = IbiomassExclAge1 - dplyr::lag(IbiomassExclAge1),
      dIabi              = Iabi - dplyr::lag(Iabi),
      dCIexploitBiomass  = CIexploitBiomass - dplyr::lag(CIexploitBiomass),
      dCIssb             = CIssb - dplyr::lag(CIssb),
      dCIbiomassExclAge1 = CIbiomassExclAge1 - dplyr::lag(CIbiomassExclAge1),
      dCIabi             = CIabi - dplyr::lag(CIabi)
    ) %>%
    dplyr::ungroup()

  dat = truthDf %>%
    dplyr::select(year, iter, FfFmsy, BbBmsy,
                  overfishing, overfished, green, quadrant) %>%
    dplyr::left_join(indTrendDf, by = c("year", "iter")) %>%
    dplyr::filter(!is.na(dIcatch))

  dat = dat %>%
    dplyr::arrange(iter, year) %>%
    dplyr::group_by(iter) %>%
    dplyr::mutate(
      FfFmsyPrev = dplyr::lag(FfFmsy),
      BbBmsyPrev = dplyr::lag(BbBmsy),
      improving  = (FfFmsy < FfFmsyPrev) & (BbBmsy > BbBmsyPrev)
    ) %>%
    dplyr::ungroup()

  datTrend = dat %>%
    dplyr::filter(!is.na(FfFmsyPrev), !is.na(BbBmsyPrev))

  list(dat = dat, datTrend = datTrend)
}
