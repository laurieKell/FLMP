## ================================================================
## Truth and Kobe state
## ================================================================

#' Compute truth and Kobe state from forward-projected stock
#'
#' Calculates F/Fmsy and B/Bmsy ratios and classifies stock status into
#' Kobe quadrants (green, overfishing, overfished, both).
#'
#' @param stockFwd FLStock object from forward projection
#' @param Fmsy Numeric, Fmsy reference point
#' @param Bmsy Numeric, Bmsy reference point
#'
#' @return Data frame with F/Fmsy, B/Bmsy, and Kobe quadrant classifications
#'
#' @examples
#' \dontrun{
#' truthDf = computeTruthKobe(stockFwd, Fmsy = 0.3, Bmsy = 100000)
#' }
#'
#' @export
computeTruthKobe = function(stockFwd, Fmsy, Bmsy) {
  Ff    = fbar(stockFwd)
  Bb    = ssb(stockFwd)
  FfFmsy = Ff / Fmsy
  BbBmsy = Bb / Bmsy

  truthDf = as.data.frame(FfFmsy)
  names(truthDf)[names(truthDf) == "data"] = "FfFmsy"

  truthDf = truthDf %>%
    dplyr::left_join(
      as.data.frame(BbBmsy) %>% dplyr::rename(BbBmsy = data),
      by = c("year", "unit", "season", "area", "iter")
    ) %>%
    dplyr::mutate(
      overfishing = FfFmsy > 1,
      overfished  = BbBmsy < 1,
      green       = (!overfishing & !overfished),
      quadrant = dplyr::case_when(
        !overfishing & !overfished ~ "K1_green",
        overfishing  & !overfished ~ "K2_overfishing",
        overfishing  &  overfished ~ "K3_both",
        !overfishing &  overfished ~ "K4_overfished",
        TRUE ~ NA_character_
      )
    )

  truthDf
}
