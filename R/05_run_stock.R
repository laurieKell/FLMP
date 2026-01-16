## ================================================================
## Single-stock driver (FLMP)
## ================================================================

#' Run FLMP analysis for a single stock
#'
#' Main function to run empirical management procedure evaluation for a single stock.
#' Projects stock under AR(1) stochastic F paths, Fmsy reference, and optionally
#' ICES HCR, then computes indicators and skill metrics.
#'
#' @param stock FLStock object
#' @param stockName Character, name of the stock
#' @param projYears Numeric vector of projection years
#' @param nIter Integer, number of iterations (default 200)
#' @param nScen Integer, number of F scenarios (default 5)
#' @param rhoF Numeric, AR(1) correlation parameter (default 0.7)
#' @param sdF Numeric, AR(1) standard deviation (default 0.1)
#' @param maxLag Integer, maximum lag for indicators (default 3)
#' @param seed Integer, random seed (default 123)
#' @param doFmsyRef Logical, run Fmsy reference projection (default TRUE)
#' @param doIcesHcr Logical, run ICES HCR projection (default FALSE)
#' @param icesHcrFun Function, ICES HCR implementation (default NULL)
#' @param ... Additional arguments passed to icesHcrFun
#'
#' @return List with all results including forward projections, truth data,
#'   indicators, and skill summaries
#'
#' @export
runOneStock = function(stock,
                       stockName,
                       projYears,
                       nIter     = 200,
                       nScen     = 5,
                       rhoF      = 0.7,
                       sdF       = 0.1,
                       maxLag    = 3,
                       seed      = 123,
                       doFmsyRef = TRUE,
                       doIcesHcr = FALSE,
                       icesHcrFun = NULL,
                       ...) {

  nYear = length(projYears)

  # Reference points
  eqlObj = eql(stock)
  eqlObj = brp(eqlObj)
  refTab = refpts(eqlObj)

  Fmsy = c(refTab["fmsy", "harvest"])
  Bmsy = c(refTab["msy",  "ssb"])

  # AR(1) F paths
  stockStoch = propagate(stock, iter = nScen * nIter)

  currentF = mean(as.numeric(fbar(stock)[, ac(max(range(stock)["maxyear"]) - 5:
                                              max(range(stock)["maxyear"]))]))
  meanFVec = seq(0.5 * currentF, 1.5 * currentF, length.out = nScen)

  simAr1 = function(n, rho, sd) {
    eps = rnorm(n, mean = 0, sd = sd * sqrt(1 - rho^2))
    x   = numeric(n)
    x[1] = eps[1] / sqrt(1 - rho^2)
    if (n > 1) for (t in 2:n) x[t] = rho * x[t - 1] + eps[t]
    x
  }

  set.seed(seed)

  scenId   = rep(seq_len(nScen), each = nIter)
  iterId   = rep(seq_len(nIter),   times = nScen)
  iterInfo = data.frame(iter = seq_len(nScen * nIter),
                        scen = scenId,
                        it   = iterId)

  Ftarget = fbar(stockStoch)
  Ftarget[,] = NA

  for (k in seq_len(nScen * nIter)) {
    scenK = iterInfo$scen[k]
    meanF = meanFVec[scenK]
    dev   = simAr1(nYear, rho = rhoF, sd = sdF)
    Fy    = pmax(meanF + dev, 0)
    Ftarget[, ac(projYears), k] = Fy
  }

  stockProj = stf(stockStoch, nyear = nYear, nsim = 1)

  ctrl = fwdControl(
    year     = projYears,
    quantity = "f",
    val      = Ftarget[, ac(projYears)]
  )

  srr = eqlObj@sr
  stockFwd = fwd(stockProj, control = ctrl, sr = srr)

  # Truth and indicators (AR1)
  truthDf = computeTruthKobe(stockFwd, Fmsy = Fmsy, Bmsy = Bmsy)

  indOut   = buildIndicatorsAndTrends(stockFwd, eqlObj, truthDf)
  dat      = indOut$dat
  datTrend = indOut$datTrend

  indicatorSummary = summariseIndicatorSkill(dat, datTrend, paste0(stockName, "_AR1"))
  lagSummaries     = summariseLagSkill(dat, datTrend, paste0(stockName, "_AR1"), maxLag)

  out = list(
    stockName              = stockName,
    eqlObj                 = eqlObj,
    Fmsy                   = Fmsy,
    Bmsy                   = Bmsy,
    stockFwd_ar1           = stockFwd,
    truthDf_ar1            = truthDf,
    dat_ar1                = dat,
    datTrend_ar1           = datTrend,
    indicatorSummary_ar1   = indicatorSummary,
    stateLagSummary_ar1    = lagSummaries$stateLagSummary,
    trendLagSummary_ar1    = lagSummaries$trendLagSummary
  )

  # Fmsy reference
  if (doFmsyRef) {
    refOut   = projectAtFmsy(stock, eqlObj, projYears, nIter = nIter, seed = seed)
    stockRef = refOut$stockFwdRef

    truthRef = computeTruthKobe(stockRef, Fmsy = refOut$Fmsy, Bmsy = Bmsy)
    indRef   = buildIndicatorsAndTrends(stockRef, eqlObj, truthRef)
    datRef   = indRef$dat
    datTrendRef = indRef$datTrend

    indicatorSummaryRef =
      summariseIndicatorSkill(datRef, datTrendRef, paste0(stockName, "_Fmsy"))

    out$stockFwd_Fmsy         = stockRef
    out$truthDf_Fmsy          = truthRef
    out$dat_Fmsy              = datRef
    out$datTrend_Fmsy         = datTrendRef
    out$indicatorSummary_Fmsy = indicatorSummaryRef
  }

  # ICES HCR case
  if (doIcesHcr && !is.null(icesHcrFun)) {
    hcrOut  = projectWithIcesHcr(stock, eqlObj, projYears,
                                 nIter = nIter, icesHcrFun = icesHcrFun,
                                 seed = seed, ...)
    stockHcr = hcrOut$stockFwdHcr

    truthHcr = computeTruthKobe(stockHcr, Fmsy = Fmsy, Bmsy = Bmsy)
    indHcr   = buildIndicatorsAndTrends(stockHcr, eqlObj, truthHcr)
    datHcr   = indHcr$dat
    datTrendHcr = indHcr$datTrend

    indicatorSummaryHcr =
      summariseIndicatorSkill(datHcr, datTrendHcr, paste0(stockName, "_ICESHCR"))

    out$stockFwd_icesHcr         = stockHcr
    out$truthDf_icesHcr          = truthHcr
    out$dat_icesHcr              = datHcr
    out$datTrend_icesHcr         = datTrendHcr
    out$indicatorSummary_icesHcr = indicatorSummaryHcr
  }

  out
}
