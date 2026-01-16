## ================================================================
## Projection modes: Fmsy reference and ICES HCR
## ================================================================

#' Project stock at Fmsy reference
#'
#' @param stock FLStock object
#' @param eqlObj FLEquilibrium object
#' @param projYears Numeric vector of projection years
#' @param nIter Integer, number of iterations (default 200)
#' @param seed Integer, random seed (default 123)
#'
#' @return List with stockFwdRef and Fmsy
#'
#' @export
projectAtFmsy = function(stock, eqlObj, projYears, nIter = 200, seed = 123) {
  set.seed(seed)

  nYear    = length(projYears)
  stockRef = propagate(stock, iter = nIter)

  refTab = refpts(eqlObj)
  Fmsy   = c(refTab["fmsy", "harvest"])

  FbarRef = fbar(stockRef)
  Ftarget = FbarRef
  Ftarget[,] = NA
  Ftarget[, ac(projYears)] = Fmsy

  stockProj = stf(stockRef, nyear = nYear, nsim = 1)

  ctrl = fwdControl(
    year     = projYears,
    quantity = "f",
    val      = Ftarget[, ac(projYears)]
  )

  srr = eqlObj@sr
  stockFwdRef = fwd(stockProj, control = ctrl, sr = srr)

  list(
    stockFwdRef = stockFwdRef,
    Fmsy        = Fmsy
  )
}

#' Project stock using ICES harvest control rule
#'
#' @param stock FLStock object
#' @param eqlObj FLEquilibrium object
#' @param projYears Numeric vector of projection years
#' @param nIter Integer, number of iterations (default 200)
#' @param icesHcrFun Function implementing ICES HCR
#' @param seed Integer, random seed (default 123)
#' @param ... Additional arguments passed to icesHcrFun
#'
#' @return List with stockFwdHcr and refPts
#'
#' @export
projectWithIcesHcr = function(stock,
                              eqlObj,
                              projYears,
                              nIter     = 200,
                              icesHcrFun,
                              seed      = 123,
                              ...) {

  set.seed(seed)

  nYear    = length(projYears)
  stockHcr = propagate(stock, iter = nIter)

  refTab = refpts(eqlObj)
  refPts = list(
    Fmsy = c(refTab["fmsy", "harvest"]),
    Bmsy = c(refTab["msy",  "ssb"]),
    Blim = c(refTab["blim", "ssb"]),
    Bpa  = c(refTab["bpa",  "ssb"])
  )

  FbarTempl = fbar(stockHcr)
  Ftarget   = FbarTempl
  Ftarget[,] = NA

  for (it in seq_len(nIter)) {
    for (y in seq_along(projYears)) {
      yr = projYears[y]

      if (y == 1) {
        prevYear = max(range(stock)["maxyear"])
        stockYear = window(stockHcr, start = prevYear, end = prevYear)[, , , it]
      } else {
        prevYear = projYears[y - 1]
        stockYear = window(stockHcr, start = prevYear, end = prevYear)[, , , it]
      }

      Ftgt = icesHcrFun(stockYear = stockYear, refPts = refPts, ...)

      Ftarget[, ac(yr), it] = Ftgt
    }
  }

  stockProj = stf(stockHcr, nyear = nYear, nsim = 1)

  ctrl = fwdControl(
    year     = projYears,
    quantity = "f",
    val      = Ftarget[, ac(projYears)]
  )

  srr = eqlObj@sr
  stockFwdHcr = fwd(stockProj, control = ctrl, sr = srr)

  list(
    stockFwdHcr = stockFwdHcr,
    refPts      = refPts
  )
}
