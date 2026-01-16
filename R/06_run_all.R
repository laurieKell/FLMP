## ================================================================
## Multi-stock driver
## ================================================================

#' Run FLMP analysis for multiple stocks
#'
#' Runs FLMP analysis across multiple stocks using purrr::imap.
#'
#' @param stocks Named list of FLStock objects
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
#' @return Named list of results, one per stock
#'
#' @export
runAllStocks = function(stocks,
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

  purrr::imap(stocks, function(stk, nm) {
    message("FLMP: running stock ", nm)
    runOneStock(stock      = stk,
                stockName  = nm,
                projYears  = projYears,
                nIter      = nIter,
                nScen      = nScen,
                rhoF       = rhoF,
                sdF        = sdF,
                maxLag     = maxLag,
                seed       = seed,
                doFmsyRef  = doFmsyRef,
                doIcesHcr  = doIcesHcr,
                icesHcrFun = icesHcrFun,
                ...)
  })
}
