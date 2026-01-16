## ================================================================
## ROC and skill metrics (AUC, TSS) + lag machinery
## ================================================================

#' Get ROC curve with optimal threshold
#'
#' @param response Binary response variable
#' @param predictor Predictor variable
#' @param direction Direction of prediction (">" or "<")
#'
#' @return List with roc object and best threshold information
#'
#' @export
getRocWithThresh = function(response, predictor, direction = ">") {
  rocObj = pROC::roc(response = response, predictor = predictor, direction = direction)
  best   = pROC::coords(rocObj, x = "best", best.method = "youden",
                        ret = c("threshold", "sensitivity", "specificity"),
                        transpose = FALSE)
  list(roc = rocObj, best = best)
}

#' Compute skill metrics (AUC and TSS)
#'
#' @param response Binary response variable
#' @param predictor Predictor variable
#' @param direction Direction of prediction (">" or "<")
#'
#' @return Data frame with AUC and TSS values
#'
#' @export
computeSkill = function(response, predictor, direction = ">") {
  rocRes = getRocWithThresh(response, predictor, direction)
  rocObj = rocRes$roc
  thr    = rocRes$best$threshold

  predClass = if (direction == ">") predictor >= thr else predictor <= thr

  tab = table(factor(predClass, levels = c(FALSE, TRUE)),
              factor(response,   levels = c(FALSE, TRUE)))
  colnames(tab) = c("True0", "True1")
  rownames(tab) = c("Pred0", "Pred1")

  Tp = tab["Pred1", "True1"]
  Tn = tab["Pred0", "True0"]
  Fp = tab["Pred1", "True0"]
  Fn = tab["Pred0", "True1"]

  sens = if ((Tp + Fn) > 0) Tp / (Tp + Fn) else NA_real_
  spec = if ((Tn + Fp) > 0) Tn / (Tn + Fp) else NA_real_
  tss  = sens + spec - 1

  data.frame(
    auc = as.numeric(pROC::auc(rocObj)),
    tss = tss
  )
}

#' Summarise indicator skill for state and trend targets
#'
#' @param dat Data frame with state indicators
#' @param datTrend Data frame with trend indicators
#' @param stockName Character, name of the stock
#'
#' @return Data frame with skill metrics for all indicators
#'
#' @export
summariseIndicatorSkill = function(dat, datTrend, stockName) {
  stateIndicators = list(
    IexploitBiomass   = list(var = dat$IexploitBiomass,   dir = ">"),
    Issb              = list(var = dat$Issb,              dir = ">"),
    IbiomassExclAge1  = list(var = dat$IbiomassExclAge1,  dir = ">"),
    Iabi              = list(var = dat$Iabi,              dir = ">"),
    CIexploitBiomass  = list(var = dat$CIexploitBiomass,  dir = "<"),
    CIssb             = list(var = dat$CIssb,             dir = "<"),
    CIbiomassExclAge1 = list(var = dat$CIbiomassExclAge1, dir = "<"),
    CIabi             = list(var = dat$CIabi,             dir = "<")
  )

  trendIndicators = list(
    dIexploitBiomass   = list(var = datTrend$dIexploitBiomass,   dir = ">"),
    dIssb              = list(var = datTrend$dIssb,              dir = ">"),
    dIbiomassExclAge1  = list(var = datTrend$dIbiomassExclAge1,  dir = ">"),
    dIabi              = list(var = datTrend$dIabi,              dir = ">"),
    dCIexploitBiomass  = list(var = datTrend$dCIexploitBiomass,  dir = "<"),
    dCIssb             = list(var = datTrend$dCIssb,             dir = "<"),
    dCIbiomassExclAge1 = list(var = datTrend$dCIbiomassExclAge1, dir = "<"),
    dCIabi             = list(var = datTrend$dCIabi,             dir = "<")
  )

  stateSummary = do.call(rbind, lapply(names(stateIndicators), function(nm) {
    x = stateIndicators[[nm]]
    sk = computeSkill(dat$green, x$var, direction = x$dir)
    cbind(stock = stockName, indicator = nm, target = "state_green", sk)
  }))

  trendSummary = do.call(rbind, lapply(names(trendIndicators), function(nm) {
    x = trendIndicators[[nm]]
    sk = computeSkill(datTrend$improving, x$var, direction = x$dir)
    cbind(stock = stockName, indicator = nm, target = "trend_improving", sk)
  }))

  out = rbind(stateSummary, trendSummary)
  rownames(out) = NULL
  out
}

#' Create lagged versions of indicators
#'
#' @param data Data frame
#' @param indicatorName Character, name of indicator to lag
#' @param maxLag Integer, maximum lag to create
#'
#' @return Data frame with lagged indicators added
#'
#' @export
makeLagged = function(data, indicatorName, maxLag) {
  data %>%
    dplyr::arrange(iter, year) %>%
    dplyr::group_by(iter) %>%
    dplyr::mutate(
      !!!setNames(
        lapply(seq_len(maxLag), function(L) dplyr::lag(.data[[indicatorName]], n = L)),
        paste0(indicatorName, "_lag", seq_len(maxLag))
      )
    ) %>%
    dplyr::ungroup()
}

#' Summarise skill metrics for lagged indicators
#'
#' @param dat Data frame with state indicators
#' @param datTrend Data frame with trend indicators
#' @param stockName Character, name of the stock
#' @param maxLag Integer, maximum lag to test (default 3)
#'
#' @return List with stateLagSummary and trendLagSummary data frames
#'
#' @export
summariseLagSkill = function(dat, datTrend, stockName, maxLag = 3) {

  stateBaseNames = c(
    "IexploitBiomass",
    "Issb",
    "IbiomassExclAge1",
    "Iabi",
    "CIexploitBiomass",
    "CIssb",
    "CIbiomassExclAge1",
    "CIabi"
  )

  trendBaseNames = c(
    "dIexploitBiomass",
    "dIssb",
    "dIbiomassExclAge1",
    "dIabi",
    "dCIexploitBiomass",
    "dCIssb",
    "dCIbiomassExclAge1",
    "dCIabi"
  )

  stateDirVec = c(
    IexploitBiomass   = ">",
    Issb              = ">",
    IbiomassExclAge1  = ">",
    Iabi              = ">",
    CIexploitBiomass  = "<",
    CIssb             = "<",
    CIbiomassExclAge1 = "<",
    CIabi             = "<"
  )

  trendDirVec = c(
    dIexploitBiomass   = ">",
    dIssb              = ">",
    dIbiomassExclAge1  = ">",
    dIabi              = ">",
    dCIexploitBiomass  = "<",
    dCIssb             = "<",
    dCIbiomassExclAge1 = "<",
    dCIabi             = "<"
  )

  datLagState =
    dat %>%
    makeLagged("IexploitBiomass",   maxLag) %>%
    makeLagged("Issb",              maxLag) %>%
    makeLagged("IbiomassExclAge1",  maxLag) %>%
    makeLagged("Iabi",              maxLag) %>%
    makeLagged("CIexploitBiomass",  maxLag) %>%
    makeLagged("CIssb",             maxLag) %>%
    makeLagged("CIbiomassExclAge1", maxLag) %>%
    makeLagged("CIabi",             maxLag)

  datLagTrend =
    datTrend %>%
    makeLagged("dIexploitBiomass",   maxLag) %>%
    makeLagged("dIssb",              maxLag) %>%
    makeLagged("dIbiomassExclAge1",  maxLag) %>%
    makeLagged("dIabi",              maxLag) %>%
    makeLagged("dCIexploitBiomass",  maxLag) %>%
    makeLagged("dCIssb",             maxLag) %>%
    makeLagged("dCIbiomassExclAge1", maxLag) %>%
    makeLagged("dCIabi",             maxLag)

  stateLagSummary = do.call(rbind, lapply(stateBaseNames, function(base) {
    dirBase = stateDirVec[base]
    do.call(rbind, lapply(0:maxLag, function(L) {
      if (L == 0) {
        var = datLagState[[base]]
        lagLabel = "lag0"
      } else {
        varName = paste0(base, "_lag", L)
        var = datLagState[[varName]]
        lagLabel = paste0("lag", L)
      }
      sk = computeSkill(datLagState$green, var, direction = dirBase)
      data.frame(stock = stockName,
                 indicator = base,
                 lag = lagLabel,
                 auc = sk$auc,
                 tss = sk$tss)
    }))
  }))

  trendLagSummary = do.call(rbind, lapply(trendBaseNames, function(base) {
    dirBase = trendDirVec[base]
    do.call(rbind, lapply(0:maxLag, function(L) {
      if (L == 0) {
        var = datLagTrend[[base]]
        lagLabel = "lag0"
      } else {
        varName = paste0(base, "_lag", L)
        var = datLagTrend[[varName]]
        lagLabel = paste0("lag", L)
      }
      sk = computeSkill(datLagTrend$improving, var, direction = dirBase)
      data.frame(stock = stockName,
                 indicator = base,
                 lag = lagLabel,
                 auc = sk$auc,
                 tss = sk$tss)
    }))
  }))

  list(
    stateLagSummary = stateLagSummary,
    trendLagSummary = trendLagSummary
  )
}
