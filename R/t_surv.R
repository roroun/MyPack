#' Title Common Survival Analysis
#'
#' @param fit.surv A survfit object. 
#' @param probs A numeric vector of probabilities with values in [0, 1] for survival quantile calculation. Default: c(0.25, 0.5, 0.75)
#' @param time A numeric vector of time points for survival probability calculation.
#' @param stats Character. Specify stats to produce: 'est', 'ci', 'est_ci', 'pval'
#' @param dif.method Method to compute survival curves. Default: 'log-rank'.
#' * 'log-rank': detect late differences.
#' * 'Peto-Peto': detect early differences. more robust than Tarone-Ware or Gehan-Breslow
#' * 'modified Peto-Peto': by Andersen
#' * 'Gehan-Breslow': detect early differences.
#' * 'Tarone-Ware': detect early differences.
#' * 'FH': Fleming-Harrington(p=1, q=1)
#' @param plot Logical value. Default: FALSE. If TRUE, returns the survival plot as well as 
#' the corresponding plotting points and numbers at risk
#' @param break.time.by numeric value controlling time axis breaks. Default: NULL.
#' @param xlim x axis limits. Default: NULL
#'
#' @returns A dataset containing survival times, survival probabilities, and/or p-values from survival curve comparisons. 
#' @export
#'

# TEST DB ----
# dbin =
#   data.table(
#     SUBJID = 
#       paste0('P',
#              str_pad(1:100, width = 3, side = 'left', pad = '0')),
#     TRT = sample(c('TEST', 'CONTROL'), size = 100, replace = T),
#     TIME = sample(50:100, size = 100, replace = T),
#     CNSR = sample(0:1, size = 100, replace = T)
#   )
# 
# dbin[, `:=`(
#   TRT = factor(TRT, levels = c('TEST', 'CONTROL'))
# )]
# 
# # ANALYSIS #
# fit.km = 
#   survfit(Surv(TIME, CNSR == 0) ~ TRT, 
#           data = dbin, type = "kaplan-meier", conf.type = "log-log", conf.int = 0.95)
# 
# fit.km1 = 
#   survfit(Surv(TIME, CNSR == 0) ~ 1, 
#           data = dbin, type = "kaplan-meier", conf.type = "log-log", conf.int = 0.95)

# FUNC ----
rw.t.surv = function(fit.surv, probs = c(0.25, 0.5, 0.75), time, 
                     stats = 'est_ci', dif.method = 'log-rank', 
                     plot = FALSE, break.time.by = NULL, xlim = NULL){
  
  . = lvl.trt = rn = lower = upper = quantile.rn = est = ll = ul = EST = CI = TRT = CAT = STATS = 
    method = variable = strata = surv = n.event = n.risk = NULL   # No visible binding for global variable
  
  
  # Check arguments
  stats = toupper(stats)
  if (any(! stats %in% c('EST', 'CI', 'EST_CI', 'PVAL'))) {
    stop("'stats' must be 'est', 'ci', 'est_ci', 'pval'.")
  } 
  
  stats1 = stats[! stats %in% 'PVAL']
  
  if (any(probs < 0 | probs > 1)) {
    stop("'probs' must be between 0 and 1.")
  } 
  
  # Extract dataset
  db = get(fit.surv$call$data)
  
  # Extract TRT levels
  trt = fit.surv$call$formula[[3]] %>% as.character()
  if (! trt %in% '1') {
    lvl.trt = db[, unique(trt), env = list(trt = trt)] %>% as.character()
  } else lvl.trt = 'OVERALL'
  
  # Percentiles ----
  out.pctl = 
    quantile(fit.surv, probs = probs) %>% 
    data.table::as.data.table(keep.rownames = T) 
  
  if ( is.null(out.pctl$quantile.rn) ) {
    out.pctl1 =
      out.pctl[, .(
        quantile.rn = lvl.trt,
        CAT = paste0('P', rn),
        est = quantile,
        ll = lower,
        ul = upper
      )] 
  } else {
    out.pctl1 = 
      reshape(out.pctl, direction = 'long', idvar = 'rn', timevar = 'CAT', times = paste0('P', probs * 100),
              varying = list(paste0('quantile.', probs * 100),
                             paste0('lower.', probs * 100),
                             paste0('upper.', probs * 100)),
              v.names = c('est', 'll', 'ul'))
  }
  
  out.pctl1[, `:=`(
    PARAM = 'Survival Time',
    TRT = quantile.rn %>% str_replace(pattern = '.+=', replacement = '') |> factor(levels = lvl.trt),
    EST = DescTools::Format(est, digits = 1) |> as.character(),
    CI = paste0(DescTools::Format(ll, digits = 1), ', ', DescTools::Format(ul, digits = 1))
  )]
  
  out.pctl1[, `:=`(
    EST_CI = paste0(EST, ' (', CI, ')')
  )]
  
  out.pctl2 = 
    out.pctl1[, c('PARAM', 'TRT', 'CAT', stats1), with = F] |> 
    reshape(direction = 'long', idvar = c('TRT', 'CAT'), timevar = 'STATS', times = stats1,
            varying = list(stats1),
            v.names = 'RESULT') |> 
    data.table::setorder(TRT) |> 
    reshape(direction = 'wide', idvar = c('CAT', 'STATS'), timevar = 'TRT',
            v.names = 'RESULT',
            varying = list(lvl.trt))
  
  out.pctl2 = 
    out.pctl2[order(stringr::str_rank(CAT, numeric = T), 
                    factor(STATS, levels = stats1))]
  
  # Compare Curves ----
  out.curv = 
    survminer::surv_pvalue(fit.surv, method = dif.method) |> 
    data.table::as.data.table()
  
  out.curv1 =
    out.curv[, .(
      PARAM = method,
      CAT = variable,
      STATS = 'PVAL'
    )]
  
  out.curv1[, lvl.trt[2] := out.curv$pval |> DescTools::Format(fmt = c('p')) |> as.character()]
  
  # Surv Prob ----
  out.prob = 
    summary(fit.surv, times = time, data.frame = T) |> 
    as.data.table()
  
  if (length(lvl.trt) == 1) {
    out.prob[, strata := lvl.trt]
  }
  
  out.prob1 =
    out.prob[, .(
      PARAM = 'Survival Probability',
      TRT = strata %>% str_replace(pattern = '.+=', replacement = '') |> factor(levels = lvl.trt),
      CAT = paste0('T', time),
      EST = (surv * 100) %>% Format(digits = 1) %>% as.character(),
      CI = paste0((lower * 100) %>% Format(digits = 1), ', ',
                  (upper * 100) %>% Format(digits = 1))
    )] 
  
  out.prob1[, `:=`(
    EST_CI = paste0(EST, ' (', CI, ')')
  )]
  
  out.prob2 = 
    out.prob1[, c('PARAM', 'TRT', 'CAT', stats1), with = F] |> 
    reshape(direction = 'long', idvar = c('TRT', 'CAT'), timevar = 'STATS', times = stats1,
            varying = list(stats1),
            v.names = 'RESULT') |> 
    setorder(TRT) |> 
    reshape(direction = 'wide', idvar = c('CAT', 'STATS'), timevar = 'TRT',
            v.names = 'RESULT',
            varying = list(lvl.trt))
  
  out.prob2 = 
    out.prob2[order(str_rank(CAT, numeric = T), 
                    factor(STATS, levels = stats1))]
  
  # Plotting ----
  out.p =
    survminer::ggsurvplot(
      fit.surv, censor.shape = "|", 
      break.time.by = break.time.by, xlim = xlim,
      conf.int = F, surv.median.line = "hv",
      risk.table = TRUE, tables.height = 0.1,
      risk.table.col = 'strata', 
      tables.theme = ggplot2::theme(
        panel.background = ggplot2::element_blank(),
        axis.line = ggplot2::element_blank(),
        axis.text.x = ggplot2::element_blank(),
        axis.ticks = ggplot2::element_blank(),
        axis.title.x = ggplot2::element_blank(),
        title = ggplot2::element_text(size = 10)
      ),
      ggtheme = theme(
        panel.background = ggplot2::element_blank(),
        axis.line = ggplot2::element_line(),
        axis.title.x = ggplot2::element_text(size = 12, margin = ggplot2::margin(t = 10)),
        axis.title.y = ggplot2::element_text(size = 12, margin = ggplot2::margin(r = 10)),
        axis.text = ggplot2::element_text(size = 12)
      )
    )
  
  # Extract plotting data points and n at risk
  out.ptable =
    lapply(out.p[3:4], data.table::as.data.table)
  
  if (length(lvl.trt) == 1) {
    out.ptable$data.survplot[, strata := lvl.trt]
  }
  
  out.pdata = 
    out.ptable$data.survplot[, .(
      TRT = strata %>% stringr::str_replace(pattern = '.+=', replacement = '') |> factor(levels = lvl.trt),
      TIME = time, SURV = surv * 100, EVENT = n.event)]
  
  if (length(lvl.trt) == 1) {
    out.ptable$data.survtable[, strata := lvl.trt]
  }
  
  out.pnrisk = 
    out.ptable$data.survtable[, .(
      TRT = strata %>% stringr::str_replace(pattern = '.+=', replacement = '') |> factor(levels = lvl.trt),
      TIME = time, NRISK = n.risk)]
  
  # Output ----
  out = data.table::copy(out.pctl2)
  
  if (any(stats %in% c('PVAL'))) {
    out = data.table::rbindlist(
      list(out.pctl2, out.curv1),
      fill = T, use.names = T
    )
  }
  
  if (! missing(time)) {
    out = rbind(out, out.prob2)
  } 
  
  if (isTRUE(plot)) {
    
    print(out.p)
    return(list(out = out, pdata = out.pdata, pnrisk = out.pnrisk))
  } else return(out)
}

