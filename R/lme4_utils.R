# The following function, predict_merMod, is adapted from the predict method
# implemented in the lme4 package. The original code is licensed under the 
# license GPL-2-or-later. 
# (C) 2022 Ben Bolker, Douglas Bates, Martin Maechler, and Steven Walker
# The modified code is released under GPL-3-or-later (C) 2022 Jacob A. Long

#' @title Alternative interface for `merMod` predictions
#' @description This function generates predictions for `merMod` models, but
#'  with the ability to get standard errors as well. 
#' @inheritParams lme4::predict.merMod
#' @param se.fit Include standard errors with the predictions? Note that
#'  these standard errors by default include only fixed effects variance.
#'  See details for more info. Default is FALSE.
#' @param use.re.var For non-bootstrap standard errors, add the between-group
#'  variance of the random intercepts and slopes at each prediction? Default
#'  is FALSE. This includes all fitted random effects, regardless of `re.form`,
#'  and does not include residual variance.
#' @param boot Use bootstrapping (via [lme4::bootMer()]) to estimate 
#'  variance for `se.fit`? Default is FALSE
#' @param sims If `boot` is TRUE, how many simulations should be run? Default 
#'  is 100.
#' @param prog.arg If `boot` and `se.fit` are TRUE, a character string - 
#'  type of progress bar to display. Default is "none"; the function will look
#'  for a relevant *ProgressBar function, so "txt" will work in general;
#'  "tk" is available if the tcltk package is loaded; or "win" on Windows 
#'  systems. Progress bars are disabled (with a message) for parallel operation.
#' @param ... When `boot` and `se.fit` are TRUE, any additional arguments are
#'  passed to `lme4::bootMer()`.
#' @details The non-bootstrap calculation treats the estimated variance
#'  components as known. Variances are combined on the link scale before
#'  applying the delta method for response-scale standard errors.
#'  
#'  The method used here is based on the one described here:
#'  \url{http://bbolker.github.io/mixedmodels-misc/glmmFAQ.html#predictions-andor-confidence-or-prediction-intervals-on-predictions}
#' @export 
#' @importFrom stats vcov model.frame terms delete.response
predict_merMod <- function(object, newdata = NULL, se.fit = FALSE,
                           use.re.var = FALSE, allow.new.levels = FALSE, 
                           type = c("link", "response", "terms"), 
                           na.action = na.pass, re.form = NULL, 
                           boot = FALSE, sims = 100, prog.arg = "none", ...) {

  type <- match.arg(type, c("link", "response", "terms"))
  X <- lme4::getME(object, "X")
  if (is.null(newdata)) {
    # The fitted linear predictor already includes the requested random effects.
    fit <- predict(object, type = "link", re.form = re.form,
                   allow.new.levels = allow.new.levels, na.action = na.pass)
  } else {
    Terms <- delete.response(terms(object, fixed.only = TRUE))
    mfnew <- model.frame(Terms, newdata, na.action = na.action,
                         xlev = stats::.getXlevels(Terms, model.frame(object)))
    # Retain the fitted columns when the fixed effects are rank deficient.
    X <- model.matrix(Terms, mfnew, contrasts.arg = attr(X, "contrasts"))[,
                      colnames(X), drop = FALSE]
    fit <- drop(X %*% lme4::fixef(object)) +
      prediction_offset(object, mfnew, newdata)

    if (!noReForm(re.form)) {
      if (is.null(re.form)) re.form <- reOnly(formula(object))
      newRE <- mkNewReTrms(object, newdata, re.form, na.action = na.action,
                           allow.new.levels = allow.new.levels)
      fit <- fit + drop(methods::as(newRE$b %*% newRE$Zt, "matrix"))
    }

    omitted <- attr(mfnew, "na.action")
    if (length(omitted)) newdata <- newdata[-omitted, , drop = FALSE]
  }

  if (se.fit == TRUE && boot == FALSE) {
    fit.var <- prediction_variance(X, as.matrix(vcov(object)))
    if (use.re.var) {
      fit.var <- fit.var + random_effect_variance(object, newdata)
    }
    fit.ses <- sqrt(fit.var)

    if (lme4::isGLMM(object)) {
      switch(type, response = {
        fit.ses <- fit.ses * abs(family(object)$mu.eta(fit))
        fit <- object@resp$family$linkinv(fit)
      }, link = , terms = )
    } else {
      fit.ses <- fit.ses * abs(family(object)$mu.eta(fit))
    }

  } else if (se.fit == TRUE & boot == TRUE) {

    bootfun <- function(object) {
      drop(X  %*% lme4::fixef(object))
    }

    bo <- lme4::bootMer(object, FUN = bootfun, nsim = sims,
                        .progress = prog.arg, ...)
    fit <- bo$t

    if (lme4::isGLMM(object)) {
      switch(type, response = {
        fit <- object@resp$family$linkinv(fit)
      }, link = , terms = )
    }

  }

  if (se.fit == FALSE & lme4::isGLMM(object)) {
    switch(type, response = {
      fit <- object@resp$family$linkinv(fit)
    }, link = , terms = )
  }

  if (se.fit == TRUE & boot == FALSE) {
    return(list(fit = fit, se.fit = fit.ses))
  } else if (se.fit == TRUE & boot == TRUE) {
    return(list(fit = fit))
  } else {
    return(fit)
  }
}

# Build each random-slope design without requiring grouping labels for
# population-level predictions. lme4 can reorder blocks and repeat groups.
random_effect_variance <- function(object, newdata) {
  V <- lme4::VarCorr(object)
  cnms <- lme4::getME(object, "cnms")
  if (all(vapply(cnms, identical, logical(1), "(Intercept)"))) {
    return(sum(vapply(V, function(v) v[1, 1], numeric(1))))
  }

  frame <- model.frame(object)
  full <- terms(frame)
  used <- rep(FALSE, length(V))
  total <- 0
  for (bar in reformulas::findbars(formula(object))) {
    tt <- terms(as.formula(call("~", bar[[2]]), env = environment(formula(object))))
    if (is.null(newdata)) {
      Z <- model.matrix(tt, frame)
    } else {
      # Reuse fitted transformations, e.g. the centering in scale(x).
      idx <- match(as.list(attr(tt, "variables")), as.list(attr(full, "variables")))
      if (!is.null(attr(full, "predvars")) && !anyNA(idx)) {
        attr(tt, "predvars") <- attr(full, "predvars")[idx]
      }
      levs <- stats::.getXlevels(tt, frame)
      mf <- model.frame(tt, newdata, na.action = na.pass, xlev = levs)
      contr <- if (length(levs)) attr(model.matrix(tt, frame), "contrasts")
      Z <- model.matrix(tt, mf, contrasts.arg = contr)
    }
    i <- which(!used & names(cnms) == safeDeparse(bar[[3]]) &
               vapply(cnms, identical, logical(1), colnames(Z)))[1]
    if (is.na(i)) {
      stop_wrap("Could not match random effect ", safeDeparse(bar),
                " to its fitted covariance matrix.")
    }
    used[i] <- TRUE
    total <- total + prediction_variance(Z, V[[i]])
  }
  total
}

### Copied lme4 ###############################################################
## These are internal functions in lme4 that I need for my reimplementations ##
## They are taken near-verbatim from the lme4 package. The code is released
## with the license GPL-2-or-later. 
## (C) 2022 Ben Bolker, Douglas Bates, Martin Maechler, and Steven Walker

noReForm <- function(re.form) {
  (!is.null(re.form) && !methods::is(re.form, "formula") && is.na(re.form)) ||
  (methods::is(re.form, "formula") && length(re.form) == 2 &&
     identical(re.form[[2]], 0))
}

reOnly <- function(f, response = FALSE) {
  response <- if (response && length(f) == 3) { f[[2]] } else { NULL }
  reformulate(paste0("(", vapply(reformulas::findbars(f), safeDeparse,
                                 ""), ")"), response = response)
}

safeDeparse <- function (x, collapse = " ") {
  paste(deparse(x, 500L), collapse = collapse)
}

mkNewReTrms <- function(object, newdata, re.form = NULL, na.action = na.pass,
                         allow.new.levels = FALSE) {

  # # Fix CRAN complaint, I think
  Lind <- NULL

  if (is.null(newdata)) {
    rfd <- mfnew <- model.frame(object)
  }
  else {
    mfnew <- model.frame(delete.response(terms(object, fixed.only = TRUE)),
                         newdata, na.action = na.action)
    old <- FALSE
    if (old) {
      rfd <- na.action(newdata)
      if (is.null(attr(rfd, "na.action")))
        attr(rfd, "na.action") <- na.action
    }
    else {
      newdata.NA <- newdata
      if (!is.null(fixed.na.action <- attr(mfnew, "na.action"))) {
        newdata.NA <- newdata.NA[-fixed.na.action, , drop = FALSE]
      }
      tt <- delete.response(terms(object, random.only = TRUE))
      # Preserve slope contrasts even for a single row. Group labels, unlike
      # slope levels, can be new when allow.new.levels is TRUE.
      levs <- stats::.getXlevels(tt, model.frame(object))
      groups <- unlist(lapply(reformulas::findbars(formula(object)),
                              function(bar) all.vars(bar[[3]])))
      rfd <- model.frame(tt, newdata.NA, na.action = na.pass,
                         xlev = levs[!names(levs) %in% groups])
      if (!is.null(fixed.na.action))
        attr(rfd, "na.action") <- fixed.na.action
    }
  }
  if (inherits(re.form, "formula")) {
    if (length(fit.na.action <- attr(mfnew, "na.action")) >
        0) {
      newdata <- newdata[-fit.na.action, ]
    }
    ReTrms <- reformulas::mkReTrms(reformulas::findbars(re.form[[2]]), rfd)
    ReTrms <- within(ReTrms, Lambdat@x <- unname(lme4::getME(object,
                                                       "theta")[Lind]))
    if (!allow.new.levels && any(vapply(ReTrms$flist, anyNA,
                                        NA)))
      stop_wrap("NAs are not allowed in prediction data for grouping variables 
                unless allow.new.levels is TRUE")
    ns.re <- names(re <- lme4::ranef(object))
    nRnms <- names(Rcnms <- ReTrms$cnms)
    if (!all(nRnms %in% ns.re))
      stop_wrap("grouping factors specified in re.form that were not present in
                 original model")
    new_levels <- lapply(ReTrms$flist, function(x) levels(factor(x)))
    re_x <- Map(function(r, n) levelfun(r, n, allow.new.levels = allow.new.levels),
                re[names(new_levels)], new_levels)
    re_new <- lapply(seq_along(nRnms), function(i) {
      rname <- nRnms[i]
      if (!all(Rcnms[[i]] %in% names(re[[rname]])))
        stop_wrap("random effects specified in re.form that were not present in
                   original model")
      re_x[[rname]][, Rcnms[[i]]]
    })
    re_new <- unlist(lapply(re_new, t))
  }
  Zt <- ReTrms$Zt
  attr(Zt, "na.action") <- attr(re_new, "na.action") <- attr(mfnew,
                                                             "na.action")
  list(Zt = Zt, b = re_new, Lambdat = ReTrms$Lambdat)
}

levelfun <- function(x, nl.n, allow.new.levels = FALSE) {
  if (!all(nl.n %in% rownames(x))) {
    if (!allow.new.levels)
      stop("new levels detected in newdata")
    newx <- as.data.frame(
      matrix(0, nrow = length(nl.n), ncol = ncol(x),
             dimnames = list(nl.n, names(x)))
      )
    newx[rownames(x), ] <- x
    x <- newx
  }
  if (!all(r.inn <- rownames(x) %in% nl.n)) {
    x <- x[r.inn, , drop = FALSE]
  }
  return(x)
}
