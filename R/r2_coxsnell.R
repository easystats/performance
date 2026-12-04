#' @title Cox & Snell's R2
#' @name r2_coxsnell
#'
#' @description
#' Calculates the pseudo-R2 value based on the proposal from *Cox & Snell (1989)*.
#'
#' @param model Model with binary outcome.
#' @param ... Currently not used.
#'
#' @details
#' This index was proposed by *Cox and Snell (1989, pp. 208-9)* and, apparently
#' independently, by *Magee (1990)*; but had been suggested earlier for binary
#' response models by *Maddala (1983)*. However, this index achieves a maximum
#' of less than 1 for discrete models (i.e. models whose likelihood is a product
#' of probabilities) which have a maximum of 1, instead of densities, which can
#' become infinite *(Nagelkerke, 1991)*.
#'
#' @return A named vector with the R2 value.
#'
#' @examples
#' model <- glm(vs ~ wt + mpg, data = mtcars, family = "binomial")
#' r2_coxsnell(model)
#'
#' @references
#' - Cox, D. R., Snell, E. J. (1989). Analysis of binary data (Vol. 32).
#'   Monographs on Statistics and Applied Probability.
#' - Magee, L. (1990). R 2 measures based on Wald and likelihood ratio joint
#'   significance tests. The American Statistician, 44(3), 250-253.
#' - Maddala, G. S. (1986). Limited-dependent and qualitative variables in
#'   econometrics (No. 3). Cambridge university press.
#' - Nagelkerke, N. J. (1991). A note on a general definition of the coefficient
#'   of determination. Biometrika, 78(3), 691-692.
#'
#' @export
r2_coxsnell <- function(model, ...) {
  UseMethod("r2_coxsnell")
}


# helper ---------------------------

.r2_coxsnell <- function(model, l_base) {
  l_full <- insight::get_loglikelihood(model)
  G2 <- -2 * (l_base - l_full)

  # Is it still necessary?
  if (inherits(model, c("vglm", "vgam", "clm2"))) {
    n <- suppressWarnings(insight::n_obs(model))
  } else {
    n <- attr(l_full, "nobs")
    if (is.null(n)) n <- suppressWarnings(insight::n_obs(model, disaggregate = TRUE))
  }

  r2_coxsnell <- as.vector(1 - exp(-G2 / n))

  names(r2_coxsnell) <- "Cox & Snell's R2"
  r2_coxsnell
}


.get_model_offset <- function(model) {
  if (inherits(model, "glmmTMB")) {
    off <- .safe(model$obj$env$data$offset)
    if (is.numeric(off) && length(off) > 0L) {
      return(as.numeric(off))
    }
    return(NULL)
  }
  off <- .safe(model$offset)
  if (is.null(off)) {
    off <- .safe(stats::model.offset(stats::model.frame(model)))
  }
  if (is.numeric(off) && length(off) > 0L) {
    return(as.numeric(off))
  }
  NULL
}


# Fit the null model while preserving the complete fitted offset vector.
# `insight::null_model()` retains only the first `offset()` term from the
# formula, which can drop additional formula offsets or an explicit `offset`
# argument combined with a formula offset.
.r2_null_model <- function(model) {
  null_mod <- .safe(suppressWarnings(insight::null_model(model)))
  fitted_offset <- .get_model_offset(model)

  if (is.null(null_mod) || is.null(fitted_offset)) {
    return(null_mod)
  }

  null_offset <- .get_model_offset(null_mod)
  if (
    !is.null(null_offset) &&
      length(null_offset) == length(fitted_offset) &&
      isTRUE(all.equal(null_offset, fitted_offset, tolerance = 1e-12))
  ) {
    return(null_mod)
  }

  null_call <- .safe(stats::getCall(null_mod))
  if (is.null(null_call)) {
    return(NULL)
  }

  if (is.data.frame(null_call$data) && nrow(null_call$data) == length(fitted_offset)) {
    offset_col <- make.unique(
      c(names(null_call$data), ".performance_offset")
    )[ncol(null_call$data) + 1L]
    null_call$data[[offset_col]] <- fitted_offset
    null_call$offset <- as.name(offset_col)
  } else {
    null_call$offset <- fitted_offset
  }

  model_env <- tryCatch(environment(stats::formula(model)), error = function(e) NULL)
  refit <- NULL
  if (is.environment(model_env)) {
    refit <- tryCatch(
      suppressWarnings(eval(null_call, envir = model_env)),
      error = function(e) NULL
    )
  }
  if (is.null(refit)) {
    refit <- tryCatch(
      suppressWarnings(eval(null_call, envir = parent.frame())),
      error = function(e) NULL
    )
  }
  if (is.null(refit)) {
    return(NULL)
  }

  refit_offset <- .get_model_offset(refit)
  if (
    is.null(refit_offset) ||
      length(refit_offset) != length(fitted_offset) ||
      !isTRUE(all.equal(refit_offset, fitted_offset, tolerance = 1e-12))
  ) {
    return(NULL)
  }
  refit
}


# r2-coxsnell based on model information ---------------------------

#' @export
r2_coxsnell.glm <- function(model, verbose = TRUE, ...) {
  info <- list(...)$model_info
  if (is.null(info)) {
    info <- suppressWarnings(insight::model_info(model, verbose = FALSE))
  }
  matrix_response <- grepl("cbind", insight::find_response(model), fixed = TRUE)

  # Cox & Snell's R2 is not defined for binomial models that are not Bernoulli models
  if (
    info$is_binomial &&
      !info$is_betabinomial &&
      !info$is_bernoulli &&
      class(model)[1] %in% c("glm", "glmmTMB")
  ) {
    if (verbose) {
      insight::format_alert(
        "Can't calculate accurate R2 for binomial models that are not Bernoulli models."
      )
    }
    return(NULL)
  }
  # currently, beta-binomial models without proportion response are not supported
  if (info$is_betabinomial && matrix_response) {
    if (verbose) {
      insight::format_warning(
        "Can't calculate accurate R2 for beta-binomial models with matrix-response formulation."
      )
    }
    return(NULL)
  }
  n <- insight::n_obs(model, disaggregate = TRUE)
  # Use log-likelihood when available (deviance is unscaled for families with
  # estimated dispersion such as gaussian, Gamma, inverse.gaussian, and glm.nb)
  l_full <- .safe(as.numeric(stats::logLik(model)))
  l_base <- if (length(l_full) == 1L && is.finite(l_full)) {
    null_mod <- .r2_null_model(model)
    if (!is.null(null_mod)) {
      .safe(as.numeric(stats::logLik(null_mod)))
    }
  }
  if (length(l_base) == 1L && is.finite(l_base)) {
    r2_coxsnell <- as.vector(1 - exp(-2 * (l_full - l_base) / n))
  } else {
    # if no deviance, return NULL
    if (is.null(model$deviance)) {
      return(NULL)
    }
    r2_coxsnell <- 1 - exp((model$deviance - model$null.deviance) / n)
  }
  names(r2_coxsnell) <- "Cox & Snell's R2"
  r2_coxsnell
}

#' @export
r2_coxsnell.BBreg <- r2_coxsnell.glm


#' @export
r2_coxsnell.glmmTMB <- function(model, verbose = TRUE, ...) {
  info <- list(...)$model_info
  if (is.null(info)) {
    info <- suppressWarnings(insight::model_info(model, verbose = FALSE))
  }
  # Cox & Snell's R2 is not defined for binomial models that are not Bernoulli models
  if (info$is_binomial && !info$is_bernoulli && !info$is_betabinomial) {
    if (verbose) {
      insight::format_alert(
        "Can't calculate accurate R2 for binomial models that are not Bernoulli models."
      )
    }
    return(NULL)
  }
  if (isTRUE(model$modelInfo$REML)) {
    if (verbose) {
      insight::format_warning(
        paste0(
          "Can't calculate accurate R2 for `glmmTMB` models fitted with REML. ",
          "Please refit the model with `REML = FALSE`."
        )
      )
    }
    return(NULL)
  }
  n <- insight::n_obs(model, disaggregate = TRUE)
  null_mod <- .r2_null_model(model)
  # Use log-likelihood when available, as in r2_coxsnell.glm()
  l_full <- .safe(as.numeric(stats::logLik(model)))
  l_base <- if (length(l_full) == 1L && is.finite(l_full) && !is.null(null_mod)) {
    .safe(as.numeric(stats::logLik(null_mod)))
  }
  if (length(l_base) == 1L && is.finite(l_base)) {
    r2_coxsnell <- as.vector(1 - exp(-2 * (l_full - l_base) / n))
  } else {
    dev <- stats::deviance(model)
    # if no deviance, return NULL
    if (is.null(dev) || is.null(null_mod)) {
      return(NULL)
    }
    null_dev <- stats::deviance(null_mod)
    if (is.null(null_dev)) {
      return(NULL)
    }
    r2_coxsnell <- 1 - exp((dev - null_dev) / n)
  }
  names(r2_coxsnell) <- "Cox & Snell's R2"
  r2_coxsnell
}


#' @export
r2_coxsnell.nestedLogit <- function(model, ...) {
  n <- insight::n_obs(model, disaggregate = TRUE)
  stats::setNames(
    lapply(names(model$models), function(i) {
      m <- model$models[[i]]
      # if no deviance, return NA
      if (is.null(m$deviance)) {
        return(NA)
      }
      r2_coxsnell <- (1 - exp((m$deviance - m$null.deviance) / n[[i]]))
      names(r2_coxsnell) <- "Cox & Snell's R2"
      r2_coxsnell
    }),
    names(model$models)
  )
}


#' @export
r2_coxsnell.mclogit <- function(model, ...) {
  insight::check_if_installed("mclogit", reason = "to calculate R2")
  s <- mclogit::getSummary.mclogit(model)
  r2_coxsnell <- s$sumstat["Cox.Snell"]
  names(r2_coxsnell) <- "Cox & Snell's R2"
  r2_coxsnell
}

#' @export
r2_coxsnell.mblogit <- function(model, ...) {
  insight::check_if_installed("mclogit", reason = "to calculate R2")
  s <- mclogit::getSummary.mblogit(model)
  r2_coxsnell <- s$sumstat["Cox.Snell"]
  names(r2_coxsnell) <- "Cox & Snell's R2"
  r2_coxsnell
}

#' @export
r2_coxsnell.bife <- function(model, ...) {
  r2_coxsnell <- (1 - exp((model$deviance - model$null_deviance) / insight::n_obs(model)))
  names(r2_coxsnell) <- "Cox & Snell's R2"
  r2_coxsnell
}


# mfx models ---------------------

#' @export
r2_coxsnell.logitmfx <- function(model, ...) {
  r2_coxsnell(model$fit, ...)
}

#' @export
r2_coxsnell.logitor <- r2_coxsnell.logitmfx

#' @export
r2_coxsnell.poissonirr <- r2_coxsnell.logitmfx

#' @export
r2_coxsnell.poissonmfx <- r2_coxsnell.logitmfx

#' @export
r2_coxsnell.probit <- r2_coxsnell.logitmfx

#' @export
r2_coxsnell.negbinirr <- r2_coxsnell.logitmfx

#' @export
r2_coxsnell.negbinmfx <- r2_coxsnell.logitmfx


# r2-coxsnell based on loglik stored in model object ---------------------------

#' @export
r2_coxsnell.coxph <- function(model, ...) {
  l_base <- model$loglik[1]
  .r2_coxsnell(model, l_base)
}

#' @export
r2_coxsnell.survreg <- r2_coxsnell.coxph

#' @export
r2_coxsnell.svycoxph <- function(model, ...) {
  l_base <- model$ll[1]
  .r2_coxsnell(model, l_base)
}


# r2-coxsnell based on loglik of null-model (update) ---------------------------

#' @export
r2_coxsnell.multinom <- function(model, ...) {
  l_base <- insight::get_loglikelihood(insight::null_model(model))
  .r2_coxsnell(model, l_base)
}

#' @export
r2_coxsnell.clm2 <- r2_coxsnell.multinom

#' @export
r2_coxsnell.bayesx <- r2_coxsnell.multinom

#' @export
r2_coxsnell.clm <- function(model, ...) {
  l_base <- insight::get_loglikelihood(insight::null_model(model))

  # if no loglik, return NA
  if (length(as.numeric(l_base)) == 0) {
    return(NULL)
  }
  .r2_coxsnell(model, l_base)
}

#' @export
r2_coxsnell.crch <- r2_coxsnell.clm

#' @export
r2_coxsnell.serp <- r2_coxsnell.clm

#' @export
r2_coxsnell.cpglm <- r2_coxsnell.clm

#' @export
r2_coxsnell.censReg <- r2_coxsnell.clm

#' @export
r2_coxsnell.truncreg <- r2_coxsnell.clm

#' @export
r2_coxsnell.polr <- r2_coxsnell.clm

#' @export
r2_coxsnell.glmx <- r2_coxsnell.clm

#' @export
r2_coxsnell.DirichletRegModel <- r2_coxsnell.clm
