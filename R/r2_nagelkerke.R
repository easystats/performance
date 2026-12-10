#' @title Nagelkerke's R2
#' @name r2_nagelkerke
#'
#' @description Calculate Nagelkerke's pseudo-R2.
#'
#' @param model A generalized linear model, including cumulative links resp.
#'   multinomial models.
#' @param ... Currently not used.
#'
#' @return A named vector with the R2 value.
#'
#' @examples
#' model <- glm(vs ~ wt + mpg, data = mtcars, family = "binomial")
#' r2_nagelkerke(model)
#' @references
#' Nagelkerke, N. J. (1991). A note on a general definition of the coefficient
#' of determination. Biometrika, 78(3), 691-692.
#'
#' @export
r2_nagelkerke <- function(model, ...) {
  UseMethod("r2_nagelkerke")
}


# helper ---------------------------

.r2_nagelkerke <- function(model, l_base) {
  L.full <- insight::get_loglikelihood(model)
  D.full <- -2 * L.full

  D.base <- -2 * l_base
  # Is it still necessary?
  if (inherits(model, c("vglm", "vgam", "clm2"))) {
    n <- insight::n_obs(model)
  } else {
    n <- attr(L.full, "nobs")
    if (is.null(n)) n <- insight::n_obs(model, disaggregate = TRUE)
  }

  r2_nagelkerke <- as.vector((1 - exp((D.full - D.base) / n)) / (1 - exp(-D.base / n)))

  names(r2_nagelkerke) <- "Nagelkerke's R2"
  r2_nagelkerke
}


.r2_nagelkerke_from_loglik <- function(l_full, l_base, n, verbose = TRUE) {
  # Nagelkerke's rescaling (1 - L0^(2/n)) requires L0 < 1 (l_base < 0)
  denom <- if (l_base < 0) 1 - exp(2 * l_base / n) else 0
  if (!is.finite(denom) || denom <= 0) {
    if (verbose) {
      insight::format_warning(
        paste0(
          "Can't calculate Nagelkerke's R2 when the null model log-likelihood ",
          "is non-negative (use `r2_coxsnell()` instead)."
        )
      )
    }
    return(NULL)
  }
  r2cox <- as.vector(1 - exp(-2 * (l_full - l_base) / n))
  r2cox / denom
}


# Nagelkerke's R2 based on Cox&Snell's R2 ----------------

#' @export
r2_nagelkerke.glm <- function(model, verbose = TRUE, ...) {
  info <- list(...)$model_info
  if (is.null(info)) {
    info <- suppressWarnings(insight::model_info(model, verbose = FALSE))
  }

  if (info$is_binomial && !info$is_bernoulli && class(model)[1] == "glm") {
    if (verbose) {
      insight::format_warning(
        "Can't calculate accurate R2 for binomial models that are not Bernoulli models."
      )
    }
    return(NULL)
  }

  matrix_response <- grepl("cbind", insight::find_response(model), fixed = TRUE)
  if (isTRUE(info$is_betabinomial) && matrix_response) {
    if (verbose) {
      insight::format_warning(
        "Can't calculate accurate R2 for beta-binomial models with matrix-response formulation."
      )
    }
    return(NULL)
  }

  n <- insight::n_obs(model, disaggregate = TRUE)
  l_full <- .safe(as.numeric(stats::logLik(model)))
  l_base <- if (length(l_full) == 1L && is.finite(l_full)) {
    null_mod <- .r2_null_model(model)
    if (!is.null(null_mod)) {
      .safe(as.numeric(stats::logLik(null_mod)))
    }
  }

  if (length(l_base) == 1L && is.finite(l_base)) {
    r2_nagelkerke <- .r2_nagelkerke_from_loglik(l_full, l_base, n, verbose = verbose)
    if (is.null(r2_nagelkerke)) {
      return(NULL)
    }
  } else {
    r2cox <- r2_coxsnell(model, verbose = verbose, model_info = info)

    if (is.null(r2cox) || is.na(r2cox)) {
      return(NULL)
    }

    r2_nagelkerke <- r2cox / (1 - exp(-model$null.deviance / n))
  }
  names(r2_nagelkerke) <- "Nagelkerke's R2"
  r2_nagelkerke
}

#' @export
r2_nagelkerke.BBreg <- r2_nagelkerke.glm


#' @export
r2_nagelkerke.glmmTMB <- function(model, verbose = TRUE, ...) {
  info <- list(...)$model_info
  if (is.null(info)) {
    info <- suppressWarnings(insight::model_info(model, verbose = FALSE))
  }

  if (info$is_binomial && !info$is_bernoulli) {
    if (verbose) {
      insight::format_warning(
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
  # Use log-likelihood when available, as in r2_nagelkerke.glm()
  l_full <- .safe(as.numeric(stats::logLik(model)))
  l_base <- if (length(l_full) == 1L && is.finite(l_full) && !is.null(null_mod)) {
    .safe(as.numeric(stats::logLik(null_mod)))
  }

  if (length(l_base) == 1L && is.finite(l_base)) {
    r2_nagelkerke <- .r2_nagelkerke_from_loglik(l_full, l_base, n, verbose = verbose)
    if (is.null(r2_nagelkerke)) {
      return(NULL)
    }
  } else {
    dev <- stats::deviance(model)

    # if no deviance, return NA
    if (is.null(dev) || is.null(null_mod)) {
      return(NULL)
    }

    null_dev <- stats::deviance(null_mod)
    if (is.null(null_dev)) {
      return(NULL)
    }
    r2cox <- 1 - exp((dev - null_dev) / n)

    if (is.null(r2cox) || is.na(r2cox)) {
      return(NULL)
    }

    r2_nagelkerke <- r2cox / (1 - exp(-null_dev / n))
  }
  names(r2_nagelkerke) <- "Nagelkerke's R2"
  r2_nagelkerke
}


#' @export
r2_nagelkerke.nestedLogit <- function(model, ...) {
  n <- insight::n_obs(model, disaggregate = TRUE)
  stats::setNames(
    lapply(names(model$models), function(i) {
      m <- model$models[[i]]
      # if no deviance, return NA
      if (is.null(m$deviance)) {
        return(NA)
      }
      r2_nagelkerke <- (1 - exp((m$deviance - m$null.deviance) / n[[i]])) /
        (1 - exp(-m$null.deviance / n[[i]]))
      names(r2_nagelkerke) <- "Nagelkerke's R2"
      r2_nagelkerke
    }),
    names(model$models)
  )
}


#' @export
r2_nagelkerke.bife <- function(model, ...) {
  r2_nagelkerke <- r2_coxsnell(model) /
    (1 - exp(-model$null_deviance / insight::n_obs(model)))
  names(r2_nagelkerke) <- "Nagelkerke's R2"
  r2_nagelkerke
}


# mfx models ---------------------

#' @export
r2_nagelkerke.logitmfx <- function(model, ...) {
  r2_nagelkerke(model$fit, ...)
}

#' @export
r2_nagelkerke.logitor <- r2_nagelkerke.logitmfx

#' @export
r2_nagelkerke.poissonirr <- r2_nagelkerke.logitmfx

#' @export
r2_nagelkerke.poissonmfx <- r2_nagelkerke.logitmfx

#' @export
r2_nagelkerke.probitmfx <- r2_nagelkerke.logitmfx

#' @export
r2_nagelkerke.negbinirr <- r2_nagelkerke.logitmfx

#' @export
r2_nagelkerke.negbinmfx <- r2_nagelkerke.logitmfx


# Nagelkerke's R2 based on LogLik ----------------

#' @export
r2_nagelkerke.multinom <- function(model, ...) {
  l_base <- insight::get_loglikelihood(insight::null_model(model))
  .r2_nagelkerke(model, l_base)
}

#' @export
r2_nagelkerke.clm2 <- function(model, ...) {
  l_base <- insight::get_loglikelihood(insight::null_model(model))
  .r2_nagelkerke(model, l_base)
}

#' @export
r2_nagelkerke.clm <- function(model, ...) {
  l_base <- insight::get_loglikelihood(insight::null_model(model))
  # if no loglik, return NA
  if (length(as.numeric(l_base)) == 0) {
    return(NULL)
  }
  .r2_nagelkerke(model, l_base)
}

#' @export
r2_nagelkerke.polr <- r2_nagelkerke.clm

#' @export
r2_nagelkerke.serp <- r2_nagelkerke.clm

#' @export
r2_nagelkerke.cpglm <- r2_nagelkerke.clm

#' @export
r2_nagelkerke.bracl <- r2_nagelkerke.clm

#' @export
r2_nagelkerke.glmx <- r2_nagelkerke.clm

#' @export
r2_nagelkerke.brmultinom <- r2_nagelkerke.clm

#' @export
r2_nagelkerke.censReg <- r2_nagelkerke.clm

#' @export
r2_nagelkerke.truncreg <- r2_nagelkerke.clm

#' @export
r2_nagelkerke.DirichletRegModel <- function(model, verbose = TRUE, ...) {
  # the log-likelihood is a log density, which is mostly positive for
  # Dirichlet models. Nagelkerke's rescaling is then undefined, which
  # `.r2_nagelkerke_from_loglik()` checks.
  l_full <- insight::get_loglikelihood(model)
  l_base <- insight::get_loglikelihood(insight::null_model(model))
  n <- attr(l_full, "nobs")
  if (is.null(n)) {
    n <- insight::n_obs(model)
  }
  out <- .r2_nagelkerke_from_loglik(as.numeric(l_full), as.numeric(l_base), n, verbose = verbose)
  if (!is.null(out)) {
    names(out) <- "Nagelkerke's R2"
  }
  out
}


# Nagelkerke's R2 based on LogLik stored in model object ----------------

#' @export
r2_nagelkerke.coxph <- function(model, ...) {
  l_base <- model$loglik[1]
  .r2_nagelkerke(model, l_base)
}

#' @export
r2_nagelkerke.survreg <- r2_nagelkerke.coxph

#' @export
r2_nagelkerke.crch <- r2_nagelkerke.coxph

#' @export
r2_nagelkerke.svycoxph <- function(model, ...) {
  l_base <- model$ll[1]
  .r2_nagelkerke(model, l_base)
}


# other ---------------------

#' @export
r2_nagelkerke.mclogit <- function(model, ...) {
  insight::check_if_installed("mclogit", reason = "to calculate R2")
  s <- mclogit::getSummary.mclogit(model)
  r2_nagelkerke <- s$sumstat["Nagelkerke"]
  names(r2_nagelkerke) <- "Nagelkerke's R2"
  r2_nagelkerke
}

#' @export
r2_nagelkerke.mblogit <- function(model, ...) {
  insight::check_if_installed("mclogit", reason = "to calculate R2")
  s <- mclogit::getSummary.mblogit(model)
  r2_nagelkerke <- s$sumstat["Nagelkerke"]
  names(r2_nagelkerke) <- "Nagelkerke's R2"
  r2_nagelkerke
}
