#' @title R2 (Omega-squared) from Xu
#' @name r2_xu
#'
#' @description Calculates the response-variance form of the R2 proposed by Xu
#'   for linear and linear mixed models.
#'
#' @param model A linear (mixed) model.
#'
#' @return The R2 value.
#'
#' @details `r2_xu()` returns one minus the ratio of the sample variance of
#'   residuals from the supplied fit to the sample variance of the response.
#'   It computes both sample variances without observation weights.
#'
#'   This corresponds to \eqn{\Omega_0^2}{Omega_0^2} in Xu (2003, equation 6).
#'   The response variance equals the residual
#'   variance of an unweighted linear model with only a fixed intercept fitted
#'   to the same response.
#'
#' @references
#' Xu, R. (2003). Measuring explained variation in linear mixed effects models.
#' Statistics in Medicine, 22(22), 3527–3541. \doi{10.1002/sim.1572}
#'
#' @examples
#' model <- lm(Sepal.Length ~ Petal.Length + Species, data = iris)
#' r2_xu(model)
#' @export
r2_xu <- function(model) {
  mi <- insight::model_info(model)
  if (!mi$is_linear) {
    insight::format_error("Xu's R2 is only applicable for linear models.")
  }

  .r2_xu <- 1 -
    stats::var(stats::residuals(model, verbose = FALSE)) /
      stats::var(insight::get_response(model, verbose = FALSE))
  names(.r2_xu) <- "Xu's R2"
  .r2_xu
}
