#' Supporting function - predict_insample()
#'
#' Predicts probabilities for the dataset used for fitting the CFA model.
#' Uses the same leave-item-out, uncertainty-integrated prediction rule as
#' [predict_sem()]; only the model parameters are estimated in-sample.
#'
#' @param data Data frame. Dataset used for fitting.
#' @param model Character. CFA model (lavaan syntax).
#' @param vary Character vector. Names of observed variables.
#' @param integration Character. Integration method (see [predict_sem()]).
#' @param cores Integer. Number of CPU cores (default 2; see [predict_sem()]).
#'
#' @return A matrix of predicted probabilities, with the attribute
#'   `"integration"` (the integration method used).
#' @examples
#' # Example usage is covered by the higher-level function imvsem.
#' @importFrom lavaan cfa lavInspect
#' @importFrom stats pnorm
#' @export
predict_insample <- function(data, model, vary, integration = c("auto", "sparse_grid", "genz_bretz"),
                             cores = 2) {
  integration <- match.arg(integration)
  cores <- .check_cores(cores)
  .par_open(); on.exit(.par_close())
  fit <- .fit_cfa(model, data)
  .predict_from_fit(fit, data, vary, integration, cores)
}
