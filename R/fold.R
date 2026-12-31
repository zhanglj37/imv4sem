#' Supporting function - fold()
#'
#' Computes item- and scale-level IMV for two models in one train/test split.
#'
#' @param train Data frame. Training dataset.
#' @param test Data frame. Testing dataset.
#' @param model1 Character. The first model (lavaan syntax).
#' @param model2 Character. The second model (lavaan syntax); the IMV is that
#'   of `model2` over `model1`.
#' @param vary Character vector. Names of the items to predict and score.
#' @param varx Not used (kept for compatibility with imv4sem 1.0.0).
#' @param integration Character. Integration method (see [predict_sem()]).
#' @param cores Integer. Number of CPU cores (default 2; see [predict_sem()]).
#'
#' @return A named vector of IMV values for each variable and a summary value ("all").
#'   All values are `NA` if either model cannot be used for prediction (see
#'   [predict_sem()]). Missing responses are dropped item by item. If the two
#'   models have different observed variables, a warning is given (see
#'   [imvsem()]: Details).
#' @examples
#' # Example usage is covered by the higher-level function imvsem.
#' @importFrom stats pnorm
#' @export
fold <- function(train, test, model1, model2, vary, varx = NA,
                 integration = c("auto", "sparse_grid", "genz_bretz"), cores = 2) {
  integration <- match.arg(integration)
  cores <- .check_cores(cores)
  .par_open(); on.exit(.par_close())
  .check_indicator_sets(model1, model2)
  # items as numeric 0/1 for the IMV (see .binary_items())
  test <- .binary_items(test, vary)
  # Predict probabilities for both models
  yprob1 <- predict_sem(train, test, model1, vary, integration, cores)
  yprob2 <- predict_sem(train, test, model2, vary, integration, cores)
  .imv_items(test, yprob1, yprob2, vary)
}

# Item- and scale-level IMV of p2 over p1 for the responses in y.
# If any prediction is NA (the model could not be used), all values are NA.
# Missing responses are dropped item by item, so each item's IMV uses the
# persons who answered that item.
.imv_items <- function(y, p1, p2, vary) {
  out <- stats::setNames(rep(NA_real_, length(vary) + 1), c(vary, "all"))
  if (anyNA(p1[, vary]) || anyNA(p2[, vary])) return(out)
  for (j in vary) {
    yj <- as.vector(y[, j])
    ok <- !is.na(yj)
    if (any(ok)) out[j] <- imv::imv.binary(yj[ok], p1[ok, j], p2[ok, j])
  }
  out["all"] <- mean(out[vary])
  out
}

# Prevalence baseline: each item's mean in `train`, repeated for the n rows.
.prevalence <- function(train, vary, n) {
  matrix(colMeans(train[, vary, drop = FALSE], na.rm = TRUE), n, length(vary),
         byrow = TRUE, dimnames = list(NULL, vary))
}
