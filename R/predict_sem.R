#' Supporting function - predict_sem()
#'
#' Predicts response probabilities for a test dataset using a binary CFA model
#' fitted on the training dataset.
#'
#' The probability for person i and item j is
#' the model-implied conditional probability given the person's responses to
#' all *other* items, integrating over the posterior distribution of the factor
#' scores:
#' \deqn{P(x_{ij}=1 \mid x_{i,-j}) = \int \Phi\left(\frac{\nu_j + \lambda_j'\eta - \tau_j}{\sqrt{\theta_{jj}}}\right) p(\eta \mid x_{i,-j})\, d\eta,}
#' where \eqn{\theta_{jj}} is the residual variance of the latent response
#' (\eqn{\nu_j = 0} under the lavaan defaults for binary items).
#' The item being predicted is therefore never used to infer the person's factor
#' scores (no data leakage), and factor-score uncertainty is propagated rather
#' than ignored.
#'
#' Two integration methods are available (argument `integration`):
#' \itemize{
#'   \item `"sparse_grid"`: two-centre adaptive sparse-grid quadrature,
#'     \eqn{P(x_{ij}=1 \mid x_{i,-j}) = Z_1 / (Z_1 + Z_0)}, where \eqn{Z_v} is the
#'     probability of the person's other answers together with the answer
#'     \eqn{x_{ij} = v}, integrated over the factors. Each \eqn{Z_v} is evaluated
#'     on a Gauss-Hermite sparse grid (Smolyak construction, level 5) placed
#'     around the mode of the factors' posterior given those answers and scaled
#'     by its curvature. This is fast and accurate unless an item is nearly
#'     deterministic given the factors (a standardized loading close to 1) or
#'     two items nearly determine each other (a residual correlation close to
#'     -1 or 1), where the posterior becomes too sharp or too far from the
#'     grid's centre.
#'   \item `"genz_bretz"`: with the factors integrated out, \eqn{Z_v} is a
#'     multivariate normal orthant probability of the latent responses, computed
#'     by the Genz-Bretz algorithm (\code{mvtnorm::pmvnorm}; relative error
#'     tolerance \eqn{2 \times 10^{-4}} per independent group of items). It is
#'     generally more accurate than the sparse grid when loadings or residual
#'     correlations are close to 1, but it is slower, and with many correlated
#'     factors it can take hours. Its accuracy is limited for very small
#'     probabilities (roughly below \eqn{10^{-15}}), which can occur for answer
#'     patterns that are very unlikely under the fitted model (for example,
#'     answers against a loading or residual correlation close to 1 combined
#'     with extreme thresholds); such probabilities may be computed as zero or
#'     inaccurately. If \eqn{Z_v} for the observed answer, or both \eqn{Z_1}
#'     and \eqn{Z_0}, are computed as zero, the prediction is `NA`, with a
#'     warning of class `"imv4sem_gb_na"` (also of class
#'     `"imv4sem_numerical"`); if only \eqn{Z_v} for the other answer is zero,
#'     the prediction is 0 or 1.
#' }
#' With `integration = "auto"` (the default), Genz-Bretz is used if a
#' standardized loading of .9 or higher is estimated, if a residual correlation
#' of .9 or higher in absolute value is estimated, or if the sparse grid would
#' need more than 20 integration dimensions (factors plus the dimensions added
#' for residual-covariance blocks, see below), and the sparse grid otherwise; a
#' message of class `"imv4sem_genz_bretz"` reports the switch. Both values of
#' \eqn{x_{ij}} are always used, so the predicted probability does not depend
#' on the observed \eqn{x_{ij}} (only whether a Genz-Bretz prediction is `NA`
#' can depend on it, see above). With `integration = "sparse_grid"`, a standardized
#' loading of .9 or higher gives a warning of class `"imv4sem_high_loading"`,
#' and a residual correlation of .9 or higher in absolute value a warning of
#' class `"imv4sem_high_rescor"`, saying that the predictions may be
#' inaccurate; if the sparse grid would need more than 20 integration
#' dimensions, it stops with an error.
#' The method used is stored in the attribute `"integration"` of the result.
#'
#' The responses are assumed to be conditionally independent given the factors,
#' except for residual covariances among items. Items linked by residual
#' covariances (residual correlation given the factors larger than 1e-8 in
#' absolute value) form blocks (connected groups; an item may have residual
#' covariances with several other items). Given the factors, the probability of
#' the responses within a block is a multivariate normal orthant probability.
#' The posterior of the factors uses the joint probability of each block's
#' answered items, and an item whose block partners were (partly) answered is
#' predicted from \eqn{P(x_{ij}=1 \mid \eta, x_{i,B \setminus j})}, the
#' probability given the factors and the person's other answers in its block
#' \eqn{B}. The prediction is therefore the conditional probability implied by
#' the fitted model, up to the integration error.
#' \itemize{
#'   \item Blocks of 2 or 3 items: the bivariate or trivariate normal
#'     probabilities are computed directly at each node.
#'   \item Blocks of 4 or more items: the residual covariances are represented
#'     by up to \eqn{m-1} additional latent dimensions per block of \eqn{m} items
#'     (an exact decomposition of the block's residual covariance matrix), so
#'     the sparse-grid integration has more dimensions (Genz-Bretz uses
#'     the residual covariances directly).
#' }
#' If the model does not converge or has an improper solution, all predicted
#' probabilities are `NA` (with a warning). Improper
#' solutions are: a non-positive residual variance; a residual-covariance block
#' whose residual correlation matrix is numerically singular (smallest
#' eigenvalue \eqn{\le 10^{-8}}; for two items, a residual correlation with
#' \eqn{|r| \ge 1 - 10^{-8}}); a non-finite residual covariance; a
#' non-positive factor variance; or a non-positive-definite factor covariance
#' matrix.
#'
#' Items must be coded 0/1 (numeric or logical, or a factor whose levels are
#' exactly `"0"`, `"1"` in this order); other factor or character item columns
#' give an error.
#'
#' @param train Data frame. Training dataset.
#' @param test Data frame. Testing dataset.
#' @param model Character. CFA model (lavaan syntax).
#' @param vary Character vector. Names of observed variables to predict.
#' @param integration Character. Integration method: `"auto"` (default),
#'   `"sparse_grid"` or `"genz_bretz"` (see Details).
#' @param cores Integer. Number of CPU cores (default 2). The computation is
#'   split over the cores (by person for the sparse grid, by distinct orthant
#'   probability for Genz-Bretz); the predictions are identical for any number
#'   of cores. Small computations (estimated below about 5 seconds) are done on
#'   one core, because starting the parallel workers takes a second or two.
#'   Use `cores = 1` if `imvsem()` is itself run in parallel (e.g. in a
#'   simulation study), and more cores for large models computed by
#'   Genz-Bretz integration.
#'
#' @return A matrix of predicted probabilities (rows = test cases, columns =
#'   `vary`), with attribute `"integration"`: the method used
#'   (`"sparse_grid"` or `"genz_bretz"`; `NA` if the model could not be used).
#' @examples
#' # Example usage is covered by the higher-level function imvsem.
#' @importFrom lavaan cfa lavInspect
#' @importFrom stats pnorm qnorm uniroot
#' @export
predict_sem <- function(train, test, model, vary, integration = c("auto", "sparse_grid", "genz_bretz"),
                        cores = 2) {
  integration <- match.arg(integration)
  cores <- .check_cores(cores)
  .par_open(); on.exit(.par_close())
  fit_train <- .fit_cfa(model, train)
  .predict_from_fit(fit_train, test, vary, integration, cores)
}

# Integration method for a model (the rule of integration = "auto"): Genz-Bretz
# if a standardized loading is .9 or higher, a residual correlation is .9 or
# higher in absolute value, or the sparse grid would need more than .SG_MAX_DIM
# dimensions; otherwise the sparse grid. Returns the method and the reasons
# (high loadings, high residual correlations, dimensions).
.choose_method <- function(par, integration = "auto") {
  hl <- .high_loadings(par); hr <- .high_rescor(par)
  dm <- .sg_dims(par); too_many <- sum(dm) > .SG_MAX_DIM
  method <- if (integration == "auto") {
    if (length(hl) || length(hr) || too_many) "genz_bretz" else "sparse_grid"
  } else integration
  list(method = method, hl = hl, hr = hr, dims = dm, too_many = too_many)
}

# Shared by predict_sem() and predict_insample(). `newdata` holds the persons
# to predict (for predict_insample(), the data the model was fitted to).
.predict_from_fit <- function(fit, newdata, vary, integration = "auto", cores = 1L) {
  par <- .cfa_params(fit)
  if (!all(vary %in% par$ov)) {
    stop("Variables in 'vary' not found in the model: ", paste(setdiff(vary, par$ov), collapse = ", "))
  }
  newdata <- .binary_items(newdata, par$ov)
  problem <- .fit_problem(fit, par)
  if (!is.null(problem)) {
    warning("The model cannot be used for prediction (", problem,
            "); predicted probabilities are set to NA.", call. = FALSE)
    out <- matrix(NA_real_, nrow(newdata), length(vary), dimnames = list(NULL, vary))
    attr(out, "integration") <- NA_character_
    return(out)
  }
  ch <- .choose_method(par, integration)
  hl <- ch$hl; hr <- ch$hr; dm <- ch$dims; too_many <- ch$too_many; method <- ch$method
  hl_txt <- paste(sprintf("%s: %s", names(hl), sub("^0", "", sprintf("%.3f", hl))), collapse = ", ")
  hr_txt <- paste(sprintf("%s: %s", names(hr), sub("^(-?)0", "\\1", sprintf("%.3f", hr))), collapse = ", ")
  if (integration == "auto" && method == "genz_bretz") {
    why <- c(if (length(hl)) paste0("A standardized loading of .9 or higher was estimated (", hl_txt, "). ",
               "Such items are nearly deterministic given the factors, which makes the sparse-grid ",
               "integration unstable."),
             if (length(hr)) paste0("A residual correlation of .9 or higher in absolute value was estimated (",
               hr_txt, "). Such items nearly determine each other, which makes the sparse-grid ",
               "integration inaccurate."),
             if (too_many) paste0("The model needs ", sum(dm), " integration dimensions (", dm[["K"]],
               " factors plus ", dm[["add"]], " for residual-covariance blocks of 4 or more items); ",
               "the sparse grid supports at most ", .SG_MAX_DIM, "."))
    .message_class(paste0(paste(why, collapse = " "), " The predictions are therefore computed by ",
      "Genz-Bretz integration (mvtnorm). This is slower: with many correlated factors it can take hours.",
      if (!too_many) " For a quick preliminary result, use integration = \"sparse_grid\"."),
      "imv4sem_genz_bretz")
  }
  if (method == "sparse_grid" && length(hl)) {
    .warn_class(paste0("A standardized loading of .9 or higher was estimated (", hl_txt, "). ",
      "The sparse-grid integration can be inaccurate for such items; use integration = \"auto\" or ",
      "\"genz_bretz\" for accurate predictions."), "imv4sem_high_loading")
  }
  if (method == "sparse_grid" && length(hr)) {
    .warn_class(paste0("A residual correlation of .9 or higher in absolute value was estimated (", hr_txt, "). ",
      "The sparse-grid integration can be inaccurate for such items; use integration = \"auto\" or ",
      "\"genz_bretz\" for accurate predictions."), "imv4sem_high_rescor")
  }
  res <- .loo_predict(par, newdata, vary, method, cores)
  yprob <- res$loo_int
  if (method == "sparse_grid" && (res$newton_fail > 0 || res$invalid > 0)) {
    .warn_class(paste0("The posterior mode of the factors could not be found in ", res$newton_fail,
      " integrations (the prior was used as the centre), and ", res$invalid,
      " predictions could not be computed (NA); these predictions may be inaccurate."), "imv4sem_numerical")
  }
  if (method == "genz_bretz" && res$notok > 0) {
    .warn_class(paste0("The Genz-Bretz integration did not reach its error tolerance for ", res$notok,
      " orthant probabilities; the predictions that use them may be inaccurate."),
      c("imv4sem_gb_tolerance", "imv4sem_numerical"))
  }
  if (method == "genz_bretz" && res$invalid > 0) {
    rows <- which(rowSums(is.na(yprob)) > 0)
    why <- paste0("could not be computed and are NA: the probabilities they need were computed as ",
      "zero, probably because they are below the accuracy limit of the Genz-Bretz integration (this ",
      "can happen for answers that are very unlikely under the fitted model, for example answers ",
      "against a loading or residual correlation close to 1 combined with extreme thresholds). In ",
      "imvsem() and fold(), a fold with an NA prediction has NA IMV values.")
    # imvsem() reports the message without the row numbers, which refer to the test fold
    .warn_class(paste0(res$invalid, " predictions (", length(rows), " persons, rows ",
      .row_list(rows), " of the data predicted) ", why), c("imv4sem_gb_na", "imv4sem_numerical"),
      generic = paste("Some predictions", why))
  }
  rownames(yprob) <- NULL
  attr(yprob, "integration") <- method
  yprob
}

# Row numbers for messages: all of them up to 10, otherwise the first 10.
.row_list <- function(rows) {
  if (length(rows) <= 10) paste(rows, collapse = ", ") else paste0(paste(rows[1:10], collapse = ", "), ", ...")
}
