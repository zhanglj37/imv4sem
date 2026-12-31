#' Calculate IMV Using Two Models
#'
#' Computes the InterModel Vigorish (IMV) by comparing two models
#' across specified variables using cross-validation or in-sample prediction.
#'
#' @param model1 Character. The first model (lavaan syntax).
#' @param model2 Character. The second model (lavaan syntax).
#' when model2 = NULL, the comparison will be conducted between model1 and a baseline prevalence model
#' @param vary Character vector. Names of the items whose responses are
#'   predicted and scored (all must be columns of `data` and observed variables
#'   of the models).
#' @param data Data frame (or matrix) with the item responses, coded 0/1 (or
#'   `NA`). Items are matched by name.

#' @param seed Integer. Seed for the fold assignment (default = `1234`).
#' @param integration Character. Integration method for the predictions:
#'   `"auto"` (default; Genz-Bretz if a standardized loading or the absolute
#'   value of a residual correlation of .9 or higher is estimated or the sparse
#'   grid would need more than 20 integration dimensions, sparse grid
#'   otherwise), `"sparse_grid"` or `"genz_bretz"`. See [predict_sem()].
#' @param cores Integer. Number of CPU cores (default 2). The predictions are
#'   computed in parallel; results are identical for any number of cores. Use
#'   `cores = 1` when `imvsem()` itself runs in parallel. See [predict_sem()].
#' @param nfold Integer. Number of folds for cross-validation (default = `5`).
#'   With `nfold = 1` the IMV is based on in-sample prediction: the models are
#'   fitted to and evaluated on the same data, so the IMV does not penalize
#'   overfitting and should not be used to choose between models of different
#'   complexity. It is mainly useful when the sample is too small for
#'   cross-validation.
#'
#' @details The IMV is that of `model2` over `model1`: positive values mean
#' that `model2` predicts the held-out responses better. Without `model2`, it is
#' the IMV of `model1` over the prevalence baseline (each item's proportion of 1s
#' in the training fold), so positive values mean that `model1` predicts better
#' than the baseline.
#'
#' Missing responses: when a model is fitted, persons with a missing response
#' on any item of the model are dropped (listwise deletion, the `lavaan`
#' default for ordered items). Persons in the test fold are still predicted
#' from the responses they gave, and the IMV of each item uses the persons who
#' answered it.
#'
#' If a model cannot be fitted or used for prediction in a fold (for example,
#' because an item has no 1s or no 0s in that training fold), that fold is `NA`
#' and a warning reports the first error. If no fold can be fitted, `imvsem()` stops with that error.
#'
#' Different observed variables: each model predicts the items in `vary`
#' from all of its own observed variables. If `model2` includes a variable that
#' `model1` does not (or the reverse), that variable also adds information for
#' predicting the items in `vary`, so the IMV then reflects this information as
#' well as the model structure. A warning of class
#' `"imv4sem_indicator_sets"` is given in this case.
#'
#' Models with residual covariances are supported (see
#' [predict_sem()]). Warnings about the numerical integration (for example
#' class `"imv4sem_high_loading"`; see [predict_sem()]) are collected over the
#' folds and reported once per model. With `integration = "auto"`, the message
#' that Genz-Bretz integration is used (class `"imv4sem_genz_bretz"`) is shown
#' once per model, when it first applies.
#'
#' @examples
#' # Load necessary libraries
#' library(lavaan)
#' library(stats)
#' library(imv)
#'
#' # Load the dataset from the inst/extdata folder
#' data_path <- system.file("extdata", "BPI.dat", package = "imv4sem")
#' data <- read.table(data_path, header = TRUE)
#'
#' # Define the variables to be analyzed
#' vary <- colnames(data)
#'
#' # Define the first model (6 factors)
#' model_6f <- '
#' AnxDep =~ NA*ad1 + ad2 + ad3 + ad4 + ad5
#' Headstr =~ NA*hs1 + hs2 + hs3 + hs4 + hs5
#' Antisoc =~ NA*as1 + as2 + as3 + as4 + as5 + as6
#' Hyperac =~ NA*hy1 + hy2 + hy3 + hy4 + hy5
#' PeerProb =~ NA*pp1 + pp2 + pp3
#' Depend =~ NA*de1 + de2 + de3 + de4
#' AnxDep ~~ 1*AnxDep
#' Headstr ~~ 1*Headstr
#' Antisoc ~~ 1*Antisoc
#' Hyperac ~~ 1*Hyperac
#' PeerProb ~~ 1*PeerProb
#' Depend ~~ 1*Depend
#' '
#'
#' # Define the second model (5 factors)
#' model_5f <- '
#' AnxDep =~ NA*ad1 + ad2 + ad3 + ad4 + ad5
#' Headstr =~ NA*hs1 + hs2 + hs3 + hs4 + hs5
#' Antisoc =~ NA*as1 + as2 + as3 + as4 + as5 + as6
#' Hyperac =~ NA*hy1 + hy2 + hy3 + hy4 + hy5
#' PeerProb =~ NA*pp1 + pp2 + pp3 + de1 + de2 + de3 + de4
#' AnxDep ~~ 1*AnxDep
#' Headstr ~~ 1*Headstr
#' Antisoc ~~ 1*Antisoc
#' Hyperac ~~ 1*Hyperac
#' PeerProb ~~ 1*PeerProb
#' '
#'
#' \donttest{
#' # Calculate IMV between 5-factor model and 6-factor model using out-of-sample prediction
#' # (about a minute)
#' imv56f <- imvsem(model1 = model_5f, model2 = model_6f, vary = vary, data = data, nfold = 5)
#' # Calculate IMV between 5-factor model and 6-factor model using in-sample prediction
#' imv56f_in <- imvsem(model1 = model_5f, model2 = model_6f, vary = vary, data = data, nfold = 1)
#' # Calculate IMV between 6-factor model and baseline model using out-of-sample prediction
#' imv6f_base <- imvsem(model1 = model_6f, vary = vary, data = data, nfold = 5)
#' }
#'
#' @return A matrix with one row per fold: item-level IMV values, the scale-level
#'   IMV ("all", the unweighted mean of the item-level IMVs of that fold), and
#'   the fold number, with attribute `"integration"`: a matrix (folds x models)
#'   of the integration method used for each model in each fold (`NA` if the
#'   model could not be used). A fold is `NA` if a model cannot be used
#'   for prediction in that fold (not converged or improper solution; see
#'   [predict_sem()]), if some of its Genz-Bretz predictions are `NA` (see
#'   [predict_sem()]), or if a model cannot be fitted (see Details). The random number
#'   stream of the session is not changed by `seed`.
#' @importFrom lavaan cfa lavInspect
#' @importFrom stats pnorm
#' @importFrom imv imv.binary
#' @export
imvsem <- function(model1, model2 = NULL, vary, data, seed = 1234, nfold = 5,
                   integration = c("auto", "sparse_grid", "genz_bretz"), cores = 2) {
  integration <- match.arg(integration)
  cores <- .check_cores(cores)
  # one set of parallel workers for all folds and models, started only if needed
  .par_open(); on.exit(.par_close())
  data <- as.data.frame(data)   # matrices and tibbles as plain data frames
  if (!all(vary %in% colnames(data))) {
    stop("All variables in 'vary' must exist in 'data'.")
  }
  if (!is.numeric(nfold) || length(nfold) != 1 || !is.finite(nfold) ||
      nfold != round(nfold) || nfold < 1 || nfold > nrow(data)) {
    stop("'nfold' must be a single whole number between 1 and the number of rows in 'data'.")
  }
  if (!is.numeric(seed) || length(seed) != 1 || !is.finite(seed)) {
    stop("'seed' must be a single finite number.")
  }
  if (!is.null(model2)) .check_indicator_sets(model1, model2)
  # items as numeric 0/1 (factors with levels "0", "1"; otherwise an error),
  # so that the prevalence baseline and the IMV get numeric responses
  data <- .binary_items(data, vary)
  datcols <- colnames(data) # all columns are passed on; items are matched by name

  # Warnings about the numerical integration (class "imv4sem_integration")
  # are collected per model and class and reported once at the end, instead of
  # once per fold.
  bw <- new.env(parent = emptyenv())
  bw$w <- list()                 # per model and warning class: list(k, cls, n, msg)
  bw$shown <- c(FALSE, FALSE)   # Genz-Bretz message already shown for this model
  nm <- if (is.null(model2)) "model1" else c("model1", "model2")
  meth <- matrix(NA_character_, max(nfold, 1), length(nm), dimnames = list(NULL, nm))
  # integration method of a prediction (attribute set by .predict_from_fit())
  keep_method <- function(yp, foldi, k) { meth[foldi, k] <<- attr(yp, "integration"); yp }
  if (nfold > 1) {
    # Cross-validation: same fold assignment as imv4sem <= 1.0.0
    group <- .fold_groups(nrow(data), nfold, seed)
    data_lst <- split(data, group)
    imv <- NULL
    # a fit that fails in one fold (e.g. an item without 1s or 0s in the
    # training fold) makes that fold NA instead of stopping the whole call
    fe <- new.env(parent = emptyenv()); fe$n <- 0L; fe$first <- NULL
    for (foldi in 1:nfold) {
      test <- data_lst[[foldi]][, datcols, drop = FALSE]
      # rbind keeps the column names (data.frame() would make them syntactic)
      train <- do.call("rbind", data_lst[-foldi])[, datcols, drop = FALSE]
      imv_foldi <- .try_fold(fe, foldi, {
        yprob1 <- keep_method(.collect_block_warning(
          predict_sem(train, test, model1, vary, integration, cores), bw, 1L), foldi, 1L)
        if (is.null(model2)) {
          # model1 vs the prevalence baseline estimated on the training fold
          .imv_items(test, .prevalence(train, vary, nrow(test)), yprob1, vary)
        } else {
          # as fold(): model2 over model1
          yprob2 <- keep_method(.collect_block_warning(
            predict_sem(train, test, model2, vary, integration, cores), bw, 2L), foldi, 2L)
          .imv_items(test, yprob1, yprob2, vary)
        }
      }, vary)
      imv <- rbind(imv, c(imv_foldi, fold = foldi))
    }
    if (fe$n == nfold) stop(fe$first)
    if (fe$n > 0) {
      warning("A model could not be fitted or used for prediction in ", fe$n, " of ", nfold, " folds; ",
              "these folds are NA. First error: ", conditionMessage(fe$first), call. = FALSE)
    }
    n_na <- sum(is.na(imv[, "all"])) - fe$n
    if (n_na > 0) {
      warning(n_na, " of ", nfold, " folds have no IMV (a model could not be used ",
              "for prediction in those folds, some Genz-Bretz predictions are NA, ",
              "or an item has no responses in the test fold).", call. = FALSE)
    }
  } else {
    # In-sample prediction
    yprob1 <- keep_method(.collect_block_warning(
      predict_insample(data, model1, vary, integration, cores), bw, 1L), 1L, 1L)
    if (is.null(model2)) {
      imv <- .imv_items(data, .prevalence(data, vary, nrow(data)), yprob1, vary)
    } else {
      yprob2 <- keep_method(.collect_block_warning(
        predict_insample(data, model2, vary, integration, cores), bw, 2L), 1L, 2L)
      imv <- .imv_items(data, yprob1, yprob2, vary)
    }
    imv <- as.matrix(t(c(imv, fold = 1)))
  }
  for (w in bw$w) {
    .warn_class(paste0("Model ", w$k, " (", w$n, " of ", nfold,
                       if (nfold == 1) " fit" else " fits",
                       "; values from the first): ", w$msg), w$cls)
  }
  attr(imv, "integration") <- meth
  imv
}

# Evaluate the IMV of one fold. On an error, count it in store$n, keep the
# first error in store$first and return NA for every item and "all".
.try_fold <- function(store, foldi, expr, vary) {
  tryCatch(expr, error = function(e) {
    store$n <- store$n + 1L
    if (is.null(store$first)) {
      e$message <- paste0("fold ", foldi, ": ", conditionMessage(e))
      store$first <- e
    }
    stats::setNames(rep(NA_real_, length(vary) + 1), c(vary, "all"))
  })
}

# Evaluate expr, muffling warnings of class "imv4sem_integration"; for each
# model (key) and warning class (the first class; each fit gives a warning
# with a given first class at most once), counts the fits that gave it and
# keeps the first message (its field generic, if present) and all its own classes. The
# message that Genz-Bretz is used (class "imv4sem_method") passes the first
# time for each model, so that it appears before the long computation, and is
# muffled afterwards.
.collect_block_warning <- function(expr, store, key) {
  withCallingHandlers(expr, imv4sem_integration = function(w) {
    id <- paste(key, class(w)[1])
    if (is.null(store$w[[id]])) {
      cls <- setdiff(class(w), c("imv4sem_integration", "simpleWarning", "warning", "condition"))
      msg <- if (!is.null(w$generic)) w$generic else conditionMessage(w)
      store$w[[id]] <- list(k = key, cls = cls, n = 0L, msg = msg)
    }
    store$w[[id]]$n <- store$w[[id]]$n + 1L
    invokeRestart("muffleWarning")
  }, imv4sem_method = function(m) {
    if (store$shown[key]) invokeRestart("muffleMessage")
    store$shown[key] <- TRUE
  })
}

# Fold indices as in imv4sem <= 1.0.0 (set.seed(seed); sample with replacement),
# without changing the caller's random number stream.
.fold_groups <- function(n, nfold, seed) {
  genv <- globalenv()
  had_seed <- exists(".Random.seed", envir = genv, inherits = FALSE)
  if (had_seed) old_seed <- get(".Random.seed", envir = genv, inherits = FALSE)
  on.exit({
    if (had_seed) {
      assign(".Random.seed", old_seed, envir = genv)
    } else if (exists(".Random.seed", envir = genv, inherits = FALSE)) {
      rm(".Random.seed", envir = genv)
    }
  })
  set.seed(seed)
  group <- sample(1:nfold, n, replace = TRUE)
  if (length(unique(group)) < nfold) {
    stop("At least one fold is empty; use fewer folds or a different seed.",
         call. = FALSE)
  }
  group
}

# Warn if two models have different observed variables. Predictions are
# conditional on all observed variables of a model, so a variable that only
# one model uses adds information for predicting the items in vary (a
# warning, not an error: such a comparison can be of interest in itself).
.check_indicator_sets <- function(model1, model2) {
  ov <- function(m) lavaan::lavNames(lavaan::lavaanify(m, auto = TRUE), "ov")
  o1 <- ov(model1); o2 <- ov(model2)
  if (setequal(o1, o2)) return(invisible(NULL))
  only <- function(a, b) { d <- setdiff(a, b); if (length(d)) paste(d, collapse = ", ") else "none" }
  cond <- simpleWarning(paste0(
    "model1 and model2 have different observed variables (only in model1: ", only(o1, o2),
    "; only in model2: ", only(o2, o1), "). Each model predicts the items in 'vary' from all ",
    "of its observed variables, so the IMV also reflects the information in the variables ",
    "used by only one model, not only the model structure."), call = NULL)
  class(cond) <- c("imv4sem_indicator_sets", class(cond))
  warning(cond)
}
