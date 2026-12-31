#' Summarize IMV Results
#'
#' This function provides a summary of IMV values for a given object.
#'
#' @param object Matrix or data frame. The output of [imvsem()].
#' @param ... Additional arguments (not used).
#'
#' @return A list of class `summary_imvsem` containing the following components:
#' \item{scale_imv}{Scale-level IMV (average of the `all` column).}
#' \item{item_level_imv}{A data frame with item-level IMVs and their names.}
#' \item{n_items}{The number of item-level IMVs.}
#' \item{integration}{The integration method used for each model (from the
#'   attribute `"integration"` of the [imvsem()] result; `NULL` if absent),
#'   e.g. `"sparse_grid"`, `"genz_bretz"`, or both with the number of folds.}
#' \item{n_folds, n_folds_used}{The number of folds, and the number of folds
#'   with a scale-level IMV (folds that are `NA` are left out of the averages).}
#' @examples
#' # Example IMV result
#' imvres <- as.matrix(t(c(ad1 = 0.02, ad2 = 0.03, ad3 = 0.05, ad4 = 0.01, all = 0.03)))
#' imv_summary <- summary_imvsem(imvres)
#' print(imv_summary)
#'
#' @export
summary_imvsem <- function(object, ...) {
  # Ensure input is a matrix or data frame
  if (!is.matrix(object) && !is.data.frame(object)) {
    stop("Input must be a matrix or data frame.")
  }

  # Integration method per model (attribute set by imvsem()), read before the
  # conversion drops it
  meth <- attr(object, "integration")
  integ <- if (is.null(meth)) NULL else apply(meth, 2, function(m) {
    m <- m[!is.na(m)]; if (!length(m)) return(NA_character_)
    tb <- table(m); if (length(tb) == 1) names(tb) else paste0(names(tb), " (", tb, " folds)", collapse = ", ")
  })

  # Convert to data frame if needed
  object <- as.data.frame(object)

  # Scale-level IMV
  scale_imv <- mean(object[["all"]], na.rm = TRUE)

  # Item-level IMVs
  item_level_imv <- object[, !colnames(object) %in% c("all", "fold"), drop = FALSE]
  item_avg <- colMeans(item_level_imv, na.rm = TRUE)
  item_level_summary <- data.frame(Item = names(item_avg), IMV = round(item_avg,4))
  rownames(item_level_summary) <- NULL

  # Number of items, folds, and folds with an IMV
  n_items <- ncol(item_level_imv)
  n_folds <- nrow(object); n_folds_used <- sum(!is.na(object[["all"]]))

  # Return summary as a list
  result <- list(
    scale_imv = scale_imv,
    item_level_imv = item_level_summary,
    n_items = n_items,
    integration = integ,
    n_folds = n_folds,
    n_folds_used = n_folds_used
  )
  class(result) <- "summary_imvsem"
  return(result)
}

#' Print Summary for IMV
#'
#' Custom print method for objects of class `summary_imvsem`.
#'
#' @param x An object of class `summary_imvsem` obtained from [summary_imvsem()].
#' @param ... Additional arguments (not used).
#' @return `x`, invisibly.
#'
#' @export
print.summary_imvsem <- function(x, ...) {
  if (!inherits(x, "summary_imvsem")) {
    stop("Input must be of class 'summary_imvsem'.")
  }

  cat("# IMV values\n")
  cat("# Number of items =", x$n_items, "\n")
  cat("# Scale-level IMV =", round(x$scale_imv, 4), "\n")
  if (!is.null(x$integration)) {
    lab <- c(sparse_grid = "sparse grid", genz_bretz = "Genz-Bretz")
    txt <- x$integration
    for (k in names(lab)) txt <- gsub(k, lab[[k]], txt, fixed = TRUE)
    cat("# Integration:", paste0(names(txt), ": ", txt, collapse = "; "), "\n")
  }
  if (!is.null(x$n_folds) && x$n_folds_used < x$n_folds) {
    cat("# Folds used =", x$n_folds_used, "of", x$n_folds, "\n")
  }
  cat("# Item-level IMV:\n")
  print(x$item_level_imv)
  invisible(x)
}
