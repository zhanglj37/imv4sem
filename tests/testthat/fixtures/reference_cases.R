# Cases for the regression check in test-predict_sem.R ("results agree with
# stored reference predictions"); shared with make_reference_predictions.R.
randX <- function(n, ov, seed, miss = .08) {
  set.seed(seed)
  X <- matrix(stats::rbinom(n * length(ov), 1, .5), n, length(ov), dimnames = list(NULL, ov))
  X[matrix(stats::runif(n * length(ov)) < miss, n, length(ov))] <- NA
  X[1, ] <- NA
  as.data.frame(X)
}
# one factor, nonzero nu, no residual covariances
ov1 <- paste0("x", 1:6); lam1 <- c(.7, .6, .5, .8, .6, .7)
hand1 <- list(ov = ov1, lambda = matrix(lam1, 6, 1, dimnames = list(ov1, "f")),
              tau = stats::setNames(c(.2, -.3, .5, 0, -.1, 1.5), ov1),
              psi_res = stats::setNames(1 - lam1^2, ov1), nu = stats::setNames(c(0, .1, 0, 0, -.2, 0), ov1),
              Phi = matrix(1, 1, 1, dimnames = list("f", "f")), alpha = 0, psi_diag = 1)
# three correlated factors, alpha != 0, a cross-loading, optionally three pairs
hand3 <- function(pairs) {
  ov <- paste0("x", 1:9)
  L <- matrix(0, 9, 3, dimnames = list(ov, c("a", "b", "c")))
  L[1:3, 1] <- c(.7, .6, .8); L[4:6, 2] <- c(.5, .7, .6); L[7:9, 3] <- c(.6, .6, .7); L[4, 1] <- .3
  Ph <- matrix(c(1, .4, .2, .4, 1, .3, .2, .3, 1), 3, dimnames = list(colnames(L), colnames(L)))
  p <- list(ov = ov, lambda = L, tau = stats::setNames(seq(-.8, .8, length.out = 9), ov),
            psi_res = stats::setNames(1 - rowSums((L %*% Ph) * L), ov),
            nu = stats::setNames(rep(0, 9), ov), Phi = Ph, alpha = c(.1, -.2, 0), psi_diag = rep(1, 3))
  if (pairs) p$pairs <- data.frame(j = c("x1", "x5", "x3"), k = c("x2", "x9", "x7"), r = c(.4, -.3, .25),
                                   stringsAsFactors = FALSE)
  p
}
# one factor, two pairs (x1, x2: r = .3; x3, x4: r = -.35), one single item
ov5 <- paste0("x", 1:5); lam5 <- c(.7, .6, .5, .8, .6)
pp <- list(ov = ov5, lambda = matrix(lam5, 5, 1, dimnames = list(ov5, "f")),
           tau = stats::setNames(c(.2, -.3, .5, 0, -.1), ov5),
           psi_res = stats::setNames(1 - lam5^2, ov5), nu = stats::setNames(rep(0, 5), ov5),
           Phi = matrix(1, 1, 1, dimnames = list("f", "f")), alpha = 0, psi_diag = 1,
           pairs = data.frame(j = c("x1", "x3"), k = c("x2", "x4"), r = c(.3, -.35), stringsAsFactors = FALSE))
pp_ext <- pp; pp_ext$pairs$r <- c(-.97, .95); pp_ext$tau[1:2] <- c(2.05, 2.05)
reference_cases <- list(
  hand1 = list(par = hand1, X = randX(60, ov1, 11)),
  hand3 = list(par = hand3(FALSE), X = randX(50, paste0("x", 1:9), 12)),
  hand3p = list(par = hand3(TRUE), X = randX(70, paste0("x", 1:9), 14, miss = .12)),
  pp = list(par = pp, X = randX(80, ov5, 13, miss = .15)),
  pp_ext = list(par = pp_ext, X = randX(80, ov5, 13, miss = .15)))
