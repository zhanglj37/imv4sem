

# Test the predict_sem function
test_that("predict_sem correctly predicts probabilities", {

  # Load dataset
  data_path <- system.file("extdata", "BPI.dat", package = "imv4sem")
  expect_true(file.exists(data_path), info = "Dataset file exists in extdata")
  data <- read.table(data_path, header = TRUE)

  # Define observed variables
  vary <- colnames(data)

  # Define the model
  model <- '
  AnxDep =~ NA*ad1 + ad2 + ad3 + ad4 + ad5
  Headstr =~ NA*hs1 + hs2 + hs3 + hs4 + hs5
  Antisoc =~ NA*as1 + as2 + as3 + as4 + as5 + as6
  Hyperac =~ NA*hy1 + hy2 + hy3 + hy4 + hy5
  PeerProb =~ NA*pp1 + pp2 + pp3
  Depend =~ NA*de1 + de2 + de3 + de4
  AnxDep ~~ 1*AnxDep
  Headstr ~~ 1*Headstr
  Antisoc ~~ 1*Antisoc
  Hyperac ~~ 1*Hyperac
  PeerProb ~~ 1*PeerProb
  Depend ~~ 1*Depend
  '

  # Split data into training and testing datasets
  set.seed(123)
  train_indices <- sample(1:nrow(data), size = round(0.7 * nrow(data)))
  train <- data[train_indices, ]
  test <- data[-train_indices, ]

  # Call predict_sem. The sparse grid is chosen explicitly: with this split the
  # 6-factor model estimates a loading above .9 (pp1), for which "auto" would
  # switch to the much slower Genz-Bretz integration; this test checks the output only.
  expect_warning(yprob <- predict_sem(train = train, test = test, model = model, vary = vary,
                                      integration = "sparse_grid"), class = "imv4sem_high_loading")

  # Test if output is a matrix
  expect_true(is.matrix(yprob), info = "Output should be a matrix.")

  # Test if column names match 'vary'
  expect_equal(colnames(yprob), vary, info = "Column names should match the 'vary' argument.")

  # Test if matrix has the correct number of rows
  expect_equal(nrow(yprob), nrow(test), info = "Number of rows in the output should match the number of rows in the 'test' dataset.")

  # Test if probabilities are in range [0, 1]
  expect_true(all(yprob >= 0 & yprob <= 1), info = "All probabilities should be between 0 and 1.")

})

# ---- residual covariances between disjoint pairs of items ----

# hand-built parameters of a one-factor model with two residually correlated
# pairs (x1, x2: r = 0.3; x3, x4: r = -0.35) and one single item (x5)
.pair_par <- function() {
  ov <- paste0("x", 1:5); lam <- c(.7, .6, .5, .8, .6)
  list(ov = ov, lambda = matrix(lam, 5, 1, dimnames = list(ov, "f")),
       tau = stats::setNames(c(.2, -.3, .5, 0, -.1), ov),
       psi_res = stats::setNames(1 - lam^2, ov), nu = stats::setNames(rep(0, 5), ov),
       Phi = matrix(1, 1, 1, dimnames = list("f", "f")), alpha = 0, psi_diag = 1,
       pairs = data.frame(j = c("x1", "x3"), k = c("x2", "x4"), r = c(.3, -.35),
                          stringsAsFactors = FALSE))
}
.pair_X <- function() {
  set.seed(2)
  X <- matrix(stats::rbinom(5 * 40, 1, .5), 40, 5, dimnames = list(NULL, paste0("x", 1:5)))
  X[1, 2] <- NA; X[2, 1] <- NA; X[3, 1:2] <- NA; X[4, 5] <- NA; X[5, 3] <- NA
  as.data.frame(X)
}

test_that("bivariate normal cells agree with numerical integration and stay in (0, 1)", {
  g <- expand.grid(h = c(-3, -0.5, 0, 1.2), k = c(-2, 0.3, 2.5), r = c(-0.99, -0.4, 0, 0.6, 0.99))
  cp <- mapply(function(h, k, r) exp(imv4sem:::.lpbvn(h, k, r)), g$h, g$k, g$r)
  ex <- mapply(function(h, k, r) stats::integrate(function(z) stats::dnorm(z) *
               stats::pnorm((k - r * z) / sqrt(1 - r^2)), -Inf, h, rel.tol = 1e-13)$value,
               g$h, g$k, g$r)
  big <- ex > 1e-12
  expect_lt(max(abs(cp[big] - ex[big]) / ex[big]), 1e-8)
  Zb <- cbind(c(-8, 8, -10), c(-8, -8, 10)); Rb <- matrix(c(1, -0.5, -0.5, 1), 2)
  tail <- sapply(list(c(1, 1), c(1, 0), c(0, 1), c(0, 0)), function(v)
    exp(imv4sem:::.block_logcell(Zb, Rb, 1:2, v)))
  expect_true(all(tail > 0 & tail <= 1))
  # far tails: relative accuracy (raw pbivnorm has a relative error of 9e-4 at
  # rho = 0.3, a = b = -10, p about 1e-36)
  lref <- function(a, b, r) {
    s <- sqrt(1 - r^2)
    lf <- function(u) stats::dnorm(u, log = TRUE) + stats::pnorm((b - r * u) / s, log.p = TRUE)
    sh <- max(lf(seq(a - 40, a, length.out = 40001)))
    log(stats::integrate(function(u) exp(lf(u) - sh), -Inf, a, rel.tol = 1e-13, abs.tol = 0,
                         subdivisions = 2000L)$value) + sh
  }
  for (cs in list(c(-10, -10, .3), c(-12, -12, .1), c(-8, -8, -.3), c(-9, -3, .3))) {
    expect_lt(abs(imv4sem:::.lpbvn(cs[1], cs[2], cs[3]) - lref(cs[1], cs[2], cs[3])), 1e-10)
  }
  # log cells never exceed 0 (trivariate quadrature can round above 1)
  set.seed(3); Ub <- matrix(stats::runif(3 * 2000, 3, 12), ncol = 3)
  R_tri <- matrix(c(1, .5, .3, .5, 1, .4, .3, .4, 1), 3)
  expect_true(all(imv4sem:::.block_logcell(Ub, R_tri, 1:3, c(1, 1, 1)) <= 0))
  expect_true(all(imv4sem:::.block_logcell(Ub, R_tri, 1:2, c(1, 1)) <= 0))
})

# Both integration methods; tolerances are about 3 to 10 times the errors
# measured for these cases (sparse grid up to about 3e-6 for blocks of 2-3
# items and 1e-4 with an augmented block of 4; Genz-Bretz up to about 8e-5,
# its relative error tolerance being 2e-4).
.methods <- c("sparse_grid", "genz_bretz")
.tol_gb <- 3e-4
.lp <- function(par, X, vary, method = "sparse_grid") imv4sem:::.loo_predict(par, X, vary, method)$loo_int

test_that("pair predictions equal the exact conditional probabilities", {
  skip_if_not_installed("mvtnorm")
  par <- .pair_par(); X <- .pair_X(); ov <- par$ov
  th <- diag(par$psi_res)
  for (p in 1:2) {
    j <- match(par$pairs$j[p], ov); k <- match(par$pairs$k[p], ov)
    th[j, k] <- th[k, j] <- par$pairs$r[p] * sqrt(th[j, j] * th[k, k])
  }
  Sig <- par$lambda %*% t(par$lambda) + th
  porth <- function(x) {
    o <- !is.na(x)
    if (!any(o)) return(1)
    lo <- ifelse(x[o] == 1, par$tau[o], -Inf); hi <- ifelse(x[o] == 1, Inf, par$tau[o])
    as.numeric(mvtnorm::pmvnorm(lo, hi, sigma = Sig[o, o, drop = FALSE],
                                algorithm = mvtnorm::Miwa(steps = 512)))
  }
  ex <- t(apply(as.matrix(X), 1, function(x) vapply(1:5, function(j) {
    x1 <- x; x1[j] <- 1; x0 <- x; x0[j] <- NA
    porth(x1) / porth(x0)
  }, numeric(1))))
  for (m in .methods) {
    pr <- .lp(par, X, ov, m)
    expect_lt(max(abs(pr - ex)), if (m == "sparse_grid") 1e-5 else .tol_gb)
    # vary with only one item of a pair, in a different order
    expect_equal(.lp(par, X[, rev(ov)], c("x5", "x2"), m), pr[, c("x5", "x2")], tolerance = 1e-12)
  }
})

test_that("a pair equals an extra factor loading on its two items", {
  par <- .pair_par(); X <- .pair_X(); ov <- par$ov
  q <- par; L <- cbind(par$lambda, g1 = 0, g2 = 0); ps <- par$psi_res
  for (p in 1:2) {
    j <- match(par$pairs$j[p], ov); k <- match(par$pairs$k[p], ov)
    cc <- par$pairs$r[p] * sqrt(ps[j] * ps[k])
    a <- sqrt(abs(cc) * sqrt(ps[j] / ps[k])); b <- cc / a
    L[j, 1 + p] <- a; L[k, 1 + p] <- b
    ps[j] <- ps[j] - a^2; ps[k] <- ps[k] - b^2
  }
  q$lambda <- L; q$psi_res <- ps; q$Phi <- diag(3); dimnames(q$Phi) <- list(colnames(L), colnames(L))
  q$alpha <- rep(0, 3); q$psi_diag <- rep(1, 3); q$pairs <- q$pairs[0, ]
  expect_lt(max(abs(.lp(par, X, ov) - .lp(q, X, ov))), 1e-4)
})

test_that("parameters without blocks, aug or pairs elements are accepted", {
  par <- .pair_par(); X <- .pair_X()
  par0 <- par[setdiff(names(par), c("pairs", "blocks", "aug"))]
  for (m in .methods) expect_false(anyNA(.lp(par0, X[-(1:5), ], par$ov, m)))
})

test_that("a model with a residual covariance runs in all user functions", {
  set.seed(4)
  n <- 800; eta <- stats::rnorm(n); e <- cbind(stats::rnorm(n), stats::rnorm(n))
  e12 <- cbind(e[, 1], 0.5 * e[, 1] + sqrt(0.75) * e[, 2]) * sqrt(0.51)
  ystar <- cbind(0.7 * eta + e12, sapply(1:4, function(j) 0.7 * eta + stats::rnorm(n, sd = sqrt(0.51))))
  d <- as.data.frame((ystar > 0) * 1L); names(d) <- paste0("y", 1:6)
  m1 <- "f =~ y1 + y2 + y3 + y4 + y5 + y6"
  m2 <- "f =~ y1 + y2 + y3 + y4 + y5 + y6\n y1 ~~ y2"
  par <- imv4sem:::.cfa_params(imv4sem:::.fit_cfa(m2, d))
  expect_length(par$blocks, 1)
  expect_equal(par$blocks[[1]]$items, c("y1", "y2"))
  p <- predict_sem(d[1:600, ], d[601:800, ], m2, names(d), cores = 1)
  expect_true(all(p > 0 & p < 1))
  expect_true(all(predict_insample(d, m2, names(d), cores = 1) > 0))
  r <- imvsem(m1, m2, names(d), d, nfold = 2, cores = 1)
  expect_true(all(is.finite(r[, "all"])))
})

test_that("near-impossible pair patterns keep their likelihood (no flattening)", {
  # one factor, six items, pair (y1, y2). Setting 1: r = -0.97, both rare, both
  # endorsed. Setting 2: r = +0.9, tau = (-2.5, 2.5), pattern 0/1 on the pair
  # (a mixed cell with effective correlation -0.9, where pbivnorm alone is noise).
  ov <- paste0("y", 1:6); lam <- rep(0.7, 6)
  g <- seq(-9, 9, length.out = 3001); lw <- stats::dnorm(g, log = TRUE)
  check <- function(r, tau12, pats) {
    tau <- c(tau12, 0, 0, 0, 0)
    par <- list(ov = ov, lambda = matrix(lam, 6, 1, dimnames = list(ov, "f")),
                tau = stats::setNames(tau, ov), psi_res = stats::setNames(1 - lam^2, ov),
                nu = stats::setNames(rep(0, 6), ov), Phi = matrix(1, 1, 1, dimnames = list("f", "f")),
                alpha = 0, psi_diag = 1,
                pairs = data.frame(j = "y1", k = "y2", r = r, stringsAsFactors = FALSE))
    z <- outer(g, lam) - matrix(tau, length(g), 6, byrow = TRUE)
    z <- sweep(z, 2, sqrt(1 - lam^2), "/")
    # reference: dense grid over the factor; pair cells by numerical integration
    # (log of the cell; the integrand is rescaled by its maximum on a coarse grid)
    lcell <- function(a, b, rho) vapply(seq_along(a), function(i) {
      s <- sqrt(1 - rho^2)
      lf <- function(u) stats::dnorm(u, log = TRUE) + stats::pnorm((b[i] - rho * u) / s, log.p = TRUE)
      sh <- max(lf(seq(min(a[i], 0) - 12, a[i], length.out = 400)))
      log(stats::integrate(function(u) exp(lf(u) - sh), -Inf, a[i], rel.tol = 1e-10,
                           abs.tol = 0)$value) + sh
    }, numeric(1))
    lc <- list()
    for (s1 in c(-1, 1)) for (s2 in c(-1, 1))
      lc[[paste(s1, s2)]] <- lcell(s1 * z[, 1], s2 * z[, 2], s1 * s2 * r)
    loglik <- function(x) {
      out <- lw
      for (j in 3:6) if (!is.na(x[j])) out <- out + stats::pnorm(if (x[j] == 1) z[, j] else -z[, j], log.p = TRUE)
      if (!is.na(x[1]) && !is.na(x[2])) out <- out + lc[[paste(2 * x[1] - 1, 2 * x[2] - 1)]]
      else if (!is.na(x[1])) out <- out + stats::pnorm((2 * x[1] - 1) * z[, 1], log.p = TRUE)
      else if (!is.na(x[2])) out <- out + stats::pnorm((2 * x[2] - 1) * z[, 2], log.p = TRUE)
      m <- max(out); m + log(sum(exp(out - m)))
    }
    ref <- t(apply(pats, 1, function(x) vapply(1:6, function(j) {
      x1 <- x; x1[j] <- 1; x0 <- x; x0[j] <- NA
      exp(loglik(x1) - loglik(x0))
    }, numeric(1))))
    X <- as.data.frame(pats); names(X) <- ov
    # residual correlations of .9 or more in absolute value: "auto" uses Genz-Bretz
    expect_identical(imv4sem:::.choose_method(par)$method, "genz_bretz")
    list(par = par, X = X, ref = ref)
  }
  ok <- function(pr, ref) {
    expect_lt(max(abs(pr - ref)), 1e-3)
    expect_lt(max(abs(log(pr) - log(ref))), 0.05)
  }
  # (1) both rare items endorsed despite r = -0.97: Genz-Bretz is accurate (the
  # sparse grid is not, which is why "auto" switches)
  case1 <- check(-0.97, c(2.05, 2.05),
              rbind(c(1, 1, 0, 0, 0, 1), c(1, 1, 0, 1, 1, 0), c(1, 1, NA, 0, 0, 0), c(1, 0, 0, 1, 0, 1)))
  ok(.lp(case1$par, case1$X, ov, "genz_bretz"), case1$ref)
  # (2) opposite answers despite r = +0.9 and opposite extreme thresholds: the
  # orthant probabilities underflow, so Genz-Bretz gives NA for these persons
  # (documented; the sparse grid, working on the log scale, is accurate here)
  case2 <- check(0.9, c(-2.5, 2.5),
              rbind(c(0, 1, 0, 0, 0, 0), c(0, 1, 1, 1, 1, 1), c(0, 1, NA, 1, 0, 1)))
  pg <- .lp(case2$par, case2$X, ov, "genz_bretz")
  expect_true(all(is.na(pg)))
  ok(.lp(case2$par, case2$X, ov, "sparse_grid"), case2$ref)
})

test_that("responses other than 0/1 are rejected", {
  par <- .pair_par(); X <- .pair_X(); X[1, 1] <- 2
  for (m in .methods) {
    expect_error(.lp(par, X, par$ov, m), "0/1")
    expect_error(.lp(par, .pair_X(), c("x1", "x1"), m), "duplicated")
  }
})

# ---- residual-covariance blocks of 3 and 4+ items ----

# Hand-built one- or multi-factor parameters; rc: list of c(j, k, r) residual
# correlations. Blocks of 2-3 items go to $blocks, 4+ to $aug; $Rfull keeps the
# full residual correlation matrix for the references below.
.mkpar <- function(lam, tau, rc, Phi = diag(ncol(lam))) {
  J <- nrow(lam); K <- ncol(lam); ov <- paste0("x", seq_len(J))
  dimnames(lam) <- list(ov, paste0("f", seq_len(K)))
  dimnames(Phi) <- list(colnames(lam), colnames(lam))
  psi <- 1 - rowSums((lam %*% Phi) * lam)
  Rf <- diag(J)
  for (r in rc) Rf[r[1], r[2]] <- Rf[r[2], r[1]] <- r[3]
  comp <- imv4sem:::.components(Rf != 0 & row(Rf) != col(Rf))
  blocks <- list(); aug <- list()
  for (c in unique(comp[comp > 0])) {
    it <- which(comp == c); R <- Rf[it, it, drop = FALSE]; dimnames(R) <- list(ov[it], ov[it])
    b <- list(items = ov[it], R = R)
    if (length(it) <= 3) blocks[[length(blocks) + 1]] <- b
    else aug[[length(aug) + 1]] <- c(b, list(Theta = R * sqrt(outer(psi[it], psi[it]))))
  }
  list(ov = ov, lambda = lam, tau = stats::setNames(tau, ov), psi_res = stats::setNames(psi, ov),
       nu = stats::setNames(rep(0, J), ov), Phi = Phi, alpha = rep(0, K), psi_diag = rep(1, K),
       blocks = blocks, aug = aug, Rfull = Rf)
}
# Exact P(x_ij = 1 | x_i,-j) given a quadrature over eta (S x K matrix eta,
# weights w): item probabilities and block cells from mvtnorm (TVPACK for 2-3
# items, Miwa for 4+).
.ref_quad <- function(par, X, eta, w) {
  ov <- par$ov; J <- length(ov)
  if (is.null(par$Rfull)) {                      # from .cfa_params(): rebuild R
    par$Rfull <- diag(J)
    for (b in c(par$blocks, par$aug)) {
      i <- match(b$items, ov); par$Rfull[i, i] <- b$R
    }
  }
  z <- sweep(sweep(eta %*% t(par$lambda), 2, par$nu - par$tau, "+"), 2, sqrt(par$psi_res), "/")
  Rf <- par$Rfull
  comp <- imv4sem:::.components(Rf != 0 & row(Rf) != col(Rf))
  cache <- new.env()
  cellp <- function(it, x) {
    key <- paste(paste(it, collapse = ","), paste(x, collapse = ","))
    if (is.null(cache[[key]])) {
      s <- 2 * x - 1
      cache[[key]] <- if (length(it) == 1) stats::pnorm(s * z[, it]) else {
        alg <- if (length(it) <= 3) mvtnorm::TVPACK(abseps = 1e-15) else mvtnorm::Miwa(steps = 256)
        Rs <- Rf[it, it] * outer(s, s)
        vapply(seq_len(nrow(z)), function(i) as.numeric(
          mvtnorm::pmvnorm(upper = s * z[i, it], corr = Rs, algorithm = alg)), 0)
      }
    }
    cache[[key]]
  }
  lik <- function(x) {
    o <- which(!is.na(x)); v <- w
    for (j in o[comp[o] == 0]) v <- v * cellp(j, x[j])
    for (c in unique(comp[o][comp[o] > 0])) { it <- o[comp[o] == c]; v <- v * cellp(it, x[it]) }
    sum(v)
  }
  t(apply(as.matrix(X[, ov]), 1, function(x) vapply(seq_len(J), function(j) {
    x1 <- x; x1[j] <- 1; x0 <- x; x0[j] <- NA; lik(x1) / lik(x0) }, numeric(1))))
}
# ... by Gauss-Hermite over a single factor with mean alpha and variance Phi
# (exact up to about 1e-10)
.ref_gh <- function(par, X, n = 80) {
  k <- seq_len(n - 1); Jm <- matrix(0, n, n)
  Jm[cbind(k, k + 1)] <- Jm[cbind(k + 1, k)] <- sqrt(k)
  e <- eigen(Jm, symmetric = TRUE)
  .ref_quad(par, X, matrix(par$alpha + sqrt(par$Phi[1, 1]) * e$values, n, 1), e$vectors[1, ]^2)
}
# Responses with every answer pattern (incl. missing) of items 1-3, the
# other items random with some missing.
.blockX <- function(J, seed) {
  set.seed(seed)
  g <- as.matrix(expand.grid(c(0, 1, NA), c(0, 1, NA), c(0, 1, NA)))
  X <- matrix(stats::rbinom(nrow(g) * J, 1, .5), nrow(g), J)
  X[, 1:3] <- g
  X[matrix(stats::runif(nrow(g) * J) < .15, nrow(g), J) & col(X) > 3] <- NA
  colnames(X) <- paste0("x", seq_len(J)); as.data.frame(X)
}

test_that("trivariate cells agree with TVPACK and a 1-D reference, incl. near-singular R", {
  skip_if_not_installed("mvtnorm")
  set.seed(8)
  U <- rbind(c(0, 0, 0), c(-1, 1, -1), c(1.5, -1, 0.5), c(-2, -2, 2), matrix(stats::runif(18, -3, 3), 6))
  eq <- function(a, b, c) matrix(c(1, a, b, a, 1, c, b, c, 1), 3)
  # (a) random and moderately singular matrices, TVPACK reference
  Rs <- list(eq(.3, -.2, .5), eq(-.6, .5, -.4), eq(.9, .85, .8), eq(-.45, -.45, -.45),
             eq(.95, -.95, -.95))
  for (R in Rs) {
    tv <- apply(U, 1, function(u) as.numeric(mvtnorm::pmvnorm(upper = u, corr = R,
                algorithm = mvtnorm::TVPACK(abseps = 1e-15))))
    en <- exp(imv4sem:::.lpmvn3(U, R))
    ok <- tv > 1e-9
    expect_lt(max(abs(en[ok] / tv[ok] - 1)), 1e-6)
  }
  # (b) near-singular one-factor structures R_kl = a_k a_l (both signs), down
  # to rho_min about 1e-6: P(Y <= u) = int phi(w) prod_l Phi((u_l - a_l w) / s_l) dw
  for (a in list(c(.9999995, .9999995, .9999995), c(.99999, -.99999, .9999), c(-.9995, .999, .99))) {
    R <- outer(a, a); diag(R) <- 1; s <- sqrt(1 - a^2)
    ref <- apply(U, 1, function(u) {
      lf <- function(w) stats::dnorm(w, log = TRUE) + rowSums(matrix(sapply(1:3, function(l)
        stats::pnorm((u[l] - a[l] * w) / s[l], log.p = TRUE)), length(w)))
      br <- sort(unique(c(-12, 12, pmin(pmax(outer(u / a, c(-8, -4, -2, -1, 0, 1, 2, 4, 8) * max(s), "+"), -12), 12))))
      sh <- max(lf(seq(-12, 12, length.out = 20001)))      # integrand scaled by its maximum
      f <- function(w) exp(lf(w) - sh)
      exp(sh) * sum(vapply(seq_len(length(br) - 1), function(i) stats::integrate(f, br[i], br[i + 1],
        rel.tol = 1e-12, abs.tol = 1e-16, subdivisions = 1000L)$value, 0))
    })
    en <- exp(imv4sem:::.lpmvn3(U, R))
    ok <- ref > 1e-12
    expect_lt(max(abs(en[ok] / ref[ok] - 1)), 1e-6)
  }
})


test_that("3-item blocks agree with a Gauss-Hermite reference", {
  skip_if_not_installed("mvtnorm")
  lam <- matrix(c(.7, .6, .5, .8, .6, .65), 6, 1); tau <- c(.2, -.3, .5, 0, -.1, .8)
  X <- .blockX(6, 3)
  cases <- list(star = list(c(1, 2, .4), c(1, 3, .35)),
                chain = list(c(1, 2, .5), c(2, 3, -.3)),
                full = list(c(1, 2, .5), c(1, 3, .4), c(2, 3, .45)),
                mixed = list(c(1, 2, .6), c(1, 3, -.5), c(2, 3, -.2), c(4, 5, -.4)))
  for (cs in cases) {
    par <- .mkpar(lam, tau, cs); ref <- .ref_gh(par, X)
    expect_lt(max(abs(.lp(par, X, par$ov) - ref)), 2e-5)
    expect_lt(max(abs(.lp(par, X, par$ov, "genz_bretz") - ref)), .tol_gb)
  }
  # vary: a subset in another order
  pr <- .lp(par, X, par$ov)
  expect_equal(.lp(par, X[, rev(par$ov)], c("x5", "x2")), pr[, c("x5", "x2")], tolerance = 1e-12)
  # three correlated factors: two 3-item blocks, a pair and single items; the
  # two methods agree
  lam9 <- matrix(0, 9, 3); lam9[1:3, 1] <- c(.7, .6, .5); lam9[4:6, 2] <- c(.6, .7, .5)
  lam9[7:9, 3] <- c(.6, .5, .7)
  Phi <- matrix(.3, 3, 3); diag(Phi) <- 1
  par <- .mkpar(lam9, seq(-.6, .6, length.out = 9),
                list(c(1, 2, .3), c(2, 4, .3), c(5, 6, -.3), c(6, 7, .25), c(8, 9, .4)), Phi)
  X <- .blockX(9, 5)[1:30, ]
  expect_lt(max(abs(.lp(par, X, par$ov) - .lp(par, X, par$ov, "genz_bretz"))), .tol_gb)
})

test_that("improper blocks give NA, and too many dimensions an error", {
  lam <- matrix(c(.7, .6, .5, .8, .6, .65), 6, 1); X <- .blockX(6, 4)
  par <- .mkpar(lam, rep(0, 6), list(c(1, 2, .4), c(1, 3, .35)))
  bad <- par; bad$psi_res["x2"] <- -0.1
  sing <- par; r <- 1 - 1e-9
  sing$blocks[[1]]$R[] <- c(1, r, r, r, 1, r^2, r, r^2, 1)
  for (m in .methods) {
    expect_true(all(is.na(.lp(bad, X, par$ov, m))))
    expect_true(all(is.na(.lp(sing, X, par$ov, m))))
  }
  expect_identical(imv4sem:::.block_problem(bad), "non-positive residual variance")
  pr <- .mkpar(lam, rep(0, 6), list(c(1, 2, 1 - 1e-9)))
  expect_identical(imv4sem:::.block_problem(pr), "residual correlation outside (-1, 1)")
  # 18 factors + a block of 4 (3 added dimensions) = 21 > 20 for the sparse grid
  L <- matrix(0, 22, 18); L[cbind(1:18, 1:18)] <- .6; L[19:22, 1] <- .5
  big <- .mkpar(L, rep(0, 22), list(c(19, 20, .3), c(20, 21, .3), c(21, 22, .3)))
  Xb <- as.data.frame(matrix(1, 3, 22, dimnames = list(NULL, big$ov)))
  expect_error(.lp(big, Xb, big$ov), "21 integration dimensions")
})

test_that("augmentation of blocks of 4+ items is exact in Theta and matches the pair path", {
  lam <- matrix(c(.7, .6, .5, .8, .6), 5, 1)
  par <- .mkpar(lam, c(.2, -.3, .5, 0, -.1), list(c(1, 2, .4), c(2, 3, -.3), c(3, 4, .35), c(1, 4, .2)))
  a <- imv4sem:::.augment_blocks(par)
  it <- par$aug[[1]]$items
  A <- a$lambda[it, -1, drop = FALSE]
  expect_equal(A %*% t(A) + diag(a$psi_res[it]), par$aug[[1]]$Theta, tolerance = 1e-12)
  expect_length(a$aug, 0); expect_identical(a$aug_items, it)
  # a pair forced through the augmentation agrees with the exact pair cells
  pp <- .mkpar(lam, c(.2, -.3, .5, 0, -.1), list(c(1, 2, .5)))
  pa <- pp; pa$aug <- list(c(pp$blocks[[1]], list(Theta = pp$blocks[[1]]$R *
    sqrt(outer(pp$psi_res[1:2], pp$psi_res[1:2]))))); pa$blocks <- list()
  X <- .blockX(5, 6)
  expect_lt(max(abs(.lp(pp, X, pp$ov) - .lp(pa, X, pp$ov))), 1e-4)
  expect_lt(max(abs(.lp(pa, X, pp$ov, "genz_bretz") - .lp(pp, X, pp$ov))), .tol_gb)
})

test_that("a block of 4 with a 3-block, a pair and single items agrees with Gauss-Hermite", {
  skip_if_not_installed("mvtnorm")
  lam <- matrix(c(.6, .5, .7, .6, .5, .6, .7, .5, .6, .7), 10, 1)
  par <- .mkpar(lam, seq(-.8, .8, length.out = 10),
                list(c(1, 2, .4), c(2, 3, .3), c(3, 4, .35), c(1, 4, .2),   # block of 4
                     c(5, 6, .3), c(6, 7, -.3),                               # block of 3
                     c(8, 9, .4)))                                            # pair
  X <- .blockX(10, 7)[c(1:6, 14, 27), ]
  X[2, 1:4] <- c(1, NA, 0, 1)
  ref <- .ref_gh(par, X)
  expect_lt(max(abs(.lp(par, X, par$ov) - ref)), 5e-4)
  expect_lt(max(abs(.lp(par, X, par$ov, "genz_bretz") - ref)), .tol_gb)
})

test_that("results agree with stored reference predictions", {
  # fixtures/reference_predictions.rds: predictions of both methods for the
  # cases built in fixtures/make_reference_predictions.R (regression check;
  # tolerance 1e-10 for floating-point differences between platforms)
  ref <- readRDS(test_path("fixtures", "reference_predictions.rds"))
  source(test_path("fixtures", "reference_cases.R"), local = TRUE)
  for (nm in names(ref)) {
    cs <- reference_cases[[ref[[nm]]$case]]
    expect_equal(.lp(cs$par, cs$X, ref[[nm]]$vary, ref[[nm]]$method), ref[[nm]]$p,
                 tolerance = 1e-10, label = nm)
  }
})

test_that("an item with residual covariances with two items runs and is correct", {
  # a block of 3 items
  set.seed(3)
  eta <- stats::rnorm(600)
  d <- as.data.frame(sapply(1:6, function(j) as.integer(0.7 * eta + stats::rnorm(600, sd = 0.7) > 0)))
  names(d) <- paste0("y", 1:6)
  m <- "f =~ y1 + y2 + y3 + y4 + y5 + y6\n y1 ~~ y2\n y1 ~~ y3"
  fit <- imv4sem:::.fit_cfa(m, d)
  par <- imv4sem:::.cfa_params(fit)
  expect_length(par$blocks, 1)
  expect_equal(par$blocks[[1]]$items, c("y1", "y2", "y3"))
  expect_length(par$aug, 0)
  th <- lavaan::lavInspect(fit, "est")$theta
  expect_equal(par$blocks[[1]]$R[1, 2], th["y1", "y2"] / sqrt(th["y1", "y1"] * th["y2", "y2"]))
  p <- predict_sem(d[1:450, ], d[451:600, ], m, names(d), cores = 1)
  expect_true(all(p > 0 & p < 1))
  skip_if_not_installed("mvtnorm")
  X <- d[451:480, ]; X[1, 1] <- NA; X[2, 2:3] <- NA
  ref <- .ref_gh(par, X)
  expect_lt(max(abs(.lp(par, X, names(d)) - ref)), 2e-5)
  expect_lt(max(abs(.lp(par, X, names(d), "genz_bretz") - ref)), .tol_gb)
})

test_that("3-item blocks keep exact cells when the model also has a block of 4+ items", {
  lam <- matrix(c(.6, .5, .7, .6, .5, .6, .7, .5, .6, .7), 10, 1)
  rc <- list(c(1, 2, .4), c(2, 3, .3), c(3, 4, .35), c(1, 4, .2), c(5, 6, .3), c(6, 7, -.3), c(8, 9, .4))
  par <- .mkpar(lam, seq(-.8, .8, length.out = 10), rc)
  sp <- imv4sem:::.sg_prepare(par)
  # only the block of 4 adds dimensions; the 3-item block and the pair stay as cells
  expect_identical(sp$aug_items, paste0("x", 1:4))
  expect_identical(ncol(sp$lambda), 1L + 3L)
  expect_setequal(unlist(lapply(sp$blocks, `[[`, "items")), paste0("x", 5:9))
  skip_if_not_installed("mvtnorm")
  X <- .blockX(10, 7)[1:12, ]
  p3 <- .mkpar(lam, seq(-.8, .8, length.out = 10), rc[5:7])
  expect_lt(max(abs(.lp(p3, X, p3$ov) - .ref_gh(p3, X))), 2e-5)
})

test_that("factor items: levels 0, 1 equal numeric data, anything else is an error", {
  set.seed(4)
  n <- 300; eta <- stats::rnorm(n); u <- stats::rnorm(n)    # u: residual covariance of y1, y2
  d <- as.data.frame(sapply(1:5, function(j) as.integer(0.7 * eta + (j <= 2) * 0.4 * u +
                                                         stats::rnorm(n, sd = 0.6) > 0)))
  names(d) <- paste0("y", 1:5)
  m <- "f =~ y1 + y2 + y3 + y4 + y5\n y1 ~~ y2"
  df <- d; for (j in names(d)) df[[j]] <- factor(d[[j]], levels = 0:1)
  do <- d; for (j in names(d)) do[[j]] <- ordered(d[[j]], levels = 0:1)
  p <- predict_sem(d[1:200, ], d[201:300, ], m, names(d), cores = 1)
  expect_identical(predict_sem(df[1:200, ], df[201:300, ], m, names(d), cores = 1), p)
  expect_identical(predict_sem(do[1:200, ], do[201:300, ], m, names(d), cores = 1), p)
  expect_identical(predict_insample(do, m, names(d), cores = 1),
                   predict_insample(d, m, names(d), cores = 1))
  expect_identical(imvsem("f =~ y1 + y2 + y3 + y4 + y5", m, names(d), do, nfold = 2, cores = 1),
                   imvsem("f =~ y1 + y2 + y3 + y4 + y5", m, names(d), d, nfold = 2, cores = 1))
  expect_identical(imvsem(m, NULL, names(d), do, nfold = 1, cores = 1),
                   imvsem(m, NULL, names(d), d, nfold = 1, cores = 1))
  rev <- do; rev$y3 <- ordered(d$y3, levels = 1:0)
  expect_error(predict_sem(d[1:200, ], rev[201:300, ], m, names(d), cores = 1), "y3")
  expect_error(predict_sem(rev[1:200, ], d[201:300, ], m, names(d), cores = 1), "coded 0/1")
  yn <- d; yn$y1 <- factor(ifelse(d$y1 == 1, "yes", "no"))
  expect_error(imvsem(m, NULL, names(d), yn, nfold = 2, cores = 1), "coded 0/1")
  ch <- d; ch$y2 <- as.character(d$y2)
  expect_error(.lp(imv4sem:::.cfa_params(imv4sem:::.fit_cfa(m, d)), ch, names(d)), "coded 0/1")
})

test_that("zero rows give empty results for both methods", {
  par <- .pair_par(); X <- .pair_X()
  for (m in .methods) {
    expect_identical(.lp(par, X[0, ], c("x3", "x1"), m),
                     matrix(numeric(0), 0, 2, dimnames = list(NULL, c("x3", "x1"))))
  }
})

test_that("Genz-Bretz predictions match brute-force integration, also with missing responses", {
  # one factor, 5 items, one residual covariance (x2, x3), item 1 with loading .93
  lam <- c(.93, .6, .7, .5, .6); tau <- c(-.3, .2, 0, .4, -.1)
  par <- list(ov = paste0("x", 1:5), lambda = matrix(lam, 5, 1, dimnames = list(paste0("x", 1:5), "F")),
              tau = setNames(tau, paste0("x", 1:5)), psi_res = setNames(1 - lam^2, paste0("x", 1:5)),
              nu = setNames(rep(0, 5), paste0("x", 1:5)), Phi = matrix(1, 1, 1, dimnames = list("F", "F")),
              alpha = 0, psi_diag = 1, aug = list())
  rho23 <- .3
  par$blocks <- list(list(items = c("x2", "x3"), R = matrix(c(1, rho23, rho23, 1), 2, dimnames = list(c("x2", "x3"), c("x2", "x3")))))
  X <- rbind(c(1, 0, 0, 1, 1), c(0, NA, NA, 1, 0), c(1, NA, 1, 0, NA), c(0, 1, NA, NA, 1))
  colnames(X) <- par$ov
  # brute force: P(x) = int prod_k P(x_k | eta) (bivariate for the block) phi(eta) d eta
  s <- sqrt(par$psi_res)
  px <- function(x) stats::integrate(function(e) vapply(e, function(eta) {
    m <- lam * eta; p <- 1
    for (k in c(1, 4, 5)) if (!is.na(x[k])) { q <- stats::pnorm((m[k] - tau[k]) / s[k]); p <- p * if (x[k] == 1) q else 1 - q }
    o <- which(!is.na(x[2:3])) + 1
    if (length(o) == 1) { q <- stats::pnorm((m[o] - tau[o]) / s[o]); p <- p * if (x[o] == 1) q else 1 - q }
    if (length(o) == 2) {
      lo <- ifelse(x[2:3] == 1, (tau[2:3] - m[2:3]) / s[2:3], -Inf); up <- ifelse(x[2:3] == 1, Inf, (tau[2:3] - m[2:3]) / s[2:3])
      p <- p * mvtnorm::pmvnorm(lo, up, corr = matrix(c(1, rho23, rho23, 1), 2))
    }
    p * stats::dnorm(eta) }, 0), -8, 8, rel.tol = 1e-10)$value
  ref <- t(apply(X, 1, function(x) vapply(1:5, function(j) { x1 <- x; x1[j] <- 1; x0 <- x; x0[j] <- 0
    a <- px(x1); a / (a + px(x0)) }, 0)))
  p <- imv4sem:::.loo_predict(par, X, par$ov, "genz_bretz")$loo_int
  expect_lt(max(abs(p - ref)), 1e-3)
})

test_that("auto switches to Genz-Bretz for a loading of .9 or higher and records the method", {
  set.seed(3); n <- 2500; f <- rnorm(n); lam <- c(.95, .6, .6, .6)
  y <- sapply(1:4, function(k) as.integer(lam[k] * f + rnorm(n, sd = sqrt(1 - lam[k]^2)) > 0))
  d <- as.data.frame(y); names(d) <- paste0("x", 1:4); m <- "F =~ x1 + x2 + x3 + x4"
  expect_message(p <- predict_sem(d[1:2450, ], d[2451:2500, ], m, names(d)), class = "imv4sem_genz_bretz")
  expect_identical(attr(p, "integration"), "genz_bretz")
  expect_silent(q <- suppressWarnings(predict_sem(d[1:2450, ], d[2451:2500, ], m, names(d), integration = "sparse_grid")))
  expect_identical(attr(q, "integration"), "sparse_grid")
})

test_that("auto switches to Genz-Bretz beyond 20 sparse-grid dimensions", {
  # dimension count: factors plus m - 1 per residual block of m >= 4 items
  # (same count as .augment_blocks(); a compound-symmetric R needs only 1)
  ov <- paste0("x", 1:6)
  par <- list(ov = ov, lambda = matrix(.5, 6, 2, dimnames = list(ov, c("F", "G"))), Phi = diag(2),
              psi_res = setNames(rep(.5, 6), ov), alpha = c(0, 0), psi_diag = c(1, 1),
              aug = list(list(items = ov[1:4], R = .5^abs(outer(1:4, 1:4, "-")))))
  expect_identical(imv4sem:::.sg_dims(par), c(K = 2L, add = 3L))
  expect_identical(ncol(imv4sem:::.augment_blocks(par)$lambda), 5L)
  par$aug[[1]]$R <- diag(4) * .7 + .3
  expect_identical(imv4sem:::.sg_dims(par)[["add"]], ncol(imv4sem:::.augment_blocks(par)$lambda) - 2L)
  # forced sparse grid with 21 factors and no residual blocks: clear error
  ov21 <- paste0("x", 1:21); fac21 <- paste0("F", 1:21)
  p21 <- list(ov = ov21, lambda = matrix(diag(.5, 21), 21, dimnames = list(ov21, fac21)), Phi = diag(21),
              psi_res = setNames(rep(.75, 21), ov21), nu = setNames(rep(0, 21), ov21),
              tau = setNames(rep(0, 21), ov21), alpha = rep(0, 21), psi_diag = rep(1, 21), aug = list())
  expect_error(imv4sem:::.sg_prepare(p21), "21 integration dimensions")
  set.seed(4); n <- 600; f <- rnorm(n); lam <- c(.6, .5, .6, .5)
  y <- sapply(1:4, function(k) as.integer(lam[k] * f + rnorm(n, sd = sqrt(1 - lam[k]^2)) > 0))
  d <- as.data.frame(y); names(d) <- paste0("x", 1:4); m <- "F =~ x1 + x2 + x3 + x4"
  testthat::local_mocked_bindings(.sg_dims = function(par) c(K = 21L, add = 0L))
  expect_message(p <- predict_sem(d[1:550, ], d[551:600, ], m, names(d)),
                 "21 integration dimensions", class = "imv4sem_genz_bretz")
  expect_identical(attr(p, "integration"), "genz_bretz")
})

test_that("predictions are identical for 1 and 2 cores, and the workers are stopped", {
  expect_error(predict_sem(data.frame(), data.frame(), "f =~ a", "a", cores = 0), "'cores'")
  expect_error(imvsem("f =~ a", NULL, "a", data.frame(a = 0:1), cores = 1.5), "'cores'")
  # force the parallel path (no serial pilot, no minimum time)
  testthat::local_mocked_bindings(.PAR_MIN_SEC = 0, .PAR_PILOT_MAX = 1L)
  lam <- c(.93, .6, .7, .5, .6); ov <- paste0("x", 1:5)
  par <- list(ov = ov, lambda = matrix(lam, 5, 1, dimnames = list(ov, "F")), tau = setNames(c(-.3, .2, 0, .4, -.1), ov),
              psi_res = setNames(1 - lam^2, ov), nu = setNames(rep(0, 5), ov), Phi = matrix(1, 1, 1, dimnames = list("F", "F")),
              alpha = 0, psi_diag = 1, aug = list(),
              blocks = list(list(items = c("x2", "x3"), R = matrix(c(1, .3, .3, 1), 2, dimnames = list(c("x2", "x3"), c("x2", "x3"))))))
  set.seed(8); X <- matrix(rbinom(40 * 5, 1, .5), 40, 5, dimnames = list(NULL, ov)); X[cbind(1:8, c(1:5, 1:3))] <- NA
  # GB does not depend on the session's generator, and restores it
  RNGkind("L'Ecuyer-CMRG"); set.seed(1); before <- .Random.seed
  lc <- imv4sem:::.loo_predict(par, X, ov, "genz_bretz", cores = 1L)
  expect_identical(.Random.seed, before)
  RNGkind("default", "default", "default")
  expect_identical(lc, imv4sem:::.loo_predict(par, X, ov, "genz_bretz", cores = 1L))
  for (m in c("genz_bretz", "sparse_grid")) {
    a <- imv4sem:::.loo_predict(par, X, ov, m, cores = 1L)
    imv4sem:::.par_open()
    b <- imv4sem:::.loo_predict(par, X, ov, m, cores = 2L)
    expect_false(is.null(imv4sem:::.par_env$cl))   # the parallel path was used
    imv4sem:::.par_close()
    expect_identical(a, b)
    expect_null(imv4sem:::.par_env$cl); expect_identical(imv4sem:::.par_env$depth, 0L)
  }
})

test_that("item names that are arguments of paste0 do not break Genz-Bretz", {
  lam <- c(.6, .5, .7, .5); ov <- c("x1", "collapse", "recycle0", "sep")
  par <- list(ov = ov, lambda = matrix(lam, 4, 1, dimnames = list(ov, "F")), tau = setNames(c(-.3, .2, 0, .4), ov),
              psi_res = setNames(1 - lam^2, ov), nu = setNames(rep(0, 4), ov), Phi = matrix(1, 1, 1, dimnames = list("F", "F")),
              alpha = 0, psi_diag = 1, aug = list(), blocks = list())
  set.seed(3); X <- matrix(rbinom(30 * 4, 1, .5), 30, 4, dimnames = list(NULL, ov))
  a <- imv4sem:::.loo_predict(par, X, ov, "genz_bretz")
  par2 <- par; nm <- paste0("y", 1:4); par2$ov <- nm; rownames(par2$lambda) <- nm
  for (k in c("tau", "psi_res", "nu")) names(par2[[k]]) <- nm
  X2 <- X; colnames(X2) <- nm
  b <- imv4sem:::.loo_predict(par2, X2, nm, "genz_bretz")
  expect_false(anyNA(a$loo_int)); expect_equal(unname(a$loo_int), unname(b$loo_int))
})

test_that("a factor covariance that fails the Cholesky check is reported as a problem", {
  testthat::local_mocked_bindings(.block_problem = function(par) NULL)
  testthat::local_mocked_bindings(lavInspect = function(...) TRUE, .package = "lavaan")
  fit <- structure(list(), class = "dummy")
  problem <- function(Phi) imv4sem:::.fit_problem(fit, list(psi_res = c(.5, .5), psi_diag = c(1, 1),
                                                          Phi = Phi, blocks = list(), aug = list()))
  # non-finite entries: eigen() would stop with an error instead
  expect_identical(problem(matrix(c(1, NA, NA, 1), 2)), "non-positive-definite factor covariance")
  expect_identical(problem(matrix(c(1, Inf, Inf, 1), 2)), "non-positive-definite factor covariance")
  # a near-singular matrix whose smallest eigenvalue is positive but whose
  # Cholesky decomposition fails (whether this occurs depends on LAPACK)
  hit <- FALSE
  for (k in 1:8) {
    r <- 1 - k * .Machine$double.eps / 2; Phi <- matrix(c(1, r, r, 1), 2)
    if (min(eigen(Phi, symmetric = TRUE, only.values = TRUE)$values) > 0 &&
        is.null(tryCatch(chol(Phi), error = function(e) NULL))) {
      hit <- TRUE
      expect_identical(problem(Phi), "non-positive-definite factor covariance")
    }
  }
  expect_null(problem(diag(2)))
  skip_if(!hit, "no near-singular matrix with positive eigenvalues and failing chol() on this platform")
})

test_that("a dead worker does not leave or reuse a broken cluster", {
  testthat::local_mocked_bindings(.PAR_MIN_SEC = 0, .PAR_PILOT_MAX = 1L)
  imv4sem:::.par_open(); withr::defer(imv4sem:::.par_close())
  cl <- imv4sem:::.par_cluster(2L); pids <- attr(cl, "pids")
  expect_length(pids, 2L)
  tools::pskill(pids[1]); Sys.sleep(1)
  # the error from the dead worker drops the cluster
  expect_error(imv4sem:::.par_apply(10L, function(idx) idx, function(i) { Sys.sleep(.05); i }, unlist, 2L))
  expect_null(imv4sem:::.par_env$cl)
  # the next call starts a new cluster and works
  expect_identical(unname(imv4sem:::.par_apply(10L, function(idx) idx, function(i) i, unlist, 2L)), 1:10)
  new <- attr(imv4sem:::.par_env$cl, "pids")
  imv4sem:::.par_close(); imv4sem:::.par_open()   # balanced by the deferred close
  Sys.sleep(1)
  alive <- vapply(c(pids, new), function(p) isTRUE(tools::pskill(p, 0L)), TRUE)
  expect_false(any(alive))
})

test_that("killing a cluster stops busy workers, and a failed set-up leaves no workers", {
  cl <- imv4sem:::.par_cluster(2L); pids <- attr(cl, "pids")
  parallel:::sendCall(cl[[1]], Sys.sleep, list(30))
  imv4sem:::.par_drop(cl, kill = TRUE); Sys.sleep(1)
  expect_false(any(vapply(pids, function(p) isTRUE(tools::pskill(p, 0L)), TRUE)))
  # set-up fails after the workers are started
  before <- list()
  testthat::local_mocked_bindings(clusterCall = function(cl, fun, ...) {
    if (identical(fun, Sys.getpid)) { r <- lapply(cl, function(nd) { parallel:::sendCall(nd, fun, list()); parallel:::recvResult(nd) })
      before <<- unlist(r); return(r) }
    stop("set-up failed") }, .package = "parallel")
  expect_error(imv4sem:::.par_cluster(2L), "set-up failed")
  Sys.sleep(1)
  expect_length(before, 2L)
  expect_false(any(vapply(before, function(p) isTRUE(tools::pskill(p, 0L)), TRUE)))
})

test_that("one remaining task after the pilot is computed in parallel without error", {
  testthat::local_mocked_bindings(.PAR_MIN_SEC = 0, .PAR_PILOT_MAX = 1L)
  expect_identical(unname(imv4sem:::.par_apply(3L, function(idx) idx, function(i) i, unlist, 2L)), 1:3)
})

test_that("auto switches to Genz-Bretz for a residual correlation of .9 or more in absolute value", {
  lam <- matrix(c(.7, .6, .5, .8, .6), 5, 1); tau <- rep(0, 5)
  for (r in c(-.95, -.9, .9, .99)) {
    ch <- imv4sem:::.choose_method(.mkpar(lam, tau, list(c(1, 2, r))))
    expect_identical(ch$method, "genz_bretz")
    expect_identical(names(ch$hr), "x1 ~~ x2")
  }
  for (r in c(-.89, .5, .85)) {
    ch <- imv4sem:::.choose_method(.mkpar(lam, tau, list(c(1, 2, r))))
    expect_identical(ch$method, "sparse_grid")
    expect_length(ch$hr, 0)
  }
  # also within a block of 4 or more items
  ch <- imv4sem:::.choose_method(.mkpar(lam, tau, list(c(1, 2, .3), c(2, 3, .3), c(3, 4, -.92))))
  expect_identical(names(ch$hr), "x3 ~~ x4")
  # the forced sparse grid warns, and "auto" reports the switch
  par <- .mkpar(lam, tau, list(c(1, 2, -.95)))
  testthat::local_mocked_bindings(.cfa_params = function(fit) par, .fit_problem = function(fit, par) NULL)
  X <- .blockX(5, 2)
  expect_warning(p <- imv4sem:::.predict_from_fit(NULL, X, par$ov, "sparse_grid"), class = "imv4sem_high_rescor")
  expect_message(p <- imv4sem:::.predict_from_fit(NULL, X, par$ov, "auto"), "residual correlation",
                 class = "imv4sem_genz_bretz")
  expect_identical(attr(p, "integration"), "genz_bretz")
})

test_that("Genz-Bretz predictions computed as zero are NA with a warning naming the persons", {
  ov <- paste0("y", 1:6); lam <- rep(0.7, 6)
  par <- list(ov = ov, lambda = matrix(lam, 6, 1, dimnames = list(ov, "f")),
              tau = stats::setNames(c(-2.5, 2.5, 0, 0, 0, 0), ov), psi_res = stats::setNames(1 - lam^2, ov),
              nu = stats::setNames(rep(0, 6), ov), Phi = matrix(1, 1, 1, dimnames = list("f", "f")),
              alpha = 0, psi_diag = 1, pairs = data.frame(j = "y1", k = "y2", r = .9, stringsAsFactors = FALSE))
  X <- as.data.frame(rbind(c(1, 0, 1, 0, 1, 0), c(0, 1, 0, 0, 0, 0), c(1, 1, 1, 1, 0, 1)))
  names(X) <- ov
  testthat::local_mocked_bindings(.cfa_params = function(fit) par, .fit_problem = function(fit, par) NULL)
  w <- NULL
  p <- withCallingHandlers(suppressMessages(imv4sem:::.predict_from_fit(NULL, X, ov, "auto")),
                           imv4sem_numerical = function(c) { w <<- c; invokeRestart("muffleWarning") })
  expect_s3_class(w, "imv4sem_gb_na")
  expect_match(conditionMessage(w), "1 persons, rows 2 ")
  expect_match(conditionMessage(w), "accuracy limit")
  expect_false(grepl("rows", w$generic))
  # person 2 answers y1, y2 against the strong residual correlation: NA; person 3
  # answers in line with it, so a prediction of 0 or 1 to machine precision is kept
  expect_true(all(is.na(p[2, ]))); expect_false(anyNA(p[-2, ]))
})
