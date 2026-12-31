# Leave-item-out predictive probability by two-centre adaptive sparse-grid
# quadrature.
#
# For person i and item j,
#   P(x_ij = 1 | x_i,-j) = Z_1 / (Z_1 + Z_0),
#   Z_v = int P(x_ij = v, x_i,-j | eta) phi(eta; alpha, Phi) d eta,  v = 1, 0,
# i.e. the factor scores are integrated out (factor-score uncertainty), and the
# predicted item is not used to locate the factors (no data leakage). Each Z_v
# is computed on its own Smolyak sparse grid of Gauss-Hermite rules (level 5;
# combination technique, non-nested rules with 2l - 1 points), placed in the
# coordinates of N(mu_v, H_v^-1), where mu_v and H_v are the mode and negative
# Hessian of eta given x_i,-j together with the hypothetical answer x_ij = v
# (Newton's method; the posterior is log-concave, so the mode is unique; items
# of residual-covariance blocks are treated as independent in this step only).
# Centring each integral on its own posterior is the two-centre (Tierney-Kadane)
# form; both values of x_ij are always used, so the prediction does not depend
# on the observed x_ij. Residual-covariance blocks of 2 or 3 items enter
# through their exact cells (.block_logcell()); blocks of 4 or more items are
# represented by added latent dimensions (.augment_blocks()).

.sg_env <- new.env(parent = emptyenv())
.SG_LEVEL <- 5L
# Largest number of integration dimensions for the sparse grid: the level-5
# grid has about 153,000 nodes in 20 dimensions (350,000 in 25), evaluated for
# every person, item and value of x_ij; beyond that integration = "auto" uses
# Genz-Bretz, whose cost does not grow with the number of factors in this way.
.SG_MAX_DIM <- 20L

# Probabilists' Gauss-Hermite rule with q points (weight N(0, 1)), Golub-Welsch.
.gh_rule <- function(q) {
  key <- paste0("gh", q)
  if (!is.null(.sg_env[[key]])) return(.sg_env[[key]])
  if (q == 1) { r <- list(x = 0, w = 1) } else {
    k <- seq_len(q - 1); Jm <- matrix(0, q, q)
    Jm[cbind(k, k + 1)] <- Jm[cbind(k + 1, k)] <- sqrt(k)
    e <- eigen(Jm, symmetric = TRUE)
    r <- list(x = e$values, w = e$vectors[1, ]^2)
  }
  .sg_env[[key]] <- r
  r
}

# Compositions of `total` into K parts >= 1 (one per row).
.sg_compositions <- function(total, K) {
  if (K == 1) return(matrix(total, 1, 1))
  do.call(rbind, lapply(seq_len(total - K + 1), function(a) cbind(a, .sg_compositions(total - a, K - 1))))
}

# Sparse grid of level L in K dimensions: nodes G (n x K, standard normal
# coordinates) and weights w (sum 1; some may be negative). Identical nodes
# are merged. Cached.
.sg_grid <- function(K, L) {
  key <- paste("sg", K, L)
  if (!is.null(.sg_env[[key]])) return(.sg_env[[key]])
  nodes <- list(); wts <- list()
  for (s in max(K, L):(L + K - 1)) {
    co <- (-1)^(L + K - 1 - s) * choose(K - 1, L + K - 1 - s)
    if (co == 0) next
    I <- .sg_compositions(s, K)
    for (r in seq_len(nrow(I))) {
      rules <- lapply(I[r, ], function(l) .gh_rule(2 * l - 1))
      nodes[[length(nodes) + 1]] <- as.matrix(expand.grid(lapply(rules, `[[`, "x")))
      wts[[length(wts) + 1]] <- co * apply(as.matrix(expand.grid(lapply(rules, `[[`, "w"))), 1, prod)
    }
  }
  G <- do.call(rbind, nodes); w <- unlist(wts)
  key2 <- apply(round(G, 12), 1, paste, collapse = ",")
  agg <- tapply(w, key2, sum); first <- !duplicated(key2)
  G <- G[first, , drop = FALSE]; w <- as.vector(agg[key2[first]])
  keep <- abs(w) > 1e-14
  out <- list(G = unname(G[keep, , drop = FALSE]), w = w[keep])
  .sg_env[[key]] <- out
  out
}

# Parameters for the engine: blocks of 4 or more items as added latent
# dimensions, blocks of 2 or 3 items through their cells; slopes and
# intercepts on the scale of the latent response.
.sg_prepare <- function(par) {
  par$blocks <- .par_blocks(par)
  if (is.null(par$blocks)) par$blocks <- list()
  dm <- .sg_dims(par)
  if (sum(dm) > .SG_MAX_DIM) {
    stop("The model needs ", sum(dm), " integration dimensions (", dm[["K"]], " factors plus ",
         dm[["add"]], " for residual-covariance blocks of 4 or more items); the sparse grid ",
         "supports at most ", .SG_MAX_DIM, ". Use integration = \"auto\" or \"genz_bretz\".",
         call. = FALSE)
  }
  par <- .augment_blocks(par)
  J <- length(par$ov)
  par$a <- par$lambda / sqrt(par$psi_res)
  par$b <- (par$nu - par$tau) / sqrt(par$psi_res)
  par$blk_of <- rep(0L, J)
  for (k in seq_along(par$blocks)) par$blk_of[match(par$blocks[[k]]$items, par$ov)] <- k
  par$Phi_inv <- solve(par$Phi)
  par$L_Phi <- chol(par$Phi)
  par
}

# log N(rows of E; mu, t(U) %*% U), U upper triangular
.sg_ldmvn <- function(E, mu, U) {
  D <- backsolve(U, t(sweep(E, 2, mu)), transpose = TRUE)
  -0.5 * colSums(D^2) - sum(log(diag(U))) - 0.5 * ncol(E) * log(2 * pi)
}

# Mode and negative Hessian of log p(eta | x_use) with the items in `use`
# treated as independent probits (Newton with step halving).
.sg_mode <- function(sp, x, use, tol = 1e-12, maxit = 100) {
  A <- sp$a[use, , drop = FALSE]; b <- sp$b[use]; s <- 2 * x[use] - 1
  eta <- sp$alpha
  obj <- function(e) sum(stats::pnorm(s * (b + A %*% e), log.p = TRUE)) -
    0.5 * sum((e - sp$alpha) * (sp$Phi_inv %*% (e - sp$alpha)))
  gh <- function(e) {
    u <- as.vector(s * (b + A %*% e))
    m <- exp(stats::dnorm(u, log = TRUE) - stats::pnorm(u, log.p = TRUE))
    list(g = as.vector(crossprod(A, s * m)) - as.vector(sp$Phi_inv %*% (e - sp$alpha)),
         H = crossprod(A * sqrt(pmax(m * (u + m), 0))) + sp$Phi_inv)
  }
  obj0 <- obj(eta); conv <- FALSE
  for (it in seq_len(maxit)) {
    d <- gh(eta); step <- solve(d$H, d$g)
    if (abs(sum(d$g * step)) < tol) { conv <- TRUE; break }
    t <- 1; ok <- FALSE
    repeat {
      e1 <- eta + t * step; obj1 <- obj(e1)
      if (is.finite(obj1) && obj1 >= obj0 - 1e-12 * abs(obj0)) { ok <- TRUE; break }
      t <- t / 2; if (t < 1e-8) break
    }
    if (!ok) break
    eta <- e1; obj0 <- obj1
  }
  list(mu = eta, H = gh(eta)$H, conv = conv)
}

# log P(x_obs | eta) at the rows of Z (standardized linear predictors).
.sg_loglik <- function(sp, Z, x) {
  obs <- which(!is.na(x))
  single <- obs[sp$blk_of[obs] == 0]
  ll <- if (length(single)) {
    rowSums(stats::pnorm(sweep(Z[, single, drop = FALSE], 2, 2 * x[single] - 1, "*"), log.p = TRUE))
  } else rep(0, nrow(Z))
  for (k in seq_along(sp$blocks)) {
    bi <- match(sp$blocks[[k]]$items, sp$ov); sub <- which(bi %in% obs)
    if (length(sub)) ll <- ll + .block_logcell(Z[, bi, drop = FALSE], sp$blocks[[k]]$R, sub, x[bi[sub]])
  }
  ll
}

# log Z_v for one person: the answers x (with the predicted item set to v),
# integrated on the sparse grid around the mode of eta given these answers.
.sg_logz <- function(sp, x, g) {
  md <- .sg_mode(sp, x, which(!is.na(x)))
  U <- tryCatch(chol(solve(md$H)), error = function(e) NULL)
  fail <- !md$conv || is.null(U) || any(!is.finite(md$mu))
  if (fail) { md$mu <- sp$alpha; U <- sp$L_Phi }
  eta <- sweep(g$G %*% U, 2, md$mu, "+")
  Z <- sweep(eta %*% t(sp$a), 2, sp$b, "+")
  lr <- .sg_ldmvn(eta, sp$alpha, sp$L_Phi) + .sg_loglik(sp, Z, x) - .sg_ldmvn(eta, md$mu, U)
  m <- max(lr); s <- sum(g$w * exp(lr - m))
  list(logz = if (s > 0) log(s) + m else NA_real_, fail = fail)
}

# Leave-item-out predictions for the items `vary` of the persons in X (matrix
# of 0/1/NA, columns in the order of par$ov). Returns list(p, newton_fail,
# invalid): predictions, the number of mode searches that did not converge
# (prior used as the centre instead), and the number of (person, item) pairs
# without a valid estimate (NA).
.sg_predict <- function(par, X, vary) {
  sp <- .sg_prepare(par)
  g <- .sg_grid(ncol(sp$a), .SG_LEVEL)
  vj <- match(vary, sp$ov); n <- nrow(X)
  P <- matrix(NA_real_, n, length(vary), dimnames = list(NULL, vary))
  fails <- 0L; invalid <- 0L
  for (i in seq_len(n)) {
    x <- X[i, ]
    for (q in seq_along(vj)) {
      j <- vj[q]
      z <- lapply(c(1, 0), function(v) { xx <- x; xx[j] <- v; .sg_logz(sp, xx, g) })
      fails <- fails + z[[1]]$fail + z[[2]]$fail
      if (is.na(z[[1]]$logz) || is.na(z[[2]]$logz)) { invalid <- invalid + 1L; next }
      P[i, q] <- 1 / (1 + exp(z[[2]]$logz - z[[1]]$logz))
    }
  }
  list(p = P, newton_fail = fails, invalid = invalid)
}

# Sparse-grid predictions for a chunk of persons (worker function of
# .par_apply()), and the joining of chunks.
.sg_chunk <- function(a) .sg_predict(a$par, a$X, a$vary)
.sg_combine <- function(parts) {
  list(p = do.call(rbind, lapply(parts, `[[`, "p")),
       newton_fail = sum(vapply(parts, `[[`, 0, "newton_fail")),
       invalid = sum(vapply(parts, `[[`, 0, "invalid")))
}

# Number of integration dimensions of the sparse grid: factors plus the
# dimensions added for residual-covariance blocks of 4 or more items (same
# count as in .augment_blocks()).
.sg_dims <- function(par) {
  add <- 0L
  for (b in par$aug) {
    ev <- eigen(b$R, symmetric = TRUE)$values
    add <- add + sum((ev - min(ev)) > 1e-10)
  }
  c(K = ncol(par$lambda), add = add)
}

# Threshold for switching to Genz-Bretz with integration = "auto": in the
# integration study (2026-12), the sparse grid kept the maximum probability
# error below 1e-3 in nearly all data sets up to a largest standardized loading
# of .9 (70 of 75; the exceptions were just above, about 1.1e-3), but failed in
# 26 of 67 data sets at .95.
.GB_LOADING <- 0.9

# Items with a standardized loading of at least `thr` (largest over the
# factors; standardized by the model-implied sd of the latent response).
.high_loadings <- function(par, thr = .GB_LOADING) {
  sdv <- sqrt(rowSums((par$lambda %*% par$Phi) * par$lambda) + par$psi_res)
  std <- abs(par$lambda) * matrix(sqrt(diag(par$Phi)), nrow(par$lambda), ncol(par$lambda), byrow = TRUE) / sdv
  m <- apply(std, 1, max)
  m[m >= thr]
}

# Threshold on the absolute residual correlation for switching to Genz-Bretz
# with integration = "auto": for a residually correlated pair (one factor,
# loadings .7, thresholds 0, 2 or -2.5/2.5, all answer patterns of the pair),
# the sparse grid kept the maximum probability error at or below 1e-4 for
# |r| <= .8 but exceeded 1e-3 from r = -.9 on (1.4e-3 to 1.7e-3; up to 4.5e-2
# at -.99), and reached 7e-2 at r = .99 with opposite thresholds. Its posterior
# mode treats the items of a block as independent, which is far off for
# answer patterns that a strong residual correlation makes nearly impossible.
.GB_RESCOR <- 0.9

# Residual correlations of at least `thr` in absolute value, named "a ~~ b"
# (blocks of 2-3 items and blocks of 4 or more items).
.high_rescor <- function(par, thr = .GB_RESCOR) {
  out <- numeric(0)
  for (b in c(.par_blocks(par), par$aug)) {
    R <- b$R; it <- b$items
    ij <- which(upper.tri(R) & abs(R) >= thr, arr.ind = TRUE)
    if (nrow(ij)) out <- c(out, stats::setNames(R[ij], paste(it[ij[, 1]], "~~", it[ij[, 2]])))
  }
  out
}

.message_class <- function(msg, class) {
  cond <- simpleMessage(paste0(msg, "\n"), call = NULL)
  class(cond) <- c(class, "imv4sem_method", class(cond))
  message(cond)
}

.warn_class <- function(msg, class, ...) {
  cond <- simpleWarning(msg, call = NULL)
  # optional fields, e.g. generic: the message without person-specific details
  extra <- list(...)
  for (nm in names(extra)) cond[[nm]] <- extra[[nm]]
  class(cond) <- c(class, "imv4sem_integration", class(cond))
  warning(cond)
}
