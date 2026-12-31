# Internal engine for leave-item-out (LOO) predictive probabilities in binary CFA.
#
# For person i and item j, the predictive probability is the model-implied
#   P(x_ij = 1 | x_i,-j) = int Phi((nu_j + lambda_j' eta - tau_j) / sqrt(theta_jj)) p(eta | x_i,-j) d eta
# (nu_j = 0 under the lavaan defaults for binary items; theta_jj is the residual
# variance of the latent response),
# i.e. (a) the item being predicted is NOT used to infer the person's factor
# scores (no data leakage), and (b) factor-score uncertainty is integrated out
# instead of plugging in a point estimate. The prediction is computed as
# Z1 / (Z1 + Z0), Z_v = P(x_i,-j, x_ij = v), either by two-centre sparse-grid
# quadrature (each Z_v integrated around its own posterior mode; sg_engine.R)
# or by Genz-Bretz integration of the multivariate normal (gb_engine.R); see
# .predict_from_fit() for the choice.
#
# Residual covariances: items linked by residual covariances form blocks
# (connected components). Given eta, blocks are independent, and the
# probability of the answers x_B within a block of m items is the m-variate
# normal orthant probability P(x_B | eta) = Phi_m(s * z; diag(s) R_B diag(s)),
# s = 2 x_B - 1. The likelihood uses P(x_B,obs | eta) for the answered block
# items, and an item whose block partners were (partly) answered is predicted
# from P(x_ij = 1 | eta, x_i,B\j) instead of P(x_ij = 1 | eta).
#   m = 2, 3: the orthant probabilities ("cells") are computed directly at each
#             node (bivariate normal; trivariate as a 1-D integral over one
#             item of bivariate normals), one code path for both sizes, with
#             the same log-space bivariate routine (.lpbvn()) for m = 2 and
#             inside m = 3;
#   m >= 4:   the block is represented by added latent dimensions
#             (.augment_blocks()), after which its items are conditionally
#             independent and the single-item formulas apply.

# Extract the parameters needed for prediction from a fitted lavaan CFA
# (binary indicators; .fit_cfa() uses the delta parameterization). All objects are
# indexed by lavaan's own observed-variable names, never by column position.
.cfa_params <- function(fit) {
  est <- lavaan::lavInspect(fit, what = "est")
  if (is.list(est) && is.null(est$lambda)) stop("Multiple-group models are not supported.")
  lambda <- est$lambda
  ov <- rownames(lambda)
  tau_raw <- est$tau
  tau_names <- rownames(tau_raw)
  tau_item <- sub("\\|t[0-9]+$", "", tau_names)
  if (any(duplicated(tau_item))) {
    stop("Only binary indicators are supported (found items with more than one threshold).")
  }
  if (!all(ov %in% tau_item)) {
    stop("All indicators must be declared as ordered (binary) variables.")
  }
  tau <- stats::setNames(as.numeric(tau_raw), tau_item)[ov]
  theta <- est$theta
  psi_res <- diag(theta)[ov]
  # Residual covariances among indicators. Two items are linked if their
  # residual correlation given the factors, r_jk = theta_jk / sqrt(theta_jj
  # theta_kk) (the same under the delta and theta parameterizations), exceeds
  # 1e-8 in absolute value. If a residual variance is not positive, r is NA and
  # the link is |theta_jk| > 1e-10 (the fit is then excluded by .fit_problem()).
  # The connected components of the links are the blocks: given the factors,
  # responses are independent between blocks and between single items, and the
  # probability of the answers within a block B is the m-variate normal orthant
  # probability P(x_B | eta) (m = number of items in B).
  #   blocks: blocks of 2 or 3 items (items, residual correlation matrix R),
  #           whose orthant probabilities are computed directly;
  #   aug:    blocks of 4 or more items (items, R, residual covariance Theta),
  #           handled by adding latent dimensions (.augment_blocks(), called
  #           by .sg_prepare() for the sparse grid).
  # No decomposition is done here: an improper block is reported by
  # .fit_problem(), and .loo_predict() returns NA for it.
  off <- theta[ov, ov, drop = FALSE]; diag(off) <- 0
  J <- length(ov)
  pos <- is.finite(psi_res) & psi_res > 0
  okm <- outer(pos, pos, "&")
  rmat <- matrix(NA_real_, J, J)
  rmat[okm] <- off[okm] / sqrt(outer(psi_res, psi_res)[okm])
  adj <- ifelse(is.na(rmat), abs(off) > 1e-10, abs(rmat) > 1e-8)
  adj[is.na(adj)] <- TRUE                       # non-finite covariance
  diag(adj) <- FALSE
  comp <- .components(adj)
  csize <- tabulate(comp, nbins = max(c(0L, comp)))
  blk <- function(c) {
    it <- which(comp == c)
    R <- rmat[it, it, drop = FALSE]; diag(R) <- 1
    dimnames(R) <- list(ov[it], ov[it])
    list(items = ov[it], R = R, Theta = theta[ov[it], ov[it], drop = FALSE])
  }
  blocks <- lapply(which(csize <= 3L), function(c) blk(c)[c("items", "R")])
  aug <- lapply(which(csize >= 4L), blk)
  nu <- if (!is.null(est$nu)) stats::setNames(as.numeric(est$nu), rownames(est$nu))[ov] else stats::setNames(rep(0, length(ov)), ov)
  Psi <- est$psi
  alpha0 <- if (!is.null(est$alpha)) as.numeric(est$alpha) else rep(0, ncol(lambda))
  # Model-implied moments of the latent variables. With regressions among
  # factors or higher-order factors (beta), eta = (I - B)^{-1} (alpha + zeta).
  if (!is.null(est$beta) && any(abs(est$beta) > 0)) {
    IB <- solve(diag(nrow(est$beta)) - est$beta)
    Phi <- IB %*% Psi %*% t(IB)
    alpha <- as.numeric(IB %*% alpha0)
  } else {
    Phi <- Psi
    alpha <- alpha0
  }
  dimnames(Phi) <- list(colnames(lambda), colnames(lambda))
  # Latent variables without indicators (e.g. a second-order factor) only enter
  # through the implied covariance of the first-order factors; marginalise them.
  keep <- colSums(abs(lambda)) > 0
  lambda <- lambda[, keep, drop = FALSE]
  Phi <- Phi[keep, keep, drop = FALSE]
  alpha <- alpha[keep]
  # The conditional model P(y* > tau | eta) needs only the residual variance
  # of the latent response (delta parameterization in .fit_cfa()).
  list(ov = ov, lambda = lambda, tau = tau, psi_res = psi_res, nu = nu,
       Phi = Phi, alpha = alpha, psi_diag = diag(as.matrix(Psi)),
       blocks = unname(blocks), aug = unname(aug))
}

# Connected components of a symmetric logical adjacency matrix. Returns the
# component number of each node (numbered in order of their first node), 0 for
# nodes without links.
.components <- function(adj) {
  n <- nrow(adj)
  comp <- integer(n); cc <- 0L
  for (i in seq_len(n)) {
    if (comp[i] != 0L || !any(adj[i, ])) next
    cc <- cc + 1L
    st <- i
    while (length(st)) {
      v <- st[1]; st <- st[-1]
      if (comp[v] == 0L) {
        comp[v] <- cc
        st <- c(st, which(adj[v, ] & comp == 0L))
      }
    }
  }
  comp
}

# Blocks of 2 or 3 items of a parameter list. Hand-built lists from before
# the blocks element existed may describe pairs by a data frame `pairs`
# (columns j, k, r); it is used only when `blocks` is absent.
.par_blocks <- function(par) {
  if (!is.null(par$blocks) || NROW(par$pairs) == 0) return(par$blocks)
  lapply(seq_len(nrow(par$pairs)), function(p) {
    it <- as.character(c(par$pairs$j[p], par$pairs$k[p])); r <- par$pairs$r[p]
    list(items = it, R = matrix(c(1, r, r, 1), 2, dimnames = list(it, it)))
  })
}

# TRUE if the parameters have residual covariances (blocks of any size).
# Hand-built parameter lists may lack the blocks / aug elements.
.has_rescov <- function(par) {
  length(.par_blocks(par)) > 0 || length(par$aug) > 0
}

# Problems of the residual-covariance blocks that make prediction impossible
# (NULL if none): a residual variance of a block item that is not positive, or
# a residual correlation matrix R_B whose smallest eigenvalue rho_min is
# <= 1e-8 (numerically singular). For a pair rho_min = 1 - |r|, so a pair with
# |r| >= 1 - 1e-8 is excluded; by eigenvalue interlacing the bound also keeps
# every pair inside a larger block away from +-1. Used by .fit_problem() and
# .loo_predict().
.block_problem <- function(par) {
  for (b in c(.par_blocks(par), par$aug)) {
    pr <- par$psi_res[match(b$items, par$ov)]
    if (any(!is.finite(pr)) || any(pr <= 0)) return("non-positive residual variance")
    if (any(!is.finite(b$R))) return("non-finite residual covariance")
    if (min(eigen(b$R, symmetric = TRUE, only.values = TRUE)$values) <= 1e-8) {
      return(if (nrow(b$R) == 2) "residual correlation outside (-1, 1)"
             else "non-positive-definite residual covariance block")
    }
  }
  NULL
}

# Gauss-Legendre nodes and weights on [-1, 1] (Golub-Welsch), cached.
.gl_cache <- new.env(parent = emptyenv())
.gauss_legendre <- function(n) {
  key <- as.character(n)
  if (is.null(.gl_cache[[key]])) {
    k <- seq_len(n - 1)
    J <- matrix(0, n, n)
    J[cbind(k, k + 1)] <- J[cbind(k + 1, k)] <- k / sqrt(4 * k^2 - 1)
    e <- eigen(J, symmetric = TRUE)
    .gl_cache[[key]] <- list(x = e$values, w = 2 * e$vectors[1, ]^2)
  }
  .gl_cache[[key]]
}

# ---- Orthant probabilities ("cells") for blocks of 2 and 3 items ----
# .block_logcell() gives log P(x_sub = vals | eta) for the answered items sub
# of a block: bivariate cells from .lpbvn(), trivariate cells from .lpmvn3(),
# which integrates over one item and calls the same .lpbvn().

.LOG_TINY <- log(1e-300)

# Breakpoint offsets of the composite Gauss-Legendre rules below, around the
# centre of a log-concave integrand with curvature >= 1 (mass farther than 13
# from the mode is below exp(-80) relative). Constants validated in
# accuracy checks against exact references (8 points per panel).
.panel_offsets <- c(-13, -8, -5, -3, -2, -1.25, -0.6, 0, 0.6, 1.25, 2, 3, 5, 8, 13)

# Composite q-point Gauss-Legendre nodes on the panels between consecutive
# breakpoints (bp: n x B matrix, each row nondecreasing). Returns the n x
# ((B - 1) q) matrices of nodes t and log weights lw (-Inf for empty panels).
.panel_nodes <- function(bp, q = 8) {
  gl <- .gauss_legendre(q)
  n <- nrow(bp); P <- ncol(bp) - 1
  lo <- bp[, -(P + 1), drop = FALSE]; up <- bp[, -1, drop = FALSE]
  half <- (up - lo) / 2; mid <- (up + lo) / 2
  t <- matrix(0, n, P * q); lw <- matrix(0, n, P * q)
  for (p in seq_len(P)) {
    cols <- (p - 1) * q + seq_len(q)
    t[, cols] <- mid[, p] + outer(half[, p], gl$x)
    lw[, cols] <- log(outer(half[, p], gl$w))
  }
  list(t = t, lw = lw)
}

# Breakpoints of a composite rule: the offsets .panel_offsets around the
# centres ctr (n-vector) plus extra breakpoints ex (n x E matrix or NULL);
# extra breakpoints farther than 13 from the centre are dropped, and all are
# clipped to the upper limit hi. Returns the n x B matrix, rows sorted.
.breakpoints <- function(ctr, hi, ex = NULL) {
  bp <- outer(ctr, .panel_offsets, "+")
  if (!is.null(ex)) {
    drop <- !(ex > ctr - 13 & ex < ctr + 13)
    drop[is.na(drop)] <- TRUE
    ex[drop] <- matrix(ctr, nrow(ex), ncol(ex))[drop]   # zero-width panels
    bp <- cbind(bp, ex)
    n <- nrow(bp)
    ord <- order(rep(seq_len(n), ncol(bp)), bp)
    bp <- matrix(bp[ord], n, ncol(bp), byrow = TRUE)
  }
  pmin(bp, hi)
}

# Relative positions of extra breakpoints around a sharp transition, in units
# of its width.
.sharp_offsets <- c(0, -0.5, 0.5, -1, 1, -2, 2, -4, 4, -8, 8)

# log(rowSums(exp(lf))) for a matrix lf; rows that are all -Inf give -Inf.
.lse_rows <- function(lf) {
  m <- lf[cbind(seq_len(nrow(lf)), max.col(lf, ties.method = "first"))]
  fin <- is.finite(m)
  out <- rep(-Inf, nrow(lf))
  if (any(fin)) {
    out[fin] <- m[fin] + log(rowSums(exp(lf[fin, , drop = FALSE] - m[fin])))
  }
  out
}

# Mode of N(0, R) restricted to {y <= u} for each row u of U (n x m, m <= 3):
# among the active sets A, the feasible solution y_A = u_A,
# y_F = R_FA R_AA^{-1} u_A with the smallest y'R^{-1}y (exact for this convex
# problem). Returns the n x m matrix of modes.
.qp_mode <- function(U, R) {
  n <- nrow(U); m <- ncol(U)
  best <- rep(Inf, n); Y <- matrix(0, n, m)
  best[rowSums(U >= 0) == m] <- 0
  # non-empty subsets of 1..m, by increasing size
  sets <- lapply(seq_len(2^m - 1), function(b) which(bitwAnd(b, 2^(seq_len(m) - 1)) > 0))
  sets <- sets[order(lengths(sets))]
  for (A in sets) {
    Fr <- setdiff(seq_len(m), A)
    RAi <- solve(R[A, A, drop = FALSE])
    UA <- U[, A, drop = FALSE]
    Q <- rowSums((UA %*% RAi) * UA)
    Yc <- matrix(0, n, m); Yc[, A] <- UA
    ok <- rep(TRUE, n)
    if (length(Fr)) {
      YF <- UA %*% t(R[Fr, A, drop = FALSE] %*% RAi)
      Yc[, Fr] <- YF
      ok <- rowSums(YF <= U[, Fr, drop = FALSE] + 1e-12) == length(Fr)
    }
    sel <- ok & Q < best
    best[sel] <- Q[sel]; Y[sel, ] <- Yc[sel, ]
  }
  Y
}

# log P(U < a, V < b) for a correlation rho (a, b vectors, rho scalar),
# relatively accurate for tiny values. pbivnorm is relatively accurate (about
# 1e-8 or better) down to 1e-15 for rho > 0 but only down to about 1e-6 for
# rho < 0; values below these thresholds are recomputed in log space by
# .lpbvn_gl().
.lpbvn <- function(a, b, rho, thr_neg = 1e-6, thr_pos = 1e-15) {
  if (abs(rho) < 1e-14) {
    return(stats::pnorm(a, log.p = TRUE) + stats::pnorm(b, log.p = TRUE))
  }
  p <- pbivnorm::pbivnorm(a, b, rho)
  out <- log(pmax(p, 0))                       # noise below 0 is recomputed below
  bad <- which(!(p > (if (rho < 0) thr_neg else thr_pos)))
  if (length(bad)) {
    for (blk in split(bad, ceiling(seq_along(bad) / 20000))) {
      out[blk] <- .lpbvn_gl(a[blk], b[blk], rho)
    }
  }
  out
}

# log int_{-inf}^{a} phi(u) Phi((b - rho u) / s) du, s = sqrt(1 - rho^2), by
# composite Gauss-Legendre (16 points per panel) around the mode of the
# log-concave integrand, found by Newton's method from the joint truncated
# normal mode. When |rho| is near 1 the factor Phi((b - rho u) / s) switches
# sharply at u = b / rho (width s / |rho|); if that width is below 1, extra
# breakpoints are placed there (.sharp_offsets times the width).
.lpbvn_gl <- function(a, b, rho, q = 16) {
  s <- sqrt(1 - rho^2); k <- rho / s
  u <- .qp_mode(cbind(a, b), matrix(c(1, rho, rho, 1), 2))[, 1]
  u <- pmax(pmin(u, 40), -40)
  for (it in 1:30) {
    x <- (b - rho * u) / s
    M <- exp(stats::dnorm(x, log = TRUE) - stats::pnorm(x, log.p = TRUE))
    g1 <- -u - k * M
    g2 <- -1 + k^2 * (-M * (x + M))
    step <- pmax(pmin(-g1 / g2, 5), -5)
    u <- u + step
    if (max(abs(step)) < 1e-9) break
  }
  ctr <- pmin(u, a)
  w <- s / abs(rho)
  ex <- if (w < 1) outer(b / rho, w * .sharp_offsets, "+") else NULL
  nd <- .panel_nodes(.breakpoints(ctr, a, ex), q = q)
  lf <- stats::dnorm(nd$t, log = TRUE) + stats::pnorm((b - rho * nd$t) / s, log.p = TRUE) + nd$lw
  .lse_rows(lf)
}

# Outer variable of the trivariate integral: the one whose conditioning gives
# the smoothest inner integrand, argmin_k max_l |r_kl| / sqrt(1 - r_kl^2).
.pick_outer <- function(R) {
  sc <- vapply(seq_len(nrow(R)), function(k) max(abs(R[k, -k]) / sqrt(1 - R[k, -k]^2)), 0)
  which.min(sc)
}

# log P(Y <= u) for Y ~ N(0, R), R a 3 x 3 correlation matrix, for each row u
# of U (n x 3). With outer variable k and inner items l (r_l = r_kl,
# s_l = sqrt(1 - r_l^2)),
#   P = int_{-inf}^{u_k} phi(t) Phi2((u_1 - r_1 t) / s_1, (u_2 - r_2 t) / s_2; rho_23.k) dt,
#   rho_23.k = (r_23 - r_1 r_2) / (s_1 s_2),
# by composite Gauss-Legendre (8 points per panel). Breakpoints: the offsets
# .panel_offsets around the k-coordinate of the joint truncated-normal mode
# (the centre), plus extra breakpoints where the inner integrand changes
# sharply:
#   (a) for each inner item l, where its limit changes sign, at
#       t_l = u_l / r_l + s_l * {0, +-0.5, +-1, +-2, +-4, +-8};
#   (b) where the bivariate normal switches between its limits (at
#       a_1 = sign(rho) a_2, sharp when |rho_23.k| is near 1), at the same
#       relative positions with scale sqrt(2 (1 - |rho_23.k|)) / |d(a_1 -
#       sign(rho) a_2)/dt|.
# A set of extra breakpoints is used only when its transition is narrower
# than 1 in t (scale s_l / |r_l| for (a)); wider transitions are resolved by
# the base panels. Breakpoints farther than 13 from the centre are dropped.
# The inner values come from log(pbivnorm) first; rows whose result is below
# 1e-6 are recomputed with the relatively accurate .lpbvn().
.lpmvn3 <- function(U, R, q = 8, chunk = 20000) {
  n <- nrow(U); out <- numeric(n)
  k <- .pick_outer(R); o <- setdiff(1:3, k)
  rk <- R[o, k]; sk <- sqrt(1 - rk^2)
  rho <- (R[o[1], o[2]] - rk[1] * rk[2]) / (sk[1] * sk[2])
  sq <- .sharp_offsets
  use_l <- abs(rk) > 1e-12 & sk / pmax(abs(rk), 1e-300) < 1
  # (b): a_1(t) = sg a_2(t) with a_l(t) = (u_l - r_l t) / s_l
  sg <- sign(rho)
  den <- rk[1] / sk[1] - sg * rk[2] / sk[2]
  wk <- sqrt(2 * (1 - abs(rho))) / max(abs(den), 1e-300)
  use_k <- abs(den) > 1e-12 && wk < 1
  for (blk in split(seq_len(n), ceiling(seq_len(n) / chunk))) {
    Ub <- U[blk, , drop = FALSE]; nb <- length(blk)
    ctr <- .qp_mode(Ub, R)[, k]
    ex <- NULL
    for (l in 1:2) {
      if (use_l[l]) ex <- cbind(ex, outer(Ub[, o[l]] / rk[l], sk[l] * sq, "+"))
    }
    if (use_k) {
      tc <- (Ub[, o[1]] / sk[1] - sg * Ub[, o[2]] / sk[2]) / den
      ex <- cbind(ex, outer(tc, wk * sq, "+"))
    }
    nd <- .panel_nodes(.breakpoints(ctr, Ub[, k], ex), q = q)
    a1 <- (Ub[, o[1]] - rk[1] * nd$t) / sk[1]
    a2 <- (Ub[, o[2]] - rk[2] * nd$t) / sk[2]
    fin <- is.finite(nd$lw)
    lin <- matrix(-Inf, nb, ncol(nd$t))
    lin[fin] <- log(pmax(pbivnorm::pbivnorm(a1[fin], a2[fin], rho), 0))
    v <- .lse_rows(stats::dnorm(nd$t, log = TRUE) + lin + nd$lw)
    redo <- which(!(v > log(1e-6)))
    if (length(redo)) {
      fin_r <- fin[redo, , drop = FALSE]
      lin2 <- matrix(-Inf, length(redo), ncol(nd$t))
      lin2[fin_r] <- .lpbvn(a1[redo, , drop = FALSE][fin_r], a2[redo, , drop = FALSE][fin_r], rho)
      v[redo] <- .lse_rows(stats::dnorm(nd$t[redo, , drop = FALSE], log = TRUE) + lin2 +
                             nd$lw[redo, , drop = FALSE])
    }
    out[blk] <- v
  }
  out
}

# log P(x_sub = vals | eta) at every node for the items sub (positions within
# the block, increasing) of a block with residual correlation matrix Rb; Zb is
# the S x m matrix of standardized linear predictors of the block items. With
# s = 2 vals - 1, the cell is the orthant probability
# Phi_m(s * z; diag(s) R diag(s)). Each cell is computed directly (no
# subtraction) in log space and kept in [log(1e-300), 0]; the cap at 0 removes
# quadrature rounding above 1 (up to about 1.5e-13 for trivariate cells with
# large limits). The floor is far below the 1e-12 used
# for single items: a pattern that is nearly impossible under the model (e.g.
# both items of a strongly negatively correlated pair endorsed) has cell
# probabilities below 1e-12 at most nodes, and a 1e-12 floor would flatten its
# likelihood. The floor only guards against underflow.
.block_logcell <- function(Zb, Rb, sub, vals) {
  sg <- 2 * vals - 1
  U <- sweep(Zb[, sub, drop = FALSE], 2, sg, "*")
  Rs <- Rb[sub, sub, drop = FALSE] * outer(sg, sg)
  v <- switch(length(sub),
              stats::pnorm(U[, 1], log.p = TRUE),
              .lpbvn(U[, 1], U[, 2], Rs[1, 2]),
              .lpmvn3(U, Rs))
  pmin(pmax(v, .LOG_TINY), 0)
}

# Leave-item-out predictions (two-centre sparse grid, sg_engine.R, or
# Genz-Bretz, gb_engine.R).
#   par    : output of .cfa_params()
#   X      : data frame / matrix with columns named by item; 0/1 with NA allowed
#   vary   : items to predict (subset of par$ov)
#   method : "sparse_grid" or "genz_bretz"
#   cores  : number of cores (see parallel.R)
# Returns list(loo_int = n x length(vary) matrix, newton_fail, invalid, notok).
.loo_predict <- function(par, X, vary, method = "sparse_grid", cores = 1L) {
  ov <- par$ov
  if (anyDuplicated(vary)) stop("'vary' contains duplicated variable names.")
  if (!all(vary %in% ov)) {
    stop("Variables in 'vary' not found in the model: ",
         paste(setdiff(vary, ov), collapse = ", "))
  }
  if (!all(ov %in% colnames(X))) {
    stop("Model indicators missing from the data: ",
         paste(setdiff(ov, colnames(X)), collapse = ", "))
  }
  X <- .binary_items(X, ov)
  Xall <- as.matrix(X[, ov, drop = FALSE])
  storage.mode(Xall) <- "double"
  if (any(!is.na(Xall) & Xall != 0 & Xall != 1)) stop("Responses must be coded 0/1 (or NA).")
  na <- matrix(NA_real_, nrow(Xall), length(vary), dimnames = list(NULL, vary))
  # improper residual-covariance block or factor covariance (see .fit_problem()): no prediction
  if (!is.null(.block_problem(par)) || is.null(tryCatch(chol(par$Phi), error = function(e) NULL))) {
    return(list(loo_int = na, newton_fail = 0L, invalid = 0L, notok = 0L))
  }
  if (method == "genz_bretz") {
    # parallel over the distinct orthant probabilities (see .gb_predict())
    res <- .gb_predict(par, Xall, vary, cores)
    return(list(loo_int = res$p, newton_fail = 0L, invalid = res$invalid, notok = res$notok))
  }
  .sg_prepare(par)   # dimension check before any work
  # sparse grid: parallel over persons
  res <- .par_apply(nrow(Xall), function(idx) list(par = par, X = Xall[idx, , drop = FALSE], vary = vary),
                    .sg_chunk, .sg_combine, cores)
  list(loo_int = res$p, newton_fail = res$newton_fail, invalid = res$invalid, notok = 0L)
}

# Represent the residual-covariance blocks of 4 or more items (par$aug) by
# added latent dimensions: with rmin the smallest eigenvalue of a block's
# residual correlation matrix R, R = rmin I + (R - rmin I), and R - rmin I is
# written as A A' (eigen decomposition, at most m - 1 columns), so that given
# the factors and the added dimensions the block's items are independent with
# residual variance rmin * theta_jj. Blocks of 2 or 3 items (par$blocks,
# see .loo_predict()) are not changed. par$aug_items lists the augmented items.
.augment_blocks <- function(par) {
  if (!length(par$aug)) return(par)
  lam <- par$lambda; psi <- par$psi_res; K <- ncol(lam)
  add <- 0L; items <- character(0)
  for (b in par$aug) {
    bi <- match(b$items, par$ov)
    th <- par$psi_res[bi]
    s <- sqrt(th)
    e <- eigen(b$R, symmetric = TRUE); rmin <- min(e$values)
    keep <- (e$values - rmin) > 1e-10
    A <- s * (e$vectors[, keep, drop = FALSE] %*%
                diag(sqrt(e$values[keep] - rmin), sum(keep)))
    Af <- matrix(0, nrow(lam), ncol(A))
    Af[bi, ] <- A
    lam <- cbind(lam, Af)
    psi[bi] <- rmin * th
    add <- add + ncol(A); items <- c(items, b$items)
  }
  Kp <- K + add
  fn <- colnames(par$lambda)
  if (is.null(fn)) fn <- paste0(".f", seq_len(K))
  nm <- c(fn, paste0(".u", seq_len(add)))
  colnames(lam) <- nm
  Phi <- diag(Kp); Phi[seq_len(K), seq_len(K)] <- par$Phi
  dimnames(Phi) <- list(nm, nm)
  par$lambda <- lam; par$psi_res <- psi; par$Phi <- Phi
  par$alpha <- c(par$alpha, rep(0, add)); par$psi_diag <- c(par$psi_diag, rep(1, add))
  par$aug <- list(); par$aug_items <- items
  par
}

# Fit a binary CFA with the package defaults.
.fit_cfa <- function(model, data) {
  pt <- lavaan::lavaanify(model, auto = TRUE)
  ov <- lavaan::lavNames(pt, "ov")
  # Regressions involving observed variables (e.g. covariates, F ~ x) are not
  # part of the prediction model, so their effects would be silently ignored.
  if (any(pt$op == "~" & (pt$lhs %in% ov | pt$rhs %in% ov))) {
    stop("Models with observed covariates or regressions on observed variables ",
         "are not supported; only measurement models (=~) and relations among ",
         "factors are.", call. = FALSE)
  }
  data <- .binary_items(data, ov)
  # declare only the model's observed variables as ordered (binary)
  lavaan::cfa(model, data = data, ordered = intersect(colnames(data), ov),
              parameterization = "delta")
}

# Item columns `cols` of `data` as numeric 0/1. Numeric and logical columns
# are left unchanged (the data are returned as they are if no column needs a
# change). A factor (ordered or not) is accepted only if its levels are exactly
# c("0", "1") in this order, and is converted with as.integer(as.character());
# any other factor or a character column is an error, so that level labels are
# never read differently from lavaan's level order.
.binary_items <- function(data, cols) {
  bad_msg <- "items must be coded 0/1 (numeric, logical, or a factor with levels 0, 1)"
  if (!is.data.frame(data)) {
    if (is.matrix(data) && !(is.numeric(data) || is.logical(data))) {
      stop(bad_msg, call. = FALSE)
    }
    return(data)
  }
  cols <- intersect(cols, names(data))
  bad <- character(0)
  for (j in cols) {
    x <- data[[j]]
    if (is.factor(x)) {
      if (identical(levels(x), c("0", "1"))) data[[j]] <- as.integer(as.character(x))
      else bad <- c(bad, j)
    } else if (!(is.numeric(x) || is.logical(x))) {
      bad <- c(bad, j)
    }
  }
  if (length(bad)) stop(bad_msg, ": ", paste(bad, collapse = ", "), call. = FALSE)
  data
}

# Check whether a fitted model can be used for prediction. Returns NULL if the
# solution is usable, otherwise a short reason. A model that did not converge
# or has an improper solution gives no prediction (NA), under every prediction
# rule alike, so that rules are compared on the same fits.
.fit_problem <- function(fit, par = NULL) {
  if (!isTRUE(lavaan::lavInspect(fit, "converged"))) return("not converged")
  if (is.null(par)) par <- .cfa_params(fit)
  if (any(!is.finite(par$psi_res)) || any(par$psi_res <= 0)) {
    return("non-positive residual variance")
  }
  bp <- .block_problem(par)
  if (!is.null(bp)) return(bp)
  # factor (or disturbance) variances before the higher-order transform; an
  # improper first-order disturbance can still give a positive-definite Phi
  if (any(!is.finite(par$psi_diag)) || any(par$psi_diag <= 0)) {
    return("non-positive factor variance")
  }
  # same check as in .loo_predict() (Cholesky), so that a model accepted here
  # is also computed there
  if (any(!is.finite(par$Phi)) || is.null(tryCatch(chol(par$Phi), error = function(e) NULL))) {
    return("non-positive-definite factor covariance")
  }
  NULL
}
