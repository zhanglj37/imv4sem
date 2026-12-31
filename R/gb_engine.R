# Leave-item-out predictive probability by Genz-Bretz integration of the
# multivariate normal (mvtnorm::pmvnorm), used instead of the sparse grid
# (sg_engine.R) when a standardized loading is large or the sparse grid would
# need more than .SG_MAX_DIM dimensions (see .predict_from_fit()).
#
# With the factors integrated out, the latent responses y* of a person are
# multivariate normal with mean nu + Lambda alpha and covariance
# Sigma = Lambda Phi Lambda' + Theta (Theta includes the residual covariances),
# so the probability of the person's answers x is an orthant probability of y*:
#   P(x) = P(y*_k > tau_k for x_k = 1, y*_k <= tau_k for x_k = 0, k answered).
# The leave-item-out prediction is P(x_ij = 1 | x_i,-j) = Z1 / (Z1 + Z0) with
# Z_v = P(x_i,-j, x_ij = v). Items in different connected components of Sigma
# (zero covariance, |Sigma_kl| <= 1e-12) are independent, so P(x) is the product of the
# component probabilities; each distinct one is computed once.
#
# Accuracy: each component probability is computed with relative error
# tolerance .GB_RELEPS; if pmvnorm does not reach it, the maximum number of
# function evaluations is raised through .GB_MAXPTS. The random number stream
# of each component is seeded from its answer pattern, so results are
# reproducible; the caller's random number stream is restored.

.GB_RELEPS <- 2e-4
.GB_MAXPTS <- c(1e6, 1e7, 1e8)

# Mean and covariance of the latent responses, and the components of Sigma.
.gb_setup <- function(par) {
  Th <- diag(par$psi_res, nrow = length(par$ov)); dimnames(Th) <- list(par$ov, par$ov)
  for (b in c(.par_blocks(par), par$aug)) {
    it <- match(b$items, par$ov); s <- sqrt(par$psi_res[it])
    Th[it, it] <- b$R * outer(s, s)
  }
  Sig <- par$lambda %*% par$Phi %*% t(par$lambda) + Th
  A <- abs(Sig) > 1e-12; diag(A) <- FALSE
  comp <- .components(A)
  comp[comp == 0L] <- max(c(0L, comp)) + seq_len(sum(comp == 0L))   # single items
  list(Sig = Sig, mu = as.vector(par$nu + par$lambda %*% par$alpha), tau = unname(par$tau),
       comps = unname(split(seq_along(comp), comp)))
}

# Deterministic seed from a character key.
.gb_seed <- function(key) {
  v <- utf8ToInt(key)
  (sum(v * seq_along(v)) * 7919 + length(v)) %% 2147483646 + 1
}

# Orthant probability of the answers xs of the items `it` (one component).
# Returns c(p, err, ok): estimate, pmvnorm's error estimate, and whether the
# relative tolerance was reached.
.gb_block <- function(os, it, xs, key) {
  lo <- ifelse(xs == 1, os$tau[it], -Inf); up <- ifelse(xs == 1, Inf, os$tau[it])
  for (mp in .GB_MAXPTS) {
    # fixed generator, so that the result does not depend on the session's RNGkind()
    set.seed(.gb_seed(key), kind = "Mersenne-Twister", normal.kind = "Inversion", sample.kind = "Rejection")
    v <- mvtnorm::pmvnorm(lower = lo, upper = up, mean = os$mu[it],
                          sigma = os$Sig[it, it, drop = FALSE],
                          algorithm = mvtnorm::GenzBretz(maxpts = mp, abseps = 0, releps = .GB_RELEPS))
    # one-dimensional components are computed by pnorm (different message)
    ok <- is.finite(v) && (identical(attr(v, "msg"), "Normal Completion") ||
                             attr(v, "error") <= .GB_RELEPS * v)
    if (ok) break
  }
  c(p = as.numeric(v), err = attr(v, "error"), ok = as.numeric(ok))
}

# Leave-item-out predictions for the items `vary` of the persons in X (matrix
# of 0/1/NA, columns in the order of par$ov). Returns list(p, notok, invalid):
# predictions, the number of component probabilities that did not reach the
# tolerance, and the number of (person, item) pairs without a valid estimate.
#
# Components other than the one containing item j have the same probability
# under x_ij = 1 and x_ij = 0 and cancel in Z1 / (Z1 + Z0), so only the
# component of item j is computed. All needed component probabilities are
# collected first; each distinct one (key = component and its answer pattern,
# "-" = not answered) is computed once, on `cores` workers (see parallel.R).
.gb_predict <- function(par, X, vary, cores = 1L) {
  genv <- globalenv()
  had_seed <- exists(".Random.seed", envir = genv, inherits = FALSE)
  if (had_seed) old_seed <- get(".Random.seed", envir = genv, inherits = FALSE)
  old_kind <- RNGkind()
  on.exit({
    if (had_seed) assign(".Random.seed", old_seed, envir = genv)   # also restores the kind
    else {
      # (with sample.kind "Rounding", RNGkind() repeats R's usual warning about it)
      RNGkind(old_kind[1], old_kind[2], old_kind[3])
      if (exists(".Random.seed", envir = genv, inherits = FALSE)) rm(".Random.seed", envir = genv)
    }
  })
  os <- .gb_setup(par); n <- nrow(X)
  comp_of <- integer(ncol(X))
  for (k in seq_along(os$comps)) comp_of[os$comps[[k]]] <- k
  vj <- match(vary, par$ov)
  P <- matrix(NA_real_, n, length(vary), dimnames = list(NULL, vary))
  if (n == 0L) return(list(p = P, notok = 0L, invalid = 0L))
  # keys of the component probabilities: [q, v] -> n keys (v = 1, 0)
  keys <- vector("list", 2 * length(vj)); pat <- keys
  for (q in seq_along(vj)) {
    j <- vj[q]; k <- comp_of[j]; ck <- os$comps[[k]]
    for (v in 1:0) {
      Xc <- X[, ck, drop = FALSE]; Xc[, ck == j] <- v
      ch <- ifelse(is.na(Xc), "-", ifelse(Xc == 1, "1", "0"))
      s <- 2 * q - v
      keys[[s]] <- paste0(k, ":", do.call(paste0, unname(as.data.frame(ch, stringsAsFactors = FALSE))))
      pat[[s]] <- Xc
    }
  }
  allkeys <- unlist(keys)
  first <- !duplicated(allkeys); ukeys <- allkeys[first]
  # answer pattern of each distinct key (component index and its items' answers)
  where <- which(first); len <- n
  tasks <- lapply(seq_along(where), function(u) {
    w <- where[u]; s <- (w - 1L) %/% len + 1L; i <- (w - 1L) %% len + 1L
    list(k = comp_of[vj[(s + 1L) %/% 2L]], x = pat[[s]][i, ], key = ukeys[u])
  })
  vals <- .par_apply(length(tasks), function(idx) list(os = os, tasks = tasks[idx]),
                     .gb_chunk, function(parts) do.call(rbind, parts), cores)
  lp <- log(vals[match(allkeys, ukeys), "p"])
  invalid <- 0L
  for (q in seq_along(vj)) {
    l1 <- lp[(2 * q - 2) * len + seq_len(len)]; l0 <- lp[(2 * q - 1) * len + seq_len(len)]
    # An orthant probability of 0 is an underflow. If it is the probability of
    # the person's observed answers (x_ij = v), these answers are nearly
    # impossible under the model and the prediction would give the observed
    # answer probability 0 (log-likelihood -Inf), so the prediction is NA; also
    # if both are 0 (0/0). If only the other value underflows, the prediction is
    # 0 or 1 to machine precision and is kept.
    xj <- X[, vj[q]]
    bad <- is.na(l1) | is.na(l0) | (!is.finite(l1) & !is.finite(l0)) |
      (!is.na(xj) & xj == 1 & !is.finite(l1)) | (!is.na(xj) & xj == 0 & !is.finite(l0))
    P[, q] <- ifelse(bad, NA_real_, 1 / (1 + exp(l0 - l1)))
    invalid <- invalid + sum(bad)
  }
  list(p = P, notok = sum(vals[, "ok"] == 0), invalid = invalid)
}

# Component probabilities for a chunk of tasks (worker function of
# .par_apply()); one row c(p, err, ok) per task.
.gb_chunk <- function(a) {
  out <- matrix(NA_real_, length(a$tasks), 3, dimnames = list(NULL, c("p", "err", "ok")))
  for (t in seq_along(a$tasks)) {
    tk <- a$tasks[[t]]; ck <- a$os$comps[[tk$k]]; obs <- !is.na(tk$x)
    out[t, ] <- .gb_block(a$os, ck[obs], tk$x[obs], tk$key)
  }
  out
}
