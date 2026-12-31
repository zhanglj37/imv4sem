# Parallel computation of the leave-item-out predictions: over persons for
# the sparse grid, over the distinct orthant probabilities for Genz-Bretz.
#
# The prediction of a person depends only on the model parameters and that
# person's answers, and both engines are deterministic given these (the
# Genz-Bretz random number stream of each orthant probability is seeded from
# its answer pattern), so the predictions are identical for any number of
# cores. The tasks are split into chunks that are computed by a socket cluster
# (package parallel; the same on all platforms).
#
# A cluster is started only when it pays off: the first tasks are computed
# serially, and the remaining tasks are computed in parallel only if their
# estimated serial time exceeds .PAR_MIN_SEC (starting a cluster takes about
# one to two seconds). The cluster is created lazily and kept until the
# outermost exported function returns, so imvsem() starts it at most once for
# all folds and models (see .par_open() / .par_close()).

.PAR_MIN_SEC <- 5      # parallel only if the remaining serial time is estimated above this
.PAR_PILOT_SEC <- 0.5  # serial pilot: persons are computed until this much time has passed
.PAR_PILOT_MAX <- 20L  # ... or this many persons
.par_env <- new.env(parent = emptyenv())
.par_env$depth <- 0L

.check_cores <- function(cores) {
  if (!is.numeric(cores) || length(cores) != 1 || !is.finite(cores) ||
      cores != round(cores) || cores < 1) {
    stop("'cores' must be a single whole number of at least 1.", call. = FALSE)
  }
  as.integer(cores)
}

# Enter / leave an exported function; the cluster is stopped when the
# outermost one returns (also on error or interrupt, via on.exit()).
.par_open <- function() .par_env$depth <- .par_env$depth + 1L
.par_close <- function() {
  .par_env$depth <- max(0L, .par_env$depth - 1L)
  if (.par_env$depth == 0L) .par_drop()
}

# Stop the kept cluster. stopCluster() lets a busy worker finish its chunk
# first, so with kill = TRUE (interrupt or error) the workers are killed by
# process id and only their connections are closed: stopCluster() would write
# to the sockets of dead workers, which can raise SIGPIPE and crash the session.
.par_drop <- function(cl = .par_env$cl, kill = FALSE) {
  if (is.null(cl)) return(invisible())
  if (kill) {
    if (length(attr(cl, "pids"))) try(tools::pskill(attr(cl, "pids")), silent = TRUE)
    for (nd in cl) try(close(nd$con), silent = TRUE)
  } else {
    try(parallel::stopCluster(cl), silent = TRUE)
  }
  if (identical(cl, .par_env$cl)) .par_env$cl <- NULL
  invisible()
}

# Cluster with `cores` workers that have this version of the package loaded
# (the installed package, or the source tree when it was loaded with
# pkgload::load_all(); in that case the workers load the files as they are on
# disk, so the source should not be edited during a session that uses them).
.par_cluster <- function(cores) {
  cl <- .par_env$cl
  if (!is.null(cl) && length(cl) == cores) return(cl)
  .par_drop(cl)
  cl <- parallel::makeCluster(cores)
  ready <- FALSE
  # stopped if setting up fails or is interrupted (on.exit also runs on interrupts)
  on.exit(if (!ready) .par_drop(cl, kill = TRUE))
  attr(cl, "pids") <- unlist(parallel::clusterCall(cl, Sys.getpid))
  path <- getNamespaceInfo("imv4sem", "path")
  dev <- isNamespaceLoaded("pkgload") && pkgload::is_dev_package("imv4sem")
  parallel::clusterCall(cl, .libPaths, .libPaths())   # same libraries as the session
  if (dev) {
    parallel::clusterCall(cl, function(p) { pkgload::load_all(p, quiet = TRUE); NULL }, path)
  } else {
    parallel::clusterCall(cl, function(lib) { loadNamespace("imv4sem", lib.loc = lib); NULL }, dirname(path))
  }
  ready <- TRUE
  # a cluster created outside an exported function (internal use) is not kept
  if (.par_env$depth > 0L) .par_env$cl <- cl
  cl
}

# Apply a computation to n tasks (persons, or orthant probabilities for
# Genz-Bretz), serially or on `cores` workers. make_chunk(idx) returns the
# data for the tasks idx, worker_fun(chunk) computes them (a package function,
# so that each worker uses its own loaded copy of the package), and
# combine(parts) joins the results of consecutive chunks in task order.
.par_apply <- function(n, make_chunk, worker_fun, combine, cores) {
  if (cores <= 1L || n < 2L) return(combine(list(worker_fun(make_chunk(seq_len(n))))))
  # serial pilot; the first task is not timed, because it can include one-off
  # set-up (e.g. building the sparse grid)
  parts <- list(worker_fun(make_chunk(1L))); m <- 1L; t0 <- proc.time()[["elapsed"]]
  while (m < n && m < .PAR_PILOT_MAX + 1L) {
    m <- m + 1L; parts[[m]] <- worker_fun(make_chunk(m))
    if (proc.time()[["elapsed"]] - t0 >= .PAR_PILOT_SEC) break
  }
  if (m == n) return(combine(parts))
  est <- if (m > 1L) (proc.time()[["elapsed"]] - t0) / (m - 1L) * (n - m) else Inf
  rest <- (m + 1L):n
  if (est < .PAR_MIN_SEC) return(combine(c(parts, list(worker_fun(make_chunk(rest))))))
  cl <- .par_cluster(cores)
  # a cluster not kept for later calls is stopped here; on an interrupt or
  # error the workers are killed and the cluster is dropped, so that a later
  # call does not reuse a cluster with dead or busy workers
  done <- FALSE
  on.exit(if (!done) .par_drop(cl, kill = TRUE) else if (.par_env$depth == 0L) .par_drop(cl))
  # about four chunks per worker, in order, with load balancing (chunk.size = 1:
  # each chunk is sent on its own; the default would join them into 2 per worker)
  nch <- min(length(rest), 4L * cores)
  chunks <- split(rest, ceiling(seq_along(rest) * nch / length(rest)))
  res <- parallel::parLapplyLB(cl, lapply(chunks, make_chunk), worker_fun, chunk.size = 1L)
  done <- TRUE
  combine(c(parts, res))
}
