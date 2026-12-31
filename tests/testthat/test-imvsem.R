# Test the imvsem function
# The 6-factor BPI model estimates a loading above .9 (pp1) in some folds, for
# which integration = "auto" would switch to the much slower Genz-Bretz
# integration. These tests check the output only, so they use the sparse grid
# and muffle its high-loading warning.
.quiet_sg <- function(expr) withCallingHandlers(expr, imv4sem_high_loading = function(w) invokeRestart("muffleWarning"))

test_that("imvsem calculates IMV correctly", {

  # Load a sample dataset from inst/extdata
  data_path <- system.file("extdata", "BPI.dat", package = "imv4sem")
  expect_true(file.exists(data_path), info = "Dataset file exists in extdata")

  data <- read.table(data_path, header = TRUE)

  # Define the observed variables
  vary <- colnames(data)

  # Define the first model (6 factors)
  model_6f <- '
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

  # Define the second model (5 factors)
  model_5f <- '
  AnxDep =~ NA*ad1 + ad2 + ad3 + ad4 + ad5
  Headstr =~ NA*hs1 + hs2 + hs3 + hs4 + hs5
  Antisoc =~ NA*as1 + as2 + as3 + as4 + as5 + as6
  Hyperac =~ NA*hy1 + hy2 + hy3 + hy4 + hy5
  PeerProb =~ NA*pp1 + pp2 + pp3 + de1 + de2 + de3 + de4
  AnxDep ~~ 1*AnxDep
  Headstr ~~ 1*Headstr
  Antisoc ~~ 1*Antisoc
  Hyperac ~~ 1*Hyperac
  PeerProb ~~ 1*PeerProb
  '

  # Test cross-validation IMV calculation
  set.seed(1)
  imv_result <- .quiet_sg(imvsem(model1 = model_5f, model2 = model_6f, vary = vary, data = data, nfold = 5,
                                integration = "sparse_grid"))

  # Check the output structure
  expect_true(is.matrix(imv_result), info = "Output is a matrix")
  expect_true(all(vary %in% colnames(imv_result)), info = "All variables in `vary` are present in column names of the result")

  # Check the values (e.g., ensure no NA or NaN values)
  expect_false(any(is.na(imv_result)), info = "No NA values in the result")
})


# Test the imvsem function for baseline prediction
test_that("imvsem calculates IMV correctly", {

  # Load a sample dataset from inst/extdata
  data_path <- system.file("extdata", "BPI.dat", package = "imv4sem")
  expect_true(file.exists(data_path), info = "Dataset file exists in extdata")

  data <- read.table(data_path, header = TRUE)

  # Define the observed variables
  vary <- colnames(data)

  # Define the first model (6 factors)
  model_6f <- '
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


  # Test cross-validation IMV calculation
  set.seed(1)
  imv_result <- .quiet_sg(imvsem(model1 = model_6f, vary = vary, data = data, nfold = 5, integration = "sparse_grid"))

  # Check the output structure
  expect_true(is.matrix(imv_result), info = "Output is a matrix")
  expect_true(all(vary %in% colnames(imv_result)), info = "All variables in `vary` are present in column names of the result")

  # Check the values (e.g., ensure no NA or NaN values)
  expect_false(any(is.na(imv_result)), info = "No NA values in the result")
})

test_that("a fold whose model cannot be fitted is NA; all folds failing is an error", {
  set.seed(3); n <- 300
  eta <- rnorm(n)
  d <- as.data.frame(sapply(1:4, function(j) as.integer(0.8 * eta + rnorm(n, sd = .6) > 0)))
  names(d) <- paste0("x", 1:4)
  d$x4 <- 0L; d$x4[which.max(eta)] <- 1L   # a single 1: its training fold has none
  m <- "f =~ x1 + x2 + x3 + x4"
  bad <- .fold_groups(n, 5, 1234)[which.max(eta)]
  utils::capture.output(   # lavaan prints its variable table on this error
    expect_warning(r <- imvsem(m, vary = names(d), data = d, nfold = 5),
                   "in 1 of 5 folds"))
  expect_true(all(is.na(r[bad, colnames(r) != "fold"])))
  expect_false(anyNA(r[-bad, ]))
  d$x4 <- 0L
  utils::capture.output(
    expect_error(imvsem(m, vary = names(d), data = d, nfold = 5), "only 1 level"))
})

test_that("nfold and seed are checked", {
  d <- data.frame(x1 = c(0, 1, 0, 1), x2 = c(1, 0, 1, 0))
  expect_error(imvsem("f =~ x1 + x2", vary = c("x1", "x2"), data = d, nfold = 1.5), "nfold")
  expect_error(imvsem("f =~ x1 + x2", vary = c("x1", "x2"), data = d, nfold = c(2, 3)), "nfold")
  expect_error(imvsem("f =~ x1 + x2", vary = c("x1", "x2"), data = d, nfold = 2, seed = NA), "seed")
})


test_that("different observed variables in the two models give a warning", {
  expect_warning(imv4sem:::.check_indicator_sets("f =~ x1 + x2 + x3", "f =~ x1 + x2 + x3 + z"),
                 class = "imv4sem_indicator_sets")
  expect_silent(imv4sem:::.check_indicator_sets("f =~ x1 + x2 + x3", "f =~ x1 + x2\n x3 ~~ x2\n f =~ x3"))
})

test_that("imvsem collects the Genz-Bretz warnings per class and makes folds with NA predictions NA", {
  set.seed(1); n <- 300; f <- rnorm(n)
  d <- as.data.frame(matrix(as.integer(.8 * f + rnorm(n * 4, sd = .6) > 0), n, 4,
                            dimnames = list(NULL, paste0("x", 1:4))))
  # every fit: 3 orthant probabilities below the tolerance and 1 NA prediction
  fake <- function(par, X, vary, method, cores) {
    p <- matrix(.5, nrow(X), length(vary), dimnames = list(NULL, vary)); p[2, 1] <- NA
    list(loo_int = p, newton_fail = 0L, invalid = 1L, notok = 3L)
  }
  testthat::local_mocked_bindings(.loo_predict = fake)
  ws <- list()
  r <- withCallingHandlers(
    suppressMessages(imvsem("F =~ x1 + x2 + x3 + x4", vary = paste0("x", 1:4), data = d,
                            nfold = 5, integration = "genz_bretz", cores = 1)),
    warning = function(w) { ws[[length(ws) + 1]] <<- w; invokeRestart("muffleWarning") })
  msg <- vapply(ws, conditionMessage, "")
  tol <- ws[grepl("error tolerance", msg)]; na <- ws[vapply(ws, inherits, NA, "imv4sem_gb_na")]
  expect_length(tol, 1); expect_length(na, 1)
  expect_match(conditionMessage(tol[[1]]), "5 of 5 fits")
  expect_match(conditionMessage(na[[1]]), "5 of 5 fits")
  expect_s3_class(na[[1]], "imv4sem_numerical")
  expect_false(grepl("rows", conditionMessage(na[[1]])))   # test-fold row numbers are dropped
  expect_true(any(grepl("5 of 5 folds have no IMV", msg)))
  expect_true(all(is.na(r[, "all"])))
})
