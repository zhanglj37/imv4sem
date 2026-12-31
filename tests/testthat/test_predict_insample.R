
# Test the predict_insample function
test_that("predict_insample correctly predicts probabilities", {

  # Load dataset
  data_path <- system.file("extdata", "BPI.dat", package = "imv4sem")
  expect_true(file.exists(data_path), info = "Dataset file exists in extdata")
  data <- read.table(data_path, header = TRUE)

  # Define the observed variables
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

  # Call predict_insample. The sparse grid is chosen explicitly: the 6-factor
  # model estimates a loading above .9 (pp1), for which "auto" would switch to the
  # much slower Genz-Bretz integration; this test checks the output only.
  expect_warning(yprob <- predict_insample(data = data, model = model, vary = vary,
                                          integration = "sparse_grid"), class = "imv4sem_high_loading")

  # Test if output is a matrix
  expect_true(is.matrix(yprob), info = "Output should be a matrix.")

  # Test if column names match 'vary'
  expect_equal(colnames(yprob), vary, info = "Column names should match the 'vary' argument.")

  # Test if matrix has the correct number of rows
  expect_equal(nrow(yprob), nrow(data), info = "Number of rows in the output should match the number of rows in 'data'.")

  # Test if probabilities are in range [0, 1]
  expect_true(all(yprob >= 0 & yprob <= 1), info = "All probabilities should be between 0 and 1.")
})
