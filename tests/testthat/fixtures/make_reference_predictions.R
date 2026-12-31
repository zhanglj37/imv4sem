# Regenerates reference_predictions.rds (run from this directory with the
# package installed or loaded). Only rerun after an intended change of the
# predictions, and say so in NEWS.md.
source("reference_cases.R")
jobs <- list(
  hand1_sg = list(case = "hand1", vary = ov1, method = "sparse_grid"),
  hand1_sub_gb = list(case = "hand1", vary = c("x6", "x2", "x4"), method = "genz_bretz"),
  hand3_sg = list(case = "hand3", vary = paste0("x", 1:9), method = "sparse_grid"),
  hand3_gb = list(case = "hand3", vary = c("x9", "x1", "x4"), method = "genz_bretz"),
  hand3p_sg = list(case = "hand3p", vary = c("x7", "x2", "x9", "x5"), method = "sparse_grid"),
  hand3p_gb = list(case = "hand3p", vary = c("x7", "x2", "x9", "x5"), method = "genz_bretz"),
  pp_sg = list(case = "pp", vary = ov5, method = "sparse_grid"),
  pp_gb = list(case = "pp", vary = ov5, method = "genz_bretz"),
  pp_ext_sg = list(case = "pp_ext", vary = ov5, method = "sparse_grid"),
  pp_ext_gb = list(case = "pp_ext", vary = ov5, method = "genz_bretz"))
ref <- lapply(jobs, function(j) {
  cs <- reference_cases[[j$case]]
  c(j, list(p = imv4sem:::.loo_predict(cs$par, cs$X, j$vary, j$method)$loo_int))
})
saveRDS(ref, "reference_predictions.rds")
