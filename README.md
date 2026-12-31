# imv4sem

`imv4sem` compares confirmatory factor analysis (CFA) models with binary items by
the InterModel Vigorish (IMV; Domingue et al., 2025), following Zhang et al. (2026).
Models are fitted with `lavaan`; the IMV is computed from k-fold cross-validated,
leave-item-out predictive probabilities: each response is predicted from the
person's responses to the other items, integrating over the uncertainty of the
factor scores. Item-level and scale-level IMVs are reported.

## Installation

```r
# install.packages("remotes")
remotes::install_github("ben-domingue/imv")   # dependency
remotes::install_github("zhanglj37/imv4sem")
```

## Example

```r
library(imv4sem)
data <- read.table(system.file("extdata", "BPI.dat", package = "imv4sem"), header = TRUE)
m1 <- "F =~ NA*ad1 + ad2 + ad3 + ad4 + ad5
F ~~ 1*F"
res <- imvsem(model1 = m1, vary = paste0("ad", 1:5), data = data[, paste0("ad", 1:5)], nfold = 5)
summary_imvsem(res)   # IMV of the one-factor model over the prevalence baseline
plot4imv(res)
```

Items must be coded 0/1 (missing responses as `NA`). Supported are single-group
CFA models; models with observed covariates are not. See `vignette("Report", package = "imv4sem")` and `NEWS.md`.

## Computation

The predictions are integrals over the factors, computed by one of two methods
(argument `integration`):

- `"sparse_grid"`: a Gauss-Hermite sparse grid centred at the posterior mode of
  the factors. Fast: a few seconds to a minute for three factors and 2,000 persons.
- `"genz_bretz"`: multivariate normal probabilities by the Genz-Bretz algorithm
  (package `mvtnorm`). Generally more accurate for loadings close to 1, but much slower;
  with many correlated factors it can take hours.

The default, `"auto"`, uses the sparse grid and switches to Genz-Bretz when a
standardized loading of .9 or higher is estimated, or when the sparse grid
would need more than 20 integration dimensions; a message says when this happens. The predictions are computed in
parallel on `cores` CPU cores (default 2; results are identical for any number of
cores). Use `cores = 1` if you run `imvsem()` itself in parallel.

## Version 1.1.0

Version 1.1.0 changes how the predicted probabilities are computed (see
`NEWS.md`), so IMV values differ from those of version 1.0.0. To reproduce
results of version 1.0.0:

```r
remotes::install_github("zhanglj37/imv4sem@v1.0.0")
```

## Use of generative AI

Parts of version 1.1.0 (code, tests and documentation) were developed with the
assistance of generative AI (Anthropic's Claude, via Claude Code). All
AI-generated material was reviewed, tested and validated by the author.

## References

Domingue, B. W., Kanopka, K., Rigos, A., Rahal, C., Faul, J., Freese, J., Stenhaug, B., & Tripathi, A. S. (2025). The InterModel Vigorish (IMV) as a flexible and portable approach for quantifying predictive accuracy with binary outcomes. *PLOS ONE, 20*(3), e0316491. https://doi.org/10.1371/journal.pone.0316491

Zhang, L., Rahal, C., Kanopka, K., Ulitzsch, E., Zhang, Z., & Domingue, B. W. (2026). Evaluating model predictive performance in confirmatory factor analysis with binary outcomes using the InterModel vigorish. *Multivariate Behavioral Research, 61*(5), 745-764. https://doi.org/10.1080/00273171.2026.2645212

Domingue, B. W. (2023). imv: An R package for the InterModel Vigorish. https://github.com/ben-domingue/imv
