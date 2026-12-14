
# Compute Winner’s Curse Correction

[![R-CMD-check](https://github.com/zrmacc/WinCurse/actions/workflows/R-CMD-check.yaml/badge.svg)](https://github.com/zrmacc/WinCurse/actions/workflows/R-CMD-check.yaml)

Zachary McCaw <br> Updated: 2026-12-13

### Description

This package calculates the winner’s curse correction using the model
proposed by [Turley *et al*
(2018)](https://doi.org/10.1038/s41588-017-0009-4), implemented via the
Expectation-Maximization algorithm. Also see
[MGMM](https://github.com/zrmacc/MGMM) for fitting Gaussian Mixture
Models more generally.

## Installation

``` r
devtools::install_github(repo = 'zrmacc/WinCurse')
```

## Model

The [package
vignette](https://github.com/zrmacc/WinCurse/blob/master/vignettes/WinCurse.Rmd)
describes the model and its assumptions. The parameters estimated by
this package are the probability of membership to the null component
(pi) and the variance component (tau^2) of the non-null component.

## Examples

### Data

Load the example data with the following commands.

``` r
library(WinCurse)
data(wc_data)
head(wc_data)
```

    ##   non_null        theta         se
    ## 1        0  0.266490285 0.09712859
    ## 2        1 -0.013344779 0.10425721
    ## 3        0 -0.199862356 0.10540926
    ## 4        0  0.125285959 0.09901475
    ## 5        1  0.072490809 0.10000000
    ## 6        0 -0.007482795 0.09950372

The example contains three columns.

- `non_null` is the generative component, 1 if non-null, 0 if null.
- `theta` is the estimated parameter.
- `se` is the standard error of the estimated parameter.

The true pi = 0.75 and the true tau^2 = 0.05.

### Estimation

To fit the winner’s curse model:

``` r
fit <- fit.WinCurse(
  theta = wc_data$theta,
  se = wc_data$se,
  pi = 0.5,
  tau2 = 1,
  eps = 1e-12
)
show(fit)
```

    ## Estimated null proportion:
    ## [1] 0.766
    ## 
    ## 
    ## Estimated non-null variance component:
    ## [1] 0.048

#### Outputs

The output of `fit.WinCurse` is an object of class `winCurse` with these
slots.

- `@Assignments` containing the component assignments and normalized
  (0,1) assignment entropy. Higher entropy means the assignment is less
  certain.

``` r
head(fit@Assignments)
```

    ##   non_null   entropy
    ## 1        1 0.8228554
    ## 2        0 0.5206219
    ## 3        0 0.9457127
    ## 4        0 0.7157169
    ## 5        0 0.5749564
    ## 6        0 0.5078327

- `@Estimates` containing the final parameter estimates:

``` r
fit@Estimates
```

    ## $pi
    ## [1] 0.7655225
    ## 
    ## $tau2
    ## [1] 0.04801547

- `@Expectations` containing the posterior expected effect size given
  the observed effect size. The posterior expectations are shrunk
  towards zero.

``` r
head(fit@Expectations)
```

    ## [1]  0.165390142 -0.001272932 -0.059030208  0.020487591  0.008188462
    ## [6] -0.000698782

- `@Responsibilities` containing the posterior probabilities of
  membership to the null and non-null components.

``` r
head(fit@Responsibilities)
```

    ##        null  non_null
    ## 1 0.2574379 0.7425621
    ## 2 0.8830184 0.1169816
    ## 3 0.6362987 0.3637013
    ## 4 0.8030841 0.1969159
    ## 5 0.8635159 0.1364841
    ## 6 0.8873584 0.1126416

### Posterior Expectations

Use `PostExp` to compute posterior means for known mixture parameters.

``` r
post_exp <- PostExp(
  theta = wc_data$theta,
  se = wc_data$se,
  pi = 0.75,
  tau2 = 0.05
)
```
