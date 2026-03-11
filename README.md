
<!-- README.md is generated from README.Rmd. Please edit that file -->

# exactnipower

<!-- badges: start -->

<!-- badges: end -->

exactnipower computes **exact power** for non-inferiority tests
comparing two independent binomial proportions using the
Farrington-Manning score statistic. Power is calculated via full
binomial enumeration over all possible outcomes, providing exact results
without simulation or asymptotic approximation.

## Installation

You can install the development version of exactnipower from
[GitHub](https://github.com/Nick243/exactnipower) with:

``` r
# install.packages("pak")
pak::pak("Nick243/exactnipower")
```

## Example

Compute exact power for a non-inferiority test with 20 subjects per arm,
assuming true proportions of 0.99 (test) and 0.75 (control), a
non-inferiority margin of -0.10, and a one-sided significance level of
0.025:

``` r
library(exactnipower)

exact_ni_power(
  n1 = 20, n2 = 20,
  p1_true = 0.99, p2_true = 0.75,
  delta0 = -0.10, alpha = 0.025
)
#> [1] 0.9355401
```

### Power across sample sizes

You can use `mapply()` to compute power across a grid of scenarios:

``` r
library(ggplot2)

scenarios <- expand.grid(
  p_test = c(0.95, 0.99),
  p_ctrl = c(0.70, 0.75, 0.80),
  n_arm  = seq(5, 40, by = 5),
  delta  = c(0.05, 0.10, 0.15)
)

scenarios$exact_power <- mapply(function(p1, p2, n, d) {
  exact_ni_power(n1 = n, n2 = n, p1_true = p1, p2_true = p2, delta0 = -d)
}, scenarios$p_test, scenarios$p_ctrl, scenarios$n_arm, scenarios$delta)
```

``` r
ggplot(scenarios, aes(x = n_arm, y = exact_power, color = factor(delta * 100))) +
  geom_line() +
  geom_point(size = 1.5) +
  geom_hline(yintercept = 0.80, linetype = "dashed", color = "grey40") +
  facet_grid(
    rows = vars(paste0("p_ctrl = ", p_ctrl)),
    cols = vars(paste0("p_test = ", p_test))
  ) +
  scale_y_continuous(labels = scales::percent_format(), limits = c(0, 1)) +
  scale_color_brewer(palette = "Dark2") +
  labs(
    x       = "N per arm",
    y       = "Power",
    color   = "NI margin (%)",
    title   = "NI Power by Sample Size, Assumed Proportions, and Margin",
    caption = "Exact binomial enumeration. Farrington-Manning score statistic, one-sided \u03b1 = 0.025."
  ) +
  theme_bw()
```

<img src="man/figures/README-power-plot-1.png" alt="" width="100%" />
