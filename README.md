# mynpdt

An R package with some basic nonparametric tests and decision-theory
criteria. Made as a learning project while studying nonparametric
statistics and decision theory.

## Installation

```r
# install.packages("remotes")
remotes::install_github("shreya12836/mynpdt")
```

## Functions

Nonparametric tests:

- `sign_test(x, m0)` - one-sample sign test
- `wilcoxon_test(x, mu)` - one-sample Wilcoxon signed-rank test

Decision rules for a payoff matrix (rows = actions, cols = states):

- `maximin_decision(M)` - best worst case
- `maximax_decision(M)` - best best case
- `laplace_decision(M)` - best average payoff
- `hurwicz_decision(M, alpha)` - weighted best/worst case
- `minimax_regret_decision(M)` - minimum of maximum regret

## Example

```r
library(mynpdt)

sign_test(c(3, 5, 2, 8, 1, 6), m0 = 4)
wilcoxon_test(c(2.1, 3.4, 1.2, 5.6), mu = 2)

mat <- matrix(c(4,2,1,3,5,2), nrow = 2)
maximin_decision(mat)
maximax_decision(mat)
laplace_decision(mat)
hurwicz_decision(mat, alpha = 0.6)
minimax_regret_decision(mat)
```

## License

MIT
