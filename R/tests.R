#' @importFrom stats pbinom wilcox.test
NULL

#' Sign Test
#'
#' Performs a one-sample sign test
#'
#' @param x A numeric vector of observations
#' @param m0 Hypothesized median (default = 0)
#' @return A list with test statistic and p-value
#' @export
#' @examples
#' sign_test(c(3, 5, 2, 8, 1, 6), m0 = 4)
sign_test <- function(x, m0 = 0) {
  pos <- sum(x > m0)
  neg <- sum(x < m0)
  n   <- pos + neg
  p_value <- 2 * min(pbinom(pos, n, 0.5), pbinom(neg, n, 0.5))
  list(positives = pos, negatives = neg, n = n, p_value = p_value)
}

#' Maximin Decision Rule
#'
#' Selects the best action using maximin criterion
#'
#' @param payoff_matrix A numeric matrix (rows = actions, cols = states)
#' @return Best action index under maximin criterion
#' @export
#' @examples
#' mat <- matrix(c(4,2,1,3,5,2), nrow=2)
#' maximin_decision(mat)
maximin_decision <- function(payoff_matrix) {
  row_mins <- apply(payoff_matrix, 1, min)
  best_action <- which.max(row_mins)
  list(row_minimums = row_mins, best_action = best_action)
}

#' Maximax Decision Rule
#'
#' Selects the best action using maximax criterion
#'
#' @param payoff_matrix A numeric matrix (rows = actions, cols = states)
#' @return Best action index under maximax criterion
#' @export
#' @examples
#' mat <- matrix(c(4,2,1,3,5,2), nrow=2)
#' maximax_decision(mat)
maximax_decision <- function(payoff_matrix) {
  row_maxs <- apply(payoff_matrix, 1, max)
  best_action <- which.max(row_maxs)
  list(row_maximums = row_maxs, best_action = best_action)
}

#' Laplace Decision Criterion
#'
#' Selects best action assuming equal probability for all states
#'
#' @param payoff_matrix A numeric matrix (rows = actions, cols = states)
#' @return Best action index under Laplace criterion
#' @export
#' @examples
#' mat <- matrix(c(4,2,1,3,5,2), nrow=2)
#' laplace_decision(mat)
laplace_decision <- function(payoff_matrix) {
  row_means <- apply(payoff_matrix, 1, mean)
  best_action <- which.max(row_means)
  list(row_means = row_means, best_action = best_action)
}

#' Hurwicz Decision Criterion
#'
#' Selects best action using Hurwicz optimism-pessimism index
#'
#' @param payoff_matrix A numeric matrix (rows = actions, cols = states)
#' @param alpha Optimism coefficient between 0 and 1 (default = 0.5)
#' @return Best action index under Hurwicz criterion
#' @export
#' @examples
#' mat <- matrix(c(4,2,1,3,5,2), nrow=2)
#' hurwicz_decision(mat, alpha = 0.6)
hurwicz_decision <- function(payoff_matrix, alpha = 0.5) {
  scores <- apply(payoff_matrix, 1, function(row) {
    alpha * max(row) + (1 - alpha) * min(row)
  })
  best_action <- which.max(scores)
  list(hurwicz_scores = scores, best_action = best_action)
}

#' Minimax Regret Decision Rule
#'
#' Selects the best action using minimax regret criterion
#'
#' @param payoff_matrix A numeric matrix (rows = actions, cols = states)
#' @return Best action index under minimax regret criterion
#' @export
#' @examples
#' mat <- matrix(c(4,2,1,3,5,2), nrow=2)
#' minimax_regret_decision(mat)
minimax_regret_decision <- function(payoff_matrix) {
  col_max <- apply(payoff_matrix, 2, max)
  regret <- t(col_max - t(payoff_matrix))
  max_regret <- apply(regret, 1, max)
  best_action <- which.min(max_regret)
  list(regret_matrix = regret, max_regret = max_regret, best_action = best_action)
}

#' Wilcoxon Signed Rank Test
#'
#' Performs Wilcoxon signed rank test for one sample
#'
#' @param x Numeric vector
#' @param mu Hypothesized median (default = 0)
#' @return Result of wilcox.test
#' @export
#' @examples
#' wilcoxon_test(c(2.1, 3.4, 1.2, 5.6), mu = 2)
wilcoxon_test <- function(x, mu = 0) {
  wilcox.test(x, mu = mu, exact = FALSE)
}
