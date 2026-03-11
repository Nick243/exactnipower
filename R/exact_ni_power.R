#' Exact Power for a Non-Inferiority Test of Two Proportions
#'
#' Computes exact power for a non-inferiority test comparing two independent
#' binomial proportions using the Farrington-Manning score statistic. Power is
#' calculated via full binomial enumeration over all possible `(x1, x2)`
#' outcomes, providing exact results without simulation or asymptotic
#' approximation.
#'
#' @details
#' The test evaluates the one-sided null hypothesis
#' \deqn{H_0: p_1 - p_2 \leq \delta_0}
#' against the alternative
#' \deqn{H_1: p_1 - p_2 > \delta_0}
#' where \eqn{p_1} is the test (treatment) proportion, \eqn{p_2} is the
#' control (reference) proportion, and \eqn{\delta_0} is the non-inferiority
#' margin (typically negative).
#'
#' The Farrington-Manning score statistic is computed for every possible pair
#' of outcomes `(x1, x2)` from `Binomial(n1, p1_true)` and
#' `Binomial(n2, p2_true)`. The exact power is the sum of the joint binomial
#' probabilities for all outcomes where the test statistic exceeds the critical
#' value `qnorm(1 - alpha)`.
#'
#' Boundary cells (where `x1` or `x2` equals 0 or the respective sample size)
#' are nudged by 0.0001 to avoid division by zero in the score equation. This
#' matches the default convention used in widely available sample size
#' software.
#'
#' @param n1 Integer. Sample size for group 1 (test/treatment).
#' @param n2 Integer. Sample size for group 2 (control/reference).
#' @param p1_true Numeric. True proportion for group 1 under the alternative
#'   hypothesis. Must be between 0 and 1 (exclusive).
#' @param p2_true Numeric. True proportion for group 2 under the alternative
#'   hypothesis. Must be between 0 and 1 (exclusive).
#' @param delta0 Numeric. The non-inferiority margin. For a standard
#'   non-inferiority test this is typically a negative value (e.g., `-0.10`).
#' @param alpha Numeric. One-sided significance level. Default is `0.025`.
#'
#' @return A numeric scalar representing the exact power (probability of
#'   rejecting \eqn{H_0} under the specified true proportions).
#'
#' @references
#' Farrington, C. P. and Manning, G. (1990). Test statistics and sample size
#' formulae for comparative binomial trials with null hypothesis of
#' non-zero risk difference or non-unity relative risk. *Statistics in
#' Medicine*, 9(12), 1447-1454.
#'
#' @examples
#' # Small sample example
#' exact_ni_power(
#'   n1 = 20, n2 = 20,
#'   p1_true = 0.99, p2_true = 0.75,
#'   delta0 = -0.10, alpha = 0.025
#' )
#'
#' # Larger sample size
#' exact_ni_power(
#'   n1 = 100, n2 = 100,
#'   p1_true = 0.99, p2_true = 0.75,
#'   delta0 = -0.10, alpha = 0.025
#' )
#'
#' @export
exact_ni_power <- function(n1, n2, p1_true, p2_true, delta0, alpha = 0.025) {

  # --- input validation ---
  if (!is.numeric(n1) || length(n1) != 1 || n1 < 1 || n1 != as.integer(n1))
    stop("`n1` must be a positive integer.", call. = FALSE)
  if (!is.numeric(n2) || length(n2) != 1 || n2 < 1 || n2 != as.integer(n2))
    stop("`n2` must be a positive integer.", call. = FALSE)
  if (!is.numeric(p1_true) || length(p1_true) != 1 || p1_true <= 0 || p1_true >= 1)
    stop("`p1_true` must be a single number in (0, 1).", call. = FALSE)
  if (!is.numeric(p2_true) || length(p2_true) != 1 || p2_true <= 0 || p2_true >= 1)
    stop("`p2_true` must be a single number in (0, 1).", call. = FALSE)
  if (!is.numeric(delta0) || length(delta0) != 1)
    stop("`delta0` must be a single numeric value.", call. = FALSE)
  if (!is.numeric(alpha) || length(alpha) != 1 || alpha <= 0 || alpha >= 1)
    stop("`alpha` must be a single number in (0, 1).", call. = FALSE)

  fm_stat <- function(x1, x2) {
    # Nudge boundary cells by 0.0001 to avoid division by zero at boundaries
    x1a <- x1
    x2a <- x2
    if (x1a == 0)  x1a <- 0.0001
    if (x1a == n1) x1a <- n1 - 0.0001
    if (x2a == 0)  x2a <- 0.0001
    if (x2a == n2) x2a <- n2 - 0.0001

    p1hat <- x1a / n1
    p2hat <- x2a / n2

    # Score equation under H0: p1 - p2 = delta0
    score <- function(p2) {
      p1 <- p2 + delta0
      if (p1 <= 0 || p1 >= 1 || p2 <= 0 || p2 >= 1) return(NA_real_)
      x1a / p1 - (n1 - x1a) / (1 - p1) + x2a / p2 - (n2 - x2a) / (1 - p2)
    }

    lo <- max(1e-9, -delta0 + 1e-9)
    hi <- min(1 - 1e-9, 1 - delta0 - 1e-9)

    p2tilde <- tryCatch(
      stats::uniroot(score, c(lo, hi))$root,
      error = function(e) NA_real_
    )
    if (is.na(p2tilde)) return(NA_real_)

    p1tilde <- p2tilde + delta0
    se <- sqrt(p1tilde * (1 - p1tilde) / n1 + p2tilde * (1 - p2tilde) / n2)
    (p1hat - p2hat - delta0) / se
  }

  crit  <- stats::qnorm(1 - alpha)
  power <- 0

  for (x1 in 0:n1) {
    for (x2 in 0:n2) {
      prob <- stats::dbinom(x1, n1, p1_true) * stats::dbinom(x2, n2, p2_true)
      z    <- fm_stat(x1, x2)
      if (!is.na(z) && z > crit) power <- power + prob
    }
  }

  power
}
