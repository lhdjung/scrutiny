#' Poisson binomial test for the rate of GRIM consistency
#'
#' @description `r lifecycle::badge("experimental")`
#'
#'   Given the output of [`grim_map()`], `grim_binomial()` tests whether the
#'   rate of GRIM-consistent value sets is above what random decimal digits
#'   would produce. This approach has not been tested extensively; use it with
#'   care.
#'
#' @param data Data frame returned by [`grim_map()`]. The output of
#'   [`grim_map_seq()`] or [`grim_map_total_n()`] is rejected: its rows are
#'   hypothetical value sets, not reported ones.
#' @param alternative String (length 1). One of `"greater"` (the default),
#'   `"less"`, and `"two.sided"`.
#' @param alpha Numeric (length 1). Significance level of the test. The
#'   interval around `estimate` has a confidence level of `1 - alpha`. Default
#'   is `0.05`.
#' @param digit_weights Numeric (length 10) or `NULL`, the default. Relative
#'   probabilities of the final decimal digits 0 to 9 under the null
#'   hypothesis, as in [`grim_exp_incon()`]. By default, they are equally
#'   likely.
#'
#' @details Under the null hypothesis, the decimal digits of each mean are
#'   random, so its probability of consistency is `1 - exp_incon`, with
#'   `exp_incon` from [`grim_exp_incon()`]. Since this differs between value
#'   sets, the test uses the Poisson binomial distribution rather than averaging
#'   the probabilities. Value sets whose `consistency` or `exp_incon` is `NA`
#'   are left out; `exp_incon` can be `NA` even where the value set has a
#'   definite result (see [`grim_exp_incon()`]). Uninformative value sets, whose
#'   `exp_incon` is 0, are left out as well: GRIM can't find them inconsistent,
#'   so they say nothing about the digits, but would raise `estimate`.
#'
#'   With `digit_weights`, the null hypothesis is that the final digits follow
#'   these weights instead, and the other decimal digits are random. Each
#'   probability is then recomputed by [`grim_exp_incon()`] from the columns of
#'   `data` and the settings of the [`grim_map()`] call, such as `rounding`. The
#'   `exp_incon` column then only tells which value sets are uninformative. Trying several weights shows whether a
#'   result depends on digit preferences, such as heaping on 0 and 5.
#'
#'   The two-sided p-value is twice the smaller one-sided one, capped at 1.
#'
#'   Correct value sets are always consistent, so a collection of them should
#'   be more consistent than random digits even if some are wrong. There is no
#'   corresponding reason to expect fewer consistent sets than random, hence
#'   the one-sided default.
#'
#'   The confidence interval is the exact Clopper-Pearson interval for the
#'   consistency rate, as in [`stats::binom.test()`], with the same
#'   `alternative` as the test.
#'   It treats the value sets as sharing one probability, so it is an interval
#'   for their average. Compare it to the mean of `1 - exp_incon` over the same
#'   value sets.
#'
#' @returns Tibble with the columns `estimate` (observed consistency rate),
#'   `statistic` (number of consistent cases), `p.value`, `parameter` (number of
#'   cases tested), `conf.low`, `conf.high`, `conf.level` (`1 - alpha`), `method`, and
#'   `alternative`.
#'
#' @export
#'
#' @examples
#' pigs1 |>
#'   grim_map(digits_x = 2, items_averaged = 1, data_type = "integer") |>
#'   grim_binomial()
#'
#' # If made-up means ended in 0 or 5 three times as often as in other digits:
#' pigs1 |>
#'   grim_map(digits_x = 2, items_averaged = 1, data_type = "integer") |>
#'   grim_binomial(digit_weights = c(3, 1, 1, 1, 1, 3, 1, 1, 1, 1))

grim_binomial <- function(
  data,
  alternative = c("greater", "less", "two.sided"),
  alpha = 0.05,
  digit_weights = NULL
) {
  alternative <- rlang::arg_match(alternative)

  check_grim_map_basic(data)

  check_cols_needed(
    data,
    c("consistency", "exp_incon"),
    "i" = "`grim_map()` output has them."
  )

  check_alpha(alpha)
  conf_level <- 1 - alpha

  # An uninformative value set can't be inconsistent, whatever its decimal digits
  # are. This is read before `digit_weights` changes the probabilities: a value
  # set that can't be inconsistent under the weights alone, but is, is strong
  # evidence against these weights, so it must stay in:
  informative <- data$exp_incon > 0

  # The probabilities under the weights, with the settings `grim_map()` used:
  if (!is.null(digit_weights)) {
    check_cols_needed(
      data,
      c("x", "n", "digits_x", "items_averaged", "data_type"),
      "i" = "`grim_map()` output has them."
    )
    # Defaults in place of lost settings could silently test under the wrong
    # rounding, so this is an error, as in `explain_map()`:
    args <- scrutiny_args(data)
    if (is.null(args)) {
      abort_in_export(
        "`data` has lost the settings of the `grim_map()` call.",
        "x" = "`digit_weights` needs them, such as `rounding`, to recompute \
        the probabilities.",
        "i" = "Some dplyr verbs, such as `summarise()`, drop them. Call \
        `grim_binomial()` on the output of `grim_map()` directly, or after \
        verbs like `filter()`, `slice()`, and `arrange()`."
      )
    }
    data$exp_incon <- grim_exp_incon(
      x = data$x,
      n = data$n,
      digits_x = data$digits_x,
      items_averaged = data$items_averaged,
      data_type = data$data_type,
      x_meaning = args$x_meaning,
      rounding = args$rounding,
      threshold = args$threshold,
      digit_weights = digit_weights
    )
  }

  # An undecidable value set has neither a verdict nor a probability, so it is
  # left out on both sides; an `NA` probability would make the p-value `NA`.
  # An uninformative one is a certain success, which would leave the p-value
  # unchanged but raise the estimate and its interval:
  data <- data[
    which(informative & !is.na(data$consistency) & !is.na(data$exp_incon)),
  ]

  n_consistent <- sum(data$consistency)
  n_cases <- nrow(data)

  if (n_cases == 0L) {
    abort_in_export(
      "No value sets to test.",
      "x" = "`data` has no rows with a GRIM result and a positive `exp_incon`.",
      "i" = "Rows whose `consistency` or `exp_incon` is `NA` are left out, and \
      so are uninformative ones, whose `exp_incon` is 0."
    )
  }

  # Per-row probability of consistency under the null (random decimal digits)
  pp <- 1 - data$exp_incon

  p.value <- poibin_p_values(pp, alternative)[[n_consistent + 1L]]

  conf_int <- stats::binom.test(
    n_consistent,
    n_cases,
    alternative = alternative,
    conf.level = conf_level
  )$conf.int

  tibble::tibble(
    estimate = n_consistent / n_cases,
    statistic = n_consistent,
    p.value = p.value,
    parameter = n_cases,
    conf.low = conf_int[1L],
    conf.high = conf_int[2L],
    conf.level = conf_level,
    method = "Poisson binomial test",
    alternative = alternative
  )
}


#' Power of the GRIM binomial test
#'
#' @description `r lifecycle::badge("experimental")`
#'
#'   `grim_binomial_power()` computes the statistical power of
#'   [`grim_binomial()`] for given parameters, to judge whether the test is
#'   informative for a data set before interpreting its p-value. Like the test
#'   itself, it has not been tested extensively.
#'
#' @param p0 Numeric. Null probability of GRIM consistency per value set, i.e.,
#'   `1 - grim_exp_incon(...)`. Either one value per value set, or a single
#'   value shared by all, in which case `k` is required. Leave out uninformative
#'   value sets, whose null probability is 1, as [`grim_binomial()`] does.
#' @param p1 Numeric (length 1). Probability of consistency under the
#'   alternative, shared by all value sets.
#' @param k Numeric (length 1). Number of value sets. Required if `p0` has
#'   length 1; otherwise ignored in favor of `length(p0)`.
#' @param alternative String (length 1). One of `"greater"` (the default),
#'   `"less"`, and `"two.sided"`.
#' @param alpha Numeric (length 1). Significance level. Default is `0.05`.
#'
#' @returns Numeric (length 1). The probability of rejecting the null
#'   hypothesis when the alternative is true.
#'
#' @export
#'
#' @examples
#' # 10 means with a null probability of 0.5 each, 90% truly consistent:
#' grim_binomial_power(p0 = 0.50, p1 = 0.9, k = 10)
#'
#' # The same with 30 means:
#' grim_binomial_power(p0 = 0.50, p1 = 0.9, k = 30)
#'
#' # One null probability per value set:
#' grim_binomial_power(p0 = c(0.5, 0.7, 0.8, 0.9, 0.6, 0.5, 0.4), p1 = 0.9)

grim_binomial_power <- function(
  p0,
  p1,
  k = NULL,
  alternative = c("greater", "less", "two.sided"),
  alpha = 0.05
) {
  alternative <- rlang::arg_match(alternative)

  if (length(p0) != 1L) {
    k <- length(p0)
  } else if (is.null(k)) {
    abort_in_export("`k` is required when `p0` is length 1.")
  }

  if (length(p0) == 0L) {
    abort_in_export(
      "There must be at least one value set.",
      "x" = "`p0` has length 0."
    )
  }
  check_not_factor(k, "k")
  if (
    length(k) != 1L ||
      !is.numeric(k) ||
      !is.finite(k) ||
      k < 1 ||
      !is_whole_number(k)
  ) {
    abort_in_export(
      "`k` must be a single whole number of at least 1.",
      "x" = "It is {wrap_in_quotes_or_backticks(k)}.",
      "i" = "It is the number of value sets."
    )
  }
  # `rep()` and `0:k` would truncate a near-whole `k` like `100 * 0.29`, but
  # `dbinom()` rounds it, so the two would count different numbers of trials:
  k <- round_whole(k)

  # A probability outside of 0 and 1 would give `NaN`, an error, or a power of 1:
  check_probability <- function(p, name) {
    if (is.data.frame(p)) {
      abort_in_export(
        "`{name}` must be a vector of probabilities, not a data frame.",
        "i" = "For `grim_map()` output, pass `1 - data$exp_incon`."
      )
    }
    check_not_factor(p, name)
    if (!is.numeric(p) || anyNA(p) || any(p < 0 | p > 1)) {
      abort_in_export(
        "`{name}` must be between 0 and 1.",
        "x" = "It is {wrap_in_quotes_or_backticks(p)}."
      )
    }
  }
  check_probability(p0, "p0")
  check_probability(p1, "p1")
  check_length(p1, 1L)
  check_alpha(alpha)

  if (length(p0) == 1L) {
    p0 <- rep(p0, k)
  }

  x <- 0:k

  # Probability of each outcome under H1. This uses the standard binomial model
  # because `p1` is shared across all rows.
  pmf_alt <- stats::dbinom(x, size = k, prob = p1)

  # Under H0, the Poisson binomial, since `p0` may differ by row:
  p_values_all <- poibin_p_values(p0, alternative)

  # Does this outcome fall into the rejection region? A p-value that equals
  # `alpha` exactly may come out a hair above it, so the comparison allows for
  # that, with the relative tolerance that `stats::binom.test()` allows when it
  # compares probabilities:
  is_in_rejection <- p_values_all <= alpha * (1 + 1e-7)

  # Power = total probability (under H1) of outcomes that reject H0
  sum(pmf_alt[is_in_rejection])
}


# The p-values of every possible number of successes, from 0 to `length(p)`,
# among independent trials with success probabilities `p`: the Poisson binomial
# distribution. Its probabilities are built by adding one trial at a time, and
# each tail is summed from its far end. Both tails therefore keep their
# precision far below `1e-16`, where `1 - poibin::ppoibin()` would be 0, and a
# stronger result can't get a larger p-value.
poibin_p_values <- function(p, alternative) {
  if (length(p) > 0L && all(p == p[[1L]])) {
    # Equal probabilities make it a plain binomial, which `pbinom()` gives
    # precisely in both tails, in linear time: the loop below is quadratic,
    # and took a second for 10,000 trials. `P(X <= x)` and `P(X >= x)`:
    trials <- length(p)
    p_lower <- stats::pbinom(0:trials, trials, p[[1L]])
    p_upper <- stats::pbinom(
      -1:(trials - 1L),
      trials,
      p[[1L]],
      lower.tail = FALSE
    )
  } else {
    # The probability of each count of successes, one trial at a time. The
    # vector is allocated once: growing it with `c()` copied it at every step,
    # which took some 20 seconds for 8,000 trials.
    pmf <- numeric(length(p) + 1L)
    pmf[1L] <- 1
    for (i in seq_along(p)) {
      p_trial <- p[[i]]
      index <- seq_len(i)
      pmf[index + 1L] <- pmf[index + 1L] * (1 - p_trial) + pmf[index] * p_trial
      pmf[1L] <- pmf[1L] * (1 - p_trial)
    }

    # `P(X <= x)` and `P(X >= x)` for each `x`:
    p_lower <- pmin(cumsum(pmf), 1)
    p_upper <- pmin(rev(cumsum(rev(pmf))), 1)
  }

  switch(
    alternative,
    greater = p_upper,
    less = p_lower,
    two.sided = pmin(1, 2 * pmin(p_upper, p_lower))
  )
}


# For both functions above. A level of 0 or 1 rejects nothing or everything:
check_alpha <- function(alpha) {
  check_not_factor(alpha, "alpha")
  if (
    !is.numeric(alpha) ||
      length(alpha) != 1L ||
      is.na(alpha) ||
      alpha <= 0 ||
      alpha >= 1
  ) {
    abort_in_export(
      "`alpha` must be a single number between 0 and 1, exclusive.",
      "x" = "It is {wrap_in_quotes_or_backticks(alpha)}."
    )
  }
}
