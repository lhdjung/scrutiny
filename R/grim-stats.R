#' Possible GRIM inconsistencies
#'
#' @description These functions quantify how informative a GRIM test is for a
#'   given sample size and number of decimal places:
#'
#'   - `grim_exp_incon()` returns the probability that a mean or percentage
#'   with `digits_x` random decimal digits is GRIM-inconsistent with `n`. It
#'   is the `exp_incon` column of [`grim_map()`].
#'   - `grim_total()` returns the number of such inconsistent values between
#'   two whole numbers, out of `10^digits_x` (`10^(digits_x + 2)` with
#'   `x_meaning = "percentage"`).
#'
#'   See `vignette("grim-in-depth")`, section *GRIM statistics*.
#'
#' @details `x`, `n`, `digits_x`, `items_averaged`, and `data_type` are
#'   recycled to a common length by the tidyverse rules: an argument has
#'   length 1 or the length of the longest.
#'
#' @param x Numeric. The mean or percentage. Only whether it is missing or
#'   infinite matters; the argument mirrors [`grim()`].
#' @param digits_x Integer. The number of decimal places in `x`, including
#'   trailing zeros. There is no default, since a numeric value does not
#'   keep them (`1.40` is `1.4`).
#' @param n Integer. The sample size.
#' @param items_averaged Integer. As in [`grim()`].
#' @param data_type String. As in [`grim()`]. No default. For `"continuous"`
#'   data, which GRIM can't find inconsistent, the result is 0, or `NA` where
#'   [`grim()`] is `NA`.
#' @param x_meaning String. `"mean"` (the default) or `"percentage"`, which
#'   adds 2 to the decimal count, as in [`grim()`].
#' @param rounding,threshold As in [`grim()`]. The count depends on the
#'   method; `"even"` counts a tie on either bound as consistent, as [`grim()`]
#'   does. [`grim_map()`] passes its own on.
#' @param digit_weights Numeric (length 10) or `NULL`, the default. Only in
#'   `grim_exp_incon()`. Relative probabilities of the final decimal digits 0
#'   to 9 in a random value, for when these are not equally likely. See
#'   *Final digits*.
#'
#' @section Final digits: By default, `grim_exp_incon()` assumes that every
#'   decimal digit of a random value is equally likely. People who make up
#'   numbers tend to prefer some final digits, such as 0 and 5, and avoid
#'   others, so this can over- or underestimate how often a made-up value would
#'   be inconsistent. `digit_weights` gives the final digit a distribution of
#'   its own: `digit_weights[1]` is the weight of 0, `digit_weights[10]` that of
#'   9. The weights are relative, so `c(2, rep(1, 9))` makes 0 twice as likely
#'   as each other digit. All other digits stay uniform. With a `digits_x` of 0
#'   for a mean, there are no decimal digits to weigh, and the weights have no
#'   effect.
#'
#'   The result is exact: for each final digit, the number of inconsistent
#'   values is counted with whole numbers, as for the default. This requires
#'   `n * items_averaged` and `10^digits_x` (`10^(digits_x + 2)` for
#'   percentages) to be far below 2^53, about 9e15, and is an error otherwise.
#'
#' @inheritParams grim
#'
#' @seealso [`grim()`] and [`grim_map()`]; [`grim_binomial()`], which also
#'   takes `digit_weights`.
#'
#' @return Double. For integer data, `grim_exp_incon()` and `grim_total()`
#'   return `NA` if `x` is missing or infinite, if `digits_x` is missing, or if
#'   `n` or `items_averaged` is missing or not a positive whole number. These
#'   include every case that [`grim()`] cannot decide, and some that it can: a
#'   mean may pass whatever `n` is, but how many fail depends on it. For
#'   continuous data, they return 0, or `NA` where [`grim()`] is `NA`. Under
#'   `data_type = NA`, they return `NA` unless the count is 0. A count above
#'   2^53, which only `digits_x` of 14 or more with `x_meaning = "percentage"`
#'   can reach, is the nearest number a double can hold.
#'
#' @references Brown, N. J. L., & Heathers, J. A. J. (2017). The GRIM Test: A
#'   Simple Technique Detects Numerous Anomalies in the Reporting of Results in
#'   Psychology. *Social Psychological and Personality Science*, 8(4), 363–369.
#'   https://journals.sagepub.com/doi/10.1177/1948550616673876
#'
#' @export
#'
#' @name grim-stats
#'
#' @examples
#' # Many value sets are inconsistent here:
#' grim_exp_incon(
#'   x = 83.29,
#'   n = 21,
#'   digits_x = 2,
#'   items_averaged = 1,
#'   data_type = "integer"
#' )
#' grim_total(
#'   x = 83.29,
#'   n = 21,
#'   digits_x = 2,
#'   items_averaged = 1,
#'   data_type = "integer"
#' )
#'
#' # None are in this case...
#' grim_exp_incon(
#'   x = 5.14,
#'   n = 120,
#'   digits_x = 2,
#'   items_averaged = 1,
#'   data_type = "integer"
#' )
#' grim_total(
#'   x = 5.14,
#'   n = 120,
#'   digits_x = 2,
#'   items_averaged = 1,
#'   data_type = "integer"
#' )
#'
#' # The possible means are multiples of 0.05 here, so values that never end
#' # in 0 or 5 are always inconsistent:
#' grim_exp_incon(
#'   x = 83.29,
#'   n = 20,
#'   digits_x = 2,
#'   items_averaged = 1,
#'   data_type = "integer",
#'   digit_weights = c(0, 1, 1, 1, 1, 0, 1, 1, 1, 1)
#' )
#'
#' # ...but most would be if `x` were a percentage:
#' grim_exp_incon(
#'   x = 5.14,
#'   n = 120,
#'   digits_x = 2,
#'   items_averaged = 1,
#'   data_type = "integer",
#'   x_meaning = "percentage"
#' )
#' grim_total(
#'   x = 5.14,
#'   n = 120,
#'   digits_x = 2,
#'   items_averaged = 1,
#'   data_type = "integer",
#'   x_meaning = "percentage"
#' )

# Relative ----------------------------------------------------------------

grim_exp_incon <- function(
  x,
  n,
  digits_x,
  items_averaged,
  data_type,
  x_meaning = c("mean", "percentage"),
  rounding = "up_or_down",
  threshold = 5,
  digit_weights = NULL,
  percent = deprecated()
) {
  if (lifecycle::is_present(percent)) {
    stop_percent("grim_exp_incon")
  }
  # R's own error would name an internal call:
  if (missing(x)) {
    abort_in_export("Need to specify {.arg x}.")
  }
  if (missing(n)) {
    abort_in_export("Need to specify {.arg n}.")
  }
  if (missing(digits_x)) {
    error_digits_missing(x)
  }
  digits_x <- round_whole(digits_x)
  x_meaning <- arg_match_in_export(x_meaning, X_MEANINGS)

  out <- grim_total(
    x = x,
    n = n,
    digits_x = digits_x,
    items_averaged = items_averaged,
    data_type = data_type,
    x_meaning = x_meaning,
    rounding = rounding,
    threshold = threshold
  )

  if (x_meaning == "percentage") {
    digits_x <- digits_x + 2L
  }

  # No inconsistent value is none of any number, even of an unknown one:
  exp_incon <- dplyr::if_else(out %in% 0, 0, out / 10^digits_x)

  if (is.null(digit_weights)) {
    return(exp_incon)
  }
  digit_weights <- check_digit_weights(digit_weights)

  # `grim_total()` checked and recycled these, but returned only the counts.
  # A rate of 0 or `NA` doesn't depend on the weights, and neither does a
  # whole number, which has no decimal digits:
  length_out <- length(exp_incon)
  n_means <-
    rep_len(round_whole(n), length_out) *
    rep_len(round_whole(items_averaged), length_out)
  digits_x <- rep_len(digits_x, length_out)
  weigh <- which(exp_incon > 0 & digits_x > 0)

  for (i in weigh) {
    consistent <- grim_consistent_by_digit(
      n_means[[i]],
      digits_x[[i]],
      rounding,
      threshold
    )
    # Each final digit ends `10^(digits_x - 1)` of the `10^digits_x` values:
    exp_incon[[i]] <- sum(
      digit_weights * (1 - consistent / 10^(digits_x[[i]] - 1))
    )
  }

  exp_incon
}


# The number of GRIM-consistent values among the `10^digits` values between two
# whole numbers, separately for each final digit 0 to 9. `n_means` is `n *
# items_averaged`, and `digits` is at least 1. The sum of the ten counts is
# `10^digits - grim_total(...)`.
#
# As in `grim_total()`, measure distances in steps of `1 / (n_means * 10^digits)`.
# The value `j / 10^digits` is consistent if some possible mean `s / n_means`
# lies in its rounding interval, i.e., if some whole number `t = s * 10^digits -
# j * n_means` lies in the interval of offsets, `[lower, upper] * n_means /
# denom` (with the ends included as the rounding method says). Every such `t` is
# congruent to `-j * n_means` modulo `10^digits`.
#
# Fix the final digit `r`, so that `j = r + 10 * k`. As `k` runs through its
# `10^(digits - 1)` values, `-j * n_means` modulo `10^digits` takes each value
# congruent to `-r * n_means` modulo `g = gcd(10 * n_means, 10^digits)` equally
# often, namely `g / 10` times. Such a value is consistent if the interval holds
# a `t` congruent to it. The whole numbers in the interval that are congruent to
# `-r * n_means` modulo `g` form a sequence with step `g`, and they fall on
# distinct values modulo `10^digits` unless there are more than `10^digits / g`
# of them. Hence the count for `r` is `g / 10` times the smaller of the two.
#
# This was checked against `grim()` on every value for all rounding methods,
# 1 to 3 decimal places, and many `n`.
grim_consistent_by_digit <- function(n_means, digits, rounding, threshold) {
  n_values <- 10^digits
  bounds <- rethrow_in_export(
    roundwork::bound_numerators(1, 0L, rounding, threshold, symmetric = FALSE)
  )
  denom <- bounds$denom

  # Every product below stays a whole number below 2^53, so it is exact:
  if (10 * n_means * denom >= 2^53 || n_values * denom >= 2^53) {
    abort_in_export(
      "`digit_weights` needs smaller numbers for an exact result.",
      "x" = "`n * items_averaged` is {n_means} and `digits_x` is \
      {digits} (including the 2 added for percentages).",
      "i" = "Both `10 * n * items_averaged` and `10^digits_x` must be well \
      below 2^53, about 9e15."
    )
  }

  offset_lower <- (bounds$lower - denom) * n_means
  offset_upper <- (bounds$upper - denom) * n_means
  divisor <- gcd(10 * n_means, n_values)
  step <- divisor * denom

  vapply(
    0:9,
    function(r) {
      residue <- (-r * n_means) %% divisor
      lower <- offset_lower - residue * denom
      upper <- offset_upper - residue * denom
      first <- if (bounds$incl_lower) {
        ceiling(lower / step)
      } else {
        floor(lower / step) + 1
      }
      last <- if (bounds$incl_upper) {
        floor(upper / step)
      } else {
        ceiling(upper / step) - 1
      }
      divisor / 10 * min(n_values / divisor, max(last - first + 1, 0))
    },
    numeric(1)
  )
}


# Weights of the final digits 0 to 9, scaled to sum to 1:
check_digit_weights <- function(digit_weights) {
  check_not_factor(digit_weights, "digit_weights")
  if (
    !is.numeric(digit_weights) ||
      length(digit_weights) != 10L ||
      anyNA(digit_weights) ||
      any(!is.finite(digit_weights)) ||
      any(digit_weights < 0) ||
      sum(digit_weights) <= 0
  ) {
    abort_in_export(
      "`digit_weights` must be 10 non-negative numbers, not all zero.",
      "x" = "It is {wrap_in_quotes_or_backticks(digit_weights)}.",
      "i" = "They are the weights of the final digits 0 to 9, in this order."
    )
  }
  digit_weights / sum(digit_weights)
}


# Absolute ----------------------------------------------------------------

#' @rdname grim-stats
#' @export
grim_total <- function(
  x,
  n,
  digits_x,
  items_averaged,
  data_type,
  x_meaning = c("mean", "percentage"),
  rounding = "up_or_down",
  threshold = 5,
  percent = deprecated()
) {
  if (lifecycle::is_present(percent)) {
    stop_percent("grim_total")
  }
  # R's own error would name an internal call:
  if (missing(x)) {
    abort_in_export("Need to specify {.arg x}.")
  }
  if (missing(n)) {
    abort_in_export("Need to specify {.arg n}.")
  }
  if (missing(digits_x)) {
    error_digits_missing(x)
  }

  if (missing(items_averaged)) {
    error_items_missing()
  }

  if (missing(data_type)) {
    error_data_type_missing()
  }

  # As in `grim()`; an empty argument would empty the result:
  for (name in c("x", "n", "digits_x", "items_averaged", "data_type")) {
    if (is.null(get(name))) {
      abort_in_export("{.arg {name}} must not be `NULL`.")
    }
  }

  check_rounding_args(rounding, threshold)

  # Tested as the whole numbers they are accepted as; see `round_whole()`:
  n <- round_whole(n)
  digits_x <- round_whole(digits_x)
  items_averaged <- round_whole(items_averaged)

  # As in `grim()`, a string is a mistake, but missing values are undecidable:
  x_meaning <- arg_match_in_export(x_meaning, X_MEANINGS)
  if (is.factor(data_type)) {
    error_data_type_factor()
  }
  data_type_bad <- data_type[
    !is.na(data_type) & !(is.character(data_type) & data_type %in% DATA_TYPES)
  ]
  if (length(data_type_bad) > 0L) {
    data_type <- data_type_bad[[1L]]
    arg_match_in_export(data_type, DATA_TYPES)
  }
  # A string `x` is how 0.6.1 took it:
  check_not_factor(x, "x")
  if (!is.numeric(x) && !all(is.na(x))) {
    stop_string_number(
      x,
      "x",
      name_last_export(),
      sys.frame(index_last_export())
    )
  }
  if (!is.numeric(n) && !all(is.na(n))) {
    check_type(n, c("double", "integer"))
  }
  if (!is.numeric(items_averaged) && !all(is.na(items_averaged))) {
    check_type(items_averaged, c("double", "integer"))
  }

  # As in `grim()`, which would reject a fractional `digits_x` or one outside
  # of 0 to 15:
  check_digits_whole(digits_x, "digits_x")
  if (any(digits_x < 0 | digits_x > 15, na.rm = TRUE)) {
    abort_in_export(
      "`digits_x` must be whole numbers from 0 to 15.",
      "x" = "It is {wrap_in_quotes_or_backticks(digits_x)}."
    )
  }

  if (x_meaning == "percentage") {
    digits_x <- digits_x + 2L
  }

  # Recycle as `grim()` does, so that a length mismatch is an error:
  vals <- list(
    x = x,
    n = n,
    digits_x = digits_x,
    items_averaged = items_averaged,
    data_type = data_type
  )
  length_out <- recycle_length_common(lengths(vals), names(vals))
  x <- rep_len(x, length_out)
  n <- rep_len(n, length_out)
  digits_x <- rep_len(digits_x, length_out)
  items_averaged <- rep_len(items_averaged, length_out)
  data_type <- rep_len(data_type, length_out)

  # Between two whole numbers, there are `10^digits_x` values that could be
  # reported, such as 0.00, 0.01, ..., 0.99 with two decimal places. The means
  # that the data can actually have are the multiples of
  # `1 / (n * items_averaged)`.
  n_values <- 10^digits_x
  n_means <- as.numeric(n) * as.numeric(items_averaged)

  # `NA` wherever `grim()` returns `NA`, so that the `exp_incon` column of
  # `grim_map()` never shows a number next to an `NA` verdict, and in some cases
  # that `grim()` decides, as with `x` missing: the count depends on it.
  decidable <- is_decidable_n_items(n, items_averaged) &
    is.finite(x) &
    is.finite(n_values)

  # From 2^52 on, `%%` below loses accuracy. No study has that many values, and
  # `grim()` refuses far smaller ones:
  too_large <- decidable & n_means >= 2^52
  if (any(too_large)) {
    abort_in_export(
      "`n` is too large for an exact count.",
      "x" = "`n * items_averaged` is about \
      {format(n_means[too_large][[1L]], digits = 4L)}, but the count is \
      exact only below 2^52, about 4.5e15."
    )
  }

  # A reported value is consistent if at least one possible mean lies inside its
  # rounding interval. With two decimal places and the default rounding, the
  # interval around 0.53 runs from 0.525 to 0.535. Testing each value in turn
  # would take too long with many decimal places, so the number of consistent
  # values is worked out directly.
  #
  # To do so, measure all distances in steps of `1 / (n_means * n_values)`.
  # Every reported value and every possible mean is then a whole number of steps
  # away from zero, so the distance between the two is a whole number of steps
  # as well. Those distances are all multiples of the greatest common divisor of
  # `n_means` and `n_values`, called `div_common` below. The reported values
  # fall into groups of `div_common` values each, and within a group they all
  # have the same distances to the possible means, up to whole units. For each
  # multiple of `div_common` that fits inside the rounding interval, one group
  # is consistent. The number of consistent values is therefore `div_common`
  # times the number of these multiples.
  #
  # The common divisor matters because of ties. With two decimal places and `n =
  # 40`, the possible means are 0.025, 0.050, 0.075, and so on, so every other
  # mean falls on a tie between two reported values. With `n = 30`, no mean
  # does. Under `"up_or_down"`, a mean on a tie is consistent with the values on
  # both sides of it, so `n = 40` has 60 consistent values, not the 40 that `n`
  # alone would suggest. The common divisor is what tells the two cases apart:
  # 20 for 40 and 100, but only 10 for 30 and 100.
  #
  # Base R has no greatest common divisor, so this is Euclid's algorithm,
  # vectorized. Undecidable cases start from 1 so that the loop still ends;
  # they are set to `NA` at the end. Its first step, `n_values %% n_means`, is
  # taken digit by digit: from `10^16` on, `n_values` is beyond 2^53, where a
  # double no longer holds every whole number.
  div_common <- dplyr::if_else(decidable, n_means, 1)
  digits_loop <- dplyr::if_else(decidable, digits_x, 0)
  div_main <- 1 %% div_common
  for (i in seq_len(max(digits_loop, 0))) {
    div_main <- dplyr::if_else(
      i <= digits_loop,
      (div_main * 10) %% div_common,
      div_main
    )
  }

  while (any(div_main > 0)) {
    unfinished <- div_main > 0
    remainder <- div_common[unfinished] %% div_main[unfinished]
    div_common[unfinished] <- div_main[unfinished]
    div_main[unfinished] <- remainder
  }

  # The rounding interval comes from `bound_numerators()`, which is also where
  # `grim()` gets it from. Only the number of decimal places should matter here,
  # not the reported value itself, so the value 1 with no decimal places stands
  # in for any value. Its bounds are 1 plus or minus some offset, stored as
  # numerators over `bounds$denom`. Subtracting `bounds$denom` leaves the
  # offsets. Multiplying them by `n_means` turns them into steps, and dividing
  # by `div_common` counts them in multiples of the divisor.
  bounds <- rethrow_in_export(
    roundwork::bound_numerators(1, 0L, rounding, threshold, symmetric = FALSE)
  )

  # The floor or ceiling of `offset * n_means / (bounds$denom * div_common)`.
  # Where the product passes 2^53, a double would round it, so those elements
  # are recomputed exactly:
  round_interval <- function(offset, up) {
    ratio <- offset * n_means / (bounds$denom * div_common)
    out <- if (up) ceiling(ratio) else floor(ratio)
    for (i in which(decidable & abs(offset) * n_means >= 2^53)) {
      exact <- floor_product_ratio(
        abs(offset),
        n_means[[i]],
        bounds$denom * div_common[[i]]
      )
      floor_abs <- exact$floor
      ceiling_abs <- exact$floor + !exact$exact
      out[[i]] <- if (offset >= 0) {
        if (up) ceiling_abs else floor_abs
      } else {
        if (up) -floor_abs else -ceiling_abs
      }
    }
    out
  }

  offset_lower <- bounds$lower - bounds$denom
  offset_upper <- bounds$upper - bounds$denom

  # Some rounding methods include an end of their interval and others don't, so
  # the first and last multiples inside it depend on the method.
  multiple_first <- if (bounds$incl_lower) {
    round_interval(offset_lower, up = TRUE)
  } else {
    round_interval(offset_lower, up = FALSE) + 1
  }

  multiple_last <- if (bounds$incl_upper) {
    round_interval(offset_upper, up = FALSE)
  } else {
    round_interval(offset_upper, up = TRUE) - 1
  }

  n_multiples <- pmax(multiple_last - multiple_first + 1, 0)

  # A double, not an integer: from `digits_x = 10` on (8 for percentages), the
  # count can exceed `.Machine$integer.max`, and the type should not depend on
  # the values. Doubles are exact for whole numbers up to 2^53; a
  # count beyond is the nearest double, as documented.
  #
  # If the possible means lie closer together than the rounding interval is
  # wide, every reported value is consistent. The subtraction then gives a
  # negative number, which `pmax()` turns into 0.
  n_incon <- pmax(
    n_values - div_common * n_multiples,
    0
  )

  n_incon[!decidable] <- NA_real_

  # Continuous data can have any mean, unless they are no data at all, and a
  # missing `data_type` might be continuous; see `test_data_type()`:
  is_continuous <- data_type %in% "continuous"
  n_incon[is_continuous] <- 0
  n_incon[
    is_continuous &
      (!is_decidable_continuous(n, items_averaged) | is.infinite(x))
  ] <- NA_real_
  n_incon[is.na(data_type) & !n_incon %in% 0] <- NA_real_
  n_incon
}


#' Deprecated name of `grim_exp_incon()`
#'
#' @description `r lifecycle::badge("deprecated")`
#'
#'   `grim_probability()` was renamed to [`grim_exp_incon()`] in scrutiny
#'   1.0.0, which also requires `digits_x` and `data_type`, takes
#'   `items_averaged` instead of `items` and `x_meaning` instead of `percent`,
#'   and has a `rounding` argument.
#'
#' @param ... Passed on to [`grim_exp_incon()`].
#'
#' @keywords internal
#' @export

grim_probability <- function(...) {
  lifecycle::deprecate_warn("1.0.0", "grim_probability()", "grim_exp_incon()")
  grim_exp_incon(...)
}
