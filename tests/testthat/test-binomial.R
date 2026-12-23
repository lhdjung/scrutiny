test_that("`grim_binomial()` leaves undecidable cases out", {
  # A row with an `NA` verdict has an `NA` probability, and one such row used
  # to make the p-value `NA` for the whole table:
  df <- tibble::tibble(x = c(5.19, 5.19, 5.20), n = c(28L, NA, 30L))
  out_all       <- df        |> grim_map(digits_x = 2, items_averaged = 1, data_type = "integer") |> grim_binomial()
  out_decidable <- df[-2L, ] |> grim_map(digits_x = 2, items_averaged = 1, data_type = "integer") |> grim_binomial()
  out_all |> expect_equal(out_decidable)
  out_all$parameter |> expect_equal(2L)
})


# No probabilities are left once every row is undecidable.
test_that("the binomial functions reject empty input instead of crashing", {
  tibble::tibble(x = c(1.23, 1.24), n = c(NA, NA)) |>
    grim_map(digits_x = 2, items_averaged = 1, data_type = "integer") |>
    grim_binomial() |>
    expect_error("No value sets to test")
  0.5 |>
    grim_binomial_power(0.9, k = 0) |>
    expect_error("at least 1")
  numeric(0) |>
    grim_binomial_power(0.9) |>
    expect_error("at least one value set")
})


test_that("`grim_binomial()` returns the exact interval, one-sided like the test", {
  data <- pigs1 |> grim_map(digits_x = 2, items_averaged = 1, data_type = "integer")
  k <- sum(data$consistency)
  n <- nrow(data)
  for (alternative in c("greater", "less", "two.sided")) {
    out      <- data |> grim_binomial(alternative = alternative, alpha = 0.1)
    expected <- k    |> stats::binom.test(n, alternative = alternative, conf.level = 0.9)
    c(out$conf.low, out$conf.high) |> expect_equal(as.numeric(expected$conf.int))
  }
  data |> grim_binomial()                     |> getElement("conf.high") |> expect_equal(1)
  data |> grim_binomial(alternative = "less") |> getElement("conf.low")  |> expect_equal(0)
  data |> grim_binomial(alpha = 0)            |> expect_error("between 0 and 1")
  data |> grim_binomial(alpha = c(0.1, 0.05)) |> expect_error("between 0 and 1")
  data |> grim_binomial(alpha = NULL)         |> expect_error("It is `NULL`", fixed = TRUE)
})


test_that("`grim_binomial_power()` checks its probabilities and `k`", {
  # These used to give `NaN`, an error, or a power of 1:
  0.5 |> grim_binomial_power(1.5, k = 3)            |> expect_error("`p1` must be between 0 and 1")
  1.5 |> grim_binomial_power(0.9, k = 3)            |> expect_error("`p0` must be between 0 and 1")
  0.5 |> grim_binomial_power(0.9, k = 3, alpha = 5) |> expect_error("`alpha` must be a single number between 0 and 1")
  # 0 and 1 are no levels either, as in `grim_binomial()`:
  0.5 |> grim_binomial_power(0.9, k = 3, alpha = 0) |> expect_error("`alpha` must be a single number between 0 and 1")
  0.5 |> grim_binomial_power(0.9, k = 3, alpha = 1) |> expect_error("`alpha` must be a single number between 0 and 1")
  0.5 |> grim_binomial_power(0.9, k = 3, alpha = c(0.1, 0.05)) |> expect_error("`alpha` must be a single number between 0 and 1")
  pigs1 |> grim_map(digits_x = 2, items_averaged = 1, data_type = "integer") |> grim_binomial_power(0.9, k = 3) |> expect_error("1 - data$exp_incon", fixed = TRUE)
  0.5 |> grim_binomial_power(0.9, k = 2.5)          |> expect_error("whole number")
  0.5 |> grim_binomial_power(0.9, k = "10")         |> expect_error("whole number")
  0.5 |> grim_binomial_power(0.9, k = Inf)          |> expect_error("whole number")
  0.5 |> grim_binomial_power(0.9, k = c(3, 4))      |> expect_error("single whole number")
  # The error names the function that was called, not an internal helper:
  1.5 |> grim_binomial_power(0.9, k = 3)            |> expect_error(class = "rlang_error") |> conditionCall() |> deparse() |> expect_match("^grim_binomial_power")
})


test_that("p-values agree with the exact binomial and keep their precision", {
  # Every row consistent with a null probability of 0.5, so `P(X >= k) = 0.5^k`:
  for (k in c(10L, 60L, 100L)) {
    tibble::tibble(x = rep(5.18, k), n = 50) |> grim_map(digits_x = 2, items_averaged = 1, data_type = "integer") |> grim_binomial() |> _$p.value |> expect_equal(0.5^k)
  }
  # Unequal probabilities, against every one of the 2^10 outcomes:
  set.seed(42)
  p <- runif(10L, 0.1, 0.9)
  outcomes <- rep(list(0:1), 10L) |> expand.grid() |> as.matrix()
  prob_outcome <- outcomes |> apply(1L, function(o) prod(dplyr::if_else(o == 1L, p, 1 - p)))
  pmf_brute <- outcomes |> rowSums() |> factor(levels = 0:10) |> split(x = prob_outcome) |> vapply(sum, numeric(1L))
  p |> poibin_p_values("less")    |> expect_equal(unname(cumsum(pmf_brute)))
  p |> poibin_p_values("greater") |> expect_equal(unname(rev(cumsum(rev(pmf_brute)))))
  rep(0.3, 20L) |> poibin_p_values("less")    |> expect_equal(pbinom(0:20, 20, 0.3))
  rep(0.3, 20L) |> poibin_p_values("greater") |> expect_equal(pbinom(-1:19, 20, 0.3, lower.tail = FALSE))
})

test_that("a near-whole `k` counts as the whole number it is shown as", {
  # `rep()` and `0:k` truncated it to 28 trials, `dbinom()` rounded it to 29:
  0.5 |> grim_binomial_power(0.9, k = 100 * 0.29) |> expect_equal(grim_binomial_power(0.5, 0.9, k = 29))
  0.5 |> grim_binomial_power(0.9, k = 10 - 1e-9)  |> expect_equal(grim_binomial_power(0.5, 0.9, k = 10))
})

test_that("a p-value equal to `alpha` rejects in `grim_binomial_power()`", {
  for (k in c(2L, 5L, 6L, 8L, 9L)) {
    0.5 |> grim_binomial_power(1, k = k, alpha = 0.5^k) |> expect_equal(1)
  }
})


test_that("`grim_binomial()` rejects sequence and total-n output", {
  # Their rows are hypothetical value sets, inconsistent by construction, so a
  # p-value over them used to be returned without a word:
  pigs1 |> grim_map_seq(digits_x = 2, items_averaged = 1, data_type = "integer") |> grim_binomial() |> expect_error("hypothetical")
  tibble::tibble(x1 = 4.71, x2 = 5.3, n = 40) |>
    grim_map_total_n(digits_x = c(2, 1), items_averaged = 1, data_type = "integer") |>
    grim_binomial() |>
    expect_error("hypothetical")
  pigs1 |> grim_binomial() |> expect_error("output of `grim_map()`", fixed = TRUE)
})


test_that("`grim_binomial()` names the class of other mapper output", {
  pigs5 |> grimmer_map(digits_x = 2, digits_sd = 2, items_averaged = 1, data_type = "integer") |> grim_binomial() |> expect_error("scrutiny_grimmer_map")
})

test_that("`poibin_p_values()` matches a direct convolution", {
  set.seed(1)
  p <- runif(40)
  pmf <- 1
  for (p_trial in p) pmf <- c(pmf * (1 - p_trial), 0) + c(0, pmf * p_trial)
  poibin_p_values(p, "less") |> expect_equal(pmin(cumsum(pmf), 1))
  poibin_p_values(p, "greater") |> expect_equal(pmin(rev(cumsum(rev(pmf))), 1))
})

test_that("a shared `p0` is a plain binomial, in linear time", {
  # The Poisson binomial loop did not finish in 280 s:
  0.5 |> grim_binomial_power(0.9, k = 1e6) |> expect_equal(1)
  # The same as with a hair of difference between the trials, which takes the loop:
  p <- rep(0.3, 50L)
  p_loop <- p + c(1e-15, rep(0, 49L))
  for (alternative in c("greater", "less", "two.sided")) {
    p |> poibin_p_values(alternative) |> expect_equal(poibin_p_values(p_loop, alternative))
  }
})


test_that("a definite result with `NA` `exp_incon` is left out, as documented", {
  data <- tibble::tibble(x = c(1.23, 4.56, 7.89), n = c(7, 40, 40)) |> grim_map(digits_x = c(NA, 2, 2), items_averaged = 1, data_type = "integer")
  data$consistency[1L] |> expect_false()
  data |> grim_binomial() |> getElement("parameter") |> expect_equal(2L, ignore_attr = TRUE)
})


test_that("`grim_binomial()` leaves uninformative value sets out", {
  data <- tibble::tibble(x = c(5.19, 5.18, 4.31, 3.27), n = c(28, 28, 400, 650)) |> grim_map(digits_x = 2, items_averaged = 1, data_type = "integer")
  weights <- c(3, 1, 1, 1, 1, 3, 1, 1, 1, 1)
  for (alternative in c("greater", "less", "two.sided")) {
    data |> grim_binomial(alternative = alternative)                          |> expect_equal(grim_binomial(data[1:2, ], alternative = alternative))
    data |> grim_binomial(alternative = alternative, digit_weights = weights) |> expect_equal(grim_binomial(data[1:2, ], alternative = alternative, digit_weights = weights))
  }
  data[3:4, ] |> grim_binomial() |> expect_error("uninformative")
  # Means of 20 whole numbers only end in 0 or 5. If all made-up means did, none
  # would be inconsistent, but this one is, so it must stay in:
  one <- tibble::tibble(x = 83.29, n = 20) |> grim_map(digits_x = 2, items_averaged = 1, data_type = "integer")
  out <- one |> grim_binomial(alternative = "less", digit_weights = c(1, 0, 0, 0, 0, 1, 0, 0, 0, 0))
  out$parameter |> expect_equal(1L)
  out$p.value   |> expect_equal(0)
})


test_that("`grim_binomial()` recomputes the probabilities under `digit_weights`", {
  data <- pigs1 |> grim_map(digits_x = 2, items_averaged = 1, data_type = "integer", rounding = "up")
  # Equal weights are the default:
  data |> grim_binomial(digit_weights = rep(1, 10)) |> expect_equal(grim_binomial(data))
  # Otherwise, the p-value is that of the reweighted probabilities, under the
  # `rounding` of the `grim_map()` call:
  weights <- c(3, 1, 1, 1, 1, 3, 1, 1, 1, 1)
  reweighted <- data
  reweighted$exp_incon <- grim_exp_incon(data$x, data$n, 2, 1, "integer", rounding = "up", digit_weights = weights)
  data |> grim_binomial(digit_weights = weights) |> expect_equal(grim_binomial(reweighted))
  identical(reweighted$exp_incon, data$exp_incon) |> expect_false()
  data |> grim_binomial(digit_weights = 1:9) |> expect_error("10 non-negative numbers")
  # Without the settings, the probabilities can't be recomputed:
  attr(data, "scrutiny") <- NULL
  data |> grim_binomial(digit_weights = weights) |> expect_error("lost the settings")
})
