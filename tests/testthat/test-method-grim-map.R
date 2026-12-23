audit_pigs1 <- pigs1 |>
  grim_map(digits_x = 2, items_averaged = 1, data_type = "integer") |>
  audit()

audit_pigs2 <- pigs2 |>
  grim_map(
    digits_x = 1,
    items_averaged = 1,
    data_type = "integer",
    x_meaning = "percentage"
  ) |>
  suppressMessages() |>
  audit()

audit_pigs1_exp <- tibble::tibble(
  all_cases = 12L,
  testable_cases = 12L,
  incon_cases = 8L,
  emp_incon = 0.6666666666666666,
  # Rows 1 and 4 have `n = 32` and `24`. Their means fall on rounding ties at
  # some values, which `"up_or_down"` admits in both directions:
  exp_incon = 0.7175,
  ratio = 0.9291521486643437,
)

audit_pigs2_exp <- tibble::tibble(
  all_cases = 6L,
  testable_cases = 6L,
  incon_cases = 5L,
  emp_incon = 0.8333333333333334,
  exp_incon = 0.85,
  ratio = 0.9803921568627452,
)


test_that("`audit()` works correctly for `grim_map()` output", {
  audit_pigs1 |> expect_equal(audit_pigs1_exp)
  audit_pigs2 |> expect_equal(audit_pigs2_exp)
})

test_that("uninformative value sets don't count in the rates", {
  # GRIM can't find a mean with 2 decimal places inconsistent if `n >= 100`.
  # Such means used to halve both rates here:
  data <- tibble::tibble(x = c(5.19, 5.18, 4.31, 3.27), n = c(28, 28, 400, 650), study = "A") |>
    grim_map(digits_x = 2, items_averaged = 1, data_type = "integer")
  out <- data |> audit()
  out |> dplyr::select(!c(all_cases)) |> expect_equal(dplyr::select(audit(data[1:2, ]), !c(all_cases)))
  c(out$all_cases, out$testable_cases, out$incon_cases) |> expect_equal(c(4, 2, 1))
  c(out$emp_incon, out$exp_incon, out$ratio)            |> expect_equal(c(0.5, 0.72, 0.5 / 0.72))
  # A rate of 0 would look like a clean study, but nothing was tested:
  data[3:4, ] |> audit() |> dplyr::select(emp_incon, exp_incon, ratio) |> unlist(use.names = FALSE) |> expect_equal(rep(NA_real_, 3L))
})

test_that("`audit()` and `grim_plot_rates()` agree on every study's rates", {
  skip_if_not_installed("ggrepel")
  # With an uninformative, an undecidable, and an inconsistent value set that
  # has no `exp_incon`:
  data <- tibble::tibble(
    x = c(5.19, 5.18, 4.31, 5.19, 5.17, NA, 5.19),
    n = c(28, 28, 400, 28, 28, 28, 28),
    digits_x = c(2, 2, 2, 2, 2, 2, NA),
    study = c("A", "A", "A", "B", "B", "B", "B")
  ) |>
    grim_map(items_averaged = 1, data_type = "integer")
  data$consistency[7L] |> expect_false()
  rates <- grim_plot_rates(data, study)$data
  out <- data |> audit(.by = study)
  out$emp_incon      |> expect_equal(rates$observed)
  out$exp_incon      |> expect_equal(rates$expected)
  out$ratio          |> expect_equal(rates$ratio)
  out$testable_cases |> expect_equal(rates$value_sets)
})
