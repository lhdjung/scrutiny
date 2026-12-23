#' @include audit.R grim-map.R
#' @export

audit.scrutiny_grim_map <- function(data, ...) {
  check_cols_needed(data, c("consistency", "exp_incon"))
  out <- audit_cols_minimal(data)

  # A value set with an `exp_incon` of 0 is uninformative: GRIM can't find it
  # inconsistent, whatever the mean is. In the rates, such value sets would make
  # a study look better the larger its samples are. An `NA`, as for an
  # undecidable case, gives no rate to compare with. `grim_plot_rates()` and
  # `grim_binomial()` leave out the same rows:
  testable <- data[which(data$exp_incon > 0), ]
  emp_incon <- nan_to_na(mean(!testable$consistency))
  exp_incon <- nan_to_na(mean(testable$exp_incon))

  tibble::new_tibble(
    x = list(
      all_cases = out$all_cases,
      testable_cases = nrow(testable),
      incon_cases = out$incon_cases,
      emp_incon = emp_incon,
      exp_incon = exp_incon,
      ratio = emp_incon / exp_incon
    ),
    nrow = 1L,
    class = NULL
  )
}
