#' GRIM-test many cases at once
#'
#' @description `grim_map()` applies [`grim()`] to every row of a data frame
#'   with means (or percentages) and sample sizes.
#'
#'   Set `x_meaning` to `"percentage"` if `x` contains percentages, and
#'   `show_rec` to `TRUE` to see the reconstructed values behind each result.
#'
#'   Call these functions on the output of `grim_map()`:
#'   - [`audit()`] for summary statistics.
#'   - [`grim_plot_grid()`] to visualize the results.
#'   - [`explain_print()`] to explain each result in plain words.
#'
#' @param data Data frame with columns `x` and `n`, and optionally
#'   `items_averaged`, `data_type`, and `digits_x`. Any other columns are
#'   returned alongside the results.
#' @param digits_x Integer. The number of decimal places in `x`, including
#'   trailing zeros. There is no default, since a numeric value does not keep
#'   them (`1.40` is `1.4`). Either a single number for the whole column or
#'   one number per row of `data`. If left out, it is taken from a `digits_x`
#'   column of `data`.
#' @param x,n Optionally, the names of the columns in `data` that contain these
#'   values, if they differ from the defaults.
#' @param items_averaged Integer. As in [`grim()`]: the number of items
#'   averaged into each score, not the number of scale points. Give it as an
#'   argument or as a column of `data`; there is no default. It is returned as
#'   a column.
#' @param data_type String. As in [`grim()`]: `"integer"` if the values are
#'   whole numbers. Like `items_averaged`, give it as an argument or as a column
#'   of `data`; there is no default. It is returned as a column. `"continuous"`
#'   is an error, so leave such rows out of `data`.
#' @param x_meaning String. What the `x` values are: `"mean"` (the default) or
#'   `"percentage"`. Percentages are divided by 100 and tested with two more
#'   decimal places. It applies to the whole call, so test a table that mixes
#'   means and percentages in parts, as in the examples of [`grim_map()`].
#'   The parts record different settings, so they can't be combined with
#'   [`dplyr::bind_rows()`]. See *Defaults* in [`grim()`].
#' @param show_rec Logical. If `TRUE`, the reconstructed numbers are returned
#'   as columns; see *Reconstructed numbers* in [`grim_map()`]. Default is
#'   `FALSE`.
#' @param rounding,threshold,symmetric Passed on to [`grim()`], whose
#'   section *Defaults* explains the defaults.
#' @param ... These dots must be empty. Every argument after them must be
#'   named in full.
#'
#' @return A tibble with these columns:
#' - `x`, `n`: the inputs.
#' - `items_averaged`: the number of items averaged into each score.
#' - `data_type`: the kind of data, as given.
#' - `digits_x`: the number of decimal places in `x`, as given.
#' - `consistency`: GRIM consistency of `x`, `n`, and `items_averaged`. `NA` for
#'   a case that cannot be decided, such as one with a missing value.
#' - `exp_incon`: the probability of GRIM inconsistency; see
#'   [`grim_exp_incon()`].
#' - Any other columns from `data`.
#'
#'   The tibble has the class `scrutiny_grim_map`, which is recognized by
#'   [`audit()`] and [`grim_plot_grid()`].
#'
#' @section Reconstructed numbers: With `show_rec = TRUE`, the output has these
#'   further columns, the same ones for every rounding method:
#'
#' - `rec_sum`: the product of `x` and `n` (times `items_averaged`), i.e., the
#'   sum total implied by the reported mean. It is generally not a whole number.
#' - `sum_lower`, `sum_upper`: the least and the greatest whole-number sum total
#'   that would have been reported as `x`. A value set is consistent exactly if
#'   `sum_lower` is not greater than `sum_upper`. If it is inconsistent, the two
#'   are the whole numbers on either side of `rec_sum`, so their gap is always 1
#'   and does not measure how far off the reported values are.
#' - `rec_x_upper`, `rec_x_lower`: the two achievable means closest to `x`,
#'   i.e., `rec_sum` rounded up and down, divided by `n` (times
#'   `items_averaged`).
#'
#' With `x_meaning = "percentage"`, `rec_sum` is `x / 100` times `n` (times
#' `items_averaged`), and `rec_x_upper` and `rec_x_lower` are percentages like
#' `x`.
#'
#' @section Summaries with [`audit()`]: `audit()` on `grim_map()` output
#'   returns a tibble with one row and these columns:
#'
#' 1. `all_cases`: total number of value sets.
#' 2. `testable_cases`: number of value sets with a positive `exp_incon`. If it
#'    is 0, the value set is uninformative: GRIM can't find it inconsistent,
#'    usually because `n` is too large.
#' 3. `incon_cases`: number of GRIM-inconsistent value sets.
#' 4. `emp_incon`: proportion of GRIM-inconsistent value sets among the
#'    testable ones, or `NA` if there are none.
#' 5. `exp_incon`: mean probability of GRIM inconsistency among the testable
#'    value sets, or `NA` if there are none.
#' 6. `ratio`: ratio of `emp_incon` to `exp_incon`.
#'
#' @include audit.R grim.R grim-stats.R function-map.R restore-zeros.R
#'
#' @references Brown, N. J. L., & Heathers, J. A. J. (2017). The GRIM Test: A
#'   Simple Technique Detects Numerous Anomalies in the Reporting of Results in
#'   Psychology. *Social Psychological and Personality Science*, 8(4), 363–369.
#'   https://journals.sagepub.com/doi/10.1177/1948550616673876
#'
#' @export
#'
#' @examples
#' # Use `grim_map()` on data like these:
#' pigs1
#'
#' # The `consistency` column shows whether the
#' # values to its left are GRIM-consistent:
#' pigs1 |>
#'   grim_map(digits_x = 2, items_averaged = 1, data_type = "integer")
#'
#' # Show the reconstructed numbers:
#' pigs1 |>
#'   grim_map(
#'     digits_x = 2,
#'     items_averaged = 1,
#'     data_type = "integer",
#'     show_rec = TRUE
#'   )
#'
#' # Get summaries with `audit()`:
#' pigs1 |>
#'   grim_map(digits_x = 2, items_averaged = 1, data_type = "integer") |>
#'   audit()
#'
#' # Explain the results in plain words:
#' pigs1 |>
#'   grim_map(digits_x = 2, items_averaged = 1, data_type = "integer") |>
#'   explain_print(1:2)
#'
#' # A table of means and percentages, tested in parts:
#' df <- tibble::tibble(
#'   x = c(5.19, 71),
#'   n = c(32, 43),
#'   is_percent = c(FALSE, TRUE)
#' )
#'
#' df |>
#'   dplyr::filter(!is_percent) |>
#'   grim_map(digits_x = 2, items_averaged = 1, data_type = "integer")
#'
#' df |>
#'   dplyr::filter(is_percent) |>
#'   grim_map(
#'     digits_x = 0,
#'     items_averaged = 1,
#'     data_type = "integer",
#'     x_meaning = "percentage"
#'   )

grim_map <- function_map(
  .fn = grim_scalar,
  .reported = c("x", "n"),
  .name_test = "GRIM",
  .args_by_row = "digits_x",
  .cols_helper = c("items_averaged", "data_type"),
  .col_names = c(
    "consistency",
    "rec_sum",
    "sum_lower",
    "sum_upper",
    "rec_x_upper",
    "rec_x_lower"
  ),
  # Not returned by `grim_scalar()`, which would change what `grim()` returns:
  .cols_derived = list(exp_incon = grim_exp_incon)
)
