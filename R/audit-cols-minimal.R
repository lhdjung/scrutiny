#' Compute minimal `audit()` summaries
#'
#' @description Call `audit_cols_minimal()` within an [`audit()`] method for
#'   the output of a consistency test mapper such as [`grim_map()`]. It returns
#'   a tibble with the three columns every such method must have:
#'
#'   1. `all_cases`: the number of rows, including undecidable ones.
#'   2. `incon_cases`: the number of rows where `consistency` is `FALSE`.
#'   A case the test could not decide is `NA` there and not counted.
#'   3. `emp_incon`: the empirical rate of inconsistency, i.e., `incon_cases`
#'   divided by the number of rows where `consistency` is not `NA`.
#'
#'   Add further columns as needed. See *Examples* for how to name the method.
#'
#' @param data Data frame returned by a mapper function.
#'
#' @export
#'
#' @return A tibble with the three columns above.
#'
#' @include mapper-function-helpers.R
#'
#' @seealso `vignette("consistency-tests-in-depth")`.
#'
#' @examples
#' # For a mapper `schlim_map()` that applies a test called SCHLIM and
#' # returns a data frame with the class `"scrutiny_schlim_map"`:
#' audit.scrutiny_schlim_map <- function(data, ...) {
#'   audit_cols_minimal(data)
#' }

audit_cols_minimal <- function(data) {
  if (!is.data.frame(data)) {
    abort_in_export("!" = "`data` must be a data frame.")
  }

  check_cols_needed(data, "consistency")

  # An undecidable case, with `consistency` missing, is neither consistent nor
  # inconsistent. Counting it in the rate would make a study look better the
  # more of its values are missing:
  incon_cases <- sum(!data$consistency, na.rm = TRUE)
  decided_cases <- sum(!is.na(data$consistency))

  all_cases <- nrow(data)

  tibble::new_tibble(
    x = list(
      all_cases = all_cases,
      incon_cases = incon_cases,
      emp_incon = nan_to_na(incon_cases / decided_cases)
    ),
    nrow = 1L,
    class = NULL
  )
}
