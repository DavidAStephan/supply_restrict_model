#' Build period-specific import constraint schedules
#'
#' Creates a `period_constraints` table for [run_scenario()] from simple
#' defaults plus optional shock windows and point overrides.
#'
#' @param periods Vector of period labels (for example `c("q1","q2","q3")`).
#' @param default_crude Default crude import restriction for all periods.
#' @param default_gasoline Default gasoline import restriction for all periods.
#' @param default_diesel Default diesel import restriction for all periods.
#' @param default_jet Default jet import restriction for all periods.
#' @param default_period_scale Default period scale for all periods.
#' @param windows Optional data frame with columns:
#'   `fuel_group`, `from_period`, `to_period`, `value`.
#'   `fuel_group` must be one of `crude`, `gasoline`, `diesel`, `jet`.
#' @param point_overrides Optional data frame containing `period` plus any of:
#'   `period_scale`, `crude_import_restriction`, `gasoline_import_restriction`,
#'   `diesel_import_restriction`, `jet_import_restriction`.
#'
#' @return A data frame suitable for `options$period_constraints`.
#' @export
make_period_constraints <- function(
    periods,
    default_crude = 0,
    default_gasoline = 0,
    default_diesel = 0,
    default_jet = 0,
    default_period_scale = 1,
    windows = NULL,
    point_overrides = NULL) {
  assert_that(length(periods) > 0, "`periods` must contain at least one period label.")
  period_labels <- as.character(periods)

  for (v in c(default_crude, default_gasoline, default_diesel, default_jet)) {
    assert_in_range(as.numeric(v), lower = 0, upper = 1, name = "default restriction")
  }
  assert_that(is.numeric(default_period_scale) && length(default_period_scale) == 1 && default_period_scale > 0,
              "`default_period_scale` must be a positive numeric scalar.")

  out <- data.frame(
    period = period_labels,
    period_scale = rep(default_period_scale, length(period_labels)),
    crude_import_restriction = rep(default_crude, length(period_labels)),
    gasoline_import_restriction = rep(default_gasoline, length(period_labels)),
    diesel_import_restriction = rep(default_diesel, length(period_labels)),
    jet_import_restriction = rep(default_jet, length(period_labels)),
    stringsAsFactors = FALSE
  )

  fuel_to_col <- c(
    crude = "crude_import_restriction",
    gasoline = "gasoline_import_restriction",
    diesel = "diesel_import_restriction",
    jet = "jet_import_restriction"
  )

  if (!is.null(windows) && nrow(windows) > 0) {
    required <- c("fuel_group", "from_period", "to_period", "value")
    assert_that(all(required %in% names(windows)),
                "`windows` must contain columns: fuel_group, from_period, to_period, value.")
    for (i in seq_len(nrow(windows))) {
      fuel <- as.character(windows$fuel_group[i])
      assert_that(fuel %in% names(fuel_to_col),
                  paste0("Unknown fuel_group in windows: ", fuel, "."))
      from_p <- as.character(windows$from_period[i])
      to_p <- as.character(windows$to_period[i])
      val <- as.numeric(windows$value[i])
      assert_in_range(val, lower = 0, upper = 1, name = "window value")

      from_idx <- match(from_p, period_labels)
      to_idx <- match(to_p, period_labels)
      assert_that(!is.na(from_idx) && !is.na(to_idx),
                  paste0("Window period not found in `periods`: ", from_p, " to ", to_p, "."))
      assert_that(from_idx <= to_idx, paste0("Window must satisfy from_period <= to_period: ", from_p, " to ", to_p, "."))

      out[from_idx:to_idx, fuel_to_col[[fuel]]] <- val
    }
  }

  if (!is.null(point_overrides) && nrow(point_overrides) > 0) {
    assert_that("period" %in% names(point_overrides), "`point_overrides` must contain a `period` column.")
    allowed <- c(
      "period_scale",
      "crude_import_restriction",
      "gasoline_import_restriction",
      "diesel_import_restriction",
      "jet_import_restriction"
    )
    po <- point_overrides
    po$period <- as.character(po$period)
    for (i in seq_len(nrow(po))) {
      idx <- match(po$period[i], period_labels)
      assert_that(!is.na(idx), paste0("Unknown period in point_overrides: ", po$period[i], "."))
      for (col in intersect(allowed, names(po))) {
        val <- as.numeric(po[[col]][i])
        if (!is.na(val)) {
          if (col == "period_scale") {
            assert_that(val > 0, "point_overrides period_scale must be > 0.")
          } else {
            assert_in_range(val, lower = 0, upper = 1, name = paste0("point_overrides ", col))
          }
          out[idx, col] <- val
        }
      }
    }
  }

  out
}

#' Validate a period-constraint schedule
#'
#' Performs strict validation of a schedule table intended for
#' `options$period_constraints` in [run_scenario()].
#'
#' @param period_constraints Data frame schedule.
#'
#' @return Invisibly returns `TRUE` if valid; otherwise throws an error.
#' @export
validate_schedule <- function(period_constraints) {
  assert_that(is.data.frame(period_constraints), "`period_constraints` must be a data.frame.")
  required <- c(
    "period",
    "period_scale",
    "crude_import_restriction",
    "gasoline_import_restriction",
    "diesel_import_restriction",
    "jet_import_restriction"
  )
  assert_that(all(required %in% names(period_constraints)),
              paste0("Missing required schedule columns: ",
                     paste(setdiff(required, names(period_constraints)), collapse = ", "), "."))

  periods <- as.character(period_constraints$period)
  assert_that(all(!is.na(periods) & periods != ""), "All schedule `period` values must be non-empty.")
  assert_that(!anyDuplicated(periods), "Schedule contains duplicate period rows.")

  ps <- as.numeric(period_constraints$period_scale)
  assert_that(all(is.finite(ps) & ps > 0), "`period_scale` must be positive for all rows.")

  for (col in c(
    "crude_import_restriction",
    "gasoline_import_restriction",
    "diesel_import_restriction",
    "jet_import_restriction"
  )) {
    v <- as.numeric(period_constraints[[col]])
    assert_that(all(is.finite(v) & v >= 0 & v <= 1),
                paste0(col, " must be in [0,1] for all rows."))
  }

  invisible(TRUE)
}

#' Plot period import restriction schedule
#'
#' Creates a simple line chart of fuel import restrictions by period.
#'
#' @param period_constraints Data frame schedule.
#'
#' @return A ggplot object when `ggplot2` is available; otherwise a data frame
#'   in long format for custom plotting.
#' @export
plot_schedule <- function(period_constraints) {
  validate_schedule(period_constraints)

  long <- data.frame(
    period = rep(as.character(period_constraints$period), 4),
    fuel_group = rep(c("crude", "gasoline", "diesel", "jet"), each = nrow(period_constraints)),
    restriction = c(
      as.numeric(period_constraints$crude_import_restriction),
      as.numeric(period_constraints$gasoline_import_restriction),
      as.numeric(period_constraints$diesel_import_restriction),
      as.numeric(period_constraints$jet_import_restriction)
    ),
    stringsAsFactors = FALSE
  )

  if (!requireNamespace("ggplot2", quietly = TRUE)) {
    warning("ggplot2 not installed; returning schedule in long-format data frame.", call. = FALSE)
    return(long)
  }

  long$period <- factor(long$period, levels = unique(as.character(period_constraints$period)))

  ggplot2::ggplot(long, ggplot2::aes(x = period, y = restriction, color = fuel_group, group = fuel_group)) +
    ggplot2::geom_line(linewidth = 0.8) +
    ggplot2::geom_point(size = 1.8) +
    ggplot2::scale_y_continuous(limits = c(0, 1)) +
    ggplot2::labs(
      title = "Import restriction schedule by fuel",
      x = "Period",
      y = "Restriction share",
      color = "Fuel"
    ) +
    ggplot2::theme_minimal()
}
