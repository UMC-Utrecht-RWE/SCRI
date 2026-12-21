#' Prepare Analytical Dataset from SCRI Identified Records
#'
#' This function processes a dataset of SCRI (Self Controlled Risk Interval
#' Analysis) identified records
#' and prepares it for further analytical use. It can aggregate events by
#' patient ID and
#' optionally merge with a stratification variable.
#'
#' @param SCRI_identified_records A data.table containing SCRI identified
#'   records with columns:
#'        id, outcome, window_name, window_length, date
#' @param strata_column_name Character string specifying the column name in
#'   study_population
#'        to use for stratification. Default is NULL (no stratification).
#' @param only_first_date Logical. If TRUE, only the first event is considered.
#'        If FALSE, all events are summed. Default is FALSE.
#' @param pooled_windows Optional named list used to pool several windows into
#'   one before the analysis, e.g. `list(control = c("control_pre",
#'   "control_post"))`. Within each individual and reference date the events and
#'   the window lengths of the listed windows are added up and reported under
#'   the name of the list element. The SCCS design uses this to combine the
#'   control time before and after the exposure windows into a single baseline
#'   window. Default is NULL (no pooling).
#'
#' @return A data.table with processed data ready for analysis
#'
#' @examples
#' \dontrun{
#' data <- data.table(
#'   id = 1:3, outcome = "SCRI", window_name = "W1",
#'   window_length = 30, date = as.Date(c("2023-01-01", NA, "2023-02-15"))
#' )
#' pop <- data.table(id = 1:3, gender = c("M", "F", "M"))
#' prepare_analytical_dataset(data, "gender", FALSE, pop)
#' }
#'
#' @importFrom data.table fifelse
#' @export
prepare_analytical_dataset <- function(SCRI_identified_records,
                                       strata_column_name = NULL,
                                       only_first_date = FALSE,
                                       pooled_windows = NULL) {
  # Create event indicator based on date availability
  SCRI_identified_records[, event := data.table::fifelse(is.na(date), 0, 1)]

  sel_cols <- c(
    "id", "reference_date_name", "outcome", "window_name", "window_length",
    "event", strata_column_name
  )
  by_cols <- c(
    "id", "reference_date_name", "outcome", "window_name", "window_length",
    strata_column_name
  )
  # Select relevant columns
  SCRI_identified_records <- SCRI_identified_records[, ..sel_cols, with = FALSE]

  # Process based on only_first_date parameter
  if (only_first_date == FALSE) {
    # Sum all events by grouping variables
    SCRI_identified_records <- SCRI_identified_records[, .(event = sum(event)),
      by = by_cols
    ]
  } else {
    # If only interested in whether there was any event
    SCRI_identified_records <- SCRI_identified_records[,
      .(event = as.integer(any(event > 0))),
      by = by_cols
    ]
  }

  if (!is.null(pooled_windows)) {
    SCRI_identified_records <- pool_windows(
      SCRI_identified_records, pooled_windows, by_cols, only_first_date
    )
  }

  return(SCRI_identified_records)
}

#' Pool several windows into one window
#'
#' @param data Aggregated analytical dataset (one row per individual,
#'   reference date, outcome and window).
#' @param pooled_windows Named list, see [prepare_analytical_dataset()].
#' @param by_cols Grouping columns of `data` (including `window_length`).
#' @param only_first_date Whether events are indicators (`TRUE`) or counts.
#' @return `data` in which the listed windows are replaced by the pooled
#'   windows.
#' @keywords internal
pool_windows <- function(data, pooled_windows, by_cols, only_first_date) {
  valid_input <- is.list(pooled_windows) &&
    !is.null(names(pooled_windows)) &&
    all(nzchar(names(pooled_windows))) &&
    all(vapply(pooled_windows, is.character, logical(1)))
  if (!valid_input) {
    stop(paste0(
      "`pooled_windows` must be a named list of character vectors, ",
      "e.g. list(control = c(\"control_pre\", \"control_post\"))"
    ))
  }
  pool_map <- data.table::data.table(
    window_name = unlist(pooled_windows, use.names = FALSE),
    pooled_name = rep(names(pooled_windows), lengths(pooled_windows))
  )
  if (anyDuplicated(pool_map$window_name) > 0) {
    stop("A window can only be pooled into one window in `pooled_windows`")
  }

  data <- data.table::copy(data)
  data[pool_map, pooled_name := i.pooled_name, on = "window_name"]
  keep_cols <- c(by_cols, "event")

  untouched <- data[is.na(pooled_name)][, pooled_name := NULL]
  to_pool <- data[!is.na(pooled_name)]
  if (nrow(to_pool) == 0) {
    return(untouched[, keep_cols, with = FALSE])
  }
  to_pool[, window_name := pooled_name]
  group_cols <- setdiff(by_cols, "window_length")
  if (only_first_date) {
    pooled <- to_pool[, list(
      window_length = sum(window_length),
      event = as.integer(any(event > 0))
    ), by = group_cols]
  } else {
    pooled <- to_pool[, list(
      window_length = sum(window_length),
      event = sum(event)
    ), by = group_cols]
  }

  result <- rbind(
    untouched[, keep_cols, with = FALSE],
    pooled[, keep_cols, with = FALSE]
  )
  data.table::setorderv(result, setdiff(by_cols, "window_length"))
  result[]
}
