#' Observation period of each individual
#'
#' Derives the observation period used by the SCCS design from the follow-up
#' criteria of the study population. The observation period starts on the
#' latest of the `start_followup_criteria` dates and ends on the earliest of the
#' `end_followup_criteria` dates, mirroring how `wrangle_window()` derives the
#' censoring date from `end_followup_criteria`.
#'
#' @param study_population A `data.table` with one row per individual.
#' @param start_followup_criteria Character vector of `Date` column names that
#'   define when follow-up starts. The latest non-missing date is used.
#' @param end_followup_criteria Character vector of `Date` column names that
#'   define when follow-up ends. The earliest non-missing date is used.
#' @param id_column Name of the column identifying the unit of observation.
#'
#' @return A `data.table` with the id column, `obs_start` and `obs_end`.
#'   Individuals without a start or end date get `NA` and a warning is raised;
#'   the function stops if any start date is later than its end date.
#' @keywords internal
get_observation_period <- function(study_population,
                                   start_followup_criteria,
                                   end_followup_criteria,
                                   id_column = "id") {
  assertthat::assert_that(
    is.character(start_followup_criteria) &&
      length(start_followup_criteria) >= 1,
    msg = paste0(
      "`start_followup_criteria` must name at least one date column ",
      "to define the observation period"
    )
  )
  assertthat::assert_that(
    is.character(end_followup_criteria) && length(end_followup_criteria) >= 1,
    msg = paste0(
      "`end_followup_criteria` must name at least one date column ",
      "to define the observation period"
    )
  )
  assertthat::assert_that(
    data.table::is.data.table(study_population),
    msg = "StudyPopulation must be a data table"
  )

  required_cols <- c(id_column, start_followup_criteria, end_followup_criteria)
  missing_cols <- setdiff(required_cols, names(study_population))
  assertthat::assert_that(length(missing_cols) == 0,
    msg = paste0(
      "StudyPopulation is missing required columns: ",
      paste(missing_cols, collapse = ", ")
    )
  )
  for (col_name in c(start_followup_criteria, end_followup_criteria)) {
    assertthat::assert_that(
      inherits(study_population[[col_name]], "Date"),
      msg = paste0("Column '", col_name, "' must be Date")
    )
  }
  assertthat::assert_that(
    anyDuplicated(study_population[[id_column]]) == 0,
    msg = paste0(
      "StudyPopulation must have one row per individual: column '",
      id_column, "' contains duplicated values"
    )
  )

  # latest start / earliest end; NA only when every criterion is NA
  as_numeric_cols <- function(cols) {
    lapply(cols, function(col) as.numeric(study_population[[col]]))
  }
  obs_start <- do.call(pmax, c(as_numeric_cols(start_followup_criteria),
    na.rm = TRUE
  ))
  obs_end <- do.call(pmin, c(as_numeric_cols(end_followup_criteria),
    na.rm = TRUE
  ))

  obs <- data.table::data.table(
    id = study_population[[id_column]],
    obs_start = as.Date(obs_start, origin = "1970-01-01"),
    obs_end = as.Date(obs_end, origin = "1970-01-01")
  )
  data.table::setnames(obs, "id", id_column)

  reversed <- !is.na(obs$obs_start) & !is.na(obs$obs_end) &
    obs$obs_start > obs$obs_end
  if (any(reversed)) {
    bad_ids <- utils::head(obs[[id_column]][reversed], 5)
    stop(paste0(
      "Observation period starts after it ends for ", sum(reversed),
      " individual(s) (e.g. ", paste(bad_ids, collapse = ", "),
      "). Check `start_followup_criteria` and `end_followup_criteria`."
    ))
  }

  incomplete <- is.na(obs$obs_start) | is.na(obs$obs_end)
  if (any(incomplete)) {
    warning(paste0(
      sum(incomplete), " individual(s) have no start and/or end of the ",
      "observation period and get no control windows."
    ))
  }

  obs[]
}

#' Names of the two SCCS control windows
#'
#' @param control_window_name Name of the pooled control window.
#' @return A named character vector with elements `pre` and `post`.
#' @keywords internal
sccs_control_window_names <- function(control_window_name = "control") {
  c(
    pre = paste0(control_window_name, "_pre"),
    post = paste0(control_window_name, "_post")
  )
}

#' Compute person-specific control windows for the SCCS design
#'
#' In a self-controlled case series (SCCS) the baseline (control) time of a
#' person is the observation period minus the exposure windows. Because the
#' observation period differs between individuals, the control windows cannot be
#' described by the static offsets of `window_metadata`. This function is the
#' step that runs *before* [construct_window()]: it turns the static metadata
#' into an id-level metadata table that [construct_window()] can consume.
#'
#' For every individual and outcome the function
#' \enumerate{
#'   \item derives the observation period (see Details),
#'   \item clips every window of `window_metadata` to the observation period
#'     and drops windows that fall completely outside of it,
#'   \item adds `<control_window_name>_pre` (from the start of the observation
#'     period to the day before the first window) and
#'     `<control_window_name>_post` (from the day after the last window to the
#'     end of the observation period), when they are not empty.
#' }
#'
#' @param study_population A `data.table` with one row per individual, the
#'   reference date column(s) and the follow-up criteria columns.
#' @param window_metadata A `data.table` with the exposure windows (columns
#'   `outcome`, `window_name`, `start_window`, `length_window`). It must not
#'   contain control windows: these are derived here.
#' @param reference_date_name Character vector with the reference (anchor)
#'   date column(s) of `study_population`.
#' @param start_followup_criteria,end_followup_criteria Character vectors with
#'   the `Date` columns defining the observation period. It starts at the latest
#'   start criterion and ends at the earliest end criterion.
#' @param id_column Name of the column identifying the unit of observation.
#' @param control_window_name Name of the (pooled) control window. The two
#'   computed windows are named `<control_window_name>_pre` and
#'   `<control_window_name>_post`.
#'
#' @details
#' Window dates follow the convention of [construct_window()]: a window with
#' offsets `start_window` and `length_window` runs from
#' `reference_date + start_window` to `start + length_window`.
#'
#' When an individual has several reference dates (e.g. several doses), the
#' control windows are computed from the union of all of their windows, so
#' control time never contains exposed time of another dose. They are attached to
#' the earliest reference date of the individual. Time between two exposure
#' windows is not used as control time.
#'
#' Observation is assumed not to depend on the occurrence of the event. This is
#' an assumption of the SCCS design and cannot be checked by the function: if
#' the observation period ends because of the event (for example death as
#' outcome), the estimates can be biased.
#'
#' @return A `data.table` with one row per individual, reference date, outcome
#'   and window, with columns `id`, `outcome`, `reference_date_name`,
#'   `window_name`, `start_window` and `length_window`. The offsets are relative
#'   to the reference date of the row. Pass it as `window_metadata` to
#'   [construct_window()].
#' @export
#'
#' @examples
#' \dontrun{
#' id_metadata <- compute_control_windows(
#'   study_population = study_population,
#'   window_metadata = window_metadata,
#'   reference_date_name = "anch_1",
#'   start_followup_criteria = "op_start_date",
#'   end_followup_criteria = c("death_date", "general_end_fup")
#' )
#' }
compute_control_windows <- function(study_population,
                                    window_metadata,
                                    reference_date_name,
                                    start_followup_criteria,
                                    end_followup_criteria,
                                    id_column = "id",
                                    control_window_name = "control") {
  assertthat::assert_that(
    is.character(control_window_name) && length(control_window_name) == 1,
    msg = "`control_window_name` must be a single string"
  )
  assertthat::assert_that(
    data.table::is.data.table(window_metadata),
    msg = "WindowMetadata must be a data.table"
  )
  required_meta <- c("outcome", "window_name", "start_window", "length_window")
  missing_meta <- setdiff(required_meta, names(window_metadata))
  assertthat::assert_that(length(missing_meta) == 0,
    msg = paste0(
      "WindowMetadata is missing required columns: ",
      paste(missing_meta, collapse = ", ")
    )
  )
  control_names <- sccs_control_window_names(control_window_name)
  clash <- intersect(
    window_metadata$window_name, c(control_window_name, control_names)
  )
  if (length(clash) > 0) {
    stop(paste0(
      "For the SCCS design the control windows are computed from the ",
      "observation period. `window_metadata` must not contain the window ",
      "name(s): ", paste(clash, collapse = ", ")
    ))
  }
  missing_ref <- setdiff(reference_date_name, names(study_population))
  assertthat::assert_that(length(missing_ref) == 0,
    msg = paste0(
      "StudyPopulation is missing required columns: ",
      paste(missing_ref, collapse = ", ")
    )
  )
  for (col_name in reference_date_name) {
    assertthat::assert_that(
      inherits(study_population[[col_name]], "Date"),
      msg = paste0(
        "StudyPopulation: Reference date column '", col_name, "' must be Date"
      )
    )
  }

  obs <- get_observation_period(
    study_population, start_followup_criteria, end_followup_criteria, id_column
  )
  data.table::setnames(obs, id_column, "id")

  # one row per individual and reference date
  anchors <- data.table::melt(
    data.table::copy(study_population)[, c(id_column, unique(reference_date_name)),
      with = FALSE
    ],
    id.vars = id_column,
    variable.name = "reference_date_name",
    value.name = "reference_date"
  )
  data.table::setnames(anchors, id_column, "id")
  anchors[, reference_date_name := as.character(reference_date_name)]
  anchors <- merge(anchors, obs, by = "id")
  # individuals without a complete observation period get no windows
  anchors <- anchors[!is.na(obs_start) & !is.na(obs_end)]

  meta <- data.table::copy(window_metadata)[
    , required_meta,
    with = FALSE
  ]
  meta[, start_window := as.numeric(start_window)]
  meta[, length_window := as.numeric(length_window)]

  # the static windows apply to every reference date (as in construct_window)
  anchors[, join_key := 1L]
  meta[, join_key := 1L]
  windows <- merge(anchors, meta, by = "join_key", allow.cartesian = TRUE)
  windows[, join_key := NULL]

  # clip every window to the observation period
  windows[, win_start := reference_date + start_window]
  windows[, win_end := win_start + length_window]
  windows[, clip_start := as.Date(
    pmax(as.numeric(win_start), as.numeric(obs_start)),
    origin = "1970-01-01"
  )]
  windows[, clip_end := as.Date(
    pmin(as.numeric(win_end), as.numeric(obs_end)),
    origin = "1970-01-01"
  )]
  # windows of a missing reference date stay NA; windows outside the
  # observation period are dropped
  windows <- windows[is.na(reference_date) | clip_start <= clip_end]
  windows[
    !is.na(reference_date),
    `:=`(
      start_window = as.numeric(clip_start - reference_date),
      length_window = as.numeric(clip_end - clip_start)
    )
  ]

  # control time: observation period around the union of all windows
  valid <- windows[!is.na(reference_date)]
  if (nrow(valid) == 0) {
    stop(paste0(
      "No window of `window_metadata` falls within the observation period ",
      "of any individual."
    ))
  }
  span <- valid[, list(
    span_start = min(clip_start),
    span_end = max(clip_end)
  ), by = c("id", "outcome")]
  data.table::setorderv(valid, c("reference_date", "reference_date_name"))
  anchor_first <- unique(
    valid[, c("id", "outcome", "reference_date_name", "reference_date")],
    by = c("id", "outcome")
  )
  control <- merge(span, anchor_first, by = c("id", "outcome"))
  control <- merge(control, obs, by = "id")

  make_control <- function(name, from, to) {
    keep <- from <= to
    ctrl <- control[keep]
    ctrl[, `:=`(
      window_name = name,
      start_window = as.numeric(from[keep] - reference_date),
      length_window = as.numeric(to[keep] - from[keep])
    )]
    ctrl
  }
  control_rows <- rbind(
    make_control(
      control_names[["pre"]], control$obs_start, control$span_start - 1
    ),
    make_control(
      control_names[["post"]], control$span_end + 1, control$obs_end
    )
  )

  out_cols <- c(
    "id", "outcome", "reference_date_name", "window_name",
    "start_window", "length_window"
  )
  out <- rbind(windows[, out_cols, with = FALSE], control_rows[, out_cols,
    with = FALSE
  ])
  data.table::setorderv(
    out, c("id", "reference_date_name", "outcome", "start_window")
  )
  data.table::setnames(out, "id", id_column)
  out[]
}
