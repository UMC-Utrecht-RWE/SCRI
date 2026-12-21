#' Execute Self Controlled Risk Interval Analysis (SCRI) Pipeline
#'
#' The `scri()` function is an all-in-one workflow that automatically executes
#' all core SCRI steps, including validation, window computation, data
#' preparation, and model fitting.
#'
#' @param study_population A `data.table` with one row per individual and
#'   relevant date columns. Must include the reference date(s) and follow-up
#'   criteria.
#' @param window_metadata A `data.table` describing exposure and control
#'   windows, their types, and how they are anchored to the study population.
#' @param window_priority Optional long or MxM priority table. If NULL, the
#'   generic package configuration is used.
#' @param records_table A `data.table` with the records related to the outcomes.
#'   This is composed by id, date and value of the record.
#' @param reference_date_name A character vector indicating which column(s) in
#'   the study population to use as index date(s).
#' @param start_followup_criteria A character vector of column names defining
#'   when follow-up starts.
#' @param end_followup_criteria A character vector of column names defining when
#'   follow-up ends. These will be used for censoring and trimming windows.
#' @param only_first_date A boolean indicating whether to only use the first
#'   date. Default is FALSE.
#' @param save_intermediate A path to a folder where the different intermediat
#'   file are saved
#' @param reference_window A name of the window to which we want to compare this
#'   h
#' as to be a combination between window_name and reerence name e.g:
#' clean_lookback_pre_covid_vaccine_1
#' @param strata_column_name A name of a strata column used to stratify the
#'   analysis
#' @param time_varying_table TO_BE_DEFINED
#' @param design Study design: `"scri"` (default) or `"sccs"`. With `"sccs"`
#'   the observation period of each individual is taken from
#'   `start_followup_criteria` (latest date) and `end_followup_criteria`
#'   (earliest date), `window_metadata` holds the exposure (risk) windows only,
#'   and the control windows are computed per individual as the observation
#'   period outside of the exposure windows (see
#'   [compute_control_windows()]). The control time before and after the
#'   exposure windows is pooled into one window named `control`, which is the
#'   default `reference_window`. The model is a conditional Poisson regression.
#' @export
#'
#' @details
#' The function performs several internal steps:
#' \itemize{
#' \item Validates that the structure and content of `study_population` and
#'   `window_metadata` are correctly defined
#'   \item Computes exposure and control windows based on the provided metadata
#'   \item Trims windows using censoring criteria from `end_followup_criteria`
#' }
#'
#' For `design = "sccs"` the analysis additionally
#' \itemize{
#'   \item derives the control windows of each individual from the observation
#'   period before windows are constructed (the id-level window metadata is
#'   saved as `sccs_window_metadata.csv` when `save_intermediate` is set),
#'   \item pools the control windows before and after exposure into `control`,
#'   \item does not require a `window_priority` (overlap rules between windows
#'   of different reference dates are only applied when one is given; it must
#'   then include `control_pre` and `control_post`),
#'   \item expects `only_first_date = FALSE` for recurrent events, because
#'   `TRUE` (the default) keeps only the first event of each individual.
#' }
#' The SCCS design assumes that the observation period does not depend on the
#' occurrence of the event.
#'
#' If needed, users can also run the validation helpers independently:
#' `validate_study_population()` and `validate_window_metadata()`.
#'
#' Note: The column name `int_censdate` is reserved for internal use. The
#' function will stop if it is included in `end_followup_criteria`.
#'
#' @return An object representing the cleaned set of windows for each individual
#'   (typically a `data.table`). The structure depends on downstream internal
#'   processing steps.
#'
#' @examples
#' \dontrun{
#' result <- scri(
#'   study_population = StudyPopulation,
#'   window_metadata = WindowMetadata,
#'   records_table = RecordsTable,
#'   reference_date_name = "covid_vaccine_1",
#'   start_followup_criteria = "op_start_date",
#'   end_followup_criteria = c("death_date", "general_end_fup")
#' )
#' }
#'
scri <- function(study_population,
                 window_metadata,
                 window_priority,
                 records_table,
                 time_varying_table = NULL,
                 reference_date_name,
                 reference_window,
                 start_followup_criteria,
                 end_followup_criteria,
                 strata_column_name = NULL,
                 only_first_date = TRUE,
                 save_intermediate = NULL,
                 design = c("scri", "sccs")) {
  design <- match.arg(design)
  if (design == "sccs") {
    if (missing(start_followup_criteria) || missing(end_followup_criteria)) {
      stop(paste0(
        "design = \"sccs\" needs `start_followup_criteria` and ",
        "`end_followup_criteria` to define the observation period"
      ))
    }
    if (missing(reference_window)) {
      reference_window <- "control"
    }
    if (missing(window_priority) || is.null(window_priority)) {
      # no overlap rules between the windows of different reference dates
      window_priority <- data.table::data.table(
        dose_n_window = character(),
        dose_n_plus_1_window = character(),
        priority = character()
      )
    }
    if (isTRUE(only_first_date)) {
      message(paste0(
        "design = \"sccs\" with only_first_date = TRUE keeps only the first ",
        "event of each individual. Use only_first_date = FALSE to analyse ",
        "recurrent events."
      ))
    }
  }
  # Check input
  if (!is.logical(only_first_date) || length(only_first_date) != 1) {
    stop("`only_first_date` must be a single logical (TRUE or FALSE).")
  }

  # Check that save_intermediate is either NULL or a valid existing directory
  # path
  if (!is.null(save_intermediate)) {
    if (!is.character(save_intermediate) || length(save_intermediate) != 1) {
      stop(paste0(
        "`save_intermediate` must be a single string ",
        "(path to a directory) or NULL."
      ))
    }
    if (!dir.exists(save_intermediate)) {
      stop(paste("Directory does not exist:", save_intermediate))
    }
  }
  # i create a temporary column called censdate, so be sure not to overwrite it
  if ("int_censdate" %in% end_followup_criteria) {
    stop("int_censdate is a protected column name")
  }

  # Check StudyPopulations dataset
  validate_study_population(
    data = study_population,
    reference_date_name = reference_date_name,
    strata_column_name = strata_column_name,
    extra_date_columns = c(start_followup_criteria, end_followup_criteria)
  )
  # Check WindowMetadataDataset
  validate_window_metadata(window_metadata)
  # Rename anchor names (on a copy, so the caller's table keeps its names)
  study_population <- data.table::copy(study_population)
  result_rename <- rename_anchor(study_population, reference_date_name)
  study_population <- result_rename$data
  reference_date_name <- result_rename$new_names

  # SCCS: the control windows depend on the observation period of each person,
  # so the (static) window metadata is first expanded to an id-level table
  if (design == "sccs") {
    window_metadata <- compute_control_windows(
      study_population = study_population,
      window_metadata = window_metadata,
      reference_date_name = reference_date_name,
      start_followup_criteria = start_followup_criteria,
      end_followup_criteria = end_followup_criteria
    )
    if (!is.null(save_intermediate)) {
      data.table::fwrite(
        window_metadata,
        file = file.path(save_intermediate, "sccs_window_metadata.csv")
      )
    }
  }

  # Compute windows for each person
  scri_computed_windows <- construct_window(
    study_population = study_population,
    window_metadata = window_metadata,
    reference_date_name = reference_date_name
  )
  if (!is.null(save_intermediate)) {
    data.table::fwrite(
      scri_computed_windows,
      file = file.path(save_intermediate, "scri_computed_windows.csv")
    )
  }
  # Validate computation of windows
  validate_construct_window(scri_computed_windows, window_metadata)
  # Trim windows with censoring criteria and overlapping windows
  scri_computed_windows_cleaned <- wrangle_window(
    sp_windows_object = scri_computed_windows,
    windows_priority = window_priority,
    censoring_dates = end_followup_criteria
  )
  if (!is.null(save_intermediate)) {
    data.table::fwrite(
      scri_computed_windows_cleaned,
      file = file.path(save_intermediate, "scri_computed_windows_cleaned.csv")
    )
  }

  # Identify the outcomes that occurred within each window after they have
  # been altered or cleaned.
  scri_indentified_records <- add_records(
    scri_computed_windows_cleaned, records_table, only_first_date
  )
  if (!is.null(save_intermediate)) {
    data.table::fwrite(
      scri_indentified_records,
      file = file.path(save_intermediate, "scri_indentified_records.csv")
    )
  }
  # TODO Add time-varying variables

  # QUESTIONS: WHEN SHALL THIS BE APPLIED? Before or after identitifying the
  # records that fall within the windows?
  if (!is.null(time_varying_table)) {
    scri_indentified_records <- apply_timevarying(
      scri_indentified_records, time_varying_table
    )
    if (!is.null(save_intermediate)) {
      data.table::fwrite(
        scri_indentified_records,
        file = file.path(
          save_intermediate, "scri_indentified_records_timevar.csv"
        )
      )
    }
  }

  # Add strata_columns to the results
  # SCCS: the control time before and after the exposure windows is one
  # baseline window
  pooled_windows <- NULL
  if (design == "sccs") {
    pooled_windows <- list(control = unname(sccs_control_window_names()))
  }
  SCRI_analytical_dataset <- prepare_analytical_dataset(
    scri_indentified_records,
    strata_column_name,
    only_first_date,
    pooled_windows = pooled_windows
  )
  if (!is.null(save_intermediate)) {
    data.table::fwrite(
      SCRI_analytical_dataset,
      file = file.path(save_intermediate, "SCRI_analytical_dataset.csv")
    )
  }

  # Apply analysis
  results_analysis <- apply_analysis(
    SCRI_analytical_dataset = SCRI_analytical_dataset,
    reference_date_name = reference_date_name,
    reference_window = reference_window,
    strata_column_name = strata_column_name,
    design = design
  )
  if (!is.null(save_intermediate)) {
    data.table::fwrite(
      results_analysis,
      file = file.path(save_intermediate, "results_analysis.csv")
    )
  }

  return(results_analysis)
}
