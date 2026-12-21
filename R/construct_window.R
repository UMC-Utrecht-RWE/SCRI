#' Compute start and end window dates for each individual in a study population
#' based on metadata info. First step of the SCRI pipeline
#'
#' @param study_population data frame containing one row per unit of
#'   observation, reference date column specified in window_metadata, any other
#'   information
#' @param window_metadata metadatat file specifying window names/types,
#'   reference date columns, start and length of windows (see details). Either
#'   a static table (the same offsets for everyone, crossed with every
#'   reference date), or an id-level table that also has the `id_column` and a
#'   `reference_date_name` column, as returned by [compute_control_windows()],
#'   in which case each individual gets its own offsets.
#' @param reference_date_name A character vector indicating which column(s) in
#'   the study population to use as index date(s).
#' @param id_column column name identifying the unique unit of observation in
#'   the study population
#'
#' @export
#' @return a data.table object with the same columns as study_population, plus
#'   start_ and end_ window dates for each window type supplied in
#'   window_metadata
#' @importFrom data.table :=

construct_window <- function(study_population,
                             window_metadata,
                             reference_date_name,
                             id_column = "id") {
  studypop_long <- data.table::melt(study_population,
    id.vars = id_column,
    measure.vars = unique(reference_date_name),
    variable.name = c("reference_date_name"),
    value.name = "reference_date",
    unique = TRUE
  )
  # add back columns
  studypop_long <- data.table::merge.data.table(
    studypop_long, study_population,
    by = id_column
  )

  # work on a copy: the metadata is modified below and must not change in the
  # caller's environment
  window_metadata <- data.table::copy(data.table::as.data.table(window_metadata))

  if (id_column %in% names(window_metadata)) {
    # id-level metadata (e.g. person-specific SCCS control windows): merge on
    # the individual and the reference date instead of crossing
    required_cols <- c(
      "reference_date_name", "outcome", "window_name",
      "start_window", "length_window"
    )
    missing_cols <- setdiff(required_cols, names(window_metadata))
    if (length(missing_cols) > 0) {
      stop(paste0(
        "id-level window_metadata is missing required columns: ",
        paste(missing_cols, collapse = ", ")
      ))
    }
    studypop_long <- data.table::merge.data.table(
      studypop_long, window_metadata,
      by = c(id_column, "reference_date_name"), allow.cartesian = TRUE
    )
  } else {
    # Convert to data.table
    reference_date_table <- data.table::data.table(reference_date_name)
    # Add a dummy key column to both
    reference_date_table[, key := 1]
    window_metadata[, key := 1]

    # Now perform the cross join
    window_metadata <- data.table::merge.data.table(
      window_metadata,
      reference_date_table,
      by = "key", # This means no matching columns (cross join)
      allow.cartesian = TRUE
    )
    window_metadata[, key := NULL]

    # merge with scri metadata to get the window information
    studypop_long <- data.table::merge.data.table(studypop_long, window_metadata,
      by = c("reference_date_name"), allow.cartesian = TRUE
    )
  }

  # calculate start and end date of each window
  studypop_long[, start := reference_date + as.numeric(start_window)]
  studypop_long[, end := start + as.numeric(length_window)]

  # Keep one row per dose/reference date so downstream wrangling can compare
  # consecutive doses ordered by t0_date.
  studypop_long[, t0_date := reference_date]

  studypop_wide <- data.table::dcast(
    studypop_long,
    formula = as.formula(paste(
      id_column,
      "+ outcome + reference_date_name + t0_date ~ window_name"
    )),
    value.var = c("start", "end")
  )

  # then merge with the input object
  reference_cols_to_drop <- intersect(
    reference_date_name, names(study_population)
  )
  study_population_no_ref <- study_population[
    , setdiff(names(study_population), reference_cols_to_drop),
    with = FALSE
  ]
  studypop_wide_output <- data.table::merge.data.table(
    study_population_no_ref, studypop_wide,
    by = id_column, all.x = TRUE
  )

  # return output
  return(studypop_wide_output)
}
