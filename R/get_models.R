#' List Available SCRI Models
#'
#' This function returns a data frame of valid SCRI models along with their
#' descriptions.
#'
#' @return A data frame of available models
#' @export
get_ValidModels <- function() {
  # Get the loaded data from the package namespace
  ValidModels <- get("ValidModels", envir = asNamespace("SCRI"))

  return(ValidModels)
}

#' Get Default Model for a Study Design
#'
#' This function returns the default model name used in the analysis of a
#' self-controlled design.
#'
#' @param design Study design, one of the `design_name` values of
#'   `DefaultModels` (`"scri"` or `"sccs"`). Default is `"scri"`.
#'
#' @return A character string with the default model name.
#' @keywords internal
#'
get_DefaultModels <- function(design = "scri") {
  # Get the loaded data from the package namespace
  DefaultModels <- get("DefaultModels", envir = asNamespace("SCRI"))

  # Extract the default model for the requested design
  if ("design_name" %in% names(DefaultModels)) {
    default_model <- DefaultModels[
      DefaultModels$design_name == design, "model_name"
    ]
  } else {
    # Fallback: assume first row is the default if design_name column
    # doesn't exist
    default_model <- DefaultModels$model_name[1]
  }

  if (length(default_model) == 0) {
    stop(paste0("No default model is configured for ", toupper(design)))
  }
  return(default_model)
}
