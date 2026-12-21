#' Compute Summary Statistics for SCRI Model
#'
#' Computes count-based metrics and unadjusted incidence rate ratios (IRRs)
#' for each exposure window in a Self Controlled Risk Interval Analysis (SCRI)
#' framework. Uses conditional
#' logistic regression to estimate IRRs, comparing event rates across windows.
#'
#' @param SCRI_analytical_dataset A `data.table` containing the analytical
#' dataset,
#' including the `event`, `length`, `window_name`, and `person_id` columns.
#' @param reference_window A character string naming the reference window name
#' @param i_outcome A character string naming the AESI or i_outcome of interest.
#' @param design Study design, `"scri"` (default) or `"sccs"`. For `"sccs"` the
#'   model is a conditional Poisson regression: every event is expanded to a
#'   stratum that contains all windows of the individual, which gives the SCCS
#'   likelihood also when an individual has more than one event.
#'
#' @return A named vector containing event counts, person-time, and IRR
#' estimates
#' (with confidence intervals) for each comparison window.
#'
#' @details This function assumes a reference window named `"control"`. If
#' there are no events in either the reference or comparison window, or if
#' model fitting fails,
#' a placeholder value of -88 is returned. Windows of length zero have no
#' finite offset and are left out of the model.
#'
#' @export
#'
compute_scri_stats <- function(SCRI_analytical_dataset,
                               reference_window,
                               i_outcome,
                               design = "scri") {
  design <- match.arg(design, c("scri", "sccs"))
  # Get unique window names from the dataset
  unique_windows <- unique(SCRI_analytical_dataset$window_name)

  # Create an empty list to store results
  count_res <- list("outcome" = i_outcome)

  # ======== COUNT ========#
  # Loop through each window name and calculate statistics
  for (window in unique_windows) {
    window_data <- SCRI_analytical_dataset[
      SCRI_analytical_dataset$window_name == window,
    ]

    # Calculate statistics for this window
    n_event <- sum(window_data$event)
    length_col <- if ("window_length" %in% names(window_data)) {
      "window_length"
    } else {
      "length"
    }
    time_sum <- sum(window_data[[length_col]])

    # Store results with dynamic names
    count_res[[paste0("n_event_", window)]] <- n_event
    count_res[[paste0("time_", window)]] <- time_sum
  }

  # ======== UNADJUSTED IRR ========#
  # create model statements
  crudemodel_chr <- as.formula(
    paste0("event ~ window_name + strata(id) + offset(log_length)")
  )

  # compute crude/unadjusted model
  clean_data <- na.omit(
    SCRI_analytical_dataset[, c("id", "window_name", "event", "log_length")]
  )
  # windows without time at risk have no finite offset (log(0) = -Inf), which
  # makes the conditional model fail for all other windows as well
  clean_data <- clean_data[is.finite(log_length)]

  # Reference window must be the baseline level for IRRs to be relative to it
  if (reference_window %in% clean_data$window_name) {
    clean_data[, window_name := stats::relevel(
      factor(window_name),
      ref = reference_window
    )]
  }

  if (design == "sccs") {
    clean_data <- expand_events_conditional_poisson(clean_data)
    crudemodel_chr <- as.formula(
      "event ~ window_name + strata(stratum_id) + offset(log_length)"
    )
  }

  crmod <- log_reg(crudemodel_chr, "crude", i_outcome, clean_data)

  # Let's say we're comparing each window against a reference window
  comparison_windows <- setdiff(unique_windows, reference_window)

  # Create an empty list to store results
  all_results <- list()

  # Process each comparison window
  for (comp_window in comparison_windows) {
    # Get the event counts for this comparison
    n_event_comp <- count_res[paste0("n_event_", comp_window)][[1]]
    n_event_ref <- count_res[paste0("n_event_", reference_window)][[1]]

    if (n_event_comp == 0 || n_event_ref == 0) {
      print(paste0(
        "[SCRI] No events in ", comp_window, " or ", reference_window,
        " windows for ", i_outcome
      ))
      window_res <- list()
      window_res[[paste0("irr_", comp_window, "_vs_", reference_window)]] <- -88
      window_res[[paste0(
        "irr_", comp_window, "_vs_", reference_window, "_lowci"
      )]] <- -88
      window_res[[paste0(
        "irr_", comp_window, "_vs_", reference_window, "_upci"
      )]] <- -88
    } else if (is.character(crmod)) {
      # If this is character string then a warning or error has occurred
      print(paste0(
        "[SCRI] for ", comp_window, " vs ", reference_window, " model, ",
        i_outcome, " model fit returns ", crmod
      ))
      window_res <- list()
      window_res[[paste0("irr_", comp_window, "_vs_", reference_window)]] <- -88
      window_res[[paste0(
        "irr_", comp_window, "_vs_", reference_window, "_lowci"
      )]] <- -88
      window_res[[paste0(
        "irr_", comp_window, "_vs_", reference_window, "_upci"
      )]] <- -88
    } else { # Otherwise, compute summary statistics
      ci <- summary(crmod)$conf.int
      row_name <- paste0("window_name", comp_window)
      ci <- if (row_name %in% rownames(ci)) {
        ci[row_name, , drop = TRUE]
      } else {
        rep(-88, 4)
      }
      if (any(!is.finite(ci))) ci[] <- -88

      window_res <- list()
      window_res[[paste0(
        "irr_", comp_window, "_vs_", reference_window
      )]] <- unname(ci[1])
      window_res[[paste0(
        "irr_", comp_window, "_vs_", reference_window, "_lowci"
      )]] <- unname(ci[3])
      window_res[[paste0(
        "irr_", comp_window, "_vs_", reference_window, "_upci"
      )]] <- unname(ci[4])
    }

    # Add results to the main results list
    all_results <- c(all_results, window_res)
  }


  fin_res <- c(
    count_res,
    unlist(all_results)
  )

  return(fin_res)
}


log_reg <- function(model_formula, model_type, outcome, data) {
  tryCatch(
    {
      survival::clogit(formula = model_formula, data = data)
    },
    error = function(cond) {
      paste(
        "Model fitting returning error for ", model_type, " model, ",
        outcome
      )
      conditionMessage(cond)
    },
    warning = function(cond) {
      paste(
        "Model fitting returning warning for ", model_type, " model, ",
        outcome
      )
      conditionMessage(cond)
    }
  )
}

#' Expand events for the conditional Poisson (SCCS) likelihood
#'
#' The SCCS likelihood of an individual is the multinomial likelihood of its
#' events over the windows, with probabilities proportional to the incidence
#' rate of a window times its length. It is obtained from a conditional logistic
#' regression by giving every event its own stratum, containing all windows of
#' the individual, in which only the window of that event is the "case". This
#' also handles windows with more than one event.
#'
#' @param data A `data.table` with the columns `id`, `window_name`, `event`
#'   (number of events) and `log_length`.
#' @return A `data.table` with the columns `id`, `stratum_id`, `window_name`,
#'   `event` (0/1) and `log_length`. Individuals without events are dropped, as
#'   they do not contribute to the conditional likelihood.
#' @keywords internal
expand_events_conditional_poisson <- function(data) {
  data <- data.table::copy(data.table::as.data.table(data))
  data[, row_id := .I]
  cases <- data[event > 0]
  if (nrow(cases) == 0) {
    data[, stratum_id := id]
    return(data[, c("id", "stratum_id", "window_name", "event", "log_length"),
      with = FALSE
    ])
  }
  cases <- cases[rep(seq_len(.N), as.integer(event))][, list(id, case_row = row_id)]
  cases[, stratum_id := .I]
  expanded <- merge(
    cases,
    data[, list(id, row_id, window_name, log_length)],
    by = "id", allow.cartesian = TRUE
  )
  expanded[, event := as.integer(row_id == case_row)]
  expanded[, c("id", "stratum_id", "window_name", "event", "log_length"),
    with = FALSE
  ]
}
