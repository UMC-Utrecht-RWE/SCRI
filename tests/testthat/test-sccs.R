# Population in which every individual has the same observation period and the
# same exposure window relative to the reference date, so that the conditional
# Poisson estimate has a closed form:
# IRR = (events in risk / events in control) * (control time / risk time)
sccs_closed_form_population <- function(n = 30) {
  ref <- as.Date("2021-06-01") + seq_len(n)
  data.table::data.table(
    id = as.character(seq_len(n)),
    covid_vaccine_1 = ref,
    op_start_date = ref - 100,
    general_end_fup = ref + 200,
    death_date = as.Date(NA)
  )
}

sccs_closed_form_metadata <- function() {
  data.table::data.table(
    outcome = "myo", window_name = "risk", start_window = 1, length_window = 28
  )
}

run_sccs <- function(records, only_first_date, save_intermediate = NULL,
                     population = sccs_closed_form_population()) {
  suppressMessages(scri(
    study_population = population,
    window_metadata = sccs_closed_form_metadata(),
    records_table = records,
    reference_date_name = "covid_vaccine_1",
    start_followup_criteria = "op_start_date",
    end_followup_criteria = c("death_date", "general_end_fup"),
    only_first_date = only_first_date,
    save_intermediate = save_intermediate,
    design = "sccs"
  ))
}

# day offsets from the reference date: 1..29 risk, <= 0 pre, >= 30 post
sccs_records <- function(population, offsets, ids = population$id) {
  data.table::data.table(
    id = ids,
    date = population$covid_vaccine_1[match(ids, population$id)] + offsets,
    value = 1,
    outcome = "myo"
  )
}

test_that("scri(design = 'sccs') returns the closed-form conditional estimate", {
  pop <- sccs_closed_form_population()
  # 10 events in the risk window, 20 in the control time (pre and post)
  records <- sccs_records(pop, c(rep(10, 10), rep(-50, 10), rep(100, 10)))
  res <- run_sccs(records, only_first_date = TRUE)

  expect_equal(res$n_event_risk, 10)
  expect_equal(res$n_event_control, 20)
  # control_pre (100 days) and control_post (170 days) are pooled
  expect_equal(res$time_control, 30 * 270)
  expect_equal(res$time_risk, 30 * 28)
  expect_equal(res$irr_risk_vs_control, (10 / 20) * (270 / 28), tolerance = 1e-6)
  expect_true(res$irr_risk_vs_control_lowci < res$irr_risk_vs_control)
  expect_true(res$irr_risk_vs_control_upci > res$irr_risk_vs_control)
})

test_that("only events in the control time before or after exposure both count", {
  pop <- sccs_closed_form_population()
  pre_only <- sccs_records(pop, c(rep(10, 10), rep(-50, 20)))
  post_only <- sccs_records(pop, c(rep(10, 10), rep(100, 20)))
  res_pre <- run_sccs(pre_only, TRUE)
  res_post <- run_sccs(post_only, TRUE)
  expect_equal(res_pre$irr_risk_vs_control, res_post$irr_risk_vs_control)
})

test_that("sccs handles recurrent events with only_first_date = FALSE", {
  pop <- sccs_closed_form_population(20)
  # ids 1-12 have a risk event and a control event, ids 13-20 two control
  # events: 12 events in risk and 28 in control in total
  records <- rbind(
    sccs_records(pop, rep(10, 12), ids = pop$id[1:12]),
    sccs_records(pop, rep(100, 12), ids = pop$id[1:12]),
    sccs_records(pop, rep(-50, 8), ids = pop$id[13:20]),
    sccs_records(pop, rep(110, 8), ids = pop$id[13:20])
  )
  res <- run_sccs(records, only_first_date = FALSE)
  expect_equal(res$n_event_risk, 12)
  expect_equal(res$n_event_control, 12 + 16)
  expect_equal(
    res$irr_risk_vs_control, (12 / 28) * (270 / 28),
    tolerance = 1e-6
  )
  # the same data analysed as first events only differ
  res_first <- run_sccs(records, only_first_date = TRUE)
  expect_false(isTRUE(all.equal(
    res$irr_risk_vs_control, res_first$irr_risk_vs_control
  )))
})

test_that("scri(design = 'sccs') needs no window_priority or reference_window", {
  pop <- sccs_closed_form_population(12)
  records <- sccs_records(pop, c(rep(10, 4), rep(-50, 4), rep(100, 4)))
  expect_no_error(run_sccs(records, TRUE, population = pop))
  expect_message(
    scri(
      pop, sccs_closed_form_metadata(),
      records_table = records, reference_date_name = "covid_vaccine_1",
      start_followup_criteria = "op_start_date",
      end_followup_criteria = "general_end_fup", design = "sccs"
    ),
    "keeps only the first event"
  )
})

test_that("scri(design = 'sccs') works with a single end-of-follow-up column", {
  pop <- sccs_closed_form_population(12)
  records <- sccs_records(pop, c(rep(10, 4), rep(-50, 4), rep(100, 4)))
  res <- suppressMessages(scri(
    pop, sccs_closed_form_metadata(),
    records_table = records, reference_date_name = "covid_vaccine_1",
    start_followup_criteria = "op_start_date",
    end_followup_criteria = "general_end_fup", design = "sccs"
  ))
  expect_equal(res$time_control, 12 * 270)
})

test_that("scri(design = 'sccs') saves the id-level window metadata", {
  pop <- sccs_closed_form_population(12)
  records <- sccs_records(pop, c(rep(10, 4), rep(-50, 4), rep(100, 4)))
  dir <- tempfile("sccs")
  dir.create(dir)
  run_sccs(records, TRUE, save_intermediate = dir, population = pop)
  expect_true(file.exists(file.path(dir, "sccs_window_metadata.csv")))
  meta <- data.table::fread(file.path(dir, "sccs_window_metadata.csv"))
  expect_true(all(
    c("id", "reference_date_name", "window_name", "start_window", "length_window") %in%
      names(meta)
  ))
  expect_setequal(unique(meta$window_name), c("risk", "control_pre", "control_post"))
})

test_that("scri(design = 'sccs') requires the follow-up criteria", {
  pop <- sccs_closed_form_population(12)
  records <- sccs_records(pop, rep(10, 12))
  expect_error(
    scri(
      pop, sccs_closed_form_metadata(),
      records_table = records, reference_date_name = "covid_vaccine_1",
      design = "sccs"
    ),
    "observation period"
  )
  expect_error(
    scri(
      pop, sccs_closed_form_metadata(),
      records_table = records, reference_date_name = "covid_vaccine_1",
      start_followup_criteria = "op_start_date",
      end_followup_criteria = "general_end_fup", design = "other"
    ),
    "should be one of"
  )
})

test_that("scri() does not rename columns of the caller's study population", {
  pop <- sccs_closed_form_population(12)
  records <- sccs_records(pop, c(rep(10, 4), rep(-50, 4), rep(100, 4)))
  before <- data.table::copy(pop)
  run_sccs(records, TRUE, population = pop)
  expect_equal(pop, before)
})

test_that("scri() defaults to the SCRI design", {
  expect_equal(eval(formals(scri)$design)[1], "scri")
})

# pooling --------------------------------------------------------------------
test_that("prepare_analytical_dataset pools windows", {
  records <- data.table::data.table(
    id = "1", reference_date_name = "anch_1", outcome = "myo",
    window_name = c("control_pre", "control_post", "risk"),
    window_length = c(100L, 170L, 28L),
    date = as.Date(c("2021-01-01", "2021-09-01", NA))
  )
  pooled <- list(control = c("control_pre", "control_post"))

  all_events <- prepare_analytical_dataset(
    data.table::copy(records), only_first_date = FALSE, pooled_windows = pooled
  )
  expect_setequal(all_events$window_name, c("control", "risk"))
  expect_equal(all_events[window_name == "control"]$window_length, 270)
  expect_equal(all_events[window_name == "control"]$event, 2)
  expect_equal(all_events[window_name == "risk"]$window_length, 28)

  first_only <- prepare_analytical_dataset(
    data.table::copy(records), only_first_date = TRUE, pooled_windows = pooled
  )
  expect_equal(first_only[window_name == "control"]$event, 1L)

  expect_equal(
    prepare_analytical_dataset(data.table::copy(records), NULL, FALSE),
    prepare_analytical_dataset(
      data.table::copy(records), NULL, FALSE, pooled_windows = NULL
    )
  )
  expect_error(
    prepare_analytical_dataset(
      data.table::copy(records), NULL, FALSE, pooled_windows = c("control_pre")
    ),
    "named list"
  )
})

# analysis -------------------------------------------------------------------
test_that("expand_events_conditional_poisson gives one stratum per event", {
  dat <- data.table::data.table(
    id = c("1", "1", "2", "2", "3", "3"),
    window_name = rep(c("control", "risk"), 3),
    event = c(0, 2, 1, 0, 0, 0),
    log_length = log(c(270, 28, 270, 28, 270, 28))
  )
  out <- expand_events_conditional_poisson(dat)
  # 3 events -> 3 strata with both windows each; id 3 has no events
  expect_equal(nrow(out), 6)
  expect_equal(length(unique(out$stratum_id)), 3)
  expect_false("3" %in% out$id)
  expect_true(all(out[, sum(event), by = stratum_id]$V1 == 1))
})

test_that("zero-length windows no longer break the model", {
  dat <- data.table::data.table(
    id = rep(as.character(1:20), each = 3),
    outcome = "myo",
    reference_date_name = "anch_1",
    window_name = rep(c("control", "risk", "washout"), 20),
    window_length = rep(c(100L, 30L, 0L), 20),
    event = 0L
  )
  dat[window_name == "risk" & id %in% as.character(1:6), event := 1L]
  dat[window_name == "control" & id %in% as.character(7:20), event := 1L]
  res <- apply_analysis(dat, "anch_1", "control")
  expect_true(res$irr_risk_vs_control > 0)
  expect_false(res$irr_risk_vs_control == -88)
})

# model defaults ---------------------------------------------------------------
test_that("get_DefaultModels is design specific", {
  expect_equal(get_DefaultModels("scri"), "log_reg")
  expect_equal(get_DefaultModels("sccs"), "log_reg")
  expect_equal(get_DefaultModels(), "log_reg")
  expect_error(get_DefaultModels("nope"), "No default model")
  expect_message(validate_model_name(NULL, "sccs"), "Model name empty")
})

# wrangle_window ---------------------------------------------------------------
test_that("wrangle_window accepts windows that are NA for some individuals", {
  sp_obj <- data.table::data.table(
    id = c("1", "2", "3"),
    outcome = "myo",
    t0 = "anch_1",
    t0_date = as.Date(c("2021-03-01", "2021-03-01", "2021-03-01")),
    start_control_pre = as.Date(c("2021-01-01", NA, "2021-01-01")),
    end_control_pre = as.Date(c("2021-03-01", NA, "2021-03-01")),
    start_risk = as.Date(c("2021-03-02", "2021-03-10", "2021-03-02")),
    end_risk = as.Date(c("2021-03-30", "2021-03-30", "2021-03-15")),
    start_control_post = as.Date(c("2021-03-31", "2021-03-31", NA)),
    end_control_post = as.Date(c("2021-12-31", "2021-12-31", NA)),
    general_end_fup = as.Date(c("2021-12-31", "2021-12-31", "2021-03-15"))
  )
  no_rules <- data.table::data.table(
    dose_n_window = character(), dose_n_plus_1_window = character(),
    priority = character()
  )
  out <- wrangle_window(
    sp_obj,
    censoring_dates = "general_end_fup", windows_priority = no_rules
  )
  expect_equal(out$end_risk[3], as.Date("2021-03-15"))
  expect_true(is.na(out$start_control_pre[2]))
})

test_that("wrangle_window still rejects inconsistent window ordering", {
  sp_obj <- data.table::data.table(
    id = c("1", "2"),
    outcome = "myo",
    t0 = "anch_1",
    t0_date = as.Date(c("2021-03-01", "2021-03-01")),
    start_a = as.Date(c("2021-01-01", "2021-05-01")),
    end_a = as.Date(c("2021-01-10", "2021-05-10")),
    start_b = as.Date(c("2021-02-01", "2021-04-01")),
    end_b = as.Date(c("2021-02-10", "2021-04-10")),
    general_end_fup = as.Date(c("2021-12-31", "2021-12-31"))
  )
  no_rules <- data.table::data.table(
    dose_n_window = character(), dose_n_plus_1_window = character(),
    priority = character()
  )
  expect_error(
    wrangle_window(
      sp_obj, censoring_dates = "general_end_fup", windows_priority = no_rules
    ),
    "same ordering of windows"
  )
})

test_that("wrangle_window censors with a single censoring column", {
  sp_obj <- data.table::data.table(
    id = "1", outcome = "myo", t0 = "anch_1", t0_date = as.Date("2021-03-01"),
    start_risk = as.Date("2021-03-02"), end_risk = as.Date("2021-03-30"),
    general_end_fup = as.Date("2021-03-15")
  )
  no_rules <- data.table::data.table(
    dose_n_window = character(), dose_n_plus_1_window = character(),
    priority = character()
  )
  out <- wrangle_window(
    sp_obj, censoring_dates = "general_end_fup", windows_priority = no_rules
  )
  expect_equal(out$end_risk, as.Date("2021-03-15"))
})
