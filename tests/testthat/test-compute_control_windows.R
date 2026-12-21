sccs_population <- function() {
  data.table::data.table(
    id = c("1", "2", "3", "4", "5", "6"),
    anch_1 = as.Date(c(
      "2021-03-01", "2021-03-01", "2021-03-01", "2022-06-01", "2021-03-01",
      "2021-02-01"
    )),
    anch_2 = as.Date(c(NA, NA, NA, NA, NA, "2021-04-01")),
    op_start_date = as.Date(c(
      "2021-01-01", "2021-03-10", "2021-01-01", "2021-01-01", "2021-01-01",
      "2021-01-01"
    )),
    death_date = as.Date(NA),
    general_end_fup = as.Date(c(
      "2021-12-31", "2021-12-31", "2021-03-15", "2021-12-31", NA, "2021-12-31"
    ))
  )
}

sccs_metadata <- function() {
  data.table::data.table(
    outcome = "myo",
    window_name = "risk",
    start_window = 1,
    length_window = 28
  )
}

compute_sccs <- function(population = sccs_population()) {
  suppressWarnings(compute_control_windows(
    study_population = population,
    window_metadata = sccs_metadata(),
    reference_date_name = c("anch_1", "anch_2"),
    start_followup_criteria = "op_start_date",
    end_followup_criteria = c("death_date", "general_end_fup")
  ))
}

window_dates <- function(result, person, anchor, window, anchor_date) {
  keep <- result$id == person & result$reference_date_name == anchor &
    result$window_name == window
  row <- result[keep]
  list(
    start = anchor_date + row$start_window,
    end = anchor_date + row$start_window + row$length_window
  )
}

test_that("control windows span the observation period outside the risk window", {
  res <- compute_sccs()
  sp <- sccs_population()

  pre <- window_dates(res, "1", "anch_1", "control_pre", sp$anch_1[1])
  post <- window_dates(res, "1", "anch_1", "control_post", sp$anch_1[1])
  risk <- window_dates(res, "1", "anch_1", "risk", sp$anch_1[1])

  expect_equal(as.Date(pre[["start"]]), as.Date("2021-01-01"))
  expect_equal(as.Date(pre[["end"]]), as.Date(risk[["start"]]) - 1)
  expect_equal(as.Date(post[["start"]]), as.Date(risk[["end"]]) + 1)
  expect_equal(as.Date(post[["end"]]), as.Date("2021-12-31"))
  # offsets are relative to the reference date
  expect_equal(
    res[id == "1" & window_name == "control_pre"]$start_window,
    as.numeric(as.Date("2021-01-01") - sp$anch_1[1])
  )
})

test_that("windows are clipped to the observation period", {
  res <- compute_sccs()
  sp <- sccs_population()

  # observation starts after the risk window starts: no pre-control, risk
  # window starts on the first day of observation
  risk_2 <- window_dates(res, "2", "anch_1", "risk", sp$anch_1[2])
  expect_equal(as.Date(risk_2[["start"]]), as.Date("2021-03-10"))
  expect_false("control_pre" %in% res[id == "2"]$window_name)
  expect_true("control_post" %in% res[id == "2"]$window_name)

  # observation ends inside the risk window: no post-control
  risk_3 <- window_dates(res, "3", "anch_1", "risk", sp$anch_1[3])
  expect_equal(as.Date(risk_3[["end"]]), as.Date("2021-03-15"))
  expect_false("control_post" %in% res[id == "3"]$window_name)
  expect_true("control_pre" %in% res[id == "3"]$window_name)
})

test_that("individuals without usable windows or observation period are dropped", {
  # exposure after the end of observation: no window at all
  res <- compute_sccs()
  expect_equal(res[id == "4" & reference_date_name == "anch_1"]$id, character(0))
  expect_false(any(grepl("^control", res[id == "4"]$window_name)))

  # missing end of the observation period: warning and no windows
  expect_warning(
    compute_control_windows(
      sccs_population(), sccs_metadata(), c("anch_1", "anch_2"),
      "op_start_date", c("death_date", "general_end_fup")
    ),
    "no start and/or end of the observation period"
  )
  expect_false("5" %in% res$id)
})

test_that("several reference dates share one set of control windows", {
  res <- compute_sccs()
  sp <- sccs_population()

  # control windows only on the earliest reference date
  expect_equal(
    sort(unique(res[id == "6" & grepl("^control", window_name)]$reference_date_name)),
    "anch_1"
  )
  # risk windows exist for both reference dates
  expect_equal(
    sort(res[id == "6" & window_name == "risk"]$reference_date_name),
    c("anch_1", "anch_2")
  )
  risk_1 <- window_dates(res, "6", "anch_1", "risk", sp$anch_1[6])
  risk_2 <- window_dates(res, "6", "anch_2", "risk", sp$anch_2[6])
  pre <- window_dates(res, "6", "anch_1", "control_pre", sp$anch_1[6])
  post <- window_dates(res, "6", "anch_1", "control_post", sp$anch_1[6])
  expect_equal(as.Date(pre[["end"]]), as.Date(risk_1[["start"]]) - 1)
  # control_post follows the risk window of the *last* reference date
  expect_equal(as.Date(post[["start"]]), as.Date(risk_2[["end"]]) + 1)
})

test_that("control windows never overlap the exposure windows", {
  res <- compute_sccs()
  sp <- sccs_population()
  ref_dates <- data.table::melt(
    sp, id.vars = "id", measure.vars = c("anch_1", "anch_2"),
    variable.name = "reference_date_name", value.name = "ref"
  )
  ref_dates[, reference_date_name := as.character(reference_date_name)]
  res <- merge(res, ref_dates, by = c("id", "reference_date_name"))
  res <- res[!is.na(ref)]
  res[, `:=`(start = ref + start_window, end = ref + start_window + length_window)]
  for (i in unique(res$id)) {
    x <- res[id == i]
    ctrl <- x[grepl("^control", window_name)]
    exposed <- x[!grepl("^control", window_name)]
    for (a in seq_len(nrow(ctrl))) {
      for (b in seq_len(nrow(exposed))) {
        expect_true(
          ctrl$end[a] < exposed$start[b] || ctrl$start[a] > exposed$end[b]
        )
      }
    }
  }
})

test_that("compute_control_windows validates its input", {
  expect_error(
    compute_control_windows(
      sccs_population(),
      data.table::data.table(
        outcome = "myo", window_name = c("risk", "control"),
        start_window = c(1, -100), length_window = c(28, 99)
      ),
      "anch_1", "op_start_date", "general_end_fup"
    ),
    "must not contain the window"
  )
  bad <- sccs_population()
  bad[1, general_end_fup := as.Date("2020-01-01")]
  expect_error(
    compute_control_windows(
      bad, sccs_metadata(), "anch_1", "op_start_date", "general_end_fup"
    ),
    "starts after it ends"
  )
  expect_error(
    compute_control_windows(
      sccs_population(), sccs_metadata(), "anch_1", "not_a_column",
      "general_end_fup"
    ),
    "missing required columns"
  )
  dup <- rbind(sccs_population(), sccs_population()[1])
  expect_error(
    compute_control_windows(
      dup, sccs_metadata(), "anch_1", "op_start_date", "general_end_fup"
    ),
    "one row per individual"
  )
})

test_that("get_observation_period uses latest start and earliest end", {
  sp <- data.table::data.table(
    id = "1",
    s1 = as.Date("2021-01-01"), s2 = as.Date("2021-02-01"),
    e1 = as.Date("2021-12-31"), e2 = as.Date("2021-10-01"), e3 = as.Date(NA)
  )
  obs <- get_observation_period(sp, c("s1", "s2"), c("e1", "e2", "e3"))
  expect_equal(obs$obs_start, as.Date("2021-02-01"))
  expect_equal(obs$obs_end, as.Date("2021-10-01"))
})

test_that("construct_window accepts the id-level control window metadata", {
  sp <- sccs_population()
  meta <- sccs_metadata()
  meta_before <- data.table::copy(meta)
  id_meta <- compute_sccs(sp)
  out <- construct_window(sp, id_meta, c("anch_1", "anch_2"))

  expect_true(all(c(
    "start_control_pre", "end_control_pre", "start_control_post",
    "end_control_post", "start_risk", "end_risk"
  ) %in% names(out)))
  row <- out[id == "1" & reference_date_name == "anch_1"]
  expect_equal(row$start_control_pre, as.Date("2021-01-01"))
  expect_equal(row$end_control_pre, row$start_risk - 1)
  expect_equal(row$start_control_post, row$end_risk + 1)
  expect_equal(row$end_control_post, as.Date("2021-12-31"))
  # a window that is empty for this individual is NA, not dropped
  row_2 <- out[id == "2" & reference_date_name == "anch_1"]
  expect_true(is.na(row_2$start_control_pre))

  # the metadata of the caller is not modified by reference
  construct_window(sp, meta, c("anch_1", "anch_2"))
  expect_equal(meta, meta_before)
})
