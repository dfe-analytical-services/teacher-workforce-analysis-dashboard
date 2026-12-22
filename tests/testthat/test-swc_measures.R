# =============================================================================
# Unit tests for the School Workforce Census (SWC) measures tab helpers
#   • swc_percent_accuracy()
#   • build_swc_measure_title()
#   • plot_swc_measures()
# =============================================================================

# Minimal long-format dataset matching the output of read_swc_*()

make_swc_df <- function(measure = "Qualified teacher entrant rate") {
  tidyr::expand_grid(
    breakdown = factor(c("Total", "Newly qualified entrants")),
    start_year = 2020:2024
  ) |>
    dplyr::mutate(
      measure = measure,
      academic_year = paste0(
        start_year,
        "/",
        substr(start_year + 1, 3, 4)
      ),
      value = ifelse(breakdown == "Total", 0.1, 0.05)
    )
}


# Tests for swc_percent_accuracy() --------------------------------------------------------------------------------

test_that("swc_percent_accuracy() uses 2 dp for vacancy rates and 1 dp otherwise", {
  expect_equal(swc_percent_accuracy(swc_measure_names[["vacancies"]]), 0.01)
  expect_equal(swc_percent_accuracy(swc_measure_names[["entrants"]]), 0.1)
  expect_equal(swc_percent_accuracy(swc_measure_names[["leavers"]]), 0.1)
})


# Tests for build_swc_measure_title() -----------------------------------------------------------------------------

test_that("build_swc_measure_title() describes the measure and year range", {
  expect_equal(
    build_swc_measure_title(make_swc_df()),
    "Qualified teacher entrant rate, 2020/21 to 2024/25"
  )
})

test_that("build_swc_measure_title() errors when required columns are missing", {
  expect_error(
    build_swc_measure_title(data.frame(measure = "x")),
    regexp = "missing required columns"
  )
})


# Tests for plot_swc_measures() -----------------------------------------------------------------------------------

test_that("plot_swc_measures() returns an interactive ggplot with a line per breakdown", {
  p <- plot_swc_measures(make_swc_df())

  expect_s3_class(p, "ggplot")

  layer_classes <- unlist(lapply(p$layers, function(x) class(x$geom)))

  # Interactive hover lines, plus standard lines and points
  expect_true(any(grepl("GeomInteractiveVline", layer_classes)))
  expect_true(any(grepl("GeomLine", layer_classes)))
  expect_true(any(grepl("GeomPoint", layer_classes)))

  # Title is built from the data
  expect_equal(
    p$labels$title,
    "Qualified teacher entrant rate, 2020/21 to 2024/25"
  )

  # The plot can be fully built
  expect_no_error(ggplot2::ggplot_build(p))
})

test_that("plot_swc_measures() ignores unused factor levels", {
  df <- make_swc_df()
  df$breakdown <- factor(
    as.character(df$breakdown),
    levels = c("Total", "Newly qualified entrants", "Unused level")
  )

  p <- plot_swc_measures(df)

  expect_no_error(ggplot2::ggplot_build(p))
})


# Tests for ratio measures (pupil to teacher ratios) --------------------------------------------------------------

test_that("swc_is_ratio() identifies the pupil to teacher ratio measures", {
  expect_true(swc_is_ratio(swc_measure_names[["ptr_qualified"]]))
  expect_true(swc_is_ratio(swc_measure_names[["ptr_all"]]))
  expect_false(swc_is_ratio(swc_measure_names[["vacancies"]]))
  expect_false(swc_is_ratio(swc_measure_names[["entrants"]]))
  expect_false(swc_is_ratio(swc_measure_names[["leavers"]]))
})

test_that("swc_value_labeller() formats rates as percentages and ratios as numbers", {
  expect_equal(
    swc_value_labeller(swc_measure_names[["entrants"]])(0.092),
    "9.2%"
  )
  expect_equal(
    swc_value_labeller(swc_measure_names[["vacancies"]])(0.0028),
    "0.28%"
  )
  expect_equal(
    swc_value_labeller(swc_measure_names[["ptr_qualified"]])(17.34),
    "17.3"
  )
})

test_that("plot_swc_measures() handles ratio measures and states the SWC source", {
  df <- make_swc_df(swc_measure_names[["ptr_qualified"]]) |>
    dplyr::mutate(value = ifelse(breakdown == "Total", 21.3, 17.3))

  p <- plot_swc_measures(df)

  expect_no_error(ggplot2::ggplot_build(p))

  # Y axis is a plain number scale rather than a percentage
  y_labels <- ggplot2::ggplot_build(p)$layout$panel_params[[1]]$y$get_labels()
  expect_false(any(grepl("%", y_labels)))

  # Source is stated on every SWC chart, including rates
  expect_match(p$labels$caption, "School Workforce Census", ignore.case = TRUE)
  expect_match(
    plot_swc_measures(make_swc_df())$labels$caption,
    "School Workforce Census",
    ignore.case = TRUE
  )
})


# Tests for value types, axis titles and counts -------------------------------------------------------------------

test_that("swc_value_type() classifies every SWC measure", {
  for (m in swc_measure_names) {
    expect_true(swc_value_type(m) %in% c("rate", "ratio"))
  }
  expect_equal(swc_value_type(swc_measure_names[["ptr_all"]]), "ratio")
  expect_equal(swc_value_type(swc_measure_names[["leavers"]]), "rate")

  expect_equal(swc_value_type(swc_quality_measure_names[["occasional"]]), "count")
  expect_equal(swc_value_type(swc_quality_measure_names[["in_service"]]), "rate")
  expect_equal(swc_value_type(swc_quality_measure_names[["qts"]]), "rate")
  expect_equal(swc_value_type(swc_subject_measure_names[["specialism"]]), "rate")
  expect_equal(swc_value_type(swc_subject_measure_names[["teaching_hours"]]), "count")
  expect_equal(swc_value_type(swc_subject_measure_names[["teachers_per_1000"]]), "ratio")
})

test_that("subject level measures name the overall subject and format values appropriately", {
  hours <- swc_subject_measure_names[["teaching_hours"]]
  per_1000 <- swc_subject_measure_names[["teachers_per_1000"]]

  expect_equal(swc_subject_overall, "All subjects")

  expect_equal(swc_value_digits(hours), 0)
  expect_equal(swc_value_digits(per_1000), 2)
  expect_equal(swc_value_labeller(hours)(3366165), "3,366,165")
  expect_equal(swc_value_labeller(per_1000)(0.08), "0.08")
  # Ratios elsewhere are still shown to 1 dp
  expect_equal(swc_value_labeller(swc_measure_names[["ptr_all"]])(17.34), "17.3")
})

test_that("every subject level measure lists its overall subject first in its subject list", {
  for (m in choices_subject_measure) {
    expect_equal(choices_subject_breakdown_by_measure[[m]][1], swc_subject_overall)
    expect_gt(length(choices_subject_breakdown_by_measure[[m]]), 1)
  }
})

test_that("swc_value_digits() and swc_value_labeller() handle counts", {
  occasional <- swc_quality_measure_names[["occasional"]]

  expect_equal(swc_value_digits(occasional), 0)
  expect_equal(swc_value_digits(swc_measure_names[["vacancies"]]), 2)
  expect_equal(swc_value_digits(swc_measure_names[["leavers"]]), 1)
  expect_equal(swc_value_digits(swc_measure_names[["ptr_all"]]), 1)

  expect_equal(swc_value_labeller(occasional)(16021), "16,021")
})

test_that("axis titles reflect the measure", {
  expect_equal(
    swc_x_axis_title(swc_quality_measure_names[["in_service"]]),
    "Academic year of qualification"
  )
  expect_equal(swc_x_axis_title(swc_measure_names[["leavers"]]), "Academic year")

  expect_equal(
    swc_y_axis_title(swc_measure_names[["leavers"]]),
    "Qualified teacher leaver rate (%)"
  )
  expect_equal(
    swc_y_axis_title(swc_quality_measure_names[["occasional"]]),
    "Headcount of occasional teachers"
  )
})

test_that("build_swc_measure_title() can name the selected breakdown", {
  expect_equal(
    build_swc_measure_title(
      make_swc_df(swc_subject_measure_names[["specialism"]]),
      breakdown_label = "Biology"
    ),
    "Specialism rate: Biology, 2020/21 to 2024/25"
  )
})

test_that("plot_swc_measures() handles counts and a named breakdown", {
  df <- make_swc_df(swc_quality_measure_names[["occasional"]]) |>
    dplyr::mutate(value = ifelse(breakdown == "Total", 16021, 5269))

  p <- plot_swc_measures(df, title_breakdown = "Total")

  expect_no_error(ggplot2::ggplot_build(p))
  expect_match(p$labels$title, "Headcount of occasional teachers: Total")

  y_labels <- ggplot2::ggplot_build(p)$layout$panel_params[[1]]$y$get_labels()
  expect_false(any(grepl("%", y_labels)))
})

test_that("PGITT measures use whole percentages, counts and the right axis titles", {
  expect_equal(swc_value_type(itt_measure_names[["trainees"]]), "count")
  expect_equal(swc_value_type(itt_measure_names[["need_met"]]), "rate")
  expect_equal(swc_value_type(itt_measure_names[["qts_teaching"]]), "rate")

  expect_equal(swc_value_digits(itt_measure_names[["need_met"]]), 0)
  expect_equal(swc_value_digits(itt_measure_names[["trainees"]]), 0)
  expect_equal(swc_value_labeller(itt_measure_names[["need_met"]])(1.28), "128%")

  expect_equal(
    swc_x_axis_title(itt_measure_names[["qts_teaching"]]),
    "Academic year of training"
  )
  expect_equal(
    swc_y_axis_title(itt_measure_names[["need_met"]]),
    "Performance against trainee need (%)"
  )
})

test_that("chart captions name the Initial Teacher Training Census or Initial Teacher Training Performance Profiles as the source", {
  expect_equal(swc_data_source(swc_measure_names[["leavers"]]), "School Workforce Census (SWC)")
  expect_equal(
    swc_data_source(swc_subject_measure_names[["teaching_hours"]]),
    "Teacher Workforce Model (TWM)"
  )
  expect_equal(
    swc_data_source(swc_subject_measure_names[["teachers_per_1000"]]),
    "Teacher Workforce Model (TWM)"
  )
  expect_equal(
    swc_data_source(swc_subject_measure_names[["specialism"]]),
    "School Workforce Census (SWC)"
  )

  need_met <- make_swc_df(itt_measure_names[["need_met"]]) |>
    dplyr::mutate(value = ifelse(breakdown == "Total", 0.8, 0.6))
  p <- plot_swc_measures(need_met)
  expect_match(p$labels$caption, "Initial Teacher Training Census")
  expect_match(p$labels$caption, "100% of need met")
  expect_no_error(ggplot2::ggplot_build(p))

  # 100% reference line is drawn, and the axis reaches it even if no value does
  expect_true(any(vapply(p$layers, function(x) inherits(x$geom, "GeomHline"), logical(1))))
  y_range <- ggplot2::ggplot_build(p)$layout$panel_params[[1]]$y.range
  expect_gte(max(y_range), 1)

  qts <- make_swc_df(itt_measure_names[["qts_teaching"]]) |>
    dplyr::mutate(value = 0.75)
  expect_match(plot_swc_measures(qts)$labels$caption, "Initial Teacher Training Performance Profiles")
})

test_that("in service chart labels the x axis as the year of qualification", {
  df <- make_swc_df(swc_quality_measure_names[["in_service"]]) |>
    dplyr::mutate(value = ifelse(breakdown == "Total", 0.86, 0.7))

  expect_equal(
    plot_swc_measures(df)$labels$x,
    "Academic year of qualification"
  )
})

test_that("plot_swc_measures() fixes the specialism rate y axis from 0% to 100%", {
  df <- make_swc_df(swc_subject_measure_names[["specialism"]]) |>
    dplyr::mutate(value = 0.3)

  p <- plot_swc_measures(df, title_breakdown = "Biology")

  expect_equal(
    ggplot2::ggplot_build(p)$layout$panel_params[[1]]$y.range[2] >= 1,
    TRUE
  )
  expect_equal(ggplot2::ggplot_build(p)$layout$panel_params[[1]]$y$breaks |> stats::na.omit() |> max(), 1)
})

test_that("plot_swc_measures() marks the change from TSM to TWM on the need met chart only", {
  need_met <- make_swc_df(itt_measure_names[["need_met"]]) |>
    dplyr::mutate(value = 0.9)
  trainees <- make_swc_df(itt_measure_names[["trainees"]]) |>
    dplyr::mutate(value = 1000)

  # make_swc_df() may not span the change, so build data that does
  span <- function(df) {
    years <- 2019:2024
    df |>
      dplyr::distinct(breakdown) |>
      tidyr::crossing(start_year = years) |>
      dplyr::mutate(
        measure = df$measure[1],
        academic_year = academic_year_label(start_year),
        value = df$value[1]
      )
  }

  vline_x <- function(p) {
    built <- ggplot2::ggplot_build(p)
    unlist(lapply(seq_along(p$layers), function(i) {
      if (inherits(p$layers[[i]]$geom, "GeomVline")) built$data[[i]]$xintercept
    }))
  }

  p_need <- plot_swc_measures(span(need_met))
  expect_no_error(ggplot2::ggplot_build(p_need))
  expect_match(p_need$labels$caption, "Teacher Supply Model")
  expect_true((itt_twm_first_year - 0.5) %in% vline_x(p_need))

  p_trainees <- plot_swc_measures(span(trainees))
  expect_no_match(p_trainees$labels$caption, "Teacher Supply Model")
})
