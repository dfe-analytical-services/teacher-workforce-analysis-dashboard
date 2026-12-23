test_that("build_latest_year_summary uses the latest and previous year in the data", {
  df <- data.frame(
    measure = "Headcount of occasional teachers",
    breakdown = "Total",
    academic_year = c("2023/24", "2024/25", "2025/26"),
    start_year = 2023:2025,
    value = c(15000, 16000, 18000)
  )

  expect_equal(
    build_latest_year_summary(df),
    "In 2025/26 the headcount of occasional teachers was 18,000. This is 2,000 (12.5%) higher than the previous year (2024/25: 16,000)."
  )

  # Adding a later year changes the text, so nothing is hardcoded
  df_next <- rbind(
    df,
    data.frame(
      measure = "Headcount of occasional teachers",
      breakdown = "Total",
      academic_year = "2026/27",
      start_year = 2026L,
      value = 17000
    )
  )

  expect_match(build_latest_year_summary(df_next), "^In 2026/27 .*1,000 \\(5.6%\\) lower .*\\(2025/26: 18,000\\)")
})

test_that("build_latest_year_summary describes rates in percentage points", {
  df <- data.frame(
    measure = "Qualified teacher entrant rate",
    breakdown = "Total",
    academic_year = c("2024/25", "2025/26"),
    start_year = 2024:2025,
    value = c(0.092, 0.091)
  )

  expect_match(build_latest_year_summary(df), "0.1 percentage points lower")
})

test_that("build_latest_year_summary only summarises the total when one exists", {
  df <- expand.grid(
    breakdown = c("Biology", "All subjects", "Chemistry"),
    start_year = 2023:2024,
    stringsAsFactors = FALSE
  )
  df$measure <- "Teaching hours"
  df$academic_year <- academic_year_label(df$start_year)
  df$value <- 1000 + df$start_year

  out <- build_latest_year_summary(df)
  expect_length(out, 1)
  expect_null(names(out))
})

test_that("build_latest_year_summary gives one named line per breakdown without a total", {
  df <- expand.grid(
    breakdown = c("Primary", "Secondary"),
    start_year = 2023:2024,
    stringsAsFactors = FALSE
  )
  df$measure <- "Number of PGITT trainees"
  df$academic_year <- academic_year_label(df$start_year)
  df$value <- c(100, 200, 110, 190)

  out <- build_latest_year_summary(df)
  expect_named(out, c("Primary", "Secondary"))
  expect_match(out[["Primary"]], "higher")
  expect_match(out[["Secondary"]], "lower")
})

test_that("build_latest_year_summary handles missing previous year and empty data", {
  df <- data.frame(
    measure = "Teaching hours",
    breakdown = "All subjects",
    academic_year = "2024/25",
    start_year = 2024L,
    value = 1000
  )

  expect_match(build_latest_year_summary(df), "no data for the previous year")
  expect_equal(build_latest_year_summary(df[0, ]), character(0))
})
