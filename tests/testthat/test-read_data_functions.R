# =============================================================================
# Unit tests for data-loading / preprocessing functions (read_data.R)
#
# These tests ensure that:
#   • parquet files are read correctly
#   • column names are standardised using clean_names()
#   • required columns are present
#   • academic_year values conform to yyyy/yy format (where applicable)
#   • computed columns (start_year, subject, unit, etc.) are correct
#   • data-quality checks and warnings are triggered as expected
#   • behaviour is stable if upstream parquet schemas change
# =============================================================================

# Helper function used by multiple tests.
# Writes a temporary parquet file so test data can be read via the
# production read_*() functions without touching real data files.

write_test_parquet <- function(df) {
  tmp <- tempfile(fileext = ".parquet")
  write_parquet(df, tmp)
  tmp
}


# Helper assertion used by multiple tests.
# Checks that functions fail with the expected
# "Missing required columns" error message.

expect_missing_cols_error <- function(expr) {
  expect_error(
    expr,
    regexp = "Missing required columns",
    class = "error"
  )
}


# 0 - Tests for the EES API readers and parquet fallback ------------------------------------------------------------

test_that("assign_pgitt_need_phase() labels the primary, secondary and all phase totals", {
  subject <- c("Total", "Maths", "Biology", "Total", "Total")
  need <- c(100, 60, 40, 300, 200)

  expect_equal(
    assign_pgitt_need_phase(subject, need),
    c("Secondary", "Secondary", "Secondary", "Total", "Primary")
  )
})

test_that("assign_pgitt_need_phase() errors when totals cannot be identified", {
  expect_error(
    assign_pgitt_need_phase(c("Total", "Maths"), c(100, 60)),
    "could not identify phases"
  )
  expect_error(
    assign_pgitt_need_phase(
      c("Total", "Maths", "Total", "Total"),
      c(100, 60, 300, 60)
    ),
    "do not add up"
  )
})

test_that("read_pgitt_need_timeseries_api() reshapes API data to match the parquet structure", {
  api <- data.frame(
    time_period = "2025/26",
    subject = c("Total", "Maths", "Biology", "Total", "Total"),
    pgitt_trainee_need_count = c("100", "60", "40", "300", "200"),
    pgitt_trainee_need_diff_count = c("x", "5", "-2", "10", "7"),
    pgitt_trainee_need_diff_percent = c("x", "1.5", "-0.5", "2", "1")
  )

  out <- read_pgitt_need_timeseries_api("any-id", query_fn = function(...) api)

  expect_equal(nrow(out), 5)
  expect_true(all(
    c("time_period", "phase", "subject", "start_year", "academic_year") %in%
      names(out)
  ))
  expect_equal(unique(out$time_period), 202526)
  expect_equal(unique(out$academic_year), "2025/26")
  expect_equal(sort(unique(out$phase)), c("Primary", "Secondary", "Total"))
  expect_true(is.na(out$difference_to_previous_year_count[1]))
})

test_that("read_pupil_teacher_numbers_api() combines API teacher numbers with saved pupil numbers", {
  api <- data.frame(
    time_period = c("2024/25", "2025/26"),
    education_phase = "Primary",
    actual_or_traj = c("Actual", "Trajectory"),
    teacher_demand_count = c("1000", "1010")
  )
  pupil_file <- write_test_parquet(
    tibble::tibble(
      `Academic year` = c("2024/25", "2025/26"),
      `Pupil numbers` = c(50000, 51000),
      `Teacher numbers` = c(1000, 1010),
      Projection = c("No", "Yes"),
      Phase = "Primary"
    )
  )

  out <- read_pupil_teacher_numbers_api(
    "any-id",
    pupil_file,
    query_fn = function(...) api
  )

  expect_equal(out$teacher_numbers, c(1000, 1010))
  expect_equal(out$pupil_numbers, c(50000, 51000))
  expect_equal(out$projection, c("No", "Yes"))
  expect_equal(out$start_year, c(2024L, 2025L))

  api$time_period[2] <- "2026/27"
  expect_error(
    read_pupil_teacher_numbers_api(
      "any-id",
      pupil_file,
      query_fn = function(...) api
    ),
    "no pupil numbers"
  )
})

test_that("read_twm_data() uses the API when it works and falls back to the parquet reader otherwise", {
  original <- twm_use_api
  withr::defer(assign("twm_use_api", original, envir = globalenv()))

  assign("twm_use_api", TRUE, envir = globalenv())
  expect_message(
    expect_equal(
      read_twm_data(function() "api", function() "parquet", "test"),
      "api"
    ),
    "loaded from the EES API"
  )
  expect_message(
    expect_equal(
      read_twm_data(function() stop("down"), function() "parquet", "test"),
      "parquet"
    ),
    "EES API unavailable"
  )

  assign("twm_use_api", FALSE, envir = globalenv())
  expect_equal(
    read_twm_data(function() stop("not called"), function() "parquet", "test"),
    "parquet"
  )
})


# 1 - Tests for read_pupil_teacher_numbers() ------------------------------------------------------------------------

# Does the function return a dataframe with the correct number of rows,
# 'start year' is created and values are numeric and rounded?

test_that("read_pupil_teacher_numbers() cleans names, rounds .5s up to 0 dp, and derives start_year", {
  # Dummy input parquet
  input <- tibble::tibble(
    `Academic year` = c("2020/21", "2021/22"),
    `Pupil numbers` = c(1234.8, 5678.5),
    `Teacher numbers` = c(400.5, 999.2),
    Projection = c("Yes", "Yes"),
    Phase = "Primary"
  )

  file <- write_test_parquet(input)

  # Run function
  out <- read_pupil_teacher_numbers(file)

  # Structure checks
  expect_s3_class(out, "data.frame") # check it returns a tibble/data frame
  expect_equal(nrow(out), 2) # check the number of rows are identical to input

  # Column name cleaning checks
  expect_true(
    all(
      c(
        "academic_year",
        "pupil_numbers",
        "teacher_numbers",
        "projection",
        "phase"
      ) %in%
        names(out)
    )
  )

  # Start year column check
  expect_true("start_year" %in% names(out)) # check it creates expected columns
  expect_equal(out$start_year, c(2020L, 2021L)) # check correct

  # Rounding checks
  # 1234.8 -> 1235
  # 5678.5 -> 5679 (.5 rounds up)
  expect_equal(out$pupil_numbers, c(1235, 5679))

  # Rounding checks
  # 400.5 -> 401 (.5 rounds up)
  # 999.2 -> 999
  expect_equal(out$teacher_numbers, c(401, 999))
})

# Does the function throw an error when required columns are missing?

test_that("read_pupil_teacher_numbers throws error when required columns missing", {
  # Minimal dummy df WITHOUT teacher_numbers
  bad_df <- tibble::tibble(
    academic_year = "2020/21",
    pupil_numbers = 100,
    projection = "No",
    phase = "Primary"
  )

  # Write temp parquet file
  tmp <- write_test_parquet(bad_df)

  expect_missing_cols_error(
    read_pupil_teacher_numbers(tmp)
  )
})

# Does the function warn when academic year is not in yyyy/yy format?

test_that("read_pupil_teacher_numbers warns for invalid academic_year format", {
  bad_df <- tibble::tibble(
    academic_year = c("2024-25", "202425"),
    pupil_numbers = c(100, 200),
    teacher_numbers = c(10, 20),
    projection = "Yes",
    phase = "Primary"
  )

  file <- write_test_parquet(bad_df)

  expect_warning(
    read_pupil_teacher_numbers(file),
    regexp = "Invalid academic_year format"
  )
})

# Does the function warn when values are missing?

test_that("read_pupil_teacher_numbers warns when values are missing", {
  input <- tibble::tibble(
    academic_year = "2024/25",
    pupil_numbers = NA_real_,
    teacher_numbers = 100,
    projection = "Yes",
    phase = "Primary"
  )

  file <- write_test_parquet(input)

  expect_warning(
    read_pupil_teacher_numbers(file),
    regexp = "Missing values detected"
  )
})

# Does the function warn when values are negative?

test_that("read_pupil_teacher_numbers warns when values are negative", {
  input <- tibble::tibble(
    academic_year = "2024/25",
    pupil_numbers = -1,
    teacher_numbers = 100,
    projection = "Yes",
    phase = "Primary"
  )

  file <- write_test_parquet(input)

  expect_warning(
    read_pupil_teacher_numbers(file),
    regexp = "Negative values detected"
  )
})


# 2 - Tests for read_pgitt_need_timeseries() -----------------------------------------------------------------------

# Does the function return a dataframe, have the column names expected, extract start year,
# call subject = total for primary otherwise keep original subject values?

test_that("read_pgitt_need_timeseries() cleans names, renames phase, rounds .5s up to the right dp, and derives start_year", {
  input <- tibble::tibble(
    `Time period` = c("201920", "202021", "202021"),
    `Education phase` = c("Primary", "Secondary", "Secondary"),
    Subject = c("English", "Maths", "Biology"),
    `PGITT trainee need count` = c(100.5, 200.2, 300.9),
    `Difference to previous year count` = c(51.5, 61.1, 71.7),
    `Difference to previous year percent` = c(10.05, 10.15, 10.25)
  )

  file <- write_test_parquet(input)

  out <- read_pgitt_need_timeseries(file)

  # Structure
  expect_s3_class(out, "data.frame") # check it returns a dataframe
  expect_equal(nrow(out), 3) # check the data has the correct number of rows

  # Column cleaning & renaming
  expect_true(
    all(
      c(
        "subject",
        "phase",
        "pgitt_trainee_need_count",
        "difference_to_previous_year_count",
        "difference_to_previous_year_percent"
      ) %in%
        names(out)
    )
  )

  # Created column checks
  expect_true("start_year" %in% names(out))
  expect_true("academic_year" %in% names(out))

  # start_year derived from first 4 characters
  expect_equal(out$start_year, c(2019L, 2020L, 2020L))

  # Rounding checks
  # 100.5 -> 101 (.5 rounds up)
  # 200.2 -> 200
  # 300.9 -> 301
  expect_equal(
    out$pgitt_trainee_need_count,
    c(101, 200, 301)
  )

  # 51.5 -> 52 (.5 rounds up)
  # 61.1 -> 61
  # 71.7 -> 72
  expect_equal(
    out$difference_to_previous_year_count,
    c(52, 61, 72)
  )

  # 10.05 -> 10.1
  # 10.15 -> 10.2
  # 10.25 -> 10.3
  expect_equal(
    out$difference_to_previous_year_percent,
    c(10.1, 10.2, 10.3)
  )

  # academic_year formatting checks
  expect_equal(
    out$academic_year,
    c("2019/20", "2020/21", "2020/21")
  )

  # Subject values preserved
  expect_equal(out$subject, c("English", "Maths", "Biology"))

  # Phase correctly renamed
  expect_equal(out$phase, c("Primary", "Secondary", "Secondary"))
})

# Does the function throw an error when required columns are missing?

test_that("read_pgitt_need_timeseries throws error when required columns missing", {
  bad_df <- tibble::tibble(
    # education_phase and difference_to_previous_year_count missing
    time_period = "202021",
    subject = "English",
    pgitt_trainee_need_count = 200,
    difference_to_previous_year_percent = 0.1
  )

  tmp <- write_test_parquet(bad_df)

  expect_missing_cols_error(
    read_pgitt_need_timeseries(tmp)
  )
})

# Does the function warn when values are missing?

test_that("read_pgitt_need_timeseries warns when trainee need count contains missing values", {
  input <- tibble::tibble(
    time_period = "202425",
    subject = "Maths",
    education_phase = "Secondary",
    pgitt_trainee_need_count = NA_real_,
    difference_to_previous_year_count = 1,
    difference_to_previous_year_percent = 0.1
  )

  file <- write_test_parquet(input)

  expect_warning(
    read_pgitt_need_timeseries(file),
    regexp = "Missing values detected"
  )
})

# Does the function warn when values are negative?

test_that("read_pgitt_need_timeseries warns when trainee need count is negative", {
  input <- tibble::tibble(
    time_period = "202425",
    subject = "Maths",
    education_phase = "Secondary",
    pgitt_trainee_need_count = -1,
    difference_to_previous_year_count = 1,
    difference_to_previous_year_percent = 0.1
  )

  file <- write_test_parquet(input)

  expect_warning(
    read_pgitt_need_timeseries(file),
    regexp = "Negative values detected"
  )
})

# 3 - Tests for read_drivers_data() --------------------------------------------------------------------------------

# Does the function have clean column names and round values to 1dp?

test_that("read_drivers_data() cleans names, preserves rows and rounds .5s to 1 decimal place", {
  input <- tibble::tibble(
    "Driver" = c("Entrants", "Leavers"),
    "Value" = c(100.05, 200.25),
    "Phase" = c("Secondary", "Secondary"),
    "Subject" = c("Biology", "Biology")
  )

  file <- write_test_parquet(input)

  # Run function
  out <- read_drivers_data(file)

  # Structure checks
  expect_s3_class(out, "data.frame") # check it returns a df
  expect_equal(nrow(out), 2)

  # Column name cleaning

  expect_true(
    all(
      c("driver", "value", "phase", "subject") %in% names(out)
    )
  )

  # Rounding checks
  # 100.05 -> 100.1
  # 200.25 -> 200.3 (.05 rounds up at 1 dp)
  expect_equal(out$value, c(100.1, 200.3))
  expect_true(is.numeric(out$value))

  # Other columns preserved
  expect_equal(out$driver, c("Entrants", "Leavers"))
  expect_equal(out$phase, c("Secondary", "Secondary"))
  expect_equal(out$subject, c("Biology", "Biology"))
})

# Does the function throw an error when a column is missing?

test_that("read_drivers_data throws error when required columns missing", {
  bad_df <- tibble::tibble(
    value = 3.5,
    phase = "Secondary",
    subject = "Maths"
    # driver missing
  )

  tmp <- tempfile(fileext = ".parquet")
  arrow::write_parquet(bad_df, tmp)

  expect_missing_cols_error(
    read_drivers_data(tmp)
  )
})


# Does the function warn when values are missing?

test_that("read_drivers_data warns when value contains missing values", {
  input <- tibble(
    driver = "Entrants",
    value = NA_real_,
    phase = "Secondary",
    subject = "Maths"
  )

  file <- write_test_parquet(input)

  expect_warning(
    read_drivers_data(file),
    regexp = "Missing values detected"
  )
})

# 4 - Tests for read_flows_*_publication_data() -------------------------------------------------------------------

# Create a small list of functions to test

flow_readers <- list(
  `2025` = read_flows_2025_publication_data,
  `2026` = read_flows_2026_publication_data
)

# Does the function have clean column names, derives start_year and drops rows with NA for value?

test_that("flow publication readers clean names, derive start_year and drop NA values", {
  input <- tibble(
    Phase = c("Secondary", "Secondary", "Secondary"),
    Subject = c("Biology", "Biology", "Biology"),
    Type = c("NQE trajectory", "NQE trajectory", "NQE trajectory"),
    Academic_year = c("2024/25", "2025/26", "2026/27"),
    Value = c(1.2, 1.3, NA),
    Unit = c("FTE", "FTE", "FTE"),
    Historic_or_trajectory = "Trajectory",
    Publication_year = 2025
  )

  file <- write_test_parquet(input)

  for (reader in flow_readers) {
    out <- reader(file)

    expect_s3_class(out, "data.frame")
    expect_equal(nrow(out), 2)
    expect_true("start_year" %in% names(out))
    expect_equal(out$start_year, c(2024L, 2025L))
  }
})

# Does the function throw an error when a column is missing?

test_that("flow publication readers throw an error when required columns are missing", {
  bad_df <- tibble(
    phase = "Secondary",
    subject = "Physics",
    value = 1.5,
    academic_year = "2024/25",
    unit = "FTE",
    publication_year = 2025
  )

  file <- write_test_parquet(bad_df)

  for (reader in flow_readers) {
    expect_missing_cols_error(
      reader(file)
    )
  }
})

# Does the function round values correctly by flow type?
# Check that .5 values are rounded up rather than using banker's rounding

test_that("flow publication readers round values correctly by type", {
  input <- tibble(
    Phase = c("Secondary", "Secondary"),
    Subject = c("Maths", "Maths"),
    Type = c("Leaver rate", "Entrant"),
    Academic_year = c("2024/25", "2024/25"),
    Value = c(0.0545, 10.5),
    Unit = c("%", "FTE"),
    Historic_or_trajectory = "Trajectory",
    Publication_year = 2025
  )

  file <- write_test_parquet(input)

  # Leaver rate rounded to 3 dp:
  # 0.0545 -> 0.055
  # (would be 0.054 under banker's rounding)
  expect_equal(
    read_flows_2025_publication_data(file)$value,
    c(0.055, 11)
  )

  # Entrant count rounded to 0 dp:
  # 10.5 -> 11
  # (would be 10 under banker's rounding)
  expect_equal(
    read_flows_2026_publication_data(file)$value,
    c(0.055, 11)
  )
})

# Does the function warn when academic year is not in yyyy/yy format?

test_that("flow publication readers warns for invalid academic_year format", {
  bad_df <- tibble(
    phase = "Secondary",
    subject = "Physics",
    type = "Entrant",
    academic_year = "202425",
    value = 10,
    unit = "FTE",
    historic_or_trajectory = "Trajectory",
    publication_year = 2025
  )

  file <- write_test_parquet(bad_df)

  for (reader in flow_readers) {
    expect_warning(
      reader(file),
      regexp = "Invalid academic_year format"
    )
  }
})

# Does the function warn when values are negative?

test_that("flow publication readers warn when value contains negative values", {
  input <- tibble(
    phase = "Secondary",
    subject = "Physics",
    type = "Entrant",
    academic_year = "2024/25",
    value = -1,
    unit = "FTE",
    historic_or_trajectory = "Trajectory",
    publication_year = 2025
  )

  file <- write_test_parquet(input)

  for (reader in flow_readers) {
    expect_warning(
      reader(file),
      regexp = "Negative values detected in value column"
    )
  }
})


# 5 - Test to check that subject names match across datasets  -----------------------------------------------------

test_that("subjects are consistent across datasets", {
  # Get unique list of subjects from each dataset
  pgitt_subjects <- unique(pgitt_need_timeseries$subject)
  drivers_subjects <- unique(drivers_data$subject)
  flow_subjects <- unique(flow_data$subject)

  # Remove total from subject lists
  pgitt_subjects <- setdiff(pgitt_subjects, "Total")
  drivers_subjects <- setdiff(drivers_subjects, "Total")
  flow_subjects <- setdiff(flow_subjects, "Total")

  # Check subjects are present
  expect_gt(length(pgitt_subjects), 0)
  expect_gt(length(pgitt_subjects), 0)
  expect_gt(length(pgitt_subjects), 0)

  # Verify that subject names are consistent between the PGITT,
  # drivers and flow datasets (ignoring order)
  expect_setequal(pgitt_subjects, drivers_subjects)
  expect_setequal(pgitt_subjects, flow_subjects)
})


# 5 - Tests for read_swc_*() ---------------------------------------------------------------------------------------

swc_readers <- list(
  vacancies = read_swc_vacancies,
  entrants = read_swc_entrants,
  leavers = read_swc_leavers,
  ptr_qualified = read_swc_ptr_qualified,
  ptr_all = read_swc_ptr_all
)

# File name patterns for the real data files
swc_file_patterns <- c(
  vacancies = "^[0-9]+_swc_vacancy_rate_.*[.]parquet$",
  entrants = "^[0-9]+_swc_entrant_rate_.*[.]parquet$",
  leavers = "^[0-9]+_swc_leaver_rate_.*[.]parquet$",
  ptr_qualified = "^[0-9]+_swc_ptr_qualified_.*[.]parquet$",
  ptr_all = "^[0-9]+_swc_ptr_all_.*[.]parquet$"
)

# Does the shared reader pivot to long format, order breakdowns, derive
# start_year and round .5s up?

test_that("read_swc_measure_data() pivots to long format, orders breakdowns and rounds .5s up", {
  input <- tibble::tibble(
    category = c("2022/23", "2023/24"),
    `Type B` = c(0.0125, 0.02),
    `Type A` = c(0.0345, 0.05)
  )

  file <- write_test_parquet(input)

  out <- read_swc_measure_data(
    file,
    measure = "Test measure",
    breakdown_order = c("Type A", "Type B"),
    dp = 3
  )

  expect_named(
    out,
    c("measure", "breakdown", "academic_year", "start_year", "value")
  )
  expect_equal(nrow(out), 4)
  expect_equal(unique(out$measure), "Test measure")

  # Breakdown is an ordered factor following breakdown_order
  expect_equal(levels(out$breakdown), c("Type A", "Type B"))

  expect_equal(sort(unique(out$start_year)), c(2022L, 2023L))
  expect_true(is.numeric(out$value))

  # 0.0125 and 0.0345 are exact .5 cases at 3 dp so should round up
  expect_equal(
    out$value[out$breakdown == "Type B" & out$start_year == 2022L],
    0.013
  )
  expect_equal(
    out$value[out$breakdown == "Type A" & out$start_year == 2022L],
    0.035
  )
})

test_that("read_swc_measure_data() drops NA values", {
  input <- tibble::tibble(
    category = c("2022/23", "2023/24"),
    Total = c(0.1, NA)
  )

  out <- read_swc_measure_data(
    write_test_parquet(input),
    measure = "Test measure"
  )

  expect_equal(nrow(out), 1)
})

test_that("read_swc_measure_data() throws errors for missing or invalid columns", {
  # No category column
  expect_missing_cols_error(
    read_swc_measure_data(
      write_test_parquet(tibble::tibble(year = "2022/23", Total = 0.1)),
      measure = "Test measure"
    )
  )

  # No breakdown columns
  expect_missing_cols_error(
    read_swc_measure_data(
      write_test_parquet(tibble::tibble(category = "2022/23")),
      measure = "Test measure"
    )
  )

  # Non-numeric breakdown column
  expect_error(
    read_swc_measure_data(
      write_test_parquet(
        tibble::tibble(category = "2022/23", Total = "x")
      ),
      measure = "Test measure"
    ),
    regexp = "Non-numeric columns"
  )
})

test_that("read_swc_measure_data() warns on rates outside 0 to 1 and bad academic years", {
  expect_warning(
    read_swc_measure_data(
      write_test_parquet(
        tibble::tibble(category = "2022/23", Total = 5.2)
      ),
      measure = "Test measure"
    ),
    regexp = "outside the range 0 to 1"
  )

  expect_warning(
    read_swc_measure_data(
      write_test_parquet(
        tibble::tibble(category = "2022-23", Total = 0.1)
      ),
      measure = "Test measure"
    ),
    regexp = "Invalid academic_year format"
  )
})

# Do the three dataset readers label the measure correctly and keep
# the preferred breakdown order?

test_that("read_swc_*() readers label the measure and order breakdowns", {
  inputs <- list(
    vacancies = tibble::tibble(
      `Academic year` = "2024/25",
      `School phase` = c("Secondary", "Primary"),
      Value = c(0.006, 0.003)
    ),
    entrants = tibble::tibble(
      `Academic year` = "2024/25",
      Type = c("Returners to state funded sector", "Total", "Newly qualified entrants"),
      Value = c(0.038, 0.092, 0.038)
    ),
    leavers = tibble::tibble(
      `Academic year` = "2023/24",
      Type = c("Retired", "Total", "Out of service"),
      Value = c(0.008, 0.09, 0.082)
    ),
    ptr_qualified = tibble::tibble(
      category = "2024/25",
      `State-funded secondary` = 17.3,
      `State-funded nursery and primary` = 21.3
    ),
    ptr_all = tibble::tibble(
      `Academic year` = "2024/25",
      `School phase` = c("Secondary", "Primary"),
      Value = c(16.7, 20.8)
    )
  )

  expected_first <- c(
    vacancies = "State-funded nursery and primary",
    entrants = "Total",
    leavers = "Total",
    ptr_qualified = "State-funded nursery and primary",
    ptr_all = "State-funded nursery and primary"
  )

  for (nm in names(swc_readers)) {
    out <- swc_readers[[nm]](write_test_parquet(inputs[[nm]]))

    expect_equal(unique(out$measure), swc_measure_names[[nm]])
    expect_equal(levels(out$breakdown)[1], expected_first[[nm]])
  }
})

# Do the real data files load without warnings and cover the expected years?

test_that("real SWC data files load with the expected structure", {
  data_dir <- testthat::test_path("..", "..", "data")

  for (nm in names(swc_readers)) {
    file <- list.files(
      data_dir,
      pattern = swc_file_patterns[[nm]],
      full.names = TRUE
    )
    expect_length(file, 1)

    out <- expect_no_warning(swc_readers[[nm]](file))

    expect_false(anyNA(out$value))

    # Rates are proportions; ratios are pupils per teacher
    if (swc_measure_names[[nm]] %in% swc_ratio_measures) {
      expect_true(all(out$value > 5 & out$value < 40))
    } else {
      expect_true(all(out$value >= 0 & out$value <= 1))
    }

    expect_true(all(grepl("^[0-9]{4}/[0-9]{2}$", out$academic_year)))
  }
})

# Ratios (pupils per teacher) are not proportions so should not be flagged
# for being above 1, but non-positive values should be

test_that("read_swc_measure_data() accepts ratios above 1 and warns on non-positive ratios", {
  expect_no_warning(
    read_swc_measure_data(
      write_test_parquet(tibble::tibble(category = "2022/23", Primary = 21.3)),
      measure = "Test ratio",
      dp = 1,
      value_type = "ratio"
    )
  )

  expect_warning(
    read_swc_measure_data(
      write_test_parquet(tibble::tibble(category = "2022/23", Primary = -1)),
      measure = "Test ratio",
      dp = 1,
      value_type = "ratio"
    ),
    regexp = "Zero or negative values"
  )
})


# 6 - Tests for the quality and subject level SWC readers ------------------------------------------------------------

# Percentage of teachers still in service after qualifying:
# longer periods have NA for recent years, which should be dropped

test_that("read_swc_in_service() orders breakdowns and drops NA values", {
  input <- tibble::tibble(
    `Academic year` = rep(c("2013/14", "2014/15"), each = 3),
    `Years since qualification` = rep(
      c("10 years after qualifying", "1 year after qualifying", "5 years after qualifying"),
      2
    ),
    Value = c(0.58, 0.86, 0.69, NA, 0.87, 0.7)
  )

  out <- read_swc_in_service(write_test_parquet(input))

  expect_equal(unique(out$measure), swc_quality_measure_names[["in_service"]])
  expect_equal(
    levels(out$breakdown)[1:3],
    c("1 year after qualifying", "5 years after qualifying", "10 years after qualifying")
  )
  # 6 values supplied less 1 NA
  expect_equal(nrow(out), 5)
  expect_false(anyNA(out$value))
})

test_that("read_swc_qts() labels the measure and orders phases", {
  input <- tibble::tibble(
    `Academic year` = "2024/25",
    `School phase` = c("Secondary", "Primary"),
    Value = c(0.967, 0.985)
  )

  out <- read_swc_qts(write_test_parquet(input))

  expect_equal(unique(out$measure), swc_quality_measure_names[["qts"]])
  expect_equal(levels(out$breakdown)[1], "State-funded nursery and primary")
})

# Occasional teachers are headcounts: values above 1 are fine, and they are
# kept as whole numbers

test_that("read_swc_occasional() reads counts without warnings and rounds to whole numbers", {
  input <- tibble::tibble(
    `Academic year` = rep(c("2023/24", "2024/25"), each = 2),
    `School phase` = rep(c("Primary", "Secondary"), 2),
    Value = c(10752.4, 5269, 10000, 5000)
  )

  out <- expect_no_warning(read_swc_occasional(write_test_parquet(input)))

  expect_equal(unique(out$measure), swc_quality_measure_names[["occasional"]])
  expect_equal(levels(out$breakdown)[1], "Total")
  expect_equal(
    out$value[out$breakdown == "Total" & out$academic_year == "2023/24"],
    16021
  )
})

test_that("long format readers ignore repeated identical rows but warn on conflicting duplicates", {
  repeated <- tibble::tibble(
    `Academic year` = c("2024/25", "2024/25"),
    `School phase` = c("Primary", "Primary"),
    Value = c(0.003, 0.003)
  )
  expect_no_warning(read_swc_vacancies(write_test_parquet(repeated)))

  conflicting <- repeated
  conflicting$Value <- c(0.003, 0.004)
  expect_warning(
    read_swc_vacancies(write_test_parquet(conflicting)),
    regexp = "Duplicate breakdown"
  )

  expect_error(
    read_swc_vacancies(write_test_parquet(repeated["Value"])),
    regexp = "Missing required columns"
  )
})

test_that("read_swc_measure_data() warns on negative counts", {
  expect_warning(
    read_swc_measure_data(
      write_test_parquet(tibble::tibble(category = "2022/23", Total = -5)),
      measure = "Test count",
      dp = 0,
      value_type = "count"
    ),
    regexp = "Negative values"
  )
})

# The specialism rate is a single long format file where 'Total' is the rate
# across all subjects

test_that("read_swc_specialism() relabels 'Total' as 'All subjects', lists it first and orders subjects alphabetically", {
  input <- tibble::tibble(
    `Academic year` = rep(c("2023/24", "2024/25"), each = 3),
    `School phase` = "Secondary",
    Subject = rep(c("Biology", "Total", "All Sciences"), 2),
    Value = c(0.94, 0.88, 0.93, 0.95, 0.89, 0.94)
  )

  out <- expect_no_warning(read_swc_specialism(write_test_parquet(input)))

  expect_equal(
    levels(out$breakdown),
    c("All subjects", "All Sciences", "Biology")
  )
  expect_equal(nrow(out), 6)
  expect_equal(unique(out$measure), swc_subject_measure_names[["specialism"]])
})

# Do the real quality and subject level data files load without warnings?

test_that("real quality and subject level SWC data files load with the expected structure", {
  data_dir <- testthat::test_path("..", "..", "data")

  find_file <- function(pattern) {
    list.files(data_dir, pattern = pattern, full.names = TRUE)
  }

  in_service <- expect_no_warning(
    read_swc_in_service(find_file("^[0-9]+_swc_in_service_.*[.]parquet$"))
  )
  qts <- expect_no_warning(
    read_swc_qts(find_file("^[0-9]+_swc_qts_.*[.]parquet$"))
  )
  occasional <- expect_no_warning(
    read_swc_occasional(find_file("^[0-9]+_swc_occasional_teachers_.*[.]parquet$"))
  )
  specialism <- expect_no_warning(
    read_swc_specialism(find_file("^[0-9]+_swc_specialism_rate_.*[.]parquet$"))
  )

  for (out in list(in_service, qts, specialism)) {
    expect_false(anyNA(out$value))
    expect_true(all(out$value >= 0 & out$value <= 1))
  }

  expect_false(anyNA(occasional$value))
  expect_true(all(occasional$value > 0))
  expect_equal(occasional$value, round(occasional$value))

  # Specialism: one row per subject and year
  expect_gt(nlevels(specialism$breakdown), 13)
  expect_equal(levels(specialism$breakdown)[1], "All subjects")
  expect_false(any(duplicated(specialism[c("breakdown", "academic_year")])))
})

# Teaching hours and teachers per 1,000 pupils are supplied in long format

test_that("read_swc_teaching_hours() reads long format counts, relabelling 'Total' as 'All subjects' and listing it first", {
  input <- tibble::tibble(
    `Academic year` = rep(c("2023/24", "2024/25"), each = 3),
    `School phase` = "Secondary",
    Subject = rep(c("Biology", "Total", "Art and Design"), 2),
    Value = c(100.4, 300.6, 200, 110, 330, 220)
  )

  out <- expect_no_warning(read_swc_teaching_hours(write_test_parquet(input)))

  expect_equal(levels(out$breakdown), c("All subjects", "Art and Design", "Biology"))
  expect_equal(unique(out$measure), swc_subject_measure_names[["teaching_hours"]])
  expect_equal(nrow(out), 6)
  expect_equal(
    out$value[out$breakdown == "All subjects" & out$academic_year == "2023/24"],
    301
  )
  expect_equal(unique(out$start_year), c(2023L, 2024L))
})

test_that("read_swc_teachers_per_1000() keeps 2 dp and errors on missing columns", {
  input <- tibble::tibble(
    `Academic year` = "2024/25",
    `School phase` = "Secondary",
    Subject = c("Total", "Classics"),
    Value = c(59.8123, 0.0796)
  )

  out <- expect_no_warning(read_swc_teachers_per_1000(write_test_parquet(input)))

  expect_equal(out$value, c(59.81, 0.08))
  expect_equal(unique(out$measure), swc_subject_measure_names[["teachers_per_1000"]])

  expect_error(
    read_swc_teachers_per_1000(write_test_parquet(input[c("Academic year", "Value")])),
    regexp = "Missing required columns"
  )
})

test_that("read_swc_subject_long() warns on duplicate rows and negative values", {
  negative <- tibble::tibble(
    `Academic year` = "2024/25",
    `School phase` = "Secondary",
    Subject = "Total",
    Value = -1
  )
  duplicated_rows <- tibble::tibble(
    `Academic year` = c("2024/25", "2024/25"),
    `School phase` = "Secondary",
    Subject = "Total",
    Value = c(5, 6)
  )

  expect_warning(
    read_swc_teaching_hours(write_test_parquet(negative)),
    regexp = "Negative values"
  )
  expect_warning(
    read_swc_teaching_hours(write_test_parquet(duplicated_rows)),
    regexp = "Duplicate subject"
  )
})

test_that("real teaching hours and teachers per 1,000 pupils files load with the expected structure", {
  data_dir <- testthat::test_path("..", "..", "data")

  find_file <- function(pattern) {
    list.files(data_dir, pattern = pattern, full.names = TRUE)
  }

  hours <- expect_no_warning(
    read_swc_teaching_hours(find_file("^[0-9]+_swc_teaching_hours_.*[.]parquet$"))
  )
  per_1000 <- expect_no_warning(
    read_swc_teachers_per_1000(
      find_file("^[0-9]+_swc_teachers_per_1000_pupils_.*[.]parquet$")
    )
  )

  for (out in list(hours, per_1000)) {
    expect_false(anyNA(out$value))
    expect_true(all(out$value > 0))
    expect_equal(levels(out$breakdown)[1], "All subjects")
    expect_false("Total" %in% levels(out$breakdown))
    expect_false(any(duplicated(out[c("breakdown", "academic_year")])))
    expect_true(all(grepl("^[0-9]{4}/[0-9]{2}$", out$academic_year)))
  }
})


# 7 - Tests for the Initial Teacher Training Census and Initial Teacher Training Performance Profiles readers ------------------------------------------------

test_that("read_itt_need_met() allows rates above 100%", {
  input <- tibble::tibble(
    `Academic year` = rep(c("2020/21", "2021/22"), each = 2),
    `School phase` = rep(c("Secondary", "Primary"), 2),
    Value = c(1.01, 1.23, 0.78, 1.30)
  )

  out <- expect_no_warning(read_itt_need_met(write_test_parquet(input)))

  expect_equal(levels(out$breakdown), c("Primary", "Secondary"))
  expect_equal(unique(out$measure), itt_measure_names[["need_met"]])
  expect_equal(nrow(out), 4)
})

test_that("read_itt_need_met() warns on implausibly high rates", {
  input <- tibble::tibble(
    `Academic year` = "2020/21",
    `School phase` = c("Secondary", "Primary"),
    Value = c(5, 1)
  )

  expect_warning(
    read_itt_need_met(write_test_parquet(input)),
    regexp = "outside the range 0 to 2"
  )
})

test_that("read_itt_trainees() reads counts as whole numbers with Primary first", {
  input <- tibble::tibble(
    `Academic year` = "2025/26",
    `School phase` = c("Secondary", "Primary"),
    Value = c(17174.4, 9815)
  )

  out <- expect_no_warning(read_itt_trainees(write_test_parquet(input)))

  expect_equal(levels(out$breakdown)[1], "Primary")
  expect_equal(out$value, c(9815, 17174))
})

test_that("real ITT data files load with the expected structure", {
  data_dir <- testthat::test_path("..", "..", "data")

  find_file <- function(pattern) {
    list.files(data_dir, pattern = pattern, full.names = TRUE)
  }

  trainees <- expect_no_warning(
    read_itt_trainees(find_file("^[0-9]+_pgitt_trainees_.*[.]parquet$"))
  )
  need_met <- expect_no_warning(
    read_itt_need_met(find_file("^[0-9]+_performance_against_target_.*[.]parquet$"))
  )
  qts_teaching <- expect_no_warning(
    read_itt_qts_teaching(
      find_file("^[0-9]+_employment_rate_.*[.]parquet$")
    )
  )

  for (out in list(trainees, need_met, qts_teaching)) {
    expect_false(anyNA(out$value))
    expect_equal(levels(out$breakdown), c("Primary", "Secondary"))
    expect_true(all(grepl("^[0-9]{4}/[0-9]{2}$", out$academic_year)))
  }

  expect_true(all(trainees$value > 1000))
  expect_true(all(need_met$value > 0 & need_met$value < 2))
  expect_true(all(qts_teaching$value > 0 & qts_teaching$value <= 1))
})
