# -----------------------------------------------------------------------------
# Script with functions to read in the data files.
#
# IMPORTANT: Data files pushed to GitHub repositories are immediately public.
# You should not be pushing unpublished data to the repository prior to your
# publication date. You should use dummy data or already-published data during
# development of your dashboard.
#
# In order to help prevent unpublished data being accidentally published, the
# template will not let you make a commit if there are unidentified csv, xlsx,
# tex or pdf files contained in your repository. To make a commit, you will need
# to either add the file to .gitignore or add an entry for the file into
# datafiles_log.csv.
# -----------------------------------------------------------------------------

# Pupil and teacher numbers data ----------------------------------------------

read_pupil_teacher_numbers <- function(
  file = paste0("data/1_pupil_teacher_numbers_", twm_data_date, ".parquet")
) {
  clean_pupil_teacher_numbers(read_parquet(file))
}

# Validate and tidy raw pupil and teacher numbers (from parquet or the API)
clean_pupil_teacher_numbers <- function(df) {
  df <- df %>%
    # convert column names to snake_case
    clean_names()

  # required columns
  required_cols <- c(
    "academic_year",
    "pupil_numbers",
    "teacher_numbers",
    "projection",
    "phase"
  )

  # check required columns
  missing <- setdiff(required_cols, names(df))

  if (length(missing) > 0) {
    stop(
      paste0(
        "❌ Missing required columns in pupil/teacher numbers file: ",
        paste(missing, collapse = ", ")
      ),
      call. = FALSE
    )
  }

  # Warn if pupil or teacher numbers contain missing values
  if (any(is.na(df$pupil_numbers)) || any(is.na(df$teacher_numbers))) {
    warning(
      "Missing values detected in pupil_numbers or teacher_numbers.",
      call. = FALSE
    )
  }

  # Warn if pupil or teacher numbers contain negative values
  if (
    any(df$pupil_numbers < 0, na.rm = TRUE) ||
      any(df$teacher_numbers < 0, na.rm = TRUE)
  ) {
    warning(
      "Negative values detected in pupil_numbers or teacher_numbers.",
      call. = FALSE
    )
  }

  # Check academic_year format (yyyy/yy)
  invalid_academic_year <- !grepl(
    "^\\d{4}/\\d{2}$",
    df$academic_year
  ) & !is.na(df$academic_year)

  if (any(invalid_academic_year)) {
    warning(
      paste0(
        "❌ Invalid academic_year format detected. ",
        "Expected format: yyyy/yy (e.g. 2024/25). ",
        "Invalid values: ",
        paste(
          unique(df$academic_year[invalid_academic_year]),
          collapse = ", "
        )
      ),
      call. = FALSE
    )
  }

  # transformations
  df <- df %>%
    mutate(
      # create start year column
      start_year = as.integer(substr(academic_year, 1, 4)),
      # use round_five_up() instead of round() to avoid banker's rounding
      # (round-to-even behaviour for x.5 values).
      teacher_numbers = dfeR::round_five_up(teacher_numbers, dp = 0),
      pupil_numbers = dfeR::round_five_up(pupil_numbers, dp = 0)
    )

  df
}


# PGITT need time series data --------------------------------------------------

read_pgitt_need_timeseries <- function(
  file = paste0("data/2_pgitt_need_timeseries_", twm_data_date, ".parquet")
) {
  clean_pgitt_need_timeseries(read_parquet(file))
}

# Validate and tidy raw PGITT need data (from parquet or the API)
clean_pgitt_need_timeseries <- function(df) {
  df <- df %>%
    # convert column names to snake_case
    clean_names()

  # required columns
  required_cols <- c(
    "time_period",
    "subject",
    "education_phase",
    "pgitt_trainee_need_count",
    "difference_to_previous_year_count",
    "difference_to_previous_year_percent"
  )

  # check required columns
  missing <- setdiff(required_cols, names(df))

  if (length(missing) > 0) {
    stop(
      paste0(
        "❌ Missing required columns in pgitt need time series file: ",
        paste(missing, collapse = ", ")
      ),
      call. = FALSE
    )
  }

  # Warn if pgitt_trainee_need_count contains missing values
  if (any(is.na(df$pgitt_trainee_need_count))) {
    warning(
      "Missing values detected in pgitt_trainee_need_count.",
      call. = FALSE
    )
  }

  # Warn if pgitt_trainee_need_count contains negative values
  if (
    any(df$pgitt_trainee_need_count < 0, na.rm = TRUE)
  ) {
    warning(
      "Negative values detected in pgitt_trainee_need_count.",
      call. = FALSE
    )
  }

  df <- df %>%
    rename(phase = education_phase) %>% # rename column from pub names
    mutate(
      # create start year column
      start_year = as.integer(substr(time_period, 1, 4)),
      # create academic year column
      academic_year = paste0(
        start_year,
        "/",
        sprintf("%02d", (start_year + 1) %% 100)
      ),
      # format all numeric columns to appropriate number of dps
      # use round_five_up() instead of round() to avoid banker's rounding
      # (round-to-even behaviour for x.5 values).
      pgitt_trainee_need_count = dfeR::round_five_up(
        pgitt_trainee_need_count,
        dp = 0
      ),
      difference_to_previous_year_count = dfeR::round_five_up(
        difference_to_previous_year_count,
        dp = 0
      ),
      difference_to_previous_year_percent = dfeR::round_five_up(
        difference_to_previous_year_percent,
        dp = 1
      )
    )

  df
}


# Explore education statistics (EES) API readers -------------------------------
#
# The teacher demand trajectories and PGITT trainee need datasets can be read
# from the EES API at start-up. read_twm_data() falls back to the saved
# parquet files if the API call fails or times out, or if
# twm_use_api is FALSE. See twm_api_* variables in global.R.

# Query every indicator in an EES API dataset, giving up after
# twm_api_timeout seconds so a slow API cannot hang app start-up
query_ees_dataset <- function(dataset_id, timeout = twm_api_timeout) {
  if (!requireNamespace("eesyapi", quietly = TRUE)) {
    stop("the eesyapi package is not installed", call. = FALSE)
  }

  setTimeLimit(elapsed = timeout, transient = TRUE)
  on.exit(setTimeLimit(), add = TRUE)

  meta <- eesyapi::get_meta(dataset_id)

  eesyapi::query_dataset(dataset_id, indicators = meta$indicators$col_id)
}

# Check the API result has the columns we need before using it
check_api_columns <- function(df, required_cols, label) {
  missing <- setdiff(required_cols, names(df))

  if (length(missing) > 0) {
    stop(
      paste0(
        "Missing required columns in API ",
        label,
        " data: ",
        paste(missing, collapse = ", ")
      ),
      call. = FALSE
    )
  }
}

# The API values are all returned as text, with 'x' for not available
api_as_numeric <- function(x) {
  suppressWarnings(as.numeric(x))
}

# Teacher demand trajectories from the API. The API has teacher numbers and
# whether each year is an actual or a trajectory, but no pupil numbers, so
# pupil numbers are taken from the saved parquet file. If the API has a year
# or phase that is not in that file, an error is raised so that the saved
# parquet file is used instead.
read_pupil_teacher_numbers_api <- function(
  dataset_id = twm_api_dataset_ids[["teacher_demand"]],
  pupil_file = paste0(
    "data/1_pupil_teacher_numbers_",
    twm_data_date,
    ".parquet"
  ),
  query_fn = query_ees_dataset
) {
  api <- query_fn(dataset_id)

  check_api_columns(
    api,
    c("time_period", "education_phase", "actual_or_traj", "teacher_demand_count"),
    "teacher demand"
  )

  pupils <- read_parquet(pupil_file) %>%
    clean_names() %>%
    select(academic_year, phase, pupil_numbers)

  df <- api %>%
    transmute(
      academic_year = time_period,
      phase = education_phase,
      teacher_numbers = api_as_numeric(teacher_demand_count),
      projection = if_else(actual_or_traj == "Trajectory", "Yes", "No")
    ) %>%
    left_join(pupils, by = c("academic_year", "phase"))

  if (anyNA(df$pupil_numbers)) {
    stop(
      "API teacher demand data has years or phases with no pupil numbers in ",
      "the saved file",
      call. = FALSE
    )
  }

  clean_pupil_teacher_numbers(df)
}

# The API PGITT need data has no phase column. Each year has 'Total' rows for
# primary, secondary and all phases, and one row per secondary subject. Within
# a year, the secondary total is the 'Total' row equal to the sum of the
# subject rows and the all phases total is the larger of the other two, which
# must equal the sum of the three. An error is raised if this does not hold so
# that the saved parquet file is used instead.
assign_pgitt_need_phase <- function(subject, need) {
  is_total <- subject == "Total"
  total_rows <- which(is_total)

  secondary_row <- total_rows[
    need[total_rows] == sum(need[!is_total], na.rm = TRUE)
  ]

  if (length(total_rows) != 3 || length(secondary_row) != 1) {
    stop("could not identify phases in API PGITT need data", call. = FALSE)
  }

  other_rows <- setdiff(total_rows, secondary_row)
  all_row <- other_rows[which.max(need[other_rows])]
  primary_row <- setdiff(other_rows, all_row)

  if (need[all_row] != need[primary_row] + need[secondary_row]) {
    stop("API PGITT need phase totals do not add up", call. = FALSE)
  }

  phase <- rep("Secondary", length(need))
  phase[primary_row] <- "Primary"
  phase[all_row] <- "Total"
  phase
}

# PGITT trainee need from the API, in the same structure as the parquet file
read_pgitt_need_timeseries_api <- function(
  dataset_id = twm_api_dataset_ids[["pgitt_need"]],
  query_fn = query_ees_dataset
) {
  api <- query_fn(dataset_id)

  check_api_columns(
    api,
    c(
      "time_period",
      "subject",
      "pgitt_trainee_need_count",
      "pgitt_trainee_need_diff_count",
      "pgitt_trainee_need_diff_percent"
    ),
    "PGITT need"
  )

  api %>%
    transmute(
      time_period,
      subject,
      pgitt_trainee_need_count = api_as_numeric(pgitt_trainee_need_count),
      difference_to_previous_year_count = api_as_numeric(
        pgitt_trainee_need_diff_count
      ),
      difference_to_previous_year_percent = api_as_numeric(
        pgitt_trainee_need_diff_percent
      )
    ) %>%
    group_by(time_period) %>%
    mutate(
      education_phase = assign_pgitt_need_phase(
        subject,
        pgitt_trainee_need_count
      )
    ) %>%
    ungroup() %>%
    # Same time period format as the parquet file (e.g. 2021/22 becomes 202122)
    mutate(time_period = as.integer(gsub("/", "", time_period))) %>%
    arrange(time_period) %>%
    clean_pgitt_need_timeseries()
}

# Read a dataset from the API, using the saved parquet file instead if the
# API call fails or twm_use_api is FALSE
read_twm_data <- function(api_reader, parquet_reader, label) {
  if (!isTRUE(twm_use_api)) {
    return(parquet_reader())
  }

  tryCatch(
    {
      out <- api_reader()
      message(label, ": loaded from the EES API")
      out
    },
    error = function(e) {
      message(
        label,
        ": EES API unavailable, using the saved parquet file (",
        conditionMessage(e),
        ")"
      )
      parquet_reader()
    }
  )
}

# Drivers analysis data -----------------------------------------------------------

read_drivers_data <- function(
  file = paste0("data/3_drivers_analysis_", twm_data_date, ".parquet")
) {
  df <- read_parquet(file) %>%
    # convert column names to snake_case
    clean_names()

  # required columns
  required_cols <- c(
    "driver",
    "value",
    "phase",
    "subject"
  )

  # check required columns
  missing <- setdiff(required_cols, names(df))

  if (length(missing) > 0) {
    stop(
      paste0(
        "❌ Missing required columns in drivers file: ",
        paste(missing, collapse = ", ")
      ),
      call. = FALSE
    )
  }

  # Warn if value column contains missing values
  if (any(is.na(df$value))) {
    warning(
      "Missing values detected in value column.",
      call. = FALSE
    )
  }

  # round values to 1 dp
  # use round_five_up() instead of round() to avoid banker's rounding
  # (round-to-even behaviour for x.5 values).
  df <- df %>%
    mutate(value = dfeR::round_five_up(value, dp = 1))

  df
}


# Flow trajectories data ------------------------------------------------------------------------------------------

# shared helper for reading flow trajectory publication datasets
# used by both the 2025 and 2026 publication readers because the file
# structure and processing steps are identical

read_flows_publication_data <- function(file, publication_year) {
  df <- read_parquet(file) %>%
    # convert column names to snake_case
    clean_names()

  # required columns

  required_cols <- c(
    "phase",
    "subject",
    "type",
    "academic_year",
    "value",
    "unit",
    "historic_or_trajectory",
    "publication_year"
  )

  # check required columns

  missing <- setdiff(required_cols, names(df))

  if (length(missing) > 0) {
    stop(
      paste0(
        "❌ Missing required columns in flows ",
        publication_year,
        " file: ",
        paste(missing, collapse = ", ")
      ),
      call. = FALSE
    )
  }

  # Warn if value column contains negative values
  if (
    any(df$value < 0, na.rm = TRUE)
  ) {
    warning(
      "Negative values detected in value column.",
      call. = FALSE
    )
  }

  # Check academic_year format (yyyy/yy)
  invalid_academic_year <- !grepl(
    "^\\d{4}/\\d{2}$",
    df$academic_year
  ) & !is.na(df$academic_year)

  if (any(invalid_academic_year)) {
    warning(
      paste0(
        "❌ Invalid academic_year format detected. ",
        "Expected format: yyyy/yy (e.g. 2024/25). ",
        "Invalid values: ",
        paste(
          unique(df$academic_year[invalid_academic_year]),
          collapse = ", "
        )
      ),
      call. = FALSE
    )
  }

  df <- df %>%
    mutate(
      # create start year column
      start_year = as.integer(substr(academic_year, 1, 4))
    ) %>%
    # NQE trajectories are only for two years ahead
    # remove 3rd year row which has NA data
    # to prevent the table/downloads having an NA row
    filter(!is.na(value)) %>%
    # round values using round_five_up() because base R's round() uses
    # banker's rounding (round-to-even) for values ending in .5.
    # leaver rates are stored as proportions (e.g. 0.056 = 5.6%), so keep 3 dp.
    # entrant values are counts, so round to 0 dp.
    mutate(
      value = case_when(
        grepl("leaver", type, ignore.case = TRUE) ~
          dfeR::round_five_up(value, dp = 3),
        TRUE ~
          dfeR::round_five_up(value, dp = 0)
      )
    )

  df
}

# Read 2025 publication flow trajectory dataset

read_flows_2025_publication_data <- function(
  file = paste0("data/4_flow_trajectories_2025_publication_", twm_data_date, ".parquet")
) {
  read_flows_publication_data(
    file = file,
    publication_year = 2025
  )
}

# Read 2026 publication flow trajectory dataset

read_flows_2026_publication_data <- function(
  file = paste0("data/5_flow_trajectories_2026_publication_", twm_data_date, ".parquet")
) {
  read_flows_publication_data(
    file = file,
    publication_year = 2026
  )
}

# School Workforce Census (SWC) measures data ---------------------------------------------------------------------

# Display names for the three SWC measures shown on the
# School Workforce Census measures tab
swc_measure_names <- c(
  vacancies = "Teacher vacancy rate",
  entrants = "Qualified teacher entrant rate",
  leavers = "Qualified teacher leaver rate",
  ptr_qualified = "Pupil to qualified teacher ratio",
  ptr_all = "Pupil to teacher ratio (qualified and unqualified teachers)"
)

# Measures which are ratios (pupils per teacher) rather than rates (stored as
# proportions and shown as percentages)
swc_ratio_measures <- swc_measure_names[c("ptr_qualified", "ptr_all")]

# The two pupil to teacher ratio datasets are shown as a single option in the
# measure filter. A second filter then selects whether unqualified teachers are
# included. Names are the labels shown in that filter, values are the measure
# names in the data.
swc_ptr_label <- "Pupil to teacher ratio"

swc_ptr_teacher_types <- c(
  "Qualified teachers only" = swc_measure_names[["ptr_qualified"]],
  "Qualified and unqualified teachers" = swc_measure_names[["ptr_all"]]
)

# Display names for the measures shown on the Teacher retention and turnover, Teacher supply and sufficiency and Teacher qualifications and expertise tabs
swc_quality_measure_names <- c(
  in_service = "Percentage of teachers still in service after qualifying",
  qts = "Percentage of teachers with qualified teacher status",
  occasional = "Headcount of occasional teachers"
)

# Display names for the measures shown on the Teacher qualifications and expertise and Subject-level teacher supply tabs
swc_subject_measure_names <- c(
  specialism = "Specialism rate",
  teaching_hours = "Teaching hours",
  teachers_per_1000 = "Teachers per 1,000 pupils"
)

# Teachers per 1,000 pupils is a ratio rather than a percentage rate. It is on an FTE basis, not headcount
swc_ratio_measures <- c(
  swc_ratio_measures,
  swc_subject_measure_names["teachers_per_1000"]
)

# The subject representing all subjects on the subject filters. It is
# listed first in each measure's subject filter
swc_subject_overall <- "All subjects"

# Display names for the measures shown on the Teacher training and recruitment tab. These come
# from the Initial Teacher Training Census and Initial Teacher Training Performance Profiles
# rather than the SWC, but use the same chart / table / download layout
itt_measure_names <- c(
  trainees = "Number of PGITT trainees",
  need_met = "Performance against trainee need",
  qts_teaching = "4 month PGITT employment rate"
)

# Teaching hours and teachers per 1,000 pupils (full-time equivalent (FTE) teachers) on the
# Subject-level teacher supply tab come from the Teacher Workforce Model (TWM) rather than the SWC
twm_source <- "Teacher Workforce Model (TWM)"

# Data source of each PGITT measure, as shown in chart captions
itt_census_source <- "Initial Teacher Training Census"
itt_performance_profiles_source <- "Initial Teacher Training Performance Profiles"

# Publication year of each ITT source (academic year of the publication). Used in
# chart captions and, with "/" replaced by "-", in the publication URLs in global.R.
# Update these when new ITT publications are used.
itt_census_publication_year <- "2025/26"
itt_performance_profiles_publication_year <- "2024/25"

itt_measure_sources <- c(
  stats::setNames(
    rep(paste0(itt_census_source, ", ", itt_census_publication_year, " publication"), 2),
    itt_measure_names[c("trainees", "need_met")]
  ),
  stats::setNames(
    paste0(
      itt_performance_profiles_source,
      ", ",
      itt_performance_profiles_publication_year,
      " publication"
    ),
    itt_measure_names[["qts_teaching"]]
  )
)

# Measures which are counts (headcounts) rather than rates or ratios
swc_count_measures <- c(
  swc_quality_measure_names["occasional"],
  swc_subject_measure_names["teaching_hours"],
  itt_measure_names["trainees"]
)

# shared helper for reading the SWC measure datasets (vacancies, entrants,
# leavers and pupil to teacher ratios) because the file structure and
# processing steps are identical.
#
# Files are in wide format: one row per academic year (column 'category') and
# one column per breakdown (e.g. entrant type). Rates are stored as
# proportions (e.g. 0.056 = 5.6%). Ratios are stored as pupils per teacher
# (e.g. 17.3), selected with value_type = "ratio". Counts are headcounts
# (e.g. 16021), selected with value_type = "count".
#
# Returns long format with columns:
# measure, breakdown, academic_year, start_year, value

#
# Most files are now supplied in a long format (columns 'Academic year',
# 'School phase', 'Subject', 'Metric', 'Value' and sometimes 'Type',
# 'Years since qualification' and 'QA note'). Set breakdown_col to the column
# that holds the breakdown (e.g. 'School phase') to read these. They are
# reshaped to the wide layout above before processing.
# - breakdown_labels: named vector to relabel breakdown values (old = new)
# - add_total: add a 'Total' breakdown summing the others (for counts)

swc_long_to_wide <- function(
  df,
  breakdown_col,
  measure,
  breakdown_labels = NULL,
  add_total = FALSE
) {
  required_cols <- c("Academic year", breakdown_col, "Value")
  missing_cols <- setdiff(required_cols, names(df))

  if (length(missing_cols) > 0) {
    stop(
      paste0(
        "❌ Missing required columns in SWC ",
        measure,
        " file: ",
        paste(missing_cols, collapse = ", ")
      ),
      call. = FALSE
    )
  }

  df <- df %>%
    as.data.frame() %>%
    select(all_of(required_cols)) %>%
    # Some years are repeated in the source files with identical values
    distinct()

  if (anyDuplicated(df[c("Academic year", breakdown_col)]) > 0) {
    warning(
      paste0(
        "Duplicate breakdown and academic year rows found in SWC ",
        measure,
        " file. The first value has been kept."
      ),
      call. = FALSE
    )
    df <- df[!duplicated(df[c("Academic year", breakdown_col)]), ]
  }

  if (!is.null(breakdown_labels)) {
    relabel <- df[[breakdown_col]] %in% names(breakdown_labels)
    df[[breakdown_col]][relabel] <- unname(
      breakdown_labels[df[[breakdown_col]][relabel]]
    )
  }

  wide <- df %>%
    tidyr::pivot_wider(
      names_from = all_of(breakdown_col),
      values_from = "Value"
    ) %>%
    rename(category = `Academic year`) %>%
    as.data.frame()

  if (add_total) {
    wide$Total <- rowSums(wide[setdiff(names(wide), "category")])
  }

  wide
}

read_swc_measure_data <- function(
  file,
  measure,
  breakdown_order = NULL,
  dp = 3,
  value_type = c("rate", "ratio", "count"),
  max_rate = 1,
  breakdown_col = NULL,
  breakdown_labels = NULL,
  add_total = FALSE
) {
  value_type <- match.arg(value_type)

  df <- read_parquet(file)

  if (!is.null(breakdown_col)) {
    df <- swc_long_to_wide(
      df,
      breakdown_col = breakdown_col,
      measure = measure,
      breakdown_labels = breakdown_labels,
      add_total = add_total
    )
  }

  # required columns
  if (!"category" %in% names(df)) {
    stop(
      paste0("❌ Missing required columns in SWC ", measure, " file: category"),
      call. = FALSE
    )
  }

  breakdown_cols <- setdiff(names(df), "category")

  if (length(breakdown_cols) == 0) {
    stop(
      paste0(
        "❌ Missing required columns in SWC ",
        measure,
        " file: at least one breakdown column"
      ),
      call. = FALSE
    )
  }

  # breakdown columns must be numeric rates
  non_numeric <- breakdown_cols[!vapply(df[breakdown_cols], is.numeric, logical(1))]

  if (length(non_numeric) > 0) {
    stop(
      paste0(
        "❌ Non-numeric columns in SWC ",
        measure,
        " file: ",
        paste(non_numeric, collapse = ", ")
      ),
      call. = FALSE
    )
  }

  # Warn if values are negative, or if rates are above 100%
  all_values <- unlist(df[breakdown_cols], use.names = FALSE)

  if (value_type == "rate") {
    if (any(all_values < 0, na.rm = TRUE) || any(all_values > max_rate, na.rm = TRUE)) {
      warning(
        paste0(
          "Values outside the range 0 to ",
          max_rate,
          " detected in SWC ",
          measure,
          " file. Rates should be stored as proportions."
        ),
        call. = FALSE
      )
    }
  } else if (value_type == "ratio" && any(all_values <= 0, na.rm = TRUE)) {
    warning(
      paste0(
        "Zero or negative values detected in SWC ",
        measure,
        " file. Ratios should be positive."
      ),
      call. = FALSE
    )
  } else if (value_type == "count" && any(all_values < 0, na.rm = TRUE)) {
    warning(
      paste0("Negative values detected in SWC ", measure, " file."),
      call. = FALSE
    )
  }

  # Check academic_year format (yyyy/yy)
  invalid_academic_year <- !grepl("^\\d{4}/\\d{2}$", df$category) &
    !is.na(df$category)

  if (any(invalid_academic_year)) {
    warning(
      paste0(
        "❌ Invalid academic_year format detected. ",
        "Expected format: yyyy/yy (e.g. 2024/25). ",
        "Invalid values: ",
        paste(unique(df$category[invalid_academic_year]), collapse = ", ")
      ),
      call. = FALSE
    )
  }

  # Order breakdowns as requested, with any others after in file order
  breakdown_levels <- c(
    intersect(breakdown_order, breakdown_cols),
    setdiff(breakdown_cols, breakdown_order)
  )

  df %>%
    rename(academic_year = category) %>%
    tidyr::pivot_longer(
      cols = all_of(breakdown_cols),
      names_to = "breakdown",
      values_to = "value"
    ) %>%
    mutate(
      measure = measure,
      breakdown = factor(breakdown, levels = breakdown_levels),
      start_year = as.integer(substr(academic_year, 1, 4)),
      # round using round_five_up() because base R's round() uses banker's
      # rounding. Rates are proportions, so dp = 3 keeps 0.1 percentage points
      value = dfeR::round_five_up(value, dp = dp)
    ) %>%
    filter(!is.na(value)) %>%
    arrange(start_year, breakdown) %>%
    select(measure, breakdown, academic_year, start_year, value)
}

# The long format files label phases 'Primary' and 'Secondary'. They are
# relabelled to the names used across the dashboard
swc_phase_labels <- c(
  "Primary" = "State-funded nursery and primary",
  "Secondary" = "State-funded secondary"
)

# Read SWC teacher vacancy rate dataset
# Vacancy rates are small so are kept to 4 dp (0.01 percentage points)

read_swc_vacancies <- function(
  file = paste0("data/6_swc_vacancy_rate_", swc_data_date, ".parquet")
) {
  read_swc_measure_data(
    file = file,
    measure = swc_measure_names[["vacancies"]],
    breakdown_order = c(
      "State-funded nursery and primary",
      "State-funded secondary"
    ),
    dp = 4,
    breakdown_col = "School phase",
    breakdown_labels = swc_phase_labels,
  )
}

# Read SWC qualified teacher entrant rate dataset

read_swc_entrants <- function(
  file = paste0("data/7_swc_entrant_rate_", swc_data_date, ".parquet")
) {
  read_swc_measure_data(
    file = file,
    measure = swc_measure_names[["entrants"]],
    breakdown_order = c(
      "Total",
      "Newly qualified entrants",
      "Returners to state funded sector",
      "Deferred newly qualified entrants",
      "Entrants new to state funded sector"
    ),
    dp = 3,
    breakdown_col = "Type"
  )
}

# Read SWC qualified teacher leaver rate dataset

read_swc_leavers <- function(
  file = paste0("data/8_swc_leaver_rate_", swc_data_date, ".parquet")
) {
  read_swc_measure_data(
    file = file,
    measure = swc_measure_names[["leavers"]],
    breakdown_order = c("Total", "Out of service", "Retired", "Deceased"),
    dp = 3,
    breakdown_col = "Type"
  )
}

# Read SWC pupil to qualified teacher ratio dataset
# Ratios are pupils per teacher, kept to 1 dp as in the source

read_swc_ptr_qualified <- function(
  file = paste0("data/9_swc_ptr_qualified_", swc_data_date, ".parquet")
) {
  read_swc_measure_data(
    file = file,
    measure = swc_measure_names[["ptr_qualified"]],
    breakdown_order = c(
      "State-funded nursery and primary",
      "State-funded secondary"
    ),
    dp = 1,
    value_type = "ratio",
    breakdown_col = "School phase",
    breakdown_labels = swc_phase_labels
  )
}

# Read SWC pupil to teacher ratio dataset (qualified and unqualified teachers)

read_swc_ptr_all <- function(
  file = paste0("data/10_swc_ptr_all_", swc_data_date, ".parquet")
) {
  read_swc_measure_data(
    file = file,
    measure = swc_measure_names[["ptr_all"]],
    breakdown_order = c(
      "State-funded nursery and primary",
      "State-funded secondary"
    ),
    dp = 1,
    value_type = "ratio",
    breakdown_col = "School phase",
    breakdown_labels = swc_phase_labels,
  )
}

# Read SWC percentage of teachers still in service after qualifying dataset
# Breakdowns are the number of years after qualifying. Later qualifying years
# have no value for longer periods because that time has not yet passed.

read_swc_in_service <- function(
  file = paste0("data/11_swc_in_service_", swc_data_date, ".parquet")
) {
  read_swc_measure_data(
    file = file,
    measure = swc_quality_measure_names[["in_service"]],
    breakdown_order = c(
      "1 year after qualifying",
      "3 years after qualifying",
      "5 years after qualifying",
      "10 years after qualifying"
    ),
    dp = 3,
    breakdown_col = "Years since qualification"
  )
}

# Read SWC percentage of teachers with qualified teacher status (QTS) dataset

read_swc_qts <- function(
  file = paste0("data/12_swc_qts_", swc_data_date, ".parquet")
) {
  read_swc_measure_data(
    file = file,
    measure = swc_quality_measure_names[["qts"]],
    breakdown_order = c(
      "State-funded nursery and primary",
      "State-funded secondary"
    ),
    dp = 3,
    breakdown_col = "School phase",
    breakdown_labels = swc_phase_labels,
  )
}

# Read SWC headcount of occasional teachers dataset
# Values are counts of teachers, so kept to 0 dp

read_swc_occasional <- function(
  file = paste0("data/13_swc_occasional_teachers_", swc_data_date, ".parquet")
) {
  read_swc_measure_data(
    file = file,
    measure = swc_quality_measure_names[["occasional"]],
    breakdown_order = c(
      "Total",
      "State-funded nursery and primary",
      "State-funded secondary"
    ),
    dp = 0,
    value_type = "count",
    breakdown_col = "School phase",
    breakdown_labels = swc_phase_labels, ,
    # The file holds primary and secondary counts, so the total is derived
    add_total = TRUE
  )
}

# Read SWC specialism rate dataset
#
# The specialism rate (proportion of hours taught by a teacher with a relevant
# post A level qualification) is supplied in long format with one row per
# academic year and subject. 'Total' is relabelled 'All subjects' and listed
# first, followed by subjects alphabetically.

read_swc_specialism <- function(
  file = paste0("data/14_swc_specialism_rate_", swc_data_date, ".parquet")
) {
  df <- read_swc_measure_data(
    file = file,
    measure = swc_subject_measure_names[["specialism"]],
    dp = 3,
    breakdown_col = "Subject",
    breakdown_labels = c("Total" = swc_subject_overall)
  ) %>%
    mutate(breakdown = as.character(breakdown))

  subject_levels <- c(
    swc_subject_overall,
    sort(setdiff(unique(df$breakdown), swc_subject_overall))
  )

  df %>%
    mutate(breakdown = factor(breakdown, levels = subject_levels)) %>%
    arrange(start_year, breakdown)
}

# Read a long format TWM subject dataset (FTE teachers per 1,000 pupils or teaching hours)
#
# Teaching hours and FTE teachers per 1,000 pupils are supplied in long format
# (one row per academic year and subject, with columns 'Academic year',
# 'School phase', 'Subject' and 'Value'). The files only cover secondary
# schools. 'Total' in the files
# is relabelled 'All subjects' and listed first, followed by subjects
# alphabetically.
#
# Returns long format with columns:
# measure, breakdown, academic_year, start_year, value

swc_long_col_names <- c(
  "Academic year" = "academic_year",
  "School phase" = "school_phase",
  "Subject" = "subject",
  "Value" = "value"
)

read_swc_subject_long <- function(
  file,
  measure,
  dp,
  value_type = c("ratio", "count")
) {
  value_type <- match.arg(value_type)

  df <- read_parquet(file)

  # Use lower case names internally
  names(df)[names(df) %in% names(swc_long_col_names)] <- swc_long_col_names[
    names(df)[names(df) %in% names(swc_long_col_names)]
  ]

  # Some years are repeated in the source files with identical values
  df <- df[!duplicated(df[intersect(
    c("academic_year", "school_phase", "subject", "value"),
    names(df)
  )]), ]

  required_cols <- c("academic_year", "school_phase", "subject", "value")
  missing_cols <- setdiff(required_cols, names(df))

  if (length(missing_cols) > 0) {
    stop(
      paste0(
        "❌ Missing required columns in SWC ",
        measure,
        " file: ",
        paste(missing_cols, collapse = ", ")
      ),
      call. = FALSE
    )
  }

  if (!is.numeric(df$value)) {
    stop(
      paste0("❌ Non-numeric value column in SWC ", measure, " file"),
      call. = FALSE
    )
  }

  if (any(df$school_phase != "Secondary", na.rm = TRUE)) {
    warning(
      paste0(
        "Unexpected school phase in SWC ",
        measure,
        " file. Only 'Secondary' is expected."
      ),
      call. = FALSE
    )
  }

  if (any(df$value < 0, na.rm = TRUE)) {
    warning(
      paste0("Negative values detected in SWC ", measure, " file."),
      call. = FALSE
    )
  }

  if (anyDuplicated(df[c("academic_year", "subject")]) > 0) {
    warning(
      paste0(
        "Duplicate subject and academic year rows found in SWC ",
        measure,
        " file. The first value has been kept."
      ),
      call. = FALSE
    )
  }

  invalid_academic_year <- !grepl("^\\d{4}/\\d{2}$", df$academic_year) &
    !is.na(df$academic_year)

  if (any(invalid_academic_year)) {
    warning(
      paste0(
        "❌ Invalid academic_year format detected. ",
        "Expected format: yyyy/yy (e.g. 2024/25). ",
        "Invalid values: ",
        paste(unique(df$academic_year[invalid_academic_year]), collapse = ", ")
      ),
      call. = FALSE
    )
  }

  # The source files label the figure across all subjects 'Total'. It is
  # relabelled to match the specialism rate data
  df <- df %>%
    mutate(subject = if_else(subject == "Total", "All subjects", subject))

  subject_levels <- c(
    "All subjects",
    sort(setdiff(unique(df$subject), "All subjects"))
  )

  df %>%
    distinct(academic_year, subject, .keep_all = TRUE) %>%
    mutate(
      measure = measure,
      breakdown = factor(subject, levels = subject_levels),
      start_year = as.integer(substr(academic_year, 1, 4)),
      value = dfeR::round_five_up(value, dp = dp)
    ) %>%
    filter(!is.na(value)) %>%
    arrange(start_year, breakdown) %>%
    select(measure, breakdown, academic_year, start_year, value)
}

# Read TWM teaching hours dataset (from the Teacher Workforce Model, not the SWC)
# Hours taught, from the Teacher Workforce Model (TWM), kept as whole hours

read_twm_teaching_hours <- function(
  file = paste0("data/19_twm_teaching_hours_", swc_data_date, ".parquet")
) {
  read_swc_subject_long(
    file = file,
    measure = swc_subject_measure_names[["teaching_hours"]],
    dp = 0,
    value_type = "count"
  )
}

# Read TWM teachers per 1,000 pupils dataset
# Full-time equivalent (FTE) teachers, not headcount
# Values are published to 2 dp, and some subjects are small (below 0.1)

read_twm_teachers_per_1000 <- function(
  file = paste0("data/20_twm_teachers_per_1000_pupils_", swc_data_date, ".parquet")
) {
  read_swc_subject_long(
    file = file,
    measure = swc_subject_measure_names[["teachers_per_1000"]],
    dp = 2,
    value_type = "ratio"
  )
}

# Initial Teacher Training Census and Initial Teacher Training Performance Profiles data ------------------------------------------

# These files have the same wide structure as the SWC files (one row per
# academic year in 'category', one column per phase), so are read with
# read_swc_measure_data().

# Read Initial Teacher Training Census number of PGITT trainees dataset
# Values are counts of trainees, so kept to 0 dp

read_itt_trainees <- function(
  file = paste0("data/16_pgitt_trainees_", itt_data_date, ".parquet")
) {
  read_swc_measure_data(
    file = file,
    measure = itt_measure_names[["trainees"]],
    breakdown_order = c("Primary", "Secondary"),
    dp = 0,
    value_type = "count",
    breakdown_col = "School phase"
  )
}

# Read Initial Teacher Training Census percentage of PGITT trainee need met dataset
# Recruitment can exceed need, so rates above 100% are expected (up to 200%
# before a warning). The file is supplied as 'performance against target'. Older
# files had a '100% line' column, a chart reference line rather than data, so
# it is dropped if present (the chart draws its own 100% line).

read_itt_need_met <- function(
  file = paste0("data/17_performance_against_target_", itt_data_date, ".parquet")
) {
  read_swc_measure_data(
    file = file,
    measure = itt_measure_names[["need_met"]],
    breakdown_order = c("Primary", "Secondary"),
    dp = 2,
    max_rate = 2,
    breakdown_col = "School phase"
  ) %>%
    filter(breakdown != "100% line") %>%
    mutate(breakdown = droplevels(breakdown))
}

# Read Initial Teacher Training Performance Profiles percentage of PGITT trainees that achieved QTS
# and were teaching in a state-funded school

read_itt_qts_teaching <- function(
  file = paste0("data/18_employment_rate_", itt_data_date, ".parquet")
) {
  read_swc_measure_data(
    file = file,
    measure = itt_measure_names[["qts_teaching"]],
    breakdown_order = c("Primary", "Secondary"),
    dp = 2,
    breakdown_col = "School phase"
  )
}
