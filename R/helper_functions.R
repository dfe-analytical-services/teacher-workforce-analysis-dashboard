# --------------------------------------------------------------------------------------
# This is the helper file, filled with lots of helpful functions!
#
# It is commonly used as an R script to store custom functions used through the
# app to keep the rest of the app code easier to read.
# --------------------------------------------------------------------------------------

# --------------------------------------------------------------------------------------
# Date and academic year formatting
# --------------------------------------------------------------------------------------

# Academic year label from a start year, e.g. 2026 -> "2026/27".
# Use sep = "-" for the URL/file name style, e.g. "2026-27".
academic_year_label <- function(start_year, sep = "/") {
  start_year <- as.integer(start_year)
  paste0(start_year, sep, sprintf("%02d", (start_year + 1L) %% 100L))
}

# Convert a "yyyy-mm-dd" date to the dd/mm/yyyy format used in the dashboard,
# e.g. "2026-04-23" -> "23/04/2026"
format_dashboard_date <- function(date) {
  date <- as.Date(date)
  paste(
    format(date, "%d"),
    format(date, "%m"),
    format(date, "%Y"),
    sep = "/"
  )
}

# --------------------------------------------------------------------------------------
# Calculate change in pupil and teacher numbers between two start years
# --------------------------------------------------------------------------------------

# Filters the input dataset to from_year and to_year, orders by year, and
# calculates absolute and percentage changes in pupil and teacher numbers.
#
# param: df A data frame containing pupil and teacher numbers by start year.
#   Must include columns:
#   - start_year
#   - pupil_numbers
#   - teacher_numbers
#   - phase (e.g. "Primary"/"Secondary"), carried through unchanged so
#     downstream summary text can reference it.
# param: from_year Start year to compare from (e.g. the last census year)
# param: to_year Start year to compare to (e.g. the final projection year)
#
# return: A data frame with additional columns:
#   - pupil_diff
#   - pupil_pct
#   - teacher_diff
#   - teacher_pct
#
# example:
# calc_pt_change(df, from_year = 2024, to_year = 2027)
# --------------------------------------------------------------------------------------

calc_pt_change <- function(df, from_year, to_year) {
  # Error if either comparison year is missing

  required_years <- c(from_year, to_year)
  years_present <- sort(unique(df$start_year))

  if (!all(required_years %in% years_present)) {
    missing_years <- setdiff(required_years, years_present)

    stop(
      "Missing required start_year(s): ",
      paste(missing_years, collapse = ", "),
      ". Data for both ", from_year, " and ", to_year, " is required.",
      call. = FALSE
    )
  }

  df %>%
    # Keep only start years of interest
    dplyr::filter(start_year %in% required_years) %>%
    # Ensure correct ordering for lag calculations
    dplyr::arrange(start_year) %>%
    # Calculate absolute and percentage changes
    dplyr::mutate(
      pupil_diff = pupil_numbers - dplyr::lag(pupil_numbers),
      pupil_pct = (pupil_diff / dplyr::lag(pupil_numbers)) * 100,
      teacher_diff = teacher_numbers - dplyr::lag(teacher_numbers),
      teacher_pct = (teacher_diff / dplyr::lag(teacher_numbers)) * 100
    )
}

# --------------------------------------------------------------------------------------
# Build summary text for change in pupil and teacher numbers between two years
# --------------------------------------------------------------------------------------

# Takes a data frame of changes (as produced by `calc_pt_change`)
# and returns a human-readable summary sentence describing projected
# changes between the earlier and later start year in the data.
#
# param: df_change A data frame containing change metrics for two start years.
#   Must include a `phase` column (e.g. "Primary"/"Secondary"), which is
#   used to describe the pupils as "primary pupils" or "secondary pupils"
#   in the summary sentence.
#
# return: A single character string suitable for display in a Shiny text output.
#
# example:
# build_pupil_teacher_summary(df_change)
# --------------------------------------------------------------------------------------

build_pupil_teacher_summary <- function(df_change) {
  from_year <- min(df_change$start_year)
  to_year <- max(df_change$start_year)

  # Extract the later row (where differences are defined)
  df_27 <- df_change[df_change$start_year == to_year, ]

  # Determine directional wording for changes
  pupil_dir <- if (df_27$pupil_diff > 0) "more" else "fewer"
  teacher_dir <- if (df_27$teacher_diff > 0) "higher" else "lower"

  # Add in phase e.g. gives "primary pupils"/"secondary pupils"
  pupil_label <- paste(tolower(unique(df_27$phase)[1]), "pupils")

  # Construct summary sentence
  paste0(
    "DfE projects that there will be ",
    scales::label_comma()(abs(df_27$pupil_diff)),
    " ",
    pupil_dir,
    " ",
    pupil_label,
    " (",
    sprintf(
      "%.1f%%",
      dfeR::round_five_up(df_27$pupil_pct, dp = 1)
    ),
    ") ",
    "and teacher demand will be ",
    scales::label_comma()(abs(df_27$teacher_diff)),
    " ",
    teacher_dir,
    " (",
    sprintf(
      "%.1f%%",
      dfeR::round_five_up(df_27$teacher_pct, dp = 1)
    ),
    ") ",
    "in ", academic_year_label(to_year),
    " compared to ", academic_year_label(from_year), "."
  )
}

# --------------------------------------------------------------------------------------
# Build dynamic title for PGITT trainee need time series outputs
# --------------------------------------------------------------------------------------

# Takes a filtered PGITT trainee need data frame (by phase and subject)
# and returns a human-readable title describing the selected phase/subject
# and academic year range covered by the data.
#
# Generates the title displayed in the chart and above the table
# on the PGITT trainee need time series tab
#
# param: df A data frame containing PGITT trainee need data with the
#             following fields:
#             - phase
#             - subject
#             - start_year
#
# return: A single character string suitable for use as a plot title
#         or table caption in a Shiny app.
# --------------------------------------------------------------------------------------

build_pgitt_need_ts_title <- function(df) {
  phase_val <- unique(df$phase)[1]
  subject_val <- unique(df$subject)[1]

  min_year <- min(df$start_year, na.rm = TRUE)
  max_year <- max(df$start_year, na.rm = TRUE)

  title_prefix <- dplyr::case_when(
    phase_val == "Primary" ~ "Primary",
    phase_val == "Secondary" & subject_val == "Total" ~ "Secondary",
    phase_val == "Secondary" & subject_val != "Total" ~ subject_val,
    TRUE ~ subject_val
  )

  paste0(
    title_prefix,
    " PGITT trainee need ",
    min_year,
    "/",
    sprintf("%02d", (min_year + 1) %% 100),
    " to ",
    max_year,
    "/",
    sprintf("%02d", (max_year + 1) %% 100)
  )
}

# --------------------------------------------------------------------------------------
# Build dynamic title for drivers analysis table 1
# --------------------------------------------------------------------------------------
#
# Takes a filtered drivers analysis data frame (by phase and subject)
# and returns a human-readable title describing the selected phase/subject
# and academic year range covered by the data.
#
# Generates the title displayed above the first table on the Drivers of Change tab
#
# param: df A drivers analysis data frame with the
#            following fields:
#            - phase (e.g. "Primary", "Secondary")
#            - subject (e.g. "Total", "Maths")
#            - start_year (numeric or character, e.g. 2025)
#
# return: A single character string suitable for use as a plot title
#         or table caption in a Shiny app.
# --------------------------------------------------------------------------------------

build_drivers_table_title <- function(df) {
  need_years <- sub(" PGITT need$", "", drivers_need_labels(df$driver))
  phase_val <- unique(df$phase)[1]
  subject_val <- unique(df$subject)[1]

  title_prefix <- dplyr::case_when(
    phase_val == "Primary" ~ "Primary",
    phase_val == "Secondary" & subject_val == "Total" ~ "Secondary",
    phase_val == "Secondary" & subject_val != "Total" ~ subject_val,
    TRUE ~ subject_val
  )

  paste0(
    title_prefix,
    " PGITT trainee need: ",
    need_years[["previous"]],
    " vs ",
    need_years[["current"]]
  )
}

# --------------------------------------------------------------------------------------
# Identify the previous and current PGITT need rows in the drivers analysis
# --------------------------------------------------------------------------------------
#
# The drivers data has one row for last year's and one for this year's PGITT
# need, labelled e.g. "2025/26 PGITT need" and "2026/27 PGITT need". Deriving
# them from the data means the labels don't need updating each publication.
#
# param: drivers A character vector of driver names
#
# return: A named character vector with elements "previous" and "current"
# --------------------------------------------------------------------------------------

drivers_need_labels <- function(drivers) {
  labels <- sort(unique(grep(
    "^\\d{4}/\\d{2} PGITT need$",
    as.character(drivers),
    value = TRUE
  )))

  if (length(labels) != 2) {
    stop(
      "Expected exactly two 'yyyy/yy PGITT need' drivers, found: ",
      paste(labels, collapse = ", "),
      call. = FALSE
    )
  }

  c(previous = labels[1], current = labels[2])
}

# --------------------------------------------------------------------------------------
# Build dynamic title for flow trajectories outputs
# --------------------------------------------------------------------------------------
#
# Takes a filtered flow trajectories data frame and returns a character
# string describing the selected phase / subject and flow type.
#
# Generates the title displayed in the chart and above the table
# on the Flow trajectories tab
#
# param: df A data frame containing at least the following columns:
#           - phase
#           - subject
#           - type
#
# return: A single character string suitable for use as a plot title
#
# --------------------------------------------------------------------------------------

build_flow_traj_title <- function(df) {
  # Defensive checks
  required_cols <- c("phase", "subject", "type")
  missing_cols <- setdiff(required_cols, names(df))

  if (length(missing_cols) > 0) {
    stop(
      "build_flow_traj_title(): data frame is missing required columns: ",
      paste(missing_cols, collapse = ", ")
    )
  }

  # Extract unique values
  phase_val <- unique(df$phase)[1]
  subject_val <- unique(df$subject)[1]
  type_val <- unique(df$type)[1]

  # Build title prefix
  title_prefix <- dplyr::case_when(
    phase_val == "Primary" ~ "Primary",
    phase_val == "Secondary" & subject_val == "Total" ~ "Secondary",
    phase_val == "Secondary" & subject_val != "Total" ~ subject_val,
    TRUE ~ subject_val
  )

  # Final title
  paste0(
    title_prefix,
    " ",
    tolower(type_val),
    " trajectory"
  )
}

# --------------------------------------------------------------------------------------
# Number of decimal places / label accuracy for SWC measure percentages
# --------------------------------------------------------------------------------------
#
# Vacancy rates are much smaller than entrant and leaver rates (well under 1%),
# so are shown to 2 decimal places of a percentage (accuracy 0.01). Entrant and
# leaver rates are shown to 1 decimal place (accuracy 0.1).
#
# param: measure A character string, one of the values in swc_measure_names
#
# return: A single number suitable for the `accuracy` argument of
#         scales::label_percent()
#
# --------------------------------------------------------------------------------------

swc_percent_accuracy <- function(measure) {
  measure <- as.character(measure)[1]

  if (identical(measure, swc_measure_names[["vacancies"]])) {
    0.01
  } else if (measure %in% itt_measure_names) {
    # Initial Teacher Training Census and performance profiles percentages are published as whole numbers
    1
  } else {
    0.1
  }
}

# --------------------------------------------------------------------------------------
# Data source for a measure shown on the SWC style tabs
# --------------------------------------------------------------------------------------
#
# Teacher training and recruitment measures come from the Initial Teacher Training Census or Initial Teacher Training Performance Profiles, and teaching
# hours and teachers per 1,000 pupils come from the Teacher Workforce Model (TWM); all other measures come from
# the School Workforce Census (SWC).
#
# param: measure A character string, a measure name
#
# return: A character string naming the data source, e.g. for chart captions
#
# --------------------------------------------------------------------------------------

swc_data_source <- function(measure) {
  measure <- as.character(measure)[1]

  if (measure %in% names(itt_measure_sources)) {
    itt_measure_sources[[measure]]
  } else if (measure %in% swc_subject_measure_names[c("teaching_hours", "teachers_per_1000")]) {
    twm_source
  } else {
    "School Workforce Census (SWC)"
  }
}

# --------------------------------------------------------------------------------------
# Subject choices for each measure
# --------------------------------------------------------------------------------------
#
# Each measure can have its own list of subjects. The overall figure
# (swc_subject_overall, 'All subjects') is listed first, followed by the other
# subjects alphabetically.
#
# param: data Long-format data with columns measure and breakdown
# param: measures A character vector of measure names
#
# return: A named list, with measure names as names and the subject choices for
#         that measure as values
#
# --------------------------------------------------------------------------------------

swc_breakdown_choices_by_measure <- function(data, measures) {
  lapply(
    stats::setNames(measures, measures),
    function(m) {
      subjects <- unique(as.character(data$breakdown[data$measure == m]))
      c(
        intersect(swc_subject_overall, subjects),
        sort(setdiff(subjects, swc_subject_overall))
      )
    }
  )
}

# --------------------------------------------------------------------------------------
# Link to a data source, opening in a new tab
# --------------------------------------------------------------------------------------
#
# param: text Link text
# param: url Link address
#
# return: An HTML anchor tag
#
# --------------------------------------------------------------------------------------

source_link <- function(text, url) {
  tags$a(text, href = url, target = "_blank", rel = "noopener noreferrer")
}

# Adds a full stop straight after a link (or links). Written as a single piece of
# HTML because separate elements are rendered with a space between them
with_full_stop <- function(x) {
  htmltools::HTML(paste0(as.character(x), "."))
}

# --------------------------------------------------------------------------------------
# Convert the selected filter options to the measure name used in the SWC data
# --------------------------------------------------------------------------------------
#
# The two pupil to teacher ratio measures share one option in the measure filter
# (swc_ptr_label). The teacher type filter then picks which dataset is used.
# All other measures are returned unchanged.
#
# param: measure A character string, the option selected in the measure filter
# param: teacher_type A character string, the option selected in the teacher type
#        filter (a name of swc_ptr_teacher_types). Only used for the pupil to
#        teacher ratio
#
# return: A character string, a value in swc_measure_names
#
# --------------------------------------------------------------------------------------

swc_resolve_measure <- function(measure, teacher_type = NULL) {
  if (identical(as.character(measure), swc_ptr_label)) {
    if (is.null(teacher_type) || !teacher_type %in% names(swc_ptr_teacher_types)) {
      stop("swc_resolve_measure(): `teacher_type` must be one of: ", toString(names(swc_ptr_teacher_types)))
    }
    return(unname(swc_ptr_teacher_types[[teacher_type]]))
  }
  as.character(measure)
}

# --------------------------------------------------------------------------------------
# Is an SWC measure a ratio (pupils per teacher) rather than a percentage rate?
# --------------------------------------------------------------------------------------
#
# param: measure A character string, one of the values in swc_measure_names
#
# return: TRUE for the pupil to teacher ratio measures, otherwise FALSE
#
# --------------------------------------------------------------------------------------

swc_is_ratio <- function(measure) {
  as.character(measure)[1] %in% swc_ratio_measures
}

# --------------------------------------------------------------------------------------
# Type of value for an SWC measure: "rate", "ratio" or "count"
# --------------------------------------------------------------------------------------
#
# - rate: stored as a proportion and shown as a percentage
# - ratio: pupils per teacher
# - count: a headcount
#
# param: measure A character string, one of the SWC measure names
#
# return: One of "rate", "ratio" or "count"
#
# --------------------------------------------------------------------------------------

swc_value_type <- function(measure) {
  measure <- as.character(measure)[1]

  if (measure %in% swc_ratio_measures) {
    "ratio"
  } else if (measure %in% swc_count_measures) {
    "count"
  } else {
    "rate"
  }
}

# --------------------------------------------------------------------------------------
# Number of decimal places shown for an SWC measure
# --------------------------------------------------------------------------------------
#
# Vacancy rates are shown to 2 dp of a percentage, counts to 0 dp, and all other
# rates and ratios to 1 dp.
#
# --------------------------------------------------------------------------------------

swc_value_digits <- function(measure) {
  if (swc_value_type(measure) == "count") {
    0
  } else if (identical(as.character(measure)[1], swc_subject_measure_names[["teachers_per_1000"]])) {
    # Some subjects have fewer than 0.1 teachers per 1,000 pupils
    2
  } else if (swc_value_type(measure) == "rate" && swc_percent_accuracy(measure) == 1) {
    0
  } else if (swc_percent_accuracy(measure) == 0.01) {
    2
  } else {
    1
  }
}

# --------------------------------------------------------------------------------------
# Axis titles for SWC charts
# --------------------------------------------------------------------------------------
#
# The percentage of teachers still in service after qualifying is reported by
# the academic year in which teachers qualified, so has its own x axis title.
# Rates have "(%)" added to the y axis title; ratios and counts use the
# measure name alone.
#
# --------------------------------------------------------------------------------------

swc_x_axis_title <- function(measure) {
  measure <- as.character(measure)[1]

  if (identical(measure, swc_quality_measure_names[["in_service"]])) {
    "Academic year of qualification"
  } else if (identical(measure, itt_measure_names[["qts_teaching"]])) {
    # Initial Teacher Training Performance Profiles report trainees by the year they trained
    "Academic year of training"
  } else {
    "Academic year"
  }
}

swc_y_axis_title <- function(measure) {
  # The chart title (the measure name) leaves out "QTS", so the y axis uses the abbreviation
  if (identical(as.character(measure)[1], swc_quality_measure_names[["qts"]])) {
    "Percentage of teachers with QTS"
  } else if (swc_value_type(measure) == "rate") {
    paste0(as.character(measure)[1], " (%)")
  } else {
    as.character(measure)[1]
  }
}

# --------------------------------------------------------------------------------------
# Value labelling function for an SWC measure
# --------------------------------------------------------------------------------------
#
# Returns a function which formats values for chart axes and hover labels:
# percentages for rates (e.g. 0.056 -> "5.6%") and numbers to 1 decimal place
# for ratios (e.g. 17.3 -> "17.3").
#
# param: measure A character string, one of the values in swc_measure_names
#
# return: A function suitable for use as a ggplot2 `labels` argument
#
# --------------------------------------------------------------------------------------

swc_value_labeller <- function(measure) {
  switch(swc_value_type(measure),
    ratio = scales::label_number(accuracy = 10^-swc_value_digits(measure)),
    count = scales::label_comma(accuracy = 1),
    scales::label_percent(accuracy = swc_percent_accuracy(measure))
  )
}

# --------------------------------------------------------------------------------------
# Build dynamic title for SWC measures outputs
# --------------------------------------------------------------------------------------
#
# Takes a filtered SWC measures data frame and returns a character string
# describing the selected measure and the academic year range covered.
#
# Generates the title displayed in the chart and above the table
# on the School Workforce Census measures tab
#
# param: df A data frame containing at least the following columns:
#           - measure
#           - start_year
#           - academic_year
#
# param: breakdown_label Optional character string naming the selected
#        breakdown (e.g. subject) to include in the title
#
# return: A single character string suitable for use as a plot title
#
# --------------------------------------------------------------------------------------

build_swc_measure_title <- function(df, breakdown_label = NULL) {
  # Defensive checks
  required_cols <- c("measure", "start_year", "academic_year")
  missing_cols <- setdiff(required_cols, names(df))

  if (length(missing_cols) > 0) {
    stop(
      "build_swc_measure_title(): data frame is missing required columns: ",
      paste(missing_cols, collapse = ", ")
    )
  }

  measure_val <- as.character(unique(df$measure))[1]

  first_year <- df$academic_year[which.min(df$start_year)]
  last_year <- df$academic_year[which.max(df$start_year)]

  # Optionally name the selected breakdown, e.g. the selected subject
  measure_label <- if (is.null(breakdown_label)) {
    measure_val
  } else {
    paste0(measure_val, ": ", breakdown_label)
  }

  paste0(measure_label, ", ", first_year, " to ", last_year)
}

# --------------------------------------------------------------------------------------
# Build text summarising the latest year against the previous year for a measure
# --------------------------------------------------------------------------------------
#
# Used for the text line below the charts in the Wider teacher supply metrics tabs.
# Nothing is hardcoded: the latest year, the previous year and the values all come
# from the data passed in, so the text updates when the data or selected measure does.
#
# If the measure has an overall breakdown ("Total" or "All subjects") only that is
# summarised, rather than every subject or type selected on the chart. Otherwise
# (e.g. primary and secondary phases) each breakdown gets its own sentence. The latest
# year is found separately for each breakdown, as some measures (e.g. leaver rates, or
# teachers still in service after a number of years) end in different years.
#
# Rates are described using percentage point changes, ratios and counts using the
# absolute change and the percentage change.
#
# param: df A data frame for one measure, with columns measure, breakdown, academic_year,
#        start_year and value (as returned by the SWC, ITT and TWM data readers)
# param: total_breakdowns Names of breakdowns which are an overall total, in order of preference
#
# return: A character vector with one sentence per breakdown summarised (named with the
#         breakdown when more than one is summarised). Empty if df has no rows.
#
# --------------------------------------------------------------------------------------

build_latest_year_summary <- function(df, total_breakdowns = c("Total", "All subjects")) {
  required_cols <- c("measure", "breakdown", "academic_year", "start_year", "value")
  missing_cols <- setdiff(required_cols, names(df))

  if (length(missing_cols) > 0) {
    stop(
      "build_latest_year_summary(): data frame is missing required columns: ",
      paste(missing_cols, collapse = ", ")
    )
  }

  df <- df[!is.na(df$value), , drop = FALSE]

  if (nrow(df) == 0) {
    return(character(0))
  }

  df$breakdown <- as.character(df$breakdown)
  measure <- as.character(df$measure[1])

  # Use the overall total if there is one, otherwise summarise every breakdown
  total <- intersect(total_breakdowns, unique(df$breakdown))
  breakdowns <- if (length(total) > 0) total[1] else unique(df$breakdown)

  value_type <- swc_value_type(measure)
  digits <- swc_value_digits(measure)
  label_value <- swc_value_labeller(measure)

  # Name the measure in the sentence, with the first letter lower-cased to follow "the"
  # (only the first letter, so acronyms such as PGITT are kept)
  measure_text <- paste0(tolower(substr(measure, 1, 1)), substr(measure, 2, nchar(measure)))
  if (grepl("^teachers per", measure_text)) measure_text <- paste("number of", measure_text)
  verb <- if (grepl("hours$", measure_text)) "were" else "was"

  sentences <- vapply(breakdowns, function(b) {
    d <- df[df$breakdown == b, , drop = FALSE]
    latest <- d[which.max(d$start_year), , drop = FALSE]
    previous <- d[d$start_year == latest$start_year - 1, , drop = FALSE]

    start <- paste0(
      "In ", latest$academic_year, " the ", measure_text, " ", verb, " ",
      label_value(latest$value), "."
    )

    if (nrow(previous) == 0) {
      return(paste(start, "There is no data for the previous year to compare with."))
    }

    if (value_type == "rate") {
      # Percentage point change, compared after rounding to the number of decimal places shown
      change <- dfeR::round_five_up((latest$value - previous$value) * 100, dp = digits)
      size <- paste0(format(abs(change), nsmall = digits, trim = TRUE), " percentage points")
    } else {
      change <- dfeR::round_five_up(latest$value - previous$value, dp = digits)
      pct <- dfeR::round_five_up(abs(latest$value - previous$value) / abs(previous$value) * 100, dp = 1)
      size <- paste0(
        label_value(abs(latest$value - previous$value)),
        if (is.finite(pct)) paste0(" (", format(pct, nsmall = 1, trim = TRUE), "%)")
      )
    }

    comparison <- if (change > 0) {
      paste0(size, " higher than")
    } else if (change < 0) {
      paste0(size, " lower than")
    } else {
      "unchanged from"
    }

    paste0(
      start, " This is ", comparison, " the previous year (",
      previous$academic_year, ": ", label_value(previous$value), ")."
    )
  }, character(1))

  if (length(breakdowns) > 1) {
    sentences <- stats::setNames(sentences, breakdowns)
  } else {
    sentences <- unname(sentences)
  }

  sentences
}

# --------------------------------------------------------------------------------------
# Create tabbed output panel with optional chart, table, and download tabs
# --------------------------------------------------------------------------------------
#
# Generates a bslib `navset_tab` containing up to three tabs:
# "Chart", "Table", and "Download".
#
# Tabs are only included when the corresponding output object is supplied.
# This allows a consistent tabbed layout to be reused across app outputs
# while supporting views that may not require a table or download section.
#
# Additional spacing is applied above the contents of the "Table" and
# "Download" tabs to ensure consistent visual presentation.
#
# param: id A character string used to create a unique tabset panel ID.
#
# param: chart_output A Shiny UI output object to display in the "Chart" tab.
#        This argument is required.
#
# param: table_output An optional Shiny UI output object to display in the
#        "Table" tab. If NULL, the tab is omitted.
#
# param: download_output An optional Shiny UI output object to display in the
#        "Download" tab. If NULL, the tab is omitted.
#
# return: A bslib `navset_tab` containing the supplied tabs.
#
# example:
# create_output_tabs(
#   id = "pgitt_need",
#   chart_output = plotOutput("need_plot"),
#   table_output = reactableOutput("need_table"),
#   download_output = downloadButton("download_data")
# )
#
# --------------------------------------------------------------------------------------

create_output_tabs <- function(
  id,
  chart_output,
  table_output = NULL,
  download_output = NULL
) {
  tabs <- Filter(
    Negate(is.null),
    list(
      if (!is.null(chart_output)) bslib::nav_panel("Chart", chart_output),
      if (!is.null(table_output)) {
        bslib::nav_panel(
          "Table",
          div(style = "margin-top: 20px;", table_output)
        )
      },
      if (!is.null(download_output)) {
        bslib::nav_panel(
          "Download",
          div(style = "margin-top: 40px;", download_output)
        )
      }
    )
  )

  do.call(bslib::navset_tab, c(list(id = paste0("main_tabs_", id)), tabs))
}
