# -----------------------------------------------------------------------------
# This is the global file.
#
# Use it to store functions, library calls, source files etc.
#
# Moving these out of the server file and into here improves performance as the
# global file is run only once when the app launches and stays consistent
# across users whereas the server and UI files are constantly interacting and
# responsive to user input.
#
# Library calls ---------------------------------------------------------------
shhh <- suppressPackageStartupMessages # It's a library, so shhh!

# Dual hosting package
shhh(library(rsconnect))

# Core Shiny and R packages
shhh(library(shiny))
shhh(library(bslib))
shhh(library(rstudioapi))

# Custom packages
shhh(library(dfeR))
shhh(library(dfeshiny))
shhh(library(shinyGovstyle))

# Creating charts and tables
shhh(library(ggplot2))
shhh(library(htmltools))
shhh(library(reactable))
shhh(library(svglite))
shhh(library(afcharts))
shhh(library(showtext))

# Reading parquet files
shhh(library(arrow))

# Data and string manipulation
shhh(library(dplyr))
shhh(library(stringr))
shhh(library(ggiraph))
shhh(library(janitor))

# Shiny extensions
shhh(library(shinyjs))
shhh(library(tools))
shhh(library(shinytitle))
shhh(library(xfun))
shhh(library(metathis))
shhh(library(shinyalert))

# Dependencies needed for testing or CI but not for the app itself ------------
# The if(FALSE) block ensures dependency scanners (e.g. renv::dependencies())
# see these packages and keep them in renv.lock, while preventing them from
# being loaded when the app starts saving on load time.
if (FALSE) {
  library(shinytest2)
  library(rsconnect)
  library(chromote)
  library(testthat)
}

# Source scripts --------------------------------------------------------------

# Source any scripts here. Scripts may be needed to process data before it gets
# to the server file or to hold custom functions to keep the main files shorter
#
# It's best to do this here instead of the server file, to improve performance.

# Source script for loading in data
source("R/read_data.R")

# Source custom functions script
source("R/helper_functions.R")

# Source all files in the ui_panels and standard_panels folders
lapply(list.files("R/ui_panels/", full.names = TRUE), source)
lapply(list.files("R/standard_panels/", full.names = TRUE), source)

# Set global variables --------------------------------------------------------

# Name of app
site_title <- "Teacher workforce analysis dashboard (England)"

# Name of source publication
parent_pub_name <- "Teacher demand and postgraduate trainee need"

# Date the Teacher demand and PGITT need data files were produced (matches the
# file names in data/). Used in file paths, download file names and the
# 'Data last updated' text. Update this when new data files are added.
twm_data_date <- "2026-04-23"

# Same date in the d/m/yyyy format used elsewhere in the dashboard
twm_data_updated <- format_dashboard_date(twm_data_date)

# Academic year (start year) that this year's PGITT trainee need is for.
# Set here rather than derived from the data because the publication URL
# below needs it before the data is read.
pgitt_need_year <- 2026L

# Link to source publication
parent_publication <- paste0(
  "https://explore-education-statistics.service.gov.uk/find-statistics/teacher-demand-and-postgraduate-trainee-need/",
  academic_year_label(pgitt_need_year, sep = "-")
)

# Links to the data sources used in the Wider teacher supply metrics section
swc_publication_url <-
  "https://explore-education-statistics.service.gov.uk/find-statistics/school-workforce-in-england/2025"
itt_census_url <-
  paste0(
    "https://explore-education-statistics.service.gov.uk/find-statistics/initial-teacher-training-census/",
    gsub("/", "-", itt_census_publication_year)
  )
itt_performance_profiles_url <-
  paste0(
    "https://explore-education-statistics.service.gov.uk/find-statistics/initial-teacher-training-performance-profiles/",
    gsub("/", "-", itt_performance_profiles_publication_year)
  )

# Teacher demand and PGITT need data are read from the Explore education
# statistics (EES) API when the app starts, falling back to the saved parquet
# files in data/ if the API cannot be reached. Set twm_use_api to FALSE to
# always use the parquet files.
twm_use_api <- TRUE

# Seconds to wait for each API call before falling back to the parquet files
twm_api_timeout <- 20

# EES API data set IDs (teacher demand and postgraduate trainee need publication)
twm_api_dataset_ids <- c(
  teacher_demand = "01a24156-2b07-759e-9816-7364c300af29",
  pgitt_need = "01a24156-15c8-7548-9a56-c68baf23613a"
)

# Set the URLs that the site will be published to
site_primary <- "https://department-for-education.shinyapps.io/teacher-workforce-analysis-dashboard/"

# Combine URLs into list for disconnect function
# We can add further mirrors where necessary. Each one can generally handle
# about 2,500 users simultaneously
sites_list <- c(site_primary)

# Set the key for Google Analytics tracking
google_analytics_key <- "437MHW92CL"

# End of global variables -----------------------------------------------------

# Enable bookmarking so that input choices are shown in the URL ---------------
enableBookmarking("url")

# Fonts for charts ------------------------------------------------------------
font_add("dejavu", "www/fonts/DejaVuSans.ttf")
register_font(
  "dejavu",
  plain = "www/fonts/DejaVuSans.ttf",
  bold = "www/fonts/DejaVuSans-Bold.ttf",
  italic = "www/fonts/DejaVuSans-Oblique.ttf",
  bolditalic = "www/fonts/DejaVuSans-BoldOblique.ttf"
)
showtext_auto()

# Read in the data ------------------------------------------------------------

# Add data for teacher and pupil numbers ----------------------------------------

pupil_teacher_numbers <- read_twm_data(
  read_pupil_teacher_numbers_api,
  read_pupil_teacher_numbers,
  "Teacher demand trajectories"
)

# Choices for the school phase filter on the Teacher demand trajectories tab
# Sort phase alphabetically so Primary is listed first

choices_pupil_teacher_phase <- sort(unique(pupil_teacher_numbers$phase))

# Years compared in the pupil/teacher summary box: the last census
# (non-projected) year and the final projection year
pt_last_census_year <- max(
  pupil_teacher_numbers$start_year[pupil_teacher_numbers$projection != "Yes"]
)
pt_final_projection_year <- max(pupil_teacher_numbers$start_year)

# Add data for PGITT trainee need ---------------------------------------------------

pgitt_need_timeseries <- read_twm_data(
  read_pgitt_need_timeseries_api,
  read_pgitt_need_timeseries,
  "PGITT trainee need"
)

# Choices for the phase filter on the PGITT trainee need time series tab
# Sort alphabetically but with Total listed first

choices_pgitt_need_phase <- c(
  "Total",
  sort(setdiff(unique(pgitt_need_timeseries$phase), "Total"))
)

# Choices for the secondary subject filter on the PGITT trainee need time series tab
# Sort alphabetically but with Total listed first

choices_pgitt_need_subject <- c(
  "Total",
  sort(setdiff(unique(pgitt_need_timeseries$subject), "Total"))
)

# Academic year range covered by the PGITT trainee need time series
pgitt_need_year_range <- academic_year_label(
  range(pgitt_need_timeseries$start_year)
)

if (max(pgitt_need_timeseries$start_year) != pgitt_need_year) {
  warning(
    "pgitt_need_year (", pgitt_need_year, ") does not match the latest year in ",
    "the PGITT trainee need data (", max(pgitt_need_timeseries$start_year), ").",
    call. = FALSE
  )
}

# Add data for drivers ----------------------------------------------------------

drivers_data <- read_drivers_data()

# Choices for the school phase filter on the Drivers of change in PGITT trainee need tab
# Sort phase alphabetically so Primary is listed first

choices_drivers_phase <- sort(unique(drivers_data$phase))

# Choices for the secondary subject filter on the Drivers of change in PGITT trainee need tab
# Sort alphabetically but with Total listed first

choices_drivers_subject <- c(
  "Total",
  sort(setdiff(unique(drivers_data$subject), "Total"))
)

# Labels for last year's and this year's PGITT need rows in the drivers data
# (e.g. "2025/26 PGITT need" and "2026/27 PGITT need")
drivers_need <- drivers_need_labels(drivers_data$driver)

# Add data for flow trajectories  ---------------------------------------------------

# Read in previous publication data

flow_data_2025_publication <- read_flows_2025_publication_data()

# Read in latest publication data

flow_data_2026_publication <- read_flows_2026_publication_data()

# Final dataset

flow_data <- bind_rows(flow_data_2025_publication, flow_data_2026_publication)

# Latest publication year, used to filter tables and downloads to the latest data
flow_latest_publication_year <- max(flow_data$publication_year)

# Choices for the school phase filter on the Flow trajectories tab
# Sort phase alphabetically so Primary is listed first

choices_flow_phase <- sort(unique(flow_data$phase))

# Choices for the secondary subject filter on the Flow trajectories tab
# Sort alphabetically

choices_flow_subject <- sort(unique(flow_data$subject))

# Choices for the entrant or leaver flow type filter on the Flow trajectories tab
# Ordered manually to group leaver rates before entrant types

choices_flow_type <- c(
  "Total leaver rate",
  "Under 55 leaver rate",
  "55+ leaver rate",
  "Newly qualified entrants",
  "New to state-funded sector entrants",
  "Returners"
)

# Display labels for the entrant or leaver flow type filter on the
# Flow trajectories tab. Adds NQE and NTSF abbreviations for
# consistency with the table column headings while preserving the
# underlying values used for filtering.

flow_type_labels <- dplyr::case_when(
  choices_flow_type == "Newly qualified entrants" ~
    "Newly qualified entrants (NQEs)",
  choices_flow_type == "New to state-funded sector entrants" ~
    "New to state-funded sector (NTSF) entrants",
  TRUE ~ choices_flow_type
)

names(choices_flow_type) <- flow_type_labels

# Add data for the School Workforce Census (SWC) tabs of the Wider teacher supply metrics section -----

# Date the SWC measures data files were produced (matches the file names in
# data/). Used in download file names and the 'Data last updated' text.
swc_data_date <- "2026-12-15"

# Same date in the d/m/yyyy format used elsewhere in the dashboard
swc_data_updated <- format_dashboard_date(swc_data_date)

swc_vacancies <- read_swc_vacancies()

swc_entrants <- read_swc_entrants()

swc_leavers <- read_swc_leavers()

swc_ptr_qualified <- read_swc_ptr_qualified()

swc_ptr_all <- read_swc_ptr_all()

swc_in_service <- read_swc_in_service()

swc_qts <- read_swc_qts()

swc_occasional <- read_swc_occasional()

swc_specialism <- read_swc_specialism()

twm_teaching_hours <- read_twm_teaching_hours()

twm_teachers_per_1000 <- read_twm_teachers_per_1000()

# Choices for the teacher type filter, shown when the pupil to teacher ratio is selected

choices_swc_teacher_type <- names(swc_ptr_teacher_types)

# Teacher retention and turnover tab ------------------------------------------------

swc_retention_data <- bind_rows(swc_entrants, swc_leavers, swc_in_service)

choices_retention_measure <- c(
  unname(swc_measure_names[c("entrants", "leavers")]),
  unname(swc_quality_measure_names["in_service"])
)

# Teacher supply and sufficiency tab ------------------------------------------------
# The two pupil to teacher ratio datasets share one option, swc_ptr_label

swc_supply_data <- bind_rows(
  swc_ptr_qualified,
  swc_ptr_all,
  swc_vacancies,
  swc_occasional
)

choices_supply_measure <- c(
  swc_ptr_label,
  unname(swc_measure_names["vacancies"]),
  unname(swc_quality_measure_names["occasional"])
)

# Teacher qualifications and expertise tab ------------------------------------------
# The subject filter only applies to the specialism rate

swc_qualifications_data <- bind_rows(swc_qts, swc_specialism)

choices_qualifications_measure <- c(
  unname(swc_quality_measure_names["qts"]),
  unname(swc_subject_measure_names["specialism"])
)

choices_qualifications_breakdown_by_measure <- swc_breakdown_choices_by_measure(
  swc_qualifications_data,
  swc_subject_measure_names[["specialism"]]
)

# Subjects shown when the specialism rate is first selected
choices_qualifications_breakdown <- choices_qualifications_breakdown_by_measure[[1]]

# Subject-level teacher supply tab --------------------------------------------------
# Each measure has its own list of subjects, so the subject filter is updated when
# the measure changes

twm_subject_data <- bind_rows(twm_teachers_per_1000, twm_teaching_hours)

choices_subject_measure <- unname(
  swc_subject_measure_names[c("teachers_per_1000", "teaching_hours")]
)

choices_subject_breakdown_by_measure <- swc_breakdown_choices_by_measure(
  twm_subject_data,
  choices_subject_measure
)

# Subjects shown when the tab first loads (the first measure)

choices_subject_breakdown <- choices_subject_breakdown_by_measure[[1]]

# Teacher training and recruitment tab (from the Initial Teacher Training Census and Initial Teacher Training Performance Profiles) ----

# Date the ITT data files were produced (matches the file names in data/)
itt_data_date <- "2026-12-15"

itt_data_updated <- format_dashboard_date(itt_data_date)

itt_trainees <- read_itt_trainees()

itt_need_met <- read_itt_need_met()

itt_qts_teaching <- read_itt_qts_teaching()

# Final dataset
itt_data <- bind_rows(itt_trainees, itt_need_met, itt_qts_teaching)

# Choices for the measure filter on the Teacher training and recruitment tab:
# trainee numbers, employment rate (achieved QTS and teaching), then need met

choices_itt_measure <- unname(
  itt_measure_names[c("trainees", "qts_teaching", "need_met")]
)
