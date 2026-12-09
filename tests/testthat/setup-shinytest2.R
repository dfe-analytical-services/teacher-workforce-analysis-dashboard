# Load application support files into testing environment
# global.R is sourced into the global environment (as when the app runs) because
# functions in R/read_data.R are defined there and use global variables such as
# twm_data_date in their default arguments.
shinytest2::load_app_env(globalrenv = globalenv())
