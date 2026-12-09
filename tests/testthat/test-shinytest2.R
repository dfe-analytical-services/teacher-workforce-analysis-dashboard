library(shinytest2)


all_inputs <- c(
  "twm_tabsetpanels",
  "wider_metrics_tabsetpanels",

  # Teacher demand trajectories
  "file_type_pupil_teacher",
  "filter_phase",
  "main_tabs_pupil_teacher",

  # PGITT trainee need time series
  "file_type_pgitt_need",
  "filter_phase_pgitt_need",
  "filter_subject_pgitt_need",
  "main_tabs_pgitt_trainee_need",

  # Drivers of PGITT trainee need changes
  "file_type_drivers",
  "filter_phase_drivers",
  "filter_subject_drivers",
  "main_tabs_drivers_analysis",

  # Flow trajectories
  "file_type_flows",
  "filter_phase_flow",
  "filter_subject_flow",
  "filter_flow_type",
  "main_tabs_flow_trajectories",

  # Teacher training and recruitment
  "file_type_training",
  "filter_training_measure",
  "main_tabs_training_measures",

  # Teacher retention and turnover
  "file_type_retention",
  "filter_retention_measure",
  "main_tabs_retention_measures",

  # Teacher supply and sufficiency
  "file_type_supply",
  "filter_supply_measure",
  "filter_supply_teacher_type",
  "main_tabs_supply_measures",

  # Teacher qualifications and expertise
  "file_type_qualifications",
  "filter_qualifications_measure",
  "filter_qualifications_breakdown",
  "main_tabs_qualifications_measures",

  # Subject-level teacher supply
  "file_type_subject",
  "filter_subject_measure",
  "filter_subject_breakdown",
  "main_tabs_subject_measures"
)


all_outputs <- c(
  # Teacher demand trajectories tab
  "pupil_teacher_table",
  "download_button_ui_pupil_teacher",
  "pt_summary_box",

  # PGITT trainee need time series tab
  "pgitt_need_timeseries_table",
  "download_button_ui_pgitt_need",

  # Drivers tab
  "table_pgitt_need_diff",
  "table_drivers_breakdown",
  "download_button_ui_drivers",

  # Flow trajectories tab
  "table_flow_trajectories",
  "download_button_ui_flows",

  # Teacher training and recruitment tab
  "table_training_measures",
  "download_button_ui_training",

  # Teacher retention and turnover tab
  "table_retention_measures",
  "download_button_ui_retention",

  # Teacher supply and sufficiency tab
  "table_supply_measures",
  "download_button_ui_supply",

  # Teacher qualifications and expertise tab
  "table_qualifications_measures",
  "download_button_ui_qualifications",

  # Subject-level teacher supply tab
  "table_subject_measures",
  "download_button_ui_subject"
)


test_that("{shinytest2} recording: initial_state", {
  app <- AppDriver$new(
    name = "initial_state",
    load_timeout = 320 * 1000,
    timeout = 320 * 1000,
  )

  app$click("cookies_banner-cookies_reject")
  app$set_inputs(
    navlistPanel = "Teacher demand and PGITT need",
    tabsetpanels = "Teacher demand trajectories",
    filter_phase = "Secondary",
    main_tabs_pupil_teacher = "Table"
  )
  app$wait_for_idle(500)
  app$expect_values(input = all_inputs, output = all_outputs)

  app$set_inputs(
    filter_phase = "Primary",
    main_tabs_pupil_teacher = "Chart"
  )
  app$wait_for_idle(500)
  app$expect_values(input = all_inputs, output = all_outputs)

  app$set_inputs(
    main_tabs_pupil_teacher = "Download",
    file_type_pupil_teacher = "XLSX (Up to 1 MB)"
  )
  app$wait_for_idle(500)
  app$expect_values(input = all_inputs, output = all_outputs)

  app$set_inputs(file_type_pupil_teacher = "JPEG (Up to 500 KB)")
  app$wait_for_idle(500)
  app$expect_values(input = all_inputs, output = all_outputs)

  app$set_inputs(tabsetpanels = "PGITT trainee need calculation")
  app$set_inputs(tabsetpanels = "PGITT trainee need time series")
  app$set_inputs(filter_phase_pgitt_need = "Secondary")
  app$set_inputs(filter_subject_pgitt_need = "Computing")
  app$wait_for_idle(500)
  app$expect_values(input = all_inputs, output = all_outputs)

  app$set_inputs(main_tabs_pgitt_trainee_need = "Table")
  app$set_inputs(filter_phase_pgitt_need = "Primary")
  app$wait_for_idle(500)
  app$expect_values(input = all_inputs, output = all_outputs)

  app$set_inputs(main_tabs_pgitt_trainee_need = "Download")
  app$set_inputs(file_type_pgitt_need = "XLSX (Up to 1 MB)")
  app$wait_for_idle(500)
  app$expect_values(input = all_inputs, output = all_outputs)

  app$set_inputs(tabsetpanels = "Drivers of PGITT trainee need changes")
  app$set_inputs(filter_phase_drivers = "Secondary")
  app$set_inputs(filter_subject_drivers = "Physical Education")
  app$wait_for_idle(500)
  app$expect_values(input = all_inputs, output = all_outputs)

  app$set_inputs(main_tabs_drivers_analysis = "Table")
  app$set_inputs(filter_subject_drivers = "Religious Education")
  app$wait_for_idle(500)
  app$expect_values(input = all_inputs, output = all_outputs)

  app$set_inputs(main_tabs_drivers_analysis = "Download")
  app$set_inputs(file_type_drivers = "XLSX (Up to 1 MB)")
  app$wait_for_idle(500)
  app$expect_values(input = all_inputs, output = all_outputs)

  app$set_inputs(file_type_drivers = "JPEG (Up to 500 KB)")
  app$set_inputs(main_tabs_drivers_analysis = "Chart")
  app$wait_for_idle(500)
  app$expect_values(input = all_inputs, output = all_outputs)

  app$set_inputs(main_tabs_drivers_analysis = "Table")
  app$wait_for_idle(500)
  app$expect_values(input = all_inputs, output = all_outputs)

  app$set_inputs(main_tabs_drivers_analysis = "Download")
  app$wait_for_idle(500)
  app$expect_values(input = all_inputs, output = all_outputs)

  app$set_inputs(tabsetpanels = "Flow trajectories")
  app$wait_for_idle(500)
  app$expect_values(input = all_inputs, output = all_outputs)

  app$set_inputs(filter_phase_flow = "Secondary")
  app$set_inputs(filter_subject_flow = "Modern Foreign Languages")
  app$set_inputs(filter_flow_type = "Returners")
  app$set_inputs(filter_subject_flow = "Physics")
  app$set_inputs(filter_flow_type = "Total leaver rate")
  app$wait_for_idle(500)
  app$expect_values(input = all_inputs, output = all_outputs)

  app$set_inputs(main_tabs_flow_trajectories = "Table")
  app$set_inputs(filter_phase_flow = "Primary")
  app$set_inputs(filter_flow_type = "Returners")
  app$set_inputs(main_tabs_flow_trajectories = "Download")
  app$set_inputs(file_type_flows = "XLSX (Up to 1 MB)")
  app$set_inputs(file_type_flows = "JPEG (Up to 500 KB)")
  app$wait_for_idle(500)
  app$expect_values(input = all_inputs, output = all_outputs)

  app$set_inputs(main_tabs_flow_trajectories = "Table")
  app$set_inputs(filter_phase_flow = "Secondary")
  app$set_inputs(filter_subject_flow = "Classics")
  app$wait_for_idle(500)
  app$expect_values(input = all_inputs, output = all_outputs)

  app$set_inputs(main_tabs_flow_trajectories = "Chart")
  app$set_inputs(filter_subject_flow = "Physics")
  app$wait_for_idle(500)
  app$expect_values(input = all_inputs, output = all_outputs)

  app$set_inputs(
    navlistPanel = "Wider teacher supply metrics",
    wider_metrics_tabsetpanels = "Teacher training and recruitment"
  )
  app$wait_for_idle(500)
  app$expect_values(input = all_inputs, output = all_outputs)

  app$set_inputs(filter_training_measure = "Percentage of PGITT trainee need met")
  app$set_inputs(main_tabs_training_measures = "Table")
  app$wait_for_idle(500)
  app$expect_values(input = all_inputs, output = all_outputs)

  app$set_inputs(main_tabs_training_measures = "Download")
  app$set_inputs(file_type_training = "XLSX (Up to 1 MB)")
  app$wait_for_idle(500)
  app$expect_values(input = all_inputs, output = all_outputs)

  app$set_inputs(wider_metrics_tabsetpanels = "Teacher retention and turnover")
  app$wait_for_idle(500)
  app$expect_values(input = all_inputs, output = all_outputs)

  app$set_inputs(filter_retention_measure = "Qualified teacher leaver rate")
  app$set_inputs(main_tabs_retention_measures = "Table")
  app$wait_for_idle(500)
  app$expect_values(input = all_inputs, output = all_outputs)

  app$set_inputs(main_tabs_retention_measures = "Download")
  app$set_inputs(file_type_retention = "XLSX (Up to 1 MB)")
  app$set_inputs(file_type_retention = "JPEG (Up to 500 KB)")
  app$wait_for_idle(500)
  app$expect_values(input = all_inputs, output = all_outputs)

  app$set_inputs(wider_metrics_tabsetpanels = "Teacher supply and sufficiency")
  app$wait_for_idle(500)
  app$expect_values(input = all_inputs, output = all_outputs)

  app$set_inputs(filter_supply_measure = "Pupil to teacher ratio")
  app$set_inputs(filter_supply_teacher_type = "Qualified and unqualified teachers")
  app$set_inputs(main_tabs_supply_measures = "Table")
  app$wait_for_idle(500)
  app$expect_values(input = all_inputs, output = all_outputs)

  app$set_inputs(filter_supply_measure = "Headcount of occasional teachers")
  app$set_inputs(main_tabs_supply_measures = "Chart")
  app$wait_for_idle(500)
  app$expect_values(input = all_inputs, output = all_outputs)

  app$set_inputs(wider_metrics_tabsetpanels = "Teacher qualifications and expertise")
  app$wait_for_idle(500)
  app$expect_values(input = all_inputs, output = all_outputs)

  app$set_inputs(filter_qualifications_measure = "Specialism rate")
  app$set_inputs(filter_qualifications_breakdown = "Biology")
  app$set_inputs(main_tabs_qualifications_measures = "Table")
  app$wait_for_idle(500)
  app$expect_values(input = all_inputs, output = all_outputs)

  app$set_inputs(main_tabs_qualifications_measures = "Download")
  app$set_inputs(file_type_qualifications = "XLSX (Up to 1 MB)")
  app$wait_for_idle(500)
  app$expect_values(input = all_inputs, output = all_outputs)

  app$set_inputs(wider_metrics_tabsetpanels = "Subject-level teacher supply")
  app$wait_for_idle(500)
  app$expect_values(input = all_inputs, output = all_outputs)

  app$set_inputs(filter_subject_breakdown = "Biology")
  app$set_inputs(main_tabs_subject_measures = "Table")
  app$wait_for_idle(500)
  app$expect_values(input = all_inputs, output = all_outputs)

  app$set_inputs(main_tabs_subject_measures = "Download")
  app$set_inputs(file_type_subject = "JPEG (Up to 500 KB)")
  app$wait_for_idle(500)
  app$expect_values(input = all_inputs, output = all_outputs)

  app$set_inputs(navlistPanel = "a11y_panel")
  app$set_inputs(navlistPanel = "cookies_panel_ui")
  app$set_inputs(navlistPanel = "support_panel_ui")
  app$wait_for_idle(500)
  app$expect_values(input = all_inputs, output = all_outputs)
})
