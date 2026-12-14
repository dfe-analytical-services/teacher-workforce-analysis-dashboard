# -----------------------------------------------------------------------------
# This is the server file.
#
# Use it to create interactive elements like tables, charts and text for your
# app.
#
# Anything you create in the server file won't appear in your app until you call
# it in the UI file. This server script gives examples of plots and value boxes
#
# There are many other elements you can add in too, and you can play around with
# their reactivity. The "outputs" section of the shiny cheatsheet has a few
# examples of render calls you can use:
# https://shiny.rstudio.com/images/shiny-cheatsheet.pdf
#
# Find out more about building applications with Shiny here:
#
#    http://shiny.rstudio.com/
#
# -----------------------------------------------------------------------------
server <- function(input, output, session) {
  # Bookmarking ---------------------------------------------------------------

  # This section manages URL-based bookmarking to:
  # - keep URLs short and readable
  # - avoid bookmarking irrelevant / noisy inputs
  # - ensure nested UI state (e.g. tabset panel) does not leak across navlist panels

  # Automatically update the bookmarked state whenever inputs change
  # This triggers Shiny's bookmarking mechanism without requiring user action
  shiny::observe({
    shiny::reactiveValuesToList(input)
    session$doBookmark()
  })

  # Replace the browser URL with the generated bookmark, without reloading
  # the page or showing the default Shiny bookmark popup
  shiny::onBookmarked(function(url) {
    shiny::updateQueryString(url, mode = "replace")
  })

  # Dynamically control which inputs are included in the URL bookmark.
  # Nested tabsets are only included when relevant to the active navlist panel
  observe({
    if (input$navlistPanel == "Teacher demand and PGITT need") {
      set_bookmark_include(
        input,
        c("navlistPanel", "twm_tabsetpanels")
      )
    } else if (input$navlistPanel == "Wider teacher supply metrics") {
      set_bookmark_include(
        input,
        c("navlistPanel", "wider_metrics_tabsetpanels")
      )
    } else {
      set_bookmark_include(
        input,
        c("navlistPanel")
      )
    }
  })

  # Force a consistent default tab on initial app load.
  # Shiny restores bookmarked input state from the URL before the UI is flushed,
  # which can cause the app to open on a previously viewed nested tab.
  # This runs once, after the UI has fully rendered, to ensure a predictable
  # starting tab regardless of bookmarked state.
  session$onFlushed(
    function() {
      bslib::nav_select(
        "twm_tabsetpanels",
        selected = "Introduction",
        session = session
      )
    },
    once = TRUE
  )

  # Cookies logic -------------------------------------------------------------
  output$cookies_status <- dfeshiny::cookies_banner_server(
    input_cookies = shiny::reactive(input$cookies),
    parent_session = session,
    google_analytics_key = google_analytics_key
  )

  # Close the banner as soon as a choice is made. dfeshiny only hides it once
  # the cookie has been read back, and its own click handlers target the wrong
  # (un-namespaced) id, so the banner stays open where cookies aren't stored,
  # such as the Positron Viewer
  observeEvent(
    c(input$`cookies_banner-cookies_accept`, input$`cookies_banner-cookies_reject`),
    shinyjs::hide("cookies_banner-cookies_main", asis = TRUE),
    ignoreInit = TRUE
  )

  dfeshiny::cookies_panel_server(
    input_cookies = shiny::reactive(input$cookies),
    google_analytics_key = google_analytics_key
  )

  # User guide ------------------------------------------------------------------------------------------------------

  # Data sources and updates table for teacher demand and PGITT need tab

  output$data_sources_updates <- renderGovReactable({
    parent_pub_link <- sprintf(
      '<a href="%s" target="_blank" rel="noopener noreferrer">%s</a>',
      parent_publication,
      parent_pub_name
    )

    data_link <- function(text, url) {
      sprintf('<a href="%s" target="_blank" rel="noopener noreferrer">%s</a>', url, text)
    }
    swc_link <- data_link("School Workforce Census (SWC)", swc_publication_url)
    itt_census_link <- data_link("Initial Teacher Training Census", itt_census_url)
    itt_pp_link <- data_link("Initial Teacher Training Performance Profiles", itt_performance_profiles_url)

    df <- tibble::tribble(
      ~Tab,
      ~`Data from`,
      ~File,
      ~`Data last updated`,
      "Teacher demand trajectories",
      parent_pub_link,
      paste0("Supporting information data file ‘Calculation of ", academic_year_label(pgitt_need_year, sep = "-"), " postgraduate initial teacher training (PGITT) trainee need and related data’"),
      twm_data_updated,
      "PGITT trainee need time series",
      parent_pub_link,
      "Featured table ‘PGITT trainee need time series by phase and subject’",
      twm_data_updated,
      "Drivers of change in PGITT trainee need",
      parent_pub_link,
      paste0("Supporting information data file ‘Calculation of drivers of ", academic_year_label(pgitt_need_year, sep = "-"), " postgraduate ITT trainee need’"),
      twm_data_updated,
      "Flow trajectories",
      parent_pub_link,
      paste0("Supporting information data file ‘Calculation of ", academic_year_label(pgitt_need_year, sep = "-"), " postgraduate initial teacher training (PGITT) trainee need and related data’ from this year’s publication (includes data from last year’s publication)."),
      twm_data_updated,
      "Teacher training and recruitment",
      itt_census_link,
      "Number of postgraduate initial teacher training (PGITT) trainees and percentage of PGITT trainee need met charts",
      itt_data_updated,
      "Teacher training and recruitment",
      itt_pp_link,
      "Percentage of PGITT trainees that achieved QTS and were teaching in a state-funded school chart",
      itt_data_updated,
      "Teacher retention and turnover",
      swc_link,
      "Qualified teacher entrant rate, qualified teacher leaver rate and percentage of teachers still in service after qualifying charts",
      swc_data_updated,
      "Teacher supply and sufficiency",
      swc_link,
      "Pupil to teacher ratio, teacher vacancy rate and headcount of occasional teachers charts",
      swc_data_updated,
      "Teacher qualifications and expertise",
      swc_link,
      "Percentage of teachers with qualified teacher status and proportion of secondary subject hours taught by a teacher with a relevant post A level qualification (specialism rate) charts",
      swc_data_updated,
      "Subject-level teacher supply",
      swc_link,
      "Teachers per 1,000 pupils charts",
      swc_data_updated,
      "Subject-level teacher supply",
      parent_pub_link,
      "Teaching hours charts",
      twm_data_updated
    )

    govReactable(
      df,
      pagination = FALSE,
      searchable = FALSE,
      sortable = FALSE,
      highlight = TRUE,
      striped = FALSE,
      defaultColDef = reactable::colDef(html = TRUE)
    )
  })

  # Teacher demand trajectories tab ------------------------------------------------------------------------------------

  # Dataset: pupil/teacher timeseries ----------------------------------------------
  # Reactive data filtered by phase selection

  pt_data_filtered <- reactive({
    req(input$filter_phase)

    df <- dplyr::filter(
      pupil_teacher_numbers,
      tolower(phase) == tolower(input$filter_phase) # case insensitive matching
    )

    validate(
      need(nrow(df) > 0, paste0("No rows for phase = ", input$filter_phase)) # give error message if no data found
    )

    df
  })

  # Graph: pupil/teacher timeseries plot

  # create a function that builds the ggplot graph

  build_pupil_teacher_plot <- function(
    df,
    phase,
    for_download = FALSE,
    axis_lock = NULL
  ) {
    # dynamic labels
    phase_title <- if (tolower(phase) == "primary") "Primary" else "Secondary"
    left_title <- paste0(phase_title, " pupils")
    right_title <- paste0(phase_title, " teachers")

    # plot_pupil_teacher_timeseries() handles y scales & sec.axis,
    # including the manual lock (breaks and matching).
    p <- plot_pupil_teacher_timeseries(
      df,
      phase = phase_title,
      axis_lock = axis_lock
    )

    # Make axis text larger for downloads
    if (for_download) {
      p <- p +
        theme(
          text = element_text(size = 18),
          axis.title.x = element_text(size = 20),
          axis.title.y.left = element_text(size = 20),
          axis.title.y.right = element_text(size = 20),
          axis.text.x = element_text(size = 18),
          # The base plot sets side-specific y text, which takes precedence
          # over axis.text.y, so size must be set on each side explicitly
          axis.text.y.left = element_text(size = 18),
          axis.text.y.right = element_text(size = 18),
          legend.text = element_text(size = 18),

          # Set white background for downloads - prevents issue
          # with devices not rendering the transparent bg properly
          plot.background = ggplot2::element_rect(fill = "white", colour = NA),
          panel.background = ggplot2::element_rect(fill = "white", colour = NA)
        )
    }
    p
  }

  # Create the ggiraph plot to display on the app

  output$pupil_teacher_plot <- ggiraph::renderGirafe({
    df <- pt_data_filtered() # filtered data

    # Decide axis lock by phase
    phase_in <- input$filter_phase
    lock <- if (tolower(phase_in) == "primary") primary_lock else secondary_lock

    p <- build_pupil_teacher_plot(
      df,
      phase = phase_in,
      for_download = FALSE,
      axis_lock = lock
    )

    ggiraph::girafe(
      ggobj = p,
      width_svg = 12,
      height_svg = 6,
      options = list(
        ggiraph::opts_selection(type = "none"),
        ggiraph::opts_hover(css = "stroke-dasharray:5,5;stroke:black;stroke-width:2px;"),
        # Keep dashed appearance in legend keys on hover as well:
        ggiraph::opts_hover_key(
          css = "stroke-dasharray:8,6; stroke-width:1.6px;"
        ),
        ggiraph::opts_sizing(rescale = TRUE, width = 1),
        ggiraph::opts_toolbar(saveaspng = FALSE, hidden = "saveaspng")
      )
    )
  })

  # Build a reactive title for the selected school phase/subject
  # for the pupil/teacher numbers table

  observe({
    update_reactable_caption(
      session,
      "pupil_teacher_table",
      caption = unique(pt_data_filtered()$phase)[1]
    )
  })

  # Table: pupil/teacher numbers - interactive via govReactable

  output$pupil_teacher_table <- renderGovReactable({
    df <- pt_data_filtered() %>%
      dplyr::select(
        `Academic year` = academic_year,
        Projection = projection,
        `Pupil numbers (FTE)` = pupil_numbers,
        `Teacher numbers (FTE)` = teacher_numbers
      )

    govReactable(
      df,
      pagination = FALSE,
      searchable = FALSE,
      filterable = FALSE,
      right_col = c("Pupil numbers (FTE)", "Teacher numbers (FTE)"),
      striped = FALSE,
      highlight = TRUE,
      defaultColDef = reactable::colDef(
        format = reactable::colFormat(
          separators = TRUE
        )
      )
    )
  })

  # Create download dataset for pupil teacher data

  download_table_pupil_teacher_data <- reactive({
    pt_data_filtered() %>%
      dplyr::mutate(
        `Academic year` = academic_year,
        Projection = projection
      ) %>%
      dplyr::select(
        Phase = phase,
        `Academic year`,
        `Pupil numbers (FTE)` = pupil_numbers,
        `Teacher numbers (FTE)` = teacher_numbers,
        Projection
      )
  })

  # Create download chart for pupil teacher data

  download_chart_pupil_teacher_data <- reactive({
    phase_in <- input$filter_phase
    lock <- if (tolower(phase_in) == "primary") primary_lock else secondary_lock

    build_pupil_teacher_plot(
      pt_data_filtered(),
      phase = phase_in,
      for_download = TRUE,
      axis_lock = lock
    )
  })

  # Create the download button UI

  output$download_button_ui_pupil_teacher <- renderUI({
    shinyGovstyle::download_button(
      "download_pupil_teacher", # this has to link to the id in the download action code
      "Download Chart Data",
      file_type = tolower(sub(" .*", "", input$file_type_pupil_teacher)), # this extracts file types
      file_size = NULL
    )
  })

  # Define action when user clicks download button

  output$download_pupil_teacher <- downloadHandler(
    # make file name which adds selected phase
    filename = function() {
      phase_clean <- tolower(input$filter_phase)
      file_name <- paste0(
        "twm_pupil_teacher_numbers_",
        phase_clean,
        "_",
        twm_data_date
      )
      extension <- if (input$file_type_pupil_teacher == "CSV (Up to 1 MB)") {
        ".csv"
      } else if (input$file_type_pupil_teacher == "XLSX (Up to 1 MB)") {
        ".xlsx"
      } else {
        ".jpeg"
      }
      paste0(file_name, extension)
    },
    ## Generate downloaded file
    content = function(file) {
      if (input$file_type_pupil_teacher == "CSV (Up to 1 MB)") {
        write.csv(download_table_pupil_teacher_data(), file, row.names = FALSE)
      } else if (input$file_type_pupil_teacher == "XLSX (Up to 1 MB)") {
        # Basic pop up notification as the Excel file can take time to generate
        pop_up <- showNotification("Generating download file", duration = NULL)
        openxlsx::write.xlsx(
          download_table_pupil_teacher_data(),
          file,
          colWidths = "Auto"
        )
        on.exit(removeNotification(pop_up), add = TRUE)
      } else {
        file.copy(
          ggplot2::ggsave(
            filename = tempfile(paste0(
              "twm_pupil_teacher_numbers_",
              twm_data_date,
              ".jpeg"
            )),
            plot = download_chart_pupil_teacher_data(),
            device = "jpeg",
            width = 12,
            height = 6,
            dpi = 300
          ),
          file
        )
      }
    }
  )

  ## Section for pupil/teacher number blue summary box
  ## See helper functions script for calc_pt_change() + build_pupil_teacher_summary() functions

  # Reactive: Calculate pupil and teacher changes between the last census
  # year and the final projection year (set in global.R)

  pt_change <- reactive({
    # Ensure filtered pupil/teacher data is available before proceeding
    req(pt_data_filtered())

    calc_pt_change(
      pt_data_filtered(),
      from_year = pt_last_census_year,
      to_year = pt_final_projection_year
    )
  })

  # Reactive: Build summary text describing projected changes

  pupil_teacher_summary <- reactive({
    # Generate a human-readable summary sentence based on the calculated changes
    build_pupil_teacher_summary(pt_change())
  })

  # Output: Render pupil and teacher summary text in the UI

  output$pt_summary_box <- renderText({
    # Display the summary sentence in the summary box
    pupil_teacher_summary()
  })

  # PGITT trainee need time series tab ----------------------------------------------------------------------------

  # Data
  # Reactive PGITT trainee need time series data filtered by phase and/or subject selection

  pgitt_need_filtered <- reactive({
    req(input$filter_phase_pgitt_need)

    if (input$filter_phase_pgitt_need == "Primary") {
      dplyr::filter(
        pgitt_need_timeseries,
        phase == "Primary"
      )
    } else if (input$filter_phase_pgitt_need == "Secondary") {
      req(input$filter_subject_pgitt_need)

      dplyr::filter(
        pgitt_need_timeseries,
        phase == "Secondary",
        subject == input$filter_subject_pgitt_need
      )
    } else if (input$filter_phase_pgitt_need == "Total") {
      dplyr::filter(
        pgitt_need_timeseries,
        phase == "Total"
      )
    }
  })

  # Reactive title describing selected phase/subject and year range
  # for PGITT trainee need outputs

  pgitt_need_ts_title <- reactive({
    build_pgitt_need_ts_title(pgitt_need_filtered())
  })

  # Builder that can upscale text when graph is downloaded
  # Keep the look on-screen exactly as-is; only enlarge text and add white background if for_download=TRUE.
  build_pgitt_need_plot <- function(df, for_download = FALSE) {
    p <- plot_pgitt_need_timeseries(df)

    if (for_download) {
      p <- p +
        ggplot2::theme(
          axis.title.x = ggplot2::element_text(size = 30),
          axis.title.y = ggplot2::element_text(size = 30),
          axis.text.x = ggplot2::element_text(size = 28),
          axis.text.y = ggplot2::element_text(size = 28),
          plot.title = ggplot2::element_text(
            size = 40,
            face = "bold"
          ),
          # Set white background for downloads - prevents issue
          # with devices not rendering the transparent bg properly
          plot.background = ggplot2::element_rect(fill = "white", colour = NA),
          panel.background = ggplot2::element_rect(fill = "white", colour = NA)
        )
    }
    p
  }

  # Graph: PGITT trainee need timeseries plot for app (interactive via ggiraph)

  output$pgitt_need_timeseries_plot <- ggiraph::renderGirafe({
    df <- pgitt_need_filtered()
    p <- build_pgitt_need_plot(df, for_download = FALSE)

    ggiraph::girafe(
      ggobj = p,
      width_svg = 12,
      height_svg = 6,
      options = list(
        ggiraph::opts_selection(type = "none"),
        ggiraph::opts_hover(css = "stroke-width:2px;"),
        ggiraph::opts_hover_key(css = "stroke-dasharray:4,4;"),
        ggiraph::opts_sizing(rescale = TRUE, width = 1),
        ggiraph::opts_toolbar(saveaspng = FALSE, hidden = "saveaspng")
      )
    )
  })

  # Update the table caption to match the selected filters

  observe({
    update_reactable_caption(
      session,
      "pgitt_need_timeseries_table",
      caption = pgitt_need_ts_title()
    )
  })

  # Table: PGITT trainee need timeseries table for app (interactive via govReactable)

  output$pgitt_need_timeseries_table <- renderGovReactable({
    df <- pgitt_need_filtered() %>%
      dplyr::select(
        `Academic year` = academic_year,
        `PGITT trainee need` = pgitt_trainee_need_count,
        `Difference in need to previous year` = difference_to_previous_year_count,
        `Percentage change in need to previous year` = difference_to_previous_year_percent
      )

    govReactable(
      df,
      pagination = FALSE,
      searchable = FALSE,
      filterable = FALSE,
      striped = FALSE,
      highlight = TRUE,
      resizable = TRUE,
      right_col = c(
        "PGITT trainee need",
        "Difference in need to previous year",
        "Percentage change in need to previous year"
      ),
      defaultColDef = reactable::colDef(
        format = reactable::colFormat(
          separators = TRUE
        )
      ),
      columns = list(
        `Percentage change in need to previous year` = reactable::colDef(
          format = reactable::colFormat(
            digits = 1
          )
        )
      )
    )
  })

  # Create download dataset (matches table)

  download_table_pgitt_need_data <- reactive({
    df <- pgitt_need_filtered() %>%
      dplyr::select(
        `Academic year` = academic_year,
        Phase = phase,
        Subject = subject,
        `PGITT trainee need` = pgitt_trainee_need_count,
        `Difference in need to previous year` = difference_to_previous_year_count,
        `Percentage change in need to previous year` = difference_to_previous_year_percent
      )
    # Drop subject column from dataset if phase is primary
    if (nrow(df) > 0 && all(df$Phase %in% c("Primary", "Total"))) {
      df <- dplyr::select(df, -Subject)
    }
    df
  })

  # Create download chart (static ggplot for export)

  download_chart_pgitt_need_data <- reactive({
    build_pgitt_need_plot(pgitt_need_filtered(), for_download = TRUE)
  })

  # Download button UI

  output$download_button_ui_pgitt_need <- renderUI({
    shinyGovstyle::download_button(
      "download_pgitt_need", # must match downloadHandler id below
      "Download Chart Data",
      file_type = tolower(sub(" .*", "", input$file_type_pgitt_need)), # extract leading token
      file_size = NULL
    )
  })

  # Download handler (CSV/XLSX/JPEG)

  output$download_pgitt_need <- downloadHandler(
    # make file name which adds selected
    # phase and subject (if not primary)
    filename = function() {
      phase_lower <- tolower(input$filter_phase_pgitt_need)
      subject_lower <- tolower(input$filter_subject_pgitt_need) %>%
        stringr::str_replace_all(" ", "_")

      filter_select <- dplyr::case_when(
        phase_lower == "primary" ~ "primary",
        phase_lower == "total" ~ "total",
        phase_lower == "secondary" & subject_lower == "total" ~ "secondary",
        phase_lower == "secondary" & subject_lower != "total" ~ subject_lower
      )

      file_name <- paste0(
        "twm_pgitt_need_timeseries_",
        filter_select,
        "_",
        twm_data_date
      )

      # Keep mapping identical to earlier block for consistency
      extension <- if (input$file_type_pgitt_need == "CSV (Up to 1 MB)") {
        ".csv"
      } else if (input$file_type_pgitt_need == "XLSX (Up to 1 MB)") {
        ".xlsx"
      } else {
        ".jpeg"
      }
      paste0(file_name, extension)
    },
    content = function(file) {
      if (input$file_type_pgitt_need == "CSV (Up to 1 MB)") {
        utils::write.csv(
          download_table_pgitt_need_data(),
          file,
          row.names = FALSE
        )
      } else if (input$file_type_pgitt_need == "XLSX (Up to 1 MB)") {
        # Notify because Excel can take a little while to generate
        pop_up <- showNotification("Generating download file", duration = NULL)
        on.exit(removeNotification(pop_up), add = TRUE)
        openxlsx::write.xlsx(
          download_table_pgitt_need_data(),
          file,
          colWidths = "Auto"
        )
      } else {
        # JPEG: save static ggplot.
        tmp_file <- tempfile(paste0(
          "twm_pgitt_need_timeseries_",
          twm_data_date,
          ".jpeg"
        ))
        ggplot2::ggsave(
          filename = tmp_file,
          plot = download_chart_pgitt_need_data(),
          device = "jpeg",
          width = 10,
          height = 6,
          dpi = 300
        )
        file.copy(tmp_file, file, overwrite = TRUE)
      }
    }
  )

  # Drivers of change in PGITT trainee need tab ---------------------------------------------------------------------

  # Data
  # Reactive drivers analysis data filtered by phase and/or subject selection

  drivers_filtered <- reactive({
    df <- drivers_data %>%
      filter(phase == input$filter_phase_drivers)

    # If primary force subject = Total
    if (input$filter_phase_drivers == "Primary") {
      df <- df %>% filter(subject == "Total")
    } else {
      df <- df %>% filter(subject == input$filter_subject_drivers)
    }

    df
  })

  # Build a reactive title describing the selected school phase/subject
  # and academic year comparison for the drivers table 1 header

  drivers_title <- reactive({
    build_drivers_table_title(drivers_filtered())
  })

  # Render the text in heading_text format

  observe({
    update_reactable_caption(
      session,
      "table_pgitt_need_diff",
      caption = drivers_title()
    )
  })

  # Plot builder for drivers analysis which adds title & larger text for downloads

  build_drivers_waterfall_plot <- function(df, for_download = FALSE) {
    p <- plot_drivers_waterfall(df) # existing ggplot builder

    if (for_download) {
      # Increase size of existing data labels
      p$layers <- lapply(p$layers, function(layer) {
        if (inherits(layer$geom, "GeomText")) {
          layer$aes_params$size <- 8
        }
        layer
      })

      # Increase text size
      p <- p +
        ggplot2::theme(
          plot.title = ggplot2::element_text(size = 38, face = "bold"),
          axis.title.y = ggplot2::element_text(size = 30),
          axis.text.y = ggplot2::element_text(size = 26),
          legend.text = ggplot2::element_text(size = 26),
          legend.key.size = ggplot2::unit(1.2, "cm"),

          # Tighten spacing between wrapped lines and reduce top margin
          axis.text.x = ggplot2::element_text(
            size = 28,
            lineheight = 0.35,
            margin = ggplot2::margin(t = 5)
          ),

          # Set white background for downloads - prevents issue
          # with devices not rendering the transparent bg properly
          plot.background = ggplot2::element_rect(fill = "white", colour = NA),
          panel.background = ggplot2::element_rect(fill = "white", colour = NA)
        )
    }

    p
  }

  # Graph: Drivers analysis waterfall plot for app (interactive via ggiraph)

  output$drivers_waterfall_plot <- renderGirafe({
    req(drivers_filtered())

    p <- build_drivers_waterfall_plot(drivers_filtered(), for_download = FALSE)

    ggiraph::girafe(
      ggobj = p,
      width_svg = 12,
      height_svg = 6,
      options = list(
        ggiraph::opts_sizing(rescale = TRUE),
        ggiraph::opts_selection(type = "none"),
        ggiraph::opts_toolbar(saveaspng = FALSE, hidden = "saveaspng"),
        ggiraph::opts_hover(
          css = "stroke: pink; stroke-width: 2.5px; filter: drop-shadow(0 0 4px white);"
        ),
        ggiraph::opts_hover_inv(css = "opacity:1;"), # keep others unchanged on hover
        ggiraph::opts_tooltip(
          css = "
          max-width: 260px;
          white-space: normal;
          background-color: rgba(0,0,0,0.88);
          color: #fff;
          padding: 6px 10px;
          border-radius: 6px;
          border: 0;
          box-shadow: 0 2px 6px rgba(0,0,0,0.25);
          "
        )
      )
    )
  })

  # Table 1: Drivers analysis with last year's PGITT need, this year's PGITT need, overall difference (interactive via govReactable)

  output$table_pgitt_need_diff <- renderGovReactable({
    df_wide <- drivers_filtered() %>%
      dplyr::select(driver, value) %>%
      dplyr::filter(
        driver %in%
          (c(
            drivers_need[["previous"]],
            drivers_need[["current"]],
            "Overall difference"
          ))
      ) %>%
      tidyr::pivot_wider(
        names_from = driver,
        values_from = value
      )
    right_num <- reactable::colDef(
      align = "right",
      format = reactable::colFormat(separators = TRUE)
    )

    govReactable(
      df_wide,
      pagination = FALSE,
      searchable = FALSE,
      filterable = FALSE,
      right_col = c(
        drivers_need[["previous"]],
        drivers_need[["current"]],
        "Overall difference"
      ),
      highlight = TRUE,
      defaultColDef = reactable::colDef(
        format = reactable::colFormat(
          separators = TRUE,
          digits = 1
        )
      )
    )
  })

  # Table 2: Drivers analysis with drivers breakdown (interactive via govReactable)

  output$table_drivers_breakdown <- renderGovReactable({
    df <- drivers_filtered() %>%
      dplyr::filter(
        !driver %in%
          c(
            drivers_need[["previous"]],
            drivers_need[["current"]],
            "Overall difference"
          )
      ) %>%
      dplyr::select(
        Driver = driver,
        Value = value
      )

    govReactable(
      df,
      pagination = FALSE,
      searchable = FALSE,
      filterable = FALSE,
      highlight = TRUE,
      right_col = "Value",
      defaultColDef = reactable::colDef(
        format = reactable::colFormat(
          separators = TRUE,
          digits = 1
        )
      )
    )
  })

  # Create download dataset (matches filtered table so all data in the two tables in the app)
  # Spell out acronyms in download table
  # Capitalise column names
  # Reorder columns to match app

  download_table_drivers_data <- reactive({
    df <- drivers_filtered() %>%
      dplyr::mutate(
        driver = dplyr::recode(
          sub(" PGITT need$", " PGITT trainee need", driver),
          "Demand growth YOY" = "Demand growth year-on-year",
          "NTSF" = "New to state-funded sector entrants",
          "NQEs from other sources" = "Newly qualified entrants from other sources",
          "ITT-NQE conversion rate" = "Initial teacher training - newly qualified entrant conversion rate"
        )
      ) %>%
      dplyr::rename_with(~ tools::toTitleCase(.x)) %>%
      dplyr::select(Phase, Subject, Driver, Value)

    # Drop subject column from dataset if primary selected
    if (nrow(df) > 0 && all(df$Phase == "Primary")) {
      df <- dplyr::select(df, -Subject)
    }
    df
  })

  # Create download chart (static ggplot for export with title and larger text)

  download_drivers_waterfall_plot <- reactive({
    build_drivers_waterfall_plot(drivers_filtered(), for_download = TRUE)
  })

  # Download button UI
  output$download_button_ui_drivers <- renderUI({
    shinyGovstyle::download_button(
      "download_drivers",
      "Download Chart Data",
      file_type = tolower(sub(" .*", "", input$file_type_drivers)),
      file_size = NULL
    )
  })

  # Download handler (CSV / XLSX / JPEG) --------------------------------
  output$download_drivers <- downloadHandler(
    # make file name which adds selected
    # phase and subject (if not primary)
    filename = function() {
      phase_lower <- tolower(input$filter_phase_drivers)
      subject_lower <- tolower(input$filter_subject_drivers) %>%
        stringr::str_replace_all(" ", "_")

      filter_select <- dplyr::case_when(
        phase_lower == "primary" ~ "primary",
        phase_lower == "secondary" & subject_lower == "total" ~ "secondary",
        phase_lower == "secondary" & subject_lower != "total" ~ subject_lower,
        TRUE ~ subject_lower
      )

      file_name <- paste0("twm_drivers_", filter_select, "_", twm_data_date)

      extension <- if (input$file_type_drivers == "CSV (Up to 1 MB)") {
        ".csv"
      } else if (input$file_type_drivers == "XLSX (Up to 1 MB)") {
        ".xlsx"
      } else {
        ".jpeg"
      }
      paste0(file_name, extension)
    },
    content = function(file) {
      if (input$file_type_drivers == "CSV (Up to 1 MB)") {
        utils::write.csv(download_table_drivers_data(), file, row.names = FALSE)
      } else if (input$file_type_drivers == "XLSX (Up to 1 MB)") {
        pop_up <- showNotification("Generating download file", duration = NULL)
        on.exit(removeNotification(pop_up), add = TRUE)
        openxlsx::write.xlsx(
          download_table_drivers_data(),
          file,
          colWidths = "Auto"
        )
      } else {
        # JPEG: save static ggplot
        tmp_file <- tempfile(paste0("twm_drivers_", twm_data_date, ".jpeg"))
        ggplot2::ggsave(
          filename = tmp_file,
          plot = download_drivers_waterfall_plot(),
          device = "jpeg",
          width = 10,
          height = 6,
          dpi = 300
        )
        file.copy(tmp_file, file, overwrite = TRUE)
      }
    }
  )

  # Flow trajectories tab -----------------------------------------------------------------------------------------

  # Prevent subject = total being included from subject dropdown if secondary selected

  observeEvent(input$filter_phase_flow, {
    if (input$filter_phase_flow == "Secondary") {
      # Remove "Total" from the subject choices
      new_choices <- choices_flow_subject[choices_flow_subject != "Total"]

      updateSelectizeInput(
        session,
        "filter_subject_flow",
        choices = new_choices,
        selected = new_choices[1] # pick the first valid choice
      )
    } else {
      # Phase == Primary → always set subject = "Total"
      updateSelectizeInput(
        session,
        "filter_subject_flow",
        choices = c("Total"), # only choice
        selected = "Total"
      )
    }
  })

  # Data
  # Reactive drivers analysis data filtered by phase and/or subject selection

  flow_filtered <- reactive({
    df <- flow_data %>%
      filter(phase == input$filter_phase_flow)

    # If primary → force subject = Total
    if (input$filter_phase_flow == "Primary") {
      df <- df %>% filter(subject == "Total")
    } else {
      df <- df %>% filter(subject == input$filter_subject_flow)
    }

    # filter by selected flow type

    df <- dplyr::filter(df, type == input$filter_flow_type)
  })

  # Plot builder that can upscale text when graph is downloaded
  # Keep the look on-screen exactly as is; only enlarge axis test and add title if for_download=TRUE

  build_flow_trajectory_plot <- function(df, for_download = FALSE) {
    p <- plot_flow_trajectories(df)

    if (for_download) {
      p <- p +
        ggplot2::theme(
          axis.title.x = ggplot2::element_text(size = 30),
          axis.title.y = ggplot2::element_text(size = 30),
          axis.text.x = ggplot2::element_text(size = 28),
          axis.text.y = ggplot2::element_text(size = 28),
          legend.text = element_text(size = 28),

          # Set white background for downloads - prevents issue
          # with devices not rendering the transparent bg properly
          plot.background = ggplot2::element_rect(fill = "white", colour = NA),
          panel.background = ggplot2::element_rect(fill = "white", colour = NA)
        )

      # Add reactive title

      p <- p + ggplot2::labs(title = build_flow_traj_title(df))

      # Increase plot title text size

      p <- p +
        ggplot2::theme(
          plot.title = ggplot2::element_text(
            size = 40,
            face = "bold"
          )
        )
    }
    p
  }

  # Graph: Flow trajectories plot for app (interactive via ggiraph)

  output$flow_timeseries_plot <- ggiraph::renderGirafe({
    df <- flow_filtered()

    # remove brief error message that appears before graph fully renders
    req(df, nrow(df) > 0)

    p <- plot_flow_trajectories(df)

    ggiraph::girafe(
      ggobj = p,
      width_svg = 12,
      height_svg = 6,
      options = list(
        ggiraph::opts_selection(type = "none"),
        ggiraph::opts_hover(css = "stroke-dasharray:5,5;stroke:black;stroke-width:2px;"),
        ggiraph::opts_hover_key(css = "stroke-dasharray:4,4;"),
        ggiraph::opts_sizing(rescale = TRUE, width = 1),
        ggiraph::opts_toolbar(saveaspng = FALSE, hidden = "saveaspng")
      )
    )
  })

  # Reactive title for flow trajectories based on current filters
  # Used to keep chart and table titles consistent

  flow_traj_title <- reactive({
    build_flow_traj_title(flow_filtered())
  })

  # Update the table caption to match the selected filters

  observe({
    update_reactable_caption(
      session,
      "table_flow_trajectories",
      caption = flow_traj_title()
    )
  })

  # Table: Flow trajectories table for app (interactive via reactable)
  # Abbrev NQEs and NTSFs to help fit in table

  output$table_flow_trajectories <- renderGovReactable({
    df <- flow_filtered() %>%
      filter(publication_year == flow_latest_publication_year) %>%
      dplyr::mutate(
        Type = dplyr::case_when(
          type == "Newly qualified entrants" ~ "NQEs",
          type == "New to state-funded sector entrants" ~ "NTSF entrants",
          TRUE ~ type
        )
      )

    flow_type_name <- unique(df$Type)

    leaver_types <- c(
      "Total leaver rate",
      "55+ leaver rate",
      "Under 55 leaver rate"
    )

    is_leaver_table <- flow_type_name %in% leaver_types

    # Add (FTE) to column heading if not a leaver type
    value_col_name <- if (is_leaver_table) {
      flow_type_name
    } else {
      paste0(flow_type_name, " (FTE)")
    }

    df <- df %>%
      rename(!!value_col_name := value) %>%
      dplyr::select(
        `Academic year` = academic_year,
        `Historic or trajectory` = historic_or_trajectory,
        all_of(value_col_name)
      )

    value_formatter <- if (is_leaver_table) {
      reactable::colFormat(digits = 1, percent = TRUE)
    } else {
      reactable::colFormat(separators = TRUE, digits = 0)
    }

    govReactable(
      df,
      right_col = value_col_name,
      pagination = FALSE,
      searchable = FALSE,
      filterable = FALSE,
      highlight = TRUE,
      defaultColDef = reactable::colDef(
        format = value_formatter
      )
    )
  })

  # Create download dataset (matches table)

  download_table_flow_trajectories <- reactive({
    df <- flow_filtered() %>%
      dplyr::filter(publication_year == flow_latest_publication_year) %>%
      dplyr::select(
        Phase = phase,
        Subject = subject,
        `Academic year` = academic_year,
        `Flow type` = type,
        Value = value,
        Unit = unit,
        `Historic or trajectory` = historic_or_trajectory
      )

    # Drop subject column from dataset if primary selected
    if (nrow(df) > 0 && all(df$Phase == "Primary")) {
      df <- dplyr::select(df, -Subject)
    }

    # Format entrants (FTE) to 0 dp and leaver rates (%) to 1 dp
    leaver_types <- c(
      "Total leaver rate",
      "55+ leaver rate",
      "Under 55 leaver rate"
    )
    is_leaver_table <- nrow(df) > 0 && all(df$`Flow type` %in% leaver_types)

    df <- df %>%
      dplyr::mutate(
        Value = if (is_leaver_table) {
          Value * 100
        } else {
          Value
        }
      )
    df
  })

  # Create download chart (static ggplot for export)

  download_chart_flow_trajectories <- reactive({
    build_flow_trajectory_plot(flow_filtered(), for_download = TRUE)
  })

  # Download button UI

  output$download_button_ui_flows <- renderUI({
    shinyGovstyle::download_button(
      "download_flow_data",
      "Download Chart Data",
      file_type = tolower(sub(" .*", "", input$file_type_flows)),
      file_size = NULL
    )
  })

  # Download handler(CSV/XLSX/JPEG)

  output$download_flow_data <- downloadHandler(
    filename = function() {
      # make file name which adds selected
      # phase, subject (if not primary) and flow type
      phase_lower <- tolower(input$filter_phase_flow)
      subject_lower <- tolower(input$filter_subject_flow) %>%
        stringr::str_replace_all(" ", "_")
      flow_type_lower <- tolower(input$filter_flow_type) %>%
        stringr::str_replace_all(" ", "_")

      filter_select <- dplyr::case_when(
        phase_lower == "primary" ~ "primary",
        phase_lower == "secondary" & subject_lower == "total" ~ "secondary",
        phase_lower == "secondary" & subject_lower != "total" ~ subject_lower,
        TRUE ~ subject_lower
      )

      file_name <- paste0(
        "twm_flow_trajectories_",
        filter_select,
        "_",
        flow_type_lower,
        "_",
        twm_data_date
      )

      extension <- if (input$file_type_flows == "CSV (Up to 1 MB)") {
        ".csv"
      } else if (input$file_type_flows == "XLSX (Up to 1 MB)") {
        ".xlsx"
      } else {
        ".jpeg"
      }
      paste0(file_name, extension)
    },
    content = function(file) {
      if (input$file_type_flows == "CSV (Up to 1 MB)") {
        utils::write.csv(
          download_table_flow_trajectories(),
          file,
          row.names = FALSE
        )
      } else if (input$file_type_flows == "XLSX (Up to 1 MB)") {
        # Notify because Excel can take a little while to generate
        pop_up <- showNotification("Generating download file", duration = NULL)
        on.exit(removeNotification(pop_up), add = TRUE)
        openxlsx::write.xlsx(
          download_table_flow_trajectories(),
          file,
          colWidths = "Auto"
        )
      } else {
        # JPEG: save static ggplot.
        tmp_file <- tempfile(paste0(
          "twm_flow_trajectories_",
          twm_data_date,
          ".jpeg"
        ))
        ggplot2::ggsave(
          filename = tmp_file,
          plot = download_chart_flow_trajectories(),
          device = "jpeg",
          width = 10,
          height = 6,
          dpi = 300
        )
        file.copy(tmp_file, file, overwrite = TRUE)
      }
    }
  )

  # School Workforce Census (SWC) tabs ----------------------------------------------------------------------------------

  # The tabs of the Wider teacher supply metrics section all show measures over time
  # with the same chart / table / download layout. The outputs for each are registered
  # by wider_metrics_subtab_server() (see R/wider_metrics_subtab_server.R) using the matching prefix from
  # wider_metrics_subtab_panel() in the UI.

  # Teacher training and recruitment: PGITT trainees and percentage of need met
  # (Initial Teacher Training Census), and trainees that achieved QTS and were teaching
  # (Initial Teacher Training Performance Profiles)
  wider_metrics_subtab_server(
    input,
    output,
    session,
    prefix = "training",
    data = itt_data,
    file_prefix = "itt",
    data_date = itt_data_date
  )

  # Teacher retention and turnover: entrant and leaver rates, and teachers still in
  # service after qualifying
  wider_metrics_subtab_server(
    input,
    output,
    session,
    prefix = "retention",
    data = swc_retention_data
  )

  # Teacher supply and sufficiency: pupil to teacher ratios, vacancy rates and
  # occasional teachers
  wider_metrics_subtab_server(
    input,
    output,
    session,
    prefix = "supply",
    data = swc_supply_data,
    teacher_type_filter = TRUE
  )

  # Teacher qualifications and expertise: QTS, and the specialism rate for the
  # selected subject (the subject filter only applies to the specialism rate)
  wider_metrics_subtab_server(
    input,
    output,
    session,
    prefix = "qualifications",
    data = swc_qualifications_data,
    breakdown_filter = TRUE,
    breakdown_choices_by_measure = choices_qualifications_breakdown_by_measure
  )

  # Subject-level teacher supply: teachers per 1,000 pupils and teaching hours for the
  # selected subject (including 'All subjects'). The subjects available differ by
  # measure, and the chart y axis scales to the selected subject
  wider_metrics_subtab_server(
    input,
    output,
    session,
    prefix = "subject",
    data = swc_subject_data,
    breakdown_filter = TRUE,
    breakdown_choices_by_measure = choices_subject_breakdown_by_measure,
    # Teaching hours come from the TWM, the other measures on this tab from the SWC
    file_prefix = function(measure) {
      if (identical(swc_data_source(measure), twm_source)) "twm" else "swc"
    },
    data_date = function(measure) {
      if (identical(swc_data_source(measure), twm_source)) twm_data_date else swc_data_date
    }
  )

  # Dashboard navigation --------------------------------------------------------------------------------------------

  # Adding content navigation for Teacher demand trajectories and PGITT trainee need section

  # Teacher demand and PGITT need - Introduction link

  observeEvent(input$link_to_intro_pgitt_need, {
    bslib::nav_select(
      "navlistPanel",
      selected = "Teacher demand and PGITT need"
    )
    bslib::nav_select(
      "twm_tabsetpanels",
      selected = "Introduction"
    )
    # Force scroll to top
    shinyjs::runjs("window.scrollTo(0, 0);")
  })


  # Teacher demand trajectories link

  observeEvent(input$link_to_teacher_demand_traj, {
    bslib::nav_select(
      "twm_tabsetpanels",
      selected = "Teacher demand trajectories"
    )
    # Force scroll to top
    shinyjs::runjs("window.scrollTo(0, 0);")
  })

  # PGITT trainee need calculation link

  observeEvent(input$link_to_pgitt_need_calc, {
    bslib::nav_select(
      "twm_tabsetpanels",
      selected = "PGITT trainee need calculation"
    )
    # Force scroll to top
    shinyjs::runjs("window.scrollTo(0, 0);")
  })

  # PGITT trainee need time series link

  observeEvent(input$link_to_pgitt_need_ts, {
    bslib::nav_select(
      "twm_tabsetpanels",
      selected = "PGITT trainee need time series"
    )
    # Force scroll to top
    shinyjs::runjs("window.scrollTo(0, 0);")
  })

  # Drivers analysis link
  # Two IDs as link used twice in app (intro tab + PGITT need time series tab)

  observeEvent(
    list(
      input$link_to_drivers_change_1,
      input$link_to_drivers_change_2
    ),
    {
      bslib::nav_select(
        "twm_tabsetpanels",
        selected = "Drivers of change in PGITT trainee need"
      )
      # Force scroll to top
      shinyjs::runjs("window.scrollTo(0, 0);")
    }
  )

  # Flow trajectories link

  observeEvent(input$link_to_flow_traj, {
    bslib::nav_select(
      "twm_tabsetpanels",
      selected = "Flow trajectories"
    )
    # Force scroll to top
    shinyjs::runjs("window.scrollTo(0, 0);")
  })

  # Wider teacher supply metrics links. Each introduction link opens the sub-tab
  # with the same name

  wider_metrics_links <- c(
    link_to_training_metrics = "Teacher training and recruitment",
    link_to_retention_metrics = "Teacher retention and turnover",
    link_to_supply_metrics = "Teacher supply and sufficiency",
    link_to_qualifications_metrics = "Teacher qualifications and expertise",
    link_to_subject_metrics = "Subject-level teacher supply"
  )

  lapply(names(wider_metrics_links), function(link_id) {
    observeEvent(input[[link_id]], {
      bslib::nav_select("navlistPanel", selected = "Wider teacher supply metrics")
      bslib::nav_select(
        "wider_metrics_tabsetpanels",
        selected = wider_metrics_links[[link_id]]
      )
      # Force scroll to top
      shinyjs::runjs("window.scrollTo(0, 0);")
    })
  })

  # User guide link #1
  # Within the intro tab within the Teacher demand and PGITT need panel

  observeEvent(input$link_to_user_guide_intro, {
    bslib::nav_select("navlistPanel", selected = "User guide")
    # Force scroll to top
    shinyjs::runjs("window.scrollTo(0, 0);")
  })

  # User guide link #2
  # Within service navigation

  observeEvent(input$link_to_user_guide_serv_nav, {
    bslib::nav_select("navlistPanel", selected = "User guide")
    # Force scroll to top
    shinyjs::runjs("window.scrollTo(0, 0);")
  })


  # Wider teacher supply metrics link (service navigation)

  observeEvent(input$link_to_wider_metrics, {
    bslib::nav_select("navlistPanel", selected = "Wider teacher supply metrics")
    bslib::nav_select(
      "wider_metrics_tabsetpanels",
      selected = "Introduction"
    )
    # Force scroll to top
    shinyjs::runjs("window.scrollTo(0, 0);")
  })

  # Support and feedback link

  observeEvent(input$link_to_support, {
    bslib::nav_select("navlistPanel", selected = "support_panel_ui")
  })

  # footer links -----------------------
  shiny::observeEvent(input$accessibility_footer_link, {
    bslib::nav_select("navlistPanel", selected = "a11y_panel")
    # Force scroll to top
    shinyjs::runjs("window.scrollTo(0, 0);")
  })

  shiny::observeEvent(input$cookies_footer_link, {
    bslib::nav_select(
      "navlistPanel",
      selected = "cookies_panel_ui"
    )
    # Force scroll to top
    shinyjs::runjs("window.scrollTo(0, 0);")
  })

  shiny::observeEvent(input$support_footer_link, {
    bslib::nav_select(
      "navlistPanel",
      selected = "support_panel_ui"
    )
    # Force scroll to top
    shinyjs::runjs("window.scrollTo(0, 0);")
  })

  shiny::observeEvent(input$privacy_footer_link, {
    showModal(modalDialog(
      external_link(
        "https://www.gov.uk/government/organisations/department-for-education/about/personal-information-charter", # nolint
        "Privacy notice",
        add_warning = FALSE
      ),
      easyClose = TRUE,
      footer = NULL
    ))

    # JavaScript to auto-click the link and close the modal
    shinyjs::runjs(
      "
      setTimeout(function() {
        var link = document.querySelector('.modal a');
        if (link) {
          link.click();
          setTimeout(function() {
            $('.modal').modal('hide');
          }, 20); // Extra delay to avoid any race conditions
        }
      }, 400);
    "
    )
  })

  shiny::observeEvent(input$external_footer_link, {
    showModal(modalDialog(
      external_link(
        "https://shiny.posit.co/",
        "External Link",
        add_warning = FALSE
      ),
      easyClose = TRUE,
      footer = NULL
    ))

    # JavaScript to auto-click the link and close the modal
    shinyjs::runjs(
      "
      setTimeout(function() {
        var link = document.querySelector('.modal a');
        if (link) {
          link.click();
          setTimeout(function() {
            $('.modal').modal('hide');
          }, 20); // Extra delay to avoid any race conditions
        }
      }, 400);
    "
    )
  })
}
