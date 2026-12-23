# -----------------------------------------------------------------------------
# Server logic shared by the tabs of the Wider teacher supply metrics section,
# which show measures over time: Teacher retention and turnover, Teacher supply
# and sufficiency, Teacher qualifications and expertise, and Subject-level teacher
# supply (the last using Teacher Workforce Model data). Also used by the Teacher training
# and recruitment tab, which has the same layout but uses data from the Initial
# Teacher Training Census and Initial Teacher Training Performance Profiles.
#
# Each tab has the same layout (chart, table and download views with a measure
# filter), so the server logic is written once here and registered per tab with
# a prefix. The prefix is used to build the input / output IDs, which must
# match those created by wider_metrics_subtab_panel() in R/ui_panels/wider_metrics_subtab_ui.R:
#
#   filter_<prefix>_measure       measure filter
#   filter_<prefix>_teacher_type  optional teacher type filter (pupil to teacher ratio)
#   filter_<prefix>_breakdown     optional breakdown filter (e.g. subject), whose choices
#                                 can change with the selected measure
#   file_type_<prefix>            download file type
#   <prefix>_timeseries_plot      chart
#   table_<prefix>_measures       table, whose caption is updated to the title
#   table_<prefix>_measures       table
#   download_button_ui_<prefix>   download button
#   download_<prefix>_measures    download handler
# -----------------------------------------------------------------------------

# Registers the outputs for one SWC tab
#
# param: input, output, session The Shiny server arguments
# param: prefix Character string used to build input / output IDs
# param: data Long-format SWC data, as returned by read_swc_*(), with columns
#        measure, breakdown, academic_year, start_year, value
# param: breakdown_filter If TRUE the tab has a filter for a single breakdown
#        (e.g. subject), and only that breakdown is shown. If
#        breakdown_choices_by_measure is also given, the filter only applies to the
#        measures named in it; other measures on the tab show all their breakdowns
# param: breakdown_multiple If TRUE the breakdown filter allows several breakdowns
#        (e.g. subjects) to be selected and compared on the same chart. The
#        first choice is used if none are selected
# param: breakdown_multiple_title Text used in the chart and table title when more than
#        two breakdowns are selected (one or two are named, e.g. "Biology and Chemistry")
# param: comparator Optional breakdown which is always shown alongside the
#        selected breakdown for comparison (e.g. "All subjects"). If NULL only
#        the selected breakdown is shown, and the y axis scales to it
# param: breakdown_choices_by_measure Optional named list with measure names as
#        names and the breakdown choices available for that measure as values.
#        If given, the breakdown filter is updated when the measure changes
# param: teacher_type_filter If TRUE the tab has a teacher type filter, used to
#        choose between the pupil to teacher ratio datasets (qualified teachers
#        only, or qualified and unqualified teachers)
# param: file_prefix Start of the download file names, naming the data source
# param: data_date Date the data files were produced (yyyy-mm-dd), added to
#        download file names

wider_metrics_subtab_server <- function(
  input,
  output,
  session,
  prefix,
  data,
  breakdown_filter = FALSE,
  breakdown_multiple = FALSE,
  breakdown_multiple_title = "selected subjects",
  comparator = NULL,
  breakdown_choices_by_measure = NULL,
  teacher_type_filter = FALSE,
  file_prefix = "swc",
  data_date = swc_data_date
) {
  measure_id <- paste0("filter_", prefix, "_measure")
  teacher_type_id <- paste0("filter_", prefix, "_teacher_type")
  breakdown_id <- paste0("filter_", prefix, "_breakdown")
  file_type_id <- paste0("file_type_", prefix)

  # Turn a label into something safe to use in a file name
  slug <- function(x) {
    gsub("^_|_$", "", gsub("[^a-z0-9]+", "_", tolower(x)))
  }

  # Selected measure, as named in the data. The pupil to teacher ratio is one
  # option in the measure filter, with the teacher type filter choosing which
  # of the two ratio datasets is used

  selected_measure <- reactive({
    measure_in <- input[[measure_id]]
    req(measure_in)

    if (teacher_type_filter && identical(measure_in, swc_ptr_label)) {
      req(input[[teacher_type_id]])
      return(swc_resolve_measure(measure_in, input[[teacher_type_id]]))
    }

    measure_in
  })

  # Does the breakdown filter apply to the selected measure? If
  # breakdown_choices_by_measure is given, only the measures named in it have a
  # breakdown filter (e.g. specialism rate by subject, but not QTS, on the same tab)

  breakdown_active <- reactive({
    breakdown_filter &&
      (is.null(breakdown_choices_by_measure) ||
        selected_measure() %in% names(breakdown_choices_by_measure))
  })

  # Data for the selected measure, before any breakdown filter is applied

  measure_data <- reactive({
    measure_in <- selected_measure()

    df <- dplyr::filter(data, measure == measure_in) %>%
      # Order breakdowns as they appear in the data. Combined datasets share
      # factor levels across measures, which can otherwise change the order
      dplyr::mutate(
        breakdown = factor(as.character(breakdown), levels = unique(as.character(breakdown)))
      )

    validate(
      need(nrow(df) > 0, paste0("No rows for measure = ", measure_in))
    )

    df
  })

  # Selected breakdown(s), e.g. subjects (NULL if the selected measure has no breakdown
  # filter). Selections the measure has no data for, left over from a previous measure
  # until the filter has updated, are dropped. If nothing is left (including when
  # nothing is selected in a multiple selection filter) the first breakdown is used

  selected_breakdown <- reactive({
    if (!breakdown_active()) {
      return(NULL)
    }

    selected <- input[[breakdown_id]]

    if (!breakdown_multiple) {
      req(selected)
    }

    available <- levels(measure_data()$breakdown)
    selected <- intersect(selected, available)

    if (length(selected) == 0) {
      selected <- available[1]
    }

    selected
  })

  # Name for the selected breakdown(s) used in titles and file names

  breakdown_title <- reactive({
    selected <- selected_breakdown()

    if (is.null(selected)) {
      NULL
    } else if (length(selected) <= 2) {
      paste(selected, collapse = " and ")
    } else {
      breakdown_multiple_title
    }
  })

  # Update the breakdown filter when the measure changes, because each measure
  # can have different breakdowns (e.g. subjects). The selected breakdown is
  # kept if the new measure has it, otherwise the first choice is selected

  if (breakdown_filter && !is.null(breakdown_choices_by_measure)) {
    observeEvent(
      selected_measure(),
      {
        new_choices <- breakdown_choices_by_measure[[selected_measure()]]
        req(new_choices)

        # Keep any selections the new measure has, otherwise select the first choice
        kept <- intersect(input[[breakdown_id]], new_choices)
        new_selected <- if (length(kept) > 0) kept else new_choices[1]

        updateSelectInput(
          session,
          breakdown_id,
          choices = new_choices,
          selected = new_selected
        )
      },
      ignoreInit = TRUE
    )
  }

  # Data
  # Reactive SWC data filtered by the selected measure (and breakdown)

  filtered <- reactive({
    df <- measure_data()

    if (breakdown_active()) {
      # Selected breakdown(s) first, so they take the first colours on the chart
      keep <- intersect(
        unique(c(selected_breakdown(), comparator)),
        levels(df$breakdown)
      )

      df <- df %>%
        dplyr::filter(breakdown %in% keep) %>%
        dplyr::mutate(breakdown = factor(as.character(breakdown), levels = keep))
    }

    df
  })

  measure_selected <- reactive({
    unique(as.character(filtered()$measure))
  })

  # Plot builder that can upscale text when graph is downloaded
  # Keep the look on-screen exactly as is; only enlarge text and add white background if for_download=TRUE

  build_plot <- function(df, for_download = FALSE) {
    p <- plot_swc_measures(df, title_breakdown = breakdown_title())

    if (for_download) {
      p <- p +
        ggplot2::theme(
          axis.title.x = ggplot2::element_text(size = 30),
          axis.title.y = ggplot2::element_text(size = 30),
          axis.text.x = ggplot2::element_text(size = 28),
          axis.text.y = ggplot2::element_text(size = 28),
          legend.text = ggplot2::element_text(size = 28),
          plot.title = ggplot2::element_text(size = 40, face = "bold"),
          plot.caption = ggplot2::element_text(size = 24),

          # Set white background for downloads - prevents issue
          # with devices not rendering the transparent bg properly
          plot.background = ggplot2::element_rect(fill = "white", colour = NA),
          panel.background = ggplot2::element_rect(fill = "white", colour = NA)
        )
    }
    p
  }

  # Graph: SWC measures plot for app (interactive via ggiraph)

  output[[paste0(prefix, "_timeseries_plot")]] <- ggiraph::renderGirafe({
    df <- filtered()

    # remove brief error message that appears before graph fully renders
    req(df, nrow(df) > 0)

    p <- build_plot(df, for_download = FALSE)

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

  # Text line below the chart: latest year against the previous year for the selected
  # measure. This uses the overall total where there is one (not each selected subject),
  # so it only changes with the measure (and teacher type) filters. Without a total
  # (e.g. primary and secondary) each breakdown gets a line

  output[[paste0(prefix, "_latest_year_text")]] <- renderUI({
    summary <- build_latest_year_summary(measure_data())
    req(length(summary) > 0)

    if (length(summary) == 1) {
      gov_text(summary)
    } else {
      tags$ul(
        lapply(seq_along(summary), function(i) {
          tags$li(gov_text(strong(paste0(names(summary)[i], ": ")), summary[[i]]))
        })
      )
    }
  })

  # Reactive title for the selected measure
  # Used to keep chart and table titles consistent

  title <- reactive({
    build_swc_measure_title(filtered(), breakdown_title())
  })

  # Update the table caption to the reactive title
  # The caption is set in the tab UI and updated here as the filters change

  output[[paste0("table_", prefix, "_title")]] <- renderUI({
    heading_text(title(), level = 3, size = "s")
  })

  # Table: SWC measures table for app (interactive via govReactable)
  # One row per academic year and one column per breakdown

  table_data <- reactive({
    filtered() %>%
      dplyr::arrange(start_year, breakdown) %>%
      dplyr::select(
        `Academic year` = academic_year,
        breakdown,
        value
      ) %>%
      tidyr::pivot_wider(names_from = breakdown, values_from = value)
  })

  output[[paste0("table_", prefix, "_measures")]] <- renderGovReactable({
    df <- table_data()

    value_cols <- setdiff(names(df), "Academic year")

    # Rates are shown as percentages, ratios and counts as numbers
    value_type <- swc_value_type(measure_selected())
    value_digits <- swc_value_digits(measure_selected())

    govReactable(
      df,
      right_col = value_cols,
      pagination = FALSE,
      searchable = FALSE,
      filterable = FALSE,
      striped = FALSE,
      highlight = TRUE,
      resizable = TRUE,
      columns = stats::setNames(
        lapply(value_cols, function(x) {
          reactable::colDef(
            format = reactable::colFormat(
              digits = value_digits,
              percent = value_type == "rate",
              separators = value_type == "count"
            )
          )
        }),
        value_cols
      )
    )
  })

  # Create download dataset (matches table, with rates as percentages and
  # ratios and counts left as numbers)

  download_table <- reactive({
    value_type <- swc_value_type(measure_selected())
    value_digits <- swc_value_digits(measure_selected())
    is_rate <- value_type == "rate"

    filtered() %>%
      dplyr::arrange(start_year, breakdown) %>%
      dplyr::mutate(
        value = if (is_rate) {
          dfeR::round_five_up(value * 100, dp = value_digits)
        } else {
          dfeR::round_five_up(value, dp = value_digits)
        },
        breakdown = if (is_rate) {
          paste0(breakdown, " (%)")
        } else {
          as.character(breakdown)
        }
      ) %>%
      dplyr::select(
        Measure = measure,
        `Academic year` = academic_year,
        breakdown,
        value
      ) %>%
      tidyr::pivot_wider(names_from = breakdown, values_from = value)
  })

  # Create download chart (static ggplot for export)

  download_chart <- reactive({
    build_plot(filtered(), for_download = TRUE)
  })

  # Download button UI

  download_id <- paste0("download_", prefix, "_measures")

  output[[paste0("download_button_ui_", prefix)]] <- renderUI({
    shinyGovstyle::download_button(
      download_id, # must match downloadHandler id below
      "Download Chart Data",
      file_type = tolower(sub(" .*", "", input[[file_type_id]])), # extract leading token
      file_size = NULL
    )
  })

  # Download handler (CSV/XLSX/JPEG)

  output[[download_id]] <- downloadHandler(
    filename = function() {
      # make file name which adds the selected measure (and breakdown)
      file_name <- paste(
        c(
          file_prefix,
          slug(selected_measure()),
          if (!is.null(breakdown_title())) slug(breakdown_title()),
          data_date
        ),
        collapse = "_"
      )

      extension <- if (input[[file_type_id]] == "CSV (Up to 1 MB)") {
        ".csv"
      } else if (input[[file_type_id]] == "XLSX (Up to 1 MB)") {
        ".xlsx"
      } else {
        ".jpeg"
      }
      paste0(file_name, extension)
    },
    content = function(file) {
      if (input[[file_type_id]] == "CSV (Up to 1 MB)") {
        utils::write.csv(
          download_table(),
          file,
          row.names = FALSE
        )
      } else if (input[[file_type_id]] == "XLSX (Up to 1 MB)") {
        # Notify because Excel can take a little while to generate
        pop_up <- showNotification("Generating download file", duration = NULL)
        on.exit(removeNotification(pop_up), add = TRUE)
        openxlsx::write.xlsx(
          download_table(),
          file,
          colWidths = "Auto"
        )
      } else {
        # JPEG: save static ggplot.
        tmp_file <- tempfile(paste0(
          file_prefix,
          "_",
          prefix,
          "_",
          data_date,
          ".jpeg"
        ))
        ggplot2::ggsave(
          filename = tmp_file,
          plot = download_chart(),
          device = "jpeg",
          width = 10,
          height = 6,
          dpi = 300
        )
        file.copy(tmp_file, file, overwrite = TRUE)
      }
    }
  )

  invisible(NULL)
}
