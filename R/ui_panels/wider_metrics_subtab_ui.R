# # ---------------------------------------------------------------------------------------------------------------
#
# USER INTERFACE COMPONENTS FOR: tabs showing measures over time in the Wider teacher supply metrics section
# (Teacher retention and turnover, Teacher supply and sufficiency, Teacher qualifications and expertise
# and Subject-level teacher supply), and the Teacher training and recruitment tab, which uses the same layout
# with data from the Initial Teacher Training Census and Initial Teacher Training Performance Profiles
#
# Each tab has the same layout: chart / table / download views on the left, and a measure filter
# with an "About this graph" box on the right, followed by a definitions box.
# The matching server logic is wider_metrics_subtab_server() in R/wider_metrics_subtab_server.R. The prefix is used to build
# the input / output IDs, so must be the same in both.
#
# # ---------------------------------------------------------------------------------------------------------------

# Builds one SWC tab
#
# param: prefix Character string used to build input / output IDs
# param: title Tab title, also used as the section heading
# param: intro Introductory text (gov_text elements) shown under the heading
# param: measure_choices Character vector of measures for the measure filter
# param: about Text (gov_text elements) for the "About this graph" box
# param: definitions Text (gov_text elements) for the "Definitions" box
# param: breakdown_choices Optional character vector of choices for a second
#        filter (e.g. subjects). If NULL no second filter is shown
# param: breakdown_label Label for the second filter
# param: breakdown_multiple If TRUE the second filter allows up to six choices to be
#        selected, to compare on the same chart (the server needs the matching
#        breakdown_multiple = TRUE)
# param: breakdown_measures Optional character vector of the measures the second
#        filter applies to. The filter is only shown when one of these is selected.
#        If NULL the filter is always shown
# param: teacher_type_choices Optional character vector of choices for a filter
#        for whether unqualified teachers are included. It is only shown when the
#        pupil to teacher ratio (swc_ptr_label) is selected in the measure filter.
#        If NULL no teacher type filter is added
# param: data_source Name of the data source(s), shown in the source text on the
#        tab. Defaults to the School Workforce Census
# param: data_source_link Link(s) to the data source(s), used in place of the plain
#        data_source text where the source is named in the page. Defaults to a link
#        to the School Workforce Census publication
# param: data_updated Date the data was last updated, in d/m/yyyy format

wider_metrics_subtab_panel <- function(
  prefix,
  title,
  intro,
  measure_choices,
  about,
  definitions,
  breakdown_choices = NULL,
  breakdown_label = NULL,
  breakdown_multiple = FALSE,
  breakdown_measures = NULL,
  teacher_type_choices = NULL,
  data_source = "School Workforce Census (SWC)",
  data_source_link = source_link(data_source, swc_publication_url),
  data_updated = swc_data_updated
) {
  has_second_filter <- !is.null(breakdown_choices) || !is.null(teacher_type_choices)

  bslib::nav_panel(
    id = paste0(prefix, "_measures"),
    title,
    gov_main_layout(
      heading_text(title, level = 2, size = "m"),
      gov_text(
        strong("Data source: ", with_full_stop(data_source_link))
      ),
      gov_text("Data last updated: ", data_updated),
      intro,
      bslib::layout_columns(
        col_widths = bslib::breakpoints(md = c(12, 12), lg = c(8, 4)),

        # Left column with chart/table/download
        create_output_tabs(
          paste0(prefix, "_measures"),

          # Mini tab 1 - chart
          chart_output = div(
            style = "margin-top: 3rem;",
            ggiraph::girafeOutput(
              outputId = paste0(prefix, "_timeseries_plot"),
              width = NULL,
              height = NULL
            ),
            # Latest year against previous year, updated from the server with the measure
            div(
              style = "margin-top: 1rem;",
              uiOutput(paste0(prefix, "_latest_year_text"))
            )
          ),

          # Mini tab 2 - table
          table_output = div(
            # Caption is updated from the server to match the selected filters
            govReactableOutput(
              paste0("table_", prefix, "_measures"),
              caption = uiOutput(paste0("table_", prefix, "_title")),
              caption_size = "s",
              heading_level = 3L
            ),
            gov_text(
              tags$small("Source: ", with_full_stop(data_source_link))
            )
          ),

          # Mini tab 3 - download
          download_output = tagList(
            radioButtons(
              inputId = paste0("file_type_", prefix),
              label = "Choose download file format",
              choices = c(
                "CSV (Up to 1 MB)",
                "XLSX (Up to 1 MB)",
                "JPEG (Up to 500 KB)"
              ),
              selected = "CSV (Up to 1 MB)"
            ),
            uiOutput(paste0("download_button_ui_", prefix))
          )
        ),

        # Right column: sidebar with filter(s) and about this graph
        div(
          class = "sidebar",
          style = "top: 12px; overflow: visible;",

          # Filters
          bslib::card(
            bslib::card_header(
              gov_text(if (has_second_filter) "Filters" else "Filter")
            ),
            bslib::card_body(
              shinyGovstyle::select_Input(
                inputId = paste0("filter_", prefix, "_measure"),
                label = "Select a measure:",
                select_text = measure_choices,
                select_value = measure_choices
              ),
              if (!is.null(teacher_type_choices)) {
                conditionalPanel(
                  condition = sprintf(
                    "input.filter_%s_measure == '%s'",
                    prefix,
                    swc_ptr_label
                  ),
                  shinyGovstyle::select_Input(
                    inputId = paste0("filter_", prefix, "_teacher_type"),
                    label = "Select which teachers to include:",
                    select_text = teacher_type_choices,
                    select_value = teacher_type_choices
                  )
                )
              },
              if (!is.null(breakdown_choices)) {
                breakdown_filter <- if (breakdown_multiple) {
                  # Up to six selections, as there are six chart line colours and shapes
                  selectizeInput(
                    inputId = paste0("filter_", prefix, "_breakdown"),
                    label = breakdown_label,
                    choices = breakdown_choices,
                    selected = breakdown_choices[1],
                    multiple = TRUE,
                    options = list(
                      maxItems = 6,
                      plugins = list("remove_button"),
                      placeholder = "Select subjects to compare"
                    )
                  )
                } else {
                  shinyGovstyle::select_Input(
                    inputId = paste0("filter_", prefix, "_breakdown"),
                    label = breakdown_label,
                    select_text = breakdown_choices,
                    select_value = breakdown_choices
                  )
                }

                # Only show the breakdown filter for the measures which use it
                if (is.null(breakdown_measures)) {
                  breakdown_filter
                } else {
                  conditionalPanel(
                    condition = sprintf(
                      "%s.includes(input.filter_%s_measure)",
                      as.character(jsonlite::toJSON(unname(breakdown_measures))),
                      prefix
                    ),
                    breakdown_filter
                  )
                }
              }
            )
          ),

          # About this graph text box
          bslib::card(
            bslib::card_header(gov_text("About this graph")),
            bslib::card_body(
              gov_text(
                "The data on this tab comes from the ",
                with_full_stop(data_source_link)
              ),
              about
            )
          )
        )
      ),

      # Text box below graph with definitions
      bslib::card(
        bslib::card_header(gov_text("Definitions")),
        bslib::card_body(
          definitions,
          gov_text("Data source: ", with_full_stop(data_source_link)),
          gov_text("Data last updated: ", data_updated)
        )
      )
    )
  )
}
