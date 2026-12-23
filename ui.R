# -----------------------------------------------------------------------------
# This is the ui file. Use it to call elements created in your server file into
# the app, and define where they are placed, and define any user inputs.
#
# Other elements like charts, navigation bars etc. are completely up to you to
# decide what goes in. However, every element should meet accessibility
# requirements and user needs.
#
# This is the user-interface definition of a Shiny web application. You can
# run the application by clicking 'Run App' above.
#
# Find out more about building applications with Shiny here:
#
#    http://shiny.rstudio.com/
#
# The documentation for GOV.UK components can be found at:
#
#    https://github.com/moj-analytical-services/shinyGovstyle
#
# -----------------------------------------------------------------------------
ui <- function(input, output, session) {
  shinyGovstyle::gov_page(
    width = "full",
    # Set application metadata ------------------------------------------------
    tags$head(HTML(
      "<title>Teacher workforce analysis dashboard (England)</title>"
    )),
    tags$head(tags$link(rel = "shortcut icon", href = "dfefavicon.png")),
    use_shiny_title(),
    useShinyjs(),
    tags$html(lang = "en"),

    # Add meta description for search engines
    meta() |>
      meta_general(
        application_name = "Teacher workforce analysis dashboard (England)",
        description = "Teacher workforce analysis dashboard (England)",
        robots = "index,follow",
        generator = "R-Shiny",
        subject = "stats development",
        rating = "General",
        referrer = "no-referrer"
      ),

    # Custom disconnect function ----------------------------------------------
    # Variables used here are set in the global.R file
    dfeshiny::custom_disconnect_message(
      links = sites_list,
      publication_name = parent_pub_name,
      publication_link = parent_publication
    ),

    # Load javascript dependencies --------------------------------------------
    shinyjs::useShinyjs(),

    # Cookies -----------------------------------------------------------------
    # Setting up cookie consent based on a cookie recording the consent:
    dfeshiny::dfe_cookies_script(),
    dfeshiny::cookies_banner_ui(
      name = site_title
    ),

    # Skip_to_main ------------------------------------------------------------
    # Add a 'Skip to main content' link for keyboard users to bypass navigation.
    # It stays hidden unless focused via tabbing
    shinyGovstyle::skip_to_main(),

    # Google analytics --------------------------------------------------------
    tags$head(includeHTML(("google-analytics.html"))),

    # Header ------------------------------------------------------------------
    shinyGovstyle::header(
      org_name = "Department for Education",
      service_name = site_title
    ),
    shinyGovstyle::service_navigation(
      c(
        "Teacher demand and PGITT need" = "link_to_intro_pgitt_need",
        "Wider teacher supply metrics" = "link_to_wider_metrics",
        "User guide" = "link_to_user_guide_serv_nav"
      )
    ),
    # Beta banner
    phase_banner(
      inputId = "beta-banner",
      type = "Beta",
      label = paste0(
        "This dashboard is in beta phase and we are still reviewing performance and reliability. ",
        'Use this <a href="https://forms.cloud.microsoft/Pages/ResponsePage.aspx?id=yXfS-grGoU2187O4s0qC-XcqeWbLVHxEoJj9HaGcuIhUNzNVUk8zTENXQkdEVzE1RTRDM1o0U1FSTy4u" ',
        'target="_blank" rel="noopener noreferrer">',
        "feedback form (opens in new tab)</a> ",
        "or email ittstatistics.publications@education.gov.uk with general queries."
      )
    ),
    # Each panel sets its own gov_main_layout() width. All pages use the standard
    # (narrower) width, as on the user guide, which leaves space either side
    bslib::navset_hidden(
      id = "navlistPanel",
      teacher_demand_tab_panel(),
      wider_metrics_tab_panel(),
      user_guide_panel(),
      dash_a11y_panel(),
      bslib::nav_panel(
        value = "cookies_panel_ui",
        "Cookies",
        gov_main_layout(
          width = "standard",
          cookies_panel_ui(google_analytics_key = google_analytics_key)
        )
      ),
      bslib::nav_panel(
        value = "support_panel_ui",
        "Support and feedback",
        gov_main_layout(
          width = "standard",
          support_panel(
            team_email = "ittstatistics.publications@education.gov.uk",
            contact_name = "Melissa Cook",
            repo_name = "https://github.com/dfe-analytical-services/teacher-workforce-analysis-dashboard",
            form_url = "https://forms.cloud.microsoft/Pages/ResponsePage.aspx?id=yXfS-grGoU2187O4s0qC-XcqeWbLVHxEoJj9HaGcuIhUNzNVUk8zTENXQkdEVzE1RTRDM1o0U1FSTy4u"
          )
        )
      )
    ),

    # Footer ------------------------------------------------------------------
    shinyGovstyle::footer(
      full = TRUE,
      links = c(
        "Accessibility statement" = "accessibility_footer_link",
        "Use of cookies" = "cookies_footer_link",
        "Support and feedback" = "support_footer_link",
        "Privacy notice" = "privacy_footer_link",
        "External link" = "external_footer_link"
      )
    )
  )
}
