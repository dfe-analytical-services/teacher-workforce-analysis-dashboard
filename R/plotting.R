# -----------------------------------------------------------------------------
# This is the plotting.R file.
#
# This is where we've stored the functions for creating the plots in the app.
#
# It is up to you whether you put all plots in this script, move the plots to
# the helper_functions.R script or have a multiple scripts or even a folder of
# scripts that contain your custom plotting functions.
# -----------------------------------------------------------------------------

# Shared helpers ---------------------------------------------------------

# Compute "nice" y-axis breaks that always include one above the highest
# data point. ggplot's default "pretty" breaks are chosen to span the panel
# range, but when the max value isn't close to a round number, the highest
# break can fall below it - leaving bars/lines to rise past the last
# visible gridline with nothing above it to bound them visually.
y_breaks_with_headroom <- function(max_val, n = 5) {
  breaks <- scales::extended_breaks(n = n)(c(0, max_val))
  step <- diff(breaks)[1]
  if (max(breaks) <= max_val) breaks <- c(breaks, max(breaks) + step)
  breaks
}

# Distinct, sorted academic-year labels (e.g. "2022/23") for a set of
# start years, used to label x-axis breaks
academic_year_labels <- function(df, years) {
  df %>%
    dplyr::distinct(start_year, academic_year) %>%
    dplyr::filter(start_year %in% years) %>%
    dplyr::arrange(start_year) %>%
    dplyr::pull(academic_year)
}

# Pupil vs Teacher timeseries ---------------------------

# Plot pupil numbers and teacher numbers over time on a dual y-axis
#
# This function:
# - draws pupils (left axis) and teachers (right axis) on the same timeline
# - optionally locks both axes so Primary and Secondary plots are comparable
# - uses dotted lines to show projected values after the last census year
#
# Required columns in df include:
# start_year, academic_year, pupil_numbers, teacher_numbers, projection

# axis locks for dual axis primary and secondary graphs

primary_lock <- list(
  p0 = 3600000,
  p_max = 4800000,
  pup_step = 200000,
  t0 = 180000,
  t_max = 240000,
  teach_step = 10000,
  force_limits = TRUE
)


secondary_lock <- list(
  p0 = 1800000,
  p_max = 3800000,
  pup_step = 200000,
  t0 = 180000,
  t_max = 380000,
  teach_step = 20000,
  force_limits = TRUE
)

# pupil teacher timeseries plot

plot_pupil_teacher_timeseries <- function(
  df,
  phase = NULL,
  axis_lock = NULL
) {
  # Set y axis labels and projection years
  pupils_axis_name <- paste(phase, "pupil numbers (FTE)")
  teachers_axis_name <- paste(phase, "teacher numbers (FTE)")

  # Last census year is the final non-projected year in the data
  last_census_year <- max(df$start_year[df$projection != "Yes"], na.rm = TRUE)

  # Axis-lock settings
  use_axis_lock <- !is.null(axis_lock)

  if (use_axis_lock) {
    p0 <- axis_lock$p0
    t0 <- axis_lock$t0
    pup_step <- axis_lock$pup_step
    teach_step <- axis_lock$teach_step
    p_max <- axis_lock$p_max
    t_max <- axis_lock$t_max
    force_lim <- isTRUE(axis_lock$force_limits)

    r <- pup_step / teach_step # pupil scaler per teacher step
  } else {
    r <- max(df$pupil_numbers, na.rm = TRUE) /
      max(df$teacher_numbers, na.rm = TRUE)
  }

  # Prepare data
  # Build a shared prefix/label for historic/projected
  df2 <- df %>%
    dplyr::mutate(
      prefix = dplyr::if_else(
        projection == "Yes", paste0("Projected ", tolower(phase)), phase
      ),
      teacher_label = dplyr::if_else(
        projection == "Yes", "teacher demand", "teacher numbers"
      ),
      tooltip = paste(
        academic_year,
        paste0(prefix, " pupil numbers: ", scales::comma(pupil_numbers)),
        paste0(prefix, " ", teacher_label, ": ", scales::comma(teacher_numbers)),
        sep = "\n"
      ),
      point_category_pupil = dplyr::if_else(
        projection == "Yes", "Projected pupil numbers", "Pupils"
      ),
      point_category_teacher = dplyr::if_else(
        projection == "Yes", "Projected teacher demand", "Teachers"
      )
    )

  teacher_y <- if (use_axis_lock) {
    (df2$teacher_numbers - t0) * r + p0
  } else {
    df2$teacher_numbers * r
  }

  # Single 4-level factor driving colour, linetype and shape together so
  # all four series render as one merged legend, on one row:
  # Pupils / Teachers / Projected pupil numbers / Projected teacher demand
  legend_levels <- c(
    "Pupils",
    "Teachers",
    "Projected pupil numbers",
    "Projected teacher demand"
  )

  # Long format for segment plotting
  df_long <- df2 %>%
    tidyr::pivot_longer(
      cols = c(pupil_numbers, teacher_numbers),
      names_to = "series",
      values_to = "value_raw"
    ) %>%
    dplyr::mutate(
      series = factor(
        recode(series,
          pupil_numbers = "Pupils",
          teacher_numbers = "Teachers"
        ),
        levels = c("Pupils", "Teachers")
      ),
      value = dplyr::if_else(
        series == "Teachers",
        if (use_axis_lock) (value_raw - t0) * r + p0 else value_raw * r,
        value_raw
      )
    ) %>%
    dplyr::group_by(series) %>%
    dplyr::arrange(start_year) %>%
    dplyr::mutate(
      next_year = dplyr::lead(start_year),
      next_value = dplyr::lead(value),
      segment_linetype = ifelse(
        # for line type can't use column projected
        start_year >= last_census_year,
        "Projected",
        "Historic"
      ),
      legend_key = dplyr::case_when(
        segment_linetype == "Projected" & series == "Pupils" ~
          "Projected pupil numbers",
        segment_linetype == "Projected" & series == "Teachers" ~
          "Projected teacher demand",
        TRUE ~ as.character(series)
      ),
      legend_key = factor(legend_key, levels = legend_levels)
    ) %>%
    dplyr::ungroup() %>%
    dplyr::filter(!is.na(next_year))

  # Axis breaks
  year_breaks <- df2$start_year[df2$start_year %% 2 == 0]

  primary_limits <- NULL
  if (use_axis_lock) {
    if (force_lim) {
      primary_breaks <- seq(p0, p_max, by = pup_step)
      secondary_breaks <- seq(t0, t_max, by = teach_step)
      primary_limits <- c(p0, p_max)
    } else {
      # fallback auto behaviour
      y_min <- min(df2$pupil_numbers, teacher_y, na.rm = TRUE)
      y_max <- max(df2$pupil_numbers, teacher_y, na.rm = TRUE)
      start <- p0 + floor((y_min - p0) / pup_step) * pup_step
      end <- p0 + ceiling((y_max - p0) / pup_step) * pup_step

      primary_breaks <- seq(start, end, by = pup_step)
      secondary_breaks <- (primary_breaks - p0) / r + t0
    }
  }

  # Build plot
  p <- ggplot(df2, aes(x = start_year)) +
    ggiraph::geom_vline_interactive(
      aes(
        xintercept = start_year, tooltip = tooltip,
        data_id = start_year, hover_nearest = TRUE
      ),
      linetype = "dashed",
      linewidth = 3,
      color = "transparent"
    ) +
    geom_segment(
      data = df_long,
      aes(
        x = start_year,
        xend = next_year,
        y = value,
        yend = next_value,
        colour = legend_key,
        linetype = legend_key
      ),
      linewidth = 1
    ) +
    scale_shape_manual(
      values = c(
        "Pupils" = 8,
        "Teachers" = 21,
        "Projected pupil numbers" = 8,
        "Projected teacher demand" = 21
      ),
      guide = "none"
    ) +
    geom_point(
      aes(
        y = pupil_numbers,
        color = point_category_pupil,
        shape = point_category_pupil
      ),
      size = 3
    ) +
    geom_point(
      aes(
        y = teacher_y,
        color = point_category_teacher,
        shape = point_category_teacher
      ),
      fill = "#12436D",
      size = 2
    ) +
    scale_x_continuous(
      name = "Academic year",
      breaks = year_breaks,
      labels = paste0(
        year_breaks,
        "/",
        sprintf("%02d", (year_breaks + 1) %% 100)
      )
    ) +

    # Conditional Y‑axis
    (if (use_axis_lock) {
      scale_y_continuous(
        name = pupils_axis_name,
        breaks = primary_breaks,
        labels = scales::comma,
        limits = primary_limits,
        expand = c(0, 0),
        sec.axis = sec_axis(
          transform = ~ (. - p0) / r + t0,
          name = teachers_axis_name,
          breaks = secondary_breaks,
          labels = scales::comma
        )
      )
    } else {
      scale_y_continuous(
        name = pupils_axis_name,
        labels = scales::comma,
        sec.axis = sec_axis(
          ~ . / r,
          name = teachers_axis_name,
          labels = scales::comma
        )
      )
    }) +
    scale_colour_manual(
      name = "",
      breaks = legend_levels,
      values = c(
        "Pupils" = "#F46A25",
        "Teachers" = "#12436D",
        "Projected pupil numbers" = "#F46A25",
        "Projected teacher demand" = "#12436D"
      )
    ) +
    scale_linetype_manual(
      name = "",
      breaks = legend_levels,
      values = c(
        "Pupils" = "solid",
        "Teachers" = "solid",
        "Projected pupil numbers" = "dotted",
        "Projected teacher demand" = "dotted"
      ),
      guide = "none"
    ) +
    guides(
      colour = guide_legend(
        title = NULL,
        nrow = 1,
        override.aes = list(
          shape = c(8, 21, 8, 21),
          linetype = c("solid", "solid", "dotted", "dotted"),
          fill = c(NA, "#12436D", NA, "#12436D"),
          size = c(3, 2, 3, 2)
        )
      )
    ) +
    afcharts::theme_af() +
    theme(
      axis.title.y.left = element_text(
        face = "bold",
        size = 15,
        color = "#F46A25",
        angle = 90,
        vjust = 0.5,
        margin = margin(r = 20)
      ),
      axis.title.y.right = element_text(
        face = "bold",
        size = 15,
        color = "#12436D",
        angle = 270,
        vjust = 0.5,
        margin = margin(l = 20)
      ),
      axis.title.x = element_text(face = "bold", margin = margin(t = 15)),
      axis.text.y.left = element_text(
        color = "#F46A25",
        face = "bold",
        size = 14
      ),
      axis.text.y.right = element_text(
        color = "#12436D",
        face = "bold",
        size = 14
      ),
      axis.text.x = element_text(
        size = 13
      ),
      legend.text = element_text(size = 11),
      legend.position = "bottom",
      legend.margin = margin(t = -5),
      legend.key.width = unit(1.5, "cm"),
      legend.box = "horizontal",
      legend.direction = "horizontal",
      legend.background = element_rect(fill = "transparent", colour = NA),
      legend.key = element_rect(fill = "transparent", colour = NA)
    )

  return(p)
}


# PGITT trainee need time series ----------------------------------------------------------------------------------

plot_pgitt_need_timeseries <- function(df) {
  # Prepare the data for plotting
  # Create extra columns that will be used for tooltips
  # and make sure the data is in a sensible order
  df2 <- df %>%
    # Build a subject line for the tooltip
    # Only show subject if secondary is selected
    # For other phases, we return an empty string
    # Build the full tooltip shown when hovering over a bar
    # Tooltips include:
    #  - academic year
    #  - phase (Primary / Secondary)
    #  - subject (only for Secondary)
    #  - PGITT trainee need (formatted with commas)
    dplyr::mutate(
      phase_subject_label = dplyr::case_when(
        phase == "Total" ~ "Total",
        phase == "Primary" ~ "Primary",
        phase == "Secondary" & subject == "Total" ~ "Secondary",
        phase == "Secondary" ~ subject
      ),
      tooltip = paste(
        academic_year,
        paste0(
          phase_subject_label,
          " PGITT trainee need: ",
          scales::comma(pgitt_trainee_need_count)
        ),
        sep = "\n"
      )
    )

  # Axis helpers
  # These objects control which years appear on the x-axis
  # and how they are labelled
  # Numeric positions of x-axis ticks (one per year)
  year_breaks <- sort(unique(df2$start_year))

  # Text labels for the x-axis (e.g. "2022/23")
  year_labels <- academic_year_labels(df2, year_breaks)

  # Ensure there's always a gridline above the highest bar
  y_breaks <- y_breaks_with_headroom(max(df2$pgitt_trainee_need_count, na.rm = TRUE))

  # Build the plot
  p <- ggplot(
    df2,
    aes(
      # What is plotted
      x = start_year,
      y = pgitt_trainee_need_count
    )
  ) +
    # Draw an interactive bar chart
    # Each bar represents PGITT trainee need in a year
    ggiraph::geom_col_interactive(
      aes(
        tooltip = tooltip, # shows tooltip
        data_id = paste(subject, start_year, sep = "_") # unique id for each bar used by ggiraph
      ),
      # Styling
      fill = "#801650",
      width = 0.6
    ) +
    # Apply the standard AF chart theme for consistent styling
    afcharts::theme_af() +
    # Axis labels
    xlab("Academic year") +
    ylab("PGITT trainee need") +
    # Theme customisation (fonts/spacing/text angles)
    theme(
      text = element_text(size = 14),
      axis.title.x = element_text(
        size = 14,
        margin = margin(t = 12),
        family = "dejavu"
      ),
      axis.title.y = element_text(
        size = 14,
        angle = 90,
        vjust = 0.5,
        margin = margin(r = 12),
        family = "dejavu"
      ),
      axis.text.x = element_text(size = 14),
      axis.text.y = element_text(size = 14)
    ) +
    # Custom x-axis breaks and labels
    scale_x_continuous(
      breaks = year_breaks,
      labels = year_labels
    ) +
    # Format y-axis with commas and force the axis to start at 0
    scale_y_continuous(
      labels = scales::comma,
      breaks = y_breaks,
      limits = c(0, max(y_breaks)),
      expand = expansion(mult = c(0, 0.02))
    ) +
    ggplot2::labs(title = build_pgitt_need_ts_title(df))

  p
}

# Drivers analysis waterfall graph --------------------------------------------------------------------------------

plot_drivers_waterfall <- function(df_raw) {
  # Labels used to identify the first and last bars in the waterfall chart
  need_labels <- drivers_need_labels(df_raw$driver)
  start_label <- need_labels[["previous"]]
  end_label <- need_labels[["current"]]

  # Definitions for each driver (shown inside tooltip)
  defs <- c(
    "Last year’s PGITT trainee need.",
    "Demand growth YOY" = "Change in teacher demand growth driven by pupil projections. Orange = lower demand growth; Green = higher demand growth.",
    "Leavers" = "Teachers leaving the sector between years. Fewer forecasted leavers this year means fewer PGITT trainees needed to replace them, i.e. lower PGITT trainee need. Orange = fewer leavers; Green = more leavers.",
    "Working hour losses" = "Reduction in working hours for individual teachers between years. Fewer forecasted working hour losses means fewer PGITT trainees needed to replace them, i.e. lower PGITT trainee need.  Orange = fewer hours lost; Green = more hours lost.",
    "Returners" = "Teachers re entering service after previously working in the state funded sector. Orange = more returners expected; Green = fewer returners expected.",
    "NTSF" = "Teachers new to the state-funded sector (including deferrer NQEs). Orange = more NTSF expected; Green = fewer NTSF expected.",
    "NQEs from other sources" = "Newly qualified entrants not from PGITT (e.g., UGITT, AO, devolved nations, overseas recognition). Orange = more expected; Green = fewer expected.",
    "ITT-NQE conversion rate" = "Adjustment accounting for trainees not completing ITT, not entering employment post-ITT, and NQEs that are not employed full-time. Orange = more favourable conversion; Green = less favourable conversion.",
    "Under-supply adjustment" = "Adjustment countering estimated undersupply where relevant resulting from previous two ITT cycles.  Orange = smaller adjustment. Green = larger adjustment. No bar = no adjustment needed.",
    "This year’s PGITT trainee need."
  )
  names(defs)[c(1, length(defs))] <- c(start_label, end_label)

  # Data preparation
  df <- df_raw %>%
    dplyr::filter(driver != "Overall difference") %>% # Remove summary row
    dplyr::mutate(
      type = dplyr::case_when(
        driver == start_label ~ "start", # First bar
        driver == end_label ~ "end", # Last bar
        TRUE ~ "delta" # All middle 'change' bars
      ),
      order_id = dplyr::row_number()
    )

  # Extract starting value (used to calculate cumulative changes)
  start_val <- df$value[df$type == "start"][1]

  # Calculate bottom/top of each bar for the waterfall
  df <- df %>%
    dplyr::mutate(
      delta_val = ifelse(type == "delta", value, 0),
      cum_delta_before = dplyr::lag(cumsum(delta_val), default = 0),
      level_before = start_val + cum_delta_before,

      # ymin/ymax define the vertical extent of each bar
      ymin = dplyr::case_when(
        type == "start" ~ 0,
        type == "delta" ~ level_before,
        type == "end" ~ 0
      ),
      ymax = dplyr::case_when(
        type == "start" ~ value,
        type == "delta" ~ level_before + value,
        type == "end" ~ value
      ),

      # Colour by whether the driver increases or decreases need
      fill_col = dplyr::case_when(
        type != "delta" ~ "total",
        value >= 0 ~ "increase",
        TRUE ~ "decrease"
      ),

      # Keep drivers in original order on x-axis
      driver = factor(driver, levels = driver),

      # Tooltip text shown when hovering on each bar
      tooltip = paste(
        as.character(driver),
        defs[as.character(driver)],
        sep = "\n"
      ),

      # Required by ggiraph for hover behaviour.
      # Converts driver text into a “safe” ID with only letters/numbers/d
      data_id = paste0(
        "bar-",
        tolower(gsub("[^A-Za-z0-9_-]", "-", as.character(driver)))
      )
    )

  # Reactive title based on phase/subject selected
  phase_val <- df$phase[1]
  subject_val <- df$subject[1]

  title_prefix <- dplyr::case_when(
    phase_val == "Primary" ~ "primary",
    phase_val == "Secondary" && subject_val == "Total" ~ "secondary",
    phase_val == "Secondary" && subject_val != "Total" ~ subject_val,
    TRUE ~ subject_val
  )

  # Reactive title based on filter selection
  plot_title <- paste0(
    "Drivers of change in ",
    title_prefix,
    " PGITT need: ",
    sub(" PGITT need$", "", start_label),
    " vs ",
    sub(" PGITT need$", "", end_label)
  )

  # Build the interactive waterfall chart
  p <- ggplot(df, aes(x = driver)) +
    # Rectangle for each bar
    ggiraph::geom_rect_interactive(
      aes(
        xmin = as.numeric(driver) - 0.45,
        xmax = as.numeric(driver) + 0.45,
        ymin = ymin,
        ymax = ymax,
        fill = fill_col,
        tooltip = tooltip,
        data_id = data_id
      ),
      colour = "grey40",
      linewidth = 0.3
    ) +

    # Large invisible hover points to improve tooltip reliability
    ggiraph::geom_point_interactive(
      data = df,
      inherit.aes = FALSE,
      aes(
        x = as.numeric(driver),
        y = (ymin + ymax) / 2, # Middle of the bar
        tooltip = tooltip,
        data_id = data_id
      ),
      size = 30,
      alpha = 0
    ) +
    # Numeric label above each bar
    geom_text(
      aes(
        x = as.numeric(driver),
        # Place label on top of each bar
        y = ifelse(type == "delta", pmax(ymin, ymax), ymax),
        label = formatC(
          value,
          format = "f",
          digits = 1,
          big.mark = ","
        )
      ),
      vjust = -0.25,
      size = 4
    ) +
    # Colour palette
    scale_fill_manual(
      values = c(increase = "#28A197", decrease = "#F46A25", total = "#12436D"),
      breaks = c("total", "increase", "decrease"),
      labels = c(
        total = "PGITT trainee need",
        increase = "Driver increases trainee need",
        decrease = "Driver decreases trainee need"
      ),
      name = NULL
    ) +
    # Y axis formatting
    scale_y_continuous(
      labels = scales::comma,
      expand = expansion(mult = c(0.02, 0.08))
    ) +
    # Wrap long x-axis labels
    scale_x_discrete(labels = function(x) stringr::str_wrap(x, width = 12)) +
    # Axis titles
    labs(x = NULL, y = "PGITT trainees") +
    theme_minimal() +
    theme(
      plot.title = element_text(size = 20),
      panel.grid.major.x = element_blank(),
      panel.grid.minor.x = element_blank(),
      axis.title.y = element_text(size = 16),
      axis.title.x = element_text(size = 16),
      axis.text.y = element_text(size = 13, colour = "black"),
      axis.text.x = element_text(
        colour = "black",
        size = 13,
        margin = margin(t = 6),
        lineheight = 0.95
      ),
      legend.position = "bottom",
      legend.text = element_text(size = 13)
    ) +
    # Apply title
    ggplot2::labs(title = plot_title)

  p
}

# Plot flow trajectories -----------------------------------------------------------

# Plot historic and trajectory flows (e.g. entrants and leavers) over time
#
# This function:
# - builds interactive line trajectories by publication year
# - switches automatically between percentage and FTE scales
# - uses dotted lines to indicate trajectory values after the last census year
#
# Expected columns include:
# start_year, academic_year, phase, subject, type, value,
# publication_year, historic_or_trajectory

plot_flow_trajectories <- function(df) {
  # Types that represent rates rather than counts
  # These will be shown as percentages on the y-axis
  leaver_types <- c(
    "Total leaver rate",
    "55+ leaver rate",
    "Under 55 leaver rate"
  )

  # Publication years being compared (e.g. 2025 and 2026), oldest first
  pub_years <- sort(unique(as.character(df$publication_year)))

  # Define per-row last census year as the final historic year
  # within each publication
  df <- df %>%
    dplyr::group_by(publication_year) %>%
    dplyr::mutate(
      last_census_year_row = max(
        start_year[historic_or_trajectory == "Historic"],
        na.rm = TRUE
      )
    ) %>%
    dplyr::ungroup()

  last_census_by_pub <- df %>%
    dplyr::distinct(publication_year, last_census_year_row) %>%
    {
      stats::setNames(.$last_census_year_row, as.character(.$publication_year))
    }

  # Build labels and tooltips for interactivity
  # It does not affect the plot data,
  # only what users see when hovering
  df <- df %>%
    dplyr::mutate(
      value_formatted = dplyr::case_when(
        type %in% leaver_types ~ paste0(
          sprintf("%.1f", value * 100),
          "%"
        ),
        TRUE ~
          paste0(
            scales::comma(value),
            " FTE"
          )
      )
    )

  tooltip_df <- df %>%
    dplyr::select(
      academic_year,
      start_year,
      phase,
      subject,
      type,
      publication_year,
      value_formatted
    ) %>%
    tidyr::pivot_wider(
      names_from = publication_year,
      values_from = value_formatted,
      names_prefix = "pub_"
    ) %>%
    dplyr::mutate(
      # Show phase for Primary, or the secondary subject, ahead of the flow type
      # on the same line, with the flow type's first letter lowercased
      phase_or_subject = dplyr::if_else(phase == "Primary", phase, subject),
      type_lower = paste0(tolower(substr(type, 1, 1)), substr(type, 2, nchar(type))),
      tooltip = paste(academic_year, paste(phase_or_subject, type_lower), sep = "\n")
    )

  # One tooltip line per publication, flagging values after that
  # publication's last census year as trajectories
  for (yr in pub_years) {
    tooltip_df$tooltip <- paste0(
      tooltip_df$tooltip,
      "\n",
      yr,
      " publication value",
      ifelse(tooltip_df$start_year > last_census_by_pub[[yr]], " (trajectory)", ""),
      ": ",
      tooltip_df[[paste0("pub_", yr)]]
    )
  }

  tooltip_df <- tooltip_df %>%
    dplyr::select(
      academic_year,
      phase,
      subject,
      type,
      tooltip
    )

  df <- df %>%
    dplyr::left_join(
      tooltip_df,
      by = c(
        "academic_year",
        "phase",
        "subject",
        "type"
      )
    )

  vline_df <- df %>%
    distinct(
      start_year,
      academic_year,
      phase,
      subject,
      type
    ) %>%
    left_join(
      tooltip_df,
      by = c(
        "academic_year",
        "phase",
        "subject",
        "type"
      )
    ) %>%
    group_by(start_year, academic_year) %>%
    summarise(
      tooltip = first(tooltip),
      .groups = "drop"
    )

  # Choose y-axis scale automatically based on the data:
  # - percentage scale for leaver rates
  # - numeric (FTE) scale for all other flow types
  is_rate <- unique(df$type) %in% leaver_types

  # Ensure there's always a gridline above the highest data point, and use
  # percent vs comma labels depending on whether this is a rate
  y_breaks <- y_breaks_with_headroom(max(df$value, na.rm = TRUE))
  y_scale <- scale_y_continuous(
    labels = if (is_rate) scales::label_percent(accuracy = 0.1) else scales::label_comma(),
    breaks = y_breaks,
    limits = c(0, max(y_breaks)),
    expand = expansion(mult = c(0, 0.02))
  )

  y_title <- paste0(
    unique(df$type),
    if (is_rate) " (%)" else " (FTE)"
  )

  # Build segment-level data for drawing line trajectories
  # Each row represents a single line segment from one year to the next
  # Grouping ensures lines are drawn separately for each series
  df_seg <- df %>%
    dplyr::arrange(start_year) %>%
    # any_of() allows this to work safely even if some grouping columns are missing
    dplyr::group_by(dplyr::across(dplyr::any_of(c(
      "phase",
      "subject",
      "type",
      "publication_year"
    )))) %>%
    dplyr::mutate(
      next_year = dplyr::lead(start_year),
      next_value = dplyr::lead(value),
      # Compare the segment's start year against its row-specific cutover
      segment_linetype = ifelse(
        start_year >= last_census_year_row,
        "Trajectory",
        "Historic"
      ),
      tooltip_seg = tooltip
    ) %>%
    dplyr::ungroup() %>%
    dplyr::filter(!is.na(next_year))

  # X-axis breaks are derived entirely from the data,
  # so the plot adapts automatically if years change
  # Apply biennial pattern relative to the actual data
  # Axis labels for those years
  years_for_axis <- df %>%
    pull(start_year) %>%
    unique() %>%
    sort() %>%
    (\(.) .[. %% 2 == min(.) %% 2])()

  axis_labels <- academic_year_labels(df, years_for_axis)

  # Plot
  p <- ggplot2::ggplot(df, ggplot2::aes(x = start_year)) +

    # Lines as segments with linetype mapped to Historic/Trajectory
    geom_segment(
      data = df_seg,
      ggplot2::aes(
        x = start_year,
        xend = next_year,
        y = value,
        yend = next_value,
        linetype = segment_linetype,
        colour = factor(publication_year),
      ),
      linewidth = 1
    ) +
    geom_point(
      ggplot2::aes(
        y = value,
        colour = factor(publication_year),
        shape = factor(publication_year)
      ),
      size = 2.5,
      na.rm = TRUE
    ) +

    # Theme & labels
    afcharts::theme_af() +
    ggplot2::xlab("Academic year") +
    ggplot2::ylab(y_title) +
    ggplot2::theme(
      text = element_text(size = 14),
      axis.title.x = element_text(margin = margin(t = 12), family = "dejavu"),
      axis.title.y = element_text(
        angle = 90,
        vjust = 0.5,
        margin = margin(r = 12),
        family = "dejavu"
      ),
      axis.line = element_line(linewidth = 0.75),
      # show a small legend for trajectory (dotted)
      legend.position = "inside",
      legend.position.inside = c(0.95, 0.18),
      legend.justification = "right",
      legend.background = element_rect(fill = "transparent", colour = NA)
    ) +

    # X axis: biennial ticks
    ggplot2::scale_x_continuous(
      breaks = years_for_axis,
      labels = axis_labels
    ) +

    # Linetype scale & legend entry for trajectories
    # Show dotted lines for trajectories but avoid duplicating legend entries
    scale_linetype_manual(
      name = "",
      values = c("Historic" = "solid", "Trajectory" = "dotted"),
      breaks = "Trajectory",
      guide = "none"
    ) +
    scale_colour_manual(
      name = "",
      # Latest publication in dark blue, previous in orange
      values = stats::setNames(
        c("#12436D", "#F46A25")[seq_along(pub_years)],
        rev(pub_years)
      ),
      labels = stats::setNames(
        paste0(rev(pub_years), " publication data (dotted line = trajectory)"),
        rev(pub_years)
      )
    ) +
    # A different marker for each publication as well as a different colour. Same
    # name and labels as the colour scale so the two legends merge
    scale_shape_manual(
      name = "",
      values = stats::setNames(c(16, 17)[seq_along(pub_years)], rev(pub_years)),
      labels = stats::setNames(
        paste0(rev(pub_years), " publication data (dotted line = trajectory)"),
        rev(pub_years)
      )
    ) +
    guides(
      colour = guide_legend(order = 1),
      shape = guide_legend(order = 1)
    ) +
    ggiraph::geom_vline_interactive(
      data = vline_df,
      aes(
        xintercept = start_year,
        tooltip = tooltip,
        data_id = start_year,
        hover_nearest = TRUE
      ),
      colour = "transparent",
      linetype = "dashed",
      linewidth = 3
    ) +

    # y scale as computed
    y_scale +

    # Apply title
    ggplot2::labs(title = build_flow_traj_title(df))

  p
}

# Plot SWC measures ----------------------------------------------------------------

# Plot historic School Workforce Census (SWC) measures over time, e.g. teacher
# vacancy rates, qualified teacher entrant rates, leaver rates and pupil to
# teacher ratios
#
# This function:
# - draws one interactive line per breakdown (e.g. entrant type)
# - shows rates on a percentage y axis and ratios and counts on a numeric y
#   axis, all starting at zero
# - optionally names the selected breakdown (e.g. subject) in the title
# - states the data source (SWC) in the plot caption
# - uses a different point shape for each line so the chart does not rely on
#   colour alone
#
# Expected columns include:
# measure, breakdown, academic_year, start_year, value

plot_swc_measures <- function(df, title_breakdown = NULL) {
  df <- df %>%
    dplyr::mutate(breakdown = droplevels(factor(breakdown)))

  measure_name <- as.character(unique(df$measure))[1]
  value_label <- swc_value_labeller(measure_name)

  # Tooltip shows the values for every breakdown in the hovered year
  tooltip_df <- df %>%
    dplyr::arrange(start_year, breakdown) %>%
    dplyr::group_by(start_year) %>%
    dplyr::summarise(
      tooltip = paste(
        c(
          dplyr::first(academic_year),
          paste0(breakdown, ": ", value_label(value))
        ),
        collapse = "\n"
      ),
      .groups = "drop"
    )

  # Ensure there's always a gridline above the highest data point
  y_breaks <- y_breaks_with_headroom(max(df$value, na.rm = TRUE))

  # The percentage of teachers with QTS is always very high, so its y axis starts
  # at 95% rather than zero to make changes over time visible
  y_min <- 0

  if (identical(measure_name, swc_quality_measure_names[["qts"]])) {
    y_min <- 0.95
    y_breaks <- seq(y_min, 1, by = 0.01)
  }

  # The specialism rate always runs from 0% to 100%, so charts are comparable between subjects
  if (identical(measure_name, swc_subject_measure_names[["specialism"]])) {
    y_breaks <- seq(0, 1, by = 0.2)
  }

  # Label every year if there are only a few, otherwise every other year starting from
  # the first year, so the axis labels start where the data starts
  all_years <- sort(unique(df$start_year))
  years_for_axis <- if (length(all_years) <= 8) {
    all_years
  } else {
    all_years[seq(1, length(all_years), by = 2)]
  }

  axis_labels <- academic_year_labels(df, years_for_axis)

  # afcharts categorical colours and distinct shapes
  line_colours <- c(
    "#12436D", "#28A197", "#801650", "#F46A25", "#3D3D3D", "#A285D1"
  )
  line_shapes <- c(16, 17, 15, 18, 4, 3)
  n_lines <- nlevels(df$breakdown)

  # The total line is black on the occasional teachers chart, with primary and
  # secondary keeping the first two colours used for them on the other charts
  line_colours <- line_colours[seq_len(n_lines)]

  if (identical(measure_name, swc_quality_measure_names[["occasional"]]) &&
    "Total" %in% levels(df$breakdown)) {
    phase_colours <- c(
      "Primary" = "#12436D",
      "Secondary" = "#28A197",
      "Total" = "#000000"
    )
    line_colours <- unname(phase_colours[levels(df$breakdown)])
  }

  # The percentage of PGITT trainee need met has a reference line at 100%
  # (need fully met), so the y axis must reach at least 100%
  show_100_line <- identical(measure_name, itt_measure_names[["need_met"]])

  if (show_100_line) {
    y_breaks <- y_breaks_with_headroom(max(c(df$value, 1), na.rm = TRUE))
  }

  # The break between models is only shown if the data has years either side of it
  show_model_break <- show_100_line &&
    min(df$start_year) < itt_twm_first_year &&
    max(df$start_year) >= itt_twm_first_year

  ggplot2::ggplot(
    df,
    ggplot2::aes(
      x = start_year,
      y = value,
      colour = breakdown,
      shape = breakdown,
      group = breakdown
    )
  ) +
    (if (show_100_line) {
      ggplot2::geom_hline(yintercept = 1, linetype = "dashed", colour = "#3D3D3D")
    }) +
    # Dotted line where the Teacher Workforce Model (TWM) replaces the Teacher Supply Model (TSM),
    # so targets either side are not directly comparable. Only drawn if the chart covers both models
    (if (show_model_break) {
      list(
        ggplot2::geom_vline(
          xintercept = itt_twm_first_year - 0.5,
          linetype = "dotted",
          colour = "#3D3D3D",
          linewidth = 0.9
        ),
        ggplot2::annotate(
          "text",
          x = itt_twm_first_year - 0.5 - 0.1,
          y = max(y_breaks),
          label = "TSM",
          hjust = 1,
          vjust = 1,
          size = 4,
          colour = "#3D3D3D"
        ),
        ggplot2::annotate(
          "text",
          x = itt_twm_first_year - 0.5 + 0.1,
          y = max(y_breaks),
          label = "TWM",
          hjust = 0,
          vjust = 1,
          size = 4,
          colour = "#3D3D3D"
        )
      )
    }) +
    ggplot2::geom_line(linewidth = 1) +
    ggplot2::geom_point(size = 2.5, na.rm = TRUE) +

    # Invisible interactive lines which give one tooltip per academic year
    ggiraph::geom_vline_interactive(
      data = tooltip_df,
      ggplot2::aes(
        xintercept = start_year,
        tooltip = tooltip,
        data_id = start_year,
        hover_nearest = TRUE
      ),
      colour = "transparent",
      linetype = "dashed",
      linewidth = 3
    ) +

    # Theme & labels
    afcharts::theme_af() +
    ggplot2::xlab(swc_x_axis_title(measure_name)) +
    ggplot2::ylab(swc_y_axis_title(measure_name)) +
    ggplot2::theme(
      text = element_text(size = 14),
      axis.title.x = element_text(margin = margin(t = 12), family = "dejavu"),
      axis.title.y = element_text(
        angle = 90,
        vjust = 0.5,
        margin = margin(r = 12),
        family = "dejavu"
      ),
      axis.line = element_line(linewidth = 0.75),
      legend.position = "bottom"
    ) +
    ggplot2::scale_x_continuous(
      breaks = years_for_axis,
      labels = axis_labels
    ) +
    ggplot2::scale_y_continuous(
      labels = value_label,
      breaks = y_breaks,
      limits = c(y_min, max(y_breaks)),
      expand = ggplot2::expansion(mult = c(0, 0.02))
    ) +
    ggplot2::scale_colour_manual(
      name = "",
      values = line_colours
    ) +
    ggplot2::scale_shape_manual(
      name = "",
      values = line_shapes[seq_len(n_lines)]
    ) +
    # Long legends (e.g. the five entrant types) are split across two columns so the text is not cut off
    (if (n_lines > 3) {
      ggplot2::guides(
        colour = ggplot2::guide_legend(ncol = 2, byrow = TRUE),
        shape = ggplot2::guide_legend(ncol = 2, byrow = TRUE)
      )
    }) +
    ggplot2::labs(
      title = build_swc_measure_title(df, title_breakdown),
      caption = paste0(
        "Source: ",
        swc_data_source(measure_name),
        if (show_100_line) ". Dashed line shows 100% of need met",
        if (show_model_break) {
          paste0(
            ".
Dotted line marks the change from the Teacher Supply Model (TSM) to the
",
            "Teacher Workforce Model (TWM) in ",
            academic_year_label(itt_twm_first_year),
            ". Need is not directly comparable either side."
          )
        }
      )
    )
}
