# monitoring_helpers.R
# Purpose: Generate lightweight air quality monitoring
# popups for interactive Leaflet smoke report maps.
# Source: Existing AirMonitor daily average PM2.5 data.
# Charts are embedded as inline SVG without additional
# data retrieval or external image dependencies.


# 1. Monitor popup generation ----

build_monitor_popup <- function(mon_df, start_date, end_date) {

  site_name <- htmltools::htmlEscape(
    mon_df$siteName[1]
  )

  # Ensure all requested dates are represented.
  mon_df <- tibble::tibble(
    datetime = seq.Date(
      from = as.Date(start_date),
      to = as.Date(end_date),
      by = "day"
    )
  ) %>%
    dplyr::left_join(
      mon_df %>%
        dplyr::select(datetime, pm_val, aqi_col),
      by = "datetime"
    ) %>%
    dplyr::arrange(datetime)

  dates <- format(mon_df$datetime, "%b %d")
  values <- mon_df$pm_val

  valid <- is.finite(values)

  colors <- as.character(mon_df$aqi_col)
  colors[is.na(colors)] <- "#999999"

  # Chart dimensions
  chart_width <- 280
  chart_height <- 170

  plot_left <- 35
  plot_top <- 20
  plot_bottom <- 145
  plot_height <- plot_bottom - plot_top

  # Determine the vertical axis range.
  y_max <- max(c(10, values[valid]))
  y_max <- ceiling(y_max / 5) * 5

  y_ticks <- pretty(c(0, y_max), n = 4)
  y_max <- max(y_ticks)

  # Generate horizontal grid lines and axis labels.
  grid_svg <- vapply(
    y_ticks,
    function(tick) {

      y <- plot_bottom -
        (tick / y_max) * plot_height

      sprintf(
        paste0(
          '<line x1="%s" x2="270" ',
          'y1="%.2f" y2="%.2f" ',
          'stroke="#dddddd" stroke-width="1"/>',
          '<text x="28" y="%.2f" ',
          'text-anchor="end" font-size="10" ',
          'fill="#555555">%s</text>'
        ),
        plot_left, y, y, y + 3, tick
      )
    },
    character(1)
  )

  # Generate bars, values and date labels.
  bar_svg <- vapply(
    seq_along(values),
    function(i) {

      x <- 75 + (i - 1) * 78

      if (valid[i]) {

        bar_height <- max(
          0,
          (values[i] / y_max) * plot_height
        )

        bar_y <- plot_bottom - bar_height

        bar <- sprintf(
          paste0(
            '<rect x="%.2f" y="%.2f" ',
            'width="42" height="%.2f" ',
            'fill="%s" stroke="#777777" ',
            'stroke-width="0.5" rx="2"/>',
            '<text x="%.2f" y="%.2f" ',
            'text-anchor="middle" ',
            'font-size="12">%.1f</text>'
          ),
          x - 21,
          bar_y,
          bar_height,
          colors[i],
          x,
          bar_y - 5,
          values[i]
        )

      } else {

        bar <- sprintf(
          paste0(
            '<text x="%.2f" y="135" ',
            'text-anchor="middle" ',
            'font-size="11" ',
            'fill="#777777">No data</text>'
          ),
          x
        )
      }

      date_label <- sprintf(
        paste0(
          '<text x="%.2f" y="163" ',
          'text-anchor="middle" ',
          'font-size="11">%s</text>'
        ),
        x,
        dates[i]
      )

      paste0(bar, date_label)
    },
    character(1)
  )

  # Assemble the complete popup.
  paste0(
    '<div style="width:280px;max-width:100%;">',

    '<div style="font-size:15px;font-weight:bold;">',
    site_name,
    '</div>',

    '<div style="font-size:12px;color:#555555;">',
    'Daily average PM<sub>2.5</sub> (&micro;g/m&sup3;)',
    '</div>',

    '<svg xmlns="http://www.w3.org/2000/svg" ',
    'viewBox="0 0 ', chart_width, ' ',
    chart_height, '" ',
    'style="display:block;width:100%;height:auto;" ',
    'font-family="Arial,sans-serif">',

    paste0(grid_svg, collapse = ""),
    paste0(bar_svg, collapse = ""),

    '</svg>',

    '<div style="font-size:10px;color:#777777;">',
    'Observations available at report generation.',
    '</div>',

    '</div>'
  )
}