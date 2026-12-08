# monitoring_helpers.R
# Purpose: Process ambient air quality monitoring data
# and generate lightweight interactive map popups.
# Source: AirMonitor hourly PM2.5 observations.
# Current conditions are represented by NowCast AQI.
# Historical conditions are represented by local daily
# averages for the three completed days before issuance.
# Charts are embedded as inline SVG.

# 1. Monitoring data preparation ----

# Convert PM2.5 concentrations to AQI using the 2024 EPA breakpoints.
# Concentrations are in µg/m³; returned AQI values are unitless.
# Concentrations above the AQI 500 breakpoint are extrapolated.

pm25_to_aqi <- function(pm25) {

  breakpoints <- data.frame(
    conc_low  = c(0, 9.1, 35.5, 55.5, 125.5, 225.5),
    conc_high = c(9, 35.4, 55.4, 125.4, 225.4, 325.4),
    aqi_low   = c(0, 51, 101, 151, 201, 301),
    aqi_high  = c(50, 100, 150, 200, 300, 500)
  )

  aqi <- rep(NA_real_, length(pm25))
  valid <- is.finite(pm25)

  # Truncate concentrations to one decimal place.
  conc <- trunc(pmax(pm25[valid], 0) * 10) / 10

  # Identify the applicable breakpoint interval.
  idx <- findInterval(conc, breakpoints$conc_low)

  # Calculate AQI using linear interpolation.
  aqi[valid] <- floor(
    (breakpoints$aqi_high[idx] - breakpoints$aqi_low[idx]) /
      (breakpoints$conc_high[idx] - breakpoints$conc_low[idx]) *
      (conc - breakpoints$conc_low[idx]) +
      breakpoints$aqi_low[idx] + 0.5
  )

  return(aqi)
}

prepare_monitoring_data <- function(
    monitor,
    issued_at,
    min_hours = 18L,
    max_latency_hours = 4
) {

  # Use a common UTC reference for elapsed time calculations.
  issued_utc <- lubridate::with_tz(
    issued_at,
    tzone = "UTC"
  )

  # Exclude observations after the report issuance time.
  monitor$data <- monitor$data %>%
    dplyr::filter(datetime <= issued_utc)

  # Retain the metadata for all selected monitors.
  monitor_meta <- monitor$meta %>%
    dplyr::mutate(
      siteName = stringr::str_to_title(locationName)
    )

  ## 1.1 Current NowCast conditions ----

  current_status <- AirMonitor::monitor_getCurrentStatus(
    monitor,
    enddate = issued_utc,
    minHours = min_hours,
    dayBoundary = "clock"
  )

  current_status <- current_status %>%
    dplyr::select(
      deviceDeploymentID,
      last_validTime,
      last_validLocalTimestamp,
      last_PM2.5,
      last_nowcast
    )

  current_df <- monitor_meta %>%
    dplyr::left_join(
      current_status,
      by = "deviceDeploymentID"
    ) %>%
    dplyr::mutate(

      # Calculate actual elapsed time rather than rounded
      # hourly latency returned by monitor_getCurrentStatus().
      nowcast_age_hours = as.numeric(
        difftime(
          issued_utc,
          last_validTime,
          units = "hours"
        )
      ),

      nowcast_status = dplyr::case_when(
        !is.finite(last_nowcast) |
          !is.finite(nowcast_age_hours) ~ "no_data",
        nowcast_age_hours < 0 ~ "no_data",
        nowcast_age_hours > max_latency_hours ~ "stale",
        TRUE ~ "available"
      ),

      nowcast_aqi = pm25_to_aqi(last_nowcast),

      nowcast_aqi_col = AirMonitor::aqiCategories(
        nowcast_aqi,
        pollutant = "AQI",
        conversionArray = AirMonitor::US_AQI$colors_EPA
      ),

      nowcast_aqi_cat = AirMonitor::aqiCategories(
        nowcast_aqi,
        pollutant = "AQI",
        conversionArray = AirMonitor::US_AQI$names_eng
      ),

      # Keep stale and unavailable monitors on the map.
      aqi_col = dplyr::if_else(
        nowcast_status == "available",
        as.character(nowcast_aqi_col),
        "#999999"
      )

    )

  ## 1.2 Historical daily averages ----

  daily_df <- lapply(
    unique(monitor_meta$timezone),
    function(tz) {

      # Determine the previous three completed calendar
      # days in the monitor's local timezone.
      local_today <- as.Date(
        issued_utc,
        tz = tz
      )

      start_date <- local_today - 3L
      end_date <- local_today - 1L

      timezone_mon <- monitor %>%
        AirMonitor::monitor_filter(timezone == !!tz)

      daily_mon <- timezone_mon %>%
        AirMonitor::monitor_dailyStatistic(
          FUN = mean,
          na.rm = TRUE,
          minHours = min_hours,
          dayBoundary = "clock"
        )

      daily_values <- daily_mon$data %>%
        dplyr::mutate(
          datetime = as.Date(datetime, tz = tz)
        ) %>%
        dplyr::filter(
          datetime >= start_date,
          datetime <= end_date
        ) %>%
        tidyr::pivot_longer(
          cols = -datetime,
          names_to = "deviceDeploymentID",
          values_to = "pm_val"
        )

      # Count valid observations to distinguish missing
      # data from insufficient daily coverage.
      daily_counts <- timezone_mon$data %>%
        dplyr::mutate(
          datetime = as.Date(datetime, tz = tz)
        ) %>%
        dplyr::filter(
          datetime >= start_date,
          datetime <= end_date
        ) %>%
        tidyr::pivot_longer(
          cols = -datetime,
          names_to = "deviceDeploymentID",
          values_to = "hourly_pm"
        ) %>%
        dplyr::group_by(
          deviceDeploymentID,
          datetime
        ) %>%
        dplyr::summarise(
          valid_hours = sum(is.finite(hourly_pm)),
          .groups = "drop"
        )

      # Ensure all three dates are represented for every
      # selected monitor, including monitors without data.
      tidyr::expand_grid(
        deviceDeploymentID =
          timezone_mon$meta$deviceDeploymentID,
        datetime = seq.Date(
          start_date,
          end_date,
          by = "day"
        )
      ) %>%
        dplyr::left_join(
          daily_values,
          by = c("deviceDeploymentID", "datetime")
        ) %>%
        dplyr::left_join(
          daily_counts,
          by = c("deviceDeploymentID", "datetime")
        ) %>%
        dplyr::mutate(

          timezone = tz,

          valid_hours = dplyr::coalesce(
            valid_hours,
            0L
          ),

          daily_status = dplyr::case_when(
            valid_hours == 0 ~ "no_data",
            valid_hours < min_hours ~ "insufficient_data",
            !is.finite(pm_val) ~ "insufficient_data",
            TRUE ~ "available"
          ),

          pm_val = dplyr::if_else(
            daily_status == "available",
            pm_val,
            NA_real_
          ),

          daily_aqi = pm25_to_aqi(pm_val),

          aqi_col = AirMonitor::aqiCategories(
            daily_aqi,
            pollutant = "AQI",
            conversionArray = AirMonitor::US_AQI$colors_EPA
          )
        )
    }
  ) %>%
    dplyr::bind_rows()

  ## 1.3 Assemble monitoring results ----

  daily_df <- daily_df %>%
    dplyr::left_join(
      monitor_meta %>%
        dplyr::select(
          deviceDeploymentID,
          siteName
        ),
      by = "deviceDeploymentID"
    ) %>%
    dplyr::arrange(
      deviceDeploymentID,
      datetime
    )

  list(
    current = current_df,
    daily = daily_df,
    issued_at = issued_at
  )

}

# 2. Monitor popup generation ----

build_monitor_popup <- function(current_df, daily_df) {

  site_name <- htmltools::htmlEscape(
    current_df$siteName[1]
  )

  ## 2.1 Current NowCast summary ----

  nowcast_status <- current_df$nowcast_status[1]

  if (nowcast_status %in% c("available", "stale")) {

    observation_time <- format(
      current_df$last_validTime[1],
      format = "%b %d, %I:%M %p %Z",
      tz = current_df$timezone[1]
    )

    nowcast_html <- paste0(
      '<div style="position:relative;',
      'padding-left:20px;margin:4px 0;">',

      '<span style="position:absolute;left:0;top:0;bottom:0;',
      'width:12px;box-sizing:border-box;',
      'border:1px solid #777777;border-radius:2px;',
      'background-color:',
      current_df$nowcast_aqi_col[1],
      ';"></span>',

      '<div style="font-size:18px;font-weight:bold;">',
      current_df$nowcast_aqi[1],
      ' &mdash; ',
      current_df$nowcast_aqi_cat[1],
      '</div>',

      '<div style="font-size:12px;">',
      'PM<sub>2.5</sub>: ',
      sprintf("%.1f", current_df$last_nowcast[1]),
      ' &micro;g/m&sup3;',
      '</div>',

      '<div style="font-size:11px;color:#555555;">',
      observation_time,
      '</div>',

      '</div>'
    )

    if (nowcast_status == "stale") {

      nowcast_html <- paste0(
        nowcast_html,
        '<div style="font-size:11px;color:#777777;">',
        'Stale observation &mdash; no recent NowCast',
        '</div>'
      )
    }

  } else {

    nowcast_html <- paste0(
      '<div style="position:relative;',
      'padding-left:20px;margin:4px 0;">',

      '<span style="position:absolute;left:0;top:0;bottom:0;',
      'width:12px;box-sizing:border-box;',
      'border:1px solid #777777;border-radius:2px;',
      'background-color:#999999;"></span>',

      '<div style="font-size:14px;font-weight:bold;">',
      'NowCast unavailable',
      '</div>',

      '<div style="font-size:11px;color:#777777;">',
      'No valid recent NowCast data',
      '</div>',

      '</div>'
    )
  }

  ## 2.2 Historical daily average chart ----

  daily_df <- daily_df %>%
    dplyr::arrange(datetime)

  dates <- format(daily_df$datetime, "%b %d")
  values <- daily_df$pm_val
  status <- daily_df$daily_status

  valid <- is.finite(values) & status == "available"

  colors <- as.character(daily_df$aqi_col)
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

      } else if (status[i] == "insufficient_data") {

        bar <- sprintf(
          paste0(
            '<text x="%.2f" y="122" ',
            'text-anchor="middle" ',
            'font-size="10" fill="#777777">',
            'Insufficient</text>',
            '<text x="%.2f" y="135" ',
            'text-anchor="middle" ',
            'font-size="10" fill="#777777">',
            'data</text>'
          ),
          x, x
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

  ## 2.3 Assemble monitoring popup ----

  paste0(
    '<div class="monitor-popup" style="width:280px;max-width:100%;">',

    '<div style="font-size:15px;font-weight:bold;">',
    site_name,
    '</div>',

    '<div style="font-size:12px;color:#555555;',
    'margin-top:6px;">',
    'Latest NowCast',
    '</div>',

    nowcast_html,

    '<div style="border-top:1px solid #dddddd;',
    'margin:8px 0;padding-top:8px;">',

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

    '</div>',

    '<div style="font-size:10px;color:#777777;">',
    'Observations available at report generation.',
    '</div>',

    '</div>'
  )
}

# 3. Responsive monitoring popup behavior ----

add_monitor_popup_behavior <- function(map_widget) {

  map_widget %>%
    htmlwidgets::onRender("
      function(el, x) {
        var map = this;
        var hiddenControls = [];
        var activePopup = null;
        var resizeTimer = null;
        var narrowWidth = 720;

        // Apply mobile-specific monitoring popup styles.
        var popupStyles = document.createElement('style');

        popupStyles.textContent = `
          @media (max-width: 767px) {
            .leaflet-popup-content .monitor-popup {
              width: 238px !important;
            }

            .leaflet-popup:has(.monitor-popup)
            .leaflet-popup-close-button {
              width: 32px !important;
              height: 32px !important;
              font-size: 26px !important;
              line-height: 32px !important;
            }

            .leaflet-popup:has(.monitor-popup)
            .leaflet-popup-content {
              margin-right: 32px;
            }
          }
        `;

        el.appendChild(popupStyles);

        // Restore controls to their previous visibility.
        function restoreControls() {
          hiddenControls.forEach(function(item) {
            item.control.style.visibility = item.visibility;
          });

          hiddenControls = [];
        }

        // Adjust control visibility based on current map width.
        function updateControls() {
          if (el.clientWidth < narrowWidth) {
            if (hiddenControls.length === 0) {
              var controls = el.querySelectorAll(
                '.leaflet-bottom.leaflet-left .leaflet-control, ' +
                '.leaflet-control-layers, ' +
                '.leaflet-control.legend, ' +
                '.hourly-slider-control'
              );

              controls.forEach(function(control) {
                hiddenControls.push({
                  control: control,
                  visibility: control.style.visibility
                });

                control.style.visibility = 'hidden';
              });
            }
          } else {
            restoreControls();
          }
        }

        // Center the active monitoring popup.
        function centerPopup(animate) {
          if (!activePopup) return;

          var content = activePopup.getElement();
          if (!content) return;

          var popupRect = content.getBoundingClientRect();
          var mapRect = el.getBoundingClientRect();

          var offsetX =
            popupRect.left + popupRect.width / 2 -
            mapRect.left - mapRect.width / 2;

          var offsetY =
            popupRect.top + popupRect.height / 2 -
            mapRect.top - mapRect.height / 2;

          map.panBy([offsetX, offsetY], {
            animate: animate,
            duration: 0.35
          });
        }

        // Handle newly opened monitoring popups.
        map.on('popupopen', function(e) {
          restoreControls();
          activePopup = null;

          var content = e.popup.getElement();

          if (!content || !content.querySelector('.monitor-popup')) {
            return;
          }

          activePopup = e.popup;

          updateControls();
          centerPopup(true);
        });

        // Respond to changes in map dimensions.
        map.on('resize', function() {
          if (!activePopup) return;

          updateControls();

          clearTimeout(resizeTimer);

          resizeTimer = setTimeout(function() {
            centerPopup(false);
          }, 150);
        });

        // Restore controls when the popup closes.
        map.on('popupclose', function() {
          clearTimeout(resizeTimer);
          activePopup = null;
          restoreControls();
        });
      }
    ")
}
