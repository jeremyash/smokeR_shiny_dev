# email_helpers.R
# Purpose: Prepare standard smoke modeling email content.
# Source: Approved RxSmoke email templates.
# Generates plain-text and formatted HTML email content
# for editing in Shiny and copying into Outlook.


# 1. Shared email content ----

smoke_email_report_header <- "Smoke Report with BlueSky Playground"
smoke_email_pb_header <- "PB Piedmont"

smoke_email_intro <- function(burn_name) {
  
  paste0(
    "The smoke modeling results for ", burn_name,
    ", based on the submitted parameters, are available below:"
  )
}

# 2. Shared PM2.5 explanation ----

smoke_email_pm_text <- function() {
  
  paste0(
    "I've also attached the Google Earth (KMZ) file for ",
    "viewing the BlueSky Playground smoke dispersion in ",
    "Google Earth.\n\n",
    "On the daily average map in the smoke outlook, ",
    "the lightest blue represents the lowest modeled ",
    "PM2.5 concentration category (1–9 µg/m³). ",
    "These low concentrations are included to help ",
    "illustrate the general direction and extent of ",
    "smoke transport. They are generally near background ",
    "levels and unlikely to be noticeable or represent ",
    "a significant air quality concern."
  )
}


# 3. Region 8 superfog statements ----

smoke_email_superfog_text <- function(superfog, pb_url = NULL) {
  
  if (identical(superfog, "Yes") &&
      !is.null(pb_url) && nzchar(pb_url)) {
    
    return(paste0(
      "Based on the weather parameters in your spot ",
      "forecast, I also ran PB Piedmont to evaluate ",
      "nighttime smoke dispersion and potential for ",
      "superfog formation. On the PB Piedmont map, ",
      "red points identify locations with elevated ",
      "superfog potential. These may be useful areas ",
      "and roadways to monitor for reduced visibility ",
      "during the overnight hours."
    ))
  }
  
  if (identical(superfog, "Yes")) {
    
    return(paste0(
      "Based on the weather parameters in your spot ",
      "forecast, the thresholds are met to evaluate ",
      "nighttime smoke dispersion and superfog formation. ",
      "I will review your updated spot forecast in the ",
      "morning and send PB Piedmont model results."
    ))
  }
  
  paste0(
    "Based on the weather parameters in your spot ",
    "forecast, conditions do not appear favorable ",
    "for superfog formation. However, if you would ",
    "like a PB Piedmont run to evaluate nighttime ",
    "smoke dispersion, please let me know."
  )
}


# 4. Assemble the email ----

build_smoke_email <- function(email_data) {
  
  stopifnot(
    !is.null(email_data$burn_name),
    !is.null(email_data$report_url)
  )
  
  region8 <- identical(email_data$region, "08")
  
  pb_url <- email_data$pb_map_url
  
  has_pb <- region8 &&
    identical(email_data$superfog, "Yes") &&
    !is.null(pb_url) &&
    length(pb_url) == 1L &&
    !is.na(pb_url) &&
    nzchar(pb_url)
  
  # Assemble the introduction and BlueSky Playground section.
  sections <- c(
    "Good morning,",
    smoke_email_intro(email_data$burn_name),
    smoke_email_report_header,
    smoke_email_pm_text()
  )
  
  # Include the PB Piedmont section for Region 8.
  if (region8) {
    
    sections <- c(
      sections,
      smoke_email_pb_header,
      smoke_email_superfog_text(
        superfog = email_data$superfog,
        pb_url = if (has_pb) pb_url else NULL
      )
    )
  }
  
  # Extract the selected author's first name.
  author_first_name <- stringr::word(
    email_data$author,
    1
  )

  # Add the closing statement and signature.
  sections <- c(
    sections,
    "Please let me know if you have any questions or need anything else.",
    author_first_name
  )
  
  list(
    subject = paste0(
      "Smoke Modeling Results – ",
      email_data$burn_name
    ),
    body = paste(sections, collapse = "\n\n")
  )
}


# 5. Build formatted HTML email ----

build_smoke_email_html <- function(email_data) {
  
  # Reuse the approved plain-text template.
  email <- build_smoke_email(email_data)
  
  # Escape text before introducing HTML markup.
  escape_html <- function(x) {
    x <- as.character(x)
    x <- gsub("&", "&amp;", x, fixed = TRUE)
    x <- gsub("<", "&lt;", x, fixed = TRUE)
    x <- gsub(">", "&gt;", x, fixed = TRUE)
    x <- gsub('"', "&quot;", x, fixed = TRUE)
    x
  }
  
  html <- escape_html(email$body)
  
  # Format PM2.5 with a true HTML subscript.
  html <- gsub(
    "PM2.5",
    "PM<sub>2.5</sub>",
    html,
    fixed = TRUE
  )
  
  # Construct a bold, blue, underlined hyperlink.
  make_link <- function(url, label) {
    paste0(
      '<a href="', escape_html(url),
      '" style="color:#0563C1;text-decoration:underline;',
      'font-weight:bold;">',
      '<strong>', escape_html(label), '</strong>',
      '</a>'
    )
  }
  
  report_url <- email_data$report_url
  pb_url <- email_data$pb_map_url
  
  region8 <- identical(email_data$region, "08")
  
  has_pb <- region8 &&
    identical(email_data$superfog, "Yes") &&
    !is.null(pb_url) &&
    length(pb_url) == 1L &&
    !is.na(pb_url) &&
    nzchar(pb_url)
  
  # Format the Smoke Report header as a hyperlink.
  html <- sub(
    paste0("\n\n", escape_html(smoke_email_report_header), "\n\n"),
    paste0(
      "\n\n",
      make_link(report_url, smoke_email_report_header),
      "\n\n"
    ),
    html,
    fixed = TRUE
  )
  
  # Format the PB Piedmont header for Region 8.
  if (region8) {
    
    # Link the header only when PB Piedmont results are available.
    pb_header <- if (has_pb) {
      make_link(pb_url, smoke_email_pb_header)
    } else {
      paste0(
        "<strong>",
        escape_html(smoke_email_pb_header),
        "</strong>"
      )
    }
    
    html <- sub(
      paste0("\n\n", escape_html(smoke_email_pb_header), "\n\n"),
      paste0("\n\n", pb_header, "\n\n"),
      html,
      fixed = TRUE
    )
  }
  
  # Preserve blank lines between email paragraphs.
  html <- gsub(
    "\n\n",
    "<br><br>",
    html,
    fixed = TRUE
  )
  
  # Preserve single line breaks.
  html <- gsub(
    "\n",
    "<br>",
    html,
    fixed = TRUE
  )
  
  # Apply consistent email styling.
  html <- paste0(
    '<div style="font-family:Arial,sans-serif;',
    'font-size:11pt;color:#222222;line-height:1.5;">',
    html,
    '</div>'
  )
  
  list(
    subject = email$subject,
    body_html = html
  )
}
