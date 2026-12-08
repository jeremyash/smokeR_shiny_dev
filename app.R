# LIBRARIES ----------------------------------------------

require(shiny)
require(tidyverse)
require(rmarkdown)
require(knitr)
require(terra)
require(viridis)
require(RCurl)
require(rjson)
require(lubridate)
require(googlesheets4)
library(gh)
library(base64enc)
library(fs)
require(digest)
require(shinyjs)
require(here)


# LOAD DATA ----------------------------------------------

# source helper functions
source("R/constants.R")

source("R/helpers.R")
source("R/ui_helpers.R")
source("R/validation_helpers.R")

source("R/filename_helpers.R")
source("R/github_helpers.R")
source("R/log_helpers.R")
source("R/pb_helpers.R")

LOG_SHEET_URL <- get_log_sheet_url()


nfs_raw <- readRDS(
  here::here("data", "usfs_unit_list.RDS")
)

if (!all(c("region", "forests") %in% names(nfs_raw))) {
  stop("usfs_unit_list.RDS must contain columns named 'region' and 'forests'.")
}

nfs <- data.frame(
  region = as.character(nfs_raw[["region"]]),
  forests = as.character(nfs_raw[["forests"]]),
  stringsAsFactors = FALSE
)

nfs <- nfs[
  !is.na(nfs$region) &
    !is.na(nfs$forests) &
    nzchar(nfs$region) &
    nzchar(nfs$forests),
  ,
  drop = FALSE
]

# Region 8 forests for standalone PB Piedmont map tab
r8_forests <- sort(unique(nfs$forests[nfs$region == "08"]))


# author contact info
aq_contact <- tibble(name = c("Jeremy Ash", "Melanie Pitrolo", "Gisele Majidi-Weese", "Jacob Deal", "Alexia Prosperi"),
                     
                     email = c("jeremy.ash@usda.gov", "melanie.pitrolo@usda.gov", "ghazal.majidi-weese@usda.gov", "jacob.deal@usda.gov", "alexia.prosperi@usda.gov"),
                     phone = c("828-244-4751", "470-882-9854", "828-337-2323", "202-494-5127", NA)) %>% 
  arrange(name)



# USER INTERFACE ----------------------------------------------

ui <- fluidPage(
  shinyjs::useShinyjs(),
  
  tags$title("Prescribed Fire Smoke Report"),
  
  # UI: Browser metadata and app styling --------------------
  tags$head(
    
    tags$link(
      rel = "stylesheet",
      type = "text/css",
      href = "app.css?v=3"
    ),
    
    tags$link(
      rel = "icon",
      type = "image/png",
      sizes = "512x512",
      href = "favicon_512x512_rounded.png?v=120"
    ),
    
    tags$link(
      rel = "shortcut icon",
      type = "image/png",
      href = "favicon_512x512_rounded.png?v=120"
    ),
    
    tags$meta(
      name = "theme-color",
      content = "#032B5B"
    ),
    
    tags$script(HTML("
  document.addEventListener('click', async function(event) {

    const button = event.target.closest('#copy_smoke_email');
    if (!button) return;

    const editor = document.getElementById('email_body_editor');
    if (!editor) return;

    const html = editor.innerHTML;
    const text = editor.innerText;

    try {
      const clipboardItem = new ClipboardItem({
        'text/html': new Blob([html], {
          type: 'text/html'
        }),
        'text/plain': new Blob([text], {
          type: 'text/plain'
        })
      });

      await navigator.clipboard.write([clipboardItem]);

      Shiny.setInputValue(
        'email_copy_status',
        'success',
        {priority: 'event'}
      );

    } catch (error) {

      console.error('Email copy failed:', error);

      Shiny.setInputValue(
        'email_copy_status',
        'error',
        {priority: 'event'}
      );
    }
  });
"))
  ),
  
  # UI: App title banner ------------------------------------
  tags$div(
    class = "app-title-banner",
    tags$img(src = "favicon_512x512_rounded.png", alt = "Smoke Report Icon"),
    tags$div(
      class = "app-title-text",
      tags$div(class = "app-title-main", "Prescribed Fire Smoke Report Generator"),
      tags$div(class = "app-title-sub", "BlueSky Playground, PB Piedmont and Air Quality Information")
    )
  ),
  
  # UI: Main two-column layout ------------------------------
  fluidRow(
    class = "app-layout-row",
    
    # UI: Tool panel -----------------------------------------
    column(
      width = 5,
      tags$div(
        class = "sidebar-card app-scroll-sidebar",
        
        tabsetPanel(
          id = "tool_tab",
          
          # UI: Smoke Report tab ------------------------------------
          tabPanel(
            "Smoke Report",
            
            tags$div(class = "app-section-title", "Burn information"),
            selectInput(
              "REGION",
              "USFS Region",
              choices = REGION_CHOICES,
              selected = ""
            ),
            uiOutput("FOREST"),
            textInput("BURN_NAME", "Name of burn unit"),
            
            uiOutput("REGION_08_OPTIONS"),
            uiOutput("PB_HOURLY_UPLOAD"),
            
            tags$div(class = "app-section-title", "Model output"),
            textInput("RUN_ID", "Run ID from BlueSky Playground Dispersion Results page"),
            selectInput(
              "HOURLY_MAP_SELECT",
              "Include hourly smoke map?",
              choices = YES_NO_CHOICES
            ),
            
            tags$div(class = "app-section-title", "Contact information"),
            selectizeInput(
              "AUTHOR",
              "Your name",
              choices = c("Type your name or select from the list" = "", aq_contact$name),
              selected = "",
              options = list(
                create = TRUE,
                placeholder = "Type your name or select from the list"
              )
            ),
            textInput("EMAIL", "Your email (optional)"),
            textInput("PHONE", "Your phone number (optional)"),
            
            # UI: Report generation and downloads ----
            tags$div(class = "app-section-title", "Generate report"),
            uiOutput("report_required_msg"),
            
            tags$div(
              class = "report-action-buttons",
              
              actionButton(
                "generate_report",
                "Generate Smoke Report",
                class = "btn-primary"
              ),
              
              downloadButton(
                "kmz",
                "Download Google Earth File"
              )
            )
          ),
          
          # UI: PB Piedmont Map tab ---------------------------------
          tabPanel(
            "PB Piedmont Map",
            
            tags$div(class = "app-section-title", "PB Piedmont map information"),
            selectizeInput(
              "PB_ONLY_FOREST",
              "Forest:",
              choices = c("Select a Region 8 forest" = "", r8_forests),
              selected = "",
              options = list(
                placeholder = "Select a Region 8 forest"
              )
            ),
            textInput("PB_ONLY_BURN_NAME", "Burn unit name"),
            
            tags$div(class = "app-section-title", "Burn location"),
            numericInput("PB_ONLY_LAT", "Latitude", value = NA, min = -90, max = 90, step = 0.0001),
            numericInput("PB_ONLY_LON", "Longitude", value = NA, min = -180, max = 180, step = 0.0001),
            
            tags$div(class = "app-section-title", "PB Piedmont output"),
            fileInput(
              "PB_ONLY_HOURLY_ZIP",
              "Upload PB Piedmont hourly_output.zip",
              accept = c(".zip", "application/zip", "application/x-zip-compressed")
            ),
            actionButton("create_pb_only_map", "Create PB Piedmont Map", class = "btn-primary")
          )
        )
      )
    ),
    
    # UI: Status and links panel ------------------------------
    column(
      width = 7,
      tags$div(
        class = "main-card app-fixed-main",
        
        tags$div(
          class = "selected-summary",
          h2(textOutput('selected_unit')),
          h2(textOutput('selected_burn'))
        ),
        
        uiOutput("report_link_ui"),
        uiOutput("pb_only_link_ui"),
        
        tags$div(
          class = "app-help-box",
          p('Use the Smoke Report tab to create a full HTML smoke report using BlueSky Playground output,  optional PB Piedmont mapping and ambient air quality monitoring data. Use the PB Piedmont Map tab to create only the standalone PB Piedmont map from an hourly_output.zip file.'),
          p('Questions or comments can be sent to:',
            a('jeremy.ash@usda.gov',
              href = 'mailto:jeremy.ash@usda.gov',
              target = '_blank')
          )
        )
      )
    )
  )
)
# SERVER --------------------------------------------------

server <- function(input, output, session) {
  
  # SERVER: Shared reactive state ---------------------------
  report_link <- reactiveVal(NULL)
  pb_only_map_link <- reactiveVal(NULL)
  email_report_data <- reactiveVal(NULL)
  
  # SERVER: Required input validation -----------------------
  
  observe({
    if (is_report_ready(input)) {
      shinyjs::enable("generate_report")
      shinyjs::enable("kmz")
    } else {
      shinyjs::disable("generate_report")
      shinyjs::disable("kmz")
    }
  })
  
  observe({
    missing_ids <- c()
    
    if (!nzchar(input$REGION %||% "")) missing_ids <- c(missing_ids, "REGION")
    if (!nzchar(input$FOREST %||% "")) missing_ids <- c(missing_ids, "FOREST")
    if (!nzchar(input$BURN_NAME %||% "")) missing_ids <- c(missing_ids, "BURN_NAME")
    if (!nzchar(input$RUN_ID %||% "")) missing_ids <- c(missing_ids, "RUN_ID")
    
    all_ids <- c("REGION", "FOREST", "BURN_NAME", "RUN_ID")
    
    shinyjs::runjs(sprintf(
      "
    const allIds = %s;
    const missingIds = %s;

    allIds.forEach(function(id) {
      $('[id=\"' + id + '\"].shiny-bound-input')
        .closest('.form-group')
        .removeClass('required-missing');
    });

    missingIds.forEach(function(id) {
      $('[id=\"' + id + '\"].shiny-bound-input')
        .closest('.form-group')
        .addClass('required-missing');
    });
    ",
      jsonlite::toJSON(all_ids, auto_unbox = TRUE),
      jsonlite::toJSON(missing_ids, auto_unbox = TRUE)
    ))
  })
  
  output$report_required_msg <- renderUI({
    report_required_message_ui(input)
  })
  
  # SERVER: Reset links when inputs change ------------------
  observeEvent(
    list(
      input$REGION,
      input$FOREST,
      input$BURN_NAME,
      input$RUN_ID,
      input$HOURLY_MAP_SELECT,
      input$AUTHOR,
      input$EMAIL,
      input$PHONE,
      input$FORECAST_AQI_SELECT,
      input$SUPERFOG_SCREEN_SELECT,
      input$PB_HOURLY_ZIP
    ),
    {
      report_link(NULL)
      email_report_data(NULL)
    },
    ignoreInit = TRUE
  )
  
  observeEvent(
    list(
      input$PB_ONLY_FOREST,
      input$PB_ONLY_BURN_NAME,
      input$PB_ONLY_LAT,
      input$PB_ONLY_LON,
      input$PB_ONLY_HOURLY_ZIP
    ),
    {
      pb_only_map_link(NULL)
    },
    ignoreInit = TRUE
  )
  
  
  # SERVER: Forest selector ---------------------------------
  output$FOREST <- renderUI({
    build_forest_selector_ui(
      region = input$REGION,
      nfs = nfs
    )
  })
  
  
  # SERVER: Selected summary outputs ------------------------
  output$selected_unit <- renderText({
    req(input$FOREST)
    input$FOREST
  })
  
  # render text for burn name
  output$selected_burn <- renderText({
    req(input$BURN_NAME)
    input$BURN_NAME
  })
  
  # render text for run id
  output$run_id <- renderText({
    paste(input$RUN_ID)
  })
  
  # SERVER: Author contact autofill -------------------------
  observeEvent(input$AUTHOR, {
    if (is.null(input$AUTHOR) || input$AUTHOR == "") {
      updateTextInput(session, "EMAIL", value = "")
      updateTextInput(session, "PHONE", value = "")
      return()
    }
    
    matched_contact <- aq_contact %>%
      filter(str_to_lower(name) == str_to_lower(input$AUTHOR))
    
    if (nrow(matched_contact) == 1) {
      updateTextInput(session, "EMAIL", value = matched_contact$email[1])
      updateTextInput(session, "PHONE", value = matched_contact$phone[1])
    } else {
      updateTextInput(session, "EMAIL", value = "")
      updateTextInput(session, "PHONE", value = "")
    }
  }, ignoreInit = FALSE)
  
  
  # SERVER: Download filenames ------------------------------
  report_metadata <- reactive({
    req(input$RUN_ID, input$BURN_NAME)
    
    burn_meta <- get_burn_meta_from_run(input$RUN_ID)
    
    issued_at <- get_burn_issued_time(
      lat = burn_meta$lat,
      lon = burn_meta$lon
    )
    
    list(
      burn_meta = burn_meta,
      issued_at = issued_at,
      report_filename = make_report_filename(
        burn_name = input$BURN_NAME,
        date = burn_meta$burn_date,
        issued_time = issued_at
      ),
      kmz_filename = make_kmz_filename(
        burn_name = input$BURN_NAME,
        date = burn_meta$burn_date,
        issued_time = issued_at
      )
    )
  })
  
  # SERVER: Region 8 conditional inputs ---------------------
  output$REGION_08_OPTIONS <- renderUI({
    build_region_08_options_ui(input)
  })
  
  # Optional PB Piedmont hourly output upload. This is intentionally separate
  # from REGION_08_OPTIONS so it can appear/disappear without recreating the
  # superfog selectInput and resetting it back to "No".
  output$PB_HOURLY_UPLOAD <- renderUI({
    build_pb_hourly_upload_ui(input)
  })
  
  
  # SERVER: Standalone PB Piedmont map workflow -------------
  observeEvent(input$create_pb_only_map, {
    req(input$PB_ONLY_FOREST)
    req(input$PB_ONLY_BURN_NAME)
    req(input$PB_ONLY_LAT)
    req(input$PB_ONLY_LON)
    req(input$PB_ONLY_HOURLY_ZIP)
    
    pb_only_map_link(NULL)
    
    issued_at <- get_burn_issued_time(
      lat = input$PB_ONLY_LAT,
      lon = input$PB_ONLY_LON
    )
    
    withProgress(message = "Creating PB Piedmont map...", value = 0, {
      
      incProgress(0.15, detail = "Preparing PB Piedmont map parameters")
      
      pb_result <- create_pb_piedmont_map(
        burn_name = input$PB_ONLY_BURN_NAME,
        forest = input$PB_ONLY_FOREST,
        run_id = NA,
        pb_zip_datapath = input$PB_ONLY_HOURLY_ZIP$datapath,
        pb_zip_name = input$PB_ONLY_HOURLY_ZIP$name,
        burn_lat = input$PB_ONLY_LAT,
        burn_lon = input$PB_ONLY_LON,
        issued_at = issued_at
      )
      
      pb_url <- pb_result$url
      
      pb_only_map_link(pb_url)
      
      safe_append_smoke_app_log(
        sheet_url = LOG_SHEET_URL,
        report_type = "Standalone PB Piedmont Map",
        region = "08",
        forest = input$PB_ONLY_FOREST,
        burn_name = input$PB_ONLY_BURN_NAME,
        burn_date = as.Date(issued_at),
        date_issued = as.Date(issued_at),
        lat = input$PB_ONLY_LAT,
        lon = input$PB_ONLY_LON,
        pb_map_url = pb_url,
        context = "Standalone PB Piedmont log"
      )
      
      
      incProgress(0.05, detail = "PB Piedmont map ready")
    })
  })
  
  # SERVER: Smoke report workflow ----
  observeEvent(input$generate_report, {
    
    req(is_report_ready(input))
    
    withProgress(message = "Generating smoke report...", value = 0, {
        
        incProgress(0.10, detail = "Preparing report parameters")
        
        meta <- report_metadata()
        
        burn_meta <- meta$burn_meta

        # Establish a fresh issuance timestamp for each report.
        issued_at <- get_burn_issued_time(
          lat = burn_meta$lat,
          lon = burn_meta$lon
        )

        report_filename <- make_report_filename(
          burn_name = input$BURN_NAME,
          date = burn_meta$burn_date,
          issued_time = issued_at
        )
        
        rendered_file <- file.path(tempdir(), report_filename)
        
        log_row_file <- file.path(
          tempdir(),
          paste0(tools::file_path_sans_ext(report_filename), "_log_row.rds")
        )
        
        params_ls <- list(
          BURN_NAME = input$BURN_NAME,
          FOREST = input$FOREST,
          REGION = input$REGION,
          AUTHOR = {
            x <- input$AUTHOR %||% ""
            if (is.na(x)) "" else trimws(x)
          },
          EMAIL = {
            x <- input$EMAIL %||% ""
            if (is.na(x)) "" else trimws(x)
          },
          PHONE = {
            x <- input$PHONE %||% ""
            if (is.na(x)) "" else trimws(x)
          },
          RUN_ID = input$RUN_ID,
          ISSUED_AT = issued_at,
          HOURLY_MAP_SELECT = input$HOURLY_MAP_SELECT,
          FORECAST_AQI_SELECT = if (input$REGION == "08") input$FORECAST_AQI_SELECT else NULL,
          SUPERFOG_SCREEN_SELECT = if (input$REGION == "08") input$SUPERFOG_SCREEN_SELECT else NULL,
          LOG_SHEET_URL = get_log_sheet_url(),
          REPORT_URL = NULL,
          PB_MAP_URL = NULL,
          LOG_ROW_FILE = log_row_file
        )
        
        # 1. Prepare Cloudflare R2 report URL ----
        
        report_url <- paste0(
          sub("/+$", "", Sys.getenv("R2_PROD_PUBLIC_URL")),
          "/sr/",
          report_filename
        )
        
        params_ls$REPORT_URL <- report_url
        
        # If a PB Piedmont hourly ZIP was uploaded, render it as a separate
        # standalone HTML file and upload that heavier map to its own GitHub Pages directory.
        pb_map_url <- NULL
        pb_zip_available <- (
          input$REGION == "08" &&
            !is.null(input$SUPERFOG_SCREEN_SELECT) &&
            input$SUPERFOG_SCREEN_SELECT == "Yes" &&
            !is.null(input$PB_HOURLY_ZIP) &&
            !is.null(input$PB_HOURLY_ZIP$datapath) &&
            file.exists(input$PB_HOURLY_ZIP$datapath)
        )
        
        if (pb_zip_available) {
          incProgress(0.08, detail = "Rendering and uploading PB Piedmont map")
          
          
          pb_map_url <- tryCatch({
            pb_result <- create_pb_piedmont_map(
              burn_name = input$BURN_NAME,
              forest = input$FOREST,
              run_id = input$RUN_ID,
              pb_zip_datapath = input$PB_HOURLY_ZIP$datapath,
              pb_zip_name = input$PB_HOURLY_ZIP$name,
              burn_lat = burn_meta$lat,
              burn_lon = burn_meta$lon,
              issued_at = issued_at
            )
            
            pb_result$url
          }, error = function(e) {
            message("PB Piedmont map render/upload failed: ", conditionMessage(e))
            NULL
          })
          
        }
        
        params_ls$PB_MAP_URL <- pb_map_url
        
        incProgress(0.15, detail = "Loading burn information and BlueSky results")
        
        incProgress(0.15, detail = "Preparing air quality and monitoring data")
        
        incProgress(0.10, detail = "Building dispersion map layers")
        
        incProgress(0.30, detail = "Rendering full report (maps and analysis)")
        
        rmarkdown::render(
          input = here::here(
            "templates",
            "smoke_template_shiny_dev_external_pb_map.Rmd"
          ),
          output_file = rendered_file,
          params = params_ls,
          envir = new.env(parent = globalenv())
        )
        
        # 1. Publish smoke report to Cloudflare R2 ----
        
        incProgress(0.10, detail = "Publishing smoke report to Cloudflare R2")
        
        report_link(NULL)
        
        r2_success <- tryCatch({
          
          # Upload rendered HTML to R2
          r2_report_url <- upload_report_to_r2(
            local_file = rendered_file,
            report_filename = report_filename,
            folder = "sr"
          )
          
          message("R2 report uploaded: ", r2_report_url)
          
          # Verify that the report is publicly accessible
          response <- httr::GET(
            r2_report_url,
            httr::timeout(30)
          )
          
          status <- httr::status_code(response)
          
          if (status != 200L) {
            stop("R2 public URL returned HTTP ", status)
          }
          
          message("R2 public URL verified (HTTP 200): ", r2_report_url)
          
          # Display the link only after verification
          report_url <- r2_report_url
          report_link(report_url)
          
          # Save completed report details for optional email generation
          email_report_data(list(
            burn_name = params_ls$BURN_NAME,
            author = params_ls$AUTHOR,
            region = params_ls$REGION,
            superfog = params_ls$SUPERFOG_SCREEN_SELECT,
            report_url = report_url,
            pb_map_url = pb_map_url
          ))
          
          
          # 2. Publish report metadata to R2 ----
          # Purpose: Make newly published reports searchable in the R2 archive.
          
          tryCatch({
            
            issued_label <- paste0(
              format(issued_at, "%Y-%m-%d %H:%M"),
              " ",
              format(issued_at, "%Z")
            )
            
            report_metadata_json <- list(
              product = "Smoke Report",
              region = sprintf("R%02d", as.integer(input$REGION)),
              forest = input$FOREST,
              burnName = input$BURN_NAME,
              burnDate = format(as.Date(burn_meta$burn_date), "%Y-%m-%d"),
              issued = format(issued_at, "%Y-%m-%dT%H:%M:%S"),
              issuedLabel = issued_label,
              issuedUtc = format(
                lubridate::with_tz(issued_at, "UTC"),
                "%Y-%m-%dT%H:%M:%SZ",
                tz = "UTC"
              ),
              url = paste0("sr/", report_filename)
            )
            
            metadata_key <- upload_report_metadata_to_r2(
              metadata = report_metadata_json,
              report_filename = report_filename,
              folder = "sr"
            )
            
            message("Report archive metadata published: ", metadata_key)
            
          }, error = function(e) {
            
            message(
              "Report published successfully, but archive metadata failed: ",
              conditionMessage(e)
            )
            
          })
          
          # 2. Log published report to Google Sheets ----
          
          tryCatch({
            
            if (!file.exists(log_row_file)) {
              stop("Smoke report log row file was not created: ", log_row_file)
            }
            
            log_row <- readRDS(log_row_file)
            
            safe_append_smoke_app_log(
              sheet_url = LOG_SHEET_URL,
              report_type = log_row$report_type,
              region = log_row$region,
              forest = log_row$forest,
              burn_name = log_row$burn_name,
              burn_date = log_row$burn_date,
              date_issued = log_row$date_issued,
              lat = log_row$lat,
              lon = log_row$lon,
              acreage = log_row$acreage,
              run_id = log_row$run_id,
              superfog_potential = log_row$superfog_potential,
              report_url = report_url,
              pb_map_url = log_row$pb_map_url,
              context = "Smoke report log"
            )
            
          }, error = function(e) {
            
            message("Smoke report log failed: ", conditionMessage(e))
            
          })
          
          TRUE
          
        }, error = function(e) {
          
          message("R2 report publishing failed: ", conditionMessage(e))
          report_link(NULL)
          email_report_data(NULL)
          
          FALSE
          
        })
        
        # 3. Complete report generation ----
        
        incProgress(0.10, detail = "Report generation complete")
        
        if (!r2_success) {
          showNotification(
            "The report was generated, but publishing to R2 failed.",
            type = "error",
            duration = NULL
          )
        }
      })
    }
  )
  
  
  # SERVER: Report link and optional email button ----
  output$report_link_ui <- renderUI({
    
    report_url <- report_link()
    
    # Preserve the existing behavior when no report is available.
    if (is.null(report_url)) {
      return(build_report_link_ui(NULL))
    }
    
    # Only display the email button for authors in the contact directory.
    email_data <- email_report_data()
    
    show_email <- !is.null(email_data) &&
      email_data$author %in% aq_contact$name &&
      identical(email_data$report_url, report_url)
    
    tags$div(
      style = "display: flex; align-items: center; gap: 10px; flex-wrap: wrap;",
      
      build_report_link_ui(report_url),
      
      if (show_email) {
        actionButton(
          inputId = "prepare_email",
          label = NULL,
          icon = icon("envelope", style = "font-size: 1.5em;"),
          class = "btn-sm",
          title = "Prepare email",
          `aria-label` = "Prepare email"
        )
      }
    )
  })
  
  ### link to standalone PB Piedmont map on GitHub Pages
  output$pb_only_link_ui <- renderUI({
    build_pb_link_ui(pb_only_map_link())
  })
  
  
  # SERVER: Email preview modal ----
  
  observeEvent(input$prepare_email, {
    
    email_data <- email_report_data()
    
    req(email_data)
    req(email_data$author %in% aq_contact$name)
    req(identical(email_data$report_url, report_link()))
    
    email <- build_smoke_email_html(email_data)
    
    showModal(
      modalDialog(
        title = "Smoke Modeling Email",
        
        textInput(
          inputId = "email_subject",
          label = "Subject",
          value = email$subject,
          width = "100%"
        ),
        
        tags$label(
          `for` = "email_body_editor",
          "Email"
        ),
        
        tags$div(
          id = "email_body_editor",
          contenteditable = "true",
          role = "textbox",
          `aria-multiline` = "true",
          `aria-label` = "Email body",
          style = paste(
            "border: 1px solid #ccc;",
            "border-radius: 4px;",
            "padding: 12px;",
            "min-height: 300px;",
            "max-height: 55vh;",
            "overflow-y: auto;",
            "background: white;",
            "color: #222;",
            "outline-offset: 2px;"
          ),
          HTML(email$body_html)
        ),
        
        tags$p(
          style = "margin-top: 8px; color: #666; font-size: 12px;",
          "You can edit the email directly before copying it to Outlook."
        ),
        
        footer = tagList(
          actionButton(
            inputId = "copy_smoke_email",
            label = "Copy Email",
            icon = icon("copy"),
            class = "btn-primary"
          ),
          modalButton("Close")
        ),
        
        size = "l",
        easyClose = TRUE
      )
    )
  })
  
  
  # SERVER: Email clipboard feedback ----
  
  observeEvent(input$email_copy_status, {
    
    if (identical(input$email_copy_status, "success")) {
      showNotification(
        "Email copied. Paste into Outlook using Ctrl+V.",
        type = "message",
        duration = 5
      )
    } else {
      showNotification(
        "Unable to copy email. Check browser clipboard permissions.",
        type = "error",
        duration = 8
      )
    }
  })
  
  # SERVER: Google Earth KMZ workflow -----------------------
  output$kmz <- downloadHandler(
    filename = function() {
      report_metadata()$kmz_filename
    },
    
    content = function(file) {
      
      run_id <- input$RUN_ID
      
      message("KMZ download started for BlueSky run: ", run_id)
      
      tryCatch({
        
        server_links <- c(
          serv1_link = paste0(
            "https://playground-1.airfire.org/bluesky-web-output/",
            run_id, "-dispersion"
          ),
          serv2_link = paste0(
            "https://playground-2.airfire.org/bluesky-web-output/",
            run_id, "-dispersion"
          )
        )
        
        ## Retrieve valid BlueSky server metadata ----
        
        server_results <- lapply(names(server_links), function(server_name) {
          
          link <- server_links[[server_name]]
          json_url <- paste0(link, "/output.json")
          
          tryCatch({
            
            if (!RCurl::url.exists(json_url)) {
              return(NULL)
            }
            
            json_data <- rjson::fromJSON(file = json_url)
            end_time_raw <- json_data$runtime[["end"]]
            
            if (is.null(end_time_raw) ||
                length(end_time_raw) != 1 ||
                is.na(end_time_raw)) {
              stop("Missing or invalid runtime.end")
            }
            
            end_time <- lubridate::as_datetime(end_time_raw)
            
            if (length(end_time) != 1 || is.na(end_time)) {
              stop("Could not parse runtime.end")
            }
            
            data.frame(
              server = server_name,
              end_time = end_time
            )
            
          }, error = function(e) {
            
            message(
              "KMZ metadata unavailable on ",
              server_name, ": ", conditionMessage(e)
            )
            
            NULL
          })
        })
        
        server_results <- Filter(Negate(is.null), server_results)
        
        if (length(server_results) == 0) {
          stop("No BlueSky server returned valid runtime metadata")
        }
        
        ## Select most recent BlueSky output ----
        
        server_df <- dplyr::bind_rows(server_results)
        
        selected_server <- server_df$server[
          which.max(server_df$end_time)
        ]
        
        message("KMZ selected BlueSky server: ", selected_server)
        
        ## Download Google Earth KMZ ----
        
        kmz_url <- paste0(
          server_links[[selected_server]],
          "/output/smoke_dispersion.kmz"
        )
        
        curl::curl_download(
          kmz_url,
          destfile = file
        )
        
        file_size <- file.info(file)$size
        
        if (is.na(file_size) || file_size == 0) {
          stop("Downloaded KMZ is empty or missing")
        }
        
        message("KMZ downloaded successfully: ", file_size, " bytes")
        
      }, error = function(e) {
        
        message("KMZ download failed: ", conditionMessage(e))
        stop(e)
      })
    },
    
    contentType = "application/vnd.google-earth.kmz"
  )
  
  
}

# RUN APP -------------------------------------------------

shinyApp(ui=ui, server=server)