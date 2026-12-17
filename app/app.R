# ---- Packages ----
library(shinydashboard)
library(shiny)
library(readxl)
library(purrr)
library(dplyr)
library(stringr)
library(DT)
library(readr)
library(ggplot2)
library(plotly)

# =============================================================================
# DATA IMPORT
# =============================================================================

read_workbook <- function(path) {
  
  excel_sheets(path) |>
    set_names() |>
    map_df(
      ~ read_excel(
        path,
        sheet = .x,
        na = c("", "NA", "N/A", "-", "—", "r.err")
      ),
      .id = "sheet_name"
    )
}


MBS  <- read_workbook(file.path("data", "MBS_DRAFT.xlsx"))
VCUG <- read_workbook(file.path("data", "VCUG_DRAFT.xlsx"))
LGI  <- read_workbook(file.path("data", "LGI_DRAFT.xlsx"))
UGI  <- read_workbook(file.path("data", "UGI_DRAFT.xlsx"))

standardize_metadata <- function(df) {
  
  cols <- intersect(
    c(
      "Git Commit",
      "Procedure",
      "Disease State",
      "Disease",
      "Phantom"
    ),
    names(df)
  )
  
  df |>
    mutate(
      across(
        all_of(cols),
        as.character
      )
    )
}

UGI  <- standardize_metadata(UGI)
VCUG <- standardize_metadata(VCUG)
LGI  <- standardize_metadata(LGI)
MBS  <- standardize_metadata(MBS)


all <- bind_rows(
  UGI,
  VCUG,
  LGI,
  MBS
) |>
  mutate(
    KAP_ref = if_else(
      str_detect(
        str_to_upper(sheet_name),
        "KAP"
      ),
      "KAP",
      "Reference"
    ),
    
    sheet_disease = case_when(
      str_detect(
        str_to_lower(sheet_name),
        "abnormal"
      ) ~ "abnormal",
      
      str_detect(
        str_to_lower(sheet_name),
        "normal"
      ) ~ "normal",
      
      TRUE ~ NA_character_
    ),
    
    phantom_sex = case_when(
      str_detect(
        str_to_lower(Phantom),
        "^[0-9]{2}f"
      ) ~ "female",
      
      str_detect(
        str_to_lower(Phantom),
        "^[0-9]{2}m"
      ) ~ "male",
      
      TRUE ~ NA_character_
    ),
    
    phantom_age = case_when(
      substr(Phantom, 1, 2) == "00" ~ "newborn",
      substr(Phantom, 1, 2) == "01" ~ "1 year",
      substr(Phantom, 1, 2) == "05" ~ "5 years",
      substr(Phantom, 1, 2) == "10" ~ "10 years",
      substr(Phantom, 1, 2) == "15" ~ "15 years",
      TRUE ~ NA_character_
    )
  )


# =============================================================================
# PHANTOM IMAGE HELPERS
# =============================================================================

# Expected structure:
#
# www/
#   phantoms/
#     image_not_found.png
#     LGI/
#       Normal/
#         00F/
#         00M/
#         ...
#       Abnormal/
#         00F/
#         ...
#     MBS/
#     UGI/
#     VCUG/

# ---- Phantom image resource path ----

phantom_dir_fs <- normalizePath(
  file.path("www", "phantoms"),
  winslash = "/",
  mustWork = FALSE
)

if (!dir.exists(phantom_dir_fs)) {
  
  warning(
    "Phantom image directory not found: ",
    phantom_dir_fs
  )
  
} else {
  
  # Explicitly register the folder so image delivery does not depend
  # on the RStudio Viewer or the browser's interpretation of www paths.
  if ("phantoms" %in% names(shiny::resourcePaths())) {
    shiny::removeResourcePath("phantoms")
  }
  
  shiny::addResourcePath(
    prefix = "phantoms",
    directoryPath = phantom_dir_fs
  )
}

phantom_age_code <- function(age) {
  
  switch(
    as.character(age),
    
    "newborn"  = "00",
    "1 year"   = "01",
    "5 years"  = "05",
    "10 years" = "10",
    "15 years" = "15",
    
    NA_character_
  )
}


phantom_sex_code <- function(sex) {
  
  switch(
    tolower(as.character(sex)),
    
    "female" = "F",
    "male"   = "M",
    
    NA_character_
  )
}


phantom_disease_folder <- function(disease) {
  
  switch(
    tolower(as.character(disease)),
    
    "normal"   = "Normal",
    "abnormal" = "Abnormal",
    
    NA_character_
  )
}


encode_resource_path <- function(path) {
  
  path <- gsub(
    "\\\\",
    "/",
    path
  )
  
  path_parts <- strsplit(
    path,
    "/",
    fixed = TRUE
  )[[1]]
  
  paste(
    vapply(
      path_parts,
      URLencode,
      character(1),
      reserved = TRUE
    ),
    collapse = "/"
  )
}

find_phantom_image <- function(
    procedure,
    disease,
    age,
    sex,
    field_number
) {
  
  age_code <- phantom_age_code(age)
  sex_code <- phantom_sex_code(sex)
  disease_folder <- phantom_disease_folder(disease)
  
  field_number <- suppressWarnings(
    as.integer(field_number)
  )
  
  if (
    is.na(age_code) ||
    is.na(sex_code) ||
    is.na(disease_folder) ||
    is.na(field_number)
  ) {
    return(NULL)
  }
  
  procedure <- toupper(
    trimws(
      as.character(procedure)
    )
  )
  
  phantom_folder <- paste0(
    age_code,
    sex_code
  )
  
  selected_folder <- file.path(
    phantom_dir_fs,
    procedure,
    disease_folder,
    phantom_folder
  )
  
  if (!dir.exists(selected_folder)) {
    
    message(
      "Phantom folder not found: ",
      selected_folder
    )
    
    return(NULL)
  }
  
  available_files <- list.files(
    path = selected_folder,
    pattern = "\\.(png|jpg|jpeg|gif|webp)$",
    ignore.case = TRUE,
    full.names = FALSE
  )
  
  # Exclude reference images from the field-image candidates.
  available_files <- available_files[
    !grepl(
      "reference",
      available_files,
      ignore.case = TRUE
    )
  ]
  
  if (length(available_files) == 0) {
    
    message(
      "No phantom images found in: ",
      selected_folder
    )
    
    return(NULL)
  }
  
  # Remove the extension before matching.
  available_stems <- tools::file_path_sans_ext(
    basename(available_files)
  )
  
  # Match only the field indicator at the END of the filename.
  #
  # Examples matched for Field 1:
  #   VRCP_00F_VCUG_a_F1
  #   VRCP_00F_VCUG_a_F01
  #   VRCP_00F_VCUG_a_Field1
  #
  # Field 1 will not match F10, F11, F12, etc.
  field_pattern <- paste0(
    "(?:_|-)(?:F|Field)0*",
    field_number,
    "$"
  )
  
  match_index <- grep(
    pattern = field_pattern,
    x = available_stems,
    ignore.case = TRUE,
    perl = TRUE
  )
  
  if (length(match_index) == 0) {
    
    message(
      paste0(
        "No matching phantom image for ",
        procedure,
        " | ",
        disease,
        " | ",
        phantom_folder,
        " | Field ",
        field_number,
        ". Files in folder: ",
        paste(
          available_files,
          collapse = ", "
        )
      )
    )
    
    return(NULL)
  }
  
  matched_file <- available_files[
    match_index[1]
  ]
  
  relative_path <- file.path(
    procedure,
    disease_folder,
    phantom_folder,
    matched_file
  )
  
  relative_path <- gsub(
    "\\\\",
    "/",
    relative_path
  )
  
  message(
    "Matched Field ",
    field_number,
    " to: ",
    relative_path
  )
  
  relative_path
}

# =============================================================================
# UI STYLES
# =============================================================================

app_styles <- "

/* ============================================================
   GENERAL PAGE SPACING
   ============================================================ */

.content {
  padding: 2px 1px 1px 1px;
}

.content-wrapper,
.right-side {
  background-color: #ecf0f5;
}

.box {
  margin-bottom: 2px;
}

.box-header {
  padding: 8px 10px;
}

.box-header .box-title {
  font-size: 18px;
}

.box-body {
  padding: 4px 6px;
}

.main-header .logo {
  text-align: left !important;
}



/* ============================================================
   MAIN TWO-COLUMN LAYOUT
   ============================================================ */

.main-layout-row {
  display: flex;
  align-items: stretch;
  gap: 4px;                 /* subtle gray divider */
  width: 100%;
  min-height: calc(100vh - 65px);
  margin: 0;
  padding: 0;
}

.main-input-column {
  flex: 0 0 16.666667%;
  min-width: 0;
  display: flex;
  align-self: stretch;
  margin: 0;
  padding: 0;
}

.main-workspace-column {
  flex: 1 1 auto;
  min-width: 0;
  margin: 0;
  padding: 0;
}

/* Remove Bootstrap wrapper padding */

.main-input-column > .col-sm-12,
.main-workspace-column > .col-sm-12 {
  float: none !important;
  width: 100% !important;
  margin: 0 !important;
  padding: 0 !important;
}

/* Stretch Inputs box */

.main-input-column .box {
  flex: 1 1 auto;
  height: 100%;
  width: 100%;
  margin-bottom: 0;
}

/* Workspace boxes */

.main-workspace-column .box {
  width: 100%;
}

/* Mobile */

@media (max-width: 767px) {

  .main-layout-row {
    display: block;
    min-height: auto;
  }

  .main-input-column,
  .main-workspace-column {
    width: 100%;
    display: block;
  }

  .main-input-column .box {
    height: auto;
  }
}


/* ============================================================
   INPUT PANEL
   ============================================================ */

.form-group {
  margin-bottom: 10px;
}

.control-label {
  margin-bottom: 4px;
}

.radio {
  margin-top: 3px;
  margin-bottom: 3px;
}

.radio-inline {
  padding-top: 0;
  margin-bottom: 2px;
}

hr {
  margin-top: 10px;
  margin-bottom: 10px;
}

.selectize-control {
  margin-bottom: 0;
}

.irs {
  margin-bottom: 4px;
}




.calculate-button-top {
  text-align: right;
  padding-top: 0;
  margin: 0;
}

.calculate-button-top .btn {
  margin: 0;
}




/* ============================================================
   PHANTOM FIELD TILES
   ============================================================ */

.phantom-field-tile {
  padding: 3px 5px;
  text-align: center;
}

.field-title {
  font-weight: 600;
  text-align: center;
  margin-bottom: 4px;
  background: #f0f0f0;
  border-radius: 4px;
  padding: 3px 6px;
}

.phantom-img-wrap {
  width: 100%;
  height: 170px !important;
  min-height: 170px !important;
  max-height: 170px !important;
  display: flex;
  align-items: center;
  justify-content: center;
  border: 1px solid #ccc;
  border-radius: 4px;
  background: #fff;
  overflow: hidden;
}

.phantom-img-wrap > .phantom-img {
  display: block;
  width: auto !important;
  height: auto !important;
  max-width: 100% !important;
  max-height: 168px !important;
  object-fit: contain;
}

.phantom-label-box {
  border: 1px solid #ccc;
  border-radius: 4px;
  padding: 4px 6px;
  margin-top: 4px;
  background: #f9f9f9;
  font-size: 90%;
}


/* ============================================================
   FIELD EDIT CONTROLS
   ============================================================ */

.field-edit-controls {
  margin-top: 4px;
  font-size: 90%;
}

.field-edit-controls .form-group {
  margin-bottom: 2px;
}

.field-edit-controls .control-label {
  min-height: 0;
  height: auto;
  margin-bottom: 3px;
  font-size: 12px;
  line-height: 1.2;
}

.field-edit-controls .form-control {
  height: 34px;
  padding: 5px 8px;
}


/* ============================================================
   SUMMARY BOX
   ============================================================ */

.field-summary {
  font-size: 95%;
  line-height: 1.35;
  padding: 6px 8px;
  margin-top: 4px;
  margin-bottom: 0;
  background: #f7f7f7;
  border: 1px solid #ddd;
  border-radius: 4px;
}

.field-summary-row {
  display: flex;
  justify-content: space-between;
  align-items: center;
  width: 100%;
}

.field-summary-left {
  font-weight: 600;
}

.field-summary-right {
  text-align: right;
}

@media (max-width: 1000px) {

  .field-summary-row {
    flex-direction: column;
    align-items: flex-start;
  }

  .field-summary-right {
    text-align: left;
    margin-top: 4px;
  }

}


/* ============================================================
   TABLE AREA
   ============================================================ */

.nav-tabs {
  margin-bottom: 4px;
}

.nav-tabs > li > a {
  padding: 8px 14px;
}

.tab-content {
  padding-top: 2px;
}


.table-export-container {
  margin-top: 6px;
  text-align: right;
}

table.dataTable {
  margin-top: 0 !important;
}

/* ============================================================
  MAIN WORKSPACE TABS
============================================================ */

  .workspace-box {
    width: 100%;
    min-height: calc(100vh - 70px);
    margin-bottom: 0 !important;
  }

.workspace-tabs > .nav-tabs {
  margin-bottom: 8px;
}

.workspace-tabs > .nav-tabs > li > a {
  font-size: 16px;
  font-weight: 600;
  padding: 10px 18px;
}

.workspace-tab-content {
  padding: 2px 4px 4px 4px;
}

/* ============================================================
  PHANTOM GRID
============================================================ */
  
  .phantom-grid {
    display: grid;
    grid-template-columns: repeat(4, minmax(0, 1fr));
    column-gap: 10px;
    row-gap: 12px;
    width: 100%;
    margin-top: 6px;
  }

.phantom-grid-item {
  min-width: 0;
}

.phantom-field-tile {
  width: 100%;
  padding: 3px 5px;
  text-align: center;
}

.phantom-img-wrap {
  width: 100%;
  height: 220px !important;
  min-height: 220px !important;
  max-height: 220px !important;
  display: flex;
  align-items: center;
  justify-content: center;
  border: 1px solid #ccc;
  border-radius: 4px;
  background: #fff;
    overflow: hidden;
}

.phantom-img-wrap > .phantom-img {
  display: block;
  width: auto !important;
  height: auto !important;
  max-width: 100% !important;
  max-height: 218px !important;
  object-fit: contain;
}

.phantom-control-row {
  display: flex;
  align-items: center;
  justify-content: space-between;
  margin-bottom: 6px;
}

.phantom-control-row .form-group {
  margin-bottom: 0;
}

.phantom-control-actions {
  text-align: right;
}

.no-fields-banner {
  margin-top: 8px;
}

/* Two columns on medium screens */
  @media (max-width: 1200px) {
    .phantom-grid {
      grid-template-columns: repeat(2, minmax(0, 1fr));
    }
  }

/* One column on small screens */
  @media (max-width: 767px) {
    .phantom-grid {
      grid-template-columns: 1fr;
    }
    
    .phantom-control-row {
      display: block;
    }
    
    .phantom-control-actions {
      text-align: left;
      margin-top: 6px;
    }
  }

/* ============================================================
  DATA TAB
============================================================ */
  
  .data-tab-container {
    width: 100%;
  }



.table-export-container {
  margin-top: 8px;
  text-align: right;
}

/* ============================================================
   METADATA AND ORGAN DOSE CHART
   ============================================================ */

.data-tab-container .box {
  margin-bottom: 4px;
}

.data-tab-container .row {
  margin-bottom: 0;
}

.data-tab-container .box-body {
  padding-bottom: 4px;
}

.secondary-chart-box,
.organ-dose-chart-box {
  margin-top: 0 !important;
}

/* ============================================================
   TOTAL DOSE + METADATA DASHBOARD LAYOUT
   ============================================================ */

/* Both columns stretch to the height of the right-hand content. */

.total-dose-dashboard-row {
  display: flex;
  align-items: stretch;
  margin-bottom: 0;
}

.total-dose-dashboard-row > [class*='col-'] {
  float: none !important;
  display: flex;
  flex-direction: column;
  min-height: 0;
}


/* ------------------------------------------------------------
   LEFT: TOTAL ORGAN DOSE
   ------------------------------------------------------------ */
.total-dose-side-box {
  width: 100%;
  height: 680px;
  margin-bottom: 0 !important;
  overflow: hidden;
}

.total-dose-side-box > .box-body {
  height: 630px;
  padding: 4px 6px;
  overflow: hidden;
}

.total-dose-side-table {
  height: 620px;
  max-height: 620px;
  overflow-y: auto;
  overflow-x: hidden;
}

.total-dose-side-table .dataTables_wrapper {
  width: 100%;
}

.total-dose-side-table table.dataTable {
  width: 100% !important;
}

/* ------------------------------------------------------------
   RIGHT: METADATA
   ------------------------------------------------------------ */

.metadata-wide-box {
  flex: 0 0 auto;
  width: 100%;
  height: auto;
  min-height: 0;
  margin-bottom: 4px !important;
}

.metadata-wide-box > .box-body {
  height: auto;
  min-height: 0;
  padding: 4px 8px;
  overflow: visible;
}

.metadata-table {
  width: 100%;
  margin-bottom: 0;
}

.metadata-table th {
  width: 45%;
  font-weight: 600;
  vertical-align: top;
  white-space: nowrap;
}

.metadata-table td {
  width: 55%;
  vertical-align: top;
  overflow-wrap: anywhere;
}


/* ------------------------------------------------------------
   RIGHT: ORGAN DOSE CHART
   ------------------------------------------------------------ */

.organ-dose-chart-box {
  flex: 0 0 auto;
  width: 100%;
  margin-top: 0 !important;
  margin-bottom: 0 !important;
  overflow: visible;
}

.organ-dose-chart-box > .box-body {
  padding: 4px 8px;
  overflow: visible;
}

.organ-dose-chart-box .shiny-plot-output {
  display: block;
  width: 100% !important;
  height: 500px !important;
  min-height: 500px !important;
}

/* ============================================================
   FIELD DOSE AND COEFFICIENT TAB LAYOUT
   ============================================================ */

.secondary-table-container {
  height: auto;
  max-height: none;
  overflow: visible;
  margin-bottom: 4px;
}

.secondary-chart-box {
  margin-top: 0 !important;
  margin-bottom: 4px !important;
}

.secondary-chart-box .box-body {
  padding: 4px 8px;
}
"

# =============================================================================
# UI
# =============================================================================

ui <- dashboardPage(
  skin = "black",
  
  dashboardHeader(
    title = paste(
      "Dose Assessment from Common Pediatric",
      "Diagnostic Fluoroscopic Examinations"
    ),
    titleWidth = 1500
  ),
  
  dashboardSidebar(
    disable = TRUE
  ),
  
  dashboardBody(
    tags$head(
      tags$style(
        HTML(app_styles)
      )
    ),
    
    tags$div(
      class = "main-layout-row",
      
      # =======================================================================
      # LEFT PANEL: INPUTS
      # =======================================================================
      
      tags$div(
        class = "main-input-column",
        
        box(
          width = 12,
          title = "Inputs",
          solidHeader = TRUE,
          
          selectInput(
            "procedure",
            "Examination:",
            choices = c(
              "VCUG (Voiding Cystourethrogram)" = "VCUG",
              "MBS (Modified Barium Swallow)" = "MBS",
              "LGI (Lower Gastrointestinal)" = "LGI",
              "UGI (Upper Gastrointestinal)" = "UGI"
            ),
            selected = "VCUG"
          ),
          
          radioButtons(
            "sex",
            "Sex:",
            choices = c(
              "Male" = "male",
              "Female" = "female"
            ),
            selected = "female",
            inline = TRUE
          ),
          
          selectInput(
            "age",
            "Age:",
            choices = c(
              "newborn",
              "1 year",
              "5 years",
              "10 years",
              "15 years"
            ),
            selected = "1 year"
          ),
          
          selectInput(
            "disease",
            "Clinical Finding:",
            choices = c(
              "normal" = "normal",
              "abnormal" = "abnormal"
            ),
            selected = "normal"
          ),
          
          hr(),
          
          radioButtons(
            "spectrum_mode",
            "Spectrum Input Mode:",
            choices = c(
              "Preset" = "preset",
              "Custom" = "custom"
            ),
            selected = "preset",
            inline = TRUE
          ),
          
          conditionalPanel(
            condition = "input.spectrum_mode == 'preset'",
            
            selectInput(
              "xray_spectrum",
              "X-Ray Spectrum (kVp, HVL mm Al):",
              choices = c(
                "60, 2.5" = "60|2.5",
                "60, 5.7448" = "60|5.7447999999999997",
                "60, 6.3535" = "60|6.3535000000000004",
                "80, 2.9" = "80|2.9",
                "80, 7.702" = "80|7.702",
                "80, 8.502" = "80|8.5020000000000007",
                "110, 3.9" = "110|3.9",
                "110, 7.85" = "110|7.85",
                "110, 9.9905" = "110|9.9905000000000008"
              ),
              selected = "60|2.5"
            )
          ),
          
          conditionalPanel(
            condition = "input.spectrum_mode == 'custom'",
            
            tagList(
              sliderInput(
                "kvp_slider",
                "kVp:",
                min = 60,
                max = 120,
                value = 60,
                step = 1
              ),
              
              sliderInput(
                "hvl_slider",
                "HVL (mm Al):",
                min = 2.5,
                max = 10,
                value = 2.5,
                step = 0.01
              )
            )
          ),
          
          selectInput(
            "flouro_rate",
            HTML(
              "Fluoroscopy Frame Rate (s<sup>-1</sup>):"
            ),
            choices = c(
              7.5,
              15,
              30
            ),
            selected = 15
          ),
          
          textInput(
            "b_spot",
            "β Spot Factor",
            value = "30"
          ),
          
          radioButtons(
            "kap_dose_type",
            "Available Dose Metric:",
            choiceNames = list(
              HTML(
                "KAP (Gy &middot; cm<sup>2</sup>)"
              ),
              HTML(
                "Dose at the Reference Point (Gy)"
              )
            ),
            choiceValues = list(
              "KAP",
              "Dose"
            ),
            selected = "KAP"
          ),
          
          uiOutput(
            "kap_dose_value"
          ),
          
          br(),
          
          actionButton(
            "gen_field_labels",
            "Submit"
          )
        )
      ),
      
      # =======================================================================
      # RIGHT PANEL: PHANTOMS AND DATA TABS
      # =======================================================================
      
      tags$div(
        class = "main-workspace-column",
        
        box(
          width = 12,
          title = "Pediatric Fluoroscopy Dose Assessment",
          solidHeader = TRUE,
          class = "workspace-box",
          
          tabsetPanel(
            id = "workspace_tabs",
            type = "tabs",
           
            
            # -----------------------------------------------------------------
            # PHANTOMS TAB
            # -----------------------------------------------------------------
            
            tabPanel(
              title = "Phantoms",
              value = "phantoms",
              
              tags$div(
                class = "workspace-tab-content",
                
                tags$div(
                  class = "phantom-control-row",
                  
                  tags$div(
                    radioButtons(
                      "modify",
                      NULL,
                      choices = c(
                        "Accept Protocol" = "yes",
                        "Modify" = "no"
                      ),
                      selected = "yes",
                      inline = TRUE
                    )
                  ),
                  
                  tags$div(
                    class = "phantom-control-actions",
                    uiOutput("calculate_button_ui")
                  )
                ),
                
                uiOutput("phantom_gallery"),
                
                uiOutput("field_summary")
              )
            ),
            
            # -----------------------------------------------------------------
            # DATA TAB
            # -----------------------------------------------------------------
            
            tabPanel(
              title = "Data",
              value = "data",
              
              tags$div(
                class = "workspace-tab-content data-tab-container",
                
                tabsetPanel(
                  id = "right_tabs",
                  type = "tabs",
                  
                  # -------------------------------------------------------------
                  # TOTAL DOSE AND METADATA
                  # -------------------------------------------------------------
                  tabPanel(
                    title = "Total Dose & Metadata",
                    value = "Total Dose & Metadata",
                    
                    fluidRow(
                      
                      class = "total-dose-dashboard-row",
                      
                      # -------------------------------------------------------------------------
                      # LEFT: LONG SKINNY TOTAL DOSE TABLE
                      # -------------------------------------------------------------------------
                      
                      column(
                        width = 3,
                        
                        box(
                          width = 12,
                          title = "Total Organ Dose",
                          solidHeader = TRUE,
                          class = "total-dose-side-box",
                          
                          tags$div(
                            class = "total-dose-side-table",
                            
                            DT::dataTableOutput(
                              "fields_table"
                            )
                          )
                        )
                      ),
                      
                      # -------------------------------------------------------------------------
                      # RIGHT: METADATA + GRAPH
                      # -------------------------------------------------------------------------
                      
                      column(
                        width = 9,
                        
                        # -----------------------------------------------------------------------
                        # METADATA
                        # -----------------------------------------------------------------------
                        
                        box(
                          width = 12,
                          title = "Metadata",
                          solidHeader = TRUE,
                          class = "metadata-wide-box",
                          
                          fluidRow(
                            
                            column(
                              width = 6,
                              uiOutput("metadata_left")
                            ),
                            
                            column(
                              width = 6,
                              uiOutput("metadata_right")
                            )
                          )
                        ),
                        
                        # -----------------------------------------------------------------------
                        # ORGAN DOSE CHART
                        # -----------------------------------------------------------------------
                        
                        box(
                          width = 12,
                          title = "Organ Dose Distribution",
                          solidHeader = TRUE,
                          class = "organ-dose-chart-box",
                          
                          plotOutput(
                            "organ_dose_plot",
                            height = "500px"
                          )
                        )
                      )
                    )
                  ),
                  
                  # -------------------------------------------------------------
                  # FIELD DOSE
                  # -------------------------------------------------------------
                  
                  tabPanel(
                    title = "Field Dose",
                    value = "Field Dose",
                    
                    # -------------------------------------------------------------------------
                    # FIELD DOSE TABLE
                    # -------------------------------------------------------------------------
                    
                    box(
                      width = 12,
                      title = "Dose by Field and Organ",
                      solidHeader = TRUE,
                      
                      tags$div(
                        class = "secondary-table-container",
                        
                        DT::dataTableOutput(
                          "organs_table"
                        )
                      )
                    ),
                    
                    # -------------------------------------------------------------------------
                    # INTERACTIVE FIELD DOSE CHART
                    # -------------------------------------------------------------------------
                    
                    box(
                      width = 12,
                      title = "Organ Dose by Field",
                      solidHeader = TRUE,
                      class = "secondary-chart-box",
                      
                      plotly::plotlyOutput(
                        "field_dose_plot",
                        height = "650px"
                      )
                    )
                  ),
                  
                  # -------------------------------------------------------------
                  # DOSE COEFFICIENT
                  # -------------------------------------------------------------
                  tabPanel(
                    title = "Dose Coefficient",
                    value = "Dose Coefficient",
                    
                    # -------------------------------------------------------------------------
                    # DOSE COEFFICIENT TABLE
                    # -------------------------------------------------------------------------
                    
                    box(
                      width = 12,
                      title = "Dose Coefficients by Field",
                      solidHeader = TRUE,
                      
                      tags$div(
                        class = "secondary-table-container",
                        
                        DT::dataTableOutput(
                          "dose_coeff_table"
                        )
                      )
                    ),
                    
                    # -------------------------------------------------------------------------
                    # EFFECTIVE DOSE COEFFICIENT CHART
                    # -------------------------------------------------------------------------
                    
                    box(
                      width = 12,
                      title = "Effective Dose Coefficient by Field",
                      solidHeader = TRUE,
                      class = "secondary-chart-box",
                      
                      plotOutput(
                        "dose_coefficient_plot",
                        height = "500px"
                      )
                    )
                  )
                  
                ),
                
                tags$div(
                  class = "table-export-container",
                  
                  downloadButton(
                    "export_csv",
                    "Export"
                  )
                )
              )
            )
)
)
)
)
)
)

# =============================================================================
# SERVER
# =============================================================================

server <- function(input, output, session) {
  
  # ---------------------------------------------------------------------------
  # REACTIVE STATE
  # ---------------------------------------------------------------------------
  rv <- reactiveValues(
    custom_fields = NULL,
    custom_applied = FALSE
  )
  observeEvent(
    list(
      input$procedure,
      input$disease,
      input$age,
      input$sex,
      input$kap_dose_type
    ),
    {
      rv$custom_fields <- NULL
      rv$custom_applied <- FALSE
    },
    ignoreInit = TRUE
  )
  
  output$calculate_button_ui <- renderUI({
    
    if (identical(input$modify, "no")) {
      
      tags$div(
        class = "calculate-button-top",
        
        actionButton(
          inputId = "apply_field_edits",
          label = "Calculate",
          class = "btn btn-primary"
        )
      )
      
    } else {
      
      NULL
    }
  })
  
  
  # ---------------------------------------------------------------------------
  # SPECTRUM HELPERS
  # ---------------------------------------------------------------------------
  
  parse_spectrum <- function(value) {
    
    if (
      is.null(value) ||
      !is.character(value) ||
      !nzchar(value) ||
      !grepl("\\|", value)
    ) {
      return(NULL)
    }
    
    parts <- strsplit(
      value,
      "\\|"
    )[[1]]
    
    if (length(parts) < 2) {
      return(NULL)
    }
    
    list(
      kvp = suppressWarnings(
        as.numeric(parts[1])
      ),
      hvl = suppressWarnings(
        as.numeric(parts[2])
      )
    )
  }
  
  
  observeEvent(
    list(
      input$xray_spectrum,
      input$spectrum_mode
    ),
    {
      req(
        identical(
          input$spectrum_mode,
          "preset"
        )
      )
      
      spectrum <- parse_spectrum(
        input$xray_spectrum
      )
      
      req(
        !is.null(spectrum)
      )
      
      if (is.finite(spectrum$kvp)) {
        updateSliderInput(
          session,
          "kvp_slider",
          value = spectrum$kvp
        )
      }
      
      if (is.finite(spectrum$hvl)) {
        updateSliderInput(
          session,
          "hvl_slider",
          value = spectrum$hvl
        )
      }
    },
    ignoreInit = TRUE
  )
  
  
  # ---------------------------------------------------------------------------
  # KAP / DOSE INPUT
  # ---------------------------------------------------------------------------
  
  output$kap_dose_value <- renderUI({
    
    selected_type <- if (
      identical(
        input$kap_dose_type,
        "KAP"
      )
    ) {
      "KAP"
    } else {
      "Dose"
    }
    
    textInput(
      "kap_dose_input",
      label = paste(
        selected_type,
        "value"
      ),
      value = "0.15",
      placeholder = "Enter a number"
    )
  })
  
  
  kap_value <- reactive({
    
    if (!identical(input$kap_dose_type, "KAP")) {
      return(NA_real_)
    }
    
    suppressWarnings(
      as.numeric(input$kap_dose_input)
    )
  })
  
  
  dose_value <- reactive({
    
    if (!identical(input$kap_dose_type, "Dose")) {
      return(NA_real_)
    }
    
    suppressWarnings(
      as.numeric(input$kap_dose_input)
    )
  })
  
  
  # ---------------------------------------------------------------------------
  # FILTER DATA
  # ---------------------------------------------------------------------------
  protocol_subset <- reactive({
    
    req(
      input$procedure,
      input$sex,
      input$age,
      input$disease,
      input$kap_dose_type
    )
    
    selected_metric <- if (
      identical(input$kap_dose_type, "KAP")
    ) {
      "KAP"
    } else {
      "Reference"
    }
    
    df <- all |>
      filter(
        phantom_sex == input$sex,
        phantom_age == input$age,
        KAP_ref == selected_metric
      )
    
    df <- df |>
      filter(
        str_to_upper(
          str_remove(
            as.character(Procedure),
            "_[a-zA-Z]$"
          )
        ) == toupper(input$procedure)
      )
    
    if ("Disease State" %in% names(df)) {
      
      data_disease <- str_to_lower(
        str_squish(
          as.character(df[["Disease State"]])
        )
      )
      
      df <- df |>
        filter(
          coalesce(
            sheet_disease,
            data_disease
          ) == input$disease
        )
      
    } else {
      
      df <- df |>
        filter(
          is.na(sheet_disease) |
            sheet_disease == input$disease
        )
    }
    
    df |>
      filter(
        is.na(sheet_name) |
          str_to_lower(
            str_squish(sheet_name)
          ) != "r.err"
      )
  })
  exam_subset <- reactive({
    
    req(
      input$procedure,
      input$sex,
      input$age,
      input$disease,
      input$kap_dose_type
    )
    
    selected_metric <- if (
      identical(
        input$kap_dose_type,
        "KAP"
      )
    ) {
      "KAP"
    } else {
      "Reference"
    }
    
    df <- all |>
      filter(
        phantom_sex == input$sex,
        phantom_age == input$age,
        KAP_ref == selected_metric
      )
    
    # Procedure may appear as VCUG or VCUG_a, LGI or LGI_a, etc.
    df <- df |>
      filter(
        str_to_upper(
          str_remove(
            as.character(Procedure),
            "_[a-zA-Z]$"
          )
        ) == toupper(input$procedure)
      )
    
    # Prefer the sheet name as the disease-state selector.
    # Use Disease State as a fallback when the sheet name does not identify it.
    if ("Disease State" %in% names(df)) {
      
      data_disease <- str_to_lower(
        str_squish(
          as.character(df[["Disease State"]])
        )
      )
      
      df <- df |>
        filter(
          coalesce(
            sheet_disease,
            data_disease
          ) == input$disease
        )
      
    } else {
      
      df <- df |>
        filter(
          is.na(sheet_disease) |
            sheet_disease == input$disease
        )
    }
    
    df <- df |>
      filter(
        is.na(sheet_name) |
          str_to_lower(
            str_squish(sheet_name)
          ) != "r.err"
      )
    
    if (
      identical(
        input$spectrum_mode,
        "preset"
      )
    ) {
      
      spectrum <- parse_spectrum(
        input$xray_spectrum
      )
      
      if (!is.null(spectrum)) {
        
        df <- df |>
          mutate(
            kvp_filter = suppressWarnings(
              as.numeric(`Peak Potential`)
            ),
            hvl_filter = suppressWarnings(
              as.numeric(HVL)
            )
          ) |>
          filter(
            near(
              kvp_filter,
              spectrum$kvp
            ),
            near(
              hvl_filter,
              spectrum$hvl
            )
          )
      }
    }
    
    df
  })
  
  
  # ---------------------------------------------------------------------------
  # INTERPOLATION
  # ---------------------------------------------------------------------------
  
  lin_interp <- function(
    x,
    x0,
    x1,
    y0,
    y1
  ) {
    
    if (
      !is.finite(x0) ||
      !is.finite(x1) ||
      x0 == x1
    ) {
      return(y0)
    }
    
    y0 +
      (x - x0) *
      (y1 - y0) /
      (x1 - x0)
  }
  
  
  interpolate_hvl_1d <- function(
    sub_k,
    org_cols,
    hvl_target,
    hvl_col = "hvl_num"
  ) {
    
    if (nrow(sub_k) == 0) {
      return(NULL)
    }
    
    hvls <- sort(
      unique(
        sub_k[[hvl_col]][
          !is.na(sub_k[[hvl_col]])
        ]
      )
    )
    
    if (length(hvls) == 0) {
      return(NULL)
    }
    
    exact_match <- which(
      abs(hvls - hvl_target) < 1e-10
    )
    
    if (length(exact_match) > 0) {
      
      selected_row <- sub_k |>
        filter(
          abs(
            .data[[hvl_col]] -
              hvl_target
          ) < 1e-10
        ) |>
        slice(1)
      
      return(
        suppressWarnings(
          as.numeric(
            selected_row[
              ,
              org_cols,
              drop = TRUE
            ]
          )
        )
      )
    }
    
    lower_values <- hvls[
      hvls < hvl_target
    ]
    
    upper_values <- hvls[
      hvls > hvl_target
    ]
    
    hvl_low <- if (
      length(lower_values) > 0
    ) {
      max(lower_values)
    } else {
      NA_real_
    }
    
    hvl_high <- if (
      length(upper_values) > 0
    ) {
      min(upper_values)
    } else {
      NA_real_
    }
    
    if (
      !is.finite(hvl_low) &&
      is.finite(hvl_high)
    ) {
      
      selected_row <- sub_k |>
        filter(
          abs(
            .data[[hvl_col]] -
              hvl_high
          ) < 1e-10
        ) |>
        slice(1)
      
      return(
        suppressWarnings(
          as.numeric(
            selected_row[
              ,
              org_cols,
              drop = TRUE
            ]
          )
        )
      )
    }
    
    if (
      !is.finite(hvl_high) &&
      is.finite(hvl_low)
    ) {
      
      selected_row <- sub_k |>
        filter(
          abs(
            .data[[hvl_col]] -
              hvl_low
          ) < 1e-10
        ) |>
        slice(1)
      
      return(
        suppressWarnings(
          as.numeric(
            selected_row[
              ,
              org_cols,
              drop = TRUE
            ]
          )
        )
      )
    }
    
    row_low <- sub_k |>
      filter(
        abs(
          .data[[hvl_col]] -
            hvl_low
        ) < 1e-10
      ) |>
      slice(1)
    
    row_high <- sub_k |>
      filter(
        abs(
          .data[[hvl_col]] -
            hvl_high
        ) < 1e-10
      ) |>
      slice(1)
    
    coefficient_low <- suppressWarnings(
      as.numeric(
        row_low[
          ,
          org_cols,
          drop = TRUE
        ]
      )
    )
    
    coefficient_high <- suppressWarnings(
      as.numeric(
        row_high[
          ,
          org_cols,
          drop = TRUE
        ]
      )
    )
    
    lin_interp(
      hvl_target,
      hvl_low,
      hvl_high,
      coefficient_low,
      coefficient_high
    )
  }
  
  
  interpolate_bilinear_field <- function(
    sub_f,
    org_cols,
    kvp_target,
    hvl_target,
    kvp_col = "kvp_num",
    hvl_col = "hvl_num"
  ) {
    
    if (nrow(sub_f) == 0) {
      return(NULL)
    }
    
    exact <- sub_f |>
      filter(
        abs(
          .data[[kvp_col]] -
            kvp_target
        ) < 1e-10,
        
        abs(
          .data[[hvl_col]] -
            hvl_target
        ) < 1e-10
      ) |>
      slice(1)
    
    if (nrow(exact) == 1) {
      
      return(
        suppressWarnings(
          as.numeric(
            exact[
              ,
              org_cols,
              drop = TRUE
            ]
          )
        )
      )
    }
    
    kvps <- sort(
      unique(
        sub_f[[kvp_col]][
          !is.na(sub_f[[kvp_col]])
        ]
      )
    )
    
    if (length(kvps) == 0) {
      return(NULL)
    }
    
    lower_kvp_values <- kvps[
      kvps <= kvp_target
    ]
    
    upper_kvp_values <- kvps[
      kvps >= kvp_target
    ]
    
    kvp_low <- if (
      length(lower_kvp_values) > 0
    ) {
      max(lower_kvp_values)
    } else {
      NA_real_
    }
    
    kvp_high <- if (
      length(upper_kvp_values) > 0
    ) {
      min(upper_kvp_values)
    } else {
      NA_real_
    }
    
    if (
      !is.finite(kvp_high) &&
      is.finite(kvp_low)
    ) {
      
      sub_low <- sub_f |>
        filter(
          abs(
            .data[[kvp_col]] -
              kvp_low
          ) < 1e-10
        )
      
      return(
        interpolate_hvl_1d(
          sub_low,
          org_cols,
          hvl_target,
          hvl_col
        )
      )
    }
    
    if (
      !is.finite(kvp_low) &&
      is.finite(kvp_high)
    ) {
      
      sub_high <- sub_f |>
        filter(
          abs(
            .data[[kvp_col]] -
              kvp_high
          ) < 1e-10
        )
      
      return(
        interpolate_hvl_1d(
          sub_high,
          org_cols,
          hvl_target,
          hvl_col
        )
      )
    }
    
    sub_low <- sub_f |>
      filter(
        abs(
          .data[[kvp_col]] -
            kvp_low
        ) < 1e-10
      )
    
    sub_high <- sub_f |>
      filter(
        abs(
          .data[[kvp_col]] -
            kvp_high
        ) < 1e-10
      )
    
    value_low <- interpolate_hvl_1d(
      sub_low,
      org_cols,
      hvl_target,
      hvl_col
    )
    
    value_high <- interpolate_hvl_1d(
      sub_high,
      org_cols,
      hvl_target,
      hvl_col
    )
    
    if (
      is.null(value_low) &&
      is.null(value_high)
    ) {
      return(NULL)
    }
    
    if (is.null(value_low)) {
      return(value_high)
    }
    
    if (is.null(value_high)) {
      return(value_low)
    }
    
    lin_interp(
      kvp_target,
      kvp_low,
      kvp_high,
      value_low,
      value_high
    )
  }
  
  
  # ---------------------------------------------------------------------------
  # FIELD METADATA
  # ---------------------------------------------------------------------------
  
  fields_info <- reactive({
    
    df <- protocol_subset()
    
    if (nrow(df) == 0) {
      
      return(
        data.frame(
          Field = numeric(0),
          TPT = numeric(0),
          Radiographs = numeric(0)
        )
      )
    }
    
    column_names <- names(df)
    
    field_candidates <- column_names[
      tolower(column_names) %in% c(
        "field #",
        "field#",
        "field no",
        "field number",
        "field"
      )
    ]
    
    field_column <- if (
      length(field_candidates) > 0
    ) {
      field_candidates[1]
    } else {
      NULL
    }
    
    if (is.null(field_column)) {
      
      return(
        data.frame(
          Field = numeric(0),
          TPT = numeric(0),
          Radiographs = numeric(0)
        )
      )
    }
    
    field_time_candidates <- column_names[
      grepl(
        "\\bfield[[:space:]]*time\\b",
        tolower(column_names)
      )
    ]
    
    field_time_column <- if (
      length(field_time_candidates) > 0
    ) {
      field_time_candidates[1]
    } else {
      NULL
    }
    
    radiograph_candidates <- column_names[
      grepl(
        "radigraph|radiograph",
        tolower(column_names)
      )
    ]
    
    radiograph_column <- if (
      length(radiograph_candidates) > 0
    ) {
      radiograph_candidates[1]
    } else {
      NULL
    }
    
    parse_numeric <- function(x) {
      
      x <- trimws(
        as.character(x)
      )
      
      x[
        x %in% c(
          "",
          "NA",
          "N/A",
          "na",
          "n/a",
          "-",
          "—",
          "r.err"
        )
      ] <- NA_character_
      
      suppressWarnings(
        readr::parse_number(x)
      )
    }
    
    result <- data.frame(
      Field = suppressWarnings(
        as.numeric(
          df[[field_column]]
        )
      ),
      
      TPT = if (
        !is.null(field_time_column)
      ) {
        parse_numeric(
          df[[field_time_column]]
        )
      } else {
        rep(
          NA_real_,
          nrow(df)
        )
      },
      
      Radiographs = if (
        !is.null(radiograph_column)
      ) {
        parse_numeric(
          df[[radiograph_column]]
        )
      } else {
        rep(
          NA_real_,
          nrow(df)
        )
      },
      
      check.names = FALSE
    )
    
    result |>
      filter(
        
        is.finite(Field),
        Field > 0
        
      ) |>
      arrange(Field) |>
      distinct(
        Field,
        .keep_all = TRUE
      )
  })
  
  
  
  
  
  
  # ---------------------------------------------------------------------------
  # SPOT TIME AND FIELD WEIGHTING
  # ---------------------------------------------------------------------------
  
  current_field_values <- reactive({
    
    base_fields <- fields_info()
    
    if (nrow(base_fields) == 0) {
      return(base_fields)
    }
    
    if (
      isTRUE(rv$custom_applied) &&
      !is.null(rv$custom_fields) &&
      nrow(rv$custom_fields) > 0
    ) {
      
      custom_fields <- rv$custom_fields |>
        select(
          Field,
          custom_TPT = TPT,
          custom_Radiographs = Radiographs
        )
      
      base_fields <- base_fields |>
        left_join(
          custom_fields,
          by = "Field"
        ) |>
        mutate(
          TPT = if_else(
            !is.na(custom_TPT),
            custom_TPT,
            TPT
          ),
          
          Radiographs = if_else(
            !is.na(custom_Radiographs),
            custom_Radiographs,
            Radiographs
          )
        ) |>
        select(
          Field,
          TPT,
          Radiographs
        )
    }
    
    base_fields |>
      arrange(Field)
  })
  
  
  t_spot_f <- reactive({
    
    beta_spot <- suppressWarnings(
      as.numeric(input$b_spot)
    )
    
    frame_rate <- suppressWarnings(
      as.numeric(input$flouro_rate)
    )
    
    info <- current_field_values()
    
    if (
      !is.finite(beta_spot) ||
      !is.finite(frame_rate) ||
      frame_rate == 0 ||
      nrow(info) == 0
    ) {
      return(numeric(0))
    }
    
    radiographs <- suppressWarnings(
      as.numeric(info$Radiographs)
    )
    
    radiographs[
      is.na(radiographs)
    ] <- 0
    
    radiographs *
      (beta_spot / frame_rate)
  })
  
  
  t_spot_total <- reactive({
    
    sum(
      t_spot_f(),
      na.rm = TRUE
    )
  })
  
  
  t_fluoro_total <- reactive({
    
    info <- current_field_values()
    
    if (nrow(info) == 0) {
      return(0)
    }
    
    values <- suppressWarnings(
      as.numeric(info$TPT)
    )
    
    values[
      is.na(values)
    ] <- 0
    
    sum(values)
  })
  
  
  wf <- reactive({
    
    info <- current_field_values()
    
    if (nrow(info) == 0) {
      return(numeric(0))
    }
    
    field_times <- suppressWarnings(
      as.numeric(info$TPT)
    )
    
    field_times[
      is.na(field_times)
    ] <- 0
    
    spot_times <- t_spot_f()
    
    number_of_fields <- min(
      length(field_times),
      length(spot_times)
    )
    
    if (number_of_fields == 0) {
      return(numeric(0))
    }
    
    denominator <- t_fluoro_total() +
      t_spot_total()
    
    if (
      !is.finite(denominator) ||
      denominator == 0
    ) {
      return(numeric(0))
    }
    
    numerator <- field_times[
      seq_len(number_of_fields)
    ] +
      spot_times[
        seq_len(number_of_fields)
      ]
    
    round(
      numerator / denominator,
      2
    )
  })
  
  
  # ---------------------------------------------------------------------------
  # DOSE COEFFICIENT MATRIX
  # ---------------------------------------------------------------------------
  
  dose_coeff_matrix <- reactive({
    
    df <- exam_subset()
    
    if (nrow(df) == 0) {
      return(
        matrix(
          numeric(0),
          nrow = 0,
          ncol = 0
        )
      )
    }
    
    if (
      !("Field #" %in% names(df)) ||
      !("Peak Potential" %in% names(df)) ||
      !("HVL" %in% names(df))
    ) {
      return(
        matrix(
          numeric(0),
          nrow = 0,
          ncol = 0
        )
      )
    }
    
    column_names <- names(df)
    
    start_index <- match(
      "Adrenals",
      column_names
    )
    
    remainder_index <- match(
      "Remainder",
      column_names
    )
    
    effective_index <- match(
      "Effective Dose",
      column_names
    )
    
    if (
      is.na(start_index) ||
      is.na(effective_index)
    ) {
      return(
        matrix(
          numeric(0),
          nrow = 0,
          ncol = 0
        )
      )
    }
    
    end_index <- if (
      !is.na(remainder_index)
    ) {
      remainder_index
    } else {
      effective_index - 1L
    }
    
    organ_columns <- column_names[
      start_index:end_index
    ]
    
    coefficient_columns <- c(
      organ_columns,
      "Effective Dose"
    )
    
    df <- df |>
      mutate(
        field_num = suppressWarnings(
          as.numeric(`Field #`)
        ),
        
        kvp_num = suppressWarnings(
          as.numeric(`Peak Potential`)
        ),
        
        hvl_num = suppressWarnings(
          as.numeric(HVL)
        )
      ) |>
      filter(
        
        is.finite(field_num),
        field_num > 0
        
      )
    
    field_numbers <- sort(
      unique(df$field_num)
    )
    
    if (length(field_numbers) == 0) {
      return(
        matrix(
          numeric(0),
          nrow = 0,
          ncol = 0
        )
      )
    }
    
    if (
      identical(
        input$spectrum_mode,
        "custom"
      )
    ) {
      
      kvp_target <- suppressWarnings(
        as.numeric(input$kvp_slider)
      )
      
      hvl_target <- suppressWarnings(
        as.numeric(input$hvl_slider)
      )
      
      if (
        !is.finite(kvp_target) ||
        !is.finite(hvl_target)
      ) {
        return(
          matrix(
            numeric(0),
            nrow = 0,
            ncol = 0
          )
        )
      }
      
      interpolation_rows <- lapply(
        field_numbers,
        function(field_number) {
          
          field_data <- df |>
            filter(
              field_num == field_number
            )
          
          interpolate_bilinear_field(
            sub_f = field_data,
            org_cols = coefficient_columns,
            kvp_target = kvp_target,
            hvl_target = hvl_target,
            kvp_col = "kvp_num",
            hvl_col = "hvl_num"
          )
        }
      )
      
      valid_rows <- vapply(
        interpolation_rows,
        function(x) {
          !is.null(x) &&
            length(x) ==
            length(coefficient_columns)
        },
        logical(1)
      )
      
      if (!any(valid_rows)) {
        
        return(
          matrix(
            numeric(0),
            nrow = 0,
            ncol = 0
          )
        )
      }
      
      interpolation_rows <- interpolation_rows[
        valid_rows
      ]
      
      field_numbers <- field_numbers[
        valid_rows
      ]
      
      coefficient_matrix <- do.call(
        rbind,
        interpolation_rows
      )
      
    } else {
      
      exact_rows <- df |>
        arrange(field_num) |>
        distinct(
          field_num,
          .keep_all = TRUE
        )
      
      field_numbers <- exact_rows$field_num
      
      coefficient_matrix <- exact_rows |>
        select(
          all_of(coefficient_columns)
        ) |>
        mutate(
          across(
            everything(),
            ~ suppressWarnings(
              as.numeric(.x)
            )
          )
        ) |>
        as.matrix()
    }
    
    if (
      is.null(coefficient_matrix) ||
      nrow(coefficient_matrix) == 0
    ) {
      return(
        matrix(
          numeric(0),
          nrow = 0,
          ncol = 0
        )
      )
    }
    
    colnames(coefficient_matrix) <- coefficient_columns
    
    rownames(coefficient_matrix) <- paste0(
      "Field_",
      field_numbers[
        seq_len(
          nrow(coefficient_matrix)
        )
      ]
    )
    
    coefficient_matrix
  })
  
  
  # ---------------------------------------------------------------------------
  # PER-FIELD ORGAN DOSE
  # ---------------------------------------------------------------------------
  
  dose_per_field_org <- reactive({
    
    coefficient_matrix <- dose_coeff_matrix()
    weighting_values <- wf()
    
    quantity_value <- if (
      identical(
        input$kap_dose_type,
        "KAP"
      )
    ) {
      kap_value()
    } else {
      dose_value()
    }
    
    if (
      !is.matrix(coefficient_matrix) ||
      nrow(coefficient_matrix) == 0 ||
      length(weighting_values) == 0 ||
      !is.finite(quantity_value)
    ) {
      return(
        matrix(
          numeric(0),
          nrow = 0,
          ncol = 0
        )
      )
    }
    
    number_of_fields <- min(
      nrow(coefficient_matrix),
      length(weighting_values)
    )
    
    coefficient_matrix <- coefficient_matrix[
      seq_len(number_of_fields),
      ,
      drop = FALSE
    ]
    
    dose_factors <- weighting_values[
      seq_len(number_of_fields)
    ] * quantity_value
    
    output_matrix <- sweep(
      coefficient_matrix,
      1,
      dose_factors,
      `*`
    )
    
    # Put Effective Dose first.
    if (
      "Effective Dose" %in%
      colnames(output_matrix)
    ) {
      
      output_matrix <- output_matrix[
        ,
        c(
          "Effective Dose",
          setdiff(
            colnames(output_matrix),
            "Effective Dose"
          )
        ),
        drop = FALSE
      ]
    }
    
    output_matrix
  })
  
  # ---------------------------------------------------------------------------
  # PHANTOM GALLERY
  # ---------------------------------------------------------------------------
  
  output$phantom_gallery <- renderUI({
    
    info <- fields_info()
    
    # No protocol means no field tiles.
    if (nrow(info) == 0) {
      
      return(
        tags$div(
          class = "alert alert-warning no-fields-banner",
          paste(
            "No protocol fields are available for the selected",
            "procedure, age, sex, disease state, and dose metric."
          )
        )
      )
    }
    
    # Display only distinct fields that exist in the selected protocol.
    info <- info |>
      mutate(
        Field = suppressWarnings(
          as.numeric(Field)
        )
      ) |>
      filter(
        is.finite(Field),
        Field > 0
      ) |>
      distinct(
        Field,
        .keep_all = TRUE
      ) |>
      arrange(Field)
    
    if (nrow(info) == 0) {
      
      return(
        tags$div(
          class = "alert alert-warning no-fields-banner",
          "The selected protocol does not contain valid field numbers."
        )
      )
    }
    
    show_labels <- isTruthy(
      input$gen_field_labels
    ) &&
      input$gen_field_labels > 0
    
    edit_mode <- identical(
      input$modify,
      "no"
    )
    
    tiles <- lapply(
      seq_len(nrow(info)),
      function(i) {
        
        field_number <- as.integer(
          info$Field[i]
        )
        
        image_path <- find_phantom_image(
          procedure = input$procedure,
          disease = input$disease,
          age = input$age,
          sex = input$sex,
          field_number = field_number
        )
        
        # "phantoms" is the Shiny resource prefix registered above.
        # image_path is relative to www/phantoms.
        image_source <- if (!is.null(image_path)) {
          
          paste0(
            "phantoms/",
            encode_resource_path(image_path)
          )
          
        } else {
          
          "phantoms/image_not_found.png"
        }
        
        # Use a previously applied custom value when one exists.
        custom_row <- NULL
        
        if (
          !is.null(rv$custom_fields) &&
          nrow(rv$custom_fields) > 0
        ) {
          
          custom_row <- rv$custom_fields |>
            filter(
              Field == field_number
            )
        }
        
        field_time_value <- if (
          !is.null(custom_row) &&
          nrow(custom_row) == 1
        ) {
          
          suppressWarnings(
            as.numeric(
              custom_row$TPT[1]
            )
          )
          
        } else {
          
          suppressWarnings(
            as.numeric(
              info$TPT[i]
            )
          )
        }
        
        radiograph_value <- if (
          !is.null(custom_row) &&
          nrow(custom_row) == 1
        ) {
          
          suppressWarnings(
            as.numeric(
              custom_row$Radiographs[1]
            )
          )
          
        } else {
          
          suppressWarnings(
            as.numeric(
              info$Radiographs[i]
            )
          )
        }
        
        if (edit_mode) {
          
          under_image <- tags$div(
            class = "field-edit-controls",
            
            fluidRow(
              column(
                width = 6,
                
                numericInput(
                  inputId = paste0(
                    "tpt_",
                    field_number
                  ),
                  label = "Fluoro Time (s)",
                  value = if (
                    is.finite(field_time_value)
                  ) {
                    round(
                      field_time_value,
                      2
                    )
                  } else {
                    NA
                  },
                  min = 0,
                  step = 0.1,
                  width = "100%"
                )
              ),
              
              column(
                width = 6,
                
                numericInput(
                  inputId = paste0(
                    "rad_",
                    field_number
                  ),
                  label = "# Spot Films",
                  value = if (
                    is.finite(radiograph_value)
                  ) {
                    round(
                      radiograph_value,
                      2
                    )
                  } else {
                    NA
                  },
                  min = 0,
                  step = 1,
                  width = "100%"
                )
              )
            )
          )
          
        } else if (show_labels) {
          
          under_image <- tags$div(
            class = "phantom-label-box",
            
            tags$div(
              paste(
                "Fluoro Time (s):",
                if (
                  is.finite(field_time_value)
                ) {
                  round(
                    field_time_value,
                    2
                  )
                } else {
                  "NA"
                }
              )
            ),
            
            tags$div(
              paste(
                "# Spot Films:",
                if (
                  is.finite(radiograph_value)
                ) {
                  round(
                    radiograph_value,
                    2
                  )
                } else {
                  "NA"
                }
              )
            )
          )
          
        } else {
          
          under_image <- NULL
        }
        
        # One grid item per protocol field.
        tags$div(
          class = "phantom-grid-item",
          
          tags$div(
            class = "phantom-field-tile",
            
            tags$div(
              class = "field-title",
              paste(
                "Field",
                field_number
              )
            ),
            
            tags$div(
              class = "phantom-img-wrap",
              
              tags$img(
                src = image_source,
                class = "phantom-img",
                alt = paste(
                  input$procedure,
                  input$disease,
                  input$age,
                  input$sex,
                  "Field",
                  field_number
                )
              )
            ),
            
            under_image
          )
        )
      }
    )
    
    tags$div(
      class = "phantom-grid",
      tagList(tiles)
    )
  })
  
  
  # ---------------------------------------------------------------------------
  # APPLY EDITS FOR ALL DISPLAYED PROTOCOL FIELDS
  # ---------------------------------------------------------------------------
  
  observeEvent(
    input$apply_field_edits,
    {
      
      base_info <- fields_info() |>
        mutate(
          Field = suppressWarnings(
            as.numeric(Field)
          )
        ) |>
        filter(
          is.finite(Field),
          Field > 0
        ) |>
        distinct(
          Field,
          .keep_all = TRUE
        ) |>
        arrange(Field)
      
      if (nrow(base_info) == 0) {
        
        showNotification(
          "No fields are available to edit.",
          type = "error"
        )
        
        return()
      }
      
      fields <- as.integer(
        base_info$Field
      )
      
      get_input_number <- function(input_id) {
        
        value <- input[[input_id]]
        
        if (
          is.null(value) ||
          length(value) == 0
        ) {
          return(NA_real_)
        }
        
        suppressWarnings(
          as.numeric(value)
        )
      }
      
      rv$custom_fields <- data.frame(
        Field = fields,
        
        TPT = vapply(
          fields,
          function(field_number) {
            get_input_number(
              paste0(
                "tpt_",
                field_number
              )
            )
          },
          numeric(1)
        ),
        
        Radiographs = vapply(
          fields,
          function(field_number) {
            get_input_number(
              paste0(
                "rad_",
                field_number
              )
            )
          },
          numeric(1)
        ),
        
        check.names = FALSE
      ) |>
        arrange(Field)
      
      rv$custom_applied <- TRUE
      
      showNotification(
        paste0(
          nrow(rv$custom_fields),
          " protocol fields updated. Tables recalculated."
        ),
        type = "message"
      )
    }
  )
  
  
  
  
  # ---------------------------------------------------------------------------
  # FIELD SUMMARY
  # ---------------------------------------------------------------------------
  
  total_spot_films <- reactive({
    
    info <- current_field_values()
    
    if (nrow(info) == 0) {
      return(0)
    }
    
    values <- suppressWarnings(
      as.numeric(info$Radiographs)
    )
    
    values[
      is.na(values)
    ] <- 0
    
    sum(values)
  })
  
  output$field_summary <- renderUI({
    
    total_spot <- total_spot_films()
    total_time <- t_fluoro_total()
    
    spot_text <- if (is.na(total_spot)) {
      "NA"
    } else {
      format(
        round(total_spot, 0),
        big.mark = ","
      )
    }
    
    time_text <- if (is.na(total_time)) {
      "NA"
    } else {
      format(
        round(total_time, 2),
        big.mark = ","
      )
    }
    
  
    
    tags$div(
      class = "field-summary",
      
      tags$div(
        class = "field-summary-row",
        
        tags$div(
          class = "field-summary-left",
          
          paste(
            input$procedure,
            "|",
            input$sex,
            "|",
            input$age,
            "|",
            input$disease
          )
        ),
        
        tags$div(
          class = "field-summary-right",
          
          paste0(
            "Total spot films = ",
            spot_text,
            " | Total Fluoro Time = ",
            time_text,
            " s"
          )
        )
      )
    )
  })
  
  metadata_info <- reactive({
    
    # protocol_subset() may contain zero rows.
    # Input-based metadata should still populate in that situation.
    df <- protocol_subset()
    
    has_protocol <- nrow(df) > 0
    
    # Use the exact workbook column names when available.
    contrast_material_value <- if (
      has_protocol &&
      "Contrast Material" %in% names(df)
    ) {
      
      values <- as.character(
        df[["Contrast Material"]]
      )
      
      values <- values[
        !is.na(values) &
          nzchar(trimws(values))
      ]
      
      if (length(values) > 0) {
        paste(
          unique(values),
          collapse = ", "
        )
      } else {
        "Not Available"
      }
      
    } else {
      
      "Not Available"
    }

    
    field_values <- current_field_values()
    
    radiograph_total <- if (
      nrow(field_values) > 0
    ) {
      
      values <- suppressWarnings(
        as.numeric(
          field_values$Radiographs
        )
      )
      
      if (all(is.na(values))) {
        "Not Available"
      } else {
        sum(
          values,
          na.rm = TRUE
        )
      }
      
    } else {
      
      "Not Available"
    }
    
    spectrum_text <- if (
      identical(
        input$spectrum_mode,
        "preset"
      )
    ) {
      
      spectrum <- parse_spectrum(
        input$xray_spectrum
      )
      
      if (!is.null(spectrum)) {
        
        paste0(
          format(
            spectrum$kvp,
            trim = TRUE,
            scientific = FALSE
          ),
          " kVp, ",
          format(
            spectrum$hvl,
            trim = TRUE,
            scientific = FALSE
          ),
          " mm Al"
        )
        
      } else {
        
        "Not Available"
      }
      
    } else {
      
      paste0(
        input$kvp_slider,
        " kVp, ",
        input$hvl_slider,
        " mm Al"
      )
    }
    
    dose_metric_text <- if (
      identical(
        input$kap_dose_type,
        "KAP"
      )
    ) {
      "KAP (Gy · cm²)"
    } else {
      "Dose at the Reference Point (Gy)"
    }
    total_spot_value <- total_spot_films()
    
    total_fluoro_value <- t_fluoro_total()
    
    total_spot_text <- if (
      is.finite(total_spot_value)
    ) {
      format(
        round(
          total_spot_value,
          0
        ),
        big.mark = ","
      )
    } else {
      "Not Available"
    }
    
    total_fluoro_text <- if (
      is.finite(total_fluoro_value)
    ) {
      paste0(
        format(
          round(
            total_fluoro_value,
            2
          ),
          big.mark = ","
        ),
        " s"
      )
    } else {
      "Not Available"
    }
    list(
     
      # Examination information
      Procedure = input$procedure,
      Disease = input$disease,
      Sex = input$sex,
      Age = input$age,
      
      # Dose information
      DoseMetric = dose_metric_text,
      DoseValue = input$kap_dose_input,
      
      # Spectrum and acquisition information
      Spectrum = spectrum_text,
      FrameRate = input$flouro_rate,
      BetaSpot = input$b_spot,
      
      # Contrast and radiograph information
      ContrastMaterial = contrast_material_value,
      Radiographs = radiograph_total,
      
      #fluoro and spot time info
      TotalSpotFilms = total_spot_text,
      TotalFluoroTime = total_fluoro_text
      
    )
  })
  
  output$metadata_left <- renderUI({
    
    meta <- metadata_info()
    
    tags$table(
      class = "table table-condensed metadata-table",
      
      tags$tr(
        tags$th("Procedure"),
        tags$td(meta$Procedure)
      ),
      
      tags$tr(
        tags$th("Clinical Finding"),
        tags$td(meta$Disease)
      ),
      
      tags$tr(
        tags$th("Sex"),
        tags$td(meta$Sex)
      ),
      
      tags$tr(
        tags$th("Age"),
        tags$td(meta$Age)
      ),
      
      tags$tr(
        tags$th("Dose Metric"),
        tags$td(meta$DoseMetric)
      ),
      
      tags$tr(
        tags$th("Input Dose"),
        tags$td(meta$DoseValue)
      )
    )
  })
  output$metadata_right <- renderUI({
    
    meta <- metadata_info()
    
    tags$table(
      class = "table table-condensed metadata-table",
      
      tags$tr(
        tags$th("Spectrum"),
        tags$td(meta$Spectrum)
      ),
      
      tags$tr(
        tags$th("Frame Rate"),
        tags$td(
          paste0(
            meta$FrameRate,
            " s⁻¹"
          )
        )
      ),
      
      tags$tr(
        tags$th("β Spot Factor"),
        tags$td(meta$BetaSpot)
      ),
      
      tags$tr(
        tags$th("Contrast Material"),
        tags$td(meta$ContrastMaterial)
      ),
      
  
      tags$tr(
        tags$th("Total Spot Films"),
        tags$td(meta$TotalSpotFilms)
      ),
      
      tags$tr(
        tags$th("Total Fluoro Time"),
        tags$td(meta$TotalFluoroTime)
      )
    )
  })
  

  # ---------------------------------------------------------------------------
  # TABLES
  # ---------------------------------------------------------------------------
  
  output$organs_table <- renderDT({
    
    req(
      input$gen_field_labels > 0
    )
    
    dose_matrix <- dose_per_field_org()
    
    if (
      !is.matrix(dose_matrix) ||
      nrow(dose_matrix) == 0
    ) {
      
      return(
        datatable(
          data.frame(
            Message = "No organ data for current selection",
            check.names = FALSE
          ),
          options = list(
            dom = "t"
          ),
          rownames = FALSE
        )
      )
    }
    
    output_data <- data.frame(
      Field = rownames(dose_matrix),
      as.data.frame(
        dose_matrix,
        stringsAsFactors = FALSE
      ),
      check.names = FALSE
    )
    
    numeric_columns <- vapply(
      output_data,
      is.numeric,
      logical(1)
    )
    
    output_data[numeric_columns] <- lapply(
      output_data[numeric_columns],
      function(x) {
        round(
          x,
          3
        )
      }
    )
    
    datatable(
      output_data,
      options = list(
        scrollX = TRUE,
        autoWidth = TRUE,
        dom = "t",
        paging = FALSE
      ),
      rownames = FALSE
    )
  })
  # ---------------------------------------------------------------------------
  # INTERACTIVE FIELD DOSE BY ORGAN
  # ---------------------------------------------------------------------------
  
  output$field_dose_plot <- plotly::renderPlotly({
    
    req(
      input$gen_field_labels > 0
    )
    
    dose_matrix <- dose_per_field_org()
    
    validate(
      need(
        is.matrix(dose_matrix) &&
          nrow(dose_matrix) > 0 &&
          ncol(dose_matrix) > 0,
        "No field-dose data are available for the current selection."
      )
    )
    
    # Effective Dose is excluded because it is measured in mSv,
    # while the organ-dose values are measured in mGy.
    organ_names <- setdiff(
      colnames(dose_matrix),
      "Effective Dose"
    )
    
    validate(
      need(
        length(organ_names) > 0,
        "No organ-dose columns are available."
      )
    )
    
    field_dose_df <- data.frame(
      Field = rep(
        rownames(dose_matrix),
        each = length(organ_names)
      ),
      
      Organ = rep(
        organ_names,
        times = nrow(dose_matrix)
      ),
      
      Dose = as.numeric(
        t(
          dose_matrix[
            ,
            organ_names,
            drop = FALSE
          ]
        )
      ),
      
      
      
      stringsAsFactors = FALSE
    )
    
    field_dose_df <- field_dose_df |>
      mutate(
        Field = factor(
          Field,
          levels = rownames(dose_matrix)
        ),
        
        Organ = factor(
          Organ,
          levels = organ_names
        ),
        
        Tooltip = paste0(
          "Field: ",
          Field,
          "<br>Organ: ",
          Organ,
          "<br>Dose: ",
          format(
            Dose,
            digits = 5,
            scientific = FALSE
          ),
          " mGy"
        )
      )
    
    field_dose_ggplot <- ggplot(
      field_dose_df,
      aes(
        x = Organ,
        y = Dose,
        color = Field,
        group = Field,
        text = Tooltip
      )
    ) +
      
      geom_line(
        linewidth = 0.5,
        alpha = 0.55,
        na.rm = TRUE
      ) +
      
      geom_point(
        size = 2,
        alpha = 0.55,
        na.rm = TRUE
      ) +
      
      labs(
        x = "Organ",
        y = "Dose (mGy)",
        color = "Field"
      ) +
      
      theme_minimal(
        base_size = 13
      ) +
      
      theme(
        plot.title = element_text(
          face = "bold",
          hjust = 0.5,
          size = 17
        ),
        
        axis.title.x = element_text(
          size = 14
        ),
        
        axis.title.y = element_text(
          size = 14
        ),
        
        axis.text.x = element_text(
          angle = 55,
          hjust = 1,
          vjust = 1,
          size = 11
        ),
        
        axis.text.y = element_text(
          size = 11
        ),
        
        legend.text = element_text(
          size = 11
        ),
        
        panel.grid.minor = element_blank(),
        
        plot.margin = margin(
          t = 2,
          r = 5,
          b = 5,
          l = 5
        )
        
        
      )
    
    plotly::ggplotly(
      field_dose_ggplot,
      tooltip = "text",
      dynamicTicks = TRUE
    ) |>
      
      plotly::layout(
        margin = list(
          l = 80,
          r = 40,
          b = 140,
          t = 20
        ),
        
        legend = list(
          orientation = "h",
          x = 0,
          y = -0.35
        ),
        
        hovermode = "closest"
      ) |>
      
      plotly::config(
        displaylogo = FALSE,
        responsive = TRUE
      )
  })
  
  output$fields_table <- renderDT({
    
    req(
      input$gen_field_labels > 0
    )
    
    dose_matrix <- dose_per_field_org()
    
    if (
      !is.matrix(dose_matrix) ||
      nrow(dose_matrix) == 0
    ) {
      
      return(
        datatable(
          data.frame(
            Message = "No data for current selection",
            check.names = FALSE
          ),
          options = list(
            dom = "t"
          ),
          rownames = FALSE
        )
      )
    }
    
    dose_sums <- colSums(
      dose_matrix,
      na.rm = TRUE
    )
    
    output_data <- data.frame(
      Organ = names(dose_sums),
      `Dose Sum` = as.numeric(dose_sums),
      check.names = FALSE
    )
    
    output_data[["Dose Sum"]] <- round(
      output_data[["Dose Sum"]],
      3
    )
    
    
    datatable(
      output_data,
      colnames = c(
        "Organ",
        "Dose (mGy)"
      ),
      options = list(
        scrollX = FALSE,
        autoWidth = TRUE,
        dom = "t",
        paging = FALSE,
        ordering = TRUE,
        info = FALSE
      ),
      rownames = FALSE
    )
    
  })
  
  # ---------------------------------------------------------------------------
  # ORGAN DOSE BAR CHART
  # ---------------------------------------------------------------------------
  
  output$organ_dose_plot <- renderPlot(
    {
    
    req(
      input$gen_field_labels > 0
    )
    
    dose_matrix <- dose_per_field_org()
    
    validate(
      need(
        is.matrix(dose_matrix) &&
          nrow(dose_matrix) > 0,
        "No organ dose data available."
      )
    )
    
    dose_sums <- colSums(
      dose_matrix,
      na.rm = TRUE
    )
    
    dose_df <- data.frame(
      Organ = names(dose_sums),
      Dose = as.numeric(dose_sums),
      stringsAsFactors = FALSE
    )
    
    dose_df <- dose_df |>
      arrange(desc(Dose))
    
    dose_df$Type <- ifelse(
      dose_df$Organ == "Effective Dose",
      "Effective Dose",
      "Organ Dose"
    )
    
    ggplot(
      dose_df,
      aes(
        x = reorder(Organ, Dose),
        y = Dose,
        fill = Type
      )
    ) +
      
      geom_col() +
      
      coord_flip() +
      
      scale_fill_manual(
        values = c(
          "Effective Dose" = "#F39C12",
          "Organ Dose" = "#3C8DBC"
        )
      ) +
      
      labs(
        x = NULL,
        y = "Dose (mGy)"
      ) +
      
      theme_minimal(base_size = 12) +
      
      theme(
        legend.title = element_blank(),
    
        axis.title.x = element_text(
          size = 14
        ),
        
        axis.title.y = element_text(
          size = 14
        ),
        
        axis.text.x = element_text(
          size = 12
        ),
        
        axis.text.y = element_text(
          size = 12,
          face = "bold"
        ),
        
        legend.text = element_text(
          size = 12
        ),
        
        panel.grid.minor = element_blank()
      )
    
  },
  width = "auto",
  height = 500,
  res = 96)
  
  output$dose_coeff_table <- renderDT({
    
    req(
      input$gen_field_labels > 0
    )
    
    coefficient_matrix <- dose_coeff_matrix()
    
    if (
      !is.matrix(coefficient_matrix) ||
      nrow(coefficient_matrix) == 0
    ) {
      
      return(
        datatable(
          data.frame(
            Message = paste(
              "No dose coefficient data",
              "for current selection"
            ),
            check.names = FALSE
          ),
          options = list(
            dom = "t"
          ),
          rownames = FALSE
        )
      )
    }
    
    output_data <- data.frame(
      Field = rownames(coefficient_matrix),
      as.data.frame(
        coefficient_matrix,
        stringsAsFactors = FALSE
      ),
      check.names = FALSE
    )
    
    numeric_columns <- vapply(
      output_data,
      is.numeric,
      logical(1)
    )
    
    output_data[numeric_columns] <- lapply(
      output_data[numeric_columns],
      function(x) {
        round(
          x,
          4
        )
      }
    )
    
    if (
      "Effective Dose" %in%
      names(output_data)
    ) {
      
      names(output_data)[
        names(output_data) ==
          "Effective Dose"
      ] <- paste0(
        "Effective Dose ",
        "(mSv/Gy·cm²)"
      )
    }
    
    datatable(
      output_data,
      options = list(
        scrollX = TRUE,
        autoWidth = TRUE,
        dom = "t",
        paging = FALSE
      ),
      rownames = FALSE
    )
  })
  
  # ---------------------------------------------------------------------------
  # EFFECTIVE DOSE COEFFICIENT BY FIELD
  # ---------------------------------------------------------------------------
  
  output$dose_coefficient_plot <- renderPlot({
    
    req(
      input$gen_field_labels > 0
    )
    
    coefficient_matrix <- dose_coeff_matrix()
    
    validate(
      need(
        is.matrix(coefficient_matrix) &&
          nrow(coefficient_matrix) > 0 &&
          "Effective Dose" %in% colnames(coefficient_matrix),
        paste(
          "No effective-dose coefficient data are available",
          "for the current selection."
        )
      )
    )
    
    effective_dose_values <- suppressWarnings(
      as.numeric(
        coefficient_matrix[
          ,
          "Effective Dose"
        ]
      )
    )
    
    coefficient_df <- data.frame(
      Field = rownames(coefficient_matrix),
      EffectiveDoseCoefficient = effective_dose_values,
      stringsAsFactors = FALSE
    ) |>
      filter(
        is.finite(EffectiveDoseCoefficient)
      ) |>
      mutate(
        Field = factor(
          Field,
          levels = rownames(coefficient_matrix)
        )
      )
    
    validate(
      need(
        nrow(coefficient_df) > 0,
        "No finite effective-dose coefficient values are available."
      )
    )
    
    ggplot(
      coefficient_df,
      aes(
        x = Field,
        y = EffectiveDoseCoefficient
      )
    ) +
      
      geom_col(
        fill = "#3C8DBC",
        width = 0.72
      ) +
      
      geom_text(
        aes(
          label = format(
            EffectiveDoseCoefficient,
            digits = 4,
            scientific = FALSE,
            trim = TRUE
          )
        ),
        vjust = -0.4,
        size = 5
      ) +
      
      scale_y_continuous(
        expand = expansion(
          mult = c(
            0,
            0.12
          )
        )
      ) +
      
      labs(
        x = "Field",
        y = expression(
          paste(
            "Effective Dose Coefficient (mSv/Gy",
            "\u00B7",
            cm^2,
            ")"
          )
        )
      ) +
      
      theme_minimal(
        base_size = 16
      ) +
      
      theme(
        axis.title.x = element_text(
          size = 16
        ),
        
        axis.title.y = element_text(
          size = 16
        ),
        
        axis.text.x = element_text(
          size = 14,
          face = "bold"
        ),
        
        axis.text.y = element_text(
          size = 14
        ),
        
        panel.grid.minor = element_blank(),
        
        panel.grid.major.x = element_blank()
      )
  })
  # ---------------------------------------------------------------------------
  # CSV EXPORT
  # ---------------------------------------------------------------------------
  
  output$export_csv <- downloadHandler(
    
    filename = function() {
      
      suffix <- switch(
        input$right_tabs,
        
        "Total Dose & Metadata" = "_total-dose",
        "Field Dose" = "_field-dose",
        "Dose Coefficient" = "_dose-coeff",
        
        "_export"
      )
      
      paste0(
        "tables",
        suffix,
        "_",
        format(
          Sys.time(),
          "%Y%m%d_%H%M%S"
        ),
        ".csv"
      )
    },
    
    content = function(file) {
      
      dose_matrix <- dose_per_field_org()
      
      if (
        identical(
          input$right_tabs,
          "Total Dose & Metadata"
        )
      ) {
        
        output_data <- if (
          is.matrix(dose_matrix) &&
          nrow(dose_matrix) > 0
        ) {
          
          dose_sums <- colSums(
            dose_matrix,
            na.rm = TRUE
          )
          
          result <- data.frame(
            Organ = names(dose_sums),
            Dose_mGy = as.numeric(dose_sums),
            check.names = FALSE
          )
          
          result$Dose_mGy <- round(
            result$Dose_mGy,
            4
          )
          
          result
          
        } else {
          
          data.frame(
            Message = "No data for current selection",
            check.names = FALSE
          )
        }
        
      } else if (
        identical(
          input$right_tabs,
          "Field Dose"
        )
      ) {
        
        output_data <- if (
          is.matrix(dose_matrix) &&
          nrow(dose_matrix) > 0
        ) {
          
          result <- data.frame(
            Field = rownames(dose_matrix),
            as.data.frame(
              dose_matrix,
              stringsAsFactors = FALSE
            ),
            check.names = FALSE
          )
          
          numeric_columns <- vapply(
            result,
            is.numeric,
            logical(1)
          )
          
          result[numeric_columns] <- lapply(
            result[numeric_columns],
            function(x) {
              round(
                x,
                4
              )
            }
          )
          
          result
          
        } else {
          
          data.frame(
            Message = "No organ data for current selection",
            check.names = FALSE
          )
        }
        
      } else if (
        identical(
          input$right_tabs,
          "Dose Coefficient"
        )
      ) {
        
        coefficient_matrix <- dose_coeff_matrix()
        
        output_data <- if (
          is.matrix(coefficient_matrix) &&
          nrow(coefficient_matrix) > 0
        ) {
          
          result <- data.frame(
            Field = rownames(coefficient_matrix),
            as.data.frame(
              coefficient_matrix,
              stringsAsFactors = FALSE
            ),
            check.names = FALSE
          )
          
          numeric_columns <- vapply(
            result,
            is.numeric,
            logical(1)
          )
          
          result[numeric_columns] <- lapply(
            result[numeric_columns],
            function(x) {
              round(
                x,
                4
              )
            }
          )
          
          if (
            "Effective Dose" %in%
            names(result)
          ) {
            
            names(result)[
              names(result) ==
                "Effective Dose"
            ] <- paste0(
              "EffectiveDose_",
              "mSv_per_Gy_cm2"
            )
          }
          
          result
          
        } else {
          
          data.frame(
            Message = paste(
              "No dose coefficient data",
              "for current selection"
            ),
            check.names = FALSE
          )
        }
        
      } else {
        
        output_data <- data.frame(
          Message = "No export available for this tab",
          check.names = FALSE
        )
      }
      
      utils::write.csv(
        output_data,
        file,
        row.names = FALSE
      )
    }
  )
}


# =============================================================================
# RUN APP
# =============================================================================

# Use this for normal local operation and deployment:
shinyApp(
  ui = ui,
  server = server
)

# If the RStudio gadget viewer is specifically needed instead,
# comment out shinyApp() above and uncomment these lines:
#
# viewer <- dialogViewer(
#   " ",
#   width = 3600,
#   height = 7800
# )
# 
# runGadget(
#   shinyApp(
#     ui = ui,
#     server = server
#   ),
#   viewer = viewer
# )
# 
