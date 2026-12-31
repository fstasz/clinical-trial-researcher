# ui.R
library(shiny)
library(bslib)

ui <- fluidPage(
  tags$head(
    tags$link(rel = "stylesheet", type = "text/css", href = "style.css")
  ),
  theme = bs_theme(
    version = 5,
    bootswatch = "flatly",
    primary = "#0066cc",
    base_font = font_google("Inter"),
    heading_font = font_google("Fira Sans")
  ),
  
  titlePanel("CTR — Clinical Trial Researcher"),
  
  sidebarLayout(
    sidebarPanel(
      h4("NCT Lookup"),

      textInput("nct_id", "Enter NCT ID:", value = "NCT04381936"),

      actionButton("fetch", "🔍 Fetch Trial", class = "btn-primary"),

      br(),
      br(),

      p("An NCT ID is a unique identifier assigned to a clinical study registered with ClinicalTrials.gov."),

      p(
        "Don't know the NCT ID?",
        tags$a(
          href = "https://clinicaltrials.gov/",
          target = "_blank",
          rel = "noopener noreferrer",
          "Search ClinicalTrials.gov"
        ),
        "to find a study of interest. Locate the study's NCT ID and enter it above."
      )
    ),
    
    mainPanel(
      uiOutput("trial_ui")
    )
  )
)
