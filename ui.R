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
      actionButton("fetch", "🔍 Fetch Trial"),
    ),
    
    mainPanel(
      uiOutput("trial_ui")
    )
  )
)
