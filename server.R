library(shiny)
library(httr)
library(jsonlite)

# Server
server <- function(input, output) {
  
  study_data <- reactiveVal(NULL)        # Holds raw JSON for download
  study_nct_id <- reactiveVal(NULL)      # Holds retrieved study identifier
  
  observeEvent(input$fetch, {
    
    # Normalize input by removing surrounding whitespace
    # and converting the NCT identifier to uppercase.
    nct_id <- toupper(trimws(input$nct_id))
    
    # Validate the expected format: NCT followed by eight digits.
    if (!grepl("^NCT[0-9]{8}$", nct_id)) {
      
      # Clear previously retrieved study data and identifier.
      study_data(NULL)
      study_nct_id(NULL)
      
      # Display validation error.
      output$trial_ui <- renderUI({
        tagList(
          h4("Error"),
          p("Invalid NCT ID or failed to retrieve trial data from ClinicalTrials.gov.")
        )
      })
      
      # Remove the download button to prevent exporting stale data.
      output$download_button <- renderUI({ NULL })
      
      # Exit early to prevent an invalid HTTP request.
      return(invisible(NULL))
    }
    
    # Retrieve the study using the validated NCT identifier.
    url <- paste0("https://clinicaltrials.gov/api/v2/studies/", nct_id)
    
    res <- GET(url)
    if (status_code(res) == 200) {
      raw_json <- content(res, as = "text", encoding = "UTF-8")
      data <- fromJSON(raw_json, flatten = TRUE)

      # Store the retrieved study data and its identifier.
      study_data(raw_json)
      study_nct_id(data$protocolSection$identificationModule$nctId)
      
      # Parse core fields
      brief_summary <- data$protocolSection$descriptionModule$briefSummary
      title <- data$protocolSection$identificationModule$briefTitle
      official_title <- data$protocolSection$identificationModule$officialTitle
      status <- data$protocolSection$statusModule$overallStatus
      sponsor <- data$protocolSection$sponsorCollaboratorsModule$leadSponsor$name
      # Normalize trial phases into a single display string.
      phase <- paste(data$protocolSection$designModule$phases, collapse = " / ")
      start_date <- data$protocolSection$statusModule$startDateStruct$date
      condition <- paste(data$protocolSection$conditionsModule$conditions, collapse = ", ")
      
      # Fetch related publications
      pubmed_url <- paste0("https://eutils.ncbi.nlm.nih.gov/entrez/eutils/esearch.fcgi?",
                           "db=pubmed&term=", nct_id, "&retmode=json")
      pubmed_res <- GET(pubmed_url)
      pubmed_data <- fromJSON(content(pubmed_res, as = "text"))
      
      pmids <- pubmed_data$esearchresult$idlist
      pubs <- NULL
      
      if (length(pmids) > 0) {
        summary_url <- paste0("https://eutils.ncbi.nlm.nih.gov/entrez/eutils/esummary.fcgi?",
                              "db=pubmed&id=", paste(pmids, collapse = ","),
                              "&retmode=json")
        summary_res <- GET(summary_url)
        summary_data <- fromJSON(content(summary_res, as = "text"))
        pubs <- summary_data$result[names(summary_data$result) != "uids"]
      }
      
      # Render study details and related publications.
      output$trial_ui <- renderUI({
        tagList(
          h4("Trial Summary"),

          if (!is.null(brief_summary)) p(brief_summary),

          if (!is.null(official_title)) p(strong("Official Title:"), official_title),

          p(strong("Start Date:"), start_date),
          p(strong("Status:"), status),
          p(strong("Sponsor:"), sponsor),
          p(strong("Condition(s):"), condition),
          p(strong("Trial Phase:"), phase),

          p("Visit on ClinicalTrials.gov: ",
            tags$a(
              href = paste0("https://clinicaltrials.gov/study/", nct_id),
              target = "_blank",
              "View Full Record"
            )
          ),
          tags$details(
            tags$summary("View Related Publications from PubMed"),
            if (!is.null(pubs) && length(pubs) > 0) {
              lapply(pubs, function(p) {
                tags$div(
                  tags$b(p$title),
                  br(),
                  paste("Journal:", p$fulljournalname),
                  br(),
                  paste("Date:", p$pubdate),
                  br(),
                  tags$a(href = paste0("https://pubmed.ncbi.nlm.nih.gov/", p$uid),
                         target = "_blank", "View on PubMed"),
                  tags$hr()
                )
              })
            } else {
              p("No related publications found for this trial.")
            }
          ),
          uiOutput("download_button")
        )
      })
      
      output$download_button <- renderUI({
        req(study_data())
        downloadButton("download_json", "📁 Export Study JSON")
      })
      
    } else {
      # Clear previously retrieved study data and identifier.
      study_data(NULL)
      study_nct_id(NULL)
      output$trial_ui <- renderUI({
        tagList(
          h4("Error"),
          p("Invalid NCT ID or failed to retrieve trial data from ClinicalTrials.gov.")
        )
      })
      output$download_button <- renderUI({ NULL })
    }
  })
  
  # Export the retrieved study as raw JSON.
  output$download_json <- downloadHandler(
    filename = function() {
      # Use the retrieved study identifier rather than current input.
      nct_id <- req(study_nct_id())
      paste0(nct_id, "_study.json")
    },
    content = function(file) {
      raw_json <- req(study_data())
      writeLines(raw_json, file)
    }
  )
}
