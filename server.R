library(shiny)
library(httr)
library(jsonlite)
library(xml2)

# Server
server <- function(input, output) {
  
  study_data <- reactiveVal(NULL)        # Holds raw JSON for download
  study_nct_id <- reactiveVal(NULL)      # Holds retrieved study identifier
  trial_description <- reactiveVal(NULL) # Holds trial summary text
  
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
      title <- data$protocolSection$identificationModule$briefTitle
      official_title <- data$protocolSection$identificationModule$officialTitle
      status <- data$protocolSection$statusModule$overallStatus
      org <- data$protocolSection$identificationModule$organization$fullName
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
      
      # Step 1: Generate the text for summarization
      # full_text <- paste(title, official_title, condition, sep = ". ")
      
      # Step 1: Generate richer context for summarization
      brief_summary <- data$protocolSection$descriptionModule$briefSummary
      eligibility_criteria <- data$protocolSection$eligibilityModule$eligibilityCriteria
      
      # Ensure any NULL values are converted to empty string
      brief_summary <- ifelse(is.null(brief_summary), "", brief_summary)
      eligibility_criteria <- ifelse(is.null(eligibility_criteria), "", eligibility_criteria)
      
      full_text <- paste(
        title,
        official_title,
        condition,
        substr(data$protocolSection$descriptionModule$briefSummary, 1, 500),
        substr(data$protocolSection$eligibilityModule$eligibilityCriteria, 1, 500),
        sep = ". "
      )
      
      # Step 2: Call the summarizer with a progress indicator
      # summary_text <- withProgress(message = "Summarizing trial...", {
      #   summarize_text(full_text)
      # })
      output$trial_ui <- renderUI({
        tagList(
          h4("Trial Summary"),
          # p(summary_text),
          # tags$p(
          #   "Summary generated using the BART (facebook/bart-large-cnn) model via ",
          #   tags$a(href = "https://huggingface.co/facebook/bart-large-cnn", target = "_blank", "Hugging Face"),
          #   style = "font-size: 0.9em; color: #666; margin-top: -10px;"
          # ),
          p(strong("Status:"), status),
          p(strong("Sponsor:"), org),
          p(strong("Start Date:"), start_date),
          p(strong("Condition(s):"), condition),
          p(strong("Trial Phase:"), phase),
          tags$details(
            tags$summary("More Info"),
            p("NCT ID: ", nct_id),
            if (!is.null(official_title)) p(strong("Official Title:"), official_title),
            p("Visit on ClinicalTrials.gov: ",
              tags$a(href = paste0("https://clinicaltrials.gov/study/", nct_id),
                     target = "_blank", "View Full Record"))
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
  
  
  # Observe click on summarize button
  # observeEvent(input$summarize_classic, {
  #   req(trial_description())
  #   
  #   summary <- summarize_text(trial_description())
  #   
  #   output$summary_ui <- renderUI({
  #     tagList(
  #       h4("Trial Summary (Generated)"),
  #       p(summary)
  #     )
  #   })
  # })
  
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
