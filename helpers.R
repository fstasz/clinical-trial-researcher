
# helpers.R

# Helper to query PubMed using NCT ID
get_pubmed_articles <- function(nct_id, max_results = 5) {
  search_url <- "https://eutils.ncbi.nlm.nih.gov/entrez/eutils/esearch.fcgi"
  search_res <- GET(search_url, query = list(
    db = "pubmed",
    term = nct_id,
    retmode = "json",
    retmax = max_results
  ))
  
  if (status_code(search_res) != 200) return(NULL)
  pmids <- fromJSON(content(search_res, as = "text"))$esearchresult$idlist
  if (length(pmids) == 0) return(NULL)
  
  summary_url <- "https://eutils.ncbi.nlm.nih.gov/entrez/eutils/esummary.fcgi"
  summary_res <- GET(summary_url, query = list(
    db = "pubmed",
    id = paste(pmids, collapse = ","),
    retmode = "json"
  ))
  
  if (status_code(summary_res) != 200) return(NULL)
  summaries <- fromJSON(content(summary_res, as = "text"))$result
  summaries <- summaries[!(names(summaries) %in% "uids")]
  summaries
}

# Hugging Face call to Summarize Text
# summarize_text <- function(text) {
#   url <- "https://api-inference.huggingface.co/models/facebook/bart-large-cnn"
#   
#   # Set API token
#   hf_token <- Sys.getenv("HF_API_TOKEN")
#   
#   response <- httr::POST(
#     url,
#     body = list(inputs = text),
#     encode = "json",
#     httr::add_headers(Authorization = paste("Bearer", hf_token))
#   )
#   
#   print(paste("HF Token Loaded:", nzchar(hf_token)))
#   print(content(response, as = "text"))
#   
#   
#   result <- tryCatch(
#     httr::content(response, as = "parsed", type = "application/json"),
#     error = function(e) return(NULL)
#   )
#   
#   if (is.list(result) && length(result) > 0 && is.list(result[[1]]) && !is.null(result[[1]]$summary_text)) {
#     return(result[[1]]$summary_text)
#   }
#   
#   if (is.atomic(result)) {
#     return(paste("Hugging Face error:", paste(result, collapse = " ")))
#   }
#   
#   return("Unexpected API response. Try again later.")
# }



