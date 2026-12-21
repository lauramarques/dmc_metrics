# This script downloads view and download data from Zenodo OER

library(httr2)
library(dplyr)
library(stringr)
library(rlang)

# Download multiple resources from Zenodo ----

# Before downloading the metrics, get the metadata of the existing resources available in the OER Zenodo Community
# Please keep in mind that the code may fail when the connection to Zenodo drops intermittently.

community_id <- "eth-domain-oer-rdm"

base_url <- "https://zenodo.org/api/records/"

all_records <- list()
page <- 1
batch_size <- 10

repeat {
  
  response <- request(base_url) |>
    req_url_query(
      communities = community_id,
      size = batch_size,
      page = page
    ) |>
    req_timeout(120) |>
    req_perform()
  
  data <- resp_body_json(response)
  hits <- data$hits$hits
  
  if (length(hits) == 0) break
  
  batch <- lapply(hits, function(x) {
    
    # Extract affiliations only
    creators <- x$metadata$creators
    
    affiliations <- unlist(lapply(creators, function(a) {
      a$affiliation
    }))
    
    affiliations <- unique(affiliations)
    
    if (length(affiliations) == 0) {
      affiliations <- NA_character_
    }
    
    data.frame(
      title = x$metadata$title %||% NA_character_,
      concept_doi = x$conceptdoi %||% NA_character_,
      version_doi = x$doi %||% NA_character_,
      resource_type = x$metadata$resource_type$title %||%
        NA_character_,
      affiliations = paste(affiliations, collapse = "; "),
      stringsAsFactors = FALSE
    )
  })
  
  all_records <- append(all_records, batch)
  
  message("Retrieved ", length(all_records), " records")
  
  if (length(hits) < batch_size) break
  
  page <- page + 1
  Sys.sleep(2)
}

# Combine results
results_oer_zenodo <- bind_rows(all_records)

# Export to Downloads
write.csv(
  results_oer_zenodo,
  "~/Downloads/results_oer_zenodo.csv",
  row.names = FALSE,
  fileEncoding = "UTF-8"
)

# This resources should be the same as the ones registered on the Zenodo Submission Tracking file
# Updated versions of this file are being saved under the name zenodo_oer_[DATE].csv each time Zenodo metrics are downloaded. 

# Download views and downloads from Zenodo ----

zenodo_oer <- read.csv("data/zenodo/zenodo_oer_21-12-2026.csv")

# Keep accepted resources and extract Zenodo record IDs
zenodo_oer <- zenodo_oer |>
  filter(status == "accepted") |>
  mutate(
    resource_id = str_extract(doi, "\\d+$"),
    resource_id = as.integer(resource_id)
  )

resource_id <- unique(zenodo_oer$resource_id)

# Function to retrieve metrics for one resource
get_zenodo_metrics <- function(id) {
  
  response <- request(
    paste0("https://zenodo.org/api/records/", id)
  ) |>
    req_timeout(120) |>
    req_retry(
      max_tries = 5,
      backoff = ~ 2
    ) |>
    req_perform()
  
  data <- resp_body_json(response)
  
  data.frame(
    resource_id = id,
    title = data$metadata$title %||% NA_character_,
    views = data$stats$unique_views %||% NA_real_,
    downloads = data$stats$unique_downloads %||% NA_real_,
    stringsAsFactors = FALSE
  )
}

# Retrieve metrics for all resources
all_metrics <- list()

for (i in seq_along(resource_id)) {
  
  id <- resource_id[i]
  
  message(
    "Retrieving resource ", i, " of ", length(resource_id),
    " (ID: ", id, ")"
  )
  
  all_metrics[[i]] <- tryCatch(
    get_zenodo_metrics(id),
    error = function(e) {
      message("Failed for resource ", id, ": ",
              conditionMessage(e))
      
      data.frame(
        resource_id = id,
        title = NA_character_,
        views = NA_real_,
        downloads = NA_real_
      )
    }
  )
  
  Sys.sleep(2)
}

# Combine metrics
df <- bind_rows(all_metrics)

# Retry failed resources
df_17786699 <- get_zenodo_metrics(17786699)
df_17984880 <- get_zenodo_metrics(17984880)
df_20759580 <- get_zenodo_metrics(20759580)
df_22879565 <- get_zenodo_metrics(22879565)
df_23035481 <- get_zenodo_metrics(23035481)
df_23340590 <- get_zenodo_metrics(23340590)
df_25320756 <- get_zenodo_metrics(25320756)

# Combine all metrics
df <- bind_rows(
  all_metrics,
  df_17786699,
  df_17984880,
  df_20759580,
  df_22879565,
  df_23035481,
  df_23340590,
  df_25320756
)

# Join metrics with tracking information
df_zenodo <- df |>
  left_join(zenodo_oer, by = "resource_id") |>
  select(-any_of(c(
    "resource_title", "doi", "authors", "status"
  ))) |>
  filter(!is.na(views) & !is.na(downloads))

# Check for remaining failed downloads
df_zenodo |>
  filter(is.na(views) | is.na(downloads))

#failed_ids <- c(17786699, 17984880, 20759580, 22879565, 23035481, 23340590, 25320756)

#df_retry <- bind_rows(
#  lapply(failed_ids, get_zenodo_metrics)
#)

# Export results
write.csv(
  df_zenodo,
  paste0(
    "data/zenodo/zenodo_downloads_",
    format(Sys.Date(), "%d-%m-%Y"),
    ".csv"
  ),
  row.names = FALSE,
  fileEncoding = "UTF-8"
)

