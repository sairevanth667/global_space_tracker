# ====================================================================
# COSMOS ARCHIVE — data_prep.R
# Run this ONCE to fetch and persist all raw data from Launch Library 2
# ====================================================================

library(httr2)
library(jsonlite)
library(dplyr)

# --------------------------------------------------------------------
# CONFIG
# --------------------------------------------------------------------
BASE_URL     <- "https://ll.thespacedevs.com/2.3.0/launches/?limit=100&ordering=-net"
PAGES        <- 15    # 1,500 rows
DELAY_SECS   <- 1.2   # Polite rate limit buffer

# --------------------------------------------------------------------
# PAGINATED FETCH
# --------------------------------------------------------------------
get_batch_data <- function(start_url, pages = PAGES, delay = DELAY_SECS) {
  all_results <- list()
  next_url    <- start_url
  total_fetched <- 0
  
  for (i in seq_len(pages)) {
    if (is.null(next_url)) {
      message("[", i, "] No more pages.")
      break
    }
    
    message(sprintf("[%02d] Fetching: %s", i, substr(next_url, 1, 80)))
    
    resp <- tryCatch({
      request(next_url) %>%
        req_timeout(30) %>%
        req_retry(max_tries = 3, backoff = ~ 5) %>%
        req_perform() %>%
        resp_body_json(simplifyVector = TRUE)
    }, error = function(e) {
      message("  ERROR on page ", i, ": ", conditionMessage(e))
      return(NULL)
    })
    
    if (is.null(resp)) next
    
    batch <- resp$results
    all_results[[length(all_results) + 1]] <- batch
    total_fetched <- total_fetched + nrow(batch)
    message(sprintf("  -> %d rows (total: %d)", nrow(batch), total_fetched))
    
    next_url <- resp[["next"]]
    Sys.sleep(delay)
  }
  
  list(
    data     = bind_rows(all_results) %>% jsonlite::flatten(),
    next_url = next_url,
    total    = total_fetched
  )
}

# --------------------------------------------------------------------
# RUN FETCH
# --------------------------------------------------------------------
message("=== COSMOS ARCHIVE: DATA FETCH ===")
message(sprintf("Fetching up to %d pages × 100 = %d records...", PAGES, PAGES * 100))

fetch <- get_batch_data(BASE_URL)
master_raw <- fetch$data

message(sprintf("\n✓ Total raw rows: %d", nrow(master_raw)))
message(sprintf("✓ Columns: %d", ncol(master_raw)))

# Save state for incremental updates
saveRDS(master_raw,      "master_raw.rds")
saveRDS(fetch$next_url,  "fetch_state.rds")
message("✓ Saved: master_raw.rds, fetch_state.rds")

# --------------------------------------------------------------------
# BUILD DIMENSION TABLES
# --------------------------------------------------------------------

# Rockets dimension
rockets_df <- master_raw %>%
  select(
    Rockets_id   = rocket.configuration.id,
    Rockets_name = rocket.configuration.full_name
  ) %>%
  filter(!is.na(Rockets_id)) %>%
  distinct()

saveRDS(rockets_df, "rockets_df.rds")
message(sprintf("✓ Rockets dimension: %d unique rockets", nrow(rockets_df)))

# Launch Pads dimension
pads_df <- master_raw %>%
  select(
    Pads_id   = pad.id,
    Pad_name  = pad.name,
    Latitude  = pad.latitude,
    Longitude = pad.longitude,
    Country   = pad.country_code
  ) %>%
  filter(!is.na(Pads_id)) %>%
  distinct() %>%
  mutate(
    Latitude  = as.numeric(Latitude),
    Longitude = as.numeric(Longitude)
  )

saveRDS(pads_df, "pads_df.rds")
message(sprintf("✓ Pads dimension: %d unique pads", nrow(pads_df)))

# Run star schema processing
source("global.R")
process_raw_to_star_schema(master_raw)
message("✓ Star schema built: missions_df.rds, agencies_df.rds")

message("\n=== DATA PREP COMPLETE ===")
message("You can now run the Shiny app.")

