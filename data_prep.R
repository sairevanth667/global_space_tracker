library(httr2)
library(jsonlite)
library(dplyr)

# 1. THE PAGINATION FUNCTION
get_batch_data <- function(start_url, pages = 15) {
  all_results <- list()
  next_url <- start_url
  
  for (i in 1:pages) {
    if (is.null(next_url)) break
    message("Fetching Page ", i, "...")
    resp <- request(next_url) %>% req_perform() %>% resp_body_json(simplifyVector = TRUE)
    all_results[[length(all_results) + 1]] <- resp$results
    next_url <- resp[['next']]
    Sys.sleep(1) # Safety first
  }
  
  return(list(data = bind_rows(all_results) %>% jsonlite::flatten(), next_url = next_url))
}

# 2. RUN INITIAL FETCH (1,500 rows)
initial_url <- "https://ll.thespacedevs.com/2.3.0/launches/?limit=100"
initial_fetch <- get_batch_data(initial_url, 15)

# 3. SAVE DATA & STATE
saveRDS(initial_fetch$data, "master_raw.rds")
saveRDS(initial_fetch$next_url, "fetch_state.rds")


master_raw <- readRDS("master_raw.rds")


rockets_df <- master_raw %>%
  select(
    Rockets_id = rocket.configuration.id,
    Rockets_name = rocket.configuration.full_name
  ) %>%
  distinct()


saveRDS(rockets_df, "rockets_df.rds")


# Pads DF # 

pads_df <- master_raw %>%
  select(
    Pads_id = pad.id,
    Pad_name = pad.name,
    Latitude = pad.latitude,
    Longitude = pad.longitude
  ) %>%
  distinct()

# Save as RDS File # 

saveRDS(pads_df, "pads_df.rds")
