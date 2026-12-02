library(rvest)
library(tidyverse)
library(xml2)
library(chromote)

# Define the target URL
#   The date might have a dash, or maybe not. The day may have a leading zero, or maybe not.
# url <- "https://www.houstonhealth.org/services/pollen-mold/houston-pollen-mold-count-thursday-october-292026"

url_base <- "https://www.houstonhealth.org/services/pollen-mold/"

#   Scrape the top page for the newest url to the daily report

b <- ChromoteSession$new()
# 
b$parent$is_alive()

# Navigate and wait for page load
b$go_to(url_base)
Sys.sleep(2)

# Wait up to ~10 seconds for document to finish loading
for (i in seq_len(20)) {
  ready <- b$Runtime$evaluate("document.readyState")$result$value
  if (identical(ready, "complete")) break
  Sys.sleep(0.5)
}

# Extra pause for client-side content if needed
Sys.sleep(2)

outer_html <- b$Runtime$evaluate("document.documentElement.outerHTML")$result$value
rendered_html <- read_html(outer_html)

b$close()

latest_report_url <- rendered_html |>
  html_elements("a") |>
  (\(nodes) {
    tibble(
      link_text = str_squish(html_text2(nodes)),
      href = as.character(html_attr(nodes, "href"))
    )
  })() |>
  filter(
    !is.na(href),
    str_detect(str_to_lower(href), "houston-pollen-mold-count")
  ) |>
  mutate(full_url = xml2::url_absolute(href, url_base)) |>
  slice(1) |>
  pull(full_url)

latest_report_url

#####################

savepath <- "/home/ajackson/Dropbox/Rprojects/Curated_Data_Files/PollenAndMold/raw/"

###################################
####      Read in the url
rate <- rate_backoff(pause_base = 1, max_times = 3)
safe_read_html <- safely(insistently(read_html, rate = rate))

attempts <- map(latest_report_url, safe_read_html)
result_1 <- map(attempts, "result")
error_1  <- map(attempts, "error")

# Keep only successful xml_document results
valid_docs <- compact(result_1)

if (length(valid_docs) == 0) {
  message("No valid HTML fetched. Error message:")
  print(error_1[[1]]$message)
} else {
  doc <- valid_docs[[1]]
  # Extract text safely from actual nodes only
  page_text <- doc |>
    html_elements("body") |>
    html_text2()
}

#   Summaries

# Accurate extraction using regular expressions
extract_metric <- function(text, category) {
  # Regex to find the category and pull the next two distinct words/numbers
  pattern <- paste0(category, "\\s*\\n?\\s*([A-Za-z]+)\\s*\\n?\\s*([0-9,]+)")
  matches <- str_match(text, pattern)
  
  tibble(
    Category = category,
    Status   = matches[1, 2],
    Value    = as.numeric(gsub(",", "", matches[1, 3]))
  )
}

# Run the extraction for each primary group
tree_summary  <- extract_metric(page_text, "TREE POLLEN")
weed_summary  <- extract_metric(page_text, "WEED POLLEN")
grass_summary <- extract_metric(page_text, "GRASS POLLEN")
mold_summary  <- extract_metric(page_text, "MOLD SPORES")

# Combine into a clean summary table
summary_table <- bind_rows(tree_summary, weed_summary, grass_summary, mold_summary)


# 1. Scrape the detailed list items (contains the raw breakdown strings)
raw_list_items <- valid_docs[[1]] %>% 
  html_nodes("li") %>% 
  html_text(trim = TRUE)

# 2. Filter and structure the data using text processing
pollen_data <- tibble(raw_text = raw_list_items) %>%
  # Filter only rows that contain the separator ":"
  filter(str_detect(raw_text, ":")) %>%
  # Split the text into Type and Count components
  separate(raw_text, into = c("Type", "Count"), sep = ":\\s*") %>%
  # Idiots.  Some sort of non-printing trash in the fields
  mutate(Count = str_remove(Count, "\\W")) |> 
  # Convert counts to integers (removing any formatting commas)
  mutate(Count = as.numeric(str_remove_all(Count, ","))) %>%
  # get rid of superfluous lines
  filter_out(str_detect(Type, "Call Center|Emergency"))

# Add tree, weed, or mold designation

pollen_data <- pollen_data |> 
  mutate(
    # Create a cumulative sum group ID based on occurrences of "Other"
    group_id = lag(cumsum(str_detect(Type, "Other")), default=0),
    
    # Assign the Class based on the group ID
    Class = case_when(
      group_id == 0 ~ "Tree",
      group_id == 1 ~ "Weed",
      TRUE          ~ "Mold"
    )
  ) %>%
  select(-group_id) # Remove the temporary helper column

#   Print out heading and summary
print("----------------------------------\n")
print(now())

summary_table |> 
  print(n=Inf)

saveRDS(summary_table, paste0(savepath, "Summary_", today(), ".rds"))

# Print out the structured table of non-zero counts
pollen_data %>% 
  filter(Count > 0) %>% 
  print(n = Inf)

saveRDS(pollen_data, paste0(savepath, "Details_", today(), ".rds"))

