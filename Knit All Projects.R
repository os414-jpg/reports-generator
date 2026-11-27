library(rmarkdown)
library(readr)
library(dplyr)
library(lubridate)
library(stringr)

projects <- read.csv("/Users/olive/OneDrive - University of Cambridge/4C Evals/output/paper_summary_finalised_feb.csv")

project_info <- read.csv("/Users/olive/OneDrive - University of Cambridge/4C Evals/output/redd_projects_all.csv")

project_full <- merge(projects, project_info, by.x = "id", by.y = "vcs_id", all.x = TRUE)

project_full <- project_full %>%
  select(id, start_year.x, end, project_name) %>%
  distinct() %>%
  rename(end_year = end) %>%
  rename(start_year = start_year.x) %>%
  mutate(end_year = round(as.numeric(format(dmy(end_year), "%Y")) + 
                            ifelse(as.numeric(format(dmy(end_year), "%m")) >= 7, 1, 0)))

project_full$end_year[c(5, 7, 8, 9, 10, 16, 24, 29, 33)] <- c(2050, 2049, 2049, 2029, 2038, 2039, 2040, 2044, 2044)

projects <- project_full %>%
  mutate(project_name = sapply(project_name, function(x) {
    words <- str_split(x, " ")[[1]]
    words <- sapply(words, function(w) {
      if (w %in% c("REDD", "REDD+")) {
        w  # ← return the word unchanged
      } else {
        str_to_title(w)
      }
    })
    paste(words, collapse = " ")
  }))

failed_ids <- c()

output_dir <- "/Users/olive/OneDrive - University of Cambridge/4C Evals/website_v3"
existing_files <- list.files(output_dir, pattern = "\\.html$")
existing_ids <- gsub("^.+-(.+)\\.html$", "\\1", existing_files)


# Filter to unprocessed projects
projects <- projects  %>%
#  filter(!id %in% existing_ids) %>%
filter(id %in% c("1326"))

for (i in seq_len(nrow(projects))) {
  row <- projects[i, ]
  
  message("Rendering project: ", row$id)
  
  tryCatch({
    render(
      input = "/Users/olive/OneDrive - University of Cambridge/4C Evals/new_structure_reports.rmd",
      output_file = paste0(row$project_name,".html"),
      output_dir = "/Users/olive/OneDrive - University of Cambridge/4C Evals/website_v3",
      params = list(
        proj       = as.character(row$id),
        t0         = row$start_year,
        eval_year  = 2021,
        end_year = row$end_year,
        fullname   = row$project_name,
        input_dir  = "C:/Users/olive/OneDrive - University of Cambridge/4C Evals/input/project_geojsons",
        output_dir = "C:/Users/olive/OneDrive - University of Cambridge/4C Evals/output",
        shapefile_path        = NULL,
        country_path          = NULL,
        pairs_path            = NULL,
        carbon_density_path   = NULL,
        gedi_path             = NULL,
        additionality_path    = NULL,
        leakage_shapefile_path = NULL,
        leakage_path          = NULL,
        leakage_pairs_path    = NULL,
        verbose               = FALSE,
        branch                = "os414-modified-reports"
      ),
      envir = new.env()
    )
    message("✓ Done: ", row$id)
    
  }, error = function(e) {
    message("✗ Failed: ", row$id, " — ", e$message)
    failed_ids <<- c(failed_ids, row$id)  # <<- writes to the outer scope
  })
}

message("\nFinished. ", length(failed_ids), " project(s) failed.")
if (length(failed_ids) > 0) {
  message("Failed IDs: ", paste(failed_ids, collapse = ", "))
}
