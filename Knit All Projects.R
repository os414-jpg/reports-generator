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








# Get all folders named with numbers only
all_project_folders <- list.dirs("/Users/olive/OneDrive - University of Cambridge/4C Evals/output/", full.names = FALSE, recursive = FALSE)
numeric_folders <- all_project_folders[grepl("^[0-9]+$", all_project_folders)]

# Find ones not in the projects data frame
missing_projects <- numeric_folders[!numeric_folders %in% as.character(projects$id)]

print(missing_projects)

missing_projects_df <- data.frame(
  id = sort(as.numeric(missing_projects)),
  project_name = c("The Kasigau Corridor REDD Project – Phase I Rukinga Sanctuary", ""),
  start = as.Date(c()),
  end = as.Date(NA)
)







library(rmarkdown)

# ---- Paths ----------------------------------------------------------------
source_dir <- "/Users/olive/OneDrive - University of Cambridge/4C Evals"
rmd_path   <- file.path(source_dir, "New Structure reports.rmd")

# Local working copy — clean line endings, no OneDrive sync involved
work_dir      <- file.path(tempdir(), "4C_render")
dir.create(work_dir, showWarnings = FALSE, recursive = TRUE)
local_rmd     <- file.path(work_dir, "New Structure reports.rmd")

# ---- One-time setup: normalize line endings + copy resource files ---------

# Strip all CR bytes (0x0D) so only LF remains — fixes the pandoc
# "character that cannot start any token" YAML error caused by mixed
# CRLF/LF line endings
raw <- readBin(rmd_path, what = "raw", n = file.info(rmd_path)$size)
raw_clean <- raw[raw != as.raw(0x0d)]
writeBin(raw_clean, local_rmd)

# Sanity check — should print a clean YAML header with no weirdness
cat("---- Cleaned header preview ----\n")
cat(readLines(local_rmd, n = 25, warn = FALSE), sep = "\n")
cat("\n---------------------------------\n")

# Copy any resource_files (referenced relatively from the .rmd) into the
# same working dir so they still resolve correctly
resource_files <- c("logo.png", "styles.css")
for (f in resource_files) {
  src <- file.path(source_dir, f)
  if (file.exists(src)) {
    file.copy(src, file.path(work_dir, f), overwrite = TRUE)
  } else {
    warning("Resource file not found, skipping: ", src)
  }
}

# ---- Render loop ------------------------------------------------------------

output_dir <- file.path(source_dir, "website_v2")
failed_ids <- c()

for (i in seq_len(nrow(projects))) {
  row <- projects[i, ]
  
  message("Rendering project: ", row$id)
  
  tryCatch({
    render(
      input       = local_rmd,
      output_file = paste0(row$project_name, ".html"),
      output_dir  = output_dir,
      params = list(
        proj       = as.character(row$id),
        t0         = row$start_year,
        eval_year  = 2021,
        end_year   = row$end_year,
        fullname   = row$project_name,
        input_dir  = "C:/Users/olive/OneDrive - University of Cambridge/4C Evals/input/project_geojsons",
        output_dir = "C:/Users/olive/OneDrive - University of Cambridge/4C Evals/output",
        shapefile_path         = NULL,
        country_path           = NULL,
        pairs_path             = NULL,
        carbon_density_path    = NULL,
        gedi_path              = NULL,
        additionality_path     = NULL,
        leakage_shapefile_path = NULL,
        leakage_path           = NULL,
        leakage_pairs_path     = NULL,
        verbose                = FALSE,
        branch                 = "os414-modified-reports"
      ),
      envir = new.env()
    )
    message("✓ Done: ", row$id)
    
  }, error = function(e) {
    message("✗ Failed: ", row$id, " — ", e$message)
    failed_ids <<- c(failed_ids, row$id)
  })
}

# ---- Summary ----------------------------------------------------------------
if (length(failed_ids) > 0) {
  message("\nFailed project IDs: ", paste(failed_ids, collapse = ", "))
} else {
  message("\nAll projects rendered successfully.")
}




























library(arrow)

k_1 <- read_parquet("C:/Users/olive/OneDrive - University of Cambridge/4C Evals/k_1.parquet")








# Fixing the Table

library(dplyr)
library(readr)

# path to output folder
base_path <- r"(C:\Users\olive\Documents\4C Evals\output)"

results <- lapply(projects$id, function(proj_id) {
  
  # Get project metadata
  proj_info  <- projects[projects$id == proj_id, ]
  start_year <- proj_info$start_year
  
  # Build path and read additionality file
  add_path <- file.path(base_path, as.character(proj_id), "additionality.csv")
  
  if (!file.exists(add_path)) {
    message("File not found for project: ", proj_id)
    return(NULL)
  }
  
  add_data <- read_csv(add_path, show_col_types = FALSE)
  
  # Additionality in 2021
  add_2021 <- add_data %>%
    filter(year == 2021) %>%
    pull(additionality)
  
  add_2021 <- if (length(add_2021) == 0) NA else add_2021
  
  # Additionality per year from start_year to 2021
  add_per_year <- add_data %>%
    filter(year >= start_year & year <= 2021) %>%
    summarise(mean_additionality_per_year = mean(additionality, na.rm = TRUE)) %>%
    pull(mean_additionality_per_year)
  
  data.frame(
    id                      = proj_id,
    start_year              = start_year,
    additionality_2021      = add_2021,
    mean_additionality_per_year = add_per_year
  )
  
}) %>%
  bind_rows()

print(results) ### this has additionality 





read_project_data <- function(project_name, output_dir) {
  data_path <- file.path(output_dir, project_name)
  pairs_path <- file.path(data_path, "pairs")
  
  files_full <- list.files(pairs_path, pattern = "*.parquet", 
                           full.names = TRUE, recursive = FALSE)
  files_full <- files_full[!grepl("matchless", files_full)]
  files_short <- basename(files_full)
  
  # Read all parquets into a list and use bind_rows to handle mismatched columns
  parquet_list <- lapply(seq_along(files_full), function(i) {
    f <- read_parquet(files_full[i])
    f$idpair <- as.factor(files_short[i])
    f
  })
  paired_raw_tbl <- bind_rows(parquet_list)
  paired_raw_tbl$idid <- seq_len(nrow(paired_raw_tbl))
  
  project <- paired_raw_tbl[, c(grep("^k", names(paired_raw_tbl), value = TRUE), "idpair", "idid")]
  cf      <- paired_raw_tbl[, c(grep("^s", names(paired_raw_tbl), value = TRUE), "idpair", "idid")]
  colnames(cf) <- colnames(project)
  
  project$type <- "Project"
  cf$type      <- "Counter Factual"
  
  data <- bind_rows(project, cf)
  colnames(data)[1:(ncol(data) - 3)] <- substr(colnames(data)[1:(ncol(data) - 3)], 3, 
                                               nchar(colnames(data)[1:(ncol(data) - 3)]))
  data
}

project_ids <- projects$id

all_data <- lapply(project_ids, read_project_data, 
                   output_dir = "C:/Users/olive/OneDrive - University of Cambridge/4C Evals/output")
names(all_data) <- project_ids



# make sure projects df has matching names
# assumes projects has columns: ids, start_year

# from the reports

get_luc_timeseries <- function(data,t0,tend,
                               additionality=TRUE){
  years_list <- seq(t0,tend)
  df <- data.frame(matrix(ncol=4,nrow=8*length(years_list)))
  colnames(df) <- c('year','type','luc','percentage')
  counter <- 1
  for(year in years_list) {
    for(i in seq (1:4)) {
      if (additionality==TRUE){
        for(type_value in c('Project','Counter Factual')) {
          total <- data %>% filter(type == type_value) %>% nrow()
          no_class_i <- data %>% filter(type == type_value & .data[[paste0('luc_',year)]]==i) %>% nrow()
          prop <- no_class_i/total
          df[counter,1] <- year
          df[counter,2] <- type_value
          df[counter,3] <- i
          df[counter,4] <- prop*100
          counter <- counter+1
        }
      } else {
        for(type_value in c('Buffer','Counter Factual')) {
          total <- data %>% filter(type == type_value) %>% nrow()
          no_class_i <- data %>% filter(type == type_value & .data[[paste0('luc_',year)]]==i) %>% nrow()
          prop <- no_class_i/total
          df[counter,1] <- year
          df[counter,2] <- type_value
          df[counter,3] <- i
          df[counter,4] <- prop*100
          counter <- counter+1
        }
      }
    }
  }
  return(drop_na(df))
}

project_ids <- as.character(projects$id)


luc_timeseries_all <- lapply(project_ids, function(id) {
  data <- all_data[[id]]
  t0   <- projects$start_year[projects$id == as.integer(id)]
  tend <- 2021
  get_luc_timeseries(data = data, t0 = t0, tend = tend, additionality = TRUE)
})

names(luc_timeseries_all) <- project_ids

undisturbed_diff <- lapply(project_ids, function(id) {
  df <- luc_timeseries_all[[id]]
  
  proj_2021 <- df$percentage[df$year == 2021 & df$luc == 1 & df$type == "Project"]
  cf_2021   <- df$percentage[df$year == 2021 & df$luc == 1 & df$type == "Counter Factual"]
  
  data.frame(
    project_id = id,
    project_pct = proj_2021,
    cf_pct      = cf_2021,
    difference  = proj_2021 - cf_2021
  )
})

undisturbed_diff <- bind_rows(undisturbed_diff)
print(undisturbed_diff) # per project difference in undisturbed forest in 2021


final <- read.csv("/Users/olive/paper_summary_final.csv")
final <- final %>% select(id, area)
final <- merge(final, undisturbed_diff, by.x = "id", by.y = "project_id", all.x = TRUE, na.rm=TRUE)
final <- merge(final, results, by.x = "id", by.y = "id", all.x = TRUE, na.rm=TRUE)
projects$proj_length <- 2021 - projects$start_year
final <- merge(final, projects %>% select(id, proj_length), by = "id", all.x = TRUE)

final$avoided_forest_loss <- final$area * (final$project_pct - final$cf_pct) / 100

final$avoided_forest_loss_per_year <- final$avoided_forest_loss / final$proj_length


final_website_table <- final %>%
  select(id, additionality_2021, mean_additionality_per_year, avoided_forest_loss, avoided_forest_loss_per_year)

write.csv(final_website_table, "/Users/olive/OneDrive - University of Cambridge/4C Evals/final_website_table.csv", row.names = FALSE)
