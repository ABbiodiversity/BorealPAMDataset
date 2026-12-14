# Refresh the recording URLs and download the selected audio.
# For the full dataset, WILDTRAX_CONNECTION_SCRIPT must point to a private
# script that creates `con`. The KFN download uses the regular WildTrax API.
# Set dataset_group to "all" or "kfn" before running.

library(DBI)
library(RPostgres)
library(dplyr)
library(glue)
library(stringr)
library(wildrtrax)

canavian_dir <- "G:/Shared drives/ABMI_Acoustics/Datasets/CanAvian Dataset"
data_dir <- file.path(canavian_dir, "Data")
pipeline_dir <- file.path(canavian_dir, "BorealPAMDataset")
results_dir <- file.path(pipeline_dir, "results")
output_directory <- file.path(pipeline_dir, "audio")
wildrtrax_script <- "C:/Users/elly/Documents/ABMI/recognizers/Nature_Bioacoustics/login.R"
connection_script <- ""
dataset_group <- "all"
kfn_project_ids <- c(435, 520, 666, 3143, 3144)

raw_output_directory <- if (dataset_group == "kfn") {
  file.path(output_directory, "raw", "kfn")
} else {
  file.path(output_directory, "raw")
}
log_suffix <- if (dataset_group == "kfn") "_kfn" else ""

# Read the private backend connection only for a full-dataset refresh.
if (dataset_group == "all") {
  if (connection_script == "") {
    stop("Set WILDTRAX_CONNECTION_SCRIPT before running the full download.")
  }
  source(connection_script)
} else {
  source(wildrtrax_script)
}

# Read in output from Script 6.
load(file.path(results_dir, "boreal_pam_dataset.RData"))
dir.create(output_directory, recursive = TRUE, showWarnings = FALSE)

################################################################################
# 1. Get list of recording IDs ----
recordings_selected <- dataset_filter

if (dataset_group == "kfn") {
  recordings_selected <- recordings_selected %>%
    filter(project_id %in% kfn_project_ids)
}

recording_ids <- unique(recordings_selected$recording_id)

# Credentials are set outside this repository.
wt_auth()

################################################################################
# 2. Generate new recording URLs from the recording IDs ----
if (dataset_group == "kfn") {
  recording_reports <- lapply(kfn_project_ids, function(project_id) {
    wt_download_report(
      project_id = project_id,
      sensor_id = "ARU",
      reports = "recording"
    )
  })

  recordings_download <- bind_rows(recording_reports) %>%
    filter(recording_id %in% recording_ids) %>%
    mutate(
      recording_date_time = as.POSIXct(recording_date_time, tz = "UTC"),
      location = str_replace_all(location, ":", ".")
    )
} else {
  recordings_download <- dbGetQuery(
    con,
    paste0(
      "
      SELECT
          a.*,
          l.location_name,
          l.location_organization_id AS organization_id,
          aru.get_recording_url(
              storage_id,
              storage_aru_name,
              storage_is_aws,
              recording_id,
              recording_uuid,
              recording_file_type
          ) AS url
      FROM aru.recording a
      JOIN common.lu_storage
          ON a.recording_storage_id = storage_id
      JOIN common.location l
          ON a.recording_location_id = l.location_id
      WHERE a.recording_id IN (",
      paste(recording_ids, collapse = ", "),
      ")
      "
    )
  ) %>%
    mutate(recording_date = format(recording_date, "%Y-%m-%d %H:%M:%S")) %>%
    rename(
      recording_url = url,
      location = location_name
    ) %>%
    mutate(
      recording_date_time = as.POSIXct(
        recording_date,
        format = "%Y-%m-%d %H:%M:%S",
        tz = "UTC"
      ),
      location = str_replace_all(location, ":", ".")
    )
}

################################################################################
# 3. Divide download list into chunks ----
# Number of download subsets.
n_chunks <- min(4, nrow(recordings_download))

# Create grouping index.
groups <- cut(
  seq_len(nrow(recordings_download)),
  breaks = n_chunks,
  labels = FALSE
)

# Split into list of dataframes.
recording_list <- split(recordings_download, groups)

################################################################################
# 4. Download recordings and capture success/failure ----
download_results <- lapply(seq_along(recording_list), function(i) {
  subset_directory <- file.path(
    raw_output_directory,
    paste0("subset", i)
  )
  dir.create(subset_directory, recursive = TRUE, showWarnings = FALSE)

  wt_download_media(
    recording_list[[i]],
    output = subset_directory,
    type = "recording"
  )
})

################################################################################
# 5. Combine results and identify failures ----
all_results <- unlist(download_results, use.names = FALSE)

result_df <- tibble(raw = all_results) %>%
  mutate(
    success = str_detect(raw, "^Downloaded to"),
    file_path = if_else(
      success,
      str_remove(raw, "^Downloaded to "),
      NA_character_
    ),
    recording_id = case_when(
      success ~ str_remove(
        basename(file_path),
        regex("\\.(flac|mp3)$", ignore_case = TRUE)
      ),
      str_detect(raw, "recording_id") ~
        str_replace(raw, ".*recording_id\\s*", ""),
      TRUE ~ NA_character_
    )
  )

failure_df <- result_df %>%
  filter(!success)

write.csv(
  result_df,
  file.path(
    output_directory,
    paste0("audio_download_log", log_suffix, ".csv")
  ),
  row.names = FALSE
)
write.csv(
  failure_df,
  file.path(
    output_directory,
    paste0("audio_download_failures", log_suffix, ".csv")
  ),
  row.names = FALSE
)

