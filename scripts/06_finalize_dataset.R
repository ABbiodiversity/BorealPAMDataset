# Combine the three selected datasets, apply manual review and partner
# exclusions, reconcile ECCC-EB identifiers, and save the final dataset.

library(dplyr)
library(lubridate)

canavian_dir <- "G:/Shared drives/ABMI_Acoustics/Datasets/CanAvian Dataset"
data_dir <- file.path(canavian_dir, "Data")
pipeline_dir <- file.path(canavian_dir, "BorealPAMDataset")
input_dir <- file.path(pipeline_dir, "inputs")
intermediate_dir <- file.path(pipeline_dir, "intermediate")
results_dir <- file.path(pipeline_dir, "results")

selected_main_file <- file.path(
  intermediate_dir,
  "selected_dataset_main.RData"
)
selected_cwspra_file <- file.path(
  intermediate_dir,
  "selected_dataset_cws_pra.RData"
)
selected_kfn_file <- file.path(
  intermediate_dir,
  "selected_dataset_kfn.RData"
)
ratings_file <- file.path(
  data_dir,
  "Rating&Verification",
  "Rating",
  "ratings.csv"
)
verifications_file <- file.path(
  data_dir,
  "Rating&Verification",
  "Verification",
  "verifications-20261012.csv"
)
location_exclusions_file <- file.path(input_dir, "location_exclusions.csv")
eccc_report_directory <- file.path(input_dir, "eccc_reports")
wt_species_file <- file.path(input_dir, "wt_species.csv")
wt_projects_file <- file.path(input_dir, "wt_projects.csv")
wt_tag_files <- file.path(
  data_dir,
  c(
    "filtered_wt_download_tags_2026-05-22.rds",
    "filtered_wt_download_tags_2026-07-17.rds",
    "filtered_wt_download_tags_2026-02-13.rds"
  )
)
eccc_tag_files <- file.path(
  eccc_report_directory,
  paste0(c(1327, 1393, 4417, 4482), "_tag_report.csv")
)
output_file <- file.path(results_dir, "boreal_pam_dataset.RData")

dir.create(results_dir, recursive = TRUE, showWarnings = FALSE)

load_selected_checkpoint <- function(path) {
  checkpoint <- new.env()
  load(path, envir = checkpoint)
  list(
    recordings = checkpoint$recordings_use,
    tags = checkpoint$tags_use
  )
}

################################################################################
#### 1. Load and organize selected dataset

## 1.1 Load datasets ----
# Load dataset of everything besides CWS-PRA and rename.
selected_main <- load_selected_checkpoint(
  selected_main_file
)
recordings_select_most <- selected_main$recordings
tags_select_most <- selected_main$tags

# Load the CWS-PRA and KFN datasets and combine everything.
selected_cwspra <- load_selected_checkpoint(
  selected_cwspra_file
)
selected_kfn <- load_selected_checkpoint(
  selected_kfn_file
)

recordings_select_all <- bind_rows(
  recordings_select_most,
  selected_cwspra$recordings,
  selected_kfn$recordings
)
tags_select_all <- bind_rows(
  tags_select_most,
  selected_cwspra$tags,
  selected_kfn$tags
)

# Adjust project_id for the ABMI OSM 2022 project because it changed in
# WildTrax after the initial download.
recordings_select_all <- recordings_select_all %>%
  mutate(
    project_id = if_else(
      project_id == 1174,
      4952,
      project_id
    ),
    organization = if_else(
      project_id == 49,
      "CWS-NOR",
      organization
    )
  )

################################################################################
#### 2. Update tag verifications and ratings based on secondary author work

# Import verification and rating CSVs.
ratings <- read.csv(ratings_file)
verifications <- read.csv(verifications_file)

# Update dataset tag ratings from secondary rating work.
tags_update_rating <- tags_select_all %>%
  left_join(
    ratings %>% select(tag_id, rating),
    by = "tag_id"
  ) %>%
  mutate(tag_rating = coalesce(as.character(rating), tag_rating)) %>%
  select(-rating)

# Update dataset verifications and remove tags rejected during secondary
# verification work.
tags_final <- tags_update_rating %>%
  left_join(
    verifications %>% select(tag_id, verification),
    by = "tag_id"
  ) %>%
  filter(is.na(verification) | verification != "FALSE") %>%
  mutate(
    tag_is_verified = if_else(
      verification == "TRUE" & !is.na(verification),
      TRUE,
      tag_is_verified
    )
  ) %>%
  select(-verification)

## 2.1 Get verification totals for manuscript text ----
verifications_confirmed <- verifications %>%
  filter(verification == TRUE)
verifications_denied <- verifications %>%
  filter(verification == FALSE)
verifications_unknown <- verifications %>%
  filter(verification == "IGNORE")

## 2.2 Combine recordings and tags into one master selected dataset ----
dataset <- tags_final %>%
  left_join(
    recordings_select_all,
    by = "task_id",
    relationship = "many-to-one"
  ) %>%
  select(-"recording_id.y") %>%
  rename(recording_id = recording_id.x)

# Remove intermediate dataframes.
rm(
  selected_main, selected_cwspra, selected_kfn, recordings_select_most,
  recordings_select_all, tags_select_most, tags_select_all, tags_final,
  ratings, verifications, verifications_confirmed, verifications_denied,
  verifications_unknown, tags_update_rating
)

################################################################################
#### 3. Remove organizations, locations, recordings, and projects excluded
####    after dataset selection

## 3.1 Remove sensitive locations identified by CWS-NOR partners ----
locations_remove_CWS_NOR <- read.csv(location_exclusions_file)

# Remove CWS-ATL and BSC-SK because final permission was not confirmed, remove
# CWS-NOR partner-excluded locations, and remove the BU project requested by
# Erin Bayne.
dataset_remove_1 <- dataset %>%
  filter(!organization %in% c("CWS-ATL", "BSC-SK")) %>%
  filter(!location_id %in% locations_remove_CWS_NOR$location_id) %>%
  filter(!project_id == 1099)

## 3.2 Remove recordings containing culturally sensitive species from selected
##     CWS-NOR projects ----
recording_ids_to_remove <- dataset_remove_1 %>%
  filter(
    project_id %in% c(15, 1696),
    species_code %in% c("CANG", "COLO", "CONI", "GGOW", "RNGR", "RUGR")
  ) %>%
  pull(recording_id) %>%
  unique()

dataset_remove_2 <- dataset_remove_1 %>%
  dplyr::filter(!recording_id %in% recording_ids_to_remove)

# Remove intermediate dataframes.
rm(dataset, locations_remove_CWS_NOR, dataset_remove_1)

################################################################################
#### 4. Reconcile ECCC-EB locations and identifiers changed in WildTrax

## 4.1 Update four renamed ECCC-EB locations ----
dataset_eccc_locations <- dataset_remove_2 %>%
  mutate(
    location = case_when(
      location_id == 32326 ~ "QC-FM_BLOC11",
      location_id == 32335 ~ "QC-FM_BLOC20",
      location_id == 32338 ~ "QC-FM_BLOC23",
      location_id == 32320 ~ "QC-FM_BLOC05",
      TRUE ~ location
    ),
    location_id = case_when(
      location_id == 32326 ~ 182108,
      location_id == 32335 ~ 182131,
      location_id == 32338 ~ 182140,
      location_id == 32320 ~ 182100,
      TRUE ~ location_id
    )
  )

## 4.2 Update identifiers for ECCC-EB tasks moved between projects ----
selected_eccc_reports <- file.path(
  eccc_report_directory,
  paste0(c(1327, 1393, 4417, 4482), "_main_report.csv")
)

required_eccc_columns <- c(
  "tag_id", "species_code", "individual_order", "abundance",
  "vocalization", "detection_time", "project_id", "location",
  "location_id", "recording_date_time", "task_id"
)

eccc_reports <- lapply(selected_eccc_reports, read.csv, as.is = TRUE) %>%
  bind_rows() %>%
  mutate(
    recording_date_time = ymd_hms(recording_date_time, tz = "UTC")
  )

dataset_eccc_joined <- dataset_eccc_locations %>%
  left_join(
    eccc_reports %>% select(all_of(required_eccc_columns)),
    by = join_by(
      location,
      recording_date_time,
      species_code,
      individual_order,
      abundance,
      vocalization,
      detection_time
    ),
    suffix = c("_old", "_new")
  )

dataset_eccc <- dataset_eccc_joined %>%
  mutate(
    tag_id = coalesce(tag_id_new, tag_id_old),
    project_id = coalesce(project_id_new, project_id_old),
    task_id = coalesce(task_id_new, task_id_old),
    location_id = coalesce(location_id_new, location_id_old)
  ) %>%
  select(
    -tag_id_old, -tag_id_new,
    -project_id_old, -project_id_new,
    -task_id_old, -task_id_new,
    -location_id_old, -location_id_new
  )

rm(
  dataset_remove_2, dataset_eccc_locations, dataset_eccc_joined,
  selected_eccc_reports, eccc_reports
)

################################################################################
#### 5. Clean up species list in tags

## 5.1 Convert some species codes for consistency ----
dataset_update <- dataset_eccc %>%
  # Convert GRAJ to CAJA.
  mutate(
    species_common_name = if_else(
      species_common_name == "Gray Jay",
      "Canada Jay",
      species_common_name
    ),
    species_code = if_else(
      species_common_name == "Canada Jay",
      "CAJA",
      species_code
    )
  ) %>%
  # Convert MYWA to YRWA.
  mutate(
    species_common_name = if_else(
      species_common_name == "Myrtle Warbler",
      "Yellow-rumped Warbler",
      species_common_name
    ),
    species_code = if_else(
      species_common_name == "Yellow-rumped Warbler",
      "YRWA",
      species_code
    ),
    species_scientific_name = if_else(
      species_common_name == "Yellow-rumped Warbler",
      "SETOPHAGA CORONATA",
      species_scientific_name
    )
  ) %>%
  # Convert COSN to WISN.
  mutate(
    species_common_name = if_else(
      species_common_name == "Common Snipe",
      "Wilson's Snipe",
      species_common_name
    ),
    species_code = if_else(
      species_common_name == "Wilson's Snipe",
      "WISN",
      species_code
    ),
    species_scientific_name = if_else(
      species_common_name == "Wilson's Snipe",
      "GALLINAGO DELICATA",
      species_scientific_name
    )
  ) %>%
  # Convert Canis Species to Unidentified Canis Species.
  mutate(
    species_common_name = if_else(
      species_common_name == "Canis Species",
      "Unidentified Canis Species",
      species_common_name
    )
  ) %>%
  # Add Unidentified to the Mourning/MacGillivray's Warbler group.
  mutate(
    species_common_name = if_else(
      species_common_name == "Mourning / MacGillivray's Warbler",
      "Unidentified Mourning / MacGillivray's Warbler",
      species_common_name
    )
  )

## 5.2 Add species and project metadata ----
wt_species <- read.csv(wt_species_file)
wt_projects <- read.csv(wt_projects_file)

dataset_metadata <- dataset_update %>%
  left_join(wt_species, by = "species_code") %>%
  left_join(
    wt_projects %>%
      select(project_id, project, task_count, project_status, tasks_completed),
    by = "project_id"
  )

## 5.3 Remove non-animal tags ----
dataset_filter <- dataset_metadata %>%
  filter(
    species_class != "ABIOTIC" &
      species_class != "HUMAN ACTIVITY" &
      species_class != "INSECTA" &
      species_common_name.x != "NONE"
  ) %>%
  select(!c(species_id, species_scientific_name.y, species_common_name.y)) %>%
  rename(
    species_common_name = species_common_name.x,
    species_scientific_name = species_scientific_name.x
  )

# In 1SPM tasks only, remove repeated detections of the same species individual
# and vocalization within a task, retaining the earliest detection. Preserve
# every tag from other task methods and retain the original row order.
dataset_filter <- dataset_filter %>%
  mutate(.source_row = row_number())

dataset_1spm <- dataset_filter %>%
  filter(task_method == "1SPM") %>%
  group_by(
    project_id, task_id, species_common_name, individual_order, vocalization
  ) %>%
  slice_min(order_by = detection_time, n = 1, with_ties = FALSE) %>%
  ungroup()

dataset_other_methods <- dataset_filter %>%
  filter(is.na(task_method) | task_method != "1SPM")

dataset_filter <- bind_rows(dataset_1spm, dataset_other_methods) %>%
  arrange(.source_row) %>%
  select(-.source_row)

# Remove excess datasets.
rm(
  dataset_eccc, dataset_update, dataset_metadata, dataset_1spm,
  dataset_other_methods, wt_species
)

## 5.4 Restore annotation frequency bounds ----
read_tag_frequencies <- function(path) {
  if (grepl("[.]rds$", path, ignore.case = TRUE)) {
    tags <- readRDS(path)
  } else {
    tags <- read.csv(path, as.is = TRUE)
  }

  tags %>%
    transmute(
      tag_id_key = as.character(tag_id),
      min_frequency = min_tag_freq,
      max_frequency = max_tag_freq
    )
}

frequency_lookup <- bind_rows(
  lapply(c(wt_tag_files, eccc_tag_files), read_tag_frequencies)
) %>%
  distinct(tag_id_key, .keep_all = TRUE)

dataset_filter <- dataset_filter %>%
  mutate(tag_id_key = as.character(tag_id)) %>%
  left_join(frequency_lookup, by = "tag_id_key") %>%
  select(-tag_id_key)

rm(frequency_lookup, read_tag_frequencies)

## 5.5 Remove source-only task metadata ----
dataset_filter <- dataset_filter %>%
  select(-task_duration, -task_method)

## 5.6 Save final filtered dataset ----
save(dataset_filter, wt_projects, file = output_file)

