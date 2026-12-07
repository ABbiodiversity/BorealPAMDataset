# 1. This script combines the downloaded selected datasets (the first dataset
#    is all organizations except CWS-PRA; the second is CWS-PRA only).
# 2. It updates tag verifications and ratings based on secondary work completed
#    by the authors.
# 3. It removes recordings from organizations that did not give final approval,
#    and removes sensitive locations or species identified by partners.
# 4. It reconciles ECCC-EB locations and identifiers that changed after tasks
#    were moved between WildTrax projects.
# 5. It combines species that were tagged differently in different datasets
#    (Gray Jay/Canada Jay, Myrtle/Yellow-rumped Warbler, Common/Wilson's Snipe).
# 6. It removes repeated detections of the same tagged individual, adds
#    WildTrax metadata, and saves the final dataset.
#
# The same consolidated selection script (02_select_recordings.R) was used to
# create both selected inputs; separate inputs are retained here because that is
# how the released dataset was assembled historically.
#
# Run from the repository root with:
# Rscript scripts/06_finalize_dataset.R selected_main.Rdata \
#   selected_cwspra.Rdata ratings.csv verifications.csv \
#   private_location_exclusions.csv private_eccc_report_directory \
#   final_dataset.Rdata

library(dplyr)
library(purrr)
library(stringr)
library(readr)
library(readxl)
library(wildrtrax)
library(lubridate)

args <- commandArgs(trailingOnly = TRUE)

if (length(args) != 7) {
  stop(
    paste(
      "Usage: Rscript scripts/06_finalize_dataset.R",
      "selected_main.Rdata selected_cwspra.Rdata ratings.csv",
      "verifications.csv private_location_exclusions.csv",
      "private_eccc_report_directory final_dataset.Rdata"
    ),
    call. = FALSE
  )
}

# Credentials are set outside this repository.
wt_auth()

################################################################################
#### 1. Load and organize selected dataset

## 1.1 Load datasets ----
# Load dataset of everything besides CWS-PRA and rename.
selected_main <- new.env()
load(args[1], envir = selected_main)
recordings_select_most <- selected_main$recordings_use
tags_select_most <- selected_main$tags_use

# Load CWS-PRA dataset and combine everything.
selected_cwspra <- new.env()
load(args[2], envir = selected_cwspra)

recordings_select_all <- rbind(
  recordings_select_most,
  selected_cwspra$recordings_use
)
tags_select_all <- rbind(tags_select_most, selected_cwspra$tags_use)

# Adjust project_id for the ABMI OSM 2022 project because it changed in
# WildTrax after the initial download.
recordings_select_all <- recordings_select_all %>%
  mutate(
    project_id = if_else(
      project_id == 1174,
      4952,
      project_id
    )
  )

################################################################################
#### 2. Update tag verifications and ratings based on secondary author work

# Import verification and rating CSVs.
ratings <- read.csv(args[3])
verifications <- read.csv(args[4])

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
  left_join(recordings_select_all, by = "task_id") %>%
  select(-"recording_id.y") %>%
  rename(recording_id = recording_id.x)

# Remove intermediate dataframes.
rm(
  selected_main, selected_cwspra, recordings_select_most,
  recordings_select_all, tags_select_most, tags_select_all, tags_final,
  ratings, verifications, verifications_confirmed, verifications_denied,
  verifications_unknown, tags_update_rating
)

################################################################################
#### 3. Remove organizations, locations, recordings, and projects excluded
####    after dataset selection

## 3.1 Remove sensitive locations identified by CWS-NOR partners ----
locations_remove_CWS_NOR <- read.csv(args[5])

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
# The four private main reports are supplied outside this repository. Locate
# them by project ID so the script does not depend on project-name spelling or
# accented characters in filenames.
eccc_report_directory <- normalizePath(args[6], mustWork = TRUE)
eccc_report_files <- list.files(
  eccc_report_directory,
  pattern = "_main_report[.]csv$",
  recursive = TRUE,
  full.names = TRUE
)
expected_eccc_projects <- c(1327L, 1393L, 4417L, 4482L)

selected_eccc_reports <- vapply(
  expected_eccc_projects,
  function(project_id) {
    matches <- eccc_report_files[
      grepl(
        paste0("ECCC-EB_", project_id, "_reports"),
        eccc_report_files,
        fixed = TRUE
      )
    ]

    if (length(matches) != 1) {
      stop(
        "Expected exactly one ECCC-EB main report for project ",
        project_id,
        "; found ",
        length(matches),
        ".",
        call. = FALSE
      )
    }

    matches[[1]]
  },
  character(1)
)

eccc_reports <- purrr::map_dfr(
  selected_eccc_reports,
  function(report_path) {
    read.csv(report_path, as.is = TRUE) %>%
      mutate(
        recording_date_time = lubridate::ymd_hms(
          recording_date_time,
          tz = "UTC"
        )
      )
  }
)

required_eccc_columns <- c(
  "tag_id", "species_code", "individual_order", "abundance",
  "vocalization", "detection_time", "project_id", "location",
  "location_id", "recording_date_time", "task_id"
)
missing_eccc_columns <- setdiff(required_eccc_columns, names(eccc_reports))

if (length(missing_eccc_columns) > 0) {
  stop(
    "ECCC-EB reports are missing required columns: ",
    paste(missing_eccc_columns, collapse = ", "),
    call. = FALSE
  )
}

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
  eccc_report_files, selected_eccc_reports, eccc_reports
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
wt_species <- wt_get_species()
wt_projects <- wt_get_projects(sensor = "ARU")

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

# Remove repeated detections of the same species individual and vocalization
# within a task, retaining the earliest detection.
dataset_filter <- dataset_filter %>%
  group_by(
    project_id, task_id, species_common_name, individual_order, vocalization
  ) %>%
  slice_min(order_by = detection_time, n = 1, with_ties = FALSE) %>%
  ungroup()

# Remove excess datasets.
rm(dataset_eccc, dataset_update, dataset_metadata, wt_species)

## 5.4 Save final filtered dataset ----
save(dataset_filter, wt_projects, file = args[7])

