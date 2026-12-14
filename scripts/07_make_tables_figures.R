# Create manuscript summaries, non-media dataset tables, and the dataset map.

library(tidyverse)
library(readxl)
library(sf)
library(rnaturalearth)
library(patchwork)

canavian_dir <- "G:/Shared drives/ABMI_Acoustics/Datasets/CanAvian Dataset"
data_dir <- file.path(canavian_dir, "Data")
pipeline_dir <- file.path(canavian_dir, "BorealPAMDataset")
input_dir <- file.path(pipeline_dir, "inputs")
results_dir <- file.path(pipeline_dir, "results")
output_directory <- file.path(results_dir, "tables_figures")
dataset_directory <- file.path(canavian_dir, "Dataset")

################################################################################
#### 1. Load final dataset and project metadata
load(file.path(results_dir, "boreal_pam_dataset.RData"))
project_meta_manual <- read_excel(
  file.path(input_dir, "project_metadata.xlsx"),
  sheet = "combined_w_vlookup"
)
boreal_canada <- st_read(
  file.path(data_dir, "boreal_canada.shp"),
  quiet = TRUE
) %>%
  st_transform(crs = 4326)
dir.create(output_directory, recursive = TRUE, showWarnings = FALSE)
dir.create(dataset_directory, recursive = TRUE, showWarnings = FALSE)

################################################################################
#### 2. Create summary statistics for recordings, locations, tags, and species

## 2.1 Get totals for manuscript text ----
# Total locations.
ms_locations_final <- dataset_filter %>%
  distinct(location_id, organization, .keep_all = TRUE) %>%
  select(
    organization,
    project_id,
    location,
    location_id,
    longitude,
    latitude
  )

# Total recordings.
ms_recordings_final <- dataset_filter %>%
  distinct(recording_id, organization, .keep_all = TRUE) %>%
  select(
    organization,
    project_id,
    location,
    location_id,
    longitude,
    latitude,
    recording_id
  )

# Total verified tags.
ms_tags_verified <- dataset_filter %>%
  filter(tag_is_verified == TRUE)

# Total species counts.
ms_species_counts <- dataset_filter %>%
  filter(
    !grepl("Unidentified|Domestic", species_common_name, ignore.case = TRUE)
  ) %>%
  count(species_common_name, sort = TRUE)

ms_species_counts_domestic <- dataset_filter %>%
  filter(grepl("Domestic", species_common_name, ignore.case = TRUE)) %>%
  count(species_common_name, sort = TRUE)

ms_species_counts_unidentified <- dataset_filter %>%
  filter(grepl("Unidentified", species_common_name, ignore.case = TRUE)) %>%
  count(species_common_name, sort = TRUE)

# Totals table.
ms_totals_table <- data.frame(
  recordings = nrow(ms_recordings_final),
  tags = nrow(dataset_filter),
  tags_verified = nrow(ms_tags_verified),
  locations = nrow(ms_locations_final),
  number_species = nrow(ms_species_counts),
  number_species_domestic = nrow(ms_species_counts_domestic),
  number_species_groups = nrow(ms_species_counts_unidentified)
)

# Remove interim dataframes.
rm(
  ms_recordings_final,
  ms_tags_verified,
  ms_locations_final,
  ms_species_counts,
  ms_species_counts_domestic,
  ms_species_counts_unidentified
)

## 2.2 Dataset contributions by organization ----
organization_names <- tribble(
  ~organization                                                                                                                                                                                                                                                            , ~organization_name , ~research_goal ,
  "ABMI"                                                                                                                                                                                                                                                                   ,
  "Alberta Biodiversity Monitoring Institute (ABMI)"                                                                                                                                                                                                                       ,
  paste("Monitor and track biodiversity across Alberta using standardized,", "scientifically defensible methods, including assessing ecological", "change associated with oil sands development.")                                                                         ,
  "BSC-NF"                                                                                                                                                                                                                                                                 ,
  "Birds Canada"                                                                                                                                                                                                                                                           ,
  paste("Advance bird conservation by mapping the distribution and abundance", "of breeding birds in Newfoundland through large-scale monitoring.")                                                                                                                        ,
  "BU"                                                                                                                                                                                                                                                                     ,
  "Bioacoustic Unit"                                                                                                                                                                                                                                                       ,
  paste("Advance the use of passive acoustic monitoring for wildlife", "conservation by studying how boreal bird and other vocal wildlife", "communities vary across environmental gradients, disturbances, and", "management practices.")                                 ,
  "CWS-NOR"                                                                                                                                                                                                                                                                ,
  paste("Environment and Climate Change Canada - Canadian Wildlife Service,", "Northern Region")                                                                                                                                                                           ,
  paste("Monitor the distribution, abundance, habitat associations, trends,", "and responses to environmental change of migratory birds and other", "vocal wildlife across northern Canada to inform conservation,", "land-use planning, and community-based monitoring.") ,
  "CWS-ONT"                                                                                                                                                                                                                                                                ,
  paste("Environment and Climate Change Canada - Canadian Wildlife Service,", "Ontario Region")                                                                                                                                                                            ,
  paste("Monitor the distribution, abundance, habitat associations, and trends", "of Ontario's breeding birds through atlas surveys and strategic boreal", "sampling to inform conservation and regional assessment.")                                                     ,
  "CWS-PAC"                                                                                                                                                                                                                                                                ,
  paste("Environment and Climate Change Canada - Canadian Wildlife Service,", "Pacific Region")                                                                                                                                                                            ,
  paste("Monitor boreal and high-elevation songbirds in the Pacific Region to", "improve knowledge of their distribution, status, and conservation", "needs.")                                                                                                             ,
  "CWS-PRA"                                                                                                                                                                                                                                                                ,
  paste("Environment and Climate Change Canada - Canadian Wildlife Service,", "Prairie Region")                                                                                                                                                                            ,
  paste("Monitor boreal birds and other wildlife across the Prairie Region to", "assess status and trends, cumulative effects of land use and climate", "change, and the outcomes of habitat management and restoration.")                                                 ,
  "ECCC-EB"                                                                                                                                                                                                                                                                ,
  "Environment and Climate Change Canada - Science and Technology Branch"                                                                                                                                                                                                  ,
  paste("Produce scientific knowledge on how forest development and management,", "including old-growth dynamics, pre-commercial thinning, and spruce", "budworm treatments, affect eastern boreal bird communities.")                                                     ,
  "SCF-QUE"                                                                                                                                                                                                                                                                ,
  paste("Environment and Climate Change Canada - Service canadien de la faune,", "Quebec Region")                                                                                                                                                                          ,
  paste("Monitor the diversity and relative abundance of breeding birds and", "other detectable wildlife across Quebec's boreal region to fill", "monitoring gaps and guide conservation.")
)

table_dataset_contributions <- dataset_filter %>%
  mutate(recording_year = lubridate::year(recording_date_time)) %>%
  group_by(organization) %>%
  summarise(
    source_projects = n_distinct(project_id),
    locations = n_distinct(location_id),
    recordings = n_distinct(recording_id),
    annotations = n_distinct(tag_id),
    first_year = min(recording_year, na.rm = TRUE),
    last_year = max(recording_year, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  left_join(organization_names, by = "organization") %>%
  mutate(
    recording_years = if_else(
      first_year == last_year,
      as.character(first_year),
      paste(first_year, last_year, sep = "-")
    )
  ) %>%
  select(
    organization_name,
    organization_code = organization,
    research_goal,
    source_projects,
    locations,
    recordings,
    annotations,
    recording_years
  ) %>%
  arrange(organization_code)

rm(organization_names)

## 2.3 Project counts ----
# Count recordings by organization and project.
counts_proj_rec <- dataset_filter %>%
  group_by(organization, project_id) %>%
  summarise(
    num_recordings_used = n_distinct(recording_id),
    .groups = "drop"
  )

# Count tags by organization and project.
counts_proj_tag <- dataset_filter %>%
  group_by(organization, project_id) %>%
  summarise(
    num_tags_used = n_distinct(tag_id),
    .groups = "drop"
  )

# Count locations by organization and project.
counts_proj_locations <- dataset_filter %>%
  group_by(organization, project_id) %>%
  summarise(
    num_locations_used = n_distinct(location_id),
    .groups = "drop"
  )

# Combine into a single project table.
ms_summary_counts_proj <- counts_proj_rec %>%
  left_join(counts_proj_tag, by = c("organization", "project_id")) %>%
  left_join(counts_proj_locations, by = c("organization", "project_id")) %>%
  left_join(
    wt_projects %>%
      select(project_id, project, task_count, project_status, tasks_completed),
    by = "project_id"
  ) %>%
  rename(num_recordings_project = task_count) %>%
  select(
    organization,
    project,
    project_id,
    project_status,
    num_recordings_project,
    tasks_completed,
    num_recordings_used,
    num_tags_used,
    num_locations_used
  )

rm(counts_proj_rec, counts_proj_tag, counts_proj_locations)

################################################################################
#### 3. Generate project metadata from the dataset

project_meta_calc <- dataset_filter %>%
  mutate(year = lubridate::year(recording_date_time)) %>%
  group_by(project_id, year) %>%
  summarise(
    date_range = paste(
      format(min(recording_date_time, na.rm = TRUE), "%Y-%m-%d"),
      format(max(recording_date_time, na.rm = TRUE), "%Y-%m-%d"),
      sep = " to "
    ),
    time_of_day = paste(
      sort(unique(na.omit(time_of_day))),
      collapse = ";"
    ),
    .groups = "drop"
  ) %>%
  group_by(project_id) %>%
  summarise(
    date_range = paste(date_range, collapse = ";"),
    time_of_day = paste(
      sort(unique(unlist(strsplit(time_of_day, ";")))),
      collapse = ";"
    ),
    .groups = "drop"
  )

################################################################################
#### 4. Combine manual and calculated project metadata

project_all <- project_meta_calc %>%
  left_join(
    project_meta_manual,
    by = join_by("project_id" == "project_id_lookup")
  ) %>%
  left_join(
    wt_projects %>% select(project_id, project_status),
    by = "project_id"
  ) %>%
  left_join(
    ms_summary_counts_proj %>%
      select(
        project_id,
        organization,
        num_recordings_project,
        num_recordings_used,
        num_tags_used,
        num_locations_used
      ),
    by = "project_id"
  ) %>%
  rename(project_name = project) %>%
  mutate(
    wildtrax_recordings_available = if_else(
      project_status == "Published - Public",
      "Yes",
      "No"
    ),
    wildtrax_data_available = if_else(
      project_status %in%
        c(
          "Published - Public",
          "Published - Map+Report Only"
        ),
      "Yes",
      "No"
    )
  ) %>%
  select(
    organization,
    project_name,
    project_id,
    project_status,
    Partner_organizations_and_groups,
    Research_goal_of_project,
    Deployment_description,
    Recording_equipment,
    Sampling_rate_Hz,
    date_range,
    time_of_day,
    Amphibians_annotated,
    Mammals_annotated,
    Validation_methods,
    Validation_in_Wildtrax,
    num_recordings_project,
    num_recordings_used,
    num_tags_used,
    num_locations_used,
    wildtrax_recordings_available,
    wildtrax_data_available
  )

rm(project_meta_calc, project_meta_manual, wt_projects)

################################################################################
#### 5. Create the project dataset table

## 5.1 Summarize project annotations ----

# Summarize number of tags per taxon in the dataset by project.
tags_taxa <- dataset_filter %>%
  group_by(project_id) %>%
  summarise(
    AVES_unverified = sum(
      species_class == "AVES" & tag_is_verified == FALSE,
      na.rm = TRUE
    ),
    AVES_verified = sum(
      species_class == "AVES" & tag_is_verified == TRUE,
      na.rm = TRUE
    ),
    MAMMALIA_unverified = sum(
      species_class == "MAMMALIA" & tag_is_verified == FALSE,
      na.rm = TRUE
    ),
    MAMMALIA_verified = sum(
      species_class == "MAMMALIA" & tag_is_verified == TRUE,
      na.rm = TRUE
    ),
    AMPHIBIA_unverified = sum(
      species_class == "AMPHIBIA" & tag_is_verified == FALSE,
      na.rm = TRUE
    ),
    AMPHIBIA_verified = sum(
      species_class == "AMPHIBIA" & tag_is_verified == TRUE,
      na.rm = TRUE
    ),
    .groups = "drop"
  )

sambaa_ke_data_usage <- paste(
  "This dataset and any associated analyses, maps,",
  "or presentations originate from the Indigenous Knowledge, stewardship,",
  "and lived experience of the Indigenous of the Sambaa K\u2019e Dehcho Dene",
  "people. The information shared reflects a long history of respectful",
  "relationships with the land, animals, waters, and each other, maintained",
  "through generations of observation, responsibility, and care. This work",
  "is the product of the duty given to the Sambaa K\u2019e Dehcho Dene people by",
  "the Creator to care for the land, animals, water, and people. The knowledge",
  "reflected herein is inseparable from this responsibility and continues to",
  "be stewarded in accordance with Sambaa K\u2019e Dehcho Dene laws, values, and",
  "teachings. Users of this data are respectfully requested to care for and",
  "handle this information with responsibility and respect, to acknowledge",
  "its cultural and living nature, and to recognize the ongoing and active",
  "role Indigenous Peoples play in the present-day stewardship and",
  "sustainment of biodiversity. This data should be used in a manner that",
  "honours these responsibilities and the relationships from which it",
  "originates."
)

katlodeeche_data_usage <- paste(
  "This dataset was collected in collaboration",
  "with the Ka\u0301t\u0142\u2019odeeche F\u0131rst Nat\u0131on (KFN). KFN carried out the fieldwork for",
  "this project within its traditional territory, in collaboration with the",
  "Canadian Wildlife Service, for three main reasons: (1) It is KFN\u2019s policy",
  "and right to ensure that its Indigenous Guardians play a key role in any",
  "environmental research and monitoring taking place within its traditional",
  "territory; (2) KFN Elders and harvesters have been concerned about",
  "noticeable shifts in migratory bird patterns, including songbirds and",
  "invasive species, within its traditional territory over the past few years;",
  "and, (3) KFN supports the work of the Canadian Wildlife Service in its",
  "research relating to the differing impacts of climate change in Northern",
  "Canada. KFN requests that any final conclusions from analyses of the",
  "overall data by any party, particularly data generated within the KFN",
  "territory, be conveyed to the KFN Lands Department, and that acknowledgement",
  "of KFN\u2019s role in leading the fieldwork within its territory be provided in",
  "any future documents."
)

projects <- project_all %>%
  left_join(tags_taxa, by = "project_id") %>%
  mutate(
    MAMMALIA_verified = if_else(
      Mammals_annotated == "N",
      NA_integer_,
      MAMMALIA_verified
    ),
    MAMMALIA_unverified = if_else(
      Mammals_annotated == "N",
      NA_integer_,
      MAMMALIA_unverified
    ),
    AMPHIBIA_verified = if_else(
      Amphibians_annotated == "N",
      NA_integer_,
      AMPHIBIA_verified
    ),
    AMPHIBIA_unverified = if_else(
      Amphibians_annotated == "N",
      NA_integer_,
      AMPHIBIA_unverified
    ),
    data_usage = case_when(
      project_id %in% c(15, 1696) ~ sambaa_ke_data_usage,
      project_id %in% c(3144, 435, 520, 666, 3143) ~
        katlodeeche_data_usage,
      TRUE ~ NA_character_
    )
  ) %>%
  select(
    organization,
    project_name,
    project_id,
    project_status,
    Partner_organizations_and_groups,
    Research_goal_of_project,
    data_usage,
    Deployment_description,
    Recording_equipment,
    Sampling_rate_Hz,
    date_range,
    time_of_day,
    Amphibians_annotated,
    Mammals_annotated,
    Validation_methods,
    Validation_in_Wildtrax,
    num_recordings_project,
    num_recordings_used,
    num_locations_used,
    num_tags_used,
    AVES_unverified,
    AVES_verified,
    MAMMALIA_unverified,
    MAMMALIA_verified,
    AMPHIBIA_unverified,
    AMPHIBIA_verified,
    wildtrax_recordings_available,
    wildtrax_data_available
  ) %>%
  rename(
    organization_code = organization,
    partner_organizations = Partner_organizations_and_groups,
    research_goal = Research_goal_of_project,
    deployment_description = Deployment_description,
    recording_equipment = Recording_equipment,
    sampling_rate_hz = Sampling_rate_Hz,
    amphibians_annotated = Amphibians_annotated,
    mammals_annotated = Mammals_annotated,
    validation_methods = Validation_methods,
    validation_in_wildtrax = Validation_in_Wildtrax,
    recordings_in_source_project = num_recordings_project,
    recordings_in_dataset = num_recordings_used,
    locations_in_dataset = num_locations_used,
    annotations_in_dataset = num_tags_used,
    bird_annotations_unverified = AVES_unverified,
    bird_annotations_verified = AVES_verified,
    mammal_annotations_unverified = MAMMALIA_unverified,
    mammal_annotations_verified = MAMMALIA_verified,
    amphibian_annotations_unverified = AMPHIBIA_unverified,
    amphibian_annotations_verified = AMPHIBIA_verified
  )

rm(tags_taxa, sambaa_ke_data_usage, katlodeeche_data_usage)

## 5.2 Write manuscript summaries ----
write_csv(ms_totals_table, file.path(output_directory, "dataset_totals.csv"))
write_csv(
  table_dataset_contributions,
  file.path(output_directory, "manuscript_table_1_dataset_contributions.csv")
)

################################################################################
#### 6. Create non-media dataset tables

# Reconstruct the filename used by the audio scripts. WildTrax media URLs end
# in the downloaded file type, which is either MP3 or FLAC.
dataset_release <- dataset_filter %>%
  mutate(
    recording_file_type = tolower(
      tools::file_ext(sub("[?].*$", "", recording_url))
    ),
    recording_name = paste0(
      str_replace_all(location, ":", "."),
      "_",
      format(
        as.POSIXct(recording_date_time, tz = "UTC"),
        "%Y%m%d_%H%M%S",
        tz = "UTC"
      ),
      ".",
      recording_file_type
    )
  )

annotations <- dataset_release %>%
  select(
    tag_id,
    task_id,
    recording_name,
    species_code,
    species_common_name,
    species_scientific_name,
    individual_order,
    abundance,
    vocalization,
    detection_time,
    detection_end,
    tag_duration,
    min_frequency,
    max_frequency,
    tag_is_verified,
    tag_rating,
    species_class
  )

recordings <- dataset_release %>%
  select(
    task_id,
    recording_name,
    recording_file_type,
    organization,
    project,
    project_id,
    location,
    location_id,
    latitude,
    longitude,
    recording_date_time,
    task_noise
  ) %>%
  distinct()

write_csv(projects, file.path(dataset_directory, "projects.csv"))
write_csv(recordings, file.path(dataset_directory, "recordings.csv"))
write_csv(annotations, file.path(dataset_directory, "annotations.csv"))

################################################################################
#### 7. Dataset spatial distribution figure

# Retain one row per location and convert the points to spatial data.
locations_final <- dataset_filter %>%
  distinct(location_id, .keep_all = TRUE) %>%
  st_as_sf(coords = c("longitude", "latitude"), crs = 4326, remove = FALSE)

# Prepare the North American context and represented Bird Conservation Regions.
north_america <- ne_countries(
  continent = "North America",
  scale = "small",
  returnclass = "sf"
)
bcr_canada <- st_read(
  file.path(data_dir, "bcr_canada.shp"),
  quiet = TRUE
)

map_crs <- st_crs(bcr_canada)
boreal_map <- boreal_canada %>%
  st_transform(map_crs) %>%
  st_simplify(dTolerance = 5000)
locations_map <- st_transform(locations_final, map_crs)
north_america_map <- st_transform(north_america, map_crs)

bcr_map <- bcr_canada %>%
  filter(name_en %in% unique(locations_final$bcr)) %>%
  st_simplify(dTolerance = 5000)

bcr_labels <- bcr_map %>%
  st_crop(st_bbox(boreal_map)) %>%
  group_by(bcr_lbl) %>%
  summarize() %>%
  st_point_on_surface()

boreal_inset <- st_transform(boreal_map, 4326)

# Use a fixed, colour-blind-friendly palette and a west-to-east legend order.
organization_order <- c(
  "CWS-PAC",
  "CWS-NOR",
  "ABMI",
  "CWS-PRA",
  "BU",
  "CWS-ONT",
  "ECCC-EB",
  "SCF-QUE",
  "BSC-NF"
)
organization_colours <- c(
  "CWS-PAC" = "#4477AA",
  "CWS-NOR" = "#66CCEE",
  "ABMI" = "#228833",
  "CWS-PRA" = "#CCBB44",
  "BU" = "#EE6677",
  "CWS-ONT" = "#AA3377",
  "ECCC-EB" = "#BBBBBB",
  "SCF-QUE" = "#000000",
  "BSC-NF" = "#EE7733"
)
locations_map <- locations_map %>%
  mutate(organization = factor(organization, levels = organization_order))

map_bbox <- st_bbox(boreal_map)
x_padding <- (map_bbox[["xmax"]] - map_bbox[["xmin"]]) * 0.02
y_padding <- (map_bbox[["ymax"]] - map_bbox[["ymin"]]) * 0.04

main_map <- ggplot() +
  geom_sf(
    data = north_america_map,
    fill = "#F2F0EB",
    colour = "#B8B8B8",
    linewidth = 0.2
  ) +
  geom_sf(
    data = boreal_map,
    fill = "#DCECCF",
    colour = NA
  ) +
  geom_sf(
    data = bcr_map,
    fill = NA,
    colour = "#777777",
    linewidth = 0.35
  ) +
  geom_sf(
    data = locations_map,
    aes(colour = organization),
    size = 0.55,
    alpha = 0.7
  ) +
  geom_sf_text(
    data = bcr_labels,
    aes(label = bcr_lbl),
    colour = "#4D4D4D",
    size = 2.5,
    fontface = "bold",
    check_overlap = TRUE
  ) +
  scale_colour_manual(
    values = organization_colours,
    breaks = organization_order,
    drop = FALSE
  ) +
  coord_sf(
    crs = map_crs,
    xlim = c(map_bbox[["xmin"]] - x_padding, map_bbox[["xmax"]] + x_padding),
    ylim = c(map_bbox[["ymin"]] - y_padding, map_bbox[["ymax"]] + y_padding),
    expand = FALSE,
    datum = NA
  ) +
  labs(colour = "Contributing organization") +
  guides(
    colour = guide_legend(
      nrow = 3,
      byrow = TRUE,
      override.aes = list(size = 2.5, alpha = 1)
    )
  ) +
  theme_void() +
  theme(
    legend.position = "bottom",
    legend.title = element_text(face = "bold", size = 9),
    legend.text = element_text(size = 8),
    legend.key.width = grid::unit(1.2, "lines"),
    plot.margin = margin(6, 6, 6, 6)
  )

inset_map <- ggplot() +
  geom_sf(
    data = north_america,
    fill = "#F2F0EB",
    colour = "#B8B8B8",
    linewidth = 0.2
  ) +
  geom_sf(
    data = boreal_inset,
    fill = "#DCECCF",
    colour = NA
  ) +
  geom_sf(
    data = locations_final,
    colour = "#333333",
    size = 0.12,
    alpha = 0.5
  ) +
  coord_sf(
    xlim = c(-170, -45),
    ylim = c(15, 85),
    expand = FALSE
  ) +
  theme_void() +
  theme(
    panel.border = element_rect(colour = "#777777", fill = NA, linewidth = 0.4),
    plot.background = element_rect(fill = "white", colour = NA)
  )

dataset_map <- main_map +
  inset_element(
    inset_map,
    left = 0.70,
    bottom = 0.70,
    right = 0.99,
    top = 0.99,
    align_to = "panel"
  )

ggsave(
  file.path(output_directory, "dataset_locations.png"),
  dataset_map,
  width = 11,
  height = 7.5,
  dpi = 300,
  bg = "white"
)
