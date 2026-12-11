# Boreal PAM Dataset

This repository contains the scripts used to construct and summarize the
Boreal passive acoustic monitoring dataset. It is a code-only repository. All
inputs, intermediate files, tables, figures, and audio are stored outside the
repository under:

```text
G:/Shared drives/ABMI_Acoustics/Datasets/CanAvian Dataset
```

The scripts use this path directly so they can be run from the repository root
without command-line arguments.

## Recommended rerun for the dataset paper

The historical recording selection and manual review are already complete.
For a reproducible paper rerun, begin with the two selected-data checkpoints
and run:

```text
Rscript scripts/06_finalize_dataset.R
Rscript scripts/07_make_tables_figures.R
```

Steps 08 and 09 are only needed when the release audio must be downloaded and
processed again. Steps 00–05 document how the historical checkpoints and
review files were produced; they require live services and, in Step 05, human
review.

## Workflow

| Step | Script | Purpose |
|---:|---|---|
| 00 | `00_download_wildtrax.R` | Download WildTrax reports and save metadata snapshots. |
| 01 | `01_prepare_recordings.R` | Apply spatial and temporal recording filters. |
| 02 | `02_select_recordings.R` | Select and spatially thin recordings. |
| 03 | `03_select_verification_tags.R` | Select tags for manual verification. |
| 04 | `04_select_rating_tags.R` | Select tags for manual quality rating. |
| 05 | `05_prepare_manual_review.R` | Download manual-review media and make tracking files. |
| 06 | `06_finalize_dataset.R` | Apply reviews and exclusions and create the final dataset. |
| 07 | `07_make_tables_figures.R` | Create manuscript tables, release metadata, and the map. |
| 08 | `08_download_audio.R` | Download the selected recordings. |
| 09 | `09_process_audio.py` | Clip recordings to three minutes while retaining MP3 or FLAC format. |

Steps 00–05 contain a `dataset_group` setting near the top. Run them once with
`dataset_group <- "main"` and once with `dataset_group <- "cws_pra"` when both
collections need to be rebuilt. Rating was historically completed for the main
collection only.

## Shared-drive layout

The scripts create generated folders as needed. Static inputs should be placed
as follows:

```text
CanAvian Dataset/
├── Data/
│   ├── boreal_canada.shp                     # plus .dbf, .prj, and .shx
│   ├── bcr_canada.shp                        # plus .dbf, .prj, and .shx
│   ├── HE_output/scores.csv
│   ├── HE_output-2026-07/scores.csv
│   └── Rating&Verification/
│       ├── Rating/ratings.csv
│       └── Verification/verifications-20261012.csv
├── BorealPAMDataset/
    ├── inputs/
    │   ├── ABA_Checklist-8.14.csv
    │   ├── project_selection_main.csv
    │   ├── project_selection_cws_pra.csv
    │   ├── location_exclusions.csv
    │   ├── project_metadata.xlsx
    │   ├── wt_projects.csv
    │   ├── wt_species.csv
    │   └── eccc_reports/
    │       ├── 1327_main_report.csv
    │       ├── 1393_main_report.csv
    │       ├── 4417_main_report.csv
    │       └── 4482_main_report.csv
    ├── intermediate/
    ├── manual_review/
    ├── eBird/
    ├── results/
    └── audio/
└── Dataset/
    ├── recordings_3min/
    └── audio_processing_log.csv
```

The project-selection files are only required for Step 00. Each contains
`organization_name`, `project_id`, and `use_in_paper`; selected rows have
`use_in_paper` equal to `Y`.

`wt_projects.csv` and `wt_species.csv` are snapshots rather than credentials.
Step 00 creates both after WildTrax authentication. For the current rerun,
`wt_projects.csv` can be copied from the original `wt_projects_table.csv`.
`wt_species.csv` must contain the columns returned by `wt_get_species()`.

## Existing files to copy or rename

The minimum Step 06 inputs from the original repository are:

All shared-drive destinations below are relative to `CanAvian Dataset/`.

| Existing file | Shared-drive destination |
|---|---|
| `Outputs/2_selected_dataset.Rdata` | `BorealPAMDataset/intermediate/selected_dataset_main.RData` |
| `Outputs/2_selected_dataset_2026-07-17_CWS-PRA.Rdata` | `BorealPAMDataset/intermediate/selected_dataset_cws_pra.RData` |
| `Data_WildTrax/Org_project_inc_metadata-2026-04/CWS-NOR_LocationstoExclude_20260819.csv` | `BorealPAMDataset/inputs/location_exclusions.csv` |
| `Data_WildTrax/Org_project_inc_metadata-2026-04/wt_projects_table.csv` | `BorealPAMDataset/inputs/wt_projects.csv` |
| `Data_WildTrax/Org_project_inc_metadata-2026-04/_bioacoustics_projects_metadata-ALL.xlsx` | `BorealPAMDataset/inputs/project_metadata.xlsx` |
| Four numeric ECCC-EB main reports and four numeric tag reports | `BorealPAMDataset/inputs/eccc_reports/` |

Step 06 also reads `filtered_wt_download_tags_2026-05-22.rds` and
`filtered_wt_download_tags_2026-07-17.rds` directly from `Data/`. Together
with the ECCC-EB tag reports, these restore the minimum and maximum frequency
bounds for every released annotation.

To restart at Step 01 instead, also copy these existing WildTrax reports:

| Existing file in `Data/` | Shared-drive destination |
|---|---|
| `filtered_wt_download_2026-05-22.rds` | `BorealPAMDataset/intermediate/wt_main_filtered.rds` |
| `filtered_wt_download_recs_2026-05-22.rds` | `BorealPAMDataset/intermediate/wt_recordings_main_filtered.rds` |
| `filtered_wt_download_2026-07-17.rds` | `BorealPAMDataset/intermediate/wt_cws_pra_filtered.rds` |
| `filtered_wt_download_recs_2026-07-17.rds` | `BorealPAMDataset/intermediate/wt_recordings_cws_pra_filtered.rds` |

The ABA checklist used by Step 03 is not currently present at its former shared
drive location. It is not needed for the recommended Step 06 rerun.

## Data objects produced

The main intermediate objects are:

- `prepared_recordings_main.rds` and `prepared_recordings_cws_pra.rds`
- `selected_dataset_main.RData` and `selected_dataset_cws_pra.RData`, each
  containing `recordings_use` and `tags_use`
- verification and rating candidate CSVs and the private review media under
  `manual_review/`

Step 06 writes `results/boreal_pam_dataset.RData`, containing:

- `dataset_filter`: the final tag-level dataset
- `wt_projects`: the WildTrax project metadata snapshot

Step 07 writes these manuscript files under `results/tables_figures/`:

- `dataset_totals.csv`
- `manuscript_table_1_dataset_contributions.csv`
- `dataset_locations.png`

Step 07 also writes the three non-media dataset files under `Dataset/`:

- `projects.csv`
- `recordings.csv`
- `annotations.csv`

`annotations.csv` includes `min_frequency` and `max_frequency` in Hz.
Source-only `task_duration` and `task_method` fields are not included in the
released CSV files.

Step 08 writes raw recordings and download logs under `audio/`. Step 09 writes
the clipped files to `Dataset/recordings_3min/` and writes
`Dataset/audio_processing_log.csv`. MP3 files remain MP3 and FLAC files remain
FLAC.

## Credentials and private connections

WildTrax credentials are read by `wt_auth()` from the user's environment and
are never stored here. Step 08 also requires the environment variable
`WILDTRAX_CONNECTION_SCRIPT` to point to a private R script that creates a DBI
connection named `con`.

## Citation

Please cite the associated dataset manuscript and data publication. Full
citation details will be added when available.
