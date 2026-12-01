# Backfill X_E into an existing dataset_minimal.csv without reclustering.
#
# Projects clustered before X_E became a stored value lack it:
#  - citation_network: adds X_E_level0..3 (in-degree within the cluster at
#    each level) computed from network_comp.csv.
#  - topic_model: sets X_E = 1 - Score (closeness to the topic centroid).
# Safe to run more than once. See utils/x_e.R.
#
# Usage (from the repository root): Rscript scripts/backfill_x_e.R

if (!file.exists("config_analysis.yml")) {
  stop("Run this script from repository root (config_analysis.yml not found).")
}

source("utils/libraries.R")
source("utils/load_config.R")
source("utils/x_e.R")

settings <- load_config("config_analysis.yml") |> add_legacy_aliases()

analysis_folder <- file.path(
  settings$metadata$bibliometrics_folder,
  settings$metadata$project_folder,
  settings$metadata$analysis_id
)

if (settings$params$type_of_analysis == "citation_network") {
  minimal_path <- file.path(
    analysis_folder,
    settings$cno$clustering$algorithm,
    as.character(settings$cno$thresholding$threshold),
    "dataset_minimal.csv"
  )
  network_path <- file.path(analysis_folder, "network_comp.csv")
  if (!file.exists(network_path)) stop("Citation network not found: ", network_path)

  network <- readr::read_csv(network_path, show_col_types = FALSE)
  edges <- data.frame(
    citing = suppressWarnings(as.numeric(as.character(network[[1]]))),
    cited  = suppressWarnings(as.numeric(as.character(network[[2]])))
  )
  dataset_minimal <- readr::read_csv(minimal_path, show_col_types = FALSE)
  dataset_minimal <- add_x_e_levels(dataset_minimal, edges)
} else {
  minimal_path <- file.path(analysis_folder, "dataset_minimal.csv")
  dataset_minimal <- readr::read_csv(minimal_path, show_col_types = FALSE)
  if (!("Score" %in% colnames(dataset_minimal))) {
    stop("Topic-model dataset_minimal.csv has no Score column: ", minimal_path)
  }
  dataset_minimal$X_E <- 1 - as.numeric(dataset_minimal$Score)
}

write.csv(dataset_minimal, minimal_path, row.names = FALSE)
message("X_E written to ", minimal_path, ": ",
        paste(grep("^X_E", colnames(dataset_minimal), value = TRUE), collapse = ", "))
