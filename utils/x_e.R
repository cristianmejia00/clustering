# ==============================================================================
# X_E: paper connectivity / centrality — single source of truth
# ==============================================================================
# X_E is computed ONCE, where the clusters are created, stored in
# dataset_minimal.csv, and only read downstream. For both analysis types,
# more is better. Z9 never takes the place of X_E.
#
#  - citation_network: X_E_level0, X_E_level1, ... = in-degree within the
#    paper's cluster at that level (number of papers OF THE SAME CLUSTER citing
#    it). Computed in pipelines/analysis/citation_network/thresholding.R.
#    Equals igraph::degree(induced_subgraph(g, cluster), mode = "in"):
#    multi-edges count once each, a self-loop counts once.
#
#  - topic_model: X_E = 1 - Score (closeness to the topic centroid, 0..1,
#    1 = most on-topic). Computed in pipelines/analysis/topic_model/run_topic_model.py.
#
# Readers: pipelines/reports/helpers/00_execute_and_reports.R, scripts/ai_only.R
# Existing projects: scripts/backfill_x_e.R adds the columns without reclustering.
# ==============================================================================

# Report level -> column holding that level's cluster labels in dataset_minimal
# (same mapping as the 04_data_scope_levelN.R scripts)
x_e_cluster_columns <- c(
  X_E_level0 = "level0",
  X_E_level1 = "subcluster_label1",
  X_E_level2 = "subcluster_label2",
  X_E_level3 = "subcluster_label3"
)

#' In-degree of each paper counting only citations from its own cluster.
#'
#' @param x_n   node ids (X_N) of the papers, one per row
#' @param x_c   cluster of each paper (same length as x_n)
#' @param edges data.frame with numeric `citing` and `cited` X_N ids
#' @return numeric vector, same length and order as x_n
within_cluster_in_degree <- function(x_n, x_c, edges) {
  x_n <- suppressWarnings(as.numeric(as.character(x_n)))
  if (anyDuplicated(x_n[!is.na(x_n)])) {
    stop("Duplicate X_N values; cannot compute X_E.")
  }
  from_idx <- match(edges$citing, x_n)
  to_idx   <- match(edges$cited, x_n)
  from_c   <- as.character(x_c)[from_idx]
  to_c     <- as.character(x_c)[to_idx]
  same     <- !is.na(from_c) & !is.na(to_c) & from_c == to_c
  as.numeric(tabulate(to_idx[same], nbins = length(x_n)))
}

#' Edge list (citing -> cited, as X_N ids) of an igraph citation network.
graph_citation_edges <- function(g) {
  el <- igraph::as_edgelist(g, names = TRUE)
  data.frame(
    citing = suppressWarnings(as.numeric(el[, 1])),
    cited  = suppressWarnings(as.numeric(el[, 2]))
  )
}

#' Add X_E_levelN columns for every cluster level present in dataset_minimal.
add_x_e_levels <- function(dataset_minimal, edges) {
  present <- x_e_cluster_columns[x_e_cluster_columns %in% colnames(dataset_minimal)]
  if (length(present) == 0) {
    stop("No cluster level columns (level0, subcluster_labelN) found; cannot compute X_E.")
  }
  for (xe_col in names(present)) {
    dataset_minimal[[xe_col]] <- within_cluster_in_degree(
      dataset_minimal$X_N, dataset_minimal[[present[[xe_col]]]], edges
    )
  }
  dataset_minimal
}

#' Read the stored X_E of a report level (citation network).
x_e_for_level <- function(df, level) {
  xe_col <- paste0("X_E_level", level)
  if (!(xe_col %in% colnames(df))) {
    stop(
      "Column '", xe_col, "' is missing from dataset_minimal.csv. ",
      "Re-run thresholding, or run: Rscript scripts/backfill_x_e.R"
    )
  }
  as.numeric(df[[xe_col]])
}

#' Stop if a topic-model X_E is missing or still the raw Score (old format).
check_topic_x_e <- function(df) {
  if (!("X_E" %in% colnames(df))) {
    stop("Column 'X_E' is missing from the topic-model dataset_minimal.csv.")
  }
  if ("Score" %in% colnames(df) &&
      isTRUE(all.equal(as.numeric(df$X_E), as.numeric(df$Score)))) {
    stop(
      "Topic-model X_E equals the raw Score (distance; old format). ",
      "X_E must be 1 - Score. Run: Rscript scripts/backfill_x_e.R"
    )
  }
  invisible(TRUE)
}
