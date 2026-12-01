# `rcs_merged.csv`: how the cluster indicators are computed

`rcs_merged.csv` has one row per cluster and is written for every cluster level (`.../levelN/rcs_merged.csv`). This document explains where the inputs of 12 of its columns come from and how each one is calculated.

| Column group | Columns |
|---|---|
| Publication-year (PY) indicators | `PY_weighted_mean_z9`, `PY_weighted_mean_freq`, `PY_price_index`, `PY_mean_age`, `PY_norm_age`, `PY_norm` |
| Normalized citations (Z9) | `Z9_ave_rank`, `Z9_ave_zs`, `Z9_ave_log` |
| Cluster dynamics | `participation`, `growth_rate`, `rcs_label` |

All formulas come from [pipelines/reports/helpers/02_rcs.R](pipelines/reports/helpers/02_rcs.R) unless another file is named. A one-line summary of every column is in §5.

---

## 1. Where the data comes from

### 1.1 Pipeline order

[pipelines/reports/generator.R](pipelines/reports/generator.R) does the following:

1. Loads `dataset_comp.csv` (citation network) or `dataset_raw_cleaned.csv` (topic model). This is the full bibliographic record.
2. Loads `dataset_minimal.csv`, the clustering solution: `X_N`, `UT`, `uuid`, `X_C`, the cluster label of each level (`level0`, `subcluster_label1`, …) and `X_E`.
3. Merges the two on `uuid`. The merged rows are **sorted by `uuid`**, and this order decides ties (for example, which paper is the hub when two papers have the same `X_E`).
4. Runs [utils/verify_data.R](utils/verify_data.R), which cleans the inputs (§1.3).
5. Runs [pipelines/reports/helpers/00_execute_and_reports.R](pipelines/reports/helpers/00_execute_and_reports.R). For each level (`level0`, `level1`, …), that script:
   1. Builds `myDataCorrect` with the `04_data_scope_levelN.R` script. `X_C` becomes a simple integer ID (1..K) for that level's clusters, and `cluster_code` holds the human-readable label (e.g. `"3-2"`).
   2. Runs `04_cluster_reports.R`, which writes the `report_*.csv` files.
   3. Runs `02_rcs.R`, which writes `rcs.csv` and `rcs_merged.csv` to `.../levelN/`.

**Scope:** every "global" or "network" value below is computed over `myDataCorrect`, meaning all documents at the current level. Nothing is filtered out (there is no cluster-99 exclusion).

### 1.2 Per-document input fields

| Field | Meaning | Source |
|---|---|---|
| `X_C` | Cluster ID at the current level | Data-scope script for the level |
| `PY` | Publication year (integer) | Input dataset |
| `Z9` | Times cited | Input dataset (WoS "Times Cited, All Databases"). Set to `1` for every document if the column is missing |
| `X_E` | How central the paper is to its cluster. **More is always better.** | Computed once when the clusters are created and stored in `dataset_minimal.csv` ([utils/x_e.R](utils/x_e.R)). See below. |
| `X_N` | Node ID in the citation network | `dataset_minimal.csv` |

**`X_E`** is never replaced by `Z9`. If it is missing, the pipeline stops with an error.

- **Citation network:** the in-degree within the cluster, i.e. how many papers *of the same cluster at that level* cite this paper. [thresholding.R](pipelines/analysis/citation_network/thresholding.R#L98) writes one column per level (`X_E_level0`, `X_E_level1`, …) right after clustering. The reports copy the column for their level into `X_E` ([00_execute_and_reports.R:51](pipelines/reports/helpers/00_execute_and_reports.R#L51)). A level-1 subcluster counts only citations from inside that subcluster, not from its parent level-0 cluster.
- **Topic model:** `1 − Score`, the closeness to the topic centroid (0–1, 1 = most on-topic). BERTopic's `Score` is the normalized distance to the centroid within each topic (0 = closest). It is converted in [run_topic_model.py](pipelines/analysis/topic_model/run_topic_model.py#L217).

### 1.3 Cleaning that affects these indicators ([verify_data.R:101-117](utils/verify_data.R#L101-L117))

- `PY = NA` is replaced by the **current calendar year** (`Sys.Date()`).
- `PY` later than the current calendar year is clamped to the current calendar year.
- `PY` and `Z9` are cast to numeric.

So in practice `PY` is never `NA` when it reaches `02_rcs.R`.

### 1.4 Global values (computed once per level) ([02_rcs.R:13-21](pipelines/reports/helpers/02_rcs.R#L13-L21))

```text
network_year    = round(mean(PY over all docs), 1)   # display value; rcs_label uses the unrounded mean
current_year    = max(PY over all docs)              # the latest year in the data, not the system date
global_mean_age = mean(current_year - PY over all docs)
global_mean_py  = mean(PY over all docs)              # not rounded
```

`rcs_merged.csv` also contains `global_age` and `global_py`. These are `global_mean_age` and `global_mean_py`.

### 1.5 Per-cluster base values used below

For a cluster `c` with documents `d ∈ c`:

```text
cluster_size = n_c = number of docs in c
cluster_year = round(mean(PY_d), 1)     # written as PY_ave in rcs_merged
sum_cites    = Σ Z9_d
hub          = the doc with the highest X_E in c (on ties, the first in row order, i.e. smallest uuid)
dmax         = X_E of the hub           # written as hub_degree in rcs_merged
hub_year     = PY of the hub
```

The hub is the cluster's most cited paper *within the cluster* (citation network) or its most on-topic paper (topic model).

---

## 2. Publication-year indicators ([02_rcs.R:122-131](pipelines/reports/helpers/02_rcs.R#L122-L131))

### `PY_weighted_mean_z9`: citation-weighted mean year

$$
\text{PY\_weighted\_mean\_z9} = \frac{\sum_{d \in c} PY_d \cdot Z9_d}{\sum_{d \in c} Z9_d}
$$

This is the mean publication year, with each paper weighted by its citations. It shows where the cluster's citations are concentrated in time.

- If `sum_cites == 0`, it falls back to `cluster_year`.
- It is not rounded.

### `PY_weighted_mean_freq`: frequency-weighted mean year

Each document is weighted by **the number of documents in the same cluster with the same year**. If $n_y$ is the number of documents in cluster `c` published in year `y`:

$$
\text{PY\_weighted\_mean\_freq} = \frac{\sum_{d} PY_d \cdot n_{PY_d}}{\sum_{d} n_{PY_d}} = \frac{\sum_y y \cdot n_y^2}{\sum_y n_y^2}
$$

The result is pulled toward the cluster's busiest years, close to a "modal" year.

### `PY_price_index`: recency share (Price index)

$$
\text{PY\_price\_index} = \frac{\#\{d \in c : PY_d \ge \text{current\_year} - 5\}}{n_c}
$$

This is the share of the cluster's papers published in the last **6** years. The window runs from `current_year - 5` to `current_year`, both included. `current_year` is the latest `PY` in the whole level dataset. The value is between 0 and 1.

### `PY_mean_age`: mean age of the cluster's papers

$$
\text{PY\_mean\_age} = \frac{1}{n_c}\sum_{d \in c} (\text{current\_year} - PY_d)
$$

This equals `current_year - mean(PY)`.

### `PY_norm_age`: age relative to the network

$$
\text{PY\_norm\_age} = \frac{\text{PY\_mean\_age}}{\text{global\_mean\_age}}
$$

- A value below 1 means the cluster is younger than the network average. A value above 1 means it is older.
- It is set to `0` if `global_mean_age == 0`, which happens when every paper has the same year.

### `PY_norm`: mean year relative to the network

$$
\text{PY\_norm} = \frac{\text{cluster\_year}}{\text{global\_mean\_py}}
$$

- The numerator is the **rounded** `cluster_year` (1 decimal). The denominator is not rounded.
- Values are always very close to 1 (e.g. 1.0012), because both sides are years around 2000–2026.
- It is set to `0` if `global_mean_py == 0`.

---

## 3. Normalized citation indicators ([02_rcs.R:22-43](pipelines/reports/helpers/02_rcs.R#L22-L43) and [02_rcs.R:133-136](pipelines/reports/helpers/02_rcs.R#L133-L136))

Raw citation counts favour old papers, which have had more time to be cited. These indicators compare each paper only with papers **published in the same year**, across the whole level dataset (not only its cluster). They are computed in two steps:

1. Each document gets three normalized scores within its publication year.
2. Each cluster column is the plain mean of those scores over the cluster's documents.

For year group `G_y` (all documents at the level with `PY = y`, size $N_y$):

| Per-document score | Formula | When it can't be computed |
|---|---|---|
| `Z9_rank` | Percentile rank of `Z9` within `G_y`: $(\text{min\_rank}(Z9_d) - 1) / (N_y - 1)$. Ties get the lowest rank. | `0.5` if $N_y = 1$ |
| `Z9_zs` | z-score within `G_y`: $(Z9_d - \bar{Z9}_y) / s_y$, where $s_y$ is the sample SD ($n-1$) | `0` if $N_y = 1$ or $s_y = 0$ |
| `Z9_log` | z-score within `G_y` of $\ln(Z9_d + 1)$ (natural log) | `0` if $N_y = 1$ or the SD of the logs is 0 |

The cluster columns are then:

```text
Z9_ave_rank = mean(Z9_rank over docs in c)
Z9_ave_zs   = mean(Z9_zs   over docs in c)
Z9_ave_log  = mean(Z9_log  over docs in c)
```

Documents with a missing `Z9` get a missing score and are left out of the mean.

Example of the per-document scores:

```text
  PY  Z9  Z9_rank  Z9_zs   Z9_log
2020   5     0.5    0       0.317
2020   0     0     -1      -1.12
2020  10     1      1       0.803
2021   3     0     -0.707  -0.707
2021   7     1      0.707   0.707
2022   4     0.5    0       0        <- only paper of its year
2023   2     0      0       0        <- all papers of the year tied: lowest rank, z = 0
2023   2     0      0       0
```

How to read the cluster columns:

- **`Z9_ave_rank`** is between 0 and 1. A value around 0.5 means the cluster's papers are cited about as much as average papers of the same year.
- **`Z9_ave_zs`** and **`Z9_ave_log`** are around 0 for an average cluster. Values above 0 mean the cluster is cited more than its publication years would predict. The log version is less dominated by a few highly cited papers.

---

## 4. Cluster dynamics

### `participation` ([02_rcs.R:178](pipelines/reports/helpers/02_rcs.R#L178))

$$
\text{participation} = \text{round}\!\left(\frac{\text{dmax}}{n_c},\ 3\right)
$$

`dmax` is the `X_E` of the cluster's hub (§1.5).

- **Citation network:** `participation` is the share of the cluster's papers that cite the hub. It is between 0 and just under 1, because a paper can be cited by at most the other `n_c − 1` papers of its cluster (duplicate edges in the network count separately). High values mean a cluster organized around a single paper (star-shaped). Low values mean a more distributed cluster.
- **Topic model:** the hub's closeness is 1 (it is the paper closest to the centroid), so `participation` is `1 / n_c` and carries little information.

### `growth_rate` ([02_rcs.R:74-98](pipelines/reports/helpers/02_rcs.R#L74-L98))

**Share of each year's output.** For cluster `c` and year `y`:

$$
p_{c,y} = \frac{\#\text{docs of cluster } c \text{ in year } y}{\#\text{docs of all clusters in year } y}
$$

This is normalized by year: each year's shares sum to 1 across clusters (the same values as in `report_PY_proportions.csv`). It is **not** the share of the cluster's own papers published in that year.

**Window.** Let `L` be the latest year in the data (`current_year`, §1.4). **`L` is excluded**, because it is usually incomplete. The window covers the last 3 complete year-to-year changes:

| Latest year `L` | Changes used |
|---|---|
| 2026 | 2022→2023, 2023→2024, 2024→2025 |

**Formula.** The mean of the 3 yearly changes:

$$
\text{growth\_rate}_c = \frac{1}{3}\sum_{y=L-3}^{L-1} \left(p_{c,y} - p_{c,y-1}\right) = \frac{p_{c,L-1} - p_{c,L-4}}{3}
$$

It is the average change per year in the cluster's share of the field. Positive means the cluster is gaining share. Negative means it is losing share. Values sum to about 0 across clusters, because the shares in each year sum to 1.

**Edge cases**

- `NA` for every cluster if the data doesn't reach back to `L − 4` (`min(PY) > L − 4`).
- A year inside the window with no papers at all counts as share 0 for every cluster.

### `rcs_label`: research-front type ([02_rcs.R:59-71](pipelines/reports/helpers/02_rcs.R#L59-L71) and [02_rcs.R:180-182](pipelines/reports/helpers/02_rcs.R#L180-L182))

There are two coordinates:

```text
X = mean(PY of cluster) - mean(PY of all docs)   # is the cluster younger (+) or older (-) than the network?
Y = hub_year            - mean(PY of cluster)    # is the hub newer (+) or older (-) than the cluster's average paper?
```

The means are **not rounded** here. The 1-decimal `PY_ave` and `network_year` are only for display. If X or Y is missing, it becomes `0`. X and Y are written to `rcs.csv`.

| Condition | `rcs_label` |
|---|---|
| X > 0, Y > 0 | `Change Maker` |
| X > 0, Y < 0 | `Incremental` |
| X < 0, Y > 0 | `Breakthrough` |
| X < 0, Y < 0 | `Matured` |
| X = 0, Y > 0 | `B & CM` |
| X = 0, Y < 0 | `M & I` |
| X > 0, Y = 0 | `CM & I` |
| X < 0, Y = 0 | `B & M` |
| X = 0, Y = 0 | `CENTERED` |

The combined labels on the last five rows are rare. They need a cluster's mean year to equal the network mean exactly, or the hub's year to equal the cluster mean exactly.

---

## 5. Quick summary

| Column | One-line definition | Range / typical |
|---|---|---|
| `PY_weighted_mean_z9` | Mean year of the cluster's papers, weighted by citations | a year |
| `PY_weighted_mean_freq` | Mean year weighted by how many cluster papers share that year (Σy·n²/Σn²) | a year |
| `PY_price_index` | Share of papers with `PY ≥ max(PY) − 5` | 0–1 |
| `PY_mean_age` | Mean of `max(PY) − PY` | years |
| `PY_norm_age` | `PY_mean_age / global_mean_age` | ~0–2, where 1 = network average |
| `PY_norm` | `round(mean PY, 1) / global mean PY` | ≈ 1.00 |
| `Z9_ave_rank` | Mean citation percentile within publication year | 0–1, 0.5 = average |
| `Z9_ave_zs` | Mean citation z-score within publication year | ~0 |
| `Z9_ave_log` | Mean z-score of ln(Z9+1) within publication year | ~0 |
| `participation` | Hub's `X_E` / cluster size, rounded to 3 decimals | 0 to <1 (citation network) |
| `growth_rate` | Mean of the last 3 complete yearly changes in the cluster's share of each year's papers (latest year excluded) | small ±, sums to ~0 across clusters |
| `rcs_label` | Quadrant of (cluster mean year − network mean year, hub year − cluster mean year) | 9 labels |
