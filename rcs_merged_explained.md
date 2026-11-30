# `rcs_merged.csv`: how the cluster indicators are computed

This document covers 12 columns of `rcs_merged.csv`. It explains where their inputs come from and how each one is calculated, so they can be re-implemented outside R.

| Column group | Columns |
|---|---|
| Publication-year (PY) indicators | `PY_weighted_mean_z9`, `PY_weighted_mean_freq`, `PY_price_index`, `PY_mean_age`, `PY_norm_age`, `PY_norm` |
| Normalized citations (Z9) | `Z9_ave_rank`, `Z9_ave_zs`, `Z9_ave_log` |
| Cluster dynamics | `participation`, `growth_rate`, `rcs_label` |

All formulas come from [pipelines/reports/helpers/02_rcs.R](pipelines/reports/helpers/02_rcs.R) unless another file is named.

---

## 1. Where the data comes from

### 1.1 Pipeline order

[pipelines/reports/generator.R](pipelines/reports/generator.R) does the following:

1. Loads `dataset_comp.csv` (citation network) or `dataset_raw_cleaned.csv` (topic model). This is the full bibliographic record.
2. Loads `dataset_minimal.csv`, the clustering solution (`X_N`, `UT`, `uuid`, `X_C`, `level0`, `subcluster_label1`, centralities, and so on).
3. Merges the two on `uuid` with a left join from `dataset_minimal`. `merge()` returns the rows **sorted by `uuid`**. This order matters for ties and for the Z9 bug described in §3.
4. Runs [utils/verify_data.R](utils/verify_data.R), which cleans the inputs (§1.3).
5. Runs [pipelines/reports/helpers/00_execute_and_reports.R](pipelines/reports/helpers/00_execute_and_reports.R). For each level (`level0`, `level1`, …), that script:
   1. Builds `myDataCorrect` with the `04_data_scope_levelN.R` script. `X_C` becomes a simple integer ID (1..K) for that level's clusters, and `cluster_code` holds the human label (e.g. `"3-2"`).
   2. Runs `04_cluster_reports.R`, which writes `report_PY_proportions.csv` and the other `report_*.csv` files. **`growth_rate` needs this file.**
   3. Runs `02_rcs.R`, which writes `rcs.csv` and `rcs_merged.csv` to `.../levelN/`.

**Scope:** every "global" or "network" value below is computed over `myDataCorrect`, meaning all documents at the current level. Nothing is filtered out (there is no cluster-99 exclusion).

### 1.2 Per-document input fields

| Field | Meaning | Source |
|---|---|---|
| `X_C` | Cluster ID at the current level | Data-scope script for the level |
| `PY` | Publication year (integer) | Input dataset |
| `Z9` | Times cited | Input dataset (WoS "Times Cited, All Databases"). Set to `1` for every document if the column is missing |
| `X_E` | Connectivity of the document within its cluster ("Degree") | Input dataset. **If missing, `verify_data.R` copies `Z9` into it** ([verify_data.R:29](utils/verify_data.R#L29)). The current citation-network code does not create `X_E`; it has to arrive with the input data (Fukan-style exports include it). In topic-model mode, `X_E` is the BERTopic `Score`. |
| `X_N` | Node ID | `dataset_minimal` |

### 1.3 Cleaning that affects these indicators ([verify_data.R:96-112](utils/verify_data.R#L96-L112))

- `PY = NA` is replaced by the **current calendar year** (`Sys.Date()`).
- `PY` later than the current calendar year is clamped to the current calendar year.
- `PY`, `Z9`, and `X_E` are cast to numeric.

So in practice `PY` is never `NA` when it reaches `02_rcs.R`.

### 1.4 Global values (computed once per level) ([02_rcs.R:13-20](pipelines/reports/helpers/02_rcs.R#L13-L20))

```
network_year    = round(mean(PY over all docs), 1)   # display only; rcs_label uses the unrounded mean
current_year    = max(PY over all docs)        # the latest year in the data, not the system date
global_mean_age = mean(current_year - PY over all docs)
global_mean_py  = mean(PY over all docs)        # not rounded
```

`rcs_merged.csv` also contains `global_age` and `global_py`. These are `global_mean_age` and `global_mean_py`.

### 1.5 Per-cluster base values used below

For a cluster `c` with documents `d ∈ c`:

```
cluster_size = n_c = number of docs in c
cluster_year = round(mean(PY_d), 1)     # written as PY_ave in rcs_merged
sum_cites    = Σ Z9_d
hub          = the doc with max X_E in c (on ties, the first in row order, i.e. smallest uuid)
dmax         = X_E of the hub           # written as hub_degree in rcs_merged
hub_year     = PY of the hub
```

---

## 2. Publication-year indicators ([02_rcs.R:111-120](pipelines/reports/helpers/02_rcs.R#L111-L120))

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

The result is pulled toward the cluster's busiest years, close to a "modal" year. The R code uses `table(cd$PY)` and looks each document's year up in that table. The `sort(decreasing = TRUE)` call has no effect on the result.

### `PY_price_index`: recency share (Price index)

$$
\text{PY\_price\_index} = \frac{\#\{d \in c : PY_d \ge \text{current\_year} - 5\}}{n_c}
$$

This is the share of the cluster's papers published in the last **6** years. The window runs from `current_year - 5` to `current_year`, both included. `current_year` is the latest `PY` in the whole level dataset. The value is between 0 and 1.

### `PY_mean_age`: mean age of the cluster's papers

$$
\text{PY\_mean\_age} = \frac{1}{n_c}\sum_{d \in c} (\text{current\_year} - PY_d)
$$

This equals `current_year - mean(PY)` before rounding.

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

## 3. Normalized citation indicators ([02_rcs.R:22-43](pipelines/reports/helpers/02_rcs.R#L22-L43) and [02_rcs.R:122-125](pipelines/reports/helpers/02_rcs.R#L122-L125))

These are computed in two steps:

1. Each document gets three normalized scores. The normalization is **grouped by publication year across the whole level dataset**, not by cluster, so that old and new papers are comparable.
2. Each cluster column is the plain mean of those document scores over the cluster's documents.

### 3.1 Intended definitions

For year group `G_y` (all documents at the level with `PY = y`, size $N_y$):

| Per-document score | Intended formula | Fallback |
|---|---|---|
| `Z9_rank` | `percent_rank(Z9)` within `G_y` = $(\text{min\_rank}(Z9_d) - 1) / (N_y - 1)$ | `0.5` if $N_y = 1$ |
| `Z9_zs` | z-score within `G_y`: $(Z9_d - \bar{Z9}_y) / s_y$, where $s_y$ is the sample SD ($n-1$) | `0` if $N_y = 1$ or $s_y = 0$ |
| `Z9_log` | z-score within `G_y` of $\ln(Z9_d + 1)$ (natural log) | `0` if $N_y = 1$ or the SD of the logs is 0 |

The cluster columns are then:

```
Z9_ave_rank = mean(Z9_rank over docs in c)
Z9_ave_zs   = mean(Z9_zs   over docs in c)
Z9_ave_log  = mean(Z9_log  over docs in c)
```

Here is how to read them:

- **`Z9_ave_rank`** is between 0 and 1. A value around 0.5 means the cluster's papers are cited about as much as average papers of the same year.
- **`Z9_ave_zs`** and **`Z9_ave_log`** are around 0 for an average cluster. Values above 0 mean the cluster is cited more than its publication years would predict. The log version is less dominated by a few highly cited papers.

### 3.2 Bug fixed on 2026-11-30: outputs from before that date differ

Before 2026-11-30 the R code used `ifelse()` with a single TRUE/FALSE condition, for example `ifelse(n() > 1, percent_rank(Z9), 0.5)`. `ifelse` returns a result the same length as its condition, so it kept only the first element. Every paper of a given year got the score of the first paper of that year (smallest `uuid`). As a result, **`Z9_ave_rank`, `Z9_ave_zs` and `Z9_ave_log` in any `rcs_merged.csv` produced before the fix do not measure citation impact.**

The code now uses `if (...) ... else ...` and computes the definitions in §3.1 exactly. Expect these three columns to differ between old and new outputs.

Example output of the fixed code:

```text
  PY  Z9  Z9_rank  Z9_zs   Z9_log
2020   5     0.5    0       0.317
2020   0     0     -1      -1.12
2020  10     1      1       0.803
2021   3     0     -0.707  -0.707
2021   7     1      0.707   0.707
2022   4     0.5    0       0        <- only paper of its year
2023   2     0      0       0        <- all papers of the year tied: rank 0 (min-rank), z = 0
2023   2     0      0       0
```

**Port details:**

- `dplyr::percent_rank` uses **min-rank for ties**. In pandas this is `rank(method="min")`.
- `NA` values in `Z9` keep `NA` and are ignored by the cluster mean (`na.rm = TRUE`).
- `scale()` uses the sample SD (`ddof=1` in pandas/numpy).

---

## 4. Cluster dynamics

### `participation` ([02_rcs.R:167](pipelines/reports/helpers/02_rcs.R#L167))

$$
\text{participation} = \text{round}\!\left(\frac{\text{dmax}}{n_c},\ 3\right)
$$

`dmax` is the `X_E` of the cluster's hub, its most connected paper.

- When `X_E` is the hub's degree within the cluster, this is the share of the cluster that is directly linked to the hub. It is usually between 0 and 1. High values mean a cluster organized around a single paper (star-shaped). Low values mean a more distributed cluster.
- **If `X_E` was missing in the input, it was replaced by `Z9`** (§1.2). `participation` then becomes *max citations / cluster size* and can be much larger than 1. Check which definition of `X_E` the AWS version uses.

### `growth_rate` ([02_rcs.R:73-87](pipelines/reports/helpers/02_rcs.R#L73-L87) and [04_cluster_reports.R:198-238](pipelines/reports/helpers/04_cluster_reports.R#L198-L238))

**Input: `report_PY_proportions.csv`**

This file is a wide table with one row per cluster (ordered by `X_C`) and one column per year, in ascending order.

- It is built with `prop.table(freq, margin = 2)`. That means it is **normalized by column (by year)**. Each cell is:

$$
p_{c,y} = \frac{\#\text{docs of cluster } c \text{ in year } y}{\#\text{docs of all clusters in year } y}
$$

  This is the cluster's share of that year's output. Each year column sums to 1 across clusters. It is **not** the share of the cluster's own papers published in that year.
- Only years that occur in the data get a column. Missing years are skipped, not filled with zeros.

**Formula** (`year_range = 4`)

With $y_L$ the last year column and $y_{L-k}$ the column $k$ positions before it, the R code takes the 4 year-to-year differences of the last 5 columns, sums them, and divides by `year_range - 1 = 3`. The sum telescopes:

$$
\text{growth\_rate}_c = \frac{\sum_{k=0}^{3} (p_{c,y_{L-k}} - p_{c,y_{L-k-1}})}{3} = \frac{p_{c,y_L} - p_{c,y_{L-4}}}{3}
$$

It is the change in the cluster's share of yearly output between the 5th-to-last and the last year column, divided by 3. Positive means the cluster is gaining share of the field. Negative means it is losing share.

**Quirks to reproduce, or decide to drop:**

- The span covers 4 differences but the division is by 3. Keep the `/3` if you want to match the R output.
- The columns are *positional*. If a year is missing from the data, the "last 5 columns" cover more than 5 calendar years.
- The last year is often incomplete, so its share can be noisy.
- Returns `0` for every cluster if `report_PY_proportions.csv` does not exist (e.g. `PY` is not in `categorical_simple_wide_reports`).
- Returns `0` for every cluster if `max(PY) - min(PY) <= 4`.
- If the span is more than 4 but fewer than 5 distinct years exist, R reaches into the `cluster` column and fails. Guard against this in the port.
- The vector is assigned to clusters **by position**. This works because both the proportions file and `rcs` are ordered by `sort(unique(X_C))`.

### `rcs_label`: research-front type ([02_rcs.R:59-71](pipelines/reports/helpers/02_rcs.R#L59-L71) and [02_rcs.R:168-171](pipelines/reports/helpers/02_rcs.R#L168-L171))

There are two coordinates:

```
X = cluster_year - network_year     # is the cluster younger (+) or older (-) than the network?
Y = hub_year     - cluster_year     # is the hub newer (+) or older (-) than the cluster's average paper?
```

X and Y use the **unrounded** means: `cluster_year_raw = mean(PY)` of the cluster and `network_year_raw = mean(PY)` of all docs at the level. The 1-decimal `cluster_year` (`PY_ave`) and `network_year` are only for display. `hub_year` is an integer. `NA` values for X or Y become `0`. X and Y are written to `rcs.csv`.

> Changed on 2026-11-30. Before that, X and Y were computed from the 1-decimal values, so X or Y was often exactly 0 and the combined labels (`M & I`, `CENTERED`, …) were over-represented. Labels in older outputs may differ.

| Condition | `rcs_label` (exact string) |
|---|---|
| X > 0, Y > 0 | `Change Maker` |
| X > 0, Y < 0 | `Incremental` |
| X < 0, Y > 0 | `Breaktrough` *(sic, misspelled in the code; keep it if downstream matches on the string)* |
| X < 0, Y < 0 | `Matured` |
| X = 0, Y > 0 | `B & CM` |
| X = 0, Y < 0 | `M & I` |
| X > 0, Y = 0 | `CM & I` |
| X < 0, Y = 0 | `B & M` |
| X = 0, Y = 0 | `CENTERED` |

The zero cases are exact equality on full-precision values, so they are now rare: a cluster's mean year has to equal the network mean exactly, or the hub's year has to equal the cluster mean exactly. In the port, compute X and Y from unrounded means. Don't round first.

---

## 5. Reference implementation (pandas)

This is a minimal sketch that follows the definitions above and matches the fixed R code.

```python
import numpy as np
import pandas as pd

def rcs_indicators(df: pd.DataFrame, py_props: pd.DataFrame | None = None) -> pd.DataFrame:
    """df: one row per document at a level, with X_C, PY, Z9, X_E (PY already cleaned/clamped)."""
    df = df.copy()
    network_year    = df.PY.mean()                  # unrounded, for rcs_label
    current_year    = df.PY.max()
    global_mean_age = (current_year - df.PY).mean()
    global_mean_py  = df.PY.mean()

    # Per-doc Z9 normalization, grouped by year across the whole level
    g = df.groupby("PY")["Z9"]
    n = g.transform("size")
    df["Z9_rank"] = np.where(n > 1, (g.rank(method="min") - 1) / (n - 1), 0.5)
    sd = g.transform(lambda s: s.std(ddof=1))
    df["Z9_zs"] = np.where((n > 1) & (sd > 0), (df.Z9 - g.transform("mean")) / sd, 0.0)
    lg = np.log(df.Z9 + 1).groupby(df.PY)
    lsd = lg.transform(lambda s: s.std(ddof=1))
    df["Z9_log"] = np.where((n > 1) & (lsd > 0), (np.log(df.Z9 + 1) - lg.transform("mean")) / lsd, 0.0)

    rows = []
    for cl, cd in df.groupby("X_C", sort=True):
        size = len(cd)
        cluster_year = round(cd.PY.mean(), 1)
        sum_cites = cd.Z9.sum()
        hub = cd.loc[cd.X_E.idxmax()]               # first max; match R row order (uuid) for ties
        n_y = cd.PY.map(cd.PY.value_counts())
        mean_age = (current_year - cd.PY).mean()
        X = cd.PY.mean() - network_year             # unrounded
        Y = hub.PY - cd.PY.mean()
        rows.append(dict(
            cluster=cl,
            PY_weighted_mean_z9=(cd.PY * cd.Z9).sum() / sum_cites if sum_cites > 0 else cluster_year,
            PY_weighted_mean_freq=(cd.PY * n_y).sum() / n_y.sum(),
            PY_price_index=(cd.PY >= current_year - 5).mean(),
            PY_mean_age=mean_age,
            PY_norm_age=mean_age / global_mean_age if global_mean_age != 0 else 0,
            PY_norm=cluster_year / global_mean_py if global_mean_py != 0 else 0,
            Z9_ave_rank=cd.Z9_rank.mean(),
            Z9_ave_zs=cd.Z9_zs.mean(),
            Z9_ave_log=cd.Z9_log.mean(),
            participation=round(hub.X_E / size, 3),
            rcs_label=label(X, Y),
        ))
    out = pd.DataFrame(rows)

    # growth_rate: py_props = clusters x years, column-normalized (each year sums to 1)
    if py_props is not None and (df.PY.max() - df.PY.min()) > 4 and py_props.shape[1] >= 5:
        p = py_props.sort_index(axis=1)             # years ascending; rows aligned to sorted X_C
        out["growth_rate"] = ((p.iloc[:, -1] - p.iloc[:, -5]) / 3).to_numpy()
    else:
        out["growth_rate"] = 0.0
    return out

def label(x, y):
    if x > 0 and y > 0:  return "Change Maker"
    if x > 0 and y < 0:  return "Incremental"
    if x < 0 and y > 0:  return "Breaktrough"
    if x < 0 and y < 0:  return "Matured"
    if x == 0 and y > 0: return "B & CM"
    if x == 0 and y < 0: return "M & I"
    if x > 0 and y == 0: return "CM & I"
    if x < 0 and y == 0: return "B & M"
    return "CENTERED"
```

To build `py_props` from the documents:

```python
py_props = pd.crosstab(df.X_C, df.PY, normalize="columns")
```

---

## 6. Quick summary

| Column | One-line definition | Range / typical |
|---|---|---|
| `PY_weighted_mean_z9` | Mean year of the cluster's papers, weighted by citations | a year |
| `PY_weighted_mean_freq` | Mean year weighted by how many cluster papers share that year (Σy·n²/Σn²) | a year |
| `PY_price_index` | Share of papers with `PY ≥ max(PY) − 5` | 0–1 |
| `PY_mean_age` | Mean of `max(PY) − PY` | years |
| `PY_norm_age` | `PY_mean_age / global_mean_age` | ~0–2, where 1 = network average |
| `PY_norm` | `round(mean PY, 1) / global mean PY` | ≈ 1.00 |
| `Z9_ave_rank` | Mean within-year citation percentile (outputs before 2026-11-30 are wrong, §3.2) | 0–1 |
| `Z9_ave_zs` | Mean within-year citation z-score | ~0 |
| `Z9_ave_log` | Mean within-year z-score of ln(Z9+1) | ~0 |
| `participation` | Hub `X_E` / cluster size, rounded to 3 decimals | 0–1 if `X_E` is degree |
| `growth_rate` | (share of last-year output − share 4 year-columns earlier) / 3 | small ±, sums to ~0 across clusters |
| `rcs_label` | Quadrant of (cluster mean year − network mean year, hub year − cluster mean year), unrounded | 9 labels |
