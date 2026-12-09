# Manuscript tables

Scripts that build Tables 1–4 for the Scientific Data manuscript. Open the
`cn_antibiotics` RStudio project (working directory = package root), then:

```r
source("R/tables/tables_build.R")
```

| Script | Table | Needs pipeline outputs |
|--------|-------|------------------------|
| `tables_build.R` | Tables 1, 2, 4 (+ Table 3 md companion) | primary / supporting / meta CSVs + `data/intermediate/validation/` |
| `table03_select_spotcheck_papers.py` | optional Table 3 sampler | `supporting/env_records.csv` + `Data_Sources.csv` |

CSV outputs land in `tables/`. For reproducibility of the published manuscript, treat the frozen files under `tables/` as authoritative:

- `table03_spotcheck.csv` keeps hand-filled agreement scores; `tables_build.R` will not overwrite them once filled.
- `table04_unit_flags.csv` is rebuilt from the pipeline audit.

The Python helper only re-samples paper IDs and stages review folders **outside** this package (`../figures_sandbox/table03_spotcheck_papers/`). It is not required to regenerate the curated table CSVs shipped here:

```bash
python3 R/tables/table03_select_spotcheck_papers.py
```
