# Manuscript figures

Canonical submission PDFs are written to `figures/Figure_1.pdf`, `figures/Figure_2.pdf`, and `figures/Figure_3.pdf` (vector, Helvetica embedded via `cairo_pdf`, 18.3 cm wide).

From the repository root:

```bash
Rscript run_figures.R            # all three
Rscript run_figures.R --only 1
```

Or source a script inside the RStudio project:

```r
source("R/figures/fig01_pipeline_schematic.R")
source("R/figures/fig02.R")
source("R/figures/fig03.R")
```

| Script | Output | Needs |
|--------|--------|-------|
| `fig01_pipeline_schematic.R` | `figures/Figure_1.pdf` | primary CSVs + `supporting/env_records.csv`; icons in `assets/` |
| `fig02a_harmonization_uniques.R` | Fig. 2A panel | R/01–R/07 outputs + raw inputs |
| `fig02b_env_qc_flow.R` | Fig. 2B panel | `data/intermediate/validation/flow_stages.csv` (from R/01) |
| `fig02c_env_measurement_map.R` | Fig. 2C panel | `supporting/env_records.csv` + shapefile |
| `fig02.R` | `figures/Figure_2.pdf` | the three Fig. 2 panel scripts |
| `fig03a_antibiotic_coverage.R` | Fig. 3A panel | env_records, env_province, resistance_province |
| `fig03b_env_carss_venn.R` | Fig. 3B panel | env_records, resistance_province |
| `fig03c_env_antibiotics_map.R` | Fig. 3C panel | env_province + shapefile |
| `fig03.R` | `figures/Figure_3.pdf` | the three Fig. 3 panel scripts |

Figure 1 box counts are computed from the curated tables when the script runs. Icons (`R/figures/assets/*.rgba`) are the literature, CARSS, and NBS marks.

Panel scripts may also write regenerable `figures/fig0Xa_*.pdf` / `.png` intermediates; those are gitignored. `figures/figures.odp` and `figures/figures.pdf` are legacy layout drafts and are not part of the reproduce path.
