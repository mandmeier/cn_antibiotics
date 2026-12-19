# Manual Zenodo steps (status)

## Done

- Data deposit published (restricted files). **Cite the concept DOI** (stable across versions): https://doi.org/10.5281/zenodo.22807174  
  Current version DOI (v3, 16,401 resistance rows, 19 Dec 2026): https://doi.org/10.5281/zenodo.25430939  
- Software archive (concept DOI): https://doi.org/10.5281/zenodo.22807985  
  Current software version DOI (GitHub release v1.1.1): https://doi.org/10.5281/zenodo.25431067  

- Repo scaffolding + source licensing docs: `LICENSE`, `CITATION.cff`, `.zenodo.json`, `SOURCES_AND_LICENSES.md`, `deposit/README_deposit.md`, `R/08_stage_deposit.R`

Rebuild the local zip after curated-file or deposit-README updates:

```bash
Rscript R/08_stage_deposit.R
```

**Avoid the version-DOI loop:** `deposit/README_deposit.md` cites only the **concept DOI**. Do **not** re-upload a new Zenodo version solely to refresh a version DOI string inside the zip. Upload a new version only when curated **data/files** change (or you intentionally want a new pinned snapshot).

## Sync licensing text to the published Zenodo data record

On the **latest** data record (concept DOI resolves there) → **Edit**:

1. Replace **Description** with the “Sources, licensing, and attribution” section from `deposit/README_deposit.md` (or the full README body).
2. Add **Related works**:
   - Is derived from / Documents → `10.6084/m9.figshare.19692241.v1` (Dataset)
   - Is derived from / Documents → `10.1038/s41597-022-01384-5` (Publication)
   - Is compiled by → `https://github.com/mandmeier/cn_antibiotics` (Software) — already present
   - Is supplemented by → `10.5281/zenodo.22807985` (Software)
3. Keep license **CC BY 4.0** and copyright naming both creators.
4. Metadata-only edits do not require a new file version.

## Software v1.1.1 status

GitHub release `v1.1.1` auto-archived and published on Zenodo as https://doi.org/10.5281/zenodo.25431067. Cite the concept DOI `10.5281/zenodo.22807985` in the paper; pin the version DOI when you need the exact snapshot. The earlier identifier `10.5281/zenodo.22807986` is the v1.0.1 version DOI, not the concept DOI.

## Your remaining steps (round 1)

1. Grant **file access** on the data record to editors/reviewers when you have them.
2. GitHub is public; leave as-is unless the journal asks otherwise.
3. On the data record, change the related-work software DOI from `10.5281/zenodo.22807986` to `10.5281/zenodo.22807985`.

## At acceptance

1. Open the Zenodo **data** files (public download) under CC BY 4.0.
2. Confirm DOIs plus Zhang Figshare citation in the Data Descriptor Data Availability section:
   - Data (concept): https://doi.org/10.5281/zenodo.22807174
   - Data (v3): https://doi.org/10.5281/zenodo.25430939
   - Software (concept): https://doi.org/10.5281/zenodo.22807985  
   - Software (v1.1.1): https://doi.org/10.5281/zenodo.25431067
   - Zhang Figshare: https://doi.org/10.6084/m9.figshare.19692241.v1
