# Interference and the economic consequences of the Cuban Revolution

How much of the estimated effect in Bastos, Geloso and Bologna Pavlik (JDE 2026) could come from interference between Cuba and its synthetic control donors?

**Rerun everything:** `Rscript run_all.R` (about one minute plus downloads; needs R >= 4.4, pandoc and xelatex). Package versions: `renv.lock` (`renv::restore()`).

| Deliverable | File |
|---|---|
| Technical report (English) | `paper/report.pdf`, `paper/report.html` |
| Draft note | `paper/comment.pdf` |
| Research log | `docs/research_log.md` |
| Exposure protocol | `docs/exposure_protocol.md` |

`R/01`-`R/10` run in order; `R/bounds_functions.R` holds the method; `tests/` checks it against linear programming, brute force and the authors' stored results. Tables are in `output/tables` (T01-T32) and figures in `output/figures`.

**Third-party material is not included.** `R/01_download.R` fetches the external data (`data/external/PROVENANCE.md`) and the replication package from its authors' repository, https://github.com/jpmvbastos/cuba-forsaken-road, pinned to one commit. The papers discussed are cited in `paper/references.bib`.

Status: work in progress. The note is a draft, and comparisons with published values use the working paper of May 2026.
