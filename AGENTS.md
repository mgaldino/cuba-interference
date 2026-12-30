# Notes for agents

- Read `docs/research_log.md` first.
- Never edit `original_replication/` or files in `data/external/`.
- Sign convention: tau = tau_hat + C, C = sum w_j delta_j. Percent spillovers are relative to unexposed income: delta = Y s / (1 + s).
- `adj_mad23` (corrected GDP including Soviet aid) is the primary outcome.
- P-values follow the authors' cumulative placebo rank.
- Exposure mappings are fixed in `docs/exposure_protocol.md`. New mappings go in as additions, labelled post hoc.
- Do not report Imbens-Manski intervals as inference here: weights are concentrated and n = 15.
- Papers are timeless documents: no references to earlier drafts.
