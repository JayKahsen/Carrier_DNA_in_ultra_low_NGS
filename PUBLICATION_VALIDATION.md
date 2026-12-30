# Publication audit - 29 December 2026

Article: https://doi.org/10.7171/001c.157570

| Check | Verified result | Limit or remaining work |
|---|---|---|
| Figures 1-5 | All four scripts completed; corrected plots also passed source-from-another-directory execution. | Plots closely match published distributions, colors, panel arrangements, and displayed statistics. Minor spacing and rasterization differ. |
| Input identity | All six analysis input files unchanged; regenerated shared df2 RDS byte-identical to the pre-audit archive. | This verifies retained analysis identity, not reconstruction from raw sequencing. |
| Display repairs | Restored Mean On Target Reads label, community facet titles, duplicate-rate y-axis and legend. | Statistics and data transformations unchanged. |
| Figure 5 | Recomputed regression displays slope -27.1, intercept 49.9, R-squared 0.94, matching publication. | Point jitter and rendered dimensions need not be pixel-identical. |
| Publication reference | Downloaded final nine-page JBT article; previous twenty-page PDF was a preprint. | Preprint retained in local_history; final PDF in publication and reading library. |

Evidence: local `validation/` contains run logs, before/after SHA-256 checks, and rendered paper comparisons. `local_history/before_publication_audit_20261229.zip` preserves the pre-run inputs and outputs. Figures are recalculated, not copied from the publication.
