# Research log

## Failed or abandoned approaches
- **Alipio-Correa PDFs at the URLs in the brief** return 404. Work began from the poster on his research page. The full manuscript (3 July 2026) was consulted later in a private copy, which is not redistributed here, and the implementation was checked against it. Theorem numbers follow the manuscript. The supplement and code were not available.
- **Doubly robust average spillover**: computed for seven mappings in the original pool and for 31 auxiliary countries. Not credible in any version (see report, section 7).
- **Level 3 bounds**: not feasible with 15 donors.
- **Imbens-Manski intervals**: computed, clipped to the Level 1 set, not used. The manuscript itself advises against delta-method inference with concentrated weights.
- **World-trade synthetic control with our own predictor weights**: 17 predictors and 14 units make them non-unique. We use the authors' stored predictor weights. The 1972 synthetic value changes by less than 0.1.
- **Pre-1960 sugar imports by country**: the 1960 Statistical Abstract (OCR) had no such table.

## Findings about the replication package
- Stored p-values are cumulative placebo ranks; the README formula is year-specific.
- World-trade and US-trade weights in the working paper (Table 4) differ from the package.
- `results/gdp-spillover-results.dta` has no generating code or documentation. Suffix meanings are unknown. Ask the authors.
- GitHub repository and zip: 4 of 747 files differ (`.gitattributes` and `README.md` are only in the repository; `function_SCM-CS_v09_stata.do` and `VenezuelanSubsidies.csv` differ). The differences were not inspected.

## Deviations from the brief
- `rmarkdown`/`bookdown` in place of Quarto, which is not installed: `paper/report.Rmd`.
- The authors' Stata code was not run (no Stata). Replication is against their stored output.
- E4 and E5h use post-1959 data for lack of earlier sources. E5h is descriptive.
- E1, E3 and similar mappings leave most weight unexposed, so the main bounds use E5 (all donors), the choice that is safe against missing an exposed donor.
- An inclusive synthetic control was added as an extreme-case check.
- The direct investment channel was added after the results for sugar and aid were known. Its rule and parameters were fixed before its effect was computed, and reuse the three existing scenarios. Sugar and aid alone explain 0.1, 0.9 and 10.4% of the 1972 gap (conservative, central, generous); with direct investment, 0.3, 1.8 and 15.2%.

## Unresolved assumptions
- Floor on unexposed donor income (varied in four ways).
- Calibration parameters: share caused by the Revolution, investment share, return, multiplier. The 75 kt cap on US sales of minor suppliers and Brazil's constant 1967 US sales are assumptions.
- The income effect of 1964 regime changes comes from a secondary summary of Absher, Grier and Grier (2023).
- Comparisons with "published" values use the working paper of May 2026.

## Remaining opportunities
- Private investment from countries other than the United States.
- Country-year US sugar imports from Senate or USDA quota reports.
- Joint inference for the synthetic control and the spillover bounds.
- Ask Alipio-Correa for the supplement, the code and his companion project on synthetic control under interference.
