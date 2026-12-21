# Figure repository

Supplementary figure and table numbers follow their order in
`extra/supplementary_information/supplementary_information.tex`.

## Figure list

| Figure | Image | Source data | Description |
| --- | --- | --- | --- |
| 1 | [SVG](figure1.svg) | [CSV](figure1.csv) | Observed and counterfactual life expectancy trajectories by country |
| 2 | [SVG](figure2.svg) | [CSV](figure2.csv) | Typology of life expectancy deficit trajectories |
| 3 | [SVG](figure3.svg) | [CSV](figure3.csv) | Annual and combined-period life expectancy deficits by country |
| 4 | [SVG](figure4.svg) | [CSV](figure4.csv) | Age decomposition of life expectancy deficits |
| 5 | [SVG](figure5.svg) | [CSV](figure5.csv) | Demonstration of possible life expectancy futures |
| S1 | [SVG](figureS1.svg) | [CSV](figureS1.csv) | Overall life expectancy deficits by sex, 2020–2024 |
| S2 | [SVG](figureS2.svg) | [CSV](figureS2.csv) | Annual and combined-period female life expectancy deficits |
| S3 | [SVG](figureS3.svg) | [CSV](figureS3.csv) | Annual and combined-period male life expectancy deficits |
| S4 | [SVG](figureS4.svg) | [CSV](figureS4.csv) | Age decomposition of female life expectancy deficits |
| S5 | [SVG](figureS5.svg) | [CSV](figureS5.csv) | Age decomposition of male life expectancy deficits |
| S6 | [PNG](figureS6.png) | [CSV](figureS6.csv) | Estimated and raw bias correction factors, Austrian females |
| S7 | [PNG](figureS7.png) | [CSV](figureS7.csv) | Corrected, unadjusted, and HMD benchmark death rates, Austrian females |
| S8 | [SVG](figureS8.svg) | Not applicable (illustration) | Illustration of p-value calculation |
| S9 | [SVG](figureS9.svg) | [CSV](figureS9.csv) | Life expectancy estimates compared with HMD and Eurostat |
| S10 | [SVG](figureS10.svg) | [CSV](figureS10.csv) | Alternative excess mortality measures, 2020–2024 |
| S11 | [SVG](figureS11.svg) | [CSV](figureS11.csv) | Deficit typology, 20-year fitting period |
| S12 | [SVG](figureS12.svg) | [CSV](figureS12.csv) | Deficit typology, 10-year fitting period |
| S13 | [SVG](figureS13.svg) | [CSV](figureS13.csv) | Annual deficits, 20-year fitting period |
| S14 | [SVG](figureS14.svg) | [CSV](figureS14.csv) | Annual deficits, 10-year fitting period |
| S15 | [SVG](figureS15.svg) | [CSV](figureS15.csv) | Life expectancy forecasts under alternative counterfactual models |
| S16 | [SVG](figureS16.svg) | [CSV](figureS16.csv) | Country rankings under alternative counterfactual models |
| S17 | [SVG](figureS17.svg) | [CSV](figureS17.csv) | Deficit trajectories and clusters under alternative counterfactual models |
| S18 | [SVG](figureS18.svg) | [CSV](figureS18.csv) | Within-cluster sum of squares and average silhouette width |

| Table | Data | Description |
| --- | --- | --- |
| S1 | [CSV](tableS1.csv) | Annual and overall life expectancy deficits, 2020–2024, for both sexes combined, including prediction intervals and p-values |
| S2 | [CSV](tableS2.csv) | Data sources by country and year |
| S3 | [CSV](tableS3.csv) | Regional cluster assignments under different clustering procedures |

## Data provenance

| Figure | Numerical source |
| --- | --- |
| 1 | `out/60-e0trends.csv`, exported by `src/60-plot_e0_trends.R` |
| 2 | `out/60-e0deficittypology.csv`, exported by `src/60-plot_e0_trends.R` |
| 3 | `out/61-e0deficitbyyear_total.csv`, exported by `src/61-plot_e0_deficits.R` |
| 4 | `out/62-e0deficitage_total.csv`, exported by `src/62-plot_e0_deficits_age_decomposition.R` |
| 5 | Illustration only |
| S1 | `out/61-e0deficitbysex.csv` |
| S2 | `out/61-e0deficitbyyear_female.csv` |
| S3 | `out/61-e0deficitbyyear_male.csv` |
| S4 | `out/62-e0deficitage_female.csv` |
| S5 | `out/62-e0deficitage_male.csv` |
| S6 | `out/31-analysisinput_bias_corrected.rds`; `out/30-analysisinput.rds` supplies the original death counts for the empirical correction ratio. Restricted to Austrian females. |
| S7 | `out/31-analysisinput_bias_corrected.rds`, restricted to Austrian females |
| S8 | Illustration; the export script does not create a CSV |
| S9 | `out/91-e0benchmark.xlsx`, the plotting-data workbook saved by `src/91-benchmark_check_e0.R` |
| S10 | `out/92-excessmeasures20_24.csv` |
| S11 | `out/60-e0deficittypology.csv`, also used for main-text Figure 2 |
| S12 | `extra/counterfactual_sensitivity/out/60-e0deficittypology.csv` |
| S13 | `out/61-e0deficitbyyear_total.csv`, also used for main-text Figure 3 |
| S14 | `extra/counterfactual_sensitivity/out/61-e0deficitbyyear_total.csv` |
| S15 | `out/95-expected_by_model.csv` |
| S16 | `out/95-deficit_rank_by_model.csv` |
| S17 | `out/95-deficit_cluster_by_model.csv` |
| S18 | Full join of `out/51-cluster_elbow.csv` and `out/51-cluster_silhouette.csv` by `k`, sorted by `k` |

| Table | Source |
| --- | --- |
| S1 | `out/71-e0deficits.csv`, restricted to `sex == 'Total'` |
| S2 | `out/72-datasources.tex`, converted to CSV |
| S3 | `out/51-deficit_clusters.csv`, with labels adapted for readability |

