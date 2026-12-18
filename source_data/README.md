# Figure repository

## Figure list

| Figure | Image | Source data | Description |
| --- | --- | --- | --- |
| 1 | [SVG](figure1.svg) | [CSV](figure1.csv) | Observed and counterfactual life expectancy trajectories by country |
| 2 | [SVG](figure2.svg) | [CSV](figure2.csv) | Typology of life expectancy deficit trajectories |
| 3 | [SVG](figure3.svg) | [CSV](figure3.csv) | Annual and combined-period life expectancy deficits by country |
| 4 | [SVG](figure4.svg) | [CSV](figure4.csv) | Age decomposition of life expectancy deficits |
| S1 | [PNG](figureS1.png) | [CSV](figureS1.csv) | Estimated and raw bias correction factors, Austrian females |
| S2 | [PNG](figureS2.png) | [CSV](figureS2.csv) | Corrected, unadjusted, and HMD benchmark death rates, Austrian females |
| S3 | [SVG](figureS3.svg) | Not applicable (illustration) | Illustration of p-value calculation |
| S4 | [SVG](figureS4.svg) | [CSV](figureS4.csv) | Life expectancy estimates compared with HMD and Eurostat |
| S5 | [SVG](figureS5.svg) | [CSV](figureS5.csv) | Alternative excess mortality measures, 2020–2024 |
| S6 | [SVG](figureS6.svg) | [CSV](figureS6.csv) | Deficit typology, 20-year fitting period |
| S7 | [SVG](figureS7.svg) | [CSV](figureS7.csv) | Deficit typology, 10-year fitting period |
| S8 | [SVG](figureS8.svg) | [CSV](figureS8.csv) | Annual deficits, 20-year fitting period |
| S9 | [SVG](figureS9.svg) | [CSV](figureS9.csv) | Annual deficits, 10-year fitting period |
| S10 | [SVG](figureS10.svg) | [CSV](figureS10.csv) | Life expectancy forecasts under alternative counterfactual models |
| S11 | [SVG](figureS11.svg) | [CSV](figureS11.csv) | Country rankings under alternative counterfactual models |
| S12 | [SVG](figureS12.svg) | [CSV](figureS12.csv) | Deficit trajectories and clusters under alternative counterfactual models |
| S13 | [SVG](figureS13.svg) | [CSV](figureS13.csv) | Within-cluster sum of squares and average silhouette width |

## Table list

| Table | Data | Description |
| --- | --- | --- |
| S1 | [CSV](tableS1.csv) | Data sources by country and year |
| S2 | [CSV](tableS2.csv) | Regional cluster assignments under different clustering procedures |

## Data provenance

| Figure | Numerical source |
| --- | --- |
| 1 | `out/60-e0trends.csv`, exported by `src/60-plot_e0_trends.R` |
| 2 | `out/60-e0deficittypology.csv`, exported by `src/60-plot_e0_trends.R` |
| 3 | `out/61-e0deficitbyyear_total.csv`, exported by `src/61-plot_e0_deficits.R` |
| 4 | `out/62-e0deficitage_total.csv`, exported by `src/62-plot_e0_deficits_age_decomposition.R` |
| S1 | `out/31-analysisinput_bias_corrected.rds`; `out/30-analysisinput.rds` supplies the original death counts for the empirical correction ratio. Restricted to Austrian females. |
| S2 | `out/31-analysisinput_bias_corrected.rds`, restricted to Austrian females |
| S3 | Illustration; the export script does not create a CSV |
| S4 | `out/91-e0benchmark.xlsx`, the plotting-data workbook saved by `src/91-benchmark_check_e0.R` |
| S5 | `out/92-excessmeasures20_24.csv` |
| S6 | `out/60-e0deficittypology.csv`, also used for main-text Figure 2 |
| S7 | `out/60-e0deficittypology.csv` at Git revision `15058cd4e0249b1b79e9d838f10ad2e774d01f52` on the `counterfactual` branch |
| S8 | `out/61-e0deficitbyyear_total.csv`, also used for main-text Figure 3 |
| S9 | `out/61-e0deficitbyyear_total.csv` at Git revision `15058cd4e0249b1b79e9d838f10ad2e774d01f52` on the `counterfactual` branch |
| S10 | `out/95-expected_by_model.csv` |
| S11 | `out/95-deficit_rank_by_model.csv` |
| S12 | `out/95-deficit_cluster_by_model.csv` |
| S13 | Full join of `out/51-cluster_elbow.csv` and `out/51-cluster_silhouette.csv` by `k`, sorted by `k` |

| Table | Source |
| --- | --- |
| S1 | `out/72-datasources.tex`, converted to CSV |
| S2 | `out/51-deficit_clusters.csv`, with labels adapted for readability |

