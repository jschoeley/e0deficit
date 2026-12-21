# Prepare supplementary figure and table repository
#
# Run from the repository root. Number figures and tables in LaTeX order.
# Each figure is SVG or PNG with a CSV of its data, except illustration S8.
# Table data is exported as CSV.

# Init --------------------------------------------------------------------

root <- '.'
destination <- './extra/source_data'
input <- function(path) file.path(root, path)
output <- function(path) file.path(destination, path)

# Functions ---------------------------------------------------------------

write_data <- function(data, number) {
  stopifnot(nrow(data) > 0L)
  write.csv(data, output(paste0('figureS', number, '.csv')),
            row.names = FALSE, na = 'NA', fileEncoding = 'UTF-8')
}
copy_data <- function(source, number) {
  stopifnot(file.copy(input(source), output(paste0('figureS', number, '.csv')),
                      overwrite = TRUE))
}

# Identify figures used in supplementary ----------------------------------

figures <- c(
  '61-e0deficitbysex.pdf',
  '61-e0deficitbyyear_female.pdf',
  '61-e0deficitbyyear_male.pdf',
  '62-e0deficitage_female.pdf',
  '62-e0deficitage_male.pdf',
  '31-bias_correction_diagnostics_b.png',
  '31-bias_correction_diagnostics_a.png',
  '50-pval.pdf',
  '91-e0benchmark.pdf',
  '92-excessmeasures20_24.pdf',
  '60-e0deficittypology_20y_fitting_window.pdf',
  '60-e0deficittypology_10y_fitting_window.pdf',
  '61-e0deficitbyyear_total_20y_fitting_windows.pdf',
  '61-e0deficitbyyear_total_10y_fitting_windows.pdf',
  '95-expected_by_model.pdf',
  '95-deficit_rank_by_model.pdf',
  '95-deficit_cluster_by_model.pdf',
  '51-cluster_diagnostics.pdf'
)
tex <- readLines(input('extra/supplementary_information/supplementary_information.tex'))
included <- grep('^[[:space:]]*\\\\includegraphics', tex, value = TRUE)
included <- sub('.*\\{([^}]+)\\}.*', '\\1', included)
stopifnot(identical(included, unname(figures)))

# Convert supplementary figures to SVG ------------------------------------

# Convert PDFs to SVG; copy PNGs without conversion.
for (i in seq_along(figures)) {
  source <- input(file.path('extra/supplementary_information', figures[i]))
  if (grepl('\\.png$', source)) {
    stopifnot(file.copy(source, output(paste0('figureS', i, '.png')),
                        overwrite = TRUE))
  } else {
    status <- system2('pdftocairo', c('-svg', shQuote(source),
                                    shQuote(output(paste0('figureS', i, '.svg')))))
    if (status != 0L) stop('PDF conversion failed for S', i)
  }
}

# Write data for figures --------------------------------------------------

# S1-S5: additional results by sex, using the saved plotting data.
copy_data('out/61-e0deficitbysex.csv', 1)
copy_data('out/61-e0deficitbyyear_female.csv', 2)
copy_data('out/61-e0deficitbyyear_male.csv', 3)
copy_data('out/62-e0deficitage_female.csv', 4)
copy_data('out/62-e0deficitage_male.csv', 5)

# S6 and S7: use saved fitted correction factors, without refitting the GAM.
# Empirical factors use rounded counts, exactly as in src/31-rate_bias_correction.R.
corrected <- readRDS(input('out/31-analysisinput_bias_corrected.rds'))
raw <- readRDS(input('out/30-analysisinput.rds'))
diagnostic <- corrected[corrected$region == 'AT' & corrected$sex == 'Female', ]
raw_death <- raw$death[match(diagnostic$id, raw$id)]
diagnostic$empirical_correction <-
  round(diagnostic$deathrate_benchmark * diagnostic$population_py) / round(raw_death)
keys <- c('region', 'sex', 'year', 'age_start')
write_data(diagnostic[, c(keys, 'empirical_correction', 'deathrate_correctionfactor')], 6)
write_data(diagnostic[, c(keys, 'deathrate_uncorrected', 'deathrate_benchmark',
                         'deathrate_corrected')], 7)

# S8: illustration of p-value calculation; no numerical data needed.

# S9: the benchmark script saved its plotting data as an Excel workbook.
benchmark <- openxlsx::read.xlsx(input('out/91-e0benchmark.xlsx'), na.strings = '.')
write_data(benchmark, 9)

# S10: alternative excess mortality measures.
copy_data('out/92-excessmeasures20_24.csv', 10)

# S11: the 20-year typology is also used in main-text Figure 2.
copy_data('out/60-e0deficittypology.csv', 11)

# S12: local 10-year fitting period sensitivity results, deficit typology.
copy_data('extra/counterfactual_sensitivity/out/60-e0deficittypology.csv', 12)

# S13: the 20-year annual deficits are also used in main-text Figure 3.
copy_data('out/61-e0deficitbyyear_total.csv', 13)

# S14: local 10-year fitting period sensitivity results, annual deficits.
copy_data('extra/counterfactual_sensitivity/out/61-e0deficitbyyear_total.csv', 14)

# S15-S17: sensitivity to the choice of counterfactual model.
copy_data('out/95-expected_by_model.csv', 15)
copy_data('out/95-deficit_rank_by_model.csv', 16)
copy_data('out/95-deficit_cluster_by_model.csv', 17)

# S18: merge the elbow and silhouette tables for the cluster diagnostics.
elbow <- read.csv(input('out/51-cluster_elbow.csv'))
silhouette <- read.csv(input('out/51-cluster_silhouette.csv'))
cluster <- merge(elbow, silhouette, by = 'k', all = TRUE, sort = TRUE)
write_data(cluster, 18)

# Write data for tables ---------------------------------------------------

# Table S1: annual and overall deficits for both sexes combined, including
# prediction intervals and p-values, as used in out/71-e0deficits_total.html.
deficits <- read.csv(input('out/71-e0deficits.csv'), check.names = FALSE)
deficits_total <- deficits[deficits$sex == 'Total', ]
stopifnot(nrow(deficits_total) > 0L)
write.csv(deficits_total, output('tableS1.csv'), row.names = FALSE,
          na = 'NA', fileEncoding = 'UTF-8')

# Table S2: data sources by country and year, converted from TeX to CSV.
data_sources_tex <- readLines(input('out/72-datasources.tex'))
data_sources_rows <- grep('&', data_sources_tex, value = TRUE, fixed = TRUE)
data_sources_rows <- sub('\\\\\\\\[[:space:]]*$', '', data_sources_rows)
data_sources <- read.table(text = paste(data_sources_rows, collapse = '\n'),
                           header = TRUE, sep = '&', strip.white = TRUE,
                           quote = '', comment.char = '', colClasses = 'character',
                           check.names = FALSE)
stopifnot(nrow(data_sources) > 0L, ncol(data_sources) == 4L)
write.csv(data_sources, output('tableS2.csv'), row.names = FALSE,
          na = 'NA', fileEncoding = 'UTF-8')

# Table S3: regional cluster assignments; select columns and adapt labels.
cluster_assignments <- read.csv(input('out/51-deficit_clusters.csv'),
                                colClasses = 'character')
table_s3 <- cluster_assignments[, c('region_iso', 'cluster_dtw',
                                    'cluster_alpha', 'cluster_fixed')]
names(table_s3) <- c('Region', 'Hierarchical', 'Probabilistic', 'Non-probabilistic')
stopifnot(nrow(table_s3) > 0L)
write.csv(table_s3, output('tableS3.csv'), row.names = FALSE,
          na = 'NA', fileEncoding = 'UTF-8')
