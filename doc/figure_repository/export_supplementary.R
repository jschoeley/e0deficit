# Prepare supplementary figure and table repository
#
# Each figure should be either svg or png and associated with a csv file
# holding the figures data. Table data is given in csv.

# Init --------------------------------------------------------------------

root <- '.'
destination <- './doc/figure_repository'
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

read_git_data <- function(path) {
  csv <- system2('git', c('-C', shQuote(root), 'show',
                          shQuote(paste0(fitting_10y_revision, ':', path))),
                 stdout = TRUE)
  if (!is.null(attr(csv, 'status'))) stop('Could not read Git source: ', path)
  read.csv(text = paste(csv, collapse = '\n'), check.names = FALSE)
}

# Identify figures used in supplementary ----------------------------------

figures <- c(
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
tex <- readLines(input('doc/methods_protocol/e0deficit_methods_protocol.tex'))
included <- grep('^[[:space:]]*\\\\includegraphics', tex, value = TRUE)
included <- sub('.*\\{([^}]+)\\}.*', '\\1', included)
stopifnot(identical(included, unname(figures)))

# Convert supplementary figures to svg ------------------------------------

# convert pdf's to svg's, don't convert png's
for (i in seq_along(figures)) {
  source <- input(file.path('doc/methods_protocol', figures[i]))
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

# S1 and S2: use saved fitted correction factors, without refitting the GAM.
# Empirical factors use rounded counts, exactly as in src/31-rate_bias_correction.R.
corrected <- readRDS(input('out/31-analysisinput_bias_corrected.rds'))
raw <- readRDS(input('out/30-analysisinput.rds'))
diagnostic <- corrected[corrected$region == 'AT' & corrected$sex == 'Female', ]
raw_death <- raw$death[match(diagnostic$id, raw$id)]
diagnostic$empirical_correction <-
  round(diagnostic$deathrate_benchmark * diagnostic$population_py) / round(raw_death)
keys <- c('region', 'sex', 'year', 'age_start')
write_data(diagnostic[, c(keys, 'empirical_correction', 'deathrate_correctionfactor')], 1)
write_data(diagnostic[, c(keys, 'deathrate_uncorrected', 'deathrate_benchmark',
                         'deathrate_corrected')], 2)

# S3: This is an illustration. No data needed.

# S4: the original benchmark script saved its plotting data as an Excel workbook.
benchmark <- openxlsx::read.xlsx(input('out/91-e0benchmark.xlsx'), na.strings = '.')
write_data(benchmark, 4)

# S5: copy existing csv
copy_data('out/92-excessmeasures20_24.csv', 5)

# S6: the 20-year version of the plot is just the one we use in the paper
copy_data('out/60-e0deficittypology.csv', 6)

# S7: the 10 year fitting periods figures have their data in a separate
# git branch. We extract it from there.
fitting_10y_revision <- '15058cd4e0249b1b79e9d838f10ad2e774d01f52'
typology_10y <- read_git_data('out/60-e0deficittypology.csv')
write_data(typology_10y, 7)

# S8: the 20 year deficit by year is just the one we use in the paper
copy_data('out/61-e0deficitbyyear_total.csv', 8)

# S9: the 10 year fitting periods figures have their data in a separate
# git branch. We extract it from there.
annual_10y <- read_git_data('out/61-e0deficitbyyear_total.csv')
write_data(annual_10y, 9)

# S10,11,12, copy existing csv's
copy_data('out/95-expected_by_model.csv', 10)
copy_data('out/95-deficit_rank_by_model.csv', 11)
copy_data('out/95-deficit_cluster_by_model.csv', 12)

# S13: merge the elbow and silhouette tables for this plot
elbow <- read.csv(input('out/51-cluster_elbow.csv'))
silhouette <- read.csv(input('out/51-cluster_silhouette.csv'))
cluster <- merge(elbow, silhouette, by = 'k', all = TRUE, sort = TRUE)
write_data(cluster, 13)

# TableS1: convert from tex to csv
data_sources_tex <- readLines(input('out/72-datasources.tex'))
data_sources_rows <- grep('&', data_sources_tex, value = TRUE, fixed = TRUE)
data_sources_rows <- sub('\\\\\\\\[[:space:]]*$', '', data_sources_rows)
data_sources <- read.table(text = paste(data_sources_rows, collapse = '\n'),
                           header = TRUE, sep = '&', strip.white = TRUE,
                           quote = '', comment.char = '', colClasses = 'character',
                           check.names = FALSE)
stopifnot(nrow(data_sources) > 0L, ncol(data_sources) == 4L)
write.csv(data_sources, output('tableS1.csv'), row.names = FALSE,
          na = 'NA', fileEncoding = 'UTF-8')

# TableS2: select columns and adapt labels
cluster_assignments <- read.csv(input('out/51-deficit_clusters.csv'),
                                colClasses = 'character')
table_s2 <- cluster_assignments[, c('region_iso', 'cluster_dtw',
                                    'cluster_alpha', 'cluster_fixed')]
names(table_s2) <- c('Region', 'Hierarchical', 'Probabilistic', 'Non-probabilistic')
stopifnot(nrow(table_s2) > 0L)
write.csv(table_s2, output('tableS2.csv'), row.names = FALSE,
          na = 'NA', fileEncoding = 'UTF-8')
