# Explicit, optional environment setup; never run during validation.
if (!requireNamespace('renv', quietly = TRUE)) install.packages('renv', repos = 'https://cloud.r-project.org')
if (file.exists('renv.lock')) {
  renv::restore(prompt = FALSE)
} else {
  renv::init(bare = TRUE)
  renv::install(c('testthat', 'knitr', 'rmarkdown'))
  renv::snapshot(type = 'all', prompt = FALSE)
}
