# Run only after an intentional edit of the detailed publication register.
source('R/analysis.R', encoding = 'UTF-8')
pub <- load_corpus('publications')
detailed <- load_detailed(pub)
validate_corpus(detailed, 'publications_detailed')
derived <- derive_publications(detailed, publication_mapping(), pub)
write.csv(derived, file.path(project_root, 'data/publications_assessments.csv'),
          row.names = FALSE, fileEncoding = 'UTF-8')
cat('Main publication matrix rebuilt; review the prose and run R/validate.R.\n')
