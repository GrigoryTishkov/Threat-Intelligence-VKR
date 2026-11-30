source('R/analysis.R', encoding = 'UTF-8')
export_results()
writeLines(capture.output(sessionInfo()), 'output/sessionInfo.txt')
cat('Tables and reading copy: output/. R session recorded.\n')
