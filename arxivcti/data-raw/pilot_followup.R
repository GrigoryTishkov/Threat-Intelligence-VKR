# Пилот, 11.11.2026: действия после выбора набора для извлечения.
#   Rscript data-raw/pilot_followup.R prepare   — тексты 10 публикаций для вкладки «Разметка»
#   Rscript data-raw/pilot_followup.R runs <PID основного прогона>
#     ждёт окончания прогона публикаций, отобранных системой, затем обрабатывает
#     набор для извлечения без отбора: один раз весь набор и ещё раз — работы,
#     которых не было в основном прогоне (у каждой публикации набора — две записи
#     для показателя стабильности U). Прогоны идут по очереди: модель одна.
library(arxivcti)
args <- commandArgs(trailingOnly = TRUE)
set <- utils::read.csv("inst/extdata/sets/pilot_extraction.csv", stringsAsFactors = FALSE,
                       colClasses = c(arxiv_id = "character"))
ids <- paste0(set$arxiv_id, "v", set$version)

if (identical(args[1], "prepare")) {
  res <- annotation_prepare(ids, load_config())
  print(res[c("arxiv_id", "version", "fragments", "status")])
  quit(save = "no")
}

alive <- function(pid) any(grepl("Rscript", system2("tasklist", c("/FI", shQuote(paste("PID eq", pid))),
                                                    stdout = TRUE, stderr = TRUE)))
pids <- args[-1]
while (any(vapply(pids, alive, logical(1)))) Sys.sleep(30)
message(format(Sys.time(), "%H:%M:%S"), " основной прогон завершён")
main <- utils::read.csv("results/pilot_system_selected.csv", stringsAsFactors = FALSE,
                        colClasses = c(arxiv_id = "character"))
rest <- ids[!(set$arxiv_id %in% main$arxiv_id)]
rscript <- file.path(R.home("bin"), "Rscript.exe")
system2(rscript, c("inst/scripts/process.R", "--set", "inst/extdata/sets/pilot_extraction.csv", "--no-screening"))
if (length(rest)) system2(rscript, c("inst/scripts/process.R", rest, "--no-screening"))
message(format(Sys.time(), "%H:%M:%S"), " прогоны набора для извлечения завершены")
