#!/usr/bin/env Rscript
# Локальный режим (без брокера): обработка публикаций по идентификаторам.
#   Rscript inst/scripts/process.R 2404.08144v2 2501.01234v1
#   Rscript inst/scripts/process.R --set inst/extdata/sets/final_screening.csv --screening-only
#   Rscript inst/scripts/process.R --set inst/extdata/sets/final_extraction.csv --no-screening --repeat 2
# --screening-only — только отбор (оценка отбора, формулы (2.1)–(2.3));
# --no-screening — полная обработка без отбора (набор для оценки извлечения);
# --repeat 2 — повторный прогон для показателя стабильности U.
library(arxivcti)
args <- commandArgs(trailingOnly = TRUE)
screening <- !("--no-screening" %in% args)
screening_only <- "--screening-only" %in% args
rep_n <- if ("--repeat" %in% args) as.integer(args[which(args == "--repeat") + 1]) else 1L
ids <- if ("--set" %in% args) {
  # идентификатор читается как текст: иначе «2603.09190» станет числом 2603.0919
  s <- utils::read.csv(args[which(args == "--set") + 1], stringsAsFactors = FALSE,
                       colClasses = c(arxiv_id = "character"))
  paste0(s$arxiv_id, "v", s$version)
} else args[!startsWith(args, "--") & !grepl("\\.csv$|^[0-9]+$", args)]
cfg <- load_config()
store <- open_store(cfg)
kb <- tryCatch(load_kb(cfg), error = function(e) { message(conditionMessage(e)); NULL })
out <- do.call(rbind, lapply(seq_len(rep_n), function(r) {
  process_batch(ids, cfg, store, kb, screening = screening, repeat_run = r,
                screening_only = screening_only)
}))
dir.create("results", showWarnings = FALSE)
f <- file.path("results", format(Sys.time(), "runs-%Y%m%d-%H%M%S.csv"))
utils::write.csv(out, f, row.names = FALSE)
print(table(out$status))
lost <- setdiff(ids, paste0(out$arxiv_id, "v", out$version))
if (length(lost)) warning("Не обработаны (нет метаданных arXiv): ", paste(lost, collapse = ", "))
message("Итоги прогона: ", f)
