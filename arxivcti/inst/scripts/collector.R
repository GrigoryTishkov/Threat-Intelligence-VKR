#!/usr/bin/env Rscript
# Этап 1 по расписанию: новые публикации arXiv в очередь отбора.
# Объявления arXiv выходят с воскресенья по четверг в 20:00 по восточному
# времени США (3–4 ч по Москве), поэтому запуск — по будням в 04:30 МСК:
#   30 4 * * 1-5  cd /path/to/arxivcti && Rscript inst/scripts/collector.R >> logs/collector.log 2>&1
# На Windows — задача Планировщика: inst/windows/arxivcti.ps1 schedule
arxivcti::run_collector(arxivcti::load_config())
