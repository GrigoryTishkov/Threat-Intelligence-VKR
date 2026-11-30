# Показатели качества (подраздел 2.2, таблицы 2.7 и 2.8) ----------------------

#' Точность, полнота и F1 (формулы 2.1–2.3)
#'
#' @param tp,fp,fn число верно отобранных (найденных), ошибочно отобранных и
#'   пропущенных элементов.
#' @return список `P`, `R`, `F1`.
#' @export
prf <- function(tp, fp, fn) {
  P <- if (tp + fp > 0) tp / (tp + fp) else NA_real_
  R <- if (tp + fn > 0) tp / (tp + fn) else NA_real_
  denominator <- 2 * tp + fp + fn
  F1 <- if (denominator > 0) 2 * tp / denominator else NA_real_
  list(P = P, R = R, F1 = F1)
}

#' Сравнение множеств идентификаторов (CVE, CWE, техники, хеш-суммы)
#'
#' @param system,reference data.frame со столбцами `arxiv_id` и `id`
#'   (нормализованные идентификаторы системы и эталона).
#' @return data.frame со значениями TP, FP, FN по публикациям.
#' @export
set_counts <- function(system, reference) {
  ids <- union(unique(system$arxiv_id), unique(reference$arxiv_id))
  do.call(rbind, lapply(ids, function(a) {
    s <- unique(system$id[system$arxiv_id == a])
    r <- unique(reference$id[reference$arxiv_id == a])
    data.frame(arxiv_id = a, tp = length(intersect(s, r)), fp = length(setdiff(s, r)),
               fn = length(setdiff(r, s)))
  }))
}

#' Показатели с бутстреп-интервалами по публикациям
#'
#' Показатели рассчитываются суммированием TP, FP и FN по публикациям;
#' доверительные интервалы — бутстрепом по публикациям с фиксированным
#' начальным значением генератора.
#'
#' @param counts результат [set_counts()] (или таблица с теми же столбцами).
#' @param n_boot число бутстреп-выборок.
#' @param conf уровень доверия.
#' @param seed начальное значение генератора.
#' @export
prf_bootstrap <- function(counts, n_boot = 2000, conf = 0.95, seed = 2026) {
  point <- prf(sum(counts$tp), sum(counts$fp), sum(counts$fn))
  set.seed(seed)
  n <- nrow(counts)
  boot <- t(replicate(n_boot, {
    i <- sample.int(n, n, replace = TRUE)
    unlist(prf(sum(counts$tp[i]), sum(counts$fp[i]), sum(counts$fn[i])))
  }))
  a <- (1 - conf) / 2
  ci <- apply(boot, 2, stats::quantile, probs = c(a, 1 - a), na.rm = TRUE)
  data.frame(metric = c("P", "R", "F1"), value = unlist(point),
             lower = ci[1, ], upper = ci[2, ], row.names = NULL)
}

#' Отбор как бинарная классификация (формулы 2.1–2.3)
#'
#' @param predicted,reference логические векторы решений системы и эталона.
#' @export
screening_metrics <- function(predicted, reference) {
  tp <- sum(predicted & reference); fp <- sum(predicted & !reference)
  fn <- sum(!predicted & reference)
  c(prf(tp, fp, fn), list(tp = tp, fp = fp, fn = fn, tn = sum(!predicted & !reference)))
}

#' Доля верных значений категориального поля и матрица ошибок
#'
#' @param system,reference векторы значений сопоставленных элементов.
#' @export
categorical_agreement <- function(system, reference) {
  lv <- union(unique(reference), unique(system))
  list(accuracy = mean(system == reference),
       confusion = table(reference = factor(reference, lv), system = factor(system, lv)))
}

#' Коэффициент каппа Коэна
#'
#' @param a,b оценки двух экспертов (или эксперта и системы).
#' @return список `kappa`, `po` (наблюдаемое согласие), `pe` (ожидаемое) и
#'   `interpretation` по шкале Landis, Koch.
#' @export
cohen_kappa <- function(a, b) {
  lv <- union(unique(a), unique(b))
  tab <- table(factor(a, lv), factor(b, lv))
  n <- sum(tab)
  po <- sum(diag(tab)) / n
  pe <- sum(rowSums(tab) * colSums(tab)) / n^2
  k <- if (pe < 1) (po - pe) / (1 - pe) else NA_real_
  interp <- cut(k, c(-Inf, 0, 0.2, 0.4, 0.6, 0.8, 1.0001),
                labels = c("poor", "slight", "fair", "moderate", "substantial", "almost perfect"))
  list(kappa = k, po = po, pe = pe, interpretation = as.character(interp))
}

#' Доля результатов с сохранённым контекстом K (подраздел 2.2)
#'
#' @param value_ok,conditions_ok,evaluation_ok логические векторы экспертной
#'   оценки по результатам.
#' @export
context_share <- function(value_ok, conditions_ok, evaluation_ok) {
  nr <- sum(value_ok)
  if (!nr) return(NA_real_)
  sum(value_ok & conditions_ok & evaluation_ok) / nr
}

#' Точность цитирования C (подраздел 2.2)
#'
#' Доля подтверждающих фрагментов, найденных в тексте публикации после
#' нормализации пробелов и переносов, среди всех фрагментов, предложенных
#' моделью (включая отклонённые).
#'
#' @param records список записей или хранилище (тогда итоги берутся из
#'   журнала обработки, событие `checks` текущего прогона публикации).
#' @param ids идентификаторы публикаций (для хранилища).
#' @export
citation_precision <- function(records, ids = NULL) {
  if (inherits(records, "arxivcti_store")) {
    log <- store_select(records, "processing_log", if (length(ids)) list(arxiv_id = ids) else list(),
                        final = FALSE)
    log <- log[log$stage == "checks", , drop = FALSE]
    pubs <- store_select(records, "publications", if (length(ids)) list(arxiv_id = ids) else list())
    log <- log[log$run_id %in% pubs$run_id, , drop = FALSE]
    records <- lapply(log$message, function(m) list(checks = from_json(m)))
  }
  tot <- sum(vapply(records, function(r) as.numeric(r$checks$quotes_total %||% 0), 0))
  fnd <- sum(vapply(records, function(r) as.numeric(r$checks$quotes_found %||% 0), 0))
  list(C = if (tot) fnd / tot else NA_real_, found = fnd, total = tot)
}

#' Доля подтверждённых значений S (подраздел 2.2)
#' @param supported логический вектор экспертной оценки значений «сообщено авторами».
#' @export
supported_share <- function(supported) mean(supported)

# Значения записи, допускающие автоматическое сравнение (для показателя 2.7):
# категориальные поля, идентификаторы и числа.
comparable_values <- function(record) {
  v <- c(paste("topic", record$publication$topic$value))
  for (m in record$methods) {
    ids <- vapply(m$mappings %||% list(), function(x) x$external_id, "")
    v <- c(v, paste("method_type", m$fields$method_type$value),
           paste("validation_type", m$fields$validation_type$value %||% ""),
           if (length(ids)) paste("mapping", ids))
  }
  for (r in record$results) v <- c(v, paste("result", result_key(r$fields$value$value, r$fields$unit$value)))
  for (e in record$entities) {
    if (e$type %in% c("vulnerability", "weakness", "file_hash", "attack_technique")) {
      v <- c(v, paste("entity", e$type, e$fields$normalized$value))
    }
    v <- c(v, paste("role", e$type, e$fields$normalized$value, e$fields$role$value))
  }
  v
}

# Числовое значение результата для сравнения: числа значения и единица
# измерения в нормализованном виде (таблица 2.8, «совпадение значения и
# единицы измерения»).
result_key <- function(value, unit) {
  n <- num_tokens(value %||% "")
  u <- tolower(squish(paste(unit %||% "", collapse = " ")))
  u <- sub("^(percent|percentage|per cent)s?$", "%", u)
  if (!nzchar(u) && grepl("%", paste(value, collapse = " "), fixed = TRUE)) u <- "%"
  paste(paste(format(n, scientific = FALSE, trim = TRUE), collapse = "/"), u)
}

#' Стабильность — доля совпадающих значений при повторной обработке, показатель U (подраздел 2.2)
#'
#' Значения двух обработок сравниваются как мультимножества: N_с — размер
#' пересечения, N_о — размер объединения.
#'
#' @param a,b записи одной версии публикации, полученные при тех же условиях
#'   обработки (или решения об отборе — логические значения).
#' @export
stability <- function(a, b) {
  va <- if (is.logical(a)) paste("relevant", a) else comparable_values(a)
  vb <- if (is.logical(b)) paste("relevant", b) else comparable_values(b)
  ta <- table(va); tb <- table(vb)
  keys <- union(names(ta), names(tb))
  ca <- as.numeric(ta[keys]); ca[is.na(ca)] <- 0
  cb <- as.numeric(tb[keys]); cb[is.na(cb)] <- 0
  list(U = sum(pmin(ca, cb)) / sum(pmax(ca, cb)), matched = sum(pmin(ca, cb)),
       total = sum(pmax(ca, cb)))
}

#' Относительное сокращение времени подготовки записи (формула 2.4)
#'
#' @param t_manual время подготовки записи вручную.
#' @param t_system время с системой, включая проверку и исправление.
#' @export
time_reduction <- function(t_manual, t_system) (t_manual - t_system) / t_manual * 100

#' Число токенов по журналу обработки
#'
#' @param store хранилище.
#' @param ids идентификаторы публикаций (или `NULL` — все).
#' @return таблица: публикация, прогон, токены запросов и ответов.
#' @export
processing_tokens <- function(store, ids = NULL) {
  log <- store_select(store, "processing_log", if (length(ids)) list(arxiv_id = ids) else list(),
                      final = FALSE)
  log <- log[log$state == "done", , drop = FALSE]
  if (!nrow(log)) return(data.frame())
  stats::aggregate(cbind(prompt_tokens, completion_tokens) ~ arxiv_id + run_id,
                   data = log, FUN = sum)
}

#' Доля полей, исправленных аналитиком (подраздел 2.2, оценка трудозатрат)
#'
#' Считается по текущим прогонам публикаций: число полей, для которых есть
#' значение с происхождением «уточнено аналитиком», к числу полей записи.
#'
#' @param store хранилище.
#' @param ids идентификаторы публикаций (или `NULL` — все).
#' @export
corrected_share <- function(store, ids = NULL) {
  w <- if (length(ids)) list(arxiv_id = ids) else list()
  pubs <- store_select(store, "publications", w)
  fv <- store_select(store, "field_values", w, final = FALSE)
  fv <- fv[paste(fv$arxiv_id, fv$version, fv$run_id) %in%
             paste(pubs$arxiv_id, pubs$version, pubs$run_id), , drop = FALSE]
  if (!nrow(fv)) return(list(share = NA_real_, corrected = 0, total = 0, by_publication = data.frame()))
  key <- paste(fv$arxiv_id, fv$version, fv$element_id, fv$field)
  sys <- fv$provenance != "analyst"
  per <- do.call(rbind, lapply(split(seq_len(nrow(fv)), fv$arxiv_id), function(i) data.frame(
    arxiv_id = fv$arxiv_id[i[1]], total = length(unique(key[i][sys[i]])),
    corrected = length(unique(key[i][!sys[i]])))))
  per$share <- per$corrected / pmax(per$total, 1)
  list(share = sum(per$corrected) / max(sum(per$total), 1), corrected = sum(per$corrected),
       total = sum(per$total), by_publication = per)
}

#' Состояние обработки публикаций по журналу событий (подраздел 2.3)
#'
#' Состояние определяется по последнему событию журнала для каждой версии
#' публикации.
#'
#' @param store хранилище.
#' @param ids идентификаторы публикаций (или `NULL` — все).
#' @return data.frame: публикация, последний этап и событие, состояние
#'   (`in_progress`, `not_relevant`, `ready_for_review`, `reviewed`, `failed`,
#'   `needs_attention`).
#' @export
publication_status <- function(store, ids = NULL) {
  w <- if (length(ids)) list(arxiv_id = ids) else list()
  log <- store_select(store, "processing_log", w, final = FALSE)
  log <- log[nzchar(log$arxiv_id), , drop = FALSE]
  if (!nrow(log)) return(data.frame())
  log <- log[order(log$ts), , drop = FALSE]
  last <- log[!duplicated(paste(log$arxiv_id, log$version), fromLast = TRUE),
              c("arxiv_id", "version", "run_id", "stage", "state", "message", "ts")]
  pubs <- store_select(store, "publications", w)
  rel <- pubs$relevant[match(paste(last$arxiv_id, last$version), paste(pubs$arxiv_id, pubs$version))]
  last$status <- ifelse(last$state == "needs_attention", "needs_attention",
    ifelse(last$state == "failed", "failed",
    ifelse(last$stage == "review" & last$state == "done", "reviewed",
    ifelse(last$stage %in% c("record", "checks") & last$state == "done", "ready_for_review",
    ifelse(last$stage == "screening" & last$state == "done" & rel %in% 0, "not_relevant",
           "in_progress")))))
  rownames(last) <- NULL
  last
}

#' Время обработки по журналу (медиана и 90-й процентиль)
#'
#' По этапам рисунка 2.2 и на публикацию (сумма этапов прогона); время
#' проверки записи аналитиком не входит.
#'
#' @param store хранилище.
#' @param ids идентификаторы публикаций (или `NULL` — все).
#' @export
processing_time_stats <- function(store, ids = NULL) {
  log <- store_select(store, "processing_log", if (length(ids)) list(arxiv_id = ids) else list(),
                      final = FALSE)
  # проверка аналитиком — время человека, а не обработки (учитывается в трудозатратах)
  log <- log[log$state == "done" & !(log$stage %in% c("review", "collect")), , drop = FALSE]
  if (!nrow(log)) return(data.frame())
  by_stage <- do.call(rbind, lapply(split(log, log$stage), function(d) data.frame(
    stage = d$stage[1], n = nrow(d), median_s = stats::median(d$duration_ms) / 1000,
    p90_s = stats::quantile(d$duration_ms, 0.9, names = FALSE) / 1000,
    prompt_tokens = sum(d$prompt_tokens), completion_tokens = sum(d$completion_tokens))))
  per_pub <- stats::aggregate(duration_ms ~ arxiv_id + run_id, data = log, FUN = sum)
  rbind(by_stage, data.frame(
    stage = "total per publication", n = nrow(per_pub),
    median_s = stats::median(per_pub$duration_ms) / 1000,
    p90_s = stats::quantile(per_pub$duration_ms, 0.9, names = FALSE) / 1000,
    prompt_tokens = sum(log$prompt_tokens), completion_tokens = sum(log$completion_tokens)))
}
