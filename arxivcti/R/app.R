# Интерфейс аналитика (требования Ф9, Ф10, Ф12; подраздел 2.3) ----------------
#
# Запись показывается как документ для чтения: краткое содержание, методы,
# результаты с условиями, упоминаемые сущности, условия обработки. У каждого
# значения — подтверждающая цитата с местоположением (щелчок открывает абзац
# статьи с подсветкой) и происхождение. Ошибка исправляется у самого
# значения: перечисления выбираются из списка, исходное значение остаётся в
# истории. «Запись проверена» пишет в журнал время работы над записью с её
# открытия (формула 2.4). Вкладки: проверка, поиск, обзор, профиль, разметка
# (эталон и ручной режим, app_annotate.R), инструкция.
#
# Доступ по учётным записям (требование Н6): если задан файл учётных записей
# (ui$users_file, auth.R), интерфейс открывается после входа, и учётная запись
# становится автором исправлений; без файла — одно рабочее место, автор —
# пользователь ОС.

#' Интерфейс аналитика (Shiny)
#'
#' Открывает интерфейс в браузере: очередь записей, запись с цитатами и
#' исправлениями, поиск, обзор состояния обработки.
#'
#' @param cfg конфигурация.
#' @param analyst учётная запись аналитика (для журнала исправлений), если
#'   вход не настроен (`ui$users_file`); иначе — учётная запись, под которой
#'   выполнен вход.
#' @param launch запустить приложение (`FALSE` — вернуть объект приложения).
#' @param port порт.
#' @param browser открыть интерфейс в браузере.
#' @param host адрес (`ui$host`, по умолчанию 127.0.0.1 — доступ только с
#'   этого компьютера). Другой адрес допускается только при настроенном входе.
#' @export
run_app <- function(cfg = load_config(),
                    analyst = Sys.getenv("ARXIVCTI_ANALYST",
                                         Sys.getenv("USERNAME", Sys.getenv("USER", "analyst"))),
                    launch = TRUE, port = getOption("shiny.port", cfg$ui$port %||% 3838L),
                    browser = TRUE, host = cfg$ui$host %||% "127.0.0.1") {
  rlang::check_installed(c("shiny", "bslib"))
  store <- open_store(cfg)
  users <- users_file(cfg)
  if (!is.null(users) && !length(users_read(users))) cli::cli_abort(sprintf(tr("auth.no_users"), users))
  if (is.null(users) && !(host %in% c("127.0.0.1", "localhost"))) cli::cli_abort(tr("auth.host_needs_login"))
  profile <- tryCatch(load_profile(cfg$profile), error = function(e) NULL)
  # до входа профиль (темы) в браузер не передаётся
  app <- shiny::shinyApp(app_ui(cfg, if (is.null(users)) profile, analyst),
                         app_server(cfg, store, profile, analyst, users))
  if (!launch) return(app)
  # какая конфигурация и какое хранилище открыты — видно сразу при запуске
  log_info(tr("msg.app_start"), as.integer(port), cfg$config_file %||% tr("config.no_file"),
           cfg$storage$backend)
  if (!is.null(users)) log_info(tr("auth.log_enabled"), users)
  shiny::runApp(app, port = as.integer(port), host = host, launch.browser = browser)
}

# Оформление -------------------------------------------------------------------

app_theme <- function() {
  bslib::bs_theme(version = 5, bg = "#fcfcf9", fg = "#202b35", primary = "#193e50",
                  secondary = "#5b6b75", info = "#075c7e",
                  base_font = bslib::font_collection("system-ui", "-apple-system",
                                                     "Segoe UI", "sans-serif"))
}

# Версия ресурса включает хеш файлов: после их изменения браузер не берёт
# старые стили и скрипт из кэша.
app_dependency <- function() {
  dir <- dirname(pkg_file("app", "app.css"))
  h <- sha256_text(vapply(c("app.css", "app.js"), function(f)
    paste(readLines(file.path(dir, f), warn = FALSE, encoding = "UTF-8"), collapse = "\n"), ""))
  htmltools::htmlDependency("arxivcti-app", paste0("1.", strtoi(substr(h, 1, 6), 16L)),
                            src = dir, stylesheet = "app.css", script = "app.js")
}

app_ui <- function(cfg, profile, analyst) {
  # список аргументов: вкладка «Разметка» добавляется только при annotation$enabled
  do.call(bslib::page_navbar, Filter(Negate(is.null), list(
    id = "nav", lang = "ru", window_title = tr("app.window_title"), fillable = "review",
    title = htmltools::span(class = "brand", "arxivcti", htmltools::tags$small(tr("app.subtitle"))),
    theme = app_theme(),
    navbar_options = bslib::navbar_options(bg = "#193e50", theme = "dark"),
    header = htmltools::tagList(app_dependency()),
    bslib::nav_panel(tr("app.tab_review"), value = "review",
      bslib::layout_sidebar(
        sidebar = bslib::sidebar(width = 360, gap = ".4rem",
          shiny::actionButton("collect_open", tr("app.collect_button"),
                              class = "btn-primary w-100"),
          shiny::uiOutput("collect_status"),
          shiny::radioButtons("queue_mode", NULL, inline = TRUE, selected = "new",
            choices = stats::setNames(c("new", "reviewed", "all"),
              c(tr("app.queue_new"), tr("app.queue_reviewed"), tr("app.queue_all")))),
          shiny::selectInput("queue_topic", NULL, width = "100%",
            choices = c(stats::setNames("", tr("app.topic_all")), topic_choices(profile))),
          shiny::textInput("queue_filter", NULL, width = "100%",
                           placeholder = tr("app.queue_filter")),
          shiny::uiOutput("queue")),
        shiny::uiOutput("record"))),
    bslib::nav_panel(tr("app.tab_search"), value = "search",
      htmltools::div(class = "doc",
        htmltools::h1(tr("app.search_title")),
        htmltools::p(class = "meta", tr("app.search_hint")),
        htmltools::div(class = "search-bar",
          shiny::textInput("search_q", NULL, width = "100%",
                           placeholder = tr("app.search_placeholder")),
          shiny::selectInput("search_mode", NULL, choices = search_modes(), width = "100%"),
          shiny::actionButton("search_go", tr("app.find"), class = "btn-primary")),
        shiny::uiOutput("search_results"))),
    bslib::nav_panel(tr("app.tab_overview"), value = "overview", shiny::uiOutput("overview")),
    bslib::nav_panel(tr("profile.tab"), value = "profile", shiny::uiOutput("profile_editor")),
    if (annotation_enabled(cfg)) annotate_panel(analyst),
    bslib::nav_panel(tr("app.tab_help"), value = "help",
      htmltools::div(class = "doc", shiny::markdown(tr("app.help_md")))),
    bslib::nav_spacer(),
    bslib::nav_item(htmltools::span(class = "analyst", shiny::textOutput("analyst_name", inline = TRUE))))))
}

# Сервер -----------------------------------------------------------------------

app_server <- function(cfg, store, profile, analyst, users = NULL) {
  # загрузка новых публикаций — одна на приложение, общая для всех вкладок браузера
  job <- new.env(parent = emptyenv())
  job$file <- collect_progress_file(cfg)
  main <- function(input, output, session, analyst, display = analyst) {
    output$analyst_name <- shiny::renderText(display)
    shiny::updateSelectInput(session, "queue_topic",
      choices = c(stats::setNames("", tr("app.topic_all")), topic_choices(profile)))
    shiny::updateTextInput(session, "ann_annotator", value = analyst)
    refresh <- shiny::reactiveVal(0)
    bump <- function() refresh(shiny::isolate(refresh()) + 1)
    # профиль меняется на вкладке «Профиль»; все части интерфейса берут текущий
    prof <- shiny::reactiveVal(profile)
    profile_server(input, output, session, cfg, prof, on_saved = function(p) {
      shiny::updateSelectInput(session, "queue_topic",
        choices = c(stats::setNames("", tr("app.topic_all")), topic_choices(p)))
      bump()
    })
    if (annotation_enabled(cfg)) annotate_server(input, output, session, cfg, prof)
    shiny::observeEvent(input$collect_profile, {
      shiny::removeModal()
      bslib::nav_select("nav", "profile", session = session)
    })

    # Загрузка новых публикаций (этап 1 по команде аналитика) ----------------
    job_running <- function() !is.null(job$proc) && job$proc$is_alive()
    job_tick <- shiny::reactiveVal(0)   # состояние перечитывается сразу после запуска и остановки
    shiny::observeEvent(input$collect_open, {
      if (job_running()) return()
      shiny::showModal(collect_modal(cfg, prof(), store))
    })
    shiny::observeEvent(input$collect_start, {
      if (job_running()) return()
      n <- suppressWarnings(as.integer(input$collect_max))
      run_cfg <- cfg
      run_cfg$profile <- prof()$path %||% cfg$profile   # текущий, в том числе только что сохранённый
      if (length(n) && !is.na(n) && n > 0) run_cfg$arxiv$max_results <- n
      unlink(job$file)
      job$proc <- callr::r_bg(function(cfg, progress) arxivcti::collect_new(cfg, "auto", progress),
                              args = list(cfg = run_cfg, progress = job$file),
                              stdout = paste0(job$file, ".log"), stderr = "2>&1",
                              supervise = TRUE)
      shiny::removeModal()
      job_tick(job_tick() + 1)
    })
    shiny::observeEvent(input$collect_stop, {
      if (job_running()) job$proc$kill()
      job_tick(job_tick() + 1)
    })
    collect_state <- shiny::reactive({
      job_tick()
      shiny::invalidateLater(if (job_running()) 3000 else 15000)
      st <- read_collect_progress(job$file)
      if (!is.null(st) && identical(st$state, "running") && !job_running()) st$state <- "stopped"
      st
    })
    output$collect_status <- shiny::renderUI(collect_status_ui(collect_state()))
    # кнопка недоступна, пока идёт загрузка; новые записи сразу попадают в
    # очередь (открытая запись при этом не перерисовывается)
    qrefresh <- shiny::reactiveVal(0)
    seen <- shiny::reactiveVal(list(state = "", records = 0L))
    shiny::observe({
      st <- collect_state()
      s <- st$state %||% ""
      shiny::updateActionButton(session, "collect_open", disabled = identical(s, "running"))
      cur <- list(state = s, records = as.integer(st$records %||% 0L))
      if (!identical(cur, shiny::isolate(seen()))) {
        seen(cur)
        qrefresh(shiny::isolate(qrefresh()) + 1)
      }
    })
    # открытая запись хранится ключом: очередь меняется по мере обработки
    sel <- shiny::reactiveVal(NULL)
    opened_at <- shiny::reactiveVal(NULL)
    edit_el <- shiny::reactiveVal(NULL)

    queue_all <- shiny::reactive({
      refresh()
      qrefresh()
      # записи, сформированные сервисами, появляются без перезагрузки страницы
      shiny::invalidateLater(30000)
      queue_data(store)
    })
    queue <- shiny::reactive(filter_queue(queue_all(), input$queue_mode, input$queue_topic,
                                          input$queue_filter))
    output$queue <- shiny::renderUI(queue_ui(queue(), sel(), prof()))

    open_record <- function(arxiv_id, version, run_id) {
      key <- list(arxiv_id = arxiv_id, version = as.integer(version), run_id = run_id)
      # время работы над записью (формула 2.4) отсчитывается с её открытия
      if (!identical(key, shiny::isolate(sel()))) {
        sel(key)
        opened_at(Sys.time())
        session$sendCustomMessage("arxivcti-top", TRUE)
      }
      bslib::nav_select("nav", "review", session = session)
    }
    shiny::observeEvent(input$open_key, {
      k <- strsplit(input$open_key, "|", fixed = TRUE)[[1]]
      open_record(k[1], k[2], k[3])
    })
    shiny::observeEvent(input$open_next, {
      q <- queue_all()
      q <- q[!q$reviewed, , drop = FALSE]
      if (nrow(q)) open_record(q$arxiv_id[1], q$version[1], q$run_id[1])
    })

    rec <- shiny::reactive({
      k <- sel()
      shiny::req(k)
      refresh()
      tryCatch(store_get_record(store, k$arxiv_id, k$version, k$run_id),
               error = function(e) NULL)
    })
    info <- shiny::reactive({
      k <- sel()
      shiny::req(k)
      refresh()
      run_info(store, k$arxiv_id, k$run_id)
    })
    view <- shiny::reactive({
      r <- rec()
      shiny::req(r)
      record_view(r, prof(), info(), opened_at())
    })
    output$record <- shiny::renderUI({
      if (is.null(sel())) return(welcome_ui(queue_all()))
      if (is.null(rec())) return(htmltools::div(class = "welcome", tr("app.not_ready")))
      view()$ui
    })

    fragments <- shiny::reactive({
      k <- sel()
      shiny::req(k)
      store_get_fragments(store, k$arxiv_id, k$version)$fragments
    })
    shiny::observeEvent(input$frag, {
      ev <- view()$evidence[[input$frag]]
      shiny::req(ev)
      shiny::showModal(fragment_modal(fragments(), ev$position, quote = ev$quote,
                                      record_id = rec()$record_id))
    })

    shiny::observeEvent(input$edit, {
      edit_el(input$edit$el)
      shiny::showModal(edit_modal(rec(), input$edit$el, input$edit$field))
    })
    output$edit_widget <- shiny::renderUI({
      el <- edit_el()
      f <- input$edit_field
      shiny::req(el, f)
      edit_widget(shiny::isolate(rec()), el, f, shiny::isolate(prof()))
    })
    shiny::observeEvent(input$edit_save, {
      el <- edit_el()
      f <- input$edit_field
      r <- rec()
      shiny::req(el, f, r)
      value <- edit_value(f, input)
      if (!nzchar(value)) {
        shiny::showNotification(tr("app.edit_empty"), type = "warning")
        return()
      }
      p <- r$publication
      quote <- trimws(input$edit_quote %||% "")
      row <- store_add_correction(store, p$arxiv_id, p$version, r$run_id, element_type_of(el),
                                  el, f, value, analyst, input$edit_comment %||% "", quote)
      shiny::removeModal()
      msg <- sprintf(tr("app.saved"), paste(element_label(el), "\u00b7", field_label(f)))
      if (nzchar(quote) && !length(row$quotes)) msg <- paste(msg, tr("app.quote_not_found"))
      shiny::showNotification(msg, type = "message", duration = 6)
      bump()
    })

    shiny::observeEvent(input$review_done, {
      r <- rec()
      shiny::req(r)
      dur <- as.integer(round(as.numeric(difftime(Sys.time(), opened_at() %||% Sys.time(),
                                                  units = "secs")) * 1000))
      store_insert(store, "processing_log", list(list(
        event_id = new_id(), arxiv_id = r$publication$arxiv_id,
        version = r$publication$version, run_id = r$run_id, stage = "review",
        state = "done", message = analyst, duration_ms = dur, ts = now_utc())))
      shiny::showNotification(sprintf(tr("app.reviewed"), dur / 60000), type = "message")
      sel(NULL)
      opened_at(NULL)
      bump()
    })

    file_stub <- function() gsub("/", "_", rec()$record_id)
    output$dl_stix <- shiny::downloadHandler(
      filename = function() paste0(file_stub(), ".stix.json"),
      content = function(file) export_stix(rec(), file, cfg))
    output$dl_json <- shiny::downloadHandler(
      filename = function() paste0(file_stub(), ".json"),
      content = function(file) record_to_json(rec(), file))
    output$dl_csv <- shiny::downloadHandler(
      filename = function() paste0(file_stub(), ".csv"),
      content = function(file) write_csv_excel(record_csv(rec()), file))

    found <- shiny::eventReactive(input$search_go, {
      q <- trimws(input$search_q %||% "")
      shiny::req(nzchar(q))
      run_search(store, cfg, q, input$search_mode %||% "auto")
    })
    output$search_results <- shiny::renderUI(search_results_ui(found()))
    shiny::observeEvent(input$open_pub, {
      k <- strsplit(input$open_pub, "|", fixed = TRUE)[[1]]
      p <- store_select(store, "publications", list(arxiv_id = k[1], version = as.integer(k[2])))
      if (!nrow(p) || !has_record(store, k[1], p$run_id[1])) {
        shiny::showNotification(tr("app.not_ready"), type = "warning")
        return()
      }
      open_record(k[1], k[2], p$run_id[1])
      if (length(k) >= 3 && nzchar(k[3])) {
        f <- found()
        fr <- store_get_fragments(store, k[1], as.integer(k[2]))$fragments
        shiny::showModal(fragment_modal(fr, as.integer(k[3]),
          terms = if (identical(f$mode, "fulltext")) f$query, record_id = arxiv_key(k[1], k[2])))
      }
    })

    output$overview <- shiny::renderUI({
      refresh()
      shiny::req(identical(input$nav, "overview"))
      overview_ui(store, cfg)
    })
    environment()
  }
  function(input, output, session) {
    here <- environment()
    start <- function(login, name) {
      # объекты сеанса видны и в окружении серверной функции (shiny::testServer)
      list2env(as.list(main(input, output, session, login, name), all.names = TRUE), here)
      invisible()
    }
    if (is.null(users)) return(start(analyst, analyst))
    # Н6: до входа сервер не создаёт ни одного вывода и обработчика
    login_server(input, output, session, users, start)
  }
}

# Данные для интерфейса --------------------------------------------------------

# Очередь: публикации, обработка которых завершена (этап 7), новые сверху.
queue_data <- function(store) {
  empty <- data.frame(arxiv_id = character(), version = integer(), run_id = character(),
                      title = character(), topic_category = character(), reviewed = logical(),
                      done_at = character(), n_methods = integer(), n_results = integer(),
                      n_entities = integer(), quotes_total = integer(), quotes_found = integer(),
                      stringsAsFactors = FALSE)
  log <- store_select(store, "processing_log", final = FALSE)
  if (!nrow(log)) return(empty)
  ok <- log$state == "done"
  rec_ev <- log[ok & log$stage == "record", , drop = FALSE]
  p <- store_select(store, "publications")
  p <- p[p$relevant == 1 & p$run_id %in% rec_ev$run_id, , drop = FALSE]
  if (!nrow(p)) return(empty)
  p$version <- as.integer(p$version)
  p$reviewed <- p$run_id %in% log$run_id[ok & log$stage == "review"]
  p$done_at <- vapply(p$run_id, function(r) max(rec_ev$ts[rec_ev$run_id == r]), "")
  count <- function(tbl) {
    d <- store_select(store, tbl, list(run_id = p$run_id))
    as.integer(table(factor(d$run_id, levels = p$run_id)))
  }
  p$n_methods <- count("methods")
  p$n_results <- count("results")
  p$n_entities <- count("entities")
  ch <- log[ok & log$stage == "checks", , drop = FALSE]
  q <- lapply(p$run_id, function(r) {
    m <- ch$message[ch$run_id == r]
    if (length(m)) tryCatch(from_json(m[length(m)]), error = function(e) list()) else list()
  })
  p$quotes_total <- vapply(q, function(x) as.integer(x$quotes_total %||% NA), 0L)
  p$quotes_found <- vapply(q, function(x) as.integer(x$quotes_found %||% NA), 0L)
  p <- p[order(p$done_at, decreasing = TRUE), names(empty), drop = FALSE]
  rownames(p) <- NULL
  p
}

filter_queue <- function(q, mode = "new", topic = "", text = "") {
  if (!nrow(q)) return(q)
  mode <- mode %||% "new"
  if (mode == "new") q <- q[!q$reviewed, , drop = FALSE]
  if (mode == "reviewed") q <- q[q$reviewed, , drop = FALSE]
  if (nzchar(topic %||% "")) q <- q[q$topic_category == topic, , drop = FALSE]
  text <- tolower(trimws(text %||% ""))
  if (nzchar(text)) {
    hay <- tolower(paste(q$title, arxiv_key(q$arxiv_id, q$version)))
    q <- q[grepl(text, hay, fixed = TRUE), , drop = FALSE]
  }
  q
}

# Итоги проверки цитат и отметка о проверке для прогона.
run_info <- function(store, arxiv_id, run_id) {
  log <- store_select(store, "processing_log", list(arxiv_id = arxiv_id), final = FALSE)
  log <- log[log$run_id == run_id & log$state == "done", , drop = FALSE]
  log <- log[order(log$ts), , drop = FALSE]
  ch <- log$message[log$stage == "checks"]
  rv <- log[log$stage == "review", , drop = FALSE]
  list(checks = if (length(ch)) tryCatch(from_json(ch[length(ch)]), error = function(e) NULL),
       review = if (nrow(rv)) as.list(rv[nrow(rv), c("ts", "message", "duration_ms")]))
}

has_record <- function(store, arxiv_id, run_id) {
  log <- store_select(store, "processing_log", list(arxiv_id = arxiv_id), final = FALSE)
  any(log$run_id == run_id & log$stage == "record" & log$state == "done")
}

# Подписи ----------------------------------------------------------------------

FIELD_SETS <- list(
  P = c("topic", "summary"),
  M = c("name", "method_type", "description", "target", "attacker_requirements",
        "intruder_level", "defenses", "limitations", "validation_type"),
  R = c("metric", "value", "unit", "conditions", "evaluation", "baseline"),
  E = c("text", "normalized", "type", "role"))
LONG_FIELDS <- c("summary", "description", "target", "defenses", "limitations",
                 "conditions", "evaluation", "baseline")
KB_LABELS <- c(attack = "ATT&CK", atlas = "ATLAS", cwe = "CWE")
# идентификаторы — первыми: по ним аналитик ищет и сопоставляет
ENTITY_GROUP_ORDER <- c("vulnerability", "weakness", "attack_technique", "malware_family",
                        "threat_actor", "file_hash", "software")

field_label <- function(field) tr(paste0("field.", field))
element_type_of <- function(el) {
  c(P = "publication", M = "method", R = "result", E = "entity")[[substr(el, 1, 1)]]
}
element_label <- function(el) if (identical(el, "P")) tr("element.P") else el

topic_label <- function(profile, id) {
  if (is.null(id) || !length(id) || is.na(id[1]) || !nzchar(id[1])) return("")
  if (identical(id, "unassigned")) return(tr("app.topic_unassigned"))
  if (identical(id, "none")) return(tr("app.topic_none"))
  for (t in profile$topics %||% list()) if (identical(t$id, id)) return(t$name %||% id)
  id
}

topic_choices <- function(profile) {
  if (is.null(profile)) return(character())
  # все темы профиля, в том числе снятые с отбора: они есть у прежних записей
  stats::setNames(profile_topic_ids(profile, all = TRUE),
                  vapply(profile$topics, function(t) t$name %||% t$id, ""))
}

enum_named <- function(map, codes) stats::setNames(codes, vapply(codes, function(k) lab(map, k), ""))

field_choices <- function(field, profile = NULL) {
  switch(field,
    method_type = enum_named("method_type", METHOD_TYPES),
    validation_type = enum_named("validation_type", VALIDATION_TYPES),
    role = enum_named("role", ENTITY_ROLES),
    type = enum_named("entity_type", ENTITY_TYPES),
    topic = c(topic_choices(profile), stats::setNames("none", tr("app.topic_none"))),
    NULL)
}

value_label <- function(field, x, profile = NULL) {
  switch(field,
    method_type = lab("method_type", x), validation_type = lab("validation_type", x),
    role = lab("role", x), type = lab("entity_type", x), topic = topic_label(profile, x), x)
}

search_modes <- function() {
  m <- c("auto", "entity", "technique", "fulltext", "semantic")
  stats::setNames(m, vapply(m, function(x) tr(paste0("app.mode_", x)), ""))
}

fmt_ts <- function(ts) {
  x <- as.POSIXct(substr(as.character(ts), 1, 19), tz = "UTC", format = "%Y-%m-%d %H:%M:%S")
  if (is.na(x)) return(as.character(ts))
  format(x, "%d.%m.%Y %H:%M", tz = "")
}

fmt_date <- function(ts) {
  x <- tryCatch(as.Date(substr(as.character(ts), 1, 10)), error = function(e) NA)
  if (is.na(x)) "" else format(x, "%d.%m.%Y")
}

fmt_pct <- function(x) {
  if (is.null(x) || is.na(x)) return("\u2014")
  paste0(sub(".", ",", sprintf("%.1f", 100 * x), fixed = TRUE), "\u00a0%")
}

kb_url <- function(kb, id) {
  switch(kb %||% "",
    attack = paste0("https://attack.mitre.org/techniques/", sub(".", "/", id, fixed = TRUE), "/"),
    atlas = paste0("https://atlas.mitre.org/techniques/", id),
    cwe = sprintf("https://cwe.mitre.org/data/definitions/%s.html", sub("^CWE-", "", id)),
    NULL)
}

entity_url <- function(type, id) {
  switch(type,
    vulnerability = paste0("https://www.cve.org/CVERecord?id=", id),
    weakness = kb_url("cwe", id),
    attack_technique = kb_url(if (startsWith(id, "AML.")) "atlas" else "attack", id),
    NULL)
}

ext_link <- function(href, text) {
  if (is.null(href)) return(text)
  htmltools::a(href = href, target = "_blank", rel = "noopener", text)
}

rt_table <- function(header, rows) {
  htmltools::div(class = "table-wrap", htmltools::tags$table(class = "rt",
    htmltools::tags$thead(htmltools::tags$tr(lapply(header, htmltools::tags$th))),
    htmltools::tags$tbody(rows)))
}

# Значения записи --------------------------------------------------------------

display_value <- function(field, v, profile = NULL) {
  x <- v$value
  if (field == "attacker_requirements" && is.list(x)) {
    labs <- c(access = tr("app.att_access"), knowledge = tr("app.att_knowledge"),
              resources = tr("app.att_resources"))
    x <- x[nzchar(vapply(x, function(z) paste(unlist(z), collapse = " "), ""))]
    return(htmltools::tags$dl(class = "kv", lapply(names(x), function(n) htmltools::tagList(
      htmltools::tags$dt(if (n %in% names(labs)) labs[[n]] else n),
      htmltools::tags$dd(paste(unlist(x[[n]]), collapse = " "))))))
  }
  if (field == "intruder_level" && is.list(x)) {
    return(htmltools::span(sprintf(tr("record.intruder_fmt"), lab("intruder", x$category),
                                   lab("fstec_level", x$fstec_level))))
  }
  htmltools::span(value_label(field, value_text(v), profile))
}

prov_badge <- function(v) {
  if (is.null(v) || !nzchar(v$provenance %||% "")) return(NULL)
  htmltools::span(class = paste0("prov prov-", v$provenance), lab("provenance", v$provenance))
}

# Запись как документ: list(ui, evidence). evidence — местоположения цитат,
# на которые ссылается интерфейс (id -> позиция и цитата).
record_view <- function(rec, profile = NULL, info = list(), opened_at = NULL) {
  reg <- new.env(parent = emptyenv())
  reg$ev <- list()
  p <- rec$publication
  # R2 раньше R10: по номеру элемента, а не по строке
  by_num <- function(xs) xs[order(as.integer(gsub("[^0-9]", "", vapply(xs, function(x)
    x$element_id %||% "", ""))))]
  rec$results <- by_num(rec$results)
  rec$entities <- by_num(rec$entities)

  ev_ui <- function(evidence, max_n = 3) {
    lapply(utils::head(evidence %||% list(), max_n), function(e) {
      q <- e$quote %||% ""
      if (!nzchar(q)) return(NULL)
      loc <- NULL
      pos <- suppressWarnings(as.integer(e$position %||% NA))
      if (length(pos) && !is.na(pos)) {
        id <- paste0("ev", length(reg$ev) + 1)
        reg$ev[[id]] <- list(position = pos, quote = q)
        where <- if (nzchar(e$label %||% "") && isTRUE(e$kind %in% c("table", "caption"))) e$label
                 else e$section %||% ""
        loc <- htmltools::a(class = "loc", href = "#",
                            onclick = sprintf("arxivcti.frag('%s');return false;", id),
                            paste0("P", pos, if (nzchar(where)) paste0(" \u00b7 ", where)))
      }
      htmltools::div(class = "quote", paste0("\u00ab", truncate_chars(q, 400), "\u00bb"), loc)
    })
  }
  edit_btn <- function(el, field) {
    htmltools::tags$button(class = "btn-edit", type = "button", title = tr("app.edit"),
                           onclick = sprintf("arxivcti.edit('%s','%s')", el, field), "\u270E")
  }
  extra_ui <- function(field, v) {
    out <- list()
    if (!length(v$evidence) && length(v$derived_from) && !identical(v$provenance, "analyst")) {
      out[[1]] <- htmltools::div(class = "note-small", sprintf(tr("app.derived_from"),
        paste(utils::head(v$derived_from, 4), collapse = ", ")))
    }
    if (identical(v$provenance, "analyst")) {
      was <- c(if (nzchar(v$previous_value %||% ""))
                 sprintf(tr("app.previous"), truncate_chars(value_label(field, v$previous_value, profile), 200)),
               if (nzchar(v$author %||% "")) sprintf(tr("app.edited_by"), v$author))
      if (length(was)) out[[length(out) + 1]] <- htmltools::div(class = "was", paste(was, collapse = "; "))
    }
    out
  }
  field_row <- function(el, field, v) {
    if (is.null(v)) return(NULL)
    htmltools::tags$tr(
      htmltools::tags$td(class = "fname", field_label(field)),
      htmltools::tags$td(display_value(field, v, profile), ev_ui(v$evidence), extra_ui(field, v)),
      htmltools::tags$td(class = "pcell", prov_badge(v)),
      htmltools::tags$td(class = "act", edit_btn(el, field)))
  }
  head3 <- c(tr("app.col_field"), tr("app.col_value"), tr("app.col_provenance"), "")

  # заголовок
  authors <- unlist(p$authors)
  if (length(authors) > 8) {
    authors <- c(authors[1:8], sprintf(tr("app.authors_more"), length(authors) - 8))
  }
  key <- rec$record_id
  ch <- info$checks
  affs <- unique(vapply(p$affiliations %||% list(), function(a) a$affiliation %||% "", ""))
  header <- htmltools::tagList(
    htmltools::h1(p$title),
    htmltools::div(class = "meta", paste(authors, collapse = ", ")),
    if (length(affs[nzchar(affs)])) htmltools::div(class = "meta",
      paste0(tr("app.affiliations"), ": ", paste(affs[nzchar(affs)], collapse = "; "))),
    htmltools::div(class = "meta",
      ext_link(paste0("https://arxiv.org/abs/", key), paste0("arXiv:", key)), " \u00b7 ",
      paste(unlist(p$categories), collapse = ", "),
      if (nzchar(p$published %||% "")) paste0(" \u00b7 ", fmt_date(p$published))),
    htmltools::div(class = "meta", sprintf(
      "В записи: методов — %d · результатов — %d · сущностей — %d",
      length(rec$methods), length(rec$results), length(rec$entities))),
    htmltools::div(class = "ann-original",
      htmltools::strong("Оригинал публикации: "),
      ext_link(paste0("https://arxiv.org/html/", arxiv_key(p$arxiv_id, p$version)), "HTML"),
      " \u00b7 ",
      ext_link(paste0("https://arxiv.org/pdf/", arxiv_key(p$arxiv_id, p$version)), "PDF"),
      htmltools::div(class = "meta", "Полный текст той же версии статьи, с рисунками и исходной вёрсткой.")),
    htmltools::p(htmltools::span(class = "chip chip-dark", topic_label(profile, p$topic$value)),
                 prov_badge(p$topic), edit_btn("P", "topic")))

  rv <- info$review
  actionbar <- htmltools::div(class = "actionbar",
    if (is.null(rv)) shiny::actionButton("review_done", tr("app.review_done"),
                                         class = "btn-primary btn-sm")
    else htmltools::span(class = "done", sprintf(tr("app.reviewed_by"), fmt_ts(rv$ts), rv$message)),
    if (is.null(rv) && !is.null(opened_at))
      htmltools::span(class = "note", sprintf(tr("app.opened_at"), format(opened_at, "%H:%M"))),
    htmltools::span(class = "spacer"),
    htmltools::span(class = "note", tr("app.export")),
    shiny::downloadButton("dl_stix", "STIX 2.1", class = "btn-outline-primary btn-sm", icon = NULL),
    shiny::downloadButton("dl_json", "JSON", class = "btn-outline-primary btn-sm", icon = NULL),
    shiny::downloadButton("dl_csv", tr("app.export_csv"), class = "btn-outline-primary btn-sm",
                          icon = NULL))

  # содержание
  mlinks <- lapply(rec$methods, function(m) htmltools::tags$li(htmltools::a(
    href = paste0("#sec-", m$element_id),
    paste0(m$element_id, ". ", m$fields$name$value %||% ""))))
  toc <- htmltools::tags$nav(class = "toc", htmltools::strong(tr("app.contents")),
    htmltools::tags$ul(
      htmltools::tags$li(htmltools::a(href = "#sec-summary", tr("app.sec_summary"))),
      htmltools::tags$li(htmltools::a(href = "#sec-methods", tr("app.sec_methods")),
                         if (length(mlinks)) htmltools::tags$ul(mlinks)),
      htmltools::tags$li(htmltools::a(href = "#sec-results",
        sprintf("%s (%d)", tr("app.sec_results"), length(rec$results)))),
      htmltools::tags$li(htmltools::a(href = "#sec-entities",
        sprintf("%s (%d)", tr("app.sec_entities"), length(rec$entities)))),
      htmltools::tags$li(htmltools::a(href = "#sec-conditions", tr("app.sec_conditions")))),
    htmltools::div(class = "note-small", lapply(c("reported", "inferred", "analyst"), function(k)
      htmltools::tagList(prov_badge(list(provenance = k)), " "))))

  # краткое содержание и аннотация
  s <- p$summary
  summary_ui <- htmltools::tagList(
    htmltools::h2(id = "sec-summary", tr("app.sec_summary")),
    if (!is.null(s)) htmltools::p(value_text(s)) else htmltools::p(class = "meta", tr("app.no_summary")),
    htmltools::div(class = "note-small", prov_badge(s), " ", edit_btn("P", "summary"),
                   if (!is.null(s)) extra_ui("summary", s)),
    if (nzchar(p$abstract %||% "")) htmltools::tags$details(
      htmltools::tags$summary(tr("app.abstract")), htmltools::p(p$abstract)),
    if (nzchar(p$screening_rationale %||% "")) htmltools::tags$details(
      htmltools::tags$summary(tr("app.rationale")), htmltools::p(p$screening_rationale)))

  # методы
  method_ui <- lapply(rec$methods, function(m) {
    f <- m$fields
    maps <- m$mappings %||% list()
    map_cell <- if (length(maps)) lapply(maps, function(x) htmltools::div(
      htmltools::span(class = "chip", if (isTRUE(x$kb %in% names(KB_LABELS))) KB_LABELS[[x$kb]] else x$kb),
      ext_link(kb_url(x$kb, x$external_id), x$external_id), " ", x$name %||% "",
      if (nzchar(x$rationale %||% "")) htmltools::div(class = "note-small", x$rationale),
      ev_ui(x$evidence, 1))) else htmltools::em(tr("app.mapping_none"))
    htmltools::tagList(
      htmltools::h3(id = paste0("sec-", m$element_id),
                    paste0(m$element_id, ". ", f$name$value %||% ""), " ", edit_btn(m$element_id, "name")),
      rt_table(head3, htmltools::tagList(
        lapply(setdiff(FIELD_SETS$M, "name"), function(fn) field_row(m$element_id, fn, f[[fn]])),
        htmltools::tags$tr(
          htmltools::tags$td(class = "fname", tr("app.mapping")), htmltools::tags$td(map_cell),
          htmltools::tags$td(class = "pcell", lapply(unique(vapply(maps, function(x) x$provenance %||% "", "")),
                                                     function(k) prov_badge(list(provenance = k)))),
          htmltools::tags$td(class = "act")))))
  })

  # результаты
  result_rows <- lapply(rec$results, function(r) {
    f <- r$fields
    ctx <- lapply(c("conditions", "evaluation", "baseline"), function(cn) {
      if (is.null(f[[cn]])) return(NULL)
      htmltools::tagList(htmltools::tags$dt(field_label(cn)),
                         htmltools::tags$dd(value_text(f[[cn]]), ev_ui(f[[cn]]$evidence, 1),
                                            extra_ui(cn, f[[cn]])))
    })
    htmltools::tags$tr(
      htmltools::tags$td(class = "fname", r$element_id,
                         htmltools::div(class = "note-small", sprintf(tr("app.method_of"), r$method_id))),
      htmltools::tags$td(
        htmltools::div(htmltools::span(class = "big", trimws(paste(value_text(f$value),
                                                                   value_text(f$unit)))),
                       " ", value_text(f$metric)),
        ev_ui(f$value$evidence, 2), extra_ui("value", f$value %||% list()),
        htmltools::tags$dl(class = "ctx", ctx),
        if (isFALSE(r$context_complete)) htmltools::div(class = "was", tr("app.context_incomplete"))),
      htmltools::tags$td(class = "pcell", prov_badge(f$value)),
      htmltools::tags$td(class = "act", edit_btn(r$element_id, "value")))
  })
  results_ui <- htmltools::tagList(
    htmltools::h2(id = "sec-results", sprintf("%s (%d)", tr("app.sec_results"), length(rec$results))),
    if (length(result_rows)) rt_table(c(tr("app.col_result"), tr("app.col_value"),
                                        tr("app.col_provenance"), ""), result_rows)
    else htmltools::p(class = "meta", tr("app.no_results")))

  # сущности по типам, объекты исследования первыми
  ents <- rec$entities
  rank <- vapply(ents, function(e) {
    r <- unname(ROLE_RANK[e$fields$role$value %||% "mention"])
    if (is.na(r)) 0 else r
  }, 0)
  ents <- ents[order(-rank)]
  entity_ui <- lapply(ENTITY_GROUP_ORDER, function(tp) {
    es <- Filter(function(e) identical(e$type, tp), ents)
    if (!length(es)) return(NULL)
    rows <- lapply(es, function(e) {
      f <- e$fields
      nv <- value_text(f$normalized) %||% ""
      role <- f$role$value %||% "mention"
      htmltools::tags$tr(
        htmltools::tags$td(class = "fname", ext_link(entity_url(tp, nv), nv),
          if (!identical(tolower(value_text(f$text)), tolower(nv)))
            htmltools::div(class = "note-small", value_text(f$text))),
        htmltools::tags$td(htmltools::span(class = paste0("chip chip-", role), lab("role", role)),
                           if (identical(f$role$provenance, "analyst")) extra_ui("role", f$role)),
        htmltools::tags$td(paste(unlist(e$method_ids), collapse = ", ")),
        htmltools::tags$td(ev_ui(f$text$evidence, 2)),
        htmltools::tags$td(class = "act", edit_btn(e$element_id, "role")))
    })
    htmltools::tagList(htmltools::h3(tr(paste0("entity_group.", tp))),
      rt_table(c(tr("app.col_entity"), tr("app.col_role"), tr("app.col_methods"),
                 tr("app.col_evidence"), ""), rows))
  })
  entities_ui <- htmltools::tagList(
    htmltools::h2(id = "sec-entities", sprintf("%s (%d)", tr("app.sec_entities"), length(rec$entities))),
    if (length(rec$entities)) entity_ui else htmltools::p(class = "meta", tr("app.no_entities")))

  out <- htmltools::div(class = "doc", actionbar, header, toc, summary_ui,
    htmltools::h2(id = "sec-methods", tr("app.sec_methods")),
    if (length(method_ui)) method_ui else htmltools::p(class = "meta", tr("app.no_methods")),
    results_ui, entities_ui, conditions_ui(rec),
    if (!is.null(ch$quotes_total)) htmltools::tags$details(
      htmltools::tags$summary("Технические сведения о проверке цитат"),
      htmltools::p(sprintf("Успешных проверок цитат в исходном прогоне: %d из %d.",
        as.integer(ch$quotes_found), as.integer(ch$quotes_total))),
      htmltools::p(class = "meta", "Счётчик включает повторные проверки и отклонённые варианты. Он отражает наличие цитат в тексте, а не смысловую достоверность выводов.")))
  list(ui = out, evidence = reg$ev)
}

conditions_ui <- function(rec) {
  c0 <- rec$conditions %||% list()
  l <- c0$llm %||% list()
  nz <- function(...) {
    x <- unlist(list(...))
    x <- x[!is.na(x) & nzchar(x)]
    if (length(x)) paste(x, collapse = " ") else NULL
  }
  kb <- unlist(c0$kb %||% list())
  rows <- list(
    model = nz(l$model, l$quantization),
    server = nz(l$server_version, l$engine_version),
    generation = if (length(l)) sprintf(tr("cond.generation_fmt"), l$temperature %||% "",
                                        l$seed %||% "", l$context_length %||% "", l$max_tokens %||% ""),
    embeddings = nz(c0$embeddings$model),
    prompts = if (length(c0$prompts)) sprintf(tr("cond.prompts_fmt"), c0$prompts$version %||% "",
                                              c0$schema$version %||% ""),
    kb = if (length(kb)) paste(paste(ifelse(names(kb) %in% names(KB_LABELS),
                                            KB_LABELS[names(kb)], names(kb)), kb), collapse = ", "),
    text = if (length(c0$text)) nz(lab("source_type", c0$text$type), c0$text$parser,
                                   c0$text$parser_version),
    profile = nz(c0$profile$id, c0$profile$version),
    code = nz(c0$code$package, c0$code$version, substr(c0$code$code_sha256 %||% "", 1, 12)),
    sha = nz(substr(c0$sha256 %||% "", 1, 16)))
  rows <- Filter(Negate(is.null), rows)
  htmltools::tagList(
    htmltools::h2(id = "sec-conditions", tr("app.sec_conditions")),
    htmltools::p(class = "meta", tr("app.conditions_note")),
    htmltools::tags$dl(class = "kv", lapply(names(rows), function(n) htmltools::tagList(
      htmltools::tags$dt(tr(paste0("cond.", n))), htmltools::tags$dd(rows[[n]])))),
    htmltools::div(class = "note-small", paste0("run_id: ", rec$run_id)))
}

# Загрузка новых публикаций ----------------------------------------------------

# Окно перед загрузкой: что именно будет запрошено — профиль, его темы и
# запросы к arXiv (Ф1), период и предел на запрос.
collect_modal <- function(cfg, profile, store) {
  since <- collect_since(cfg, store)
  last <- last_collect_time(store)
  li <- function(x) htmltools::tags$ul(lapply(x, htmltools::tags$li))
  on <- Filter(function(t) !isFALSE(t$enabled), profile$topics %||% list())
  topics <- vapply(on, function(t) t$name %||% t$id, "")
  extra_q <- profile$arxiv$queries %||% character()
  kv <- list(
    list(tr("app.collect_topics"), li(topics)),
    list(tr("app.collect_queries"), li(c(profile_sources_text(profile), extra_q))),
    if (length(profile$systems))
      list(tr("app.collect_systems"), paste(unlist(profile$systems), collapse = ", ")),
    if (length(profile$techniques_of_interest))
      list(tr("app.collect_techniques"), paste(unlist(profile$techniques_of_interest), collapse = ", ")),
    if (nzchar(trimws(profile$exclude %||% "")))
      list(tr("app.collect_exclude"), trimws(profile$exclude)))
  shiny::modalDialog(title = tr("app.collect_title"), size = "l", easyClose = TRUE,
    htmltools::p(tr("app.collect_intro")),
    htmltools::h5(sprintf(tr("app.collect_profile"), profile$name %||% profile$id,
                          profile$version %||% "")),
    htmltools::div(class = "note-small", profile$path %||% "", " ",
                   shiny::actionLink("collect_profile", tr("profile.edit_link"))),
    htmltools::tags$dl(class = "kv", lapply(Filter(Negate(is.null), kv), function(x)
      htmltools::tagList(htmltools::tags$dt(x[[1]]), htmltools::tags$dd(x[[2]])))),
    htmltools::tags$details(htmltools::tags$summary(tr("app.collect_queries_raw")),
      li(lapply(profile_queries(profile), htmltools::tags$code))),
    htmltools::p(sprintf(tr("app.collect_period"), fmt_ts(format(since, "%Y-%m-%d %H:%M:%S", tz = "UTC")),
      if (is.na(last)) tr("app.collect_first") else
        sprintf(tr("app.collect_last"), fmt_ts(format(last, "%Y-%m-%d %H:%M:%S", tz = "UTC"))))),
    shiny::numericInput("collect_max", tr("app.collect_max"), value = cfg$arxiv$max_results %||% 400,
                        min = 1, max = 2000, width = "260px"),
    htmltools::p(class = "note-small", tr("app.collect_mode_note")),
    footer = htmltools::tagList(shiny::modalButton(tr("app.cancel")),
      shiny::actionButton("collect_start", tr("app.collect_start"), class = "btn-primary")))
}

collect_status_ui <- function(st) {
  if (is.null(st)) return(NULL)
  s <- st$state %||% ""
  n <- function(x) as.integer(x %||% 0L)
  counts <- if (identical(st$mode, "queue")) {
    sprintf(tr("app.collect_queued"), n(st$found), n(st$checked))
  } else {
    sprintf(tr("app.collect_counts"), n(st$found), n(st$checked), n(st$found), n(st$records),
            n(st$rejected), n(st$failed))
  }
  htmltools::div(class = paste("collect-status", s),
    htmltools::strong(tr(paste0("app.collect_state_", s))),
    if (!identical(s, "running") && nzchar(st$finished %||% ""))
      htmltools::span(class = "note-small", " ", fmt_ts(st$finished)),
    htmltools::div(counts),
    if (identical(s, "running") && nzchar(st$current %||% ""))
      htmltools::div(class = "note-small", truncate_chars(st$current, 120)),
    if (nzchar(st$message %||% "") && s %in% c("failed", "done"))
      htmltools::div(class = "was", truncate_chars(st$message, 300)),
    if (identical(s, "running")) shiny::actionLink("collect_stop", tr("app.collect_stop")))
}

# Очередь, приветствие, фрагмент ----------------------------------------------

queue_ui <- function(q, sel = NULL, profile = NULL) {
  if (!nrow(q)) {
    return(htmltools::div(class = "q-empty", htmltools::p(tr("app.queue_empty")),
                          htmltools::p(tr("app.queue_empty_hint"))))
  }
  htmltools::div(class = "q-list", lapply(seq_len(nrow(q)), function(i) {
    key <- paste(q$arxiv_id[i], q$version[i], q$run_id[i], sep = "|")
    active <- !is.null(sel) && identical(sel$run_id, q$run_id[i])
    counts <- sprintf(tr("app.queue_counts"), q$n_methods[i], q$n_results[i], q$n_entities[i])
    htmltools::a(class = paste("q-item", if (active) "active"), href = "#",
                 onclick = sprintf("arxivcti.open('%s');return false;", key),
      htmltools::div(class = "t", q$title[i]),
      htmltools::div(class = "m", paste0("arXiv:", arxiv_key(q$arxiv_id[i], q$version[i]), " \u00b7 ",
                                         topic_label(profile, q$topic_category[i]))),
      htmltools::div(class = "m", counts, " ",
                     if (q$reviewed[i]) htmltools::span(class = "prov prov-reported",
                                                        tr("app.reviewed_badge"))))
  }))
}

welcome_ui <- function(q) {
  waiting <- sum(!q$reviewed)
  htmltools::div(class = "welcome",
    htmltools::h2(tr("app.welcome_title")),
    htmltools::p(tr("app.welcome_text")),
    htmltools::p(htmltools::strong(sprintf(tr("app.welcome_waiting"), waiting))),
    if (waiting) shiny::actionButton("open_next", tr("app.open_next"), class = "btn-primary"))
}

fragment_modal <- function(fr, pos, quote = NULL, terms = NULL, record_id = NULL) {
  ok <- !is.null(fr) && nrow(fr) && length(pos) && pos %in% fr$position
  body <- if (!ok) htmltools::p(tr("app.fragment_missing")) else {
    ctx <- fr[fr$position %in% (pos - 1):(pos + 1), , drop = FALSE]
    htmltools::div(class = "frag", lapply(seq_len(nrow(ctx)), function(k) {
      cur <- ctx$position[k] == pos
      txt <- htmltools_escape(ctx$text[k])
      if (cur && length(quote) && nzchar(quote)) txt <- highlight_quote(txt, quote)
      if (cur && length(terms) && nzchar(terms)) txt <- highlight_terms(txt, terms)
      txt <- gsub("\n", "<br>", txt, fixed = TRUE)
      htmltools::p(class = if (cur) "cur",
                   htmltools::span(class = "lbl", sprintf("P%d \u00b7 %s", ctx$position[k], ctx$section[k])),
                   htmltools::HTML(txt))
    }))
  }
  sec <- if (ok) fr$section[fr$position == pos][1] else ""
  shiny::modalDialog(title = sprintf(tr("app.fragment_title"), pos, sec), size = "l",
    easyClose = TRUE, body,
    footer = htmltools::tagList(
      if (!is.null(record_id)) htmltools::a(class = "btn btn-link", target = "_blank",
        href = paste0("https://arxiv.org/html/", record_id), tr("app.open_arxiv")),
      shiny::modalButton(tr("app.close"))))
}

htmltools_escape <- function(x) {
  x <- gsub("&", "&amp;", x, fixed = TRUE)
  x <- gsub("<", "&lt;", x, fixed = TRUE)
  gsub(">", "&gt;", x, fixed = TRUE)
}

rx_escape <- function(w) gsub("([][{}()+*^$|\\\\?.])", "\\\\\\1", w)

# Подсветка цитаты во фрагменте (без учёта регистра, пробелов и разделителей
# ячеек таблицы).
highlight_quote <- function(html, quote) {
  q <- htmltools_escape(strip_quote_edges(quote))
  words <- strsplit(squish(gsub("|", " ", q, fixed = TRUE)), " ")[[1]]
  if (!length(words)) return(html)
  rx <- paste(vapply(words, rx_escape, ""), collapse = "[\\s|]+")
  sub(paste0("(?i)(", rx, ")"), "<mark>\\1</mark>", html, perl = TRUE)
}

highlight_terms <- function(html, terms) {
  for (w in unique(strsplit(squish(terms), " ")[[1]])) {
    if (nchar(w) < 3) next
    html <- gsub(paste0("(?i)(", rx_escape(htmltools_escape(w)), ")"), "<mark>\\1</mark>",
                 html, perl = TRUE)
  }
  html
}

# Исправление ------------------------------------------------------------------

element_fields <- function(rec, el) {
  if (identical(el, "P")) return(list(topic = rec$publication$topic, summary = rec$publication$summary))
  for (x in c(rec$methods, rec$results, rec$entities)) {
    if (identical(x$element_id, el)) return(x$fields)
  }
  list()
}

element_title <- function(rec, el) {
  f <- element_fields(rec, el)
  kind <- substr(el, 1, 1)
  what <- if (kind == "M") value_text(f$name)
          else if (kind == "R") paste(value_text(f$metric), value_text(f$value), value_text(f$unit))
          else if (kind == "E") value_text(f$normalized) else ""
  paste0(element_label(el), if (nzchar(trimws(what))) paste0(" \u00b7 ", trimws(what)))
}

edit_modal <- function(rec, el, field) {
  fields <- FIELD_SETS[[substr(el, 1, 1)]]
  shiny::modalDialog(title = sprintf(tr("app.edit_title"), element_title(rec, el)), size = "l",
    shiny::selectInput("edit_field", tr("app.edit_field"), width = "100%", selected = field,
                       choices = stats::setNames(fields, vapply(fields, field_label, ""))),
    shiny::uiOutput("edit_widget"),
    shiny::textAreaInput("edit_quote", tr("app.edit_quote"), width = "100%", rows = 2,
                         placeholder = tr("app.edit_quote_hint")),
    shiny::textInput("edit_comment", tr("app.edit_comment"), width = "100%"),
    footer = htmltools::tagList(shiny::modalButton(tr("app.cancel")),
                                shiny::actionButton("edit_save", tr("app.edit_save"),
                                                    class = "btn-primary")))
}

# Поле ввода по типу поля: перечисления — выбор из списка, требования к
# нарушителю и уровень нарушителя — несколько полей, остальное — текст.
edit_widget <- function(rec, el, field, profile = NULL) {
  v <- element_fields(rec, el)[[field]]
  cur <- htmltools::div(class = "mb-3",
    htmltools::div(class = "note-small", tr("app.edit_current")),
    if (is.null(v)) htmltools::em("\u2014") else htmltools::tagList(display_value(field, v, profile),
                                                                   " ", prov_badge(v)))
  x <- if (is.list(v$value)) v$value else list()
  enum <- field_choices(field, profile)
  input <- if (!is.null(enum)) {
    shiny::selectInput("edit_value", tr("app.edit_new"), choices = enum, width = "100%",
                       selected = value_text(v))
  } else if (field == "attacker_requirements") {
    htmltools::tagList(
      shiny::textAreaInput("edit_access", tr("app.att_access"), x$access %||% "", width = "100%", rows = 2),
      shiny::textAreaInput("edit_knowledge", tr("app.att_knowledge"), x$knowledge %||% "",
                           width = "100%", rows = 2),
      shiny::textAreaInput("edit_resources", tr("app.att_resources"), x$resources %||% "",
                           width = "100%", rows = 2))
  } else if (field == "intruder_level") {
    htmltools::tagList(
      shiny::selectInput("edit_category", tr("app.intr_category"), selected = x$category,
                         choices = enum_named("intruder", INTRUDER_CATEGORIES)),
      shiny::selectInput("edit_level", tr("app.intr_level"), selected = x$fstec_level,
                         choices = enum_named("fstec_level", FSTEC_LEVELS)))
  } else if (field %in% LONG_FIELDS) {
    shiny::textAreaInput("edit_value", tr("app.edit_new"), value_text(v), width = "100%", rows = 4)
  } else {
    shiny::textInput("edit_value", tr("app.edit_new"), value_text(v), width = "100%")
  }
  htmltools::tagList(cur, input)
}

edit_value <- function(field, input) {
  get <- function(id) trimws(paste(input[[id]] %||% "", collapse = " "))
  if (field == "attacker_requirements") {
    x <- list(access = get("edit_access"), knowledge = get("edit_knowledge"),
              resources = get("edit_resources"))
    x <- x[nzchar(unlist(x))]
    return(if (length(x)) to_json(x) else "")
  }
  if (field == "intruder_level") {
    return(to_json(list(category = get("edit_category"), fstec_level = get("edit_level"))))
  }
  get("edit_value")
}

# Экспорт таблицы записи для Excel: UTF-8 с BOM, разделитель «;».
record_csv <- function(rec) {
  t <- record_table(rec)
  names(t) <- c(tr("app.col_field"), tr("field.value"), tr("app.col_evidence"),
                tr("app.col_provenance"))
  t
}

write_csv_excel <- function(df, file) {
  utils::write.table(df, file, sep = ";", row.names = FALSE, qmethod = "double",
                     fileEncoding = "UTF-8")
  x <- readBin(file, "raw", file.size(file))
  writeBin(c(as.raw(c(0xef, 0xbb, 0xbf)), x), file)
  invisible(file)
}

# Поиск ------------------------------------------------------------------------

# Вид поиска по запросу: идентификатор — сущность или техника; короткий
# запрос — сущность, затем слова в тексте; длинный — по смыслу.
guess_search_modes <- function(q) {
  u <- toupper(trimws(q))
  if (grepl("^(CVE-[0-9]{4}-[0-9]+|CWE-[0-9]+|[0-9A-F]{32}|[0-9A-F]{40}|[0-9A-F]{64})$", u)) {
    return("entity")
  }
  if (grepl("^(AML\\.)?T[0-9]{4}(\\.[0-9]{3})?$", u)) return("technique")
  if (length(strsplit(squish(q), " ")[[1]]) <= 3) c("entity", "fulltext", "semantic") else "semantic"
}

run_search <- function(store, cfg, q, mode = "auto") {
  modes <- if (identical(mode, "auto")) guess_search_modes(q) else mode
  res <- NULL
  used <- modes[1]
  for (m in modes) {
    used <- m
    res <- tryCatch(switch(m,
      entity = search_entity(store, q),
      technique = search_technique(store, toupper(trimws(q))),
      fulltext = search_fulltext(store, q),
      semantic = search_semantic(store, cfg, q, k = 15)), error = function(e) e)
    if (inherits(res, "error") || NROW(res)) break
  }
  if (!inherits(res, "error") && NROW(res) && is.null(res$title)) res <- attach_titles(store, res)
  list(mode = used, query = q, res = res)
}

search_results_ui <- function(f) {
  if (inherits(f$res, "error")) {
    return(htmltools::p(class = "was", sprintf(tr("app.search_error"), conditionMessage(f$res))))
  }
  d <- f$res
  head <- htmltools::p(class = "meta", sprintf(tr("app.search_as"),
                                               names(search_modes())[search_modes() == f$mode], NROW(d)))
  if (!NROW(d)) return(htmltools::tagList(head, htmltools::p(tr("app.search_empty"))))
  d <- utils::head(d, 50)
  open_btn <- function(i, pos = "") htmltools::tags$button(type = "button",
    class = "btn btn-sm btn-outline-primary",
    onclick = sprintf("arxivcti.openPub('%s|%s|%s')", d$arxiv_id[i], d$version[i], pos), tr("app.open"))
  pub <- function(i) htmltools::tagList(htmltools::strong(d$title[i] %||% ""),
    htmltools::div(class = "note-small", paste0("arXiv:", arxiv_key(d$arxiv_id[i], d$version[i]))))
  rows <- lapply(seq_len(nrow(d)), function(i) switch(f$mode,
    entity = htmltools::tags$tr(htmltools::tags$td(pub(i)),
      htmltools::tags$td(ext_link(entity_url(d$type[i], d$normalized[i]), d$normalized[i])),
      htmltools::tags$td(lab("entity_type", d$type[i])),
      htmltools::tags$td(htmltools::span(class = paste0("chip chip-", d$role[i]), lab("role", d$role[i]))),
      htmltools::tags$td(class = "go", open_btn(i))),
    technique = htmltools::tags$tr(htmltools::tags$td(pub(i)),
      htmltools::tags$td(paste(d$external_id[i], d$name[i])),
      htmltools::tags$td(d$element_id[i]),
      htmltools::tags$td(prov_badge(list(provenance = d$provenance[i]))),
      htmltools::tags$td(class = "go", open_btn(i))),
    {
      txt <- htmltools_escape(truncate_chars(d$text[i], 600))
      if (identical(f$mode, "fulltext")) txt <- highlight_terms(txt, f$query)
      htmltools::tags$tr(htmltools::tags$td(pub(i)),
        htmltools::tags$td(paste0("P", d$position[i], " \u00b7 ", d$section[i])),
        htmltools::tags$td(htmltools::div(class = "quote", htmltools::HTML(txt))),
        if (!is.null(d$distance)) htmltools::tags$td(class = "num", fmt_pct(1 - d$distance[i])),
        htmltools::tags$td(class = "go", open_btn(i, d$position[i])))
    }))
  header <- switch(f$mode,
    entity = c(tr("app.col_publication"), tr("app.col_entity"), tr("app.col_type"), tr("app.col_role"), ""),
    technique = c(tr("app.col_publication"), tr("app.col_technique"), tr("app.col_method"),
                  tr("app.col_provenance"), ""),
    c(tr("app.col_publication"), tr("app.col_section"), tr("app.col_fragment"),
      if (!is.null(d$distance)) tr("app.col_similarity"), ""))
  htmltools::tagList(head, rt_table(header, rows))
}

# Обзор ------------------------------------------------------------------------

overview_ui <- function(store, cfg) {
  title <- htmltools::h1(tr("app.ov_title"))
  st <- publication_status(store)
  if (!NROW(st)) return(htmltools::div(class = "doc", title, htmltools::p(tr("app.ov_empty"))))
  n <- function(s) sum(st$status %in% s)
  cp <- citation_precision(store)
  cs <- corrected_share(store)
  stat <- function(v, l, warn = FALSE) htmltools::div(class = paste("stat", if (warn) "warn"),
    htmltools::div(class = "v", v), htmltools::div(class = "l", l))
  stats <- htmltools::div(class = "stats",
    stat(n("ready_for_review"), tr("app.ov_waiting")),
    stat(n("reviewed"), tr("app.ov_reviewed")),
    stat(n("not_relevant"), tr("app.ov_rejected")),
    stat(n("in_progress"), tr("app.ov_progress")),
    stat(n(c("needs_attention", "failed")), tr("app.ov_attention"),
         warn = n(c("needs_attention", "failed")) > 0),
    stat(fmt_pct(cp$C), paste0(tr("app.ov_citation"), ", ",
                               sprintf(tr("app.ov_of"), as.integer(cp$found), as.integer(cp$total)))),
    stat(fmt_pct(cs$share), paste0(tr("app.ov_corrected"), ", ",
                                   sprintf(tr("app.ov_of"), as.integer(cs$corrected), as.integer(cs$total)))))
  st <- attach_titles(store, st)
  st <- utils::head(st[order(st$ts, decreasing = TRUE), , drop = FALSE], 25)
  events <- rt_table(c(tr("app.col_publication"), tr("app.col_status"), tr("app.col_stage"),
                       tr("app.col_time")),
    lapply(seq_len(nrow(st)), function(i) htmltools::tags$tr(
      htmltools::tags$td(htmltools::strong(st$title[i] %||% ""), htmltools::div(class = "note-small",
        paste0("arXiv:", arxiv_key(st$arxiv_id[i], st$version[i])))),
      htmltools::tags$td(lab("status", st$status[i])),
      htmltools::tags$td(lab("stage", st$stage[i])),
      htmltools::tags$td(class = "num", fmt_ts(st$ts[i])))))
  tm <- processing_time_stats(store)
  num <- function(x) sub(".", ",", sprintf("%.1f", x), fixed = TRUE)
  times <- if (NROW(tm)) rt_table(c(tr("app.col_stage_name"), tr("app.col_n"), tr("app.col_median"),
                                    tr("app.col_p90"), tr("app.col_tokens")),
    lapply(seq_len(nrow(tm)), function(i) htmltools::tags$tr(
      htmltools::tags$td(lab("stage", tm$stage[i])), htmltools::tags$td(class = "num", tm$n[i]),
      htmltools::tags$td(class = "num", num(tm$median_s[i])),
      htmltools::tags$td(class = "num", num(tm$p90_s[i])),
      htmltools::tags$td(class = "num", format(tm$prompt_tokens[i] + tm$completion_tokens[i],
                                               big.mark = "\u00a0")))))
  graf <- cfg$ui$grafana_url %||% ""
  htmltools::div(class = "doc", title, stats,
    if (nzchar(graf)) htmltools::p(ext_link(graf, tr("app.ov_grafana"))),
    htmltools::h2(tr("app.ov_events")), events,
    if (!is.null(times)) htmltools::tagList(htmltools::h2(tr("app.ov_times")), times))
}
