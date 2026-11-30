# Вкладка «Профиль»: настройка профиля информационных потребностей ----------
#
# Аналитик отмечает темы, категории arXiv (при необходимости — ключевые слова
# для категории), классы систем и техники; запросы к arXiv составляются
# автоматически и показываются для проверки. При сохранении увеличивается
# версия профиля, прежняя версия файла сохраняется (save_profile()).

src_id <- function(code) paste0("prof_src_", gsub("[^A-Za-z0-9]", "_", code))
kw_id <- function(code) paste0("prof_kw_", gsub("[^A-Za-z0-9]", "_", code))

split_keywords <- function(x) {
  k <- trimws(strsplit(paste(x %||% "", collapse = ","), "[,;]")[[1]])
  unique(k[nzchar(k)])
}

# Темы для выбора: темы профиля (с их описаниями), добавленные аналитиком,
# затем темы каталога, которых нет в профиле.
topic_defs <- function(p, catalog, extra = list()) {
  defs <- c(p$topics %||% list(), extra)
  ids <- vapply(defs, `[[`, "", "id")
  for (t in catalog$topics %||% list()) {
    if (!(t$id %in% ids)) {
      defs[[length(defs) + 1]] <- t
      ids <- c(ids, t$id)
    }
  }
  defs
}

source_categories <- function(p, catalog) {
  cat_codes <- vapply(catalog$arxiv_categories %||% list(), `[[`, "", "code")
  unique(c(cat_codes, vapply(p$arxiv$sources %||% list(), `[[`, "", "category")))
}

system_choices <- function(p, catalog, extra = character()) {
  unique(c(unlist(catalog$systems), unlist(p$systems), extra))
}

#' Профиль по значениям полей вкладки «Профиль»
#'
#' @param base текущий профиль.
#' @param input значения полей (список или `input` Shiny).
#' @param catalog каталог `profile_catalog()`.
#' @param extra_topics темы, добавленные аналитиком.
#' @return профиль (список полей).
#' @noRd
profile_from_inputs <- function(base, input, catalog, extra_topics = list()) {
  if (is.null(input$prof_name)) return(base)
  sel <- as.character(unlist(input$prof_topics))
  known <- profile_topic_ids(base, all = TRUE)
  topics <- lapply(topic_defs(base, catalog, extra_topics), function(t) {
    t$enabled <- t$id %in% sel
    t
  })
  # темы каталога попадают в профиль, только если отмечены; темы профиля
  # остаются (снятые — с enabled: false)
  topics <- Filter(function(t) t$enabled || t$id %in% known, topics)
  sources <- list()
  for (code in source_categories(base, catalog)) {
    if (isTRUE(input[[src_id(code)]])) {
      sources[[length(sources) + 1]] <- list(category = code,
                                             keywords = split_keywords(input[[kw_id(code)]]))
    }
  }
  q <- trimws(strsplit(input$prof_queries %||% "", "\n", fixed = TRUE)[[1]])
  p <- base
  p$name <- trimws(input$prof_name)
  p$description <- input$prof_description %||% ""
  p$topics <- topics
  p$arxiv <- list(sources = sources, queries = q[nzchar(q)])
  p$systems <- as.character(unlist(input$prof_systems))
  p$techniques_of_interest <- as.character(unlist(input$prof_techniques))
  p$exclude <- input$prof_exclude %||% ""
  p
}

# Сохраняемая часть профиля — для признака несохранённых изменений.
profile_core <- function(p) {
  list(p$name, trimws(p$description %||% ""),
       lapply(p$topics, function(t) list(t$id, !isFALSE(t$enabled))),
       profile_queries(p), sort(as.character(unlist(p$systems))),
       sort(as.character(unlist(p$techniques_of_interest))), trimws(p$exclude %||% ""))
}

# Файл, в который сохраняется профиль: пример из пакета не перезаписывается —
# профиль сохраняется как profile.yml рядом с файлом конфигурации (или в
# рабочей папке), где его найдёт load_config().
profile_target_path <- function(cfg, p) {
  pkg <- normalizePath(system.file(package = "arxivcti"), winslash = "/", mustWork = FALSE)
  path <- normalizePath(p$path %||% "", winslash = "/", mustWork = FALSE)
  if (nzchar(path) && (!nzchar(pkg) || !startsWith(path, pkg)) && !grepl("/inst/profile/", path)) {
    return(path)
  }
  dir <- if (!is.null(cfg$config_file)) dirname(cfg$config_file) else getwd()
  file.path(dir, "profile.yml")
}

# Краткая сводка профиля для окна загрузки.
profile_sources_text <- function(p) {
  src <- p$arxiv$sources %||% list()
  vapply(src, function(s) if (length(s$keywords)) {
    sprintf(tr("profile.kw_fmt"), s$category, paste(s$keywords, collapse = ", "))
  } else sprintf(tr("profile.all_fmt"), s$category), "")
}

profile_editor_ui <- function(p, cfg, catalog, techniques = NULL) {
  cats <- source_categories(p, catalog)
  cat_name <- function(code) {
    for (x in catalog$arxiv_categories %||% list()) if (identical(x$code, code)) return(x$name)
    ""
  }
  src_of <- function(code) {
    for (s in p$arxiv$sources %||% list()) if (identical(s$category, code)) return(s)
    NULL
  }
  rows <- lapply(cats, function(code) {
    s <- src_of(code)
    htmltools::tags$tr(
      htmltools::tags$td(class = "act", shiny::checkboxInput(src_id(code), NULL, value = !is.null(s))),
      htmltools::tags$td(htmltools::strong(code), htmltools::div(class = "note-small", cat_name(code))),
      htmltools::tags$td(shiny::textInput(kw_id(code), NULL, width = "100%",
        value = paste(s$keywords %||% character(), collapse = ", "),
        placeholder = tr("profile.keywords_all"))))
  })
  tech_sel <- as.character(unlist(p$techniques_of_interest))
  tech_choices <- if (length(techniques)) techniques else stats::setNames(tech_sel, tech_sel)
  htmltools::div(class = "doc profile",
    htmltools::h1(tr("profile.title")),
    htmltools::div(class = "meta", sprintf(tr("profile.meta"), profile_target_path(cfg, p),
                                           p$version %||% "")),
    htmltools::p(tr("profile.intro")),
    htmltools::div(class = "actionbar",
      shiny::actionButton("prof_save", tr("profile.save"), class = "btn-primary btn-sm"),
      shiny::actionButton("prof_reset", tr("profile.reset"), class = "btn-outline-secondary btn-sm"),
      shiny::uiOutput("prof_dirty", inline = TRUE)),

    htmltools::h2(tr("profile.sec_org")),
    shiny::textInput("prof_name", tr("profile.name"), p$name %||% "", width = "100%"),
    shiny::textAreaInput("prof_description", tr("profile.description"),
                         trimws(p$description %||% ""), width = "100%", rows = 4),
    htmltools::div(class = "note-small", tr("profile.description_hint")),

    htmltools::h2(tr("profile.sec_topics")),
    htmltools::p(class = "meta", tr("profile.topics_hint")),
    shiny::uiOutput("prof_topics_ui"),
    htmltools::tags$details(htmltools::tags$summary(tr("profile.new_topic")),
      shiny::textInput("prof_new_topic_name", tr("profile.new_topic_name"), width = "100%"),
      shiny::textAreaInput("prof_new_topic_desc", tr("profile.new_topic_desc"), width = "100%", rows = 2),
      shiny::actionButton("prof_add_topic", tr("profile.add_topic"), class = "btn-outline-primary btn-sm")),

    htmltools::h2(tr("profile.sec_sources")),
    htmltools::p(class = "meta", tr("profile.sources_hint")),
    rt_table(c(tr("profile.col_use"), tr("profile.col_category"), tr("profile.col_keywords")), rows),
    htmltools::div(class = "note-small", tr("profile.queries_preview")),
    shiny::uiOutput("prof_preview"),
    htmltools::tags$details(htmltools::tags$summary(tr("profile.advanced")),
      shiny::textAreaInput("prof_queries", NULL, paste(p$arxiv$queries %||% character(), collapse = "\n"),
                           width = "100%", rows = 3),
      htmltools::div(class = "note-small", tr("profile.advanced_hint"))),

    htmltools::h2(tr("profile.sec_systems")),
    htmltools::p(class = "meta", tr("profile.systems_hint")),
    shiny::uiOutput("prof_systems_ui"),
    htmltools::div(class = "inline-add",
      shiny::textInput("prof_new_system", NULL, placeholder = tr("profile.new_system")),
      shiny::actionButton("prof_add_system", tr("profile.add_system"), class = "btn-outline-primary btn-sm")),

    htmltools::h2(tr("profile.sec_techniques")),
    shiny::selectizeInput("prof_techniques", NULL, choices = tech_choices, selected = tech_sel,
                          multiple = TRUE, width = "100%",
                          options = list(create = TRUE, placeholder = tr("profile.techniques_hint"))),

    htmltools::h2(tr("profile.sec_exclude")),
    shiny::textAreaInput("prof_exclude", NULL, trimws(p$exclude %||% ""), width = "100%", rows = 3),
    htmltools::div(class = "note-small", tr("profile.exclude_hint")))
}

topics_checkbox_ui <- function(defs, selected) {
  shiny::checkboxGroupInput("prof_topics", NULL, width = "100%", selected = selected,
    choiceNames = lapply(defs, function(t) htmltools::span(htmltools::strong(t$name),
      htmltools::div(class = "note-small", t$description %||% ""))),
    choiceValues = vapply(defs, `[[`, "", "id"))
}

# Серверная часть вкладки. on_saved(profile) вызывается после сохранения.
profile_server <- function(input, output, session, cfg, prof, on_saved = function(p) NULL) {
  catalog <- profile_catalog()
  extra_topics <- shiny::reactiveVal(list())
  extra_systems <- shiny::reactiveVal(character())
  topic_sel <- shiny::reactiveVal(profile_topic_ids(shiny::isolate(prof())))
  system_sel <- shiny::reactiveVal(as.character(unlist(shiny::isolate(prof())$systems)))
  rev <- shiny::reactiveVal(0)
  # список техник для выбора — из справочников ATT&CK и ATLAS (читается один
  # раз, при первом открытии вкладки)
  techniques <- shiny::reactive({
    kb <- tryCatch(load_kb(cfg, embed = FALSE), error = function(e) NULL)
    if (is.null(kb)) return(NULL)
    t <- kb$techniques
    stats::setNames(t$external_id, paste(t$external_id, t$name))
  })

  # редактор строится при первом открытии вкладки и затем не пересоздаётся при
  # переходах между вкладками: несохранённые изменения не теряются
  visited <- shiny::reactiveVal(FALSE)
  shiny::observe(if (identical(input$nav, "profile") && !shiny::isolate(visited())) visited(TRUE))
  output$profile_editor <- shiny::renderUI({
    rev()
    shiny::req(visited())
    profile_editor_ui(prof(), cfg, catalog, techniques())
  })
  output$prof_topics_ui <- shiny::renderUI({
    rev()
    topics_checkbox_ui(topic_defs(prof(), catalog, extra_topics()), topic_sel())
  })
  output$prof_systems_ui <- shiny::renderUI({
    rev()
    shiny::checkboxGroupInput("prof_systems", NULL, inline = TRUE, selected = system_sel(),
                              choices = system_choices(prof(), catalog, extra_systems()))
  })
  current <- shiny::reactive(profile_from_inputs(prof(), input, catalog, extra_topics()))
  output$prof_preview <- shiny::renderUI({
    q <- profile_queries(current())
    if (!length(q)) return(htmltools::div(class = "was", tr("profile.err_sources")))
    htmltools::tags$ul(class = "queries", lapply(q, function(x) htmltools::tags$li(htmltools::tags$code(x))))
  })
  output$prof_dirty <- shiny::renderUI({
    if (identical(profile_core(current()), profile_core(prof()))) return(NULL)
    htmltools::span(class = "note", tr("profile.unsaved"))
  })

  shiny::observeEvent(input$prof_add_topic, {
    name <- trimws(input$prof_new_topic_name %||% "")
    shiny::req(nzchar(name))
    ids <- vapply(topic_defs(prof(), catalog, extra_topics()), `[[`, "", "id")
    t <- list(id = topic_slug(name, ids), name = name,
              description = trimws(input$prof_new_topic_desc %||% ""), enabled = TRUE)
    extra_topics(c(extra_topics(), list(t)))
    topic_sel(c(as.character(unlist(input$prof_topics)), t$id))
    shiny::updateTextInput(session, "prof_new_topic_name", value = "")
    shiny::updateTextAreaInput(session, "prof_new_topic_desc", value = "")
    shiny::showNotification(sprintf(tr("profile.topic_added"), name), type = "message")
  })
  shiny::observeEvent(input$prof_add_system, {
    s <- trimws(input$prof_new_system %||% "")
    shiny::req(nzchar(s))
    extra_systems(unique(c(extra_systems(), s)))
    system_sel(unique(c(as.character(unlist(input$prof_systems)), s)))
    shiny::updateTextInput(session, "prof_new_system", value = "")
  })
  reset_editor <- function(p) {
    extra_topics(list())
    extra_systems(character())
    topic_sel(profile_topic_ids(p))
    system_sel(as.character(unlist(p$systems)))
    rev(shiny::isolate(rev()) + 1)
  }
  shiny::observeEvent(input$prof_reset, reset_editor(prof()))
  shiny::observeEvent(input$prof_save, {
    p <- current()
    bad <- profile_problems(p)
    if (length(bad)) {
      shiny::showNotification(paste(bad, collapse = " "), type = "error", duration = 8)
      return()
    }
    saved <- tryCatch(save_profile(p, profile_target_path(cfg, p)), error = function(e) e)
    if (inherits(saved, "error")) {
      shiny::showNotification(conditionMessage(saved), type = "error", duration = 10)
      return()
    }
    prof(saved)
    reset_editor(saved)
    on_saved(saved)
    shiny::showNotification(sprintf(tr("profile.saved"), saved$version), type = "message",
                            duration = 8)
  })
}
