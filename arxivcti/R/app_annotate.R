# Вкладка «Разметка»: эталон и ручной режим ------------------------------------
#
# Слева — текст статьи по абзацам (с номерами позиций, как в цитатах системы),
# справа — запись, которую эксперт или аналитик составляет сам: отбор и тема,
# методы с техниками ATT&CK/ATLAS, результаты, сущности. Цитата берётся
# выделением текста слева и кнопкой «Цитата из выделения»; программа находит
# её в тексте и показывает позицию. Результаты системы на вкладке не
# показываются. Время работы учитывается от открытия разметки до последнего
# сохранения; пауза останавливает учёт (annotate.R).

ANN_QUOTED <- c("method_type", "description", "target", "attacker_requirements", "defenses",
                "limitations", "validation_type", "metric", "value", "conditions", "evaluation",
                "baseline", "text")
ANN_TAKE_VALUE <- c("name", "metric", "value", "unit", "text")

ann_mode_choices <- function() {
  stats::setNames(ANNOTATION_MODES, c(tr("ann.mode_reference"), tr("ann.mode_manual")))
}

annotate_sidebar <- function(analyst) {
  bslib::sidebar(width = 340, gap = ".4rem",
    shiny::textInput("ann_annotator", tr("ann.annotator"), analyst, width = "100%"),
    shiny::radioButtons("ann_mode", NULL, choices = ann_mode_choices(), selected = "reference"),
    shiny::selectInput("ann_pub", tr("ann.publication"), choices = character(), width = "100%"),
    shiny::actionButton("ann_open", tr("ann.open"), class = "btn-primary w-100"),
    htmltools::tags$details(class = "ann-prep",
      htmltools::tags$summary(tr("ann.prepare_title")),
      shiny::textAreaInput("ann_ids", NULL, width = "100%", rows = 3,
                           placeholder = tr("ann.prepare_placeholder")),
      shiny::actionButton("ann_prepare", tr("ann.prepare"), class = "btn-outline-primary btn-sm w-100"),
      htmltools::div(class = "note-small", tr("ann.prepare_hint"))),
    shiny::uiOutput("ann_done_list"))
}

# Вкладка «Разметка» показывается только при annotation$enabled: true — она нужна
# для экспериментальной оценки (эталон, ручной режим) и в состав системы не входит.
annotation_enabled <- function(cfg) isTRUE(cfg$annotation$enabled)

annotate_panel <- function(analyst) {
  bslib::nav_panel(tr("ann.tab"), value = "annotate",
    bslib::layout_sidebar(sidebar = annotate_sidebar(analyst), shiny::uiOutput("ann_main")))
}

# Текст статьи: абзацы с позициями; подпись — в data-label (в выделение не попадает).
ann_text_ui <- function(fr, pub = NULL) {
  links <- if (!is.null(pub)) {
    key <- arxiv_key(pub$arxiv_id, pub$version)
    htmltools::div(class = "ann-original",
      htmltools::strong("Оригинал публикации: "),
      htmltools::tags$a("HTML", href = paste0("https://arxiv.org/html/", key),
                       target = "_blank", rel = "noopener noreferrer"),
      " · ", htmltools::tags$a("PDF", href = paste0("https://arxiv.org/pdf/", key),
                       target = "_blank", rel = "noopener noreferrer"),
      htmltools::div(class = "meta", "Та же версия статьи, с рисунками и исходной вёрсткой. Ниже — текст для выделения цитат."))
  }

  htmltools::div(class = "ann-text", id = "ann_text", links,
    lapply(seq_len(nrow(fr)), function(i) {
      lbl <- sprintf("P%d \u00b7 %s", fr$position[i], fr$section[i])
      heading <- if (i == 1L || !identical(fr$section[i], fr$section[i - 1L]))
        htmltools::tags$h3(class = "ann-section", fr$section[i])
      htmltools::tagList(heading,
        htmltools::div(class = paste("ann-p", if (identical(fr$kind[i], "table")) "ann-table",
                                    if (identical(fr$kind[i], "code")) "ann-code"),
                       `data-pos` = fr$position[i], `data-label` = lbl, fr$text[i]))
    }))
}

ann_head_ui <- function(a) {
  done <- nzchar(a$finished_at %||% "")
  htmltools::div(class = "ann-head",
    htmltools::div(class = "t", a$title),
    htmltools::div(class = "meta", sprintf(tr("ann.head_meta"), arxiv_key(a$arxiv_id, a$version),
      lab_mode(a$mode), a$annotator, annotation_minutes(a))),
    htmltools::div(class = "ann-actions",
      if (done) htmltools::span(class = "done", sprintf(tr("ann.finished_at"), fmt_ts(a$finished_at)))
      else htmltools::tagList(
        shiny::actionButton("ann_save", tr("ann.save"), class = "btn-outline-primary btn-sm"),
        shiny::actionButton("ann_pause", tr("ann.pause"), class = "btn-outline-secondary btn-sm"),
        shiny::actionButton("ann_finish", tr("ann.finish"), class = "btn-primary btn-sm")),
      htmltools::span(class = "ann-sel", tr("ann.no_selection"))))
}

lab_mode <- function(mode) if (identical(mode, "manual")) tr("ann.mode_manual") else tr("ann.mode_reference")

ann_pub_ui <- function(a, profile) {
  p <- a$publication
  rel <- if (isTRUE(p$relevant)) "yes" else if (isFALSE(p$relevant)) "no" else ""
  htmltools::div(class = "ann-block",
    htmltools::h3(tr("ann.sec_publication")),
    shiny::radioButtons("ann_relevant", tr("ann.relevant"), inline = TRUE,
      selected = if (nzchar(rel)) rel else character(0),
      choices = stats::setNames(c("yes", "no"), c(tr("ann.yes"), tr("ann.no")))),
    shiny::selectInput("ann_topic", tr("field.topic"), width = "100%", selected = p$topic %||% "",
      choices = c(stats::setNames("", "\u2014"), topic_choices(profile),
                  stats::setNames("none", tr("app.topic_none")))),
    shiny::textInput("ann_note", tr("ann.note"), p$note %||% "", width = "100%"))
}

ann_value_text <- function(f) {
  v <- f$value
  if (is.null(v)) return("")
  if (is.list(v)) return(paste(unlist(v), collapse = "; "))
  paste(v, collapse = "; ")
}

ann_elements_ui <- function(a) {
  item <- function(el, title, sub) {
    htmltools::div(class = "ann-item",
      htmltools::span(class = "chip chip-dark", el$element_id),
      htmltools::span(class = "t", title),
      if (nzchar(sub)) htmltools::span(class = "s", sub),
      htmltools::span(class = "acts",
        htmltools::tags$button(class = "btn-edit", title = tr("ann.edit"),
          onclick = sprintf("arxivcti.send('ann_edit', '%s')", el$element_id), "\u270e"),
        htmltools::tags$button(class = "btn-edit", title = tr("ann.delete"),
          onclick = sprintf("if (confirm('%s')) arxivcti.send('ann_delete', '%s')",
                            tr("ann.delete_confirm"), el$element_id), "\u00d7")))
  }
  sec <- function(kind, items, render) {
    htmltools::div(class = "ann-block",
      htmltools::h3(tr(paste0("ann.sec_", kind))),
      if (!length(items)) htmltools::div(class = "note-small", tr("ann.empty")) else lapply(items, render),
      htmltools::tags$button(class = "btn btn-outline-primary btn-sm mt-1",
        onclick = sprintf("arxivcti.send('ann_add', '%s')", kind), tr(paste0("ann.add_", kind))))
  }
  htmltools::tagList(
    sec("M", a$methods, function(m) item(m, ann_value_text(m$fields$name),
      paste(c(lab("method_type", m$fields$method_type$value %||% ""),
              if (length(m$techniques)) paste(unlist(m$techniques), collapse = ", ")
              else tr("ann.no_techniques")), collapse = " \u00b7 "))),
    sec("R", a$results, function(r) item(r, paste(ann_value_text(r$fields$metric),
      ann_value_text(r$fields$value), ann_value_text(r$fields$unit)),
      if (nzchar(r$method_id %||% "")) r$method_id else "")),
    sec("E", a$entities, function(e) item(e, ann_value_text(e$fields$normalized %||% e$fields$text),
      paste(lab("entity_type", e$type %||% ""), lab("role", e$fields$role$value %||% ""),
            sep = " \u00b7 "))))
}

# Редактор элемента ------------------------------------------------------------

ann_take_button <- function(target, label) {
  htmltools::tags$button(type = "button", class = "btn btn-link btn-sm ann-take",
                         `data-target` = target, label)
}

ann_quote_ui <- function(field, f) {
  ev <- f$evidence %||% list()
  locs <- lapply(ev, function(e) {
    if (isTRUE(e$found)) {
      htmltools::a(href = "#", class = "loc", onclick = sprintf("arxivcti.annGo(%d); return false;",
                   as.integer(e$position)), sprintf("P%d \u00b7 %s", as.integer(e$position), e$section))
    } else htmltools::span(class = "was", tr("ann.quote_missing"))
  })
  htmltools::div(class = "ann-quote",
    shiny::textAreaInput(paste0("ann_q_", field), NULL, ann_quotes_text(f), width = "100%", rows = 2,
                         placeholder = tr("ann.quote_placeholder")),
    htmltools::div(class = "ann-quote-bar", ann_take_button(paste0("ann_q_", field), tr("ann.take_quote")),
                   locs))
}

ann_field_ui <- function(field, f, profile, a) {
  v <- f$value
  id <- paste0("ann_f_", field)
  enum <- if (field %in% c("method_type", "validation_type", "role", "type")) field_choices(field) else NULL
  input <- if (!is.null(enum)) {
    shiny::selectInput(id, field_label(field), width = "100%", selected = v %||% "",
                       choices = c(stats::setNames("", "\u2014"), enum))
  } else if (field == "attacker_requirements") {
    x <- if (is.list(v)) v else list()
    htmltools::tagList(htmltools::tags$label(class = "control-label", field_label(field)),
      shiny::textAreaInput("ann_f_access", tr("app.att_access"), x$access %||% "", width = "100%", rows = 2),
      shiny::textAreaInput("ann_f_knowledge", tr("app.att_knowledge"), x$knowledge %||% "",
                           width = "100%", rows = 2),
      shiny::textAreaInput("ann_f_resources", tr("app.att_resources"), x$resources %||% "",
                           width = "100%", rows = 2))
  } else if (field == "intruder_level") {
    x <- if (is.list(v)) v else list()
    htmltools::div(class = "ann-row2",
      shiny::selectInput("ann_f_category", tr("app.intr_category"), selected = x$category %||% "",
                         choices = c(stats::setNames("", "\u2014"), enum_named("intruder", INTRUDER_CATEGORIES))),
      shiny::selectInput("ann_f_level", tr("app.intr_level"), selected = x$fstec_level %||% "",
                         choices = c(stats::setNames("", "\u2014"), enum_named("fstec_level", FSTEC_LEVELS))))
  } else if (field %in% LONG_FIELDS) {
    shiny::textAreaInput(id, field_label(field), v %||% "", width = "100%", rows = 3)
  } else {
    shiny::textInput(id, field_label(field), v %||% "", width = "100%")
  }
  htmltools::div(class = "ann-field",
    input,
    if (field %in% ANN_TAKE_VALUE) ann_take_button(id, tr("ann.take_value")),
    if (field %in% ANN_QUOTED) ann_quote_ui(field, f))
}

ann_editor_ui <- function(a, kind, id, profile, techniques) {
  key <- ann_kind_list(kind)
  el <- if (!is.null(id)) Find(function(x) identical(x$element_id, id), a[[key]]) else NULL
  fields <- el$fields %||% list()
  method_ids <- vapply(a$methods, function(m) m$element_id, "")
  method_names <- vapply(a$methods, function(m) paste(m$element_id, ann_value_text(m$fields$name)), "")
  extra <- switch(EXPR = kind,
    M = shiny::selectizeInput("ann_techniques", tr("ann.techniques"), multiple = TRUE, width = "100%",
          choices = techniques, selected = unlist(el$techniques),
          options = list(placeholder = tr("ann.techniques_hint"))),
    R = shiny::selectInput("ann_method_id", tr("ann.result_method"), width = "100%",
          selected = el$method_id %||% "",
          choices = c(stats::setNames("", "\u2014"), stats::setNames(method_ids, method_names))),
    E = shiny::selectizeInput("ann_method_ids", tr("ann.entity_methods"), multiple = TRUE,
          width = "100%", selected = unlist(el$method_ids),
          choices = stats::setNames(method_ids, method_names)))
  title <- if (is.null(id)) tr(paste0("ann.new_", kind)) else sprintf(tr("ann.edit_title"), id)
  htmltools::div(class = "ann-editor",
    htmltools::h3(title),
    if (kind == "E") htmltools::div(class = "note-small", tr("ann.entity_hint")),
    if (kind == "M") htmltools::div(class = "note-small", tr("ann.method_hint")),
    lapply(ANN_FIELDS[[kind]], function(f) ann_field_ui(f, fields[[f]] %||% list(), profile, a)),
    extra,
    htmltools::div(class = "ann-actions",
      shiny::actionButton("ann_apply", tr("ann.apply"), class = "btn-primary btn-sm"),
      shiny::actionButton("ann_cancel", tr("app.cancel"), class = "btn-outline-secondary btn-sm")))
}

# Значения и цитаты полей редактора.
ann_editor_values <- function(input, kind) {
  get <- function(id) trimws(paste(input[[id]] %||% "", collapse = " "))
  values <- list(); quotes <- list()
  for (f in ANN_FIELDS[[kind]]) {
    values[[f]] <- switch(f,
      attacker_requirements = list(access = get("ann_f_access"), knowledge = get("ann_f_knowledge"),
                                   resources = get("ann_f_resources")),
      intruder_level = {
        x <- list(category = get("ann_f_category"), fstec_level = get("ann_f_level"))
        if (all(!nzchar(unlist(x)))) "" else x
      },
      get(paste0("ann_f_", f)))
    quotes[[f]] <- input[[paste0("ann_q_", f)]] %||% ""
  }
  extra <- switch(EXPR = kind,
    M = list(techniques = as.character(unlist(input$ann_techniques))),
    R = list(method_id = get("ann_method_id")),
    E = list(method_ids = as.character(unlist(input$ann_method_ids))))
  list(values = values, quotes = quotes, extra = extra)
}

ann_list_ui <- function(d, annotator, mode) {
  d <- d[d$annotator == annotator, , drop = FALSE]
  d <- d[d$mode == mode, , drop = FALSE]
  if (!nrow(d)) return(htmltools::div(class = "q-empty mt-2", tr("ann.none_yet")))
  htmltools::div(class = "q-list mt-2",
    htmltools::div(class = "note-small", sprintf(tr("ann.list_title"), sum(d$finished), nrow(d),
                                                 round(sum(d$minutes[d$finished]), 1))),
    lapply(seq_len(nrow(d)), function(i) {
      htmltools::div(class = "q-item",
        htmltools::div(class = "t", arxiv_key(d$arxiv_id[i], d$version[i])),
        htmltools::div(class = "m", sprintf(tr("ann.list_item"),
          if (d$finished[i]) tr("ann.status_done") else tr("ann.status_open"), d$minutes[i],
          d$methods[i], d$results[i], d$entities[i])))
    }))
}

# Сервер вкладки ---------------------------------------------------------------

annotate_server <- function(input, output, session, cfg, prof) {
  ann <- shiny::reactiveVal(NULL)
  txt <- shiny::reactiveVal(NULL)
  editing <- shiny::reactiveVal(NULL)
  opened <- shiny::reactiveVal(0)
  rev <- shiny::reactiveVal(0)
  edit_el <- function(kind, id = NULL) editing(list(kind = kind, id = id, nonce = as.numeric(Sys.time())))
  bump <- function() rev(shiny::isolate(rev()) + 1)
  kb <- shiny::reactive(tryCatch(load_kb(cfg, embed = FALSE), error = function(e) NULL))
  techniques <- shiny::reactive({
    k <- kb()
    if (is.null(k)) return(character())
    t <- k$techniques
    stats::setNames(t$external_id, paste(t$external_id, t$name))
  })
  annotator <- shiny::reactive({
    a <- trimws(input$ann_annotator %||% "")
    if (nzchar(a)) a else "analyst"
  })

  texts <- shiny::reactive({
    rev()
    annotation_texts(cfg)
  })
  shiny::observe({
    d <- texts()
    shiny::req(nrow(d))
    keys <- arxiv_key(d$arxiv_id, d$version)
    lst <- annotation_list(cfg)
    lst <- lst[lst$mode == (input$ann_mode %||% "reference") & lst$annotator == annotator(), ,
               drop = FALSE]
    done <- keys %in% arxiv_key(lst$arxiv_id[lst$finished], lst$version[lst$finished])
    lbl <- paste0(if (length(done)) ifelse(done, "\u2713 ", ""), keys, " \u00b7 ",
                  truncate_chars(d$title, 70))
    cur <- shiny::isolate(input$ann_pub) %||% ""
    shiny::updateSelectInput(session, "ann_pub", choices = stats::setNames(keys, lbl),
                             selected = if (cur %in% keys) cur else keys[1])
  })
  output$ann_done_list <- shiny::renderUI({
    rev()
    ann_list_ui(annotation_list(cfg), annotator(), input$ann_mode %||% "reference")
  })

  # Сохранение: значения раздела «Публикация» берутся из полей, время продлевается.
  with_pub <- function(a) {
    rel <- input$ann_relevant
    if (!is.null(rel)) a$publication$relevant <- if (identical(rel, "yes")) TRUE
                                                 else if (identical(rel, "no")) FALSE else NA
    if (!is.null(input$ann_topic)) a$publication$topic <- input$ann_topic
    if (!is.null(input$ann_note)) a$publication$note <- trimws(input$ann_note)
    a
  }
  commit <- function(a, finish = FALSE) {
    a <- with_pub(a)
    a <- if (finish) annotation_finish(a) else annotation_touch(a)
    annotation_save(a, cfg)
    ann(a)
    bump()
    a
  }

  shiny::observeEvent(input$ann_prepare, {
    ids <- input$ann_ids %||% ""
    shiny::req(nzchar(trimws(ids)))
    res <- shiny::withProgress(message = tr("ann.preparing"), value = .3,
      tryCatch(annotation_prepare(ids, cfg), error = function(e) e))
    if (inherits(res, "error")) {
      shiny::showNotification(conditionMessage(res), type = "error", duration = 10)
      return()
    }
    bad <- res[res$status != "ok", , drop = FALSE]
    shiny::showNotification(sprintf(tr("ann.prepared"), sum(res$status == "ok"), nrow(res)),
                            type = if (nrow(bad)) "warning" else "message", duration = 8)
    for (i in seq_len(nrow(bad))) {
      shiny::showNotification(paste(bad$arxiv_id[i], bad$status[i]), type = "error", duration = 15)
    }
    shiny::updateTextAreaInput(session, "ann_ids", value = "")
    bump()
  })

  shiny::observeEvent(input$ann_open, {
    key <- input$ann_pub %||% ""
    shiny::req(nzchar(key))
    d <- texts()
    i <- match(key, arxiv_key(d$arxiv_id, d$version))
    shiny::req(!is.na(i))
    t <- annotation_text(cfg, d$arxiv_id[i], d$version[i])
    if (is.null(t)) return()
    mode <- input$ann_mode %||% "reference"
    a <- annotation_load(cfg, annotator(), mode, d$arxiv_id[i], d$version[i]) %||%
      annotation_new(t$pub, annotator(), mode, cfg)
    a$annotator <- annotator()
    a <- annotation_open(a)
    annotation_save(a, cfg)
    editing(NULL)
    txt(t)
    ann(a)
    opened(shiny::isolate(opened()) + 1)
    bump()
  })

  output$ann_main <- shiny::renderUI({
    t <- txt()
    if (is.null(t)) {
      return(htmltools::div(class = "welcome", shiny::markdown(tr("ann.welcome_md"))))
    }
    htmltools::div(class = "ann-grid",
      ann_text_ui(t$fragments, t$pub),
      htmltools::div(class = "ann-edit",
        shiny::uiOutput("ann_head"),
        shiny::uiOutput("ann_pub_block"),
        shiny::uiOutput("ann_editor"),
        shiny::uiOutput("ann_elements")))
  })
  output$ann_head <- shiny::renderUI({
    a <- ann()
    shiny::req(a)
    ann_head_ui(a)
  })
  # раздел «Публикация» не перерисовывается при каждом сохранении (не сбивается ввод)
  output$ann_pub_block <- shiny::renderUI({
    opened()
    a <- shiny::isolate(ann())
    shiny::req(a)
    ann_pub_ui(a, prof())
  })
  output$ann_elements <- shiny::renderUI({
    a <- ann()
    shiny::req(a, is.null(editing()))
    ann_elements_ui(a)
  })
  output$ann_editor <- shiny::renderUI({
    e <- editing()
    shiny::req(e)
    ann_editor_ui(shiny::isolate(ann()), e$kind, e$id, prof(), techniques())
  })

  shiny::observeEvent(input$ann_add, {
    shiny::req(ann())
    edit_el(input$ann_add)
  })
  shiny::observeEvent(input$ann_edit, {
    shiny::req(ann())
    edit_el(substr(input$ann_edit, 1, 1), input$ann_edit)
  })
  shiny::observeEvent(input$ann_cancel, editing(NULL))
  shiny::observeEvent(input$ann_delete, {
    a <- ann()
    shiny::req(a)
    commit(annotation_remove_element(a, input$ann_delete))
  })
  shiny::observeEvent(input$ann_apply, {
    a <- ann()
    e <- editing()
    shiny::req(a, e)
    v <- ann_editor_values(input, e$kind)
    r <- annotation_set_element(a, e$kind, v$values, v$quotes, txt()$index, e$id, v$extra, kb())
    if (length(r$problems)) {
      shiny::showNotification(paste(r$problems, collapse = " "), type = "error", duration = 10)
      return()
    }
    commit(r$annotation)
    if (length(r$missing)) {
      shiny::showNotification(sprintf(tr("ann.quotes_missing"), length(r$missing)),
                              type = "warning", duration = 10)
      edit_el(e$kind, r$element_id)   # редактор остаётся открытым: видно, какие цитаты не найдены
      return()
    }
    editing(NULL)
  })
  shiny::observeEvent(input$ann_save, {
    shiny::req(ann())
    commit(ann())
    shiny::showNotification(tr("ann.saved"), type = "message", duration = 3)
  })
  shiny::observeEvent(input$ann_pause, {
    shiny::req(ann())
    commit(ann())
    shiny::showModal(shiny::modalDialog(title = tr("ann.paused_title"), tr("ann.paused_text"),
      easyClose = FALSE, footer = shiny::actionButton("ann_resume", tr("ann.resume"),
                                                      class = "btn-primary")))
  })
  shiny::observeEvent(input$ann_resume, {
    shiny::removeModal()
    a <- ann()
    shiny::req(a)
    a <- annotation_open(a)
    annotation_save(a, cfg)
    ann(a)
  })
  shiny::observeEvent(input$ann_finish, {
    a <- ann()
    shiny::req(a)
    problems <- annotation_problems(with_pub(a))
    if (length(problems)) {
      shiny::showNotification(paste(problems, collapse = " "), type = "error", duration = 10)
      return()
    }
    editing(NULL)
    a <- commit(a, finish = TRUE)
    shiny::showNotification(sprintf(tr("ann.finished"), annotation_minutes(a)), type = "message",
                            duration = 8)
  })
  invisible(list(ann = ann, editing = editing))
}
