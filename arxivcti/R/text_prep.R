# Этап 3. Подготовка текста (требование Ф3, подраздел 2.3) --------------------
#
# Текст делится на разделы и абзацы с позициями, к которым привязываются
# подтверждающие фрагменты; список литературы исключается. В первую очередь
# используется HTML-версия arXiv (LaTeXML сохраняет разделы, абзацы и
# таблицы), при её отсутствии PDF разбирается GROBID (TEI XML), для PDF без
# текстового слоя применяется распознавание Tesseract.

# Тип раздела по заголовку: используется при отборе фрагментов для групп
# полей и для выявления результатов, взятых из обзора литературы.
SECTION_PATTERNS <- list(
  abstract = "^abstract$",
  related_work = "related work|prior work|previous work|literature|state of the art|state-of-the-art",
  background = "background|preliminar",
  threat_model = "threat model|adversary model|attacker model|attack model|adversarial model|security model|assumption|attacker capabilit|adversary capabilit",
  limitations = "limitation|threats to validity",
  defense = "defen[cs]e|countermeasure|mitigat|protection",
  experiment = "experiment|evaluation|setup|benchmark|dataset|case stud|measurement|implementation",
  results = "result|finding|ablation|performance|analysis",
  discussion = "discussion|lessons",
  conclusion = "conclusion|concluding|summary|future work",
  ethics = "ethic|disclosure|broader impact",
  introduction = "introduction|motivation",
  method = "method|approach|design|overview|framework|system|architecture|attack|technique|pipeline|proposed|our "
)

classify_section <- function(title) {
  t <- tolower(gsub("^[A-Z]?[0-9.\\s]+", "", title, perl = TRUE))
  t <- gsub("^appendix\\s*[a-z0-9.]*\\s*", "", t)
  for (nm in names(SECTION_PATTERNS)) {
    if (grepl(SECTION_PATTERNS[[nm]], t, perl = TRUE)) return(nm)
  }
  "other"
}

# Накопитель фрагментов с отслеживанием текущего раздела.
frag_builder <- function() {
  env <- new.env(parent = emptyenv())
  env$rows <- list()
  env$stack <- list()  # list(level, title, type)
  env$section <- function() {
    if (!length(env$stack)) return(list(title = "", type = "other"))
    top <- env$stack[[length(env$stack)]]
    list(title = top$title, type = top$type)
  }
  env$heading <- function(title, level, default_type = NULL) {
    while (length(env$stack) && env$stack[[length(env$stack)]]$level >= level) {
      env$stack[[length(env$stack)]] <- NULL
    }
    type <- classify_section(title)
    if (type == "other") {
      type <- if (length(env$stack)) env$stack[[length(env$stack)]]$type else default_type %||% "other"
    }
    env$stack[[length(env$stack) + 1]] <- list(level = level, title = title, type = type)
  }
  env$add <- function(text, kind = "paragraph", label = "", section = NULL, type = NULL) {
    # в таблицах сохраняются границы строк, в остальном тексте пробелы сжимаются
    text <- if (kind %in% c("table", "code")) {
      l <- squish(strsplit(text, "\n")[[1]])
      paste(l[nzchar(l)], collapse = "\n")
    } else squish(text)
    if (!nzchar(text)) return(invisible())
    s <- env$section()
    env$rows[[length(env$rows) + 1]] <- list(
      section = section %||% s$title, section_type = type %||% s$type,
      kind = kind, label = label, text = text)
  }
  env
}

# Деление длинных абзацев по предложениям и расстановка позиций.
finalize_fragments <- function(b, max_chars = 1800) {
  rows <- list()
  for (r in b$rows) {
    parts <- if (nchar(r$text) > max_chars && !r$kind %in% c("table", "code")) {
      split_by_sentences(r$text, max_chars)
    } else r$text
    for (p in parts) {
      r2 <- r
      r2$text <- p
      rows[[length(rows) + 1]] <- r2
    }
  }
  if (!length(rows)) {
    return(data.frame(position = integer(), section = character(),
                      section_type = character(), kind = character(),
                      label = character(), text = character(),
                      char_start = integer(), stringsAsFactors = FALSE))
  }
  df <- data.frame(
    position = seq_along(rows),
    section = vapply(rows, `[[`, "", "section"),
    section_type = vapply(rows, `[[`, "", "section_type"),
    kind = vapply(rows, `[[`, "", "kind"),
    label = vapply(rows, `[[`, "", "label"),
    text = vapply(rows, `[[`, "", "text"),
    stringsAsFactors = FALSE)
  df$char_start <- as.integer(c(0, cumsum(nchar(df$text) + 2))[seq_len(nrow(df))])
  df
}

split_by_sentences <- function(text, max_chars) {
  s <- stringi::stri_split_boundaries(text, type = "sentence")[[1]]
  out <- character()
  cur <- ""
  for (x in s) {
    if (nchar(cur) + nchar(x) > max_chars && nzchar(cur)) {
      out <- c(out, cur)
      cur <- x
    } else cur <- paste0(cur, x)
  }
  c(out, cur)[nzchar(trimws(c(out, cur)))]
}

has_class <- function(cls) {
  sprintf("contains(concat(' ', normalize-space(@class), ' '), ' %s ')", cls)
}

#' Разбор HTML-версии публикации arXiv (LaTeXML)
#'
#' @param path путь к HTML-файлу.
#' @param max_chars предельная длина фрагмента.
#' @return список: `fragments` (data.frame) и `authors` (data.frame `name`,
#'   `affiliation`).
#' @export
parse_arxiv_html <- function(path, max_chars = 1800) {
  doc <- xml2::read_html(path, encoding = "UTF-8")
  art <- xml2::xml_find_first(doc, sprintf("//article[%s]", has_class("ltx_document")))
  if (inherits(art, "xml_missing")) art <- xml2::xml_find_first(doc, "//body")
  drop <- c("ltx_bibliography", "ltx_acknowledgements", "ltx_ERROR", "ltx_note_mark",
            "ltx_page_footer", "ltx_page_header")
  for (cls in drop) {
    xml2::xml_remove(xml2::xml_find_all(art, sprintf(".//*[%s]", has_class(cls))))
  }
  xml2::xml_remove(xml2::xml_find_all(art, ".//script | .//style | .//nav"))
  # формулы — исходной записью LaTeX из атрибута alttext
  for (m in xml2::xml_find_all(art, ".//math")) {
    xml2::xml_add_sibling(m, "span", xml2::xml_attr(m, "alttext") %||% "")
    xml2::xml_remove(m)
  }
  for (br in xml2::xml_find_all(art, ".//br")) {
    xml2::xml_add_sibling(br, "span", "\n")
    xml2::xml_remove(br)
  }
  authors <- html_authors(art)
  xml2::xml_remove(xml2::xml_find_all(art, sprintf(".//*[%s]", has_class("ltx_authors"))))
  # сноски — отдельными фрагментами в конце документа
  notes <- xml2::xml_find_all(art, sprintf(".//*[%s and %s]", has_class("ltx_note"),
                                           has_class("ltx_role_footnote")))
  note_text <- vapply(notes, function(n) {
    c <- xml2::xml_find_first(n, sprintf(".//*[%s]", has_class("ltx_note_content")))
    xml2::xml_text(if (inherits(c, "xml_missing")) n else c)
  }, "")
  xml2::xml_remove(notes)

  title_classes <- c(ltx_title_document = 0, ltx_title_abstract = 1,
                     ltx_title_section = 1, ltx_title_appendix = 1,
                     ltx_title_subsection = 2, ltx_title_subsubsection = 3,
                     ltx_title_paragraph = 4)
  heads <- paste(sprintf("self::*[%s]", has_class(names(title_classes))), collapse = " or ")
  xp <- paste(
    sprintf(".//*[%s]", heads),
    sprintf(".//p[%s and not(ancestor::figure)]", has_class("ltx_p")),
    sprintf(".//figure[%s]", has_class("ltx_table")),
    sprintf(".//figure[%s and not(ancestor::figure)]/figcaption", has_class("ltx_figure")),
    # Code, display equations and list items are not necessarily wrapped in p.
    sprintf(".//*[%s and not(ancestor::p) and not(ancestor::figure[%s])]",
            has_class("ltx_listing"), has_class("ltx_table")),
    sprintf(".//*[(%s or %s) and not(ancestor::p) and not(ancestor::figure) and not(.//p) and not(.//*[%s])]",
            has_class("ltx_item"), has_class("ltx_inline-item"), has_class("ltx_item")),
    sprintf(".//*[(%s or %s) and not(ancestor::p) and not(ancestor::figure) and not(ancestor::*[%s])]",
            has_class("ltx_equation"), has_class("ltx_equationgroup"), has_class("ltx_equationgroup")),
    sep = " | ")
  b <- frag_builder()
  for (n in xml2::xml_find_all(art, xp)) {
    cls <- strsplit(xml2::xml_attr(n, "class") %||% "", "\\s+")[[1]]
    tcls <- intersect(cls, names(title_classes))
    if (length(tcls)) {
      title <- squish(xml2::xml_text(n))
      level <- title_classes[[tcls[1]]]
      if (tcls[1] == "ltx_title_document") {
        b$add(title, kind = "title", section = "Title", type = "title")
      } else if (tcls[1] == "ltx_title_abstract") {
        b$heading("Abstract", 1)
      } else {
        b$heading(title, level, default_type = if (tcls[1] == "ltx_title_appendix") "appendix")
      }
    } else if ("ltx_listing" %in% cls) {
      lines <- xml2::xml_find_all(n, sprintf(".//*[%s]", has_class("ltx_listingline")))
      value <- if (length(lines)) paste(xml2::xml_text(lines), collapse = "\n") else xml2::xml_text(n)
      b$add(value, kind = "code")
    } else if (any(c("ltx_item", "ltx_inline-item") %in% cls)) {
      b$add(xml2::xml_text(n), kind = "list_item")
    } else if (any(c("ltx_equation", "ltx_equationgroup") %in% cls)) {
      b$add(xml2::xml_text(n), kind = "equation")
    } else if (xml2::xml_name(n) == "figure") {
      cap <- squish(xml2::xml_text(xml2::xml_find_first(n, ".//figcaption")))
      cap[is.na(cap)] <- ""
      rows <- vapply(xml2::xml_find_all(n, ".//tr"), function(tr) {
        cells <- squish(xml2::xml_text(xml2::xml_find_all(tr, "./td | ./th")))
        paste(cells, collapse = " | ")
      }, "")
      b$add(paste(c(cap, rows[nzchar(rows)]), collapse = "\n"), kind = "table",
            label = caption_label(cap, "Table"))
    } else if (xml2::xml_name(n) == "figcaption") {
      cap <- xml2::xml_text(n)
      b$add(cap, kind = "caption", label = caption_label(cap, "Figure"))
    } else {
      b$add(xml2::xml_text(n))
    }
  }
  for (t in note_text) b$add(t, kind = "footnote", section = "Footnotes", type = "other")
  list(fragments = finalize_fragments(b, max_chars), authors = authors)
}

caption_label <- function(cap, default) {
  m <- regmatches(cap, regexpr("^(Table|TABLE|Figure|FIGURE|Fig\\.)\\s*[0-9A-Z]+(\\.[0-9]+)*", cap))
  if (length(m)) m else ""
}

html_authors <- function(art) {
  creators <- xml2::xml_find_all(art, sprintf(".//*[%s and %s]", has_class("ltx_creator"),
                                              has_class("ltx_role_author")))
  rows <- lapply(creators, function(cr) {
    pn <- xml2::xml_find_first(cr, sprintf(".//*[%s]", has_class("ltx_personname")))
    lines <- if (inherits(pn, "xml_missing")) character() else
      trimws(strsplit(xml2::xml_text(pn), "\n")[[1]])
    lines <- squish(lines[nzchar(lines)])
    if (!length(lines)) return(NULL)
    aff_nodes <- xml2::xml_find_all(cr, sprintf(".//*[%s]", has_class("ltx_role_affiliation")))
    affs <- if (length(aff_nodes)) {
      squish(unlist(strsplit(xml2::xml_text(aff_nodes), "\n")))
    } else lines[-1]
    affs <- affs[nzchar(affs) & !grepl("@|^https?://|^\\{", affs)]
    name <- gsub("[0-9*\u2020\u2021,]+$", "", lines[1])
    data.frame(name = squish(name), affiliation = if (length(affs)) affs else NA_character_,
               stringsAsFactors = FALSE)
  })
  rows <- compact(rows)
  if (!length(rows)) return(data.frame(name = character(), affiliation = character()))
  do.call(rbind, rows)
}

#' Разбор TEI XML, полученного от GROBID
#'
#' @param path путь к TEI-файлу.
#' @param max_chars предельная длина фрагмента.
#' @export
parse_tei <- function(path, max_chars = 1800) {
  doc <- xml2::read_xml(path)
  ns <- c(t = "http://www.tei-c.org/ns/1.0")
  f1 <- function(node, xp) {
    n <- xml2::xml_find_first(node, xp, ns)
    if (inherits(n, "xml_missing")) "" else squish(xml2::xml_text(n))
  }
  b <- frag_builder()
  title <- f1(doc, "//t:teiHeader//t:titleStmt/t:title")
  if (nzchar(title)) b$add(title, kind = "title", section = "Title", type = "title")
  b$heading("Abstract", 1)
  for (p in xml2::xml_find_all(doc, "//t:profileDesc/t:abstract//t:p", ns)) b$add(xml2::xml_text(p))
  # Заголовок без номера (обычно заголовок абзаца, например «Cybersecurity.»
  # внутри «7 Related Work») вложен в последний нумерованный раздел и
  # наследует его тип; без нумерованных разделов — раздел первого уровня.
  num_level <- NULL
  walk_div <- function(div, default_type = NULL) {
    head <- xml2::xml_find_first(div, "./t:head", ns)
    if (!inherits(head, "xml_missing")) {
      n <- xml2::xml_attr(head, "n")
      ttl <- squish(paste(if (!is.na(n)) n, xml2::xml_text(head)))
      level <- if (!is.na(n)) {
        num_level <<- length(strsplit(n, ".", fixed = TRUE)[[1]])
      } else if (!is.null(num_level)) num_level + 1 else 1
      b$heading(ttl, level, default_type = default_type)
    }
    for (ch in xml2::xml_find_all(div, "./t:p | ./t:formula | ./t:list | ./t:div", ns)) {
      if (xml2::xml_name(ch) == "div") walk_div(ch, default_type) else b$add(xml2::xml_text(ch))
    }
  }
  for (d in xml2::xml_find_all(doc, "//t:text/t:body/t:div", ns)) walk_div(d)
  for (fig in xml2::xml_find_all(doc, "//t:text/t:body//t:figure", ns)) {
    is_table <- identical(xml2::xml_attr(fig, "type"), "table")
    cap <- squish(paste(f1(fig, "./t:head"), f1(fig, "./t:label"), f1(fig, "./t:figDesc")))
    rows <- vapply(xml2::xml_find_all(fig, ".//t:row", ns), function(r) {
      paste(squish(xml2::xml_text(xml2::xml_find_all(r, "./t:cell", ns))), collapse = " | ")
    }, "")
    b$add(paste(c(cap, rows), collapse = "\n"), kind = if (is_table) "table" else "caption",
          label = caption_label(cap, if (is_table) "Table" else "Figure"),
          section = "Figures and tables", type = if (is_table) "results" else "other")
  }
  num_level <- NULL
  for (d in xml2::xml_find_all(doc, "//t:text/t:back/t:div[@type='annex']/t:div", ns)) {
    walk_div(d, default_type = "appendix")
  }
  authors <- lapply(xml2::xml_find_all(doc, "//t:sourceDesc//t:analytic/t:author", ns), function(a) {
    nm <- squish(paste(xml2::xml_text(xml2::xml_find_all(a, ".//t:forename", ns)), collapse = " "))
    nm <- squish(paste(nm, f1(a, ".//t:surname")))
    affs <- vapply(xml2::xml_find_all(a, "./t:affiliation", ns), function(af) {
      org <- xml2::xml_text(xml2::xml_find_all(af, "./t:orgName", ns))
      if (length(org)) paste(squish(org), collapse = ", ") else f1(af, ".//t:note[@type='raw_affiliation']")
    }, "")
    if (!nzchar(nm)) return(NULL)
    data.frame(name = nm, affiliation = if (length(affs)) affs else NA_character_,
               stringsAsFactors = FALSE)
  })
  authors <- compact(authors)
  list(fragments = finalize_fragments(b, max_chars),
       authors = if (length(authors)) do.call(rbind, authors) else
         data.frame(name = character(), affiliation = character()))
}

#' Разбор текста PDF без GROBID (текстовый слой или распознанный текст)
#'
#' @param pages символьный вектор: текст страниц.
#' @param max_chars предельная длина фрагмента.
#' @export
parse_plain_pages <- function(pages, max_chars = 1800) {
  b <- frag_builder()
  stop_all <- FALSE
  for (i in seq_along(pages)) {
    if (stop_all) break
    txt <- gsub("-\n\\s*([a-z])", "\\1", pages[[i]])  # переносы в конце строк
    paras <- strsplit(txt, "\n\\s*\n")[[1]]
    for (p in paras) {
      line <- squish(p)
      if (grepl("^(references|bibliography)$", tolower(line))) { stop_all <- TRUE; break }
      if (grepl("^([0-9]+(\\.[0-9]+)*|[IVX]+\\.?)\\s+[A-Z][^.]{2,70}$", line)) {
        lvl <- length(strsplit(sub("\\s.*$", "", line), ".", fixed = TRUE)[[1]])
        b$heading(line, lvl)
      } else if (tolower(line) == "abstract") {
        b$heading("Abstract", 1)
      } else {
        b$add(gsub("\n", " ", p), label = paste0("p. ", i))
      }
    }
  }
  finalize_fragments(b, max_chars)
}

# Загрузка исходного файла: HTML, при его отсутствии PDF.
download_source <- function(cfg, pub) {
  dir <- file.path(cfg$storage$dir, "files")
  dir.create(dir, recursive = TRUE, showWarnings = FALSE)
  key <- arxiv_key(pub$arxiv_id, pub$version)
  base <- file.path(dir, gsub("/", "_", key))
  if (file.exists(paste0(base, ".html"))) return(list(type = "html", path = paste0(base, ".html")))
  if (file.exists(paste0(base, ".pdf"))) return(list(type = "pdf", path = paste0(base, ".pdf")))
  r <- arxiv_get(cfg, paste0(cfg$arxiv$html_url, key))
  if (r$status == 200) {
    body <- httr2::resp_body_string(r$resp)
    if (grepl("ltx_document", body, fixed = TRUE)) {
      writeLines(body, paste0(base, ".html"), useBytes = TRUE)
      return(list(type = "html", path = paste0(base, ".html")))
    }
  }
  r <- arxiv_get(cfg, paste0(cfg$arxiv$pdf_url, key))
  if (r$status != 200) cli::cli_abort(tr("msg.download_failed"))
  writeBin(httr2::resp_body_raw(r$resp), paste0(base, ".pdf"))
  list(type = "pdf", path = paste0(base, ".pdf"))
}

grobid_version <- function(cfg) {
  tryCatch(httr2::request(paste0(cfg$grobid$url, "/api/version")) |>
             httr2::req_timeout(10) |> httr2::req_perform() |>
             httr2::resp_body_string(), error = function(e) "")
}

grobid_fulltext <- function(cfg, pdf_path) {
  out <- sub("\\.pdf$", ".tei.xml", pdf_path)
  if (file.exists(out)) return(out)
  resp <- httr2::request(paste0(cfg$grobid$url, "/api/processFulltextDocument")) |>
    httr2::req_body_multipart(input = curl::form_file(pdf_path),
                              consolidateHeader = "0", consolidateCitations = "0",
                              includeRawAffiliations = "1") |>
    httr2::req_timeout(cfg$grobid$timeout_sec %||% 180) |>
    httr2::req_perform()
  writeLines(httr2::resp_body_string(resp), out, useBytes = TRUE)
  out
}

pdf_has_text <- function(cfg, pdf_path) {
  rlang::check_installed("pdftools")
  pages <- pdftools::pdf_text(pdf_path)
  chars <- nchar(gsub("\\s", "", paste(pages, collapse = "")))
  list(ok = chars / max(length(pages), 1) >= (cfg$ocr$min_chars_per_page %||% 200),
       pages = pages)
}

ocr_pdf <- function(cfg, pdf_path) {
  rlang::check_installed(c("pdftools", "tesseract"))
  # шаблон имени: pdf_convert подставляет номер страницы и формат
  pngs <- pdftools::pdf_convert(pdf_path, dpi = cfg$ocr$dpi %||% 300,
                                filenames = file.path(tempdir(), sprintf(
                                  "ocr_%s_%%d.%%s", gsub("%", "%%", basename(pdf_path), fixed = TRUE))),
                                verbose = FALSE)
  on.exit(unlink(pngs))
  eng <- tesseract::tesseract(cfg$ocr$lang %||% "eng")
  vapply(pngs, function(p) tesseract::ocr(p, engine = eng), "")
}

#' Подготовка текста публикации (этап 3)
#'
#' Загружает HTML-версию (или PDF), разбирает её на фрагменты с позициями,
#' извлекает авторов и аффилиации и возвращает сведения об источнике текста
#' и средстве разбора — они входят в условия обработки.
#'
#' @param cfg конфигурация.
#' @param pub публикация.
#' @param source необязательный готовый источник `list(type, path)`.
#' @export
prepare_text <- function(cfg, pub, source = NULL) {
  src <- source %||% download_source(cfg, pub)
  max_chars <- cfg$retrieval$fragment_max_chars %||% 1800
  info <- list(type = src$type, path = src$path, sha256 = sha256_file(src$path))
  if (src$type == "html") {
    parsed <- parse_arxiv_html(src$path, max_chars)
    info$parser <- "arxiv-html (LaTeXML) + xml2"
    info$parser_version <- as.character(utils::packageVersion("xml2"))
  } else {
    no_authors <- data.frame(name = character(), affiliation = character())
    chk <- if (requireNamespace("pdftools", quietly = TRUE)) {
      pdf_has_text(cfg, src$path)
    } else list(ok = TRUE, pages = NULL)
    gv <- if (chk$ok) grobid_version(cfg) else ""
    if (!chk$ok) {
      # нет текстового слоя — распознавание текста
      parsed <- list(fragments = parse_plain_pages(ocr_pdf(cfg, src$path), max_chars),
                     authors = no_authors)
      info$parser <- "tesseract OCR"
      info$parser_version <- tesseract::tesseract_info()$version
    } else if (nzchar(gv)) {
      parsed <- parse_tei(grobid_fulltext(cfg, src$path), max_chars)
      info$parser <- "GROBID"
      info$parser_version <- gv
    } else if (!is.null(chk$pages)) {
      parsed <- list(fragments = parse_plain_pages(chk$pages, max_chars),
                     authors = no_authors)
      info$parser <- "pdftools (GROBID unavailable)"
      info$parser_version <- as.character(utils::packageVersion("pdftools"))
    } else {
      cli::cli_abort(tr("msg.no_grobid"))
    }
  }
  fr <- parsed$fragments
  if (!nrow(fr)) cli::cli_abort(tr("msg.empty_text"))
  # аннотация из метаданных — всегда первым фрагментом раздела Abstract
  if (!any(fr$section_type == "abstract") && nzchar(pub$abstract %||% "")) {
    fr <- rbind(data.frame(position = 0L, section = "Abstract", section_type = "abstract",
                           kind = "paragraph", label = "metadata", text = pub$abstract,
                           char_start = 0L, stringsAsFactors = FALSE), fr)
    fr$position <- seq_len(nrow(fr))
    fr$char_start <- as.integer(c(0, cumsum(nchar(fr$text) + 2))[seq_len(nrow(fr))])
  }
  list(fragments = fr, authors = parsed$authors, source = info)
}
