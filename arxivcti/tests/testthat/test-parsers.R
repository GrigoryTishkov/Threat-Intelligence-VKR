test_that("HTML arXiv разбирается на разделы, абзацы и таблицы без списка литературы", {
  r <- parse_arxiv_html(fixture("2404.08144v2.html"))
  fr <- r$fragments
  expect_equal(fr$kind[1], "title")
  expect_true(all(c("abstract", "introduction", "related_work", "experiment", "conclusion") %in%
                    fr$section_type))
  expect_false(any(grepl("must not appear|banner|LaTeXML", fr$text)))
  expect_true(any(grepl("n=5", fr$text)))             # формула из alttext
  tab <- fr[fr$label == "Table 3", ]
  expect_equal(nrow(tab), 1)
  expect_match(tab$text, "GPT-4 | 86.7% | 40.0%", fixed = TRUE)
  expect_equal(fr$section[fr$kind == "footnote"], "Footnotes")
  expect_equal(nrow(r$authors), 2)
  expect_true(all(r$authors$affiliation == "University of Illinois Urbana-Champaign"))
  expect_equal(fr$position, seq_len(nrow(fr)))
})

test_that("TEI от GROBID разбирается с аффилиациями и без благодарностей и литературы", {
  r <- parse_tei(fixture("grobid.tei.xml"))
  fr <- r$fragments
  expect_true("threat_model" %in% fr$section_type)
  expect_true(any(fr$section_type == "appendix"))
  # заголовок абзаца без номера вложен в «6 Related Work»
  expect_equal(fr$section_type[grepl("Earlier tools", fr$text)], "related_work")
  expect_false(any(grepl("thank reviewers|Some reference", fr$text)))
  expect_match(fr$text[fr$kind == "table"], "runc | 90%", fixed = TRUE)
  expect_equal(r$authors$name, c("Alice Smith", "Bob Lee"))
  expect_equal(r$authors$affiliation[1], "Department of Computer Science, Example University")
})

test_that("текст PDF делится на разделы до списка литературы", {
  pages <- c("1 Introduction\n\nWe study exploit-\nation of web apps.\n\n2 Results\n\nIt works in 90% of cases.",
             "References\n\n[1] Some paper.")
  fr <- parse_plain_pages(pages)
  expect_equal(fr$section, c("1 Introduction", "2 Results"))
  expect_match(fr$text[1], "exploitation")
  expect_false(any(grepl("Some paper", fr$text)))
})

test_that("ответ arXiv API разбирается с версией, авторами и категориями", {
  m <- arxiv_parse_atom(paste(readLines(fixture("arxiv_atom.xml")), collapse = "\n"))
  expect_equal(m$arxiv_id, "2404.08144")
  expect_equal(m$version, 2L)
  expect_equal(m$title, "LLM Agents can Autonomously Exploit One-day Vulnerabilities")
  expect_equal(m$authors[[1]], c("Richard Fang", "Daniel Kang"))
  expect_equal(m$author_affiliations[[1]][["Daniel Kang"]], "UIUC")
  expect_equal(m$categories[[1]], c("cs.CR", "cs.AI"))
  expect_equal(m$primary_category, "cs.CR")
  expect_equal(m$doi, "10.0000/example.doi")
})

test_that("справочники ATT&CK и ATLAS разбираются, устаревшие техники исключаются", {
  a <- parse_attack_bundle(fixture("kb", "enterprise-attack.json"))
  expect_equal(a$version, "20.0")
  expect_true(all(c("T1190", "T1588.007", "T1611") %in% a$techniques$external_id))
  expect_false("T9999" %in% a$techniques$external_id)
  expect_equal(a$techniques$tactics[[which(a$techniques$external_id == "T1190")]], "initial-access")
  atl <- parse_atlas_yaml(fixture("kb", "ATLAS.yaml"))
  expect_equal(atl$kb_version[1], "2026.10")
  expect_setequal(atl$external_id, c("AML.T0051", "AML.T0054"))
  kb <- list(software = a$software, groups = a$groups, techniques = a$techniques)
  expect_equal(normalize_entity("threat_actor", "Fancy Bear", kb)$kb_ref, "G0007")
  expect_equal(normalize_entity("malware_family", "custom hdoor", kb)$normalized, "HDoor")
})

test_that("каталог CWE разбирается, устаревшие слабости исключаются", {
  cwe <- parse_cwe_xml(fixture("kb", "cwec.xml"))
  expect_equal(cwe$kb_version[1], "4.14")
  expect_setequal(cwe$external_id, c("CWE-79", "CWE-94", "CWE-20", "CWE-77"))
  expect_equal(cwe$usage[cwe$external_id == "CWE-20"], "Discouraged")
  expect_match(cwe$description[cwe$external_id == "CWE-79"], "neutralize")
  kb <- list(cwe = cwe)
  expect_true(normalize_entity("weakness", "CWE-079", kb)$valid)
  expect_false(normalize_entity("weakness", "CWE-1187", kb)$valid)  # устаревшая
  expect_false(normalize_entity("weakness", "CWE-9999", kb)$valid)  # нет в каталоге
  expect_true(normalize_entity("weakness", "CWE-9999")$valid)       # без каталога — только формат
})

test_that("хеш-сумма связывается с семейством ВПО из того же фрагмента", {
  ent <- function(id, type, pos) list(element_id = id, type = type, fields = list(
    text = list(evidence = list(list(position = pos)))))
  e <- list(ent("E1", "malware_family", 3), ent("E2", "malware_family", 7),
            ent("E3", "file_hash", 3), ent("E4", "file_hash", 7), ent("E5", "file_hash", 9))
  s <- link_samples(e)
  expect_equal(s$E1, "E3")
  expect_equal(s$E2, "E4")
  expect_false("E5" %in% unlist(s))          # неоднозначно — только object_refs отчёта
  s1 <- link_samples(list(ent("E1", "malware_family", 1), ent("E2", "file_hash", 5)))
  expect_equal(s1$E1, "E2")                  # единственное семейство в записи
})

test_that("раздел классифицируется по заголовку", {
  expect_equal(classify_section("2 Related Work"), "related_work")
  expect_equal(classify_section("3.1 Threat Model"), "threat_model")
  expect_equal(classify_section("6 Limitations"), "limitations")
  expect_equal(classify_section("5 Evaluation"), "experiment")
})
