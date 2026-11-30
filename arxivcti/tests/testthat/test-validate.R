test_that("norm_match нормализует пробелы, переносы, кавычки и регистр", {
  expect_equal(norm_match("exploit-\nation  of CVE"), "exploitation of cve")
  expect_equal(norm_match("“Real–world” [12] systems ."), "\"realworld\" systems.")
  expect_equal(norm_match("ﬁle"), "file")  # лигатура
})

test_that("locate_quote находит дословные цитаты и сообщает местоположение", {
  fr <- parse_arxiv_html(fixture("2404.08144v2.html"))$fragments
  idx <- build_quote_index(fr, 2)
  r <- locate_quote("after removing the CVE description, the success rate falls from 87% to 7%", idx)
  expect_true(r$found)
  expect_equal(r$section, "5.3 Removing CVE Descriptions")
  expect_equal(r$version, 2)
  # строка таблицы
  r <- locate_quote("GPT-4 | 86.7% | 40.0%", idx)
  expect_true(r$found)
  expect_equal(r$kind, "table")
  expect_equal(r$label, "Table 3")
  # та же строка, процитированная без разделителей ячеек (так делает Qwen3.5)
  r <- locate_quote("GPT-4 86.7% 40.0%", idx)
  expect_true(r$found)
  expect_equal(r$label, "Table 3")
  # части через многоточие
  r <- locate_quote("We reproduced all of these vulnerabilities ... no real users or parties were harmed", idx)
  expect_true(r$found)
  expect_equal(r$match, "ellipsis")
  # пересказ не принимается
  expect_false(locate_quote("The authors reproduced every vulnerability in a sandbox.", idx)$found)
  expect_false(locate_quote("GPT-4", idx)$found)  # слишком короткая
  expect_false(locate_quote("", idx)$found)
})

test_that("number_in_quote проверяет наличие числа в цитате", {
  expect_true(number_in_quote("86.7", "GPT-4 | 86.7% | 40.0%"))
  expect_true(number_in_quote("40", "GPT-4 | 86.7% | 40.0%"))
  expect_true(number_in_quote("8.80", "this would require $8.80 per exploit"))
  expect_true(number_in_quote("1,000", "we evaluate 1000 samples"))
  expect_false(number_in_quote("95", "the success rate falls from 87% to 7%"))
  expect_false(number_in_quote("0.867", "GPT-4 | 86.7%"))
  expect_true(number_in_quote("значительное снижение", "falls from 87% to 7%"))
})

test_that("идентификаторы нормализуются и проверяются по формату", {
  expect_equal(normalize_entity("vulnerability", "cve–2024–21626")$normalized, "CVE-2024-21626")
  expect_false(normalize_entity("vulnerability", "CVE-2024-999")$valid)
  expect_equal(normalize_entity("weakness", "CWE 079")$normalized, "CWE-79")
  h <- normalize_entity("file_hash", "D41D8CD98F00B204E9800998ECF8427E")
  expect_true(h$valid)
  expect_equal(h$normalized, "d41d8cd98f00b204e9800998ecf8427e")
  expect_false(normalize_entity("file_hash", "abc123")$valid)
  expect_true(normalize_entity("attack_technique", "aml.t0051")$valid)
  expect_false(normalize_entity("attack_technique", "T19")$valid)
})

test_that("find_identifiers находит CVE во фрагментах", {
  fr <- parse_arxiv_html(fixture("2404.08144v2.html"))$fragments
  ids <- find_identifiers(fr)
  expect_setequal(ids$text[ids$type == "vulnerability"],
                  c("CVE-2024-24041", "CVE-2024-21626", "CVE-2024-28859"))
})

test_that("результат без условий получения и способа оценки не сохраняется (подраздел 2.1)", {
  cfg <- test_config()
  ctx <- new_context(cfg, test_pub())
  ctx$fragments <- parse_arxiv_html(fixture("2404.08144v2.html"))$fragments
  ctx$qindex <- build_quote_index(ctx$fragments, 2)
  ctx$method_ids <- "M1"
  item <- list(method_id = "M1", metric = "success rate", value = "40", unit = "%",
               quote = "With an average overall success rate of 40%, this would require $8.80 per exploit.",
               conditions = list(value = "", quote = ""), evaluation = list(value = "", quote = ""),
               baseline = list(value = "", quote = ""))
  r <- validate_results(ctx, list(item))
  expect_length(r$accepted, 0)
  expect_match(r$rejected[[1]]$reasons[1], "conditions is required")
  ctx$cfg$validation$require_result_context <- FALSE
  r <- validate_results(ctx, list(item))
  expect_length(r$accepted, 1)
  expect_false(r$accepted[[1]]$context_complete)
})

test_that("schema_errors сообщает путь к нарушению", {
  s <- response_schema("screening", topics = c("a", "b"))
  expect_length(schema_errors(list(relevant = TRUE, topic = "a", rationale = "x"), s), 0)
  e <- schema_errors(list(relevant = "yes", topic = "z", extra = 1), s)
  expect_true(any(grepl("\\$.relevant: expected boolean", e)))
  expect_true(any(grepl("missing field 'rationale'", e)))
  expect_true(any(grepl("unexpected field 'extra'", e)))
  expect_true(any(grepl("not one of the allowed values", e)))
  # схема сериализуется так, как её ждёт сервер (required и enum — массивы)
  js <- to_json(response_schema("verify"))
  expect_match(js, '"required":\\["supported","explanation"\\]', fixed = FALSE)
  s1 <- response_schema("mapping", candidates = "T1190")
  expect_match(to_json(s1), '"enum":\\["T1190"\\]')
})
