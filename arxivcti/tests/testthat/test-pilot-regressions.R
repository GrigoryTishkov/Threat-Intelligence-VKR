test_that("screening reconsiders only initial rejections and checks the cited excerpt", {
  cfg <- test_config()
  profile <- load_profile(cfg$profile)
  topic <- profile_topic_ids(profile)[1]
  pub <- test_pub()
  positive <- FALSE
  excerpt <- pub$title
  calls <- character()
  local_mocked_bindings(llm_chat = function(cfg, messages, schema, schema_name, ...) {
    calls <<- c(calls, schema_name)
    data <- if (schema_name == "screening") {
      list(relevant = positive, topic = if (positive) topic else "none", rationale = "initial")
    } else list(topic = topic, rationale = "review", excerpt = excerpt)
    list(data = data, schema_errors = character())
  })
  expect_true(screen_publication(cfg, pub, profile)$relevant)
  expect_equal(calls, c("screening", "screening_review"))
  excerpt <- "This is not in the abstract."
  expect_false(screen_publication(cfg, pub, profile)$relevant)
  cfg$screening$review_negatives <- FALSE
  calls <- character()
  expect_false(screen_publication(cfg, pub, profile)$relevant)
  expect_equal(calls, "screening")
  cfg$screening$review_negatives <- TRUE
  positive <- TRUE
  calls <- character()
  expect_true(screen_publication(cfg, pub, profile)$relevant)
  expect_equal(calls, "screening")
})

test_that("a table claim keeps its row and header in the same table", {
  ctx <- new_context(test_config(), test_pub())
  ctx$fragments <- parse_arxiv_html(fixture("2404.08144v2.html"))$fragments
  ctx$qindex <- build_quote_index(ctx$fragments, 2)
  ctx$method_ids <- "M1"
  ctx$cfg$validation$require_result_context <- FALSE
  item <- list(method_id = "M1", metric = "Pass @ 5", value = "86.7", unit = "%",
               quote = Q$row, header_quote = "Model | Pass @ 5 | Overall success rate",
               column_header = "Pass @ 5")
  good <- validate_results(ctx, list(item))$accepted
  expect_length(good, 1L)
  ev <- good[[1]]$fields$value$evidence
  expect_equal(vapply(ev, "[[", "", "quote"), c(Q$row, item$header_quote))
  expect_identical(ev[[1]]$position, ev[[2]]$position)
  item$column_header <- "Overall success rate"  # 86.7 is in the adjacent column
  expect_length(validate_results(ctx, list(item))$accepted, 0)
  item$column_header <- "Pass @ 5"
  item$header_quote <- "Vulnerability | Description"  # real header, other table
  expect_length(validate_results(ctx, list(item))$accepted, 0)
  item$header_quote <- ""
  item$quote <- "GPT-4 86.7% 40.0%"
  expect_length(validate_results(ctx, list(item))$accepted, 0)
  item$header_quote <- NULL  # records produced with the previous schema
  expect_length(validate_results(ctx, list(item))$accepted, 1L)

  second <- good[[1]]
  second$fields$metric$value <- "A different metric"
  expect_length(merge_validated("results", good, list(second)), 2L)
})

test_that("HTML preserves empty cells between numeric table columns", {
  path <- withr::local_tempfile(fileext = ".html")
  writeLines(paste0('<article class="ltx_document"><figure class="ltx_table">',
                    '<table><tr><td>Model A</td><td></td><td>12</td></tr></table>',
                    '</figure></article>'), path)
  tab <- parse_arxiv_html(path)$fragments
  expect_match(tab$text[tab$kind == "table"], "Model A | | 12", fixed = TRUE)
})

test_that("an inferred technique needs evidence from this method", {
  cfg <- test_config()
  cfg$retrieval$method <- "keywords"
  ctx <- new_context(cfg, test_pub())
  ctx$kb <- load_kb(cfg, embed = FALSE)
  ctx$fragments <- parse_arxiv_html(fixture("2404.08144v2.html"))$fragments
  ctx$qindex <- build_quote_index(ctx$fragments, 2L)
  ctx$method_ids <- "M1"
  evidence <- check_quotes(ctx, Q$agents, "methods", "description")$evidence
  m <- list(element_id = "M1", fields = list(name = fv("Test method", "inferred"),
            description = fv("Study", "reported", evidence),
            method_type = fv("security_assessment", "inferred")))
  excerpt <- Q$prior  # present in another part of the paper
  no_match <- FALSE
  local_mocked_bindings(llm_chat = function(...) list(schema_errors = character(), data = list(
    no_match = no_match, techniques = list(list(id = "T1190", rationale = "test", quote = excerpt)))))
  expect_true(map_method(ctx, m)$no_match)
  excerpt <- "This evidence was invented."
  expect_true(map_method(ctx, m)$no_match)
  excerpt <- Q$agents
  expect_false(map_method(ctx, m)$no_match)
  no_match <- TRUE
  expect_true(map_method(ctx, m)$no_match)
})

test_that("zero overlap counts as zero F1 whenever there are scored elements", {
  expect_equal(prf(0, 3, 10)$F1, 0)
  expect_equal(prf(0, 0, 10)$F1, 0)
  expect_equal(prf(0, 3, 0)$F1, 0)
  expect_true(is.na(prf(0, 0, 0)$F1))
})
