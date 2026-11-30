test_that("structured screening checks evidence and leaves uncertain decisions for attention", {
  cfg <- test_config()
  cfg$screening$structured <- TRUE
  profile <- load_profile(cfg$profile)
  pub <- test_pub()
  topic <- profile_topic_ids(profile)[1]
  good <- list(security_contribution = "assessment", target_system = "LLM agents",
               applicability = "direct", ai_role = "target", topic = topic,
               exclusion = "", contribution_quote = pub$title, target_quote = pub$title,
               decision = "include", rationale = "The publication studies an enabled topic.")
  answers <- list(good)
  calls <- character()
  local_mocked_bindings(llm_chat = function(cfg, messages, schema, schema_name, ...) {
    expect_false(grepl("{{language}}", messages[[2L]]$content, fixed = TRUE))
    calls <<- c(calls, schema_name)
    data <- answers[[length(calls)]]
    list(data = data, schema_errors = schema_errors(data, schema))
  })
  expect_true(screen_publication(cfg, pub, profile)$relevant)
  expect_identical(calls, "screening_structured")

  invalid <- good
  invalid$target_quote <- "This target was invented."
  answers <- list(invalid, good)
  calls <- character()
  result <- screen_publication(cfg, pub, profile)
  expect_true(result$relevant)
  expect_identical(names(result$assessment), c("screening_structured", "screening_structured_review"))

  answers <- list(invalid, invalid)
  calls <- character()
  ctx <- new_context(cfg, pub, store = open_store(cfg), profile = profile)
  stage_screen(ctx)
  expect_true(is.na(ctx$screening$relevant))
  expect_true(ctx$screening$schema_ok)
  log <- store_select(ctx$store, "processing_log")
  audit <- jsonlite::fromJSON(log$conditions[log$state == "needs_attention"], simplifyVector = FALSE)
  expect_identical(audit$screening_assessment$screening_structured$target_quote, invalid$target_quote)
  stored <- store_select(ctx$store, "publications")
  expect_true(startsWith(stored$screening_rationale, SCREENING_PENDING))
  expect_true(is.na(screening_decision(stored)))
  skip_screening(ctx$store, pub, new_id())
  expect_true(is.na(screening_decision(store_select(ctx$store, "publications"))))

  excluded <- good
  excluded$applicability <- "out_of_scope"
  excluded$decision <- "exclude"
  answers <- list(excluded, excluded)
  calls <- character()
  expect_false(screen_publication(cfg, pub, profile)$relevant)

  cfg$screening$structured_scope <- "after_rejection"
  positive <- list(relevant = TRUE, topic = topic, rationale = "Initial")
  answers <- list(positive)
  calls <- character()
  expect_true(screen_publication(cfg, pub, profile)$relevant)
  expect_identical(calls, "screening")

  answers <- list(list(relevant = FALSE, topic = "none", rationale = "Initial rejection"),
                  list(topic = "none", excerpt = "", rationale = "Review rejection"), good)
  calls <- character()
  expect_true(screen_publication(cfg, pub, profile)$relevant)
  expect_identical(calls, c("screening", "screening_review", "screening_structured"))

  cfg$screening$structured_scope <- "topic_then_scope"
  rejects <- answers[1:2]
  candidate <- list(topic = topic, excerpt = pub$title, rationale = "Subject matches")
  scope <- list(profile_asset = as.character(profile$systems[[1]]), target_quote = pub$title,
                rationale = "A shared component", applicability = "direct")
  answers <- c(rejects, list(candidate, scope))
  calls <- character()
  expect_true(screen_publication(cfg, pub, profile)$relevant)
  expect_identical(calls, c("screening", "screening_review", "screening_topic", "screening_scope"))
  cfg$screening$review_additions <- TRUE
  calls <- character()
  pending <- screen_publication(cfg, pub, profile)
  expect_true(is.na(pending$relevant))
  expect_identical(pending$assessment$proposed_topic, topic)
  cfg$screening$review_additions <- FALSE
  scope$applicability <- "unclear"
  answers <- c(rejects, list(candidate, scope))
  calls <- character()
  expect_true(is.na(screen_publication(cfg, pub, profile)$relevant))
  candidate$topic <- "none"
  answers <- c(rejects, list(candidate))
  calls <- character()
  expect_false(screen_publication(cfg, pub, profile)$relevant)
  expect_identical(tail(calls, 1), "screening_topic")
})
