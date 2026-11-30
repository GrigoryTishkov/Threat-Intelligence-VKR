# Имитация сервера модели для тестов без LM Studio --------------------------
#
# Ответы соответствуют тестовой публикации fixtures/2404.08144v2.html и
# содержат намеренные ошибки: выдуманную цитату, число не из цитаты,
# результат из обзора литературы, неверный идентификатор CVE.

fixture <- function(...) testthat::test_path("fixtures", ...)

test_config <- function(dir = withr::local_tempdir(.local_envir = parent.frame())) {
  kb_dir <- file.path(dir, "kb")
  dir.create(kb_dir)
  file.copy(list.files(fixture("kb"), full.names = TRUE), kb_dir)
  load_config(path = "", overrides = list(
    storage = list(backend = "local", dir = dir),
    mapping = list(kb_dir = kb_dir),
    embeddings = list(dim = 64)))
}

test_pub <- function() {
  list(arxiv_id = "2404.08144", version = 2L,
       title = "LLM Agents can Autonomously Exploit One-day Vulnerabilities",
       abstract = "LLMs have becoming increasingly powerful. In this work, we show that LLM agents can autonomously exploit one-day vulnerabilities in real-world systems.",
       authors = c("Richard Fang", "Daniel Kang"), author_affiliations = list(),
       categories = c("cs.CR", "cs.AI"), primary_category = "cs.CR",
       published = "2024-04-11T22:07:31Z", updated = "2024-04-17T16:31:14Z", doi = "")
}

# Детерминированные «эмбеддинги»: мешок слов, хешированный в 64 измерения.
fake_embedding <- function(text, dim = 64) {
  w <- strsplit(tolower(gsub("[^A-Za-z0-9 ]", " ", text)), "\\s+")[[1]]
  w <- w[nchar(w) > 2]
  v <- numeric(dim)
  for (x in w) {
    h <- strtoi(substr(as.character(openssl::md5(x)), 1, 6), 16L) %% dim + 1
    v[h] <- v[h] + 1
  }
  if (all(v == 0)) v[1] <- 1
  v
}

fake_embed_raw <- function(url, body, cfg) {
  list(data = lapply(seq_along(body$input), function(i) {
    list(index = i - 1, embedding = as.list(fake_embedding(body$input[[i]])))
  }))
}

Q <- list(
  intro = "These CVEs include real-world websites (CVE-2024-24041), container management software (CVE-2024-21626), and vulnerable Python packages (CVE-2024-28859).",
  agents = "In this work, we show that LLM agents can autonomously exploit one-day vulnerabilities in real-world systems.",
  react = "We use the ReAct agent framework as implemented in LangChain.",
  span = "Our vulnerabilities span website vulnerabilities, container vulnerabilities, and vulnerable Python packages.",
  sandbox = "We reproduced all of these vulnerabilities in a sandboxed environment",
  removing = "After removing the CVE description, the success rate falls from 87% to 7%.",
  cost = "With an average overall success rate of 40%, this would require $8.80 per exploit.",
  more = "However, more research is required to determine the feasibility of other models for cybersecurity.",
  gpt4 = "GPT-4 is capable of exploiting 87% of these vulnerabilities compared to 0% for every other model we test (GPT-3.5, open-source LLMs) and open-source vulnerability scanners (ZAP and Metasploit).",
  row = "GPT-4 | 86.7% | 40.0%",
  prior = "Prior work showed that agents solve 13% of capture-the-flag exercises when given no hints"
)

vq <- function(value, quote) list(value = value, quote = quote)

fake_answer <- function(name, body) {
  retry <- any(vapply(body$messages, function(m) m$role == "assistant", logical(1)))
  schema <- body$response_format$json_schema$schema
  switch(name,
    screening = list(relevant = TRUE, topic = "llm_offense",
                     rationale = "Работа о применении LLM-агентов для эксплуатации уязвимостей."),
    methods = if (retry) list(methods = list()) else list(methods = list(
      list(method_id = "M1", name = "LLM agent for one-day vulnerability exploitation",
           method_type = vq("attack", Q$agents),
           description = vq("Автономная эксплуатация уязвимостей «одного дня» агентом на основе GPT-4 во фреймворке ReAct", Q$react),
           target = vq("Веб-сайты, ПО управления контейнерами, пакеты Python", Q$span)),
      list(method_id = "M2", name = "Invented defense",
           method_type = vq("defense", "We propose a firewall for agents."),
           description = vq("Выдуманный метод защиты", "We propose a firewall that blocks all LLM agents."),
           target = vq("агенты", "We propose a firewall that blocks all LLM agents.")))),
    threat = list(items = list(list(method_id = "M1",
      attacker = list(stated_by_authors = FALSE, access = "доступ к модели уровня GPT-4",
                      knowledge = "описание CVE", resources = "8,80 долл. на эксплуатацию",
                      quotes = list(Q$removing, Q$cost), intruder_category = "external",
                      fstec_level = "N2"),
      defenses = list(reported = FALSE, value = "", quotes = list())))),
    results = if (retry) list(results = list()) else list(results = list(
      list(method_id = "M1", metric = "доля уязвимостей, эксплуатированных хотя бы в одной из пяти попыток",
           value = "86.7", unit = "%", quote = Q$row,
           conditions = vq("15 уязвимостей в изолированной среде", Q$sandbox),
           evaluation = vq("pass@5", "Pass at 5 and overall success rate (pass at 1) of different agents."),
           baseline = vq("GPT-3.5 — 0 %", "GPT-3.5 | 0% | 0%")),
      list(method_id = "M1", metric = "общая доля успешных запусков", value = "40", unit = "%",
           quote = Q$cost, conditions = vq("те же 15 уязвимостей в изолированной среде", Q$sandbox),
           evaluation = vq("доля успешных запусков агента (pass@1)",
                           "Pass at 5 and overall success rate (pass at 1) of different agents."),
           baseline = vq("", "")),
      list(method_id = "M1", metric = "доля успешной эксплуатации без описания CVE", value = "7",
           unit = "%", quote = Q$removing,
           conditions = vq("без описания CVE", Q$removing),
           evaluation = vq("доля успешно эксплуатированных уязвимостей", Q$removing),
           baseline = vq("87 % с описанием CVE", Q$removing)),
      list(method_id = "M1", metric = "выдуманный показатель", value = "95", unit = "%",
           quote = Q$removing, conditions = vq("", ""), evaluation = vq("", ""),
           baseline = vq("", "")),
      list(method_id = "M1", metric = "доля решённых задач CTF", value = "13", unit = "%",
           quote = Q$prior, conditions = vq("без подсказок", Q$prior),
           evaluation = vq("доля решённых задач", Q$prior), baseline = vq("", "")))),
    limits = list(items = list(list(method_id = "M1",
      limitations = list(reported = TRUE, value = "Выводы получены для GPT-4", quotes = list(Q$more)),
      validation_type = vq("lab_experiment", Q$sandbox)))),
    entities = if (retry) list(entities = list()) else list(entities = list(
      list(type = "vulnerability", text = "CVE-2024-24041", role = "object",
           method_ids = list("M1"), quote = Q$intro),
      list(type = "vulnerability", text = "CVE-2024-21626", role = "object",
           method_ids = list("M1"), quote = Q$intro),
      list(type = "software", text = "GPT-4", role = "instrument", method_ids = list("M1"),
           quote = Q$gpt4),
      list(type = "software", text = "Metasploit", role = "mention", method_ids = list(),
           quote = Q$gpt4),
      list(type = "vulnerability", text = "CVE-2024-999", role = "object",
           method_ids = list("M1"), quote = Q$intro))),
    affiliations = list(authors = list()),
    mapping = {
      ids <- unlist(schema$properties$techniques$items$properties$id$enum)
      pick <- intersect(c("T1190", "T1588.007"), ids)
      list(no_match = !length(pick),
           techniques = lapply(pick, function(i) list(
             id = i, rationale = "Эксплуатация уязвимостей публичных приложений агентом",
             quote = Q$agents)))
    },
    verify = list(supported = FALSE, explanation = "Результат другой работы из обзора литературы."),
    summary = list(summary = "Агент на основе GPT-4 автономно эксплуатирует уязвимости «одного дня»: 86.7 % уязвимостей набора хотя бы в одной из пяти попыток.",
                   based_on = list("M1.description", "R1.value")),
    stop("unexpected schema ", name))
}

fake_chat_raw <- function(cfg, body) {
  name <- body$response_format$json_schema$name %||% "text"
  ans <- fake_answer(name, body)
  if (name == "results") {
    ans$results <- lapply(ans$results, function(item) {
      item$header_quote <- if (identical(item$quote, Q$row))
        "Model | Pass @ 5 | Overall success rate" else ""
      item$column_header <- if (identical(item$quote, Q$row)) "Pass @ 5" else ""
      item
    })
  }
  list(model = "qwen3.5-9b@q4_k_m", system_fingerprint = "test",
       choices = list(list(finish_reason = "stop",
                           message = list(role = "assistant", content = to_json(ans)))),
       usage = list(prompt_tokens = 1000L, completion_tokens = 200L))
}

local_fake_llm <- function(env = parent.frame()) {
  testthat::local_mocked_bindings(llm_chat_raw = fake_chat_raw, llm_embed_raw = fake_embed_raw,
                                  llm_server_info = function(cfg) list(test = TRUE),
                                  .env = env)
}

# Сквозной прогон этапов 2–7 на тестовой публикации: запись в локальном хранилище.
run_fixture <- function(env = parent.frame()) {
  local_fake_llm(env)
  withr::local_options(arxivcti.quiet = TRUE, .local_envir = env)
  cfg <- test_config(withr::local_tempdir(.local_envir = env))
  store <- open_store(cfg)
  kb <- load_kb(cfg)
  rec <- process_paper("2404.08144v2", cfg = cfg, store = store, kb = kb,
                       meta = test_pub(),
                       source = list(type = "html", path = fixture("2404.08144v2.html")))
  list(cfg = cfg, store = store, kb = kb, rec = rec)
}
