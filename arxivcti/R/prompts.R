# Инструкции для модели (подраздел 2.2) ---------------------------------------
#
# Тексты инструкций хранятся в inst/prompts/*.md; их версия задаётся в
# конфигурации (versions$prompts), а хеш-сумма всех файлов попадает в
# условия обработки.

PROMPT_FILES <- c("system", "screening", "screening_review", "screening_rubric",
                  "screening_structured", "screening_structured_review", "screening_topic", "screening_scope",
                  "methods", "threat", "results",
                  "limits", "entities", "affiliations", "mapping", "verify",
                  "summary", "retry")

prompt_template <- function(name) {
  paste(readLines(pkg_file("prompts", paste0(name, ".md")), warn = FALSE,
                  encoding = "UTF-8"), collapse = "\n")
}

prompts_sha256 <- function() {
  sha256_text(vapply(PROMPT_FILES, prompt_template, ""))
}

build_messages <- function(cfg, name, vars) {
  vars$language <- lang_name(cfg)
  list(
    list(role = "system",
         content = render_template(prompt_template("system"),
                                   list(language = vars$language))),
    list(role = "user", content = render_template(prompt_template(name), vars))
  )
}
