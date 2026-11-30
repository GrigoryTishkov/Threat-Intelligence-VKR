# Тексты интерфейса и сообщения (inst/i18n/ru.yml) --------------------------
#
# Код пакета содержит только символы ASCII (требование переносимости R CMD
# check); подписи полей, тексты интерфейса и сообщения хранятся в YAML.

.i18n <- new.env(parent = emptyenv())

i18n_data <- function() {
  if (is.null(.i18n$ru)) .i18n$ru <- yaml::read_yaml(pkg_file("i18n", "ru.yml"))
  .i18n$ru
}

# Текст по ключу вида "record.topic"; при отсутствии — сам ключ.
tr <- function(key) {
  x <- i18n_data()
  for (k in strsplit(key, ".", fixed = TRUE)[[1]]) x <- x[[k]]
  if (is.null(x)) key else x
}

tr_map <- function(name) unlist(i18n_data()[[name]])

# Подпись значения перечисления (например, тип метода); иначе само значение.
lab <- function(map, key) {
  if (is.null(key) || length(key) != 1 || is.na(key)) return("")
  m <- tr_map(map)
  if (key %in% names(m)) m[[key]] else as.character(key)
}
