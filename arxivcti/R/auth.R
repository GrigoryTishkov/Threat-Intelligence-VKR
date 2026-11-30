# Учётные записи интерфейса (требование Н6) ---------------------------------
#
# Если в конфигурации задан файл учётных записей (ui$users_file), интерфейс
# открывается только после входа: до входа сервер не передаёт в браузер ни
# записей, ни профиля. Пароль хранится как bcrypt-pbkdf со случайной солью;
# файл перечитывается при каждом входе, поэтому новые учётные записи
# действуют без перезапуска. Учётная запись становится автором исправлений,
# отметок «Запись проверена» и разметки.

AUTH_ROUNDS <- 64L
AUTH_MAX_FAILS <- 5L

users_file <- function(cfg) {
  f <- cfg$ui$users_file %||% ""
  if (nzchar(f)) f else NULL
}

#' Учётные записи интерфейса
#'
#' `user_set()` добавляет учётную запись или меняет пароль, `user_remove()`
#' удаляет её. Файл задаётся в конфигурации (`ui: users_file:`); пока он не
#' задан, интерфейс открывается без входа (одно рабочее место).
#'
#' @param file файл учётных записей (YAML).
#' @param login имя для входа (латиница, цифры, точка, дефис).
#' @param password пароль; `NULL` — запросить, не показывая на экране.
#' @param name имя для показа в интерфейсе.
#' @return `file` (невидимо).
#' @examples
#' \dontrun{
#' user_set("D:/R_projects/users.yml", "ivanov", name = "Иванов И. И.")
#' }
#' @export
user_set <- function(file, login, password = NULL, name = login) {
  if (!grepl("^[A-Za-z0-9._-]{2,40}$", login)) cli::cli_abort(tr("auth.bad_login"))
  if (is.null(password)) {
    rlang::check_installed("askpass")
    password <- askpass::askpass(sprintf(tr("auth.ask_password"), login))
  }
  if (is.null(password) || nchar(password) < 8) cli::cli_abort(tr("auth.short_password"))
  u <- users_read(file)
  u[[login]] <- list(name = enc2utf8(name), password = password_hash(password),
                     changed_at = now_utc())
  users_write(u, file)
  cli::cli_inform(sprintf(tr("auth.user_saved"), login, file))
  invisible(file)
}

#' @rdname user_set
#' @export
user_remove <- function(file, login) {
  u <- users_read(file)
  u[[login]] <- NULL
  users_write(u, file)
  invisible(file)
}

users_read <- function(file) {
  if (!file.exists(file)) return(list())
  y <- yaml::read_yaml(file) %||% list()
  y$users %||% list()
}

users_write <- function(u, file) {
  dir.create(dirname(file), recursive = TRUE, showWarnings = FALSE)
  tmp <- paste0(file, ".tmp")
  writeLines(enc2utf8(yaml::as.yaml(list(users = u))), tmp, useBytes = TRUE)
  file.rename(tmp, file)
}

password_hash <- function(password, salt = openssl::rand_bytes(16), rounds = AUTH_ROUNDS) {
  h <- openssl::bcrypt_pbkdf(enc2utf8(password), salt, rounds, 32L)
  paste("bcrypt_pbkdf", rounds, paste(as.character(salt), collapse = ""),
        paste(as.character(h), collapse = ""), sep = "$")
}

hex_raw <- function(x) as.raw(strtoi(substring(x, seq(1, nchar(x) - 1, 2), seq(2, nchar(x), 2)), 16L))

#' Проверка пароля
#'
#' @param users учётные записи (`users_read()`).
#' @param login,password введённые имя и пароль.
#' @return `TRUE`, если учётная запись есть и пароль верен.
#' @noRd
user_verify <- function(users, login, password) {
  u <- users[[login %||% ""]]
  stored <- u$password %||% ""
  parts <- strsplit(stored, "$", fixed = TRUE)[[1]]
  if (length(parts) != 4 || parts[1] != "bcrypt_pbkdf" || !nzchar(password %||% "")) {
    password_hash("dummy-password")   # одинаковое время ответа для неизвестных имён
    return(FALSE)
  }
  h <- password_hash(password, hex_raw(parts[3]), as.integer(parts[2]))
  identical(h, stored)
}

login_modal <- function(message = NULL) {
  shiny::modalDialog(title = tr("auth.title"), easyClose = FALSE, fade = FALSE, size = "s",
    shiny::textInput("login_user", tr("auth.login"), width = "100%"),
    shiny::passwordInput("login_password", tr("auth.password"), width = "100%"),
    if (!is.null(message)) htmltools::div(class = "text-danger small", message),
    htmltools::tags$script(htmltools::HTML(
      "setTimeout(function(){var u=document.getElementById('login_user'); if(u) u.focus();},300);
       $(document).off('keyup.login').on('keyup.login', '#login_password', function(e){
         if (e.key === 'Enter') $('#login_go').click(); });")),
    footer = shiny::actionButton("login_go", tr("auth.enter"), class = "btn-primary"))
}

# Вход: после проверки пароля вызывается on_login(login, name).
login_server <- function(input, output, session, file, on_login) {
  fails <- 0L
  done <- FALSE
  shiny::showModal(login_modal())
  shiny::observeEvent(input$login_go, {
    if (done) return()
    login <- trimws(input$login_user %||% "")
    users <- users_read(file)
    if (user_verify(users, login, input$login_password %||% "")) {
      done <<- TRUE
      shiny::removeModal()
      log_info(tr("auth.log_in"), login)
      on_login(login, users[[login]]$name %||% login)
    } else {
      fails <<- fails + 1L
      log_info(tr("auth.log_fail"), login)
      if (fails >= AUTH_MAX_FAILS) {
        session$close()
        return()
      }
      shiny::showModal(login_modal(tr("auth.wrong")))
    }
  })
}
