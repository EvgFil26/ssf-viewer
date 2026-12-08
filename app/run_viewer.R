# =====================================================================
# run_viewer.R — запуск просмотрщика SSF из автономной папки ssf_viewer.
#   Rscript run_viewer.R                  — открыть в браузере
#   Rscript run_viewer.R --no-browser     — не открывать браузер (адрес печатается в консоли)
#   Rscript run_viewer.R --port=8765      — фиксированный порт
# То же через переменные окружения: SSF_VIEWER_NO_BROWSER=1, SSF_VIEWER_PORT=8765.
# В R/RStudio: source("run_viewer.R") из папки ssf_viewer.
# Остановить: закрыть окно консоли или нажать Ctrl+C (в RStudio — кнопка Stop).
# =====================================================================
local({
  # папка этого файла: Rscript --file=…, source() или текущая папка
  a <- commandArgs(trailingOnly = FALSE)
  f <- sub("^--file=", "", a[startsWith(a, "--file=")])
  if (!length(f)) f <- tryCatch(sys.frame(1)$ofile, error = function(e) NULL)
  dir <- if (length(f) && !is.null(f) && nzchar(f[1])) dirname(f[1]) else getwd()
  dir <- normalizePath(dir, winslash = "/", mustWork = TRUE)
  if (!file.exists(file.path(dir, "app.R"))) stop("рядом с run_viewer.R нет app.R: ", dir, call. = FALSE)

  fail <- function(...) {
    cat("\nОШИБКА: ", ..., "\n", sep = "")
    if (interactive()) stop("запуск прерван", call. = FALSE) else quit(status = 1)
  }
  if (getRversion() < "4.1.0") fail(sprintf("нужна версия R не ниже 4.1 (рекомендуется 4.2 и новее), у вас %s", getRversion()))

  # проверка пакетов (список — в install_packages.R)
  e <- new.env()
  op <- options(ssf_viewer.deps_only = TRUE)
  sys.source(file.path(dir, "install_packages.R"), envir = e, keep.source = FALSE)
  options(op)
  st <- e$ssf_deps_status()
  if (!all(st$ok)) {
    miss <- ifelse(is.na(st$have), sprintf("%s (не установлен)", st$package),
                    sprintf("%s (нужно >= %s, установлен %s)", st$package, st$need, st$have))[!st$ok]
    fail("не хватает пакетов R:\n  ", paste(miss, collapse = "\n  "),
         "\nЗапустите один раз install_packages.R (Rscript install_packages.R или source() в R), затем снова run_viewer.")
  }
  if (getRversion() < e$SSF_R_MIN)
    cat(sprintf("Внимание: R %s старше рекомендуемой %s — возможны ошибки с кириллицей.\n", getRversion(), e$SSF_R_MIN))

  args <- commandArgs(trailingOnly = TRUE)
  no_browser <- "--no-browser" %in% args || Sys.getenv("SSF_VIEWER_NO_BROWSER") %in% c("1", "true", "TRUE", "yes")
  port <- sub("^--port=", "", args[startsWith(args, "--port=")])
  if (!length(port) && nzchar(Sys.getenv("SSF_VIEWER_PORT"))) port <- Sys.getenv("SSF_VIEWER_PORT")
  port <- if (length(port)) suppressWarnings(as.integer(port[1])) else NULL
  if (length(port) && is.na(port)) fail("порт должен быть числом")

  cat("Просмотрщик SSF: ", dir, "\n", sep = "")
  cat("Первый расчёт реки занимает несколько секунд. Остановить — закрыть окно или Ctrl+C.\n")
  shiny::runApp(dir, launch.browser = !no_browser, port = port, host = "127.0.0.1")
})
