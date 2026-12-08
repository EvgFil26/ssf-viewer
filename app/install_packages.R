# =====================================================================
# install_packages.R — проверка и установка пакетов R, нужных просмотрщику SSF.
# Запуск: в R/RStudio — source("install_packages.R") из папки ssf_viewer,
#         в командной строке — Rscript install_packages.R
# Ставит с CRAN только недостающие (или слишком старые) пакеты и печатает итог.
# grwat для просмотрщика НЕ нужен: эталон grwat уже записан в столбцы ref_* файлов data/rivers/*.csv.
# =====================================================================

# Пакет -> минимальная версия. Проверено на R 4.5.1 с shiny 1.11.1, ggplot2 4.0.0, patchwork 1.3.2,
# htmltools 0.5.8.1, jsonlite 2.0.0, rlang 1.1.6, systemfonts 1.2.3, ragg 1.5.0; минимумы ниже — осторожная оценка
# (linewidth в ggplot2 появился в 3.4.0, rlang::hash — в rlang 1.0), на старых версиях запуск не проверялся.
SSF_DEPS <- c(shiny = "1.7.0",        # приложение
              ggplot2 = "3.4.0",      # графики
              patchwork = "1.1.0",    # сборка панелей
              htmltools = "0.5.2",    # разметка (ставится вместе с shiny)
              jsonlite = "1.7.0",     # настройки для браузера (ставится вместе с shiny)
              rlang = "1.0.0",        # rlang::hash — ключ кеша дерева
              systemfonts = "1.0.0",  # регистрация шрифта PT Sans из www/fonts
              ragg = "1.2.0")         # устройство рисования графиков (options(shiny.useragg = TRUE))
SSF_R_MIN <- "4.2.0"                  # UTF-8 в Windows (кириллица в путях и текстах) — с R 4.2

ssf_deps_status <- function(deps = SSF_DEPS) {
  ver <- vapply(names(deps), function(p) {
    v <- tryCatch(as.character(utils::packageVersion(p)), error = function(e) NA_character_)
    if (is.na(v)) NA_character_ else v
  }, "")
  ok <- !is.na(ver) & vapply(seq_along(deps), function(i)
    !is.na(ver[i]) && utils::compareVersion(ver[i], deps[[i]]) >= 0, TRUE)
  data.frame(package = names(deps), need = unname(deps), have = unname(ver), ok = unname(ok), stringsAsFactors = FALSE)
}

if (!isTRUE(getOption("ssf_viewer.deps_only"))) local({
  cat("Просмотрщик SSF: проверка пакетов R\n")
  cat(sprintf("R %s (%s)\n", getRversion(), R.version$platform))
  if (getRversion() < SSF_R_MIN)
    cat(sprintf("ВНИМАНИЕ: нужна версия R не ниже %s, у вас %s. Обновите R: https://cran.r-project.org/\n",
                SSF_R_MIN, getRversion()))
  st <- ssf_deps_status()
  todo <- st$package[!st$ok]
  if (length(todo)) {
    repos <- getOption("repos")
    if (is.null(repos) || !length(repos) || any(repos %in% c("@CRAN@", "")))
      options(repos = c(CRAN = "https://cloud.r-project.org"))
    cat("Будут установлены с CRAN:", paste(todo, collapse = ", "), "\n")
    res <- tryCatch({ utils::install.packages(todo); NULL }, error = function(e) conditionMessage(e))
    if (!is.null(res)) cat("Ошибка установки:", res, "\n")
    st <- ssf_deps_status()
  }
  cat("\nИтог:\n")
  for (i in seq_len(nrow(st)))
    cat(sprintf("  %-12s нужно >= %-8s есть %-10s %s\n", st$package[i], st$need[i],
                ifelse(is.na(st$have[i]), "—", st$have[i]), if (st$ok[i]) "OK" else "НЕТ"))
  if (all(st$ok)) {
    cat("\nВсе пакеты на месте. Запуск: run_viewer.bat (Windows, двойной щелчок) или Rscript run_viewer.R\n")
  } else {
    cat("\nНе удалось поставить:", paste(st$package[!st$ok], collapse = ", "), "\n",
        "Проверьте доступ к интернету и права на папку библиотеки (.libPaths()):\n  ",
        paste(.libPaths(), collapse = "\n   "), "\n", sep = "")
    if (!interactive()) quit(status = 1)
  }
})
