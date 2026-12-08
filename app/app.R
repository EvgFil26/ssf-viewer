# =====================================================================
# app.R — просмотрщик v2: расчленение «SSF + модель снеготаяния» против grwat, ползунки, пересчёт, пометки.
# Запуск в проекте (из корня): shiny::runApp("ssf_feature/viewer")
# Запуск автономного пакета: shiny::runApp("путь/к/ssf_viewer") или run_viewer.R / run_viewer.bat.
# Раскладка (проект или автономный пакет) определяется сама — см. vw_app_dir() / vw_paths() в R/core.R.
# Файлы R/*.R shiny подгружает сам; здесь — на случай source() вручную.
# Файл пометок: options(ssf_viewer.annotations = "...") до запуска (умолчание: в проекте ../review/annotations.csv,
# в пакете annotations/annotations.csv). Папка рек: options(ssf_viewer.rivers = "...").
# =====================================================================
library(shiny)

if (!exists("vw_make_server", mode = "function")) {
  .vw_dir <- if (file.exists("R/core.R")) "R" else "ssf_feature/viewer/R"
  for (f in list.files(.vw_dir, pattern = "\\.R$", full.names = TRUE)) source(f, encoding = "UTF-8", local = TRUE)
}
VW_WEBR <- identical(R.version$os, "emscripten")
if (!VW_WEBR) options(shiny.useragg = TRUE)
VW_CTX <- vw_context(vw_app_dir())
if (!VW_WEBR) vw_register_fonts(VW_CTX$paths$app) else try(vw_register_fonts(VW_CTX$paths$app), silent = TRUE)
shinyApp(ui = vw_ui(VW_CTX), server = vw_make_server(VW_CTX))
