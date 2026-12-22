# =====================================================================
# export.R — выгрузка результата (запрос автора №7): суточное расчленение, события, доли по годам, параметры.
# Чистые функции без shiny: на вход результат vw_run / vw_compute и период, на выход data.frame или текст CSV.
# Выгружается тот расчёт, который на экране (параметры последнего «Пересчитать»).
# =====================================================================

VW_EXPORT_WHAT <- c(daily = "суточное расчленение", events = "события", years = "доли по годам", params = "параметры расчёта")
VW_EXPORT_FMT <- c(comma = "запятая, десятичная точка", excel = "для Excel: «;», десятичная запятая")
VW_GEN_RU <- c("Snowmelt Flood" = "половодье", "Rainfall Flood" = "дождевой паводок", "Winter Thaw (Early)" = "оттепель",
               "Winter Thaw (Late)" = "оттепель")

# Период выгрузки в пределах ряда; NULL, если пересечения нет
vw_export_range <- function(r, from, to) {
  from <- as.Date(from); to <- as.Date(to)
  if (is.na(from) || is.na(to)) return(NULL)
  if (to < from) { t <- from; from <- to; to <- t }
  rg <- range(r$daily$Date)
  from <- max(from, rg[1]); to <- min(to, rg[2])
  if (to < from) NULL else c(from, to)
}

# Суточное расчленение: компоненты SSF (их сумма равна Q), быстрый сток, вход снеговой модели; grwat — если есть
vw_export_daily <- function(r, from, to) {
  d <- r$daily[r$daily$Date >= from & r$daily$Date <= to, ]
  rd <- function(x, k = 4) round(x, k)
  out <- data.frame(Date = format(d$Date), Q = d$Q, Qbase = rd(d$Qbase), Quick = rd(d$Q - d$Qbase), Qspri = rd(d$Qspri),
                    Qrain = rd(d$Qrain), Qthaw = rd(d$Qthaw), Temp = rd(d$Temp, 2),
                    Psolid = rd(d$Psolid, 3), Pliquid = rd(d$Pliquid, 3), Melt = rd(d$Melt, 3), Hsnow = rd(d$Hsnow, 2),
                    stringsAsFactors = FALSE)
  if (!all(is.na(d[paste0("ref_", VW_REF4)])))
    for (k in VW_REF4) out[[paste0("grwat_", k)]] <- rd(d[[paste0("ref_", k)]])
  out
}

# События, пересекающие период (значимые события модели, все уровни вложенности)
vw_export_events <- function(r, from, to) {
  ev <- vw_events_in(r, from, to)
  if (is.null(ev) || !nrow(ev))
    return(data.frame(start = character(0), peak = character(0), end = character(0), genesis = character(0),
                      genesis_ru = character(0), component = character(0), stringsAsFactors = FALSE))
  ev <- ev[order(ev$start, -as.numeric(ev$end - ev$start)), ]
  dep <- vw_event_depth(ev)
  data.frame(start = format(ev$start), peak = format(ev$peak), end = format(ev$end), days = as.integer(ev$end - ev$start) + 1L,
             genesis = ev$genesis, genesis_ru = unname(VW_GEN_RU[ev$genesis]), component = ev$col,
             Qpeak = round(ev$Qpeak, 3), depth = dep, outer = ev$top, leaf = ev$leaf,
             sigma_min = round(ev$sigma_min, 3), sigma_max = round(ev$sigma_max, 3), lag_days = ev$lag, melt_share = round(ev$ms, 3),
             main_share = round(ifelse(is.na(ev$w_keep), 1, ev$w_keep), 3),
             second_component = ifelse(ev$alt %in% VW_FAST & !is.na(ev$w_keep) & ev$w_keep < 1, ev$alt, ""),
             rise_start = format(ev$rise),
             melt_rise_mm = round(ev$melt_rise, 2), rain_rise_mm = round(ev$rain_rise, 2), hydro_year = ev$wy,
             stringsAsFactors = FALSE)
}

# Доли по годам выбранного окна (cal / hyd / wm) внутри периода и строка «весь период».
# Год входит, если его окно пересекает период; окно обрезается периодом (столбец full = окно целиком в периоде).
vw_export_years <- function(r, mode, from, to) {
  rg <- range(r$daily$Date)
  y0 <- as.integer(format(from, "%Y")) - 1L; y1 <- as.integer(format(to, "%Y")) + 1L
  rows <- list()
  row1 <- function(label, w, full) {
    m <- vw_year_metrics(r, w); d <- vw_cut(r, w)
    x <- data.frame(year = label, from = format(w[1]), to = format(w[2]), full = full, days_q = sum(!is.na(d$Q)),
                    Q_mean = round(mean(d$Q, na.rm = TRUE), 4), stringsAsFactors = FALSE)
    for (k in VW_COMP) x[[paste0("share_", k)]] <- round(unname(m$ssf[k]), 5)
    for (k in VW_REF4) x[[paste0("grwat_share_", k)]] <- round(unname(m$ref[k]), 5)
    x$sum_abs_diff <- round(m$sum_abs, 5)
    x
  }
  for (y in y0:y1) {
    w <- vw_window(y, mode, r)
    wc <- c(max(w[1], from), min(w[2], to))
    if (wc[2] < wc[1] || wc[2] < rg[1] || wc[1] > rg[2]) next
    d <- vw_cut(r, wc)
    if (!any(!is.na(d$Q))) next
    rows[[length(rows) + 1]] <- row1(as.character(y), wc, w[1] >= from && w[2] <= to)
  }
  rows[[length(rows) + 1]] <- row1("период", c(from, to), TRUE)
  out <- do.call(rbind, rows)
  if (all(is.na(out$grwat_share_Qbase))) out <- out[!grepl("^grwat_|^sum_abs", names(out))]
  out
}

# Параметры расчёта на экране и сведения о выгрузке
vw_export_params <- function(r, river, river_name, mode, from, to) {
  p <- r$resolved %||% r$params
  keys <- vw_active_keys(p$base_method)               # без параметров чужих фильтров
  nm <- vapply(keys, function(k) {
    if (k %in% VW_TEXT_KEYS) return(sprintf("%s: %s", VW_CHOICES[[k]]$name, VW_CHOICES[[k]]$names[[p[[k]]]]))
    x <- VW_SLIDERS[[k]]
    paste0(x$name, if (!is.null(x$mult)) ", доля среднего расхода года" else if (nzchar(x$unit)) paste0(", ", x$unit),
           if (!is.null(x$zero)) paste0(" (0 - ", x$zero, ")"))
  }, "")
  val <- vapply(keys, function(k) format(p[[k]], digits = 15), "")
  info <- data.frame(parameter = c("river", "river_name", "period_from", "period_to", "year_window", "exported", "model_version"),
                     value = c(river, river_name, format(from), format(to), mode, format(Sys.time(), "%Y-%m-%d %H:%M"), p$.rules),
                     name_ru = c("ряд (идентификатор)", "ряд", "начало периода", "конец периода",
                                 "окно года (cal — календарный, hyd — гидрологический, wm — водохозяйственный)", "дата выгрузки", "версия модели (остальные параметры — константы этой версии)"),
                     stringsAsFactors = FALSE)
  rbind(info, data.frame(parameter = keys, value = val, name_ru = nm, stringsAsFactors = FALSE))
}

# Таблица -> текст CSV. comma: «,» и «.»; excel: «;» и «,». NA -> пусто. Перевод строки "\n".
# Кавычки — только у текста, где есть разделитель, кавычка или перевод строки (так файл проще читать любой программой).
vw_csv_text_df <- function(d, fmt = "comma") {
  sep <- if (identical(fmt, "excel")) ";" else ","; dec <- if (identical(fmt, "excel")) "," else "."
  need_q <- function(x) grepl(paste0("[", sep, "\"\n]"), x)
  qcol <- which(vapply(d, function(x) is.character(x) && any(need_q(x), na.rm = TRUE), TRUE))
  hd <- names(d); hd[need_q(hd)] <- paste0("\"", gsub("\"", "\"\"", hd[need_q(hd)]), "\"")
  con <- textConnection("out", "w", local = TRUE)
  utils::write.table(d, con, sep = sep, dec = dec, na = "", row.names = FALSE, col.names = FALSE,
                     quote = if (length(qcol)) unname(qcol) else FALSE, qmethod = "double", fileEncoding = "")
  close(con)
  paste0(paste(enc2utf8(c(paste(hd, collapse = sep), out)), collapse = "\n"), "\n")
}
vw_cap1 <- function(x) paste0(toupper(substring(x, 1, 1)), substring(x, 2))

# Имя файла: ssf_<ряд>_<с>_<по>_<что>.csv (только латиница, цифры, _ и -)
vw_export_name <- function(river, from, to, what) {
  rv <- gsub("[^A-Za-z0-9_-]+", "_", river); if (!nzchar(rv)) rv <- "river"
  sprintf("ssf_%s_%s_%s_%s.csv", rv, format(from, "%Y%m%d"), format(to, "%Y%m%d"), what)
}

# Всё вместе: что выгрузить -> list(name, text)
vw_export <- function(r, what, river, river_name, mode, from, to, fmt = "comma") {
  pr <- vw_export_range(r, from, to)
  if (is.null(pr)) stop("период не пересекается с рядом")
  d <- switch(what,
              daily = vw_export_daily(r, pr[1], pr[2]),
              events = vw_export_events(r, pr[1], pr[2]),
              years = vw_export_years(r, mode, pr[1], pr[2]),
              params = vw_export_params(r, river, river_name, mode, pr[1], pr[2]),
              stop("неизвестный вид выгрузки: ", what))
  list(name = vw_export_name(river, pr[1], pr[2], what), text = vw_csv_text_df(d, fmt), rows = nrow(d),
       from = pr[1], to = pr[2])
}
