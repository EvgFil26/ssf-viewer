# =====================================================================
# upload.R — свои данные пользователя (запрос автора №7): разбор CSV / TXT с расходами и метео.
# Варианты: один файл (дата, Q, температура, осадки) или два файла (расходы; метео), сводятся по дате.
# Чистые функции без shiny; ошибки — понятным текстом (stop(call. = FALSE)).
# =====================================================================

VW_UP_MAX_MB <- 30
# Допустимые имена столбцов (без учёта регистра, пробелов, точек и подчёркиваний)
VW_UP_NAMES <- list(
  Date  = c("date", "дата", "datetime", "time", "день"),
  Year  = c("year", "год", "yy", "yyyy"),
  Month = c("month", "месяц", "mon", "mm"),
  Day   = c("day", "число", "dd", "dom"),
  Q     = c("q", "qin", "discharge", "flow", "runoff", "расход", "qm3s", "расходводы"),
  Temp  = c("temp", "t", "tair", "tmean", "ta", "temperature", "температура", "tavg", "tср"),
  Prec  = c("prec", "p", "pr", "precip", "precipitation", "prcp", "осадки", "rain"))

.vw_up_key <- function(x) tolower(gsub("[[:space:]._\"'()°,]+", "", x))

# Разделитель по первым строкам: «;», табуляция или «,»
.vw_up_sep <- function(lines) {
  l <- lines[nzchar(trimws(lines))][seq_len(min(5, sum(nzchar(trimws(lines)))))]
  cnt <- function(ch) min(lengths(regmatches(l, gregexpr(ch, l, fixed = TRUE))))
  n <- c(";" = cnt(";"), "\t" = cnt("\t"), "," = cnt(","))
  if (n[[";"]] > 0) return(";")
  if (n[["\t"]] > 0) return("\t")
  if (n[[","]] > 0) return(",")
  " "                                                   # столбцы через пробелы
}

# Чтение таблицы: кодировка UTF-8 (с BOM или без) или Windows-1251; числа с точкой или запятой
vw_up_read_table <- function(path, label = basename(path)) {
  if (!file.exists(path)) stop("файл ", label, " не найден", call. = FALSE)
  if (file.size(path) > VW_UP_MAX_MB * 1024^2) stop(sprintf("файл %s больше %d МБ", label, VW_UP_MAX_MB), call. = FALSE)
  raw <- readBin(path, "raw", file.size(path))
  if (length(raw) >= 3 && identical(raw[1:3], as.raw(c(0xEF, 0xBB, 0xBF)))) raw <- raw[-(1:3)]
  txt <- rawToChar(raw)
  if (!validUTF8(txt)) txt <- iconv(txt, "CP1251", "UTF-8")
  Encoding(txt) <- "UTF-8"
  lines <- strsplit(gsub("\r\n?", "\n", txt), "\n", fixed = TRUE)[[1]]
  lines <- lines[nzchar(trimws(lines))]
  if (length(lines) < 2) stop("в файле ", label, " меньше двух строк", call. = FALSE)
  sep <- .vw_up_sep(lines)
  # без строки заголовка: первое поле первой строки — дата или число
  f1 <- trimws(gsub("\"", "", strsplit(lines[1], if (sep == " ") "[[:space:]]+" else sep, fixed = sep != " ")[[1]][1]))
  hdr <- !grepl("^[0-9+-]", f1)
  d <- tryCatch(utils::read.table(text = lines, sep = if (sep == " ") "" else sep, header = hdr, quote = "\"'",
                                  stringsAsFactors = FALSE, check.names = FALSE, colClasses = "character",
                                  na.strings = c("", "NA", "NaN", "-", "—", "-999", "-9999", "-99.9"),
                                  strip.white = TRUE, comment.char = "", fill = TRUE),
                error = function(e) stop("не удалось прочитать ", label, ": ", conditionMessage(e), call. = FALSE))
  names(d) <- trimws(gsub("^\"|\"$", "", names(d)))
  d
}

# Сопоставление столбцов с ролями (Date / Year+Month+Day / Q / Temp / Prec); ref_* — как есть
.vw_up_roles <- function(nm) {
  k <- .vw_up_key(nm)
  vapply(names(VW_UP_NAMES), function(role) { i <- which(k %in% VW_UP_NAMES[[role]]); if (length(i)) nm[i[1]] else NA_character_ }, "")
}

.vw_up_num <- function(x, what, label) {
  x <- trimws(as.character(x)); x[x == ""] <- NA
  v <- suppressWarnings(as.numeric(gsub(",", ".", gsub("[[:space:]]", "", x), fixed = TRUE)))
  bad <- is.na(v) & !is.na(x)
  if (any(bad)) stop(sprintf("в файле %s столбец «%s» не числовой: например, «%s» (строка %d)", label, what,
                             x[which(bad)[1]], which(bad)[1] + 1L), call. = FALSE)
  v
}

.vw_up_dates <- function(d, roles, label) {
  if (!is.na(roles[["Date"]])) {
    x <- trimws(as.character(d[[roles[["Date"]]]])); x <- sub("[ T].*$", "", x)
    fm <- c("%Y-%m-%d", "%d.%m.%Y", "%Y/%m/%d", "%d/%m/%Y", "%Y.%m.%d", "%d-%m-%Y")
    pd <- lapply(fm, function(f) as.Date(x, format = f))
    rate <- vapply(pd, function(dt) mean(!is.na(dt)), 0)
    dt <- pd[[which.max(rate)]]; bad <- which(is.na(dt))
    if (!length(bad)) return(dt)
    if (max(rate) > 0.5)
      stop(sprintf("в файле %s не разобрана дата «%s» (строка %d); формат ГГГГ-ММ-ДД или ДД.ММ.ГГГГ",
                   label, x[bad[1]] %||% "", bad[1] + 1L), call. = FALSE)
    stop(sprintf("в файле %s не разобраны даты (например, «%s»): нужен формат ГГГГ-ММ-ДД или ДД.ММ.ГГГГ", label,
                 x[bad[1]] %||% ""), call. = FALSE)
  }
  if (all(!is.na(roles[c("Year", "Month", "Day")]))) {
    y <- .vw_up_num(d[[roles[["Year"]]]], roles[["Year"]], label); m <- .vw_up_num(d[[roles[["Month"]]]], roles[["Month"]], label)
    dd <- .vw_up_num(d[[roles[["Day"]]]], roles[["Day"]], label)
    dt <- as.Date(sprintf("%04d-%02d-%02d", as.integer(y), as.integer(m), as.integer(dd)), format = "%Y-%m-%d")
    if (anyNA(dt)) stop(sprintf("в файле %s неверная дата в строке %d", label, which(is.na(dt))[1] + 1L), call. = FALSE)
    return(dt)
  }
  stop("в файле ", label, " нет столбца с датой: нужен Date (ГГГГ-ММ-ДД или ДД.ММ.ГГГГ) или Year, Month, Day", call. = FALSE)
}

# Один файл -> data.frame Date + найденные из Q, Temp, Prec (+ ref_*). need — какие столбцы обязательны.
vw_up_parse <- function(path, label = basename(path), need = c("Q", "Temp", "Prec")) {
  d <- vw_up_read_table(path, label)
  roles <- .vw_up_roles(names(d))
  # без узнаваемых имён (или без заголовка): по порядку столбцов — Date, Q, Temp, Prec (как в grwat);
  # в файле метео из трёх столбцов — Date, Temp, Prec; в файле расходов из двух — Date, Q
  if (all(is.na(roles[c("Date", "Year", "Q", "Temp", "Prec")]))) {
    pos <- if (ncol(d) == 4) c("Date", "Q", "Temp", "Prec") else if (ncol(d) == length(need) + 1) c("Date", need) else NULL
    if (!is.null(pos)) roles[pos] <- names(d)
  }
  dt <- .vw_up_dates(d, roles, label)
  miss <- need[is.na(roles[need])]
  if (length(miss))
    stop(sprintf("в файле %s нет столбцов: %s. Найдены: %s. Назовите столбцы Date, Q, Temp, Prec (или дата, расход, температура, осадки)",
                 label, paste(miss, collapse = ", "), paste(names(d), collapse = ", ")), call. = FALSE)
  out <- data.frame(Date = dt)
  for (k in c("Q", "Temp", "Prec")) if (!is.na(roles[[k]])) out[[k]] <- .vw_up_num(d[[roles[[k]]]], roles[[k]], label)
  for (k in paste0("ref_", VW_REF4)) if (k %in% names(d)) out[[k]] <- .vw_up_num(d[[k]], k, label)
  # повторы дат
  if (anyDuplicated(out$Date)) {
    i <- which(duplicated(out$Date))[1]
    stop(sprintf("в файле %s дата %s повторяется (строка %d)", label, format(out$Date[i]), i + 1L), call. = FALSE)
  }
  out[order(out$Date), , drop = FALSE]
}

# Данные пользователя: один файл (all) или два (q и meteo). Возвращает list(df, info) или ошибку.
vw_up_load <- function(all = NULL, q = NULL, meteo = NULL, labels = list()) {
  lab <- function(k, p) labels[[k]] %||% basename(p)
  if (!is.null(all)) {
    df <- vw_up_parse(all, lab("all", all), need = "Q")
    if (is.null(df$Temp)) {                  # без температуры модель не считает; осадки — по желанию
      if (is.null(meteo)) stop("в файле нет температуры: добавьте столбцы Temp и Prec или загрузите метео отдельным файлом",
                               call. = FALSE)
      q <- all; all <- NULL
    }
  }
  if (is.null(all) || !is.null(q)) {
    if (is.null(q)) stop("выберите файл с расходами", call. = FALSE)
    if (is.null(meteo)) stop("выберите файл с метео (температура и осадки)", call. = FALSE)
    dq <- vw_up_parse(q, lab("q", q), need = "Q")
    dm <- vw_up_parse(meteo, lab("meteo", meteo), need = c("Temp", "Prec"))
    rg <- range(c(dq$Date, dm$Date))
    full <- data.frame(Date = seq(rg[1], rg[2], by = "day"))
    iq <- match(full$Date, dq$Date); im <- match(full$Date, dm$Date)
    df <- data.frame(Date = full$Date, Q = dq$Q[iq], Temp = dm$Temp[im], Prec = dm$Prec[im])
    for (k in paste0("ref_", VW_REF4)) if (!is.null(dq[[k]])) df[[k]] <- dq[[k]][iq]
    # обрезка: от первого до последнего дня, где есть расход
    qd <- which(!is.na(df$Q)); df <- df[min(qd):max(qd), , drop = FALSE]
  }
  vw_up_check(df)
}

# Проверка и сводка. Ошибка — если модель не сможет считать; предупреждения — в info$warn.
vw_up_check <- function(df) {
  if (!nrow(df) || all(is.na(df$Q))) stop("в данных нет ни одного значения расхода", call. = FALSE)
  if (is.null(df$Temp) || all(is.na(df$Temp))) stop("в данных нет ни одного значения температуры", call. = FALSE)
  if (is.null(df$Prec)) df$Prec <- NA_real_
  if (any(df$Q < 0, na.rm = TRUE)) stop(sprintf("отрицательный расход %s (%s)", format(min(df$Q, na.rm = TRUE)),
                                                format(df$Date[which(df$Q < 0)[1]])), call. = FALSE)
  if (any(df$Prec < 0, na.rm = TRUE)) stop(sprintf("отрицательные осадки (%s)", format(df$Date[which(df$Prec < 0)[1]])), call. = FALSE)
  # сплошной суточный ряд
  full <- seq(min(df$Date), max(df$Date), by = "day")
  if (length(full) != nrow(df)) {
    i <- match(full, df$Date); d2 <- data.frame(Date = full)
    for (k in setdiff(names(df), "Date")) d2[[k]] <- df[[k]][i]
    df <- d2
  }
  n <- nrow(df); pct <- function(x) round(100 * mean(is.na(x)), 1)
  warn <- character(0)
  nq <- sum(!is.na(df$Q))
  if (nq < 365) warn <- c(warn, sprintf("расходов меньше года (%d сут); расчёт идёт по кускам ряда не короче 90 сут", nq))
  if (pct(df$Temp) > 0) warn <- c(warn, sprintf("пропуски температуры %.1f %% — заполняются интерполяцией", pct(df$Temp)))
  if (all(is.na(df$Prec))) warn <- c(warn, "осадков нет — дождевые паводки не определяются, они уйдут в «смешанное или спад»")
  else if (pct(df$Prec) > 0) warn <- c(warn, sprintf("пропуски осадков %.1f %% — считаются нулём", pct(df$Prec)))
  tmax <- max(abs(df$Temp), na.rm = TRUE)
  if (tmax > 60) warn <- c(warn, sprintf("температура по модулю до %.0f — проверьте, что она в °C", tmax))
  for (k in paste0("ref_", VW_REF4)) if (is.null(df[[k]])) df[[k]] <- NA_real_
  info <- list(from = min(df$Date), to = max(df$Date), days = n, q_days = nq, miss_q = pct(df$Q), miss_t = pct(df$Temp),
               miss_p = pct(df$Prec), has_ref = !all(is.na(df$ref_Qbase)), warn = warn)
  list(df = df, info = info)
}

# Идентификатор загруженного ряда: u_<хеш данных> (те же данные — тот же ключ кеша; as.numeric — даты из seq()
# хранятся целыми, из as.Date() — дробными)
vw_up_id <- function(df) paste0("u_", substr(rlang::hash(lapply(df[c("Date", "Q", "Temp", "Prec")], as.numeric)), 1, 10))
