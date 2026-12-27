# =====================================================================
# core.R — чистые функции просмотрщика v2 (без shiny): пути, прототип и ряды, кеш дерева Уиткина,
# расчёт с кешем, окно года, доли, «до / после», сводка интервала, пометки автора.
# =====================================================================

VW_COMP    <- c("Qbase", "Qspri", "Qrain", "Qthaw")   # с v10 весь сток отнесён к четырём составляющим
VW_REF4    <- c("Qbase", "Qspri", "Qrain", "Qthaw")
VW_FAST    <- c("Qspri", "Qrain", "Qthaw")
VW_COL     <- c(Qbase = "#C9B79C", Qspri = "#4C8BC9", Qrain = "#3BA272", Qthaw = "#E8873A")
VW_INK <- "#16283A"; VW_INK2 <- "#5B6876"; VW_LINE <- "#D3DAE0"; VW_BG <- "#EEF1F3"; VW_MARK <- "#F2C200"
VW_MARK_TXT <- "#6B5600"
VW_METEO_COL <- c(temp = "#B03A2E", solid = "#A8D5E8", liquid = "#2F5D8A", snow = "#BFD7EA")
VW_GEN2COMP <- c("Baseflow" = "Qbase", "Snowmelt Flood" = "Qspri", "Rainfall Flood" = "Qrain", "Winter Thaw (Early)" = "Qthaw",
                 "Winter Thaw (Late)" = "Qthaw")
VW_GEN_LETTER <- c("Snowmelt Flood" = "П", "Rainfall Flood" = "Д", "Winter Thaw (Early)" = "О",
                   "Winter Thaw (Late)" = "О")
VW_COMP_LETTER <- c(Qspri = "П", Qrain = "Д", Qthaw = "О")
VW_RIVERS  <- c("protva", "khoper", "unzha", "chegl", "sukhona", "norway")   # Норвегия последней
VW_SHOULD  <- c("spring", "rain", "thaw", "base", "boundary_earlier", "boundary_later", "other")
# Параметры расчёта, которые задаёт интерфейс: порядок на панели и в справке, ключ кеша, пометка, выгрузка.
# base_method и expand - текст (VW_CHOICES), остальные - ползунки (VW_SLIDERS)
VW_TEXT_KEYS <- c("base_method", "expand")
VW_PARAM_KEYS <- c("mf", "t_thresh", "t_melt", "sig_levels", "noise_k", "wave_h", "expand", "base_method", "filter_a", "filter_k", "filter_c", "filter_aq")
# В пометке — параметры панели. До v12 были и другие (набор снега, лаг, границы событий и др.): при чтении лишние столбцы
# пропускаются, а перед первой записью в такой файл рядом остаётся его копия (<имя>_до_v12.csv). В файле v12 параметров
# меньше: недостающие столбцы пустые, пустое значение — умолчание.
VW_ANN_COLS <- c("id", "created", "river", "year", "date_from", "date_to", VW_PARAM_KEYS,
                 "lag_median", "is_now", "share_Qbase", "share_Qspri", "share_Qrain", "share_Qthaw",
                 "ref_share_Qbase", "ref_share_Qspri", "ref_share_Qrain", "ref_share_Qthaw",
                 "events_now", "should_be", "comment")
VW_ANN_NUM <- c("id", "year", setdiff(VW_PARAM_KEYS, VW_TEXT_KEYS), "lag_median", grep("share_", VW_ANN_COLS, value = TRUE))
# Константы, от которых зависит дерево Уиткина (ключ кеша дерева вместе с Q). Значимость (sig_levels, noise_k, wave_h) модель
# проверяет после дерева, по готовому дереву, поэтому её здесь нет
VW_TREE_CONST <- c("SIGMA_MIN", "SIGMA_MAX", "NUM_SIGMAS", "GAP_MAX", "SEG_MIN", "LXX_EPS_REL", "LXX_EPS_ABS",
                   ".fix_lxx", ".fix_match", "expand")

`%||%` <- function(a, b) if (is.null(a) || (length(a) == 1 && is.atomic(a) && is.na(a))) b else a

# --- Пути ---------------------------------------------------------------------------------------
# Две раскладки:
#   "standalone" — автономный пакет (ssf_feature/dist/ssf_viewer): рядом с app.R лежат ssf_proto.R, data/rivers/,
#                  annotations/ (пометки пишутся в annotations/annotations.csv);
#   "project"    — внутри проекта: app.R в ssf_feature/viewer, прототип ../ssf_proto.R, реки ../../ssf_final/rivers_clean,
#                  пометки ../review/annotations.csv.
# Автономная раскладка проверяется первой. Опции: ssf_viewer.annotations — файл пометок, ssf_viewer.rivers — папка рек.
vw_layout <- function(dir) {
  if (!file.exists(file.path(dir, "app.R"))) return(NA_character_)
  if (file.exists(file.path(dir, "ssf_proto.R")) && dir.exists(file.path(dir, "data", "rivers"))) return("standalone")
  if (file.exists(file.path(dir, "..", "ssf_proto.R"))) return("project")
  NA_character_
}
vw_app_dir <- function(start = getwd()) {
  cand <- c(start, file.path(start, "ssf_feature", "viewer"))
  lay <- vapply(cand, vw_layout, "")
  if (all(is.na(lay)))
    stop("не найдена папка просмотрщика от «", start, "»: нужен app.R и рядом ssf_proto.R с папкой data/rivers ",
         "(автономный пакет) или ../ssf_proto.R (папка ssf_feature/viewer проекта)", call. = FALSE)
  normalizePath(cand[!is.na(lay)][1], winslash = "/")
}
vw_paths <- function(app_dir = vw_app_dir()) {
  app_dir <- normalizePath(app_dir, winslash = "/", mustWork = TRUE)
  lay <- vw_layout(app_dir)
  if (is.na(lay)) stop("в папке «", app_dir, "» не найдены app.R и прототип ssf_proto.R", call. = FALSE)
  rel <- if (lay == "standalone") list(proto = "ssf_proto.R", rivers = file.path("data", "rivers"), ann = "annotations")
         else list(proto = file.path("..", "ssf_proto.R"), rivers = file.path("..", "..", "ssf_final", "rivers_clean"),
                   ann = file.path("..", "review"))
  rivers <- getOption("ssf_viewer.rivers", file.path(app_dir, rel$rivers))
  if (!dir.exists(rivers))
    stop("не найдена папка с рядами рек «", rivers, "». Положите туда файлы <река>.csv со столбцами ",
         "Date, Q, Temp, Prec", call. = FALSE)
  list(app = app_dir, layout = lay,
       proto = normalizePath(file.path(app_dir, rel$proto), winslash = "/", mustWork = TRUE),
       rivers = normalizePath(rivers, winslash = "/", mustWork = TRUE),
       ann = getOption("ssf_viewer.annotations",
                       file.path(normalizePath(file.path(app_dir, rel$ann), winslash = "/", mustWork = FALSE),
                                 "annotations.csv")))
}

# --- Список рек: по содержимому папки -----------------------------------------------------------------
# Река — любой <имя>.csv, в заголовке которого есть Date, Q, Temp, Prec (ref_* — по желанию). Порядок: сначала
# известные реки в порядке VW_RIVERS, затем остальные по алфавиту. Файлы без нужных столбцов пропускаются с
# предупреждением.
VW_RIVER_REQ <- c("Date", "Q", "Temp", "Prec")
vw_csv_line1 <- function(file) {
  h <- tryCatch(readLines(file, n = 1L, warn = FALSE, encoding = "UTF-8"), error = function(e) character(0))
  if (length(h)) sub("^﻿", "", h) else ""
}
vw_csv_sep <- function(file) { h <- vw_csv_line1(file); if (!grepl(",", h) && grepl(";", h)) ";" else "," }
vw_csv_header <- function(file) {
  h <- vw_csv_line1(file)
  if (!nzchar(h)) return(character(0))
  gsub("^[\"' ]+|[\"' ]+$", "", strsplit(h, vw_csv_sep(file), fixed = TRUE)[[1]])
}
vw_list_rivers <- function(rivers_dir, warn = TRUE) {
  f <- list.files(rivers_dir, pattern = "\\.csv$", ignore.case = TRUE, full.names = TRUE)
  ids <- sub("\\.csv$", "", basename(f), ignore.case = TRUE)
  ok <- vapply(f, function(x) all(VW_RIVER_REQ %in% vw_csv_header(x)), TRUE)
  if (warn && any(!ok))
    warning("пропущены файлы без столбцов ", paste(VW_RIVER_REQ, collapse = ", "), ": ",
            paste(basename(f[!ok]), collapse = ", "), call. = FALSE)
  ids <- ids[ok]
  if (!length(ids))
    stop("в папке «", rivers_dir, "» нет ни одного ряда реки: нужны файлы <река>.csv со столбцами ",
         paste(VW_RIVER_REQ, collapse = ", "), call. = FALSE)
  c(intersect(VW_RIVERS, ids), sort(setdiff(ids, VW_RIVERS)))
}
# Название реки на экране: известное из VW_RIVER_NAME, иначе имя файла
vw_river_name <- function(id) {
  if (!is.null(id) && length(id) == 1 && id %in% names(VW_RIVER_NAME)) unname(VW_RIVER_NAME[[id]]) else as.character(id)
}
# Год при открытии реки: 2005, если в нём есть расходы, иначе ближайший год с расходами
vw_default_year <- function(df, prefer = 2005L) {
  y <- vw_years_with_q(df)
  as.integer(if (prefer %in% y) prefer else vw_near_years(df, prefer, 1))
}

# --- Прототип, кеш дерева, ряды -----------------------------------------------------------------------
vw_load_proto <- function(file, tree_cache = TRUE) {
  env <- new.env(parent = baseenv())
  sys.source(file, envir = env, keep.source = FALSE)
  if (tree_cache) vw_install_tree_cache(env)
  env
}
# Подмена P$ssf_tree обёрткой с кешем. Дерево зависит только от Q и VW_TREE_CONST, поэтому
# ssf_separate (его окружение — P) получает тот же объект, что посчитал бы сам. Совпадение со всеми
# атрибутами проверяет test_viewer.R (identical() с расчётом без кеша).
vw_install_tree_cache <- function(P, max_n = 12) {
  if (!is.null(P$.vw_tree_orig)) return(invisible(P))
  P$.vw_tree_orig <- P$ssf_tree
  P$.vw_tree_cache <- new.env(parent = emptyenv())
  P$.vw_tree_stat <- c(hit = 0, miss = 0)
  # смена способа раздвижения границ не требует нового сглаживания ряда: уровни σ последних рядов хранятся отдельно
  if (!is.null(P$.ssf_scale_space)) {
    ss0 <- P$.ssf_scale_space; mem <- new.env(parent = emptyenv()); mem$k <- mem$v <- list()
    P$.ssf_scale_space <- function(q, sigmas, p) {
      key <- rlang::hash(list(q, sigmas, p$.fix_lxx, p$LXX_EPS_REL, p$LXX_EPS_ABS)); i <- match(key, unlist(mem$k))
      if (!is.na(i)) return(mem$v[[i]])
      v <- ss0(q, sigmas, p); n <- length(mem$k); keep <- if (n >= 2) n else seq_len(n)
      mem$k <- c(mem$k[keep], key); mem$v <- c(mem$v[keep], list(v)); v
    }
  }
  w <- function(Q, params = ssf_params()) {
    key <- rlang::hash(list(as.numeric(Q), lapply(VW_TREE_CONST, function(k) params[[k]])))
    ce <- .vw_tree_cache
    if (!is.null(ce[[key]])) { .vw_tree_stat[["hit"]] <<- .vw_tree_stat[["hit"]] + 1; return(ce[[key]]) }
    tr <- .vw_tree_orig(Q, params)
    ks <- ls(ce)
    if (length(ks) >= max_n) rm(list = ks[1], envir = ce)
    assign(key, tr, envir = ce)
    .vw_tree_stat[["miss"]] <<- .vw_tree_stat[["miss"]] + 1
    tr
  }
  e <- new.env(parent = P); e$max_n <- max_n; e$VW_TREE_CONST <- VW_TREE_CONST
  environment(w) <- e
  P$ssf_tree <- w
  invisible(P)
}
# Ряд реки. Обязательные столбцы — Date (ГГГГ-ММ-ДД или ДД.ММ.ГГГГ), Q, Temp, Prec; разделитель «,» или «;».
# Столбцы ref_Qbase … ref_Qthaw (разделение grwat) необязательны: если их нет, они заполняются NA, и сравнение
# с grwat просто не показывается.
vw_read_river <- function(river, rivers_dir) {
  f <- file.path(rivers_dir, paste0(river, ".csv"))
  if (!file.exists(f)) stop("нет файла ", f, call. = FALSE)
  d <- if (identical(vw_csv_sep(f), ";")) utils::read.csv2(f, stringsAsFactors = FALSE, fileEncoding = "UTF-8-BOM")
       else utils::read.csv(f, stringsAsFactors = FALSE, fileEncoding = "UTF-8-BOM")
  miss <- setdiff(VW_RIVER_REQ, names(d))
  if (length(miss)) stop("в файле ", basename(f), " нет столбцов: ", paste(miss, collapse = ", "), call. = FALSE)
  dt <- as.Date(as.character(d$Date), tryFormats = c("%Y-%m-%d", "%d.%m.%Y", "%Y/%m/%d"), optional = TRUE)
  if (all(is.na(dt))) stop("в файле ", basename(f), " не разобраны даты (нужен формат ГГГГ-ММ-ДД)", call. = FALSE)
  if (anyNA(dt)) stop("в файле ", basename(f), " не разобраны даты в ", sum(is.na(dt)), " строках", call. = FALSE)
  d$Date <- dt
  for (k in c("Q", "Temp", "Prec", paste0("ref_", VW_REF4))) {
    if (is.null(d[[k]])) { d[[k]] <- NA_real_; next }
    if (!is.numeric(d[[k]])) {
      v <- suppressWarnings(as.numeric(sub(",", ".", as.character(d[[k]]), fixed = TRUE)))
      if (any(is.na(v) & !is.na(d[[k]]) & nzchar(trimws(as.character(d[[k]])))))
        stop("в файле ", basename(f), " столбец ", k, " не числовой", call. = FALSE)
      d[[k]] <- v
    }
  }
  d
}

# --- Параметры ------------------------------------------------------------------------------------
# ui — значения панели с клиента (VW_PARAM_KEYS); отсутствующие — умолчание. Остальное — константы прототипа.
# Порог таяния передаётся числом всегда, поэтому за границей снега и дождя он не следует.
vw_num1 <- function(x) { x <- suppressWarnings(as.numeric(unlist(x))); if (length(x) != 1) NA_real_ else x }
vw_make_params <- function(P, ui = list()) {
  d <- vw_defaults(P)
  ui <- ui[!vapply(ui, is.null, TRUE)]
  g <- function(k) if (is.null(ui[[k]])) d[[k]] else ui[[k]]
  args <- lapply(stats::setNames(VW_SLIDER_IDS, VW_SLIDER_IDS), function(k) {
    v <- vw_num1(g(k)); if (is.na(v)) stop(sprintf("параметр «%s» не задан числом", VW_SLIDERS[[k]]$name)); v })
  for (k in VW_TEXT_KEYS) {
    v <- as.character(unlist(g(k)))
    if (length(v) != 1 || !v %in% names(VW_CHOICES[[k]]$names)) stop(sprintf("параметр «%s»: неизвестное значение", VW_CHOICES[[k]]$name))
    args[[k]] <- v
  }
  if (!vw_param_active("expand", args$base_method)) args$expand <- d$expand      # метод Куделина - только от впадины до впадины
  do.call(P$ssf_params, args)
}
# Обратно: параметры прототипа -> значения панели (для клиента)
vw_ui_values <- function(p) stats::setNames(lapply(VW_PARAM_KEYS, function(k) p[[k]]), VW_PARAM_KEYS)
# Параметры, от которых зависит расчёт при методе базиса method: без ползунков чужих фильтров (они скрыты на панели)
vw_active_keys <- function(method) VW_PARAM_KEYS[vapply(VW_PARAM_KEYS, vw_param_active, TRUE, method = method)]
# Ключ кеша: река + действующие параметры панели
vw_key <- function(river, p) paste(river, paste(vapply(vw_active_keys(p$base_method), function(k) format(p[[k]], digits = 15), ""), collapse = "|"), sep = "#")

# --- Расчёт всей реки (с кешем готовых результатов) -----------------------------------------------------
# Пересчёт всегда идёт по ВСЕМУ ряду реки (ssf_separate), окна нет: ускорение только за счёт кеша дерева Уиткина
# (от параметров панели оно не зависит) и кеша готовых результатов.
# Дерево и события (полоса событий, панель дерева) берутся из attr(res, "events") этого же расчёта.
# Поэтому результат за любой год совпадает с полным ssf_separate() при любых параметрах — это проверяет
# test_viewer.R (раздел 2) для каждого параметра.
vw_compute <- function(P, df, p) {
  res <- P$ssf_separate(df[c("Date", "Q", "Temp", "Prec")], p)
  pr <- attr(res, "params")
  i <- match(res$Date, df$Date)
  temp <- P$.ssf_fill_gaps(as.numeric(df$Temp[i]))
  prec <- ifelse(is.na(df$Prec[i]), 0, df$Prec[i])
  sn <- P$ssf_snow(df$Temp[i], df$Prec[i], pr)
  daily <- data.frame(Date = res$Date, Q = res$Q, res[VW_COMP], Temp = temp,
                      Psolid = prec * (temp <= pr$t_thresh), Pliquid = sn$Rain, Melt = pmax(sn$Melt, 0),
                      Hsnow = sn$Hsnow)
  for (k in VW_REF4) {                       # нет столбца ref_* (ряд без grwat) -> NA, сравнение не показывается
    v <- df[[paste0("ref_", k)]]
    daily[[paste0("ref_", k)]] <- if (is.null(v)) rep(NA_real_, length(i)) else as.numeric(v[i])
  }
  ev <- attr(res, "events")
  snow <- attr(res, "snow")
  list(daily = daily, events = if (is.null(ev)) NULL else as.data.frame(ev),
       waves = if (is.null(ev)) NULL else attr(ev, "waves"),     # мелкие волны вне событий (v11)
       has_ref = !all(is.na(daily[paste0("ref_", VW_REF4)])),
       tree = if (is.null(ev)) NULL else attr(ev, "tree"),
       snow = snow, lag_median = as.numeric(attr(res, "tau")), params = p, resolved = pr,
       bounds = vw_year_bounds(daily, snow, pr$SNOW_EPS %||% 0))
}
vw_cache <- new.env(parent = emptyenv())
vw_run <- function(P, river, df, p, cache = vw_cache, max_n = 40) {
  key <- vw_key(river, p)
  if (!is.null(cache[[key]])) return(cache[[key]])
  r <- vw_compute(P, df, p); r$key <- key
  ks <- cache$.order %||% character(0)
  if (length(ks) >= max_n) { rm(list = ks[1], envir = cache); ks <- ks[-1] }
  assign(key, r, envir = cache); cache$.order <- c(ks, key)
  r
}

# --- Окно года ------------------------------------------------------------------------------------------
# Окно показа и выгрузки (на расчёт не влияет). Год окна помечается годом весны Y.
#   "cal"   — календарный: 01.01–31.12 года Y;
#   "hyd"   — гидрологический (запрос №7): от начала зимы осенью Y−1 до дня перед началом зимы осенью Y.
#             Начало зимы — первый день в 01.09(Y−1)…31.01(Y), с которого снегозапас модели держится не меньше
#             VW_WINTER_MIN_DAYS сут подряд; не нашлось (снега нет) — 01.12(Y−1);
#   "wm"    — водохозяйственный: от начала половодья года Y (t_on модели, метка «половодье с …») до дня перед
#             началом половодья Y+1; года без t_on — средний по реке день года начала половодья, нет ни одного — 01.03;
#   "model" — граница гидрологического года в самой модели (минимум Q 15.07–15.09; attr snow: wy_start, wy_end),
#             запасной вариант 01.09(Y−1)–31.08(Y). В интерфейсе не показывается, нужен тестам.
# r — результат vw_run / vw_compute (границы hyd и wm берутся из r$bounds); для "model" можно передать r$snow.
VW_WIN_MODES <- c("cal", "hyd", "wm")
VW_WINTER_MIN_DAYS <- 30L
VW_WM_FALLBACK_MD <- "03-01"
VW_HYD_FALLBACK_MD <- "12-01"

# Начала гидрологических (по началу зимы) и водохозяйственных лет для всех лет ряда, предыдущего за первым и
# следующего за последним (чтобы окна первого и последнего года ряда стыковались с соседними без пропусков).
# daily — суточная таблица расчёта (Date, Hsnow), snow — attr(res, "snow") (wy, t_on), snow_eps — порог «снег лежит».
vw_year_bounds <- function(daily, snow, snow_eps = 0) {
  day <- as.integer(daily$Date); lt <- as.POSIXlt(range(daily$Date))$year + 1900L; ys <- seq(lt[1] - 1L, lt[2] + 1L)
  # дни, с которых снег лежит не меньше VW_WINTER_MIN_DAYS сут подряд
  z <- rle(!is.na(daily$Hsnow) & daily$Hsnow > snow_eps); left <- rep(cumsum(z$lengths), z$lengths) - seq_along(day) + 1L
  wd <- day[rep(z$values, z$lengths) & left >= VW_WINTER_MIN_DAYS]
  # первый такой день в окне 01.09(Y-1)-31.01(Y), нет его — запасная дата
  dd <- function(y, md) as.integer(as.Date(sprintf("%d-%s", y, md)))
  first <- wd[findInterval(dd(ys - 1L, "09-01") - 1L, wd) + 1L]
  hyd_fb <- is.na(first) | first > dd(ys, "01-31")
  hyd <- as.Date(ifelse(hyd_fb, dd(ys - 1L, VW_HYD_FALLBACK_MD), first), origin = "1970-01-01")
  ton <- if (!is.null(snow) && nrow(snow) && !is.null(snow$t_on)) snow$t_on[match(ys, snow$wy)] else rep(as.Date(NA), length(ys))
  ton <- as.Date(ton)
  ok <- !is.na(ton)
  doy <- as.integer(format(ton[ok], "%j"))
  mean_doy <- if (length(doy)) as.integer(round(mean(doy))) else NA_integer_
  wm <- ton; wm_fb <- !ok
  for (j in which(!ok)) {
    wm[j] <- if (is.na(mean_doy)) as.Date(sprintf("%d-%s", ys[j], VW_WM_FALLBACK_MD))
             else as.Date(sprintf("%d-01-01", ys[j])) + (mean_doy - 1L)
  }
  data.frame(year = ys, hyd_start = hyd, hyd_fb = hyd_fb, wm_start = wm, wm_fb = wm_fb,
             wm_none = rep(is.na(mean_doy), length(ys)))
}

vw_window <- function(year, mode = "cal", r = NULL) {
  year <- as.integer(year)
  if (identical(mode, "model")) {
    snow <- if (is.data.frame(r)) r else r$snow
    if (!is.null(snow) && nrow(snow)) {
      i <- which(snow$wy == year)
      if (length(i) == 1 && !is.na(snow$wy_start[i]) && !is.na(snow$wy_end[i])) return(c(snow$wy_start[i], snow$wy_end[i]))
    }
    return(as.Date(sprintf(c("%d-09-01", "%d-08-31"), c(year - 1, year))))
  }
  if (mode %in% c("hyd", "wm")) {
    b <- if (is.list(r) && !is.data.frame(r)) r$bounds else NULL
    col <- if (mode == "hyd") "hyd_start" else "wm_start"
    if (!is.null(b)) {
      i <- match(c(year, year + 1L), b$year)
      if (!anyNA(i)) return(c(b[[col]][i[1]], b[[col]][i[2]] - 1))
    }
    # без расчёта — запасные даты
    md <- if (mode == "hyd") VW_HYD_FALLBACK_MD else VW_WM_FALLBACK_MD
    y0 <- if (mode == "hyd") year - 1L else year
    return(c(as.Date(sprintf("%d-%s", y0, md)), as.Date(sprintf("%d-%s", y0 + 1L, md)) - 1))
  }
  as.Date(sprintf(c("%d-01-01", "%d-12-31"), year))
}
# Пояснение к окну: даты и запасной ли вариант начала (для подписи под таблицей долей и для выгрузки)
vw_window_info <- function(year, mode, r) {
  w <- vw_window(year, mode, r)
  b <- if (is.list(r) && !is.data.frame(r)) r$bounds else NULL
  i <- if (is.null(b)) NA_integer_ else match(as.integer(year), b$year)
  fb <- if (is.na(i)) TRUE else if (mode == "hyd") b$hyd_fb[i] else if (mode == "wm") b$wm_fb[i] else FALSE
  none <- if (is.na(i) || mode != "wm") FALSE else b$wm_none[i]
  list(win = w, mode = mode, fallback = isTRUE(fb), none = isTRUE(none))
}
vw_years_with_q <- function(df) sort(unique(as.POSIXlt(df$Date[!is.na(df$Q)])$year + 1900L))
vw_years <- function(df) { y <- vw_years_with_q(df); seq(as.integer(min(y)), as.integer(max(y))) }
vw_near_years <- function(df, year, n = 2) {
  y <- vw_years_with_q(df); y <- y[order(abs(y - year), y)]; sort(utils::head(y, n))
}
vw_cut <- function(r, win) { d <- r$daily; d[d$Date >= win[1] & d$Date <= win[2], ] }

# --- Доли ------------------------------------------------------------------------------------------------
vw_shares <- function(d, comps, pre = "") {
  cc <- paste0(pre, comps)
  ok <- !is.na(d$Q) & stats::complete.cases(d[cc])
  if (!any(ok) || sum(d$Q[ok]) <= 0) return(stats::setNames(rep(NA_real_, length(comps)), comps))
  stats::setNames(colSums(d[ok, cc, drop = FALSE]) / sum(d$Q[ok]), comps)
}
# Доли года SSF и grwat; Σ|Δ| по общим дням (если есть), иначе SSF по своим дням и grwat — NA
vw_year_metrics <- function(r, win) {
  d <- vw_cut(r, win)
  both <- !is.na(d$Q) & stats::complete.cases(d[c(VW_COMP, paste0("ref_", VW_REF4))])
  dd <- if (any(both)) d[both, ] else d
  s <- vw_shares(dd, VW_COMP); g <- vw_shares(dd, VW_REF4, "ref_")
  dsum <- if (any(both)) sum(abs(s[c("Qspri", "Qrain", "Qthaw")] - g[c("Qspri", "Qrain", "Qthaw")])) else NA_real_
  list(ssf = s, ref = g, sum_abs = dsum, n_days = sum(both), n_q = sum(!is.na(d$Q)), lag_median = r$lag_median)
}

# --- До / после -------------------------------------------------------------------------------------------
# Накопленные границы слоёв (базис, +половодье, +дождь); верх слоя оттепелей — сам Q
vw_cum <- function(d) {
  m <- as.matrix(d[VW_COMP]); t(apply(m, 1, cumsum))[, 1:3, drop = FALSE]
}
# Дни окна, где разделение изменилось больше чем на frac · max Q окна
vw_changed_days <- function(r, prev, win, frac = 0.01) {
  a <- vw_cut(r, win); b <- prev$daily[match(a$Date, prev$daily$Date), ]
  if (!nrow(a)) return(as.Date(character(0)))
  dif <- abs(vw_cum(a) - vw_cum(b)); dm <- suppressWarnings(apply(dif, 1, max, na.rm = TRUE))
  dm[!is.finite(dm)] <- 0
  a$Date[dm > frac * max(c(a$Q, 0), na.rm = TRUE)]
}

# --- События ------------------------------------------------------------------------------------------------
vw_genesis <- function(ev) ev$genesis
vw_events_in <- function(r, from, to) {
  ev <- r$events
  if (is.null(ev) || !nrow(ev)) return(ev)
  ev[ev$start <= to & ev$end >= from, ]
}
# Формат: начало..конец:генезис:σmin-σmax:L<лаг, сут>;… (лаг NA — "L?")
vw_events_string <- function(ev) {
  if (is.null(ev) || !nrow(ev)) return("")
  L <- ifelse(is.na(ev$lag), "L?", sprintf("L%g", ev$lag))
  paste(sprintf("%s..%s:%s:σ%.2f-%.2f:%s", format(ev$start), format(ev$end), vw_genesis(ev), ev$sigma_min,
                ev$sigma_max, L), collapse = ";")
}
# Самое внутреннее значимое событие, содержащее дату (наименьшая длина)
vw_event_at <- function(r, date) {
  ev <- vw_events_in(r, date, date)
  if (is.null(ev) || !nrow(ev)) return(NULL)
  ev[which.min(as.numeric(ev$end - ev$start)), ]
}
# Строки полосы событий: глубина вложенности (0 — внешние); берётся из модели
vw_event_depth <- function(ev) {
  n <- nrow(ev); if (!n) return(integer(0))
  if (!is.null(ev$level)) return(as.integer(ev$level) - 1L)
  vapply(seq_len(n), function(i) sum(ev$start <= ev$start[i] & ev$end >= ev$end[i] &
                                       (ev$end - ev$start) > (ev$end[i] - ev$start[i])), 0L)
}

# Как событие делится между дождём и оттепелью: c(дождь = , оттепель = ) или NULL, если генезис один (смешанный генезис v11)
vw_event_mix <- function(e) {
  w <- e$w_keep[1]; a <- e$alt[1]
  if (is.null(w) || is.na(w) || w >= 1 || w <= 0 || !a %in% VW_FAST || !e$col[1] %in% VW_FAST) return(NULL)
  sort(stats::setNames(c(w, 1 - w), c(e$col[1], a)), decreasing = TRUE)
}
# --- Сводка интервала («что есть сейчас») -------------------------------------------------------------
vw_interval_summary <- function(r, from, to) {
  from <- as.Date(from); to <- as.Date(to)
  if (to < from) { t <- from; from <- to; to <- t }
  d <- r$daily[r$daily$Date >= from & r$daily$Date <= to, ]
  s <- vw_shares(d, VW_COMP); g <- vw_shares(d, VW_REF4, "ref_")
  fs <- s[VW_FAST]
  is_now <- if (all(is.na(fs)) || max(fs, na.rm = TRUE) <= 0) "Qbase" else names(fs)[which.max(fs)]
  ev <- vw_events_in(r, from, to)
  list(from = from, to = to, shares = s, ref = g, is_now = is_now, events = ev, events_now = vw_events_string(ev))
}

# --- Пометки (формат v1 сохранён) ------------------------------------------------------------------------
vw_empty_ann <- function() {
  a <- as.data.frame(stats::setNames(replicate(length(VW_ANN_COLS), character(0), simplify = FALSE), VW_ANN_COLS),
                     stringsAsFactors = FALSE)
  for (k in VW_ANN_NUM) a[[k]] <- numeric(0)
  a
}
# Строка пометки: параметры ПОКАЗАННОГО расчёта r$params
vw_annotation_row <- function(r, river, year, from, to, should_be, comment = "", id = 1,
                              created = format(Sys.time(), "%Y-%m-%dT%H:%M:%S%z")) {
  sm <- vw_interval_summary(r, from, to)
  p <- r$resolved %||% r$params
  if (!should_be %in% VW_SHOULD) stop("should_be: один из ", paste(VW_SHOULD, collapse = ", "))
  comment <- gsub("\r\n?", "\n", enc2utf8(as.character(if (is.null(comment)) "" else comment)))
  a <- data.frame(id = id, created = created, river = river, year = as.numeric(year),
                  date_from = format(sm$from), date_to = format(sm$to),
                  p[VW_PARAM_KEYS],
                  lag_median = as.numeric(r$lag_median), is_now = sm$is_now, stringsAsFactors = FALSE)
  for (k in VW_COMP) a[[paste0("share_", k)]] <- round(unname(sm$shares[k]), 6)
  for (k in VW_REF4) a[[paste0("ref_share_", k)]] <- round(unname(sm$ref[k]), 6)
  a$events_now <- sm$events_now; a$should_be <- should_be; a$comment <- comment
  a[VW_ANN_COLS]
}
# CSV: UTF-8 без BOM, текстовые поля в кавычках, кавычки удваиваются, перевод строки "\n"
.vw_csv_field <- function(x, quote) {
  if (!length(x)) return(character(0))
  if (quote) {
    x <- ifelse(is.na(x), "", x)
    paste0("\"", gsub("\"", "\"\"", enc2utf8(x), fixed = TRUE), "\"")
  } else ifelse(is.na(x), "", format(x, digits = 15, scientific = FALSE, trim = TRUE, drop0trailing = TRUE))
}
.vw_csv_text <- function(a) {
  a <- a[VW_ANN_COLS]
  cols <- lapply(VW_ANN_COLS, function(k) .vw_csv_field(if (k %in% VW_ANN_NUM) as.numeric(a[[k]]) else as.character(a[[k]]),
                                                        !k %in% VW_ANN_NUM))
  head <- paste(paste0("\"", VW_ANN_COLS, "\""), collapse = ",")
  rows <- if (nrow(a)) do.call(paste, c(cols, sep = ",")) else character(0)
  paste0(paste(c(head, rows), collapse = "\n"), "\n")
}
# Атомарная запись: временный файл в той же папке -> file.rename
vw_write_ann_all <- function(a, file) {
  dir.create(dirname(file), recursive = TRUE, showWarnings = FALSE)
  old <- paste0(sub("\\.csv$", "", file), "_до_v12.csv")
  if (file.exists(file) && !file.exists(old) && length(setdiff(vw_csv_header(file), c(VW_ANN_COLS, "tau")))) file.copy(file, old)
  tmp <- tempfile("ann_", tmpdir = dirname(file), fileext = ".tmp")
  writeBin(charToRaw(enc2utf8(.vw_csv_text(a))), tmp)
  if (file.exists(file) && !file.remove(file)) { unlink(tmp); stop("не удалось заменить ", file) }
  if (!file.rename(tmp, file)) { ok <- file.copy(tmp, file, overwrite = TRUE); unlink(tmp); if (!ok) stop("не удалось записать ", file) }
  invisible(file)
}
vw_read_ann <- function(file) {
  if (!file.exists(file) || file.size(file) == 0) return(vw_empty_ann())
  a <- utils::read.csv(file, fileEncoding = "UTF-8", colClasses = "character", na.strings = character(0),
                       check.names = FALSE, stringsAsFactors = FALSE)
  if ("tau" %in% names(a) && !"lag_median" %in% names(a)) names(a)[names(a) == "tau"] <- "lag_median"  # старый заголовок
  # до v11 порог шума сравнивался с самим расходом, а не с высотой паводка (обычное значение 35): такое число не берётся
  if (length(setdiff(names(a), VW_ANN_COLS)) && nrow(a)) a$noise_k <- ""
  for (k in setdiff(VW_ANN_COLS, names(a))) a[[k]] <- if (nrow(a)) "" else character(0)
  a <- a[VW_ANN_COLS]
  for (k in VW_ANN_NUM) a[[k]] <- suppressWarnings(as.numeric(ifelse(a[[k]] == "", NA, a[[k]])))
  rownames(a) <- NULL
  a
}
vw_append_ann <- function(row, file) {
  a <- vw_read_ann(file)
  row$id <- if (nrow(a)) max(a$id, na.rm = TRUE) + 1 else 1
  vw_write_ann_all(rbind(a, row[VW_ANN_COLS]), file)
  row
}
vw_delete_ann <- function(id, file) {
  a <- vw_read_ann(file)
  vw_write_ann_all(a[a$id != id, ], file)
}
# Пометка с умолчаниями вместо пустых значений (файл старого формата)
vw_ann_filled <- function(a, defaults) {
  empty <- function(k) is.null(a[[k]]) || is.na(a[[k]])
  # в v12 своего порога таяния не было: он равнялся границе снега и дождя
  if (empty("t_melt") && !empty("t_thresh")) a$t_melt <- a$t_thresh
  for (k in VW_SLIDER_IDS) if (empty(k)) a[[k]] <- defaults[[k]]
  for (k in VW_TEXT_KEYS) if (!isTRUE(a[[k]] %in% names(VW_CHOICES[[k]]$names))) a[[k]] <- defaults[[k]]      # до v14 границ в пометке не было
  a
}
# Значения панели из пометки (для «выставить параметры пометки»); пустые — умолчание
vw_ui_from_ann <- function(a, defaults) vw_ui_values(vw_ann_filled(a, defaults))
# Совпадают ли параметры пометки с показанным расчётом (пустые значения старой пометки — как умолчание); скрытые не сравниваются
vw_ann_same_params <- function(a, p, defaults) {
  a <- vw_ann_filled(a, defaults); act <- vw_active_keys(p$base_method); k <- setdiff(act, VW_TEXT_KEYS)
  all(vapply(intersect(act, VW_TEXT_KEYS), function(z) identical(a[[z]], p[[z]]), TRUE)) && isTRUE(all.equal(unname(unlist(a[k])), unname(unlist(p[k]))))
}
