# =====================================================================
# app_server.R — контекст (прототип с кешем дерева, ряды) и сервер просмотрщика v2.
# Протокол с клиентом (www/viewer.js):
#   клиент -> recalc {значения параметров панели (VW_PARAM_KEYS), nonce}; nav {what: year|river, step}; river, year, win_mode, show_prev,
#             hydro_brush, hydro_hover, clear_sel, ann_save {should_be, comment}, ann_go, ann_del, ann_apply,
#             export {what, period: year|custom, from, to, fmt, nonce}; up_all, up_q, up_meteo (файлы);
#             up_go {mode: one|two, name, nonce}; up_sample {nonce}
#   сервер -> vw-computed {params, ms, cached, nonce}; vw-error {text, nonce}; vw-set-params {params};
#             vw-ann-error {text}; vw-ann-saved {id}; vw-window {from, to, text, min, max};
#             vw-download {name, text, bom}; vw-export-error {text}; vw-up-result {ok, text, warn}
# =====================================================================

vw_context <- function(app_dir = vw_app_dir(), ann_file = NULL) {
  pa <- vw_paths(app_dir)
  if (!is.null(ann_file)) pa$ann <- ann_file
  ctx <- new.env(parent = emptyenv())
  ctx$paths <- pa; ctx$P <- vw_load_proto(pa$proto); ctx$rivers <- new.env(parent = emptyenv())
  ctx$webr <- identical(R.version$os, "emscripten")   # публичная версия в браузере (shinylive)
  # загрузка своих рядов: предел размера файла как в upload.R (по умолчанию shiny принимает до 5 МБ)
  if (is.null(getOption("shiny.maxRequestSize"))) options(shiny.maxRequestSize = VW_UP_MAX_MB * 1024^2)
  # Список рек — по файлам *.csv в папке рек (vw_list_rivers); первая открываемая — Протва, если она есть
  ctx$river_ids <- vw_list_rivers(pa$rivers)
  ctx$default_river <- if ("protva" %in% ctx$river_ids) "protva" else ctx$river_ids[1]
  ctx$river <- function(river) {
    if (is.null(ctx$rivers[[river]])) assign(river, vw_read_river(river, pa$rivers), envir = ctx$rivers)
    ctx$rivers[[river]]
  }
  ctx$default_year <- vw_default_year(ctx$river(ctx$default_river))
  ctx
}

vw_fmt3 <- function(x, sign = FALSE) {
  ifelse(is.na(x), "—", gsub("-", "−", sprintf(if (sign) "%+.3f" else "%.3f", x), fixed = TRUE))
}
vw_fmt_q <- function(x) {
  if (is.na(x)) return("—")
  gsub("-", "−", formatC(x, format = "f", digits = if (abs(x) >= 100) 0 else if (abs(x) >= 10) 1 else 2), fixed = TRUE)
}
vw_ddmm <- function(d) format(as.Date(d), "%d.%m")

# Подпись к окну года (гидрологический и водохозяйственный год — даты и откуда взято начало)
vw_window_note <- function(year, mode, r) {
  if (!mode %in% c("hyd", "wm")) return(NULL)
  wi <- vw_window_info(year, mode, r); d <- function(x) format(x, "%d.%m.%Y")
  txt <- if (mode == "hyd") {
    if (wi$fallback) sprintf(VW_MSG$win_hyd_fb, as.integer(year), d(wi$win[1]), d(wi$win[2]))
    else sprintf(VW_MSG$win_hyd, as.integer(year), d(wi$win[1]), d(wi$win[2]), VW_WINTER_MIN_DAYS)
  } else if (wi$none) sprintf(VW_MSG$win_wm_none, as.integer(year), d(wi$win[1]), d(wi$win[2]))
    else if (wi$fallback) sprintf(VW_MSG$win_wm_fb, as.integer(year), d(wi$win[1]), d(wi$win[2]))
    else sprintf(VW_MSG$win_wm, as.integer(year), d(wi$win[1]), d(wi$win[2]))
  htmltools::tags$p(class = "vw-note vw-win-note", txt)
}

# Таблица долей года (она же легенда): SSF, grwat, разница, «до пересчёта»; show_no_ref = FALSE — у реки вообще нет
# сравнения с grwat: без колонки Σ|Δ| и без напоминания об этом
vw_shares_table <- function(m, mp = NULL, show_no_ref = TRUE) {
  t <- htmltools::tags
  head <- t$tr(t$th(""), lapply(VW_COMP, function(k) t$th(scope = "col",
    t$span(class = "vw-sw", style = sprintf("background:%s", VW_COL[[k]])), VW_COMP_NAME[[k]])),
    if (show_no_ref) t$th(scope = "col", class = "vw-sum", VW_UI$sum_abs))
  bold <- function(k) !is.null(mp) && !is.na(m$ssf[[k]]) && !is.na(mp$ssf[[k]]) && abs(m$ssf[[k]] - mp$ssf[[k]]) >= 0.005 - 1e-12
  ssf <- t$tr(t$th(scope = "row", VW_UI$row_ssf), lapply(VW_COMP, function(k) t$td(class = if (bold(k)) "vw-chg", vw_fmt3(m$ssf[[k]]))),
              if (show_no_ref) t$td(class = paste("vw-sum", if (!is.null(mp) && !is.na(m$sum_abs) && !is.na(mp$sum_abs) &&
                                               abs(m$sum_abs - mp$sum_abs) >= 0.005 - 1e-12) "vw-chg"), t$b(vw_fmt3(m$sum_abs))))
  has_ref <- !all(is.na(m$ref))
  rows <- list(ssf)
  if (has_ref) {
    rows <- c(rows, list(
      t$tr(t$th(scope = "row", VW_UI$row_ref), lapply(VW_COMP, function(k) t$td(if (k %in% VW_REF4) vw_fmt3(m$ref[[k]]) else "—")), t$td()),
      t$tr(class = "vw-diff", t$th(scope = "row", VW_UI$row_diff),
           lapply(VW_COMP, function(k) t$td(if (k %in% VW_REF4) vw_fmt3(m$ssf[[k]] - m$ref[[k]], TRUE) else "")), t$td())))
  }
  if (!is.null(mp)) rows <- c(rows, list(t$tr(class = "vw-prevrow", t$th(scope = "row", VW_UI$row_prev),
    lapply(VW_COMP, function(k) t$td(vw_fmt3(mp$ssf[[k]]))), if (show_no_ref) t$td(class = "vw-sum", vw_fmt3(mp$sum_abs)))))
  shiny::tagList(t$table(class = "vw-shares", t$thead(head), t$tbody(rows)),
                 if (!has_ref && show_no_ref) t$p(class = "vw-note", VW_MSG$no_ref))
}

# Событие словами: границы, генезис (у смешанного — доли) и на чём он основан: вода на подъёме и лаг
vw_event_text <- function(ev) {
  mx <- vw_event_mix(ev)
  g <- if (is.null(mx)) VW_GEN_NAME[[ev$genesis]] else
    sprintf("%s: %s", VW_UI$mixed, paste(sprintf("%s %.0f %%", VW_COMP_NAME[names(mx)], 100 * mx), collapse = " + "))
  sprintf("%s %s–%s, %s; %s %.0f мм, %s %.0f мм%s; σ %.1f–%.1f", VW_UI$event, vw_ddmm(ev$start), vw_ddmm(ev$end), g,
          VW_UI$ev_melt, ev$melt_rise, VW_UI$ev_rain, ev$rain_rise,
          if (is.na(ev$lag)) "" else sprintf(" (%s %g %s)", VW_UI$lag, ev$lag, VW_UI$days), ev$sigma_min, ev$sigma_max)
}
# Строка под графиком для дня
vw_hover_text <- function(r, date) {
  d <- r$daily[r$daily$Date == date, ]
  if (!nrow(d) || is.na(d$Q)) return(sprintf("%s · %s", format(date, "%d.%m.%Y"), VW_UI$no_q_short))
  cs <- VW_COMP[order(-unlist(d[VW_COMP]))]
  cs <- cs[unlist(d[cs]) > 0.0005 * max(d$Q, 1e-9)]
  parts <- c(format(date, "%d.%m.%Y"), sprintf("Q %s м³/с", vw_fmt_q(d$Q)),
             vapply(cs, function(k) sprintf("%s %s", VW_COMP_NAME[[k]], vw_fmt_q(d[[k]])), ""))
  ev <- vw_event_at(r, date)
  wv <- r$waves; if (!is.null(wv)) wv <- wv[wv$start <= date & wv$end >= date, ]
  own <- if (is.null(ev) && !is.null(wv) && nrow(wv) && !is.na(wv$tid[1])) r$events[match(wv$tid[1], r$events$tid), ] else NULL
  et <- if (!is.null(own) && !is.na(own$tid)) paste(VW_UI$wave_joined, vw_event_text(own)) else if (is.null(ev) && !is.null(wv) && nrow(wv))
    sprintf("%s %s–%s, %s; %s %.0f мм, %s %.0f мм", VW_UI$wave, vw_ddmm(wv$start[1]), vw_ddmm(wv$end[1]), VW_COMP_NAME[[wv$col[1]]],
            VW_UI$ev_melt, wv$melt_rise[1], VW_UI$ev_rain, wv$rain_rise[1]) else if (is.null(ev)) VW_UI$no_event else
    vw_event_text(ev)
  list(main = paste(parts, collapse = " · "), event = et)
}

# on_send(type, msg) — необязательный перехватчик сообщений клиенту (для shiny::testServer)
vw_make_server <- function(ctx, auto_init = TRUE, on_send = NULL) {
  ann_file <- ctx$paths$ann; P <- ctx$P
  function(input, output, session) {
    send <- function(type, msg) {
      if (!is.null(on_send)) on_send(type, msg)
      session$sendCustomMessage(type, msg)
    }
    # --- свои ряды сессии (загрузка пользователя) ------------------------------------------------------------
    user <- new.env(parent = emptyenv()); user_ids <- shiny::reactiveVal(character(0)); user_names <- list()
    ids_all <- shiny::reactive(c(ctx$river_ids, user_ids()))
    get_df <- function(rv) if (!is.null(user[[rv]])) user[[rv]] else ctx$river(rv)
    rname <- function(rv) if (!is.null(user_names[[rv]])) user_names[[rv]] else vw_river_name(rv)
    push_rivers <- function(selected) {
      ids <- ids_all()
      shiny::updateSelectInput(session, "river", choices = stats::setNames(ids, vapply(ids, rname, "")), selected = selected)
    }

    # --- река, год, окно ---------------------------------------------------------------------------------
    river <- shiny::reactiveVal(ctx$default_river); yr <- shiny::reactiveVal(ctx$default_year)
    river_df <- shiny::reactive(get_df(river()))
    years <- shiny::reactive(vw_years(river_df()))
    mode <- shiny::reactive(if (isTRUE(input$win_mode %in% VW_WIN_MODES)) input$win_mode else "cal")
    push_years <- function() shiny::updateSelectInput(session, "year", choices = rev(years()), selected = yr())
    set_year <- function(y) { y <- as.integer(y); if (!y %in% years()) return(); yr(y); shiny::updateSelectInput(session, "year", selected = y) }
    shiny::observeEvent(input$year, {
      y <- suppressWarnings(as.integer(input$year))
      if (!is.na(y) && !identical(y, yr()) && y %in% years()) { yr(y); sel(NULL) }
    }, ignoreInit = TRUE)
    step_year <- function(dir) {
      ys <- years(); y <- yr(); cand <- if (dir < 0) ys[ys < y] else ys[ys > y]
      if (length(cand)) { set_year(if (dir < 0) max(cand) else min(cand)); sel(NULL) }
    }
    set_river <- function(rv, year = NULL) {
      if (!rv %in% ids_all() || identical(rv, river())) { if (!is.null(year)) set_year(year); return() }
      # ряд коллеги может не читаться (даты, нечисловые столбцы) — сообщение вместо падения сессии
      e <- tryCatch({ get_df(rv); NULL }, error = function(e) conditionMessage(e))
      if (!is.null(e)) {
        shiny::updateSelectInput(session, "river", selected = river())
        send("vw-error", list(text = sprintf(VW_MSG$river_error, e, file.path(ctx$paths$rivers, paste0(rv, ".csv"))),
                              nonce = NULL))
        return()
      }
      river(rv); sel(NULL)
      # год сохраняется, если в новом ряду есть его расходы; иначе — ближайший год с данными
      y <- year %||% yr(); if (is.null(year) && !y %in% vw_years_with_q(river_df())) y <- vw_near_years(river_df(), y, 1)
      yr(as.integer(y)); shiny::updateSelectInput(session, "river", selected = rv); push_years()
      compute(rv, applied(), keep_prev = FALSE)
    }
    shiny::observeEvent(input$river, set_river(input$river), ignoreInit = TRUE)
    shiny::observeEvent(input$nav, {
      n <- input$nav; st <- as.integer(n$step %||% 0)
      if (identical(n$what, "year")) step_year(st)
      else if (identical(n$what, "river")) {
        ids <- ids_all(); i <- match(river(), ids) + st
        if (i >= 1 && i <= length(ids)) set_river(ids[i])
      }
    })
    win <- shiny::reactive({
      vw_window(yr(), mode(), cur())
    })

    # --- расчёт ------------------------------------------------------------------------------------------
    cur <- shiny::reactiveVal(NULL); prevr <- shiny::reactiveVal(NULL)
    applied <- shiny::reactiveVal(vw_defaults(P)); last_ms <- shiny::reactiveVal(NA_real_)
    compute <- function(rv, ui, keep_prev = TRUE, nonce = NULL) {
      p <- tryCatch(vw_make_params(P, ui), error = function(e) e)
      if (inherits(p, "error")) {
        send("vw-error", list(text = sprintf(VW_MSG$calc_error, conditionMessage(p)), nonce = nonce)); return(FALSE)
      }
      key <- vw_key(rv, p); cached <- !is.null(vw_cache[[key]])
      t0 <- proc.time()[["elapsed"]]
      r <- tryCatch(vw_run(P, rv, get_df(rv), p), error = function(e) e)
      ms <- round(1000 * (proc.time()[["elapsed"]] - t0))
      if (inherits(r, "error")) {
        send("vw-error", list(text = sprintf(VW_MSG$calc_error, conditionMessage(r)), nonce = nonce)); return(FALSE)
      }
      r$river <- rv
      old <- shiny::isolate(cur())
      if (!keep_prev) prevr(NULL)
      else if (!is.null(old) && identical(old$river, rv) && !identical(old$key, r$key)) prevr(old)
      cur(r); applied(vw_ui_values(p)); last_ms(ms)
      send("vw-computed", list(params = vw_ui_values(p), ms = ms, cached = cached, nonce = nonce, has_ref = r$has_ref))
      TRUE
    }
    if (auto_init) shiny::isolate(compute(ctx$default_river, vw_defaults(P), keep_prev = FALSE))
    shiny::observeEvent(input$recalc, {
      ui <- input$recalc; nonce <- ui$nonce; ui$nonce <- NULL
      compute(river(), ui, keep_prev = TRUE, nonce = nonce)
    })
    metrics <- shiny::reactive({ shiny::req(cur()); vw_year_metrics(cur(), win()) })
    show_prev <- shiny::reactive(!isFALSE(input$show_prev))
    prev_on <- shiny::reactive(if (show_prev()) prevr() else NULL)
    has_q <- shiny::reactive({ d <- vw_cut(cur(), win()); any(!is.na(d$Q)) })
    no_q_msg <- function() {
      sprintf(VW_MSG$no_q, yr(), rname(river()),
              paste(vw_near_years(river_df(), yr()), collapse = " и "))
    }

    # --- выделение и пометки ------------------------------------------------------------------------------
    sel <- shiny::reactiveVal(NULL); flash <- shiny::reactiveVal(NULL); active_ann <- shiny::reactiveVal(NULL)
    ann_tick <- shiny::reactiveVal(0)
    ann_all <- shiny::reactive({ ann_tick(); vw_read_ann(ann_file) })
    ann_river <- shiny::reactive({ a <- ann_all(); a[a$river == river(), ] })
    shiny::observeEvent(input$hydro_brush, {
      b <- input$hydro_brush
      if (is.null(b$xmin) || is.null(b$xmax)) return()
      w <- win(); s <- sort(as.Date(round(c(b$xmin, b$xmax)), origin = "1970-01-01"))
      s <- c(max(s[1], w[1]), min(s[2], w[2]))
      if (s[2] >= s[1]) { sel(s); flash(NULL) }
    })
    shiny::observeEvent(input$clear_sel, sel(NULL))
    shiny::observeEvent(input$ann_save, {
      s <- sel(); a <- input$ann_save
      if (is.null(s)) return()
      sb <- a$should_be %||% ""; cm <- a$comment %||% ""
      if (!nzchar(sb) && !nzchar(trimws(cm))) { send("vw-ann-error", list(text = VW_MSG$ann_need_choice)); return() }
      if (!nzchar(sb)) sb <- "other"
      row <- tryCatch({
        rr <- vw_annotation_row(cur(), river(), yr(), s[1], s[2], sb, cm)
        vw_append_ann(rr, ann_file)
      }, error = function(e) e)
      if (inherits(row, "error")) { send("vw-ann-error", list(text = sprintf(VW_MSG$ann_locked, ann_file))); return() }
      ann_tick(ann_tick() + 1); sel(NULL); flash(sprintf(VW_MSG$ann_saved, as.integer(row$id)))
      send("vw-ann-saved", list(id = row$id))
    })
    shiny::observeEvent(input$ann_go, {
      id <- as.numeric(input$ann_go$id %||% input$ann_go); a <- ann_all(); a <- a[a$id %in% id, ]
      if (!nrow(a)) return()
      a <- a[1, ]; active_ann(a$id)
      if (identical(a$river, river())) set_year(a$year) else set_river(a$river, as.integer(a$year))
      sel(NULL)
    })
    shiny::observeEvent(input$ann_apply, {
      id <- as.numeric(input$ann_apply$id %||% input$ann_apply); a <- ann_all(); a <- a[a$id %in% id, ]
      if (!nrow(a)) return()
      send("vw-set-params", list(params = vw_ui_from_ann(a[1, ], vw_defaults(P))))
    })
    shiny::observeEvent(input$ann_del, {
      id <- as.numeric(input$ann_del$id %||% input$ann_del)
      ok <- tryCatch({ vw_delete_ann(id, ann_file); TRUE }, error = function(e) FALSE)
      if (!ok) { send("vw-ann-error", list(text = sprintf(VW_MSG$ann_locked, ann_file))); return() }
      if (identical(active_ann(), id)) active_ann(NULL)
      ann_tick(ann_tick() + 1)
    })

    # --- окно года для вкладки «данные» (выгрузка за показанный год) ------------------------------------------
    shiny::observe({
      shiny::req(cur()); w <- win(); d <- river_df(); qd <- range(d$Date[!is.na(d$Q)])
      send("vw-window", list(from = format(w[1]), to = format(w[2]), min = format(qd[1]), max = format(qd[2]),
                             text = sprintf(VW_UI$exp_year, vw_cap1(VW_UI[[mode()]]), yr(), format(w[1], "%d.%m.%Y"),
                                            format(w[2], "%d.%m.%Y")),
                             river = rname(river())))
    })

    # --- выгрузка -----------------------------------------------------------------------------------------
    shiny::observeEvent(input$export, {
      e <- input$export; r <- cur()
      if (is.null(r)) return()
      w <- if (identical(e$period, "custom")) as.Date(c(e$from %||% NA, e$to %||% NA), optional = TRUE) else win()
      if (anyNA(w)) { send("vw-export-error", list(text = VW_MSG$exp_need_dates)); return() }
      fmt <- if (identical(e$fmt, "excel")) "excel" else "comma"
      what <- as.character(e$what %||% "")
      out <- tryCatch(vw_export(r, what, river(), rname(river()), mode(), w[1], w[2], fmt), error = function(x) x)
      if (inherits(out, "error")) { send("vw-export-error", list(text = sprintf(VW_MSG$exp_error, conditionMessage(out)))); return() }
      send("vw-download", list(name = out$name, text = out$text, bom = identical(fmt, "excel"),
                               note = sprintf(VW_MSG$exp_done, out$name, out$rows)))
    })

    # --- загрузка своих данных -----------------------------------------------------------------------------
    # Нажатие «Загрузить» может прийти раньше, чем файл дошёл до сервера: тогда запрос ждёт файла (up_wait).
    up_wait <- shiny::reactiveVal(NULL)
    up_ready <- function(g) {
      n <- as.integer(g$files %||% 0L)
      if (identical(g$mode, "two")) n < 2 || (!is.null(input$up_q) && !is.null(input$up_meteo)) else n < 1 || !is.null(input$up_all)
    }
    shiny::observeEvent(input$up_go, { g <- input$up_go; if (up_ready(g)) do_upload(g) else up_wait(g) })
    shiny::observeEvent(list(input$up_all, input$up_q, input$up_meteo), {
      g <- up_wait(); if (!is.null(g) && up_ready(g)) { up_wait(NULL); do_upload(g) }
    }, ignoreInit = TRUE)
    do_upload <- function(g) {
      two <- identical(g$mode, "two")
      fa <- input$up_all; fq <- input$up_q; fm <- input$up_meteo
      res <- tryCatch({
        if (two) {
          if (is.null(fq) || is.null(fm)) stop(VW_MSG$up_need_two, call. = FALSE)
          vw_up_load(q = fq$datapath[1], meteo = fm$datapath[1], labels = list(q = fq$name[1], meteo = fm$name[1]))
        } else {
          if (is.null(fa)) stop(VW_MSG$up_need_one, call. = FALSE)
          vw_up_load(all = fa$datapath[1], labels = list(all = fa$name[1]))
        }
      }, error = function(x) x)
      if (inherits(res, "error")) {
        send("vw-up-result", list(ok = FALSE, text = sprintf(VW_MSG$up_error, conditionMessage(res)), warn = list()))
        return()
      }
      id <- vw_up_id(res$df)
      nm <- trimws(as.character(g$name %||% ""))
      if (!nzchar(nm)) nm <- user_names[[id]] %||% sub("\\.[^.]*$", "", if (two) fq$name[1] else fa$name[1])
      assign(id, res$df, envir = user); user_names[[id]] <<- nm
      if (!id %in% user_ids()) user_ids(c(user_ids(), id))
      i <- res$info
      send("vw-up-result", list(ok = TRUE, warn = as.list(i$warn),
        text = sprintf(VW_MSG$up_ok, nm, format(i$from, "%d.%m.%Y"), format(i$to, "%d.%m.%Y"), i$q_days, i$miss_q,
                       i$miss_t, i$miss_p, if (i$has_ref) VW_MSG$up_has_ref else "")))
      push_rivers(id)
      set_river(id, vw_default_year(res$df))
    }
    shiny::observeEvent(input$up_sample, {
      d <- river_df(); qd <- which(!is.na(d$Q)); i <- qd[1]:min(qd[1] + 729L, nrow(d))
      s <- data.frame(Date = format(d$Date[i]), Q = d$Q[i], Temp = d$Temp[i], Prec = d$Prec[i])
      send("vw-download", list(name = "ssf_obrazec_dannyh.csv", text = vw_csv_text_df(s, "comma"), bom = FALSE,
                               note = VW_MSG$up_sample_done))
    })

    # --- вывод ---------------------------------------------------------------------------------------------
    output$shares <- shiny::renderUI({
      shiny::req(cur())
      if (!has_q()) return(NULL)
      mp <- if (!is.null(prev_on())) vw_year_metrics(prev_on(), win()) else NULL
      shiny::tagList(vw_shares_table(metrics(), mp, show_no_ref = cur()$has_ref), vw_window_note(yr(), mode(), cur()),
                     if (!is.null(mp)) shiny::tags$p(class = "vw-note vw-win-note vw-prev-note", VW_MSG$prev_line))
    })
    output$hydro <- shiny::renderPlot({
      shiny::req(cur())
      shiny::validate(shiny::need(has_q(), no_q_msg()))
      h <- session$clientData$output_hydro_height %||% 420
      g <- vw_plot_hydro(cur(), win(), ann_river(), prev_on(), height_px = h,
                         width_px = session$clientData$output_hydro_width %||% 1000)
      s <- sel()
      if (!is.null(s)) g <- g + ggplot2::annotate("rect", xmin = s[1] - 0.5, xmax = s[2] + 0.5, ymin = -Inf, ymax = Inf,
                                                  fill = VW_MARK, alpha = 0.16, colour = VW_MARK_TXT, linewidth = vw_lw(1))
      g
    }, res = VW_PLOT_RES)
    output$ref <- shiny::renderPlot({
      shiny::req(cur()); shiny::validate(shiny::need(has_q(), no_q_msg()))
      shiny::validate(shiny::need(!all(is.na(metrics()$ref)), VW_MSG$no_ref))
      vw_plot_ref(cur(), win())
    }, res = VW_PLOT_RES)
    output$meteo <- shiny::renderPlot({ shiny::req(cur()); vw_plot_meteo(cur(), win()) }, res = VW_PLOT_RES)
    output$tree <- shiny::renderPlot({
      shiny::req(cur()); shiny::validate(shiny::need(has_q(), no_q_msg())); vw_plot_tree(cur(), win())
    }, res = VW_PLOT_RES)
    output$hover_line <- shiny::renderUI({
      if (!is.null(sel()) || is.null(cur()) || !has_q()) return(NULL)
      h <- input$hydro_hover; f <- flash()
      if (is.null(h$x)) {
        return(shiny::div(class = "vw-hover vw-hover-empty", if (!is.null(f)) shiny::span(class = "vw-ok", f) else VW_MSG$hover_empty))
      }
      ht <- vw_hover_text(cur(), as.Date(round(h$x), origin = "1970-01-01"))
      if (is.character(ht)) return(shiny::div(class = "vw-hover", ht))
      shiny::div(class = "vw-hover", shiny::span(class = "vw-hover-main", ht$main), shiny::span(class = "vw-hover-ev", ht$event))
    })
    output$sel_panel <- shiny::renderUI({
      s <- sel(); if (is.null(s)) return(NULL)
      r <- shiny::isolate(cur()); sm <- vw_interval_summary(r, s[1], s[2])
      t <- htmltools::tags
      now <- function(sh, comps) {
        x <- sh[comps]; x <- x[!is.na(x) & x >= 0.005]; x <- x[order(-x)]
        if (!length(x)) return("—")
        paste(sprintf("%s %.2f", VW_COMP_NAME[names(x)], x), collapse = " · ")
      }
      t$div(class = "vw-sel", role = "region", `aria-label` = "пометка",
        t$div(class = "vw-sel-head",
          t$b(sprintf(VW_UI$ann_dates, format(s[1], "%d.%m.%Y"), format(s[2], "%d.%m.%Y"))),
          t$span(class = "vw-muted", sprintf(VW_UI$sel_days, as.integer(s[2] - s[1]) + 1L)),
          t$span(class = "vw-sel-now", t$span(class = "vw-muted", paste0(VW_UI$sel_now, ": SSF ")), now(sm$shares, VW_COMP),
                 if (!all(is.na(sm$ref))) list(t$span(class = "vw-muted", " · grwat "), now(sm$ref, VW_REF4)))),
        t$div(class = "vw-sel-choices", role = "group", `aria-label` = VW_UI$should,
          lapply(names(VW_SHOULD_BTN), function(k) t$button(type = "button", class = "vw-choice", `data-should` = k,
                                                            `aria-pressed` = "false", VW_SHOULD_BTN[[k]]))),
        t$div(class = "vw-sel-row",
          t$input(type = "text", id = "vw-comment", class = "vw-comment", placeholder = VW_UI$comment,
                  `aria-label` = VW_UI$comment, autocomplete = "off"),
          t$button(type = "button", id = "vw-ann-save", class = "vw-btn vw-btn-main", VW_MSG$save),
          t$button(type = "button", id = "vw-ann-cancel", class = "vw-btn", VW_MSG$cancel)),
        t$p(class = "vw-note vw-ann-dirty", hidden = NA, VW_MSG$ann_dirty),
        t$p(class = "vw-error vw-ann-err", role = "alert", hidden = NA))
    })
    output$ann_n <- shiny::renderText(as.character(nrow(ann_all())))
    output$ann_list <- shiny::renderUI({
      a <- ann_all(); t <- htmltools::tags
      if (!nrow(a)) return(t$p(class = "vw-empty", VW_MSG$no_ann))
      a <- a[order(-a$id), ]; p <- cur()$resolved; act <- active_ann()
      t$ul(class = "vw-ann-list", lapply(seq_len(nrow(a)), function(i) {
        x <- a[i, ]; is_act <- identical(act, x$id)
        t$li(class = paste("vw-ann", if (is_act) "vw-ann-active"), `data-id` = x$id,
          t$button(type = "button", class = "vw-ann-go", `data-id` = x$id,
            t$span(class = "vw-ann-num", sprintf("№%d", as.integer(x$id))),
            t$span(class = "vw-ann-where", sprintf("%s %d · %s", rname(x$river), as.integer(x$year),
                                                   sprintf(VW_UI$ann_dates, vw_ddmm(x$date_from), vw_ddmm(x$date_to)))),
            t$span(class = "vw-ann-what", VW_SHOULD_NAME[[x$should_be]] %||% x$should_be),
            if (nzchar(x$comment)) t$span(class = "vw-ann-comment", x$comment)),
          t$button(type = "button", class = "vw-link-btn vw-ann-del", `data-id` = x$id, VW_UI$ann_delete),
          t$div(class = "vw-ann-confirm", hidden = NA,
            t$span(sprintf(VW_UI$ann_delete_q, as.integer(x$id))),
            t$button(type = "button", class = "vw-btn vw-ann-del-yes", `data-id` = x$id, VW_UI$ann_delete_yes),
            t$button(type = "button", class = "vw-btn vw-ann-del-no", VW_UI$ann_delete_no)),
          if (is_act && !is.null(p) && !vw_ann_same_params(x, p, vw_defaults(P)))
            t$div(class = "vw-ann-params", t$span(VW_MSG$ann_params_differ),
                  t$button(type = "button", class = "vw-btn vw-ann-apply", `data-id` = x$id, VW_MSG$ann_apply)))
      }))
    })
    shiny::outputOptions(output, "ann_list", suspendWhenHidden = FALSE)
    shiny::outputOptions(output, "ann_n", suspendWhenHidden = FALSE)
    shiny::observe({ shiny::req(years()); shiny::isolate(push_years()) })
  }
}
