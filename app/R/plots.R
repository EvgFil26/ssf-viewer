# =====================================================================
# plots.R — панели просмотрщика v2 (ggplot2, устройство ragg, шрифт PT Sans).
# Выравнивание по времени: у всех панелей одна шкала дат (окно ± 0.5 сут, без отступов), одинаковые поля
# и НЕТ текста оси Y слева — подписи делений рисуются в фиксированном левом поле (clip = "off"), поэтому
# левый край поля данных у всех plotOutput одной ширины совпадает с точностью до пикселя.
# Единица измерения — маленькая подпись внутри поля сверху слева. Правых осей нет.
# =====================================================================

VW_MONTHS <- c("янв", "фев", "мар", "апр", "май", "июн", "июл", "авг", "сен", "окт", "ноя", "дек")
VW_PLOT_RES <- 96
VW_NEG_INF <- structure(-Inf, class = "Date")
VW_MARGIN_L <- 44     # px: левое поле под подписи делений (одинаковое у всех панелей)
VW_MARGIN_R <- 12
VW_FONT <- "PT Sans"; VW_FONT_N <- "PT Sans Narrow"

# px -> размер текста ggplot (мм) и толщина линий (linewidth, мм) при res = 96
vw_fs <- function(px) px * 0.75 / ggplot2::.pt
vw_lw <- function(px) px * 0.75 / ggplot2::.pt

# Регистрация шрифтов из www/fonts для ragg (systemfonts)
vw_register_fonts <- function(app_dir) {
  f <- function(x) normalizePath(file.path(app_dir, "www", "fonts", x), winslash = "/", mustWork = TRUE)
  systemfonts::register_font(VW_FONT, plain = f("PT_Sans-Web-Regular.ttf"), bold = f("PT_Sans-Web-Bold.ttf"),
                             italic = f("PT_Sans-Web-Italic.ttf"), bolditalic = f("PT_Sans-Web-Bold.ttf"))
  systemfonts::register_font(VW_FONT_N, plain = f("PT_Sans-Narrow-Web-Regular.ttf"), bold = f("PT_Sans-Narrow-Web-Bold.ttf"),
                             italic = f("PT_Sans-Narrow-Web-Regular.ttf"), bolditalic = f("PT_Sans-Narrow-Web-Bold.ttf"))
  invisible(TRUE)
}

vw_num_lab <- function(x) {
  s <- format(x, trim = TRUE, drop0trailing = TRUE, scientific = FALSE, big.mark = "")
  gsub("-", "−", s, fixed = TRUE)
}
vw_xscale <- function(win, labels = TRUE) {
  br <- seq(as.Date(format(win[1], "%Y-%m-01")), win[2], by = "month")
  br <- br[br >= win[1]]
  lab <- if (labels) function(x) ifelse(format(x, "%m") == "01", format(x, "янв %Y"), VW_MONTHS[as.integer(format(x, "%m"))])
         else function(x) rep("", length(x))
  ggplot2::scale_x_date(limits = c(win[1] - 0.5, win[2] + 0.5), expand = c(0, 0), breaks = br, labels = lab)
}
vw_theme <- function(top = 4, bottom = 2) {
  ggplot2::theme_void(base_family = VW_FONT, base_size = 13 * 0.75) +
    ggplot2::theme(legend.position = "none",
                   panel.grid.major.x = ggplot2::element_line(colour = "#F0F2F4", linewidth = vw_lw(1)),
                   panel.grid.major.y = ggplot2::element_line(colour = "#E9EDF0", linewidth = vw_lw(1)),
                   axis.text.x = ggplot2::element_text(family = VW_FONT_N, size = 13 * 0.75, colour = VW_INK2,
                                                       hjust = 0, margin = ggplot2::margin(3, 0, 0, 0)),
                   axis.ticks.x = ggplot2::element_line(colour = VW_LINE, linewidth = vw_lw(1)),
                   axis.ticks.length.x = ggplot2::unit(3, "pt"),
                   plot.background = ggplot2::element_rect(fill = "white", colour = NA),
                   plot.margin = ggplot2::margin(top * 0.75, VW_MARGIN_R * 0.75, bottom * 0.75, VW_MARGIN_L * 0.75))
}
# Подписи делений Y в левом поле (вместо оси): breaks — значения, f — подпись
vw_ylabels <- function(breaks, win, lab = vw_num_lab(breaks)) {
  ggplot2::annotate("text", x = VW_NEG_INF, y = breaks, label = paste0(lab, "  "), hjust = 1, vjust = 0.5,
                    family = VW_FONT_N, size = vw_fs(13), colour = VW_INK2)
}
vw_unit <- function(txt, y = Inf) {
  ggplot2::annotate("label", x = VW_NEG_INF, y = y, label = txt, hjust = 0, vjust = 1, family = VW_FONT, size = vw_fs(13),
                    colour = VW_INK2, fill = "#FFFFFFD9", border.colour = NA,
                    label.padding = ggplot2::unit(2, "pt"))
}
vw_breaks <- function(lo, hi, n = 4) { b <- pretty(c(lo, hi), n = n); b[b >= lo & b <= hi] }

# Слои стопкой: ymin/ymax каждой компоненты (разрывы по NA сохраняются)
vw_layers <- function(d, comps, pre = "") {
  m <- as.matrix(d[paste0(pre, comps)]); cum <- t(apply(m, 1, cumsum)); if (length(comps) == 1) cum <- t(cum)
  lo <- cbind(0, cum[, -ncol(cum), drop = FALSE])
  do.call(rbind, lapply(seq_along(comps), function(j)
    data.frame(Date = d$Date, comp = comps[j], ymin = lo[, j], ymax = cum[, j], stringsAsFactors = FALSE)))
}
vw_stack_layers <- function(d, comps, pre = "") {
  z <- vw_layers(d, comps, pre)
  z$comp <- factor(z$comp, levels = comps)
  list(ggplot2::geom_ribbon(ggplot2::aes(Date, ymin = ymin, ymax = ymax, fill = comp, group = comp), data = z,
                            colour = NA, na.rm = TRUE),
       ggplot2::geom_line(ggplot2::aes(Date, ymax, group = comp), data = z[z$comp != comps[length(comps)], ],
                          colour = "white", linewidth = vw_lw(0.8), na.rm = TRUE),
       ggplot2::scale_fill_manual(values = VW_COL, drop = FALSE))
}
vw_qmax <- function(r, win) { d <- vw_cut(r, win); max(c(d$Q, 1e-6), na.rm = TRUE) }

# --- Главный гидрограф ----------------------------------------------------------------------------------
# height_px — высота рисунка (для расчёта полосы событий в пикселях); ann — пометки этой реки;
# prev — прежний расчёт той же реки (пунктир и отметки изменённых дней) или NULL
vw_plot_hydro <- function(r, win, ann = NULL, prev = NULL, height_px = 420, width_px = 1000) {
  d <- vw_cut(r, win)
  ev <- vw_events_in(r, win[1], win[2])
  if (!is.null(ev) && nrow(ev)) { ev$depth <- vw_event_depth(ev); ev <- ev[ev$depth < 4, ] }
  # события глубже выбранного уровня (event_level): в расчёте не участвуют, в полосе — бледные
  hid <- r$hidden
  if (!is.null(hid)) { hid <- hid[hid$start <= win[2] & hid$end >= win[1] & hid$level <= 4, ]; hid$depth <- hid$level - 1 }
  nrow_b <- max(1, if (!is.null(ev) && nrow(ev)) max(ev$depth) + 1, if (!is.null(hid) && nrow(hid)) max(hid$depth) + 1)
  row_px <- 9; gap_px <- 3; band_px <- 8 + nrow_b * (row_px + gap_px) + if (!is.null(prev)) 10 else 2
  panel_px <- max(height_px - 4 - 24, 160)
  head_px <- 54                                      # сверху: метки сезона в две строки и буквы над пиками
  qtop <- vw_qmax(r, win) / (1 - head_px / (panel_px - band_px))
  u <- qtop / (panel_px - band_px)                   # данных на пиксель по Y
  ylo <- -band_px * u
  g <- ggplot2::ggplot() + vw_stack_layers(d, VW_COMP)
  # прежнее разделение — пунктир по границам слоёв
  if (!is.null(prev)) {
    b <- prev$daily[match(d$Date, prev$daily$Date), ]
    z <- vw_layers(b, VW_COMP[1:3])
    g <- g + ggplot2::geom_line(ggplot2::aes(Date, ymax, group = comp), data = z, colour = VW_INK, alpha = 0.85,
                                linewidth = vw_lw(1.1), linetype = "22", na.rm = TRUE)
  }
  g <- g + ggplot2::geom_line(ggplot2::aes(Date, Q), data = d, colour = VW_INK, linewidth = vw_lw(1.5), na.rm = TRUE) +
    ggplot2::geom_hline(yintercept = 0, colour = VW_INK2, linewidth = vw_lw(1))
  # пометки автора — жёлтые полосы с номером
  if (!is.null(ann) && nrow(ann)) {
    a <- ann[as.Date(ann$date_to) >= win[1] & as.Date(ann$date_from) <= win[2], ]
    if (nrow(a)) {
      a$x0 <- pmax(as.Date(a$date_from), win[1]) - 0.5; a$x1 <- pmin(as.Date(a$date_to), win[2]) + 0.5
      g <- g + ggplot2::geom_rect(ggplot2::aes(xmin = x0, xmax = x1), ymin = ylo, ymax = qtop, data = a,
                                  fill = VW_MARK, alpha = 0.16, colour = NA, inherit.aes = FALSE) +
        ggplot2::geom_text(ggplot2::aes(x = x0, label = paste0("№", id)), y = qtop - 34 * u, data = a,
                           hjust = -0.15, vjust = 1, size = vw_fs(13), family = VW_FONT, fontface = "bold",
                           colour = VW_MARK_TXT, inherit.aes = FALSE)
    }
  }
  # полоса событий под нулём: строки по вложенности, засечка в день пика
  if (!is.null(hid) && nrow(hid)) {
    hid$y1 <- -(8 + hid$depth * (row_px + gap_px)) * u; hid$y0 <- hid$y1 - row_px * u
    hid$x0 <- pmax(hid$start, win[1]) - 0.5; hid$x1 <- pmin(hid$end, win[2]) + 0.5
    g <- g + ggplot2::geom_rect(ggplot2::aes(xmin = x0, xmax = x1, ymin = y0, ymax = y1), data = hid, fill = "#E3E8EC",
                                colour = "white", linewidth = vw_lw(1), inherit.aes = FALSE)
  }
  if (!is.null(ev) && nrow(ev)) {
    ev$comp <- VW_GEN2COMP[ev$genesis]
    ev$y1 <- -(8 + ev$depth * (row_px + gap_px)) * u; ev$y0 <- ev$y1 - row_px * u
    ev$x0 <- pmax(ev$start, win[1]) - 0.5; ev$x1 <- pmin(ev$end, win[2]) + 0.5
    g <- g + ggplot2::geom_rect(ggplot2::aes(xmin = x0, xmax = x1, ymin = y0, ymax = y1, fill = comp), data = ev,
                                colour = "white", linewidth = vw_lw(1), inherit.aes = FALSE)
    pk <- ev[ev$peak >= win[1] & ev$peak <= win[2], ]
    if (nrow(pk)) g <- g + ggplot2::geom_segment(ggplot2::aes(x = peak, xend = peak, y = y0, yend = y1 + 2 * u), data = pk,
                                                 colour = VW_INK, linewidth = vw_lw(1.3), inherit.aes = FALSE)
    # буквы генезиса над пиками листьев (тёмные на белой плашке с цветной рамкой)
    lv <- ev[ev$leaf & ev$peak >= win[1] & ev$peak <= win[2], ]
    if (nrow(lv)) {
      lv$Qp <- d$Q[match(lv$peak, d$Date)]
      lv <- lv[!is.na(lv$Qp) & lv$Qp >= 0.05 * qtop, ]
      lv <- lv[order(-lv$Qp), ]
      keep <- logical(nrow(lv)); xs <- as.numeric(lv$peak)
      min_days <- 6 * as.numeric(diff(win)) / 365
      for (i in seq_len(nrow(lv))) keep[i] <- !any(keep[seq_len(i - 1)] & abs(xs[seq_len(i - 1)] - xs[i]) < min_days)
      lv <- lv[keep, ]
      if (nrow(lv)) {
        lv$lab <- VW_GEN_LETTER[lv$genesis]; lv$lab[is.na(lv$lab)] <- "?"
        # смешанный генезис: обе буквы, первая — чьей воды больше
        mix <- lapply(seq_len(nrow(lv)), function(i) vw_event_mix(lv[i, ]))
        two <- !vapply(mix, is.null, TRUE)
        lv$lab[two] <- vapply(mix[two], function(m) paste(VW_COMP_LETTER[names(m)], collapse = "+"), "")
        lv$comp[two] <- vapply(mix[two], function(m) names(m)[1], "")
        lv$y <- pmin(lv$Qp + 13 * u, qtop - 10 * u)
        lv$wd <- ifelse(two, 34, 17) * (as.numeric(diff(win)) + 1) / max(width_px - VW_MARGIN_L - VW_MARGIN_R, 200)
        g <- g + ggplot2::geom_tile(ggplot2::aes(peak, y, colour = comp, width = wd), height = 17 * u, data = lv, fill = "white",
                                    linewidth = vw_lw(1.6), inherit.aes = FALSE) +
          ggplot2::geom_text(ggplot2::aes(peak, y, label = lab), data = lv, family = VW_FONT, fontface = "bold",
                             size = vw_fs(12), colour = VW_INK, inherit.aes = FALSE) +
          ggplot2::scale_colour_manual(values = VW_COL)
      }
    }
  }
  # отметки дней, где разделение изменилось (> 1 % max Q окна) — нижний ряд поля
  if (!is.null(prev)) {
    cd <- vw_changed_days(r, prev, win)
    if (length(cd)) g <- g + ggplot2::annotate("segment", x = cd, xend = cd, y = ylo + 1 * u, yend = ylo + 7 * u,
                                               colour = VW_INK, linewidth = vw_lw(1.2))
  }
  # метки сезона сверху: начало половодья и сход снега
  s <- r$snow
  if (!is.null(s) && nrow(s)) {
    m <- rbind(data.frame(Date = s$t_on, txt = VW_UI$season_on), data.frame(Date = s$snow_end, txt = VW_UI$season_end))
    m <- m[!is.na(m$Date) & m$Date >= win[1] & m$Date <= win[2], ]
    if (nrow(m)) {
      m$lab <- sprintf(m$txt, format(m$Date, "%d.%m")); m <- m[order(m$Date), ]
      ndays <- as.numeric(diff(win)) + 1; ppd <- max(width_px - VW_MARGIN_L - VW_MARGIN_R, 200) / ndays
      right <- as.numeric(m$Date - win[1]) > 0.82 * ndays
      # подпись не залезает под подпись оси «Q, м³/с» слева сверху (в водохозяйственном окне половодье — у левого края)
      uw <- 7.5 * nchar(VW_UI$unit_q) + 14
      x0 <- ifelse(right, as.numeric(m$Date - win[1]) * ppd - 7.5 * nchar(m$lab) - 8,
                   pmax(as.numeric(m$Date - win[1]) * ppd + 6, uw))
      x1 <- x0 + 7.5 * nchar(m$lab) + 8
      lev <- integer(nrow(m)); for (i in seq_len(nrow(m))[-1]) if (x0[i] < x1[i - 1] + 8 && lev[i - 1] == 0) lev[i] <- 1L
      tx <- ifelse(right, as.numeric(m$Date - win[1]) * ppd - 6, ifelse(lev == 0, x0, as.numeric(m$Date - win[1]) * ppd + 6))
      g <- g + ggplot2::annotate("point", x = m$Date, y = qtop - (5 + 15 * lev) * u, shape = 25, size = 1.8, fill = VW_INK2,
                                 colour = VW_INK2) +
        ggplot2::annotate("text", x = win[1] + tx / ppd, y = qtop - (1 + 15 * lev) * u,
                          label = m$lab, hjust = ifelse(right, 1, 0), vjust = 1, family = VW_FONT, size = vw_fs(13),
                          colour = VW_INK2)
    }
  }
  br <- vw_breaks(0, qtop / 1.05)
  g + vw_ylabels(br, win) + vw_unit(VW_UI$unit_q, y = qtop) +
    ggplot2::scale_y_continuous(limits = c(ylo, qtop), expand = c(0, 0), breaks = br) +
    vw_xscale(win) + ggplot2::coord_cartesian(clip = "off") + vw_theme()
}

# --- grwat в той же шкале Q ------------------------------------------------------------------------------
vw_plot_ref <- function(r, win) {
  d <- vw_cut(r, win); qtop <- vw_qmax(r, win) * 1.13
  br <- vw_breaks(0, qtop / 1.05)
  ggplot2::ggplot() + vw_stack_layers(d, VW_REF4, "ref_") +
    ggplot2::geom_line(ggplot2::aes(Date, Q), data = d, colour = VW_INK, linewidth = vw_lw(1.5), na.rm = TRUE) +
    vw_ylabels(br, win) + vw_unit(VW_UI$unit_ref, y = qtop) +
    ggplot2::scale_y_continuous(limits = c(0, qtop), expand = c(0, 0), breaks = br) +
    vw_xscale(win) + ggplot2::coord_cartesian(clip = "off") + vw_theme()
}

# --- снег и осадки: температура, осадки, снегозапас, таяние (одна ось на ряд) -----------------------------
vw_plot_meteo <- function(r, win) {
  d <- vw_cut(r, win); p <- r$resolved %||% r$params
  vl <- NULL
  if (!is.null(r$snow) && nrow(r$snow)) {
    s <- r$snow
    vl <- do.call(rbind, lapply(names(VW_UI$vl), function(w) data.frame(Date = s[[w]], what = w)))
    vl <- vl[!is.na(vl$Date) & vl$Date >= win[1] & vl$Date <= win[2], ]
  }
  vlines <- function() if (!is.null(vl) && nrow(vl))
    ggplot2::geom_vline(xintercept = vl$Date, colour = VW_INK2, linewidth = vw_lw(1), linetype = "31")
  row <- function(g, lo, hi, unit, last = FALSE, n = 3) {
    br <- vw_breaks(lo, lo + 0.78 * (hi - lo), n)
    g + vlines() + vw_ylabels(br, win) + vw_unit(unit, y = hi) +
      ggplot2::scale_y_continuous(limits = c(lo, hi), expand = c(0, 0), breaks = br) +
      vw_xscale(win, labels = last) + ggplot2::coord_cartesian(clip = "off") +
      vw_theme(top = 4, bottom = if (last) 2 else 0) +
      (if (!last) ggplot2::theme(axis.text.x = ggplot2::element_blank(), axis.ticks.x = ggplot2::element_blank()))
  }
  # температура и пороги
  tr <- range(c(d$Temp, p$t_thresh, p$t_melt, 0), na.rm = TRUE); tr <- tr + c(-0.08, 0.25) * diff(tr)
  thr <- data.frame(y = p$t_thresh, lab = sprintf(VW_UI$thr_snow, vw_value_text("t_thresh", p$t_thresh)))
  if (!isTRUE(all.equal(p$t_melt, p$t_thresh)))
    thr <- rbind(thr, data.frame(y = p$t_melt, lab = sprintf(VW_UI$thr_melt, vw_value_text("t_melt", p$t_melt))))
  else thr$lab <- paste0(thr$lab, " · ", sprintf(VW_UI$thr_melt, ""))
  thr$lab <- trimws(thr$lab)
  gT <- ggplot2::ggplot() +
    ggplot2::geom_hline(yintercept = thr$y, colour = VW_INK2, linewidth = vw_lw(1), linetype = c("solid", "22")[seq_len(nrow(thr))]) +
    ggplot2::geom_line(ggplot2::aes(Date, Temp), data = d, colour = VW_METEO_COL[["temp"]], linewidth = vw_lw(1.2), na.rm = TRUE) +
    ggplot2::annotate("label", x = win[2], y = thr$y, label = thr$lab, hjust = 1, vjust = c(-0.15, 1.15)[seq_len(nrow(thr))],
                      family = VW_FONT, size = vw_fs(12), colour = VW_INK2, fill = "#FFFFFFD9", border.colour = NA,
                      label.padding = ggplot2::unit(1.5, "pt"))
  gT <- row(gT, tr[1], tr[2], VW_UI$unit_t)
  # осадки: твёрдые / жидкие
  z <- rbind(data.frame(Date = d$Date, v = d$Psolid, k = "solid"), data.frame(Date = d$Date, v = d$Pliquid, k = "liquid"))
  z$k <- factor(z$k, levels = c("liquid", "solid"))
  pm <- max(c(d$Psolid + d$Pliquid, 1), na.rm = TRUE) * 1.3
  gP <- ggplot2::ggplot() + ggplot2::geom_col(ggplot2::aes(Date, v, fill = k), data = z, width = 1, na.rm = TRUE) +
    ggplot2::scale_fill_manual(values = c(solid = VW_METEO_COL[["solid"]], liquid = VW_METEO_COL[["liquid"]])) +
    ggplot2::annotate("label", x = win[2], y = pm, hjust = 1, vjust = 1, label = "", fill = NA, border.colour = NA)
  gP <- row(gP, 0, pm, sprintf("%s: %s, %s", VW_UI$unit_p, VW_UI$p_solid, VW_UI$p_liquid))
  # снегозапас + вертикали с подписями
  hm <- max(c(d$Hsnow, 1), na.rm = TRUE) * 1.25
  gS <- ggplot2::ggplot() +
    ggplot2::geom_area(ggplot2::aes(Date, Hsnow), data = d, fill = VW_METEO_COL[["snow"]], colour = VW_METEO_COL[["liquid"]],
                       linewidth = vw_lw(0.8), na.rm = TRUE)
  if (!is.null(vl) && nrow(vl)) {
    vl <- vl[order(vl$Date), ]
    vl$lab <- paste(VW_UI$vl[vl$what], format(vl$Date, "%d.%m"))
    right <- as.numeric(vl$Date - win[1]) > 0.75 * as.numeric(diff(win))
    vl$y <- hm * (0.97 - 0.2 * ((seq_len(nrow(vl)) - 1) %% 4) - 0.1)
    gS <- gS + ggplot2::annotate("label", x = vl$Date, y = vl$y, label = vl$lab, hjust = ifelse(right, 1, 0), vjust = 1,
                                 family = VW_FONT, size = vw_fs(12), colour = VW_INK, fill = "#FFFFFFE0", border.colour = NA,
                                 label.padding = ggplot2::unit(1.5, "pt"))
  }
  gS <- row(gS, 0, hm, VW_UI$unit_snow)
  # таяние
  mm <- max(c(d$Melt, 1), na.rm = TRUE) * 1.3
  gM <- ggplot2::ggplot() + ggplot2::geom_col(ggplot2::aes(Date, Melt), data = d, width = 1, fill = VW_METEO_COL[["liquid"]], na.rm = TRUE)
  gM <- row(gM, 0, mm, VW_UI$unit_melt, last = TRUE)
  patchwork::wrap_plots(gT, gP, gS, gM, ncol = 1, heights = c(1, 0.8, 1.15, 0.8)) +
    patchwork::plot_annotation(theme = ggplot2::theme(plot.margin = ggplot2::margin(0, 0, 0, 0)))
}

# --- дерево Уиткина --------------------------------------------------------------------------------------
vw_plot_tree <- function(r, win) {
  tr <- r$tree; d0 <- r$daily$Date[1]
  g <- ggplot2::ggplot()
  if (!is.null(tr) && nrow(tr)) {
    t <- data.frame(x0 = d0 + (tr$xmin - 1) - 0.5, x1 = d0 + (tr$xmax - 1) + 0.5, y0 = tr$ymin, y1 = tr$ymax,
                    type = tr$type, sig = tr$is_significant & tr$type == "Peak", gen = tr$genesis)
    t <- t[t$x1 >= win[1] & t$x0 <= win[2], ]
    t$comp <- ifelse(t$sig, VW_GEN2COMP[t$gen], NA)
    t$x0 <- pmax(t$x0, win[1] - 0.5); t$x1 <- pmin(t$x1, win[2] + 0.5)
    t$y0 <- pmax(t$y0, 2); t$y1 <- pmin(t$y1, 43)
    pk <- t$type == "Peak"
    g <- g + ggplot2::geom_rect(ggplot2::aes(xmin = x0, xmax = x1, ymin = y0, ymax = y1), data = t[!pk, ],
                                fill = NA, colour = "#C3CBD2", linewidth = vw_lw(0.6)) +
      ggplot2::geom_rect(ggplot2::aes(xmin = x0, xmax = x1, ymin = y0, ymax = y1), data = t[pk & !t$sig, ],
                         fill = "#E6E9EC", colour = "#B5BEC6", linewidth = vw_lw(0.6)) +
      ggplot2::geom_rect(ggplot2::aes(xmin = x0, xmax = x1, ymin = y0, ymax = y1, fill = comp), data = t[t$sig, ],
                         alpha = 0.6, colour = VW_INK, linewidth = vw_lw(0.8)) +
      ggplot2::scale_fill_manual(values = VW_COL)
  }
  br <- c(2, 5, 10, 20, 40)
  g + vw_ylabels(br, win) + vw_unit(VW_UI$unit_sigma, y = 43) +
    ggplot2::scale_y_log10(limits = c(2, 43), breaks = br, expand = c(0, 0)) +
    vw_xscale(win) + ggplot2::coord_cartesian(clip = "off") + vw_theme()
}
