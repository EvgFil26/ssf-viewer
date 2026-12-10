# =====================================================================
# app_ui.R — разметка просмотрщика v2. Сетка на весь экран: слева верхняя строка + прокручиваемая колонка
# (таблица долей, гидрограф, строка под графиком, дополнительные панели), справа 340 px — вкладки
# «параметры» и «пометки». Состояние ползунков живёт на клиенте (www/viewer.js); начальные значения,
# наборы снега, шкалы и подсказки передаются JSON-ом (script#vw-config).
# =====================================================================

vw_config_json <- function(P, rivers = VW_RIVERS) {
  jsonlite::toJSON(list(
    defaults = vw_defaults(P), snow_sets = vw_snow_sets(P), sliders = VW_SLIDERS, ids = VW_SLIDER_IDS,
    tips = VW_TIPS, msg = VW_MSG, up_max_mb = VW_UP_MAX_MB, ui = VW_UI[c("own", "ms", "cached")], month_gen = VW_MONTH_GEN,
    names = c(lapply(VW_SLIDERS, `[[`, "name"), list(base = "базис", base_method = VW_UI$base_method,
                                                     expand = VW_UI$expand, order_rule = VW_UI$order_rule)),
    no_unit = VW_VALUE_NO_UNIT, trim0 = c("mf", "t_thresh", "t_melt", "rain_sum_p", "lag_k"),
    filter_use = VW_FILTER_USE, methods = as.list(VW_BASE_METHODS),
    groups = VW_GROUPS, rivers = as.list(rivers)), auto_unbox = TRUE, digits = NA, null = "null")
}

# «?» у параметра: подсказка при наведении/фокусе (свой тултип), щелчок — справка на #help-<help>
vw_q <- function(tip, help, label) {
  shiny::tags$button(type = "button", class = "vw-q", `data-tip` = tip, `data-help` = help,
                     `aria-label` = paste0(VW_UI$help, ": ", label), "?")
}
vw_reset1 <- function(id, label) {
  shiny::tags$button(type = "button", class = "vw-reset1", `data-reset` = id, hidden = NA,
                     title = NULL, `aria-label` = paste0(VW_UI$reset1, ": ", label), `data-tip` = VW_UI$reset1, "↺")
}

# hide — строка скрыта до первой отрисовки клиентом (параметр фильтра, не действующий при умолчаниях)
vw_slider_row <- function(id, def, extra = NULL, hide = !vw_param_active(id, "B0", "lynehollick")) {
  s <- VW_SLIDERS[[id]]
  pct <- function(v) sprintf("%.2f%%", 100 * (v - s$min) / (s$max - s$min))
  shiny::div(class = "vw-param", `data-id` = id, hidden = if (isTRUE(hide)) NA,
    shiny::div(class = "vw-param-head",
      shiny::tags$label(class = "vw-param-name", `for` = paste0("sl-", id), s$name),
      extra,
      shiny::tags$span(class = "vw-param-val", id = paste0("val-", id), vw_value_text(id, def)),
      vw_q(s$tip, id, s$name), vw_reset1(id, s$name)),
    shiny::div(class = "vw-range",
      shiny::div(class = "vw-range-track", `aria-hidden` = "true",
        if (!is.null(s$f3))   # у filter_k, filter_c, filter_aq проверенного участка нет — только засечка умолчания
          shiny::div(class = "vw-range-f3", style = sprintf("left:%s;width:%s", pct(s$f3[1]),
                                                           sprintf("%.2f%%", 100 * diff(s$f3) / (s$max - s$min)))),
        shiny::div(class = "vw-range-def", style = sprintf("left:%s", pct(def)))),
      shiny::tags$input(type = "range", id = paste0("sl-", id), class = "vw-slider", `data-id` = id,
                        min = s$min, max = s$max, step = s$step, value = def,
                        `aria-describedby` = paste0("val-", id))))
}
# Строка выбора «название [вариант ▾] техническое имя ? ↺» (фильтр базиса, границы событий)
vw_select_row <- function(id, choices, def, short, label, tip) {
  shiny::div(class = "vw-methodrow", `data-id` = id,
    shiny::tags$label(class = "vw-param-name", `for` = paste0("sel-", id), short),
    shiny::tags$select(id = paste0("sel-", id), class = "vw-method-select",
      lapply(names(choices), function(m) shiny::tags$option(value = m, selected = if (m == def) NA, choices[[m]]))),
    shiny::tags$span(class = "vw-code", id = paste0("code-", id), def),
    vw_q(tip, id, label), vw_reset1(id, label))
}
vw_group <- function(key) shiny::div(class = "vw-group", shiny::span(VW_GROUPS[[key]]))

vw_params_tab <- function(P) {
  d <- vw_defaults(P); sets <- names(vw_snow_sets(P))
  t_melt_same <- shiny::tags$label(class = "vw-inline-check",
    shiny::tags$input(type = "checkbox", id = "cb-t_melt_same", checked = NA), VW_UI$t_melt_same)
  shiny::tagList(
    shiny::div(class = "vw-params-scroll",
      vw_group("snow"),
      shiny::div(class = "vw-snowset",
        shiny::span(class = "vw-param-name", VW_UI$snow_set),
        shiny::div(class = "vw-seg", role = "group", `aria-label` = VW_UI$snow_set,
          lapply(sets, function(k) shiny::tags$button(type = "button", class = "vw-seg-btn vw-set-btn", `data-set` = k,
                                                      `aria-pressed` = if (k == "2") "true" else "false", k))),
        shiny::span(class = "vw-own", id = "vw-own", hidden = NA, VW_UI$own),
        vw_q(VW_TIPS$snow_set, "params", VW_UI$snow_set)),
      vw_slider_row("mf", d$mf), vw_slider_row("t_thresh", d$t_thresh),
      vw_slider_row("t_melt", d$t_melt, extra = t_melt_same),
      vw_group("events"),
      vw_slider_row("sig_levels", d$sig_levels), vw_slider_row("noise_k", d$noise_k),
      vw_select_row("expand", VW_EXPAND_MODES, d$expand, VW_UI$expand_short, VW_UI$expand, VW_TIPS$expand),
      vw_group("genesis"),
      vw_slider_row("noinput_frac", d$noinput_frac), vw_slider_row("rain_sum_p", d$rain_sum_p),
      vw_slider_row("spring_first_day", d$spring_first_day),
      vw_slider_row("lag_k", d$lag_k), vw_slider_row("lag_min", d$lag_min),
      vw_group("base"),
      shiny::div(class = "vw-baserow",
        shiny::div(class = "vw-seg", role = "radiogroup", `aria-label` = "базис",
          shiny::tags$button(type = "button", class = "vw-seg-btn vw-base-btn", role = "radio", `data-base` = "B0",
                             `aria-checked` = "true", VW_UI$base_B0),
          shiny::tags$button(type = "button", class = "vw-seg-btn vw-base-btn", role = "radio", `data-base` = "B2c",
                             `aria-checked` = "false", VW_UI$base_B2c)),
        vw_q(VW_TIPS$base, "base", "базис"), vw_reset1("base", "базис")),
      vw_select_row("base_method", VW_BASE_METHODS, d$base_method, VW_UI$base_method_short, VW_UI$base_method,
                    VW_TIPS$base_method),
      vw_slider_row("filter_a", d$filter_a), vw_slider_row("filter_k", d$filter_k),
      vw_slider_row("filter_c", d$filter_c), vw_slider_row("filter_aq", d$filter_aq),
      shiny::div(class = "vw-note", id = "vw-filter-off", hidden = NA, VW_MSG$filter_off),
      shiny::div(class = "vw-checkrow",
        shiny::tags$label(class = "vw-check", shiny::tags$input(type = "checkbox", id = "cb-order_rule", checked = NA),
                          VW_UI$order_rule),
        vw_q(VW_TIPS$order_rule, "order", VW_UI$order_rule), vw_reset1("order_rule", VW_UI$order_rule))),
    shiny::div(class = "vw-recalc",
      shiny::div(class = "vw-status", id = "vw-status", `aria-live` = "polite",
                 shiny::span(id = "vw-status-text", VW_MSG$clean), shiny::span(class = "vw-ms", id = "vw-ms")),
      shiny::div(class = "vw-error", id = "vw-error", role = "alert", hidden = NA),
      shiny::div(class = "vw-btnrow",
        shiny::tags$button(type = "button", id = "vw-recalc", class = "vw-btn vw-btn-main", disabled = NA, VW_MSG$recalc),
        shiny::tags$button(type = "button", id = "vw-reset", class = "vw-btn", VW_MSG$reset)),
      shiny::div(class = "vw-checkrow",
        shiny::tags$label(class = "vw-check", shiny::tags$input(type = "checkbox", id = "cb-auto"), VW_UI$auto),
        vw_q(VW_TIPS$auto, "screen", VW_UI$auto)),
      shiny::div(class = "vw-checkrow",
        shiny::tags$label(class = "vw-check", shiny::tags$input(type = "checkbox", id = "cb-prev", checked = NA), VW_UI$prev),
        vw_q(VW_TIPS$prev, "screen", VW_UI$prev))))
}

# Вкладка «данные»: загрузка своих рядов и выгрузка результата
vw_data_tab <- function(webr = FALSE) {
  t <- shiny::tags
  radio <- function(name, value, label, checked = FALSE)
    t$label(class = "vw-radio", t$input(type = "radio", name = name, value = value, checked = if (checked) NA), t$span(label))
  file_in <- function(id, label)
    t$div(class = "vw-file", t$label(class = "vw-file-lab", `for` = id, label),
          t$input(type = "file", id = id, class = "vw-file-input", accept = ".csv,.txt,.tsv,.dat,text/csv,text/plain"))
  shiny::div(class = "vw-params-scroll vw-data",
    t$h3(class = "vw-data-h", VW_UI$up_title),
    t$div(class = "vw-seg vw-up-mode", role = "radiogroup", `aria-label` = VW_UI$up_title,
      t$button(type = "button", class = "vw-seg-btn", role = "radio", `data-up` = "one", `aria-checked` = "true", VW_UI$up_one),
      t$button(type = "button", class = "vw-seg-btn", role = "radio", `data-up` = "two", `aria-checked` = "false", VW_UI$up_two)),
    t$div(class = "vw-up-one", file_in("up_all", VW_UI$up_file_all)),
    t$div(class = "vw-up-two", hidden = NA, file_in("up_q", VW_UI$up_file_q), file_in("up_meteo", VW_UI$up_file_meteo)),
    t$div(class = "vw-file", t$label(class = "vw-file-lab", `for` = "vw-up-name", VW_UI$up_name),
          t$input(type = "text", id = "vw-up-name", class = "vw-text", placeholder = VW_UI$up_name_ph, autocomplete = "off")),
    t$div(class = "vw-btnrow",
      t$button(type = "button", id = "vw-up-go", class = "vw-btn vw-btn-main", VW_UI$up_go),
      t$button(type = "button", id = "vw-up-sample", class = "vw-link-btn", VW_UI$up_sample)),
    t$p(class = "vw-ok vw-up-status", id = "vw-up-status", role = "status", hidden = NA),
    t$ul(class = "vw-note vw-up-warn", id = "vw-up-warn", hidden = NA),
    t$p(class = "vw-error", id = "vw-up-err", role = "alert", hidden = NA),
    t$p(class = "vw-note", VW_UI$up_format),
    t$p(class = "vw-note", if (webr) VW_UI$up_web else VW_UI$up_local),
    t$h3(class = "vw-data-h", VW_UI$exp_title),
    t$fieldset(class = "vw-fieldset", t$legend(VW_UI$exp_period),
      radio("vw-exp-period", "year", VW_UI$exp_this_year, TRUE),
      t$div(class = "vw-muted vw-exp-year", id = "vw-exp-year", ""),
      radio("vw-exp-period", "custom", VW_UI$exp_custom),
      t$div(class = "vw-exp-dates",
        t$label(`for` = "vw-exp-from", VW_UI$exp_from), t$input(type = "date", id = "vw-exp-from", class = "vw-date"),
        t$label(`for` = "vw-exp-to", VW_UI$exp_to), t$input(type = "date", id = "vw-exp-to", class = "vw-date"))),
    t$fieldset(class = "vw-fieldset", t$legend(VW_UI$exp_fmt),
      radio("vw-exp-fmt", "comma", VW_EXPORT_FMT[["comma"]], TRUE), radio("vw-exp-fmt", "excel", VW_EXPORT_FMT[["excel"]])),
    t$div(class = "vw-exp-files",
      lapply(names(VW_EXPORT_WHAT), function(k) t$button(type = "button", class = "vw-btn vw-exp-btn", `data-what` = k, VW_EXPORT_WHAT[[k]]))),
    t$p(class = "vw-ok", id = "vw-exp-status", role = "status", hidden = NA),
    t$p(class = "vw-error", id = "vw-exp-err", role = "alert", hidden = NA),
    t$p(class = "vw-note", VW_UI$exp_note))
}

vw_ui <- function(ctx) {
  P <- ctx$P
  ex <- vw_read_examples(ctx$paths$app)
  help <- tryCatch(vw_help_html(P, ex), error = function(e) vw_help_html(P, NULL))
  top <- shiny::tags$header(class = "vw-top",
    shiny::tags$select(id = "river", class = "vw-select vw-river", `aria-label` = VW_UI$river,
      lapply(ctx$river_ids, function(k) shiny::tags$option(value = k, selected = if (k == ctx$default_river) NA, vw_river_name(k)))),
    shiny::div(class = "vw-yearnav",
      shiny::tags$button(type = "button", class = "vw-icon-btn", `data-nav` = "year", `data-step` = "-1",
                         `aria-label` = VW_UI$year_prev, "◀"),
      shiny::tags$select(id = "year", class = "vw-select vw-year", `aria-label` = VW_UI$year,
                         shiny::tags$option(value = ctx$default_year, selected = NA, ctx$default_year)),
      shiny::tags$button(type = "button", class = "vw-icon-btn", `data-nav` = "year", `data-step` = "1",
                         `aria-label` = VW_UI$year_next, "▶")),
    shiny::div(class = "vw-seg vw-mode", role = "radiogroup", `aria-label` = "окно года",
      shiny::tags$button(type = "button", class = "vw-seg-btn", role = "radio", `data-mode` = "cal", `aria-checked` = "true", VW_UI$cal),
      shiny::tags$button(type = "button", class = "vw-seg-btn", role = "radio", `data-mode` = "hyd", `aria-checked` = "false", VW_UI$hyd),
      shiny::tags$button(type = "button", class = "vw-seg-btn", role = "radio", `data-mode` = "wm", `aria-checked` = "false", VW_UI$wm)),
    shiny::div(class = "vw-top-spacer"),
    shiny::tags$button(type = "button", id = "vw-help-btn", class = "vw-link-btn", `aria-expanded` = "false", VW_UI$help))
  panel <- function(id, key, h) shiny::div(class = "vw-panel", id = paste0("panel-", id), hidden = NA,
                                           shiny::plotOutput(id, height = h, width = "100%"))
  left <- shiny::tags$main(class = "vw-left",
    top,
    shiny::div(class = "vw-scroll", id = "vw-scroll",
      shiny::div(class = "vw-table-wrap", shiny::uiOutput("shares")),
      shiny::div(class = "vw-hydro-wrap", id = "vw-hydro-wrap",
        shiny::plotOutput("hydro", height = "100%", width = "100%",
                          brush = shiny::brushOpts("hydro_brush", direction = "x", fill = VW_MARK, stroke = VW_MARK_TXT,
                                                   opacity = 0.25, delay = 250, delayType = "debounce", resetOnNew = TRUE),
                          hover = shiny::hoverOpts("hydro_hover", delay = 80, delayType = "throttle", nullOutside = TRUE))),
      shiny::div(class = "vw-under",
        shiny::uiOutput("hover_line"), shiny::uiOutput("sel_panel")),
      shiny::div(class = "vw-toggles",
        shiny::span(class = "vw-toggles-lab", VW_UI$show),
        shiny::tags$button(type = "button", class = "vw-toggle", `data-panel` = "ref", `aria-pressed` = "false", VW_UI$panel_ref),
        shiny::tags$button(type = "button", class = "vw-toggle", `data-panel` = "meteo", `aria-pressed` = "false", VW_UI$panel_meteo),
        shiny::tags$button(type = "button", class = "vw-toggle", `data-panel` = "tree", `aria-pressed` = "false", VW_UI$panel_tree)),
      panel("ref", "ref", "190px"), panel("meteo", "meteo", "330px"), panel("tree", "tree", "200px")),
    shiny::tags$aside(class = "vw-help", id = "vw-help", hidden = NA, `aria-label` = VW_UI$help, tabindex = "-1",
      shiny::div(class = "vw-help-head", shiny::tags$h2(VW_UI$help),
                 shiny::tags$button(type = "button", id = "vw-help-close", class = "vw-link-btn", VW_UI$help_close)),
      shiny::div(class = "vw-help-body", id = "vw-help-body", help)))
  right <- shiny::tags$aside(class = "vw-right",
    shiny::div(class = "vw-tabs", role = "tablist",
      shiny::tags$button(type = "button", class = "vw-tab", role = "tab", id = "tabbtn-params", `aria-selected` = "true",
                         `aria-controls` = "tab-params", VW_UI$tab_params),
      shiny::tags$button(type = "button", class = "vw-tab", role = "tab", id = "tabbtn-ann", `aria-selected` = "false",
                         `aria-controls` = "tab-ann", VW_UI$tab_ann, " ", shiny::textOutput("ann_n", inline = TRUE)),
      shiny::tags$button(type = "button", class = "vw-tab", role = "tab", id = "tabbtn-data", `aria-selected` = "false",
                         `aria-controls` = "tab-data", VW_UI$tab_data)),
    shiny::tags$section(class = "vw-tabpanel vw-tab-params", id = "tab-params", role = "tabpanel", vw_params_tab(P)),
    shiny::tags$section(class = "vw-tabpanel vw-tab-ann", id = "tab-ann", role = "tabpanel", hidden = NA,
                        shiny::uiOutput("ann_list")),
    shiny::tags$section(class = "vw-tabpanel vw-tab-data", id = "tab-data", role = "tabpanel", hidden = NA,
                        vw_data_tab(isTRUE(ctx$webr))))
  shiny::tagList(
    shiny::tags$head(
      shiny::tags$meta(name = "viewport", content = "width=device-width, initial-scale=1"),
      shiny::tags$title("Просмотрщик SSF"),
      shiny::tags$link(rel = "stylesheet", href = "viewer.css"),
      shiny::tags$script(id = "vw-config", type = "application/json", shiny::HTML(vw_config_json(P, ctx$river_ids))),
      shiny::tags$script(src = "viewer.js")),
    shiny::div(class = "vw-app", left, right, shiny::div(id = "vw-tip", class = "vw-tip", role = "tooltip", hidden = NA)))
}
