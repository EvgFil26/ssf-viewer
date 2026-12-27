# =====================================================================
# ssf_proto.R (v15) — прототип расчленения суточного гидрографа «SSF + модель снеготаяния»
#   (модель A″ + лаг талой воды по подъёму события, настраиваемый; выбор фильтра базиса)
# v15 против v14 (копия v14 — params15/ssf_proto_v14_final.R; решение автора 27.12.2026; числа — params15/README.md):
#   нет ни дождя, ни таяния — река живёт на базисном стоке: через DRY_FROM суток без воды дождь и оттепели начинают переходить в базис,
#   к DRY_TO суткам переходят целиком (.ssf_dry); базис растёт не быстрее 5 % в сутки, поэтому крутой подъём
#   остаётся паводком; событие, от которого над базисом осталось меньше порога паводка, событием не считается.
#   Половодья после его начала правило не касается. v14 побитово: ssf_params(.rules = "v14").
# v14 против v13 (копия v13 — params14/ssf_proto_v13_final.R; решение автора 22.12.2026; числа — params14/README.md):
#   половодье начинается с первого таяния после максимума снегозапаса, а не в день минимума расхода (.ssf_onset); если модель снега таяния
#   до подъёма не видит — в день минимума расхода, как раньше; талая вода до начала половодья — оттепель;
#   расчёт в 3 раза быстрее при том же результате; expand снова основной параметр. v13 побитово: ssf_params(.rules = "v13").
# v13 против v12 (копия v12 — params13/ssf_proto_v12_final.R; решение автора 22.12.2026; числа — params13/README.md):
#   базис не падает вместе с паводком: за сутки он теряет не больше 1 − BASE_FALL_K = 5 % (.ssf_limit_fall);
#   нет занижения базиса в начале и конце ряда (.ssf_bf_recursive, init0);
#   мелкие колебания, для которых модель не видит воды, получают генезис по снегу и сезону, а не уходят в базис: базис — всегда кривая метода;
#   base_method = "kudelin" — расчленение Б. И. Куделина (.ssf_kudelin); порог шума noise_k — к высоте волны (умолчание 0 — выключен);
#   основные параметры — также t_melt, sig_levels, noise_k, base_method. v12 побитово: ssf_params(.rules = "v12").
# v12 против v11 (копия v11 — params12/ssf_proto_v11_final.R; решение автора 22.12.2026: минимум важных параметров; числа — params12/README.md):
#   основных параметров четыре — mf, t_thresh, wave_h, filter_a; остальные стали дополнительными или константами;
#   базис не повторяет расход в начале паводка: в последнем проходе фильтра быстрый сток не меньше нуля (.base_pos);
#   «снег без воды»: порог не больше NOINPUT_MAX = 5 мм (при большом снегозапасе обычный дождь считался «отсутствием воды»);
#   предел роста базиса (base = "B2c") и уровень событий (event_level) удалены. v11 побитово: ssf_params(.rules = "v11").
# v11 против v10 (копия v10 — params11/ssf_proto_v10_final.R; замечания коллеги, 22.12.2026; оценка — params11/README.md):
#   порог события — высота волны над соседними впадинами не меньше wave_h среднего расхода гидрологического года (вместо
#   порога шума noise_k · median|dQ|, который на малых реках в несколько раз больше среднего расхода);
#   подъём считается от дня, когда расход действительно пошёл вверх (rise_f), лаг L = lag_k · подъём (не меньше lag_min)
#   или задан в сутках (lag_days); вода, растаявшая до начала подъёма, учитывается с весом, убывающим к границе окна;
#   вне половодья событие, где есть и дождь, и талая вода, делится между ними по доле воды (смешанный генезис);
#   хвост спада и слой половодья после схода снега могут только убывать — новый подъём судится по своей воде;
#   при expand = lxx, none начало подъёма ищется от минимума расхода в ближайшей впадине, поэтому генезис как при qmin;
#   v10 воспроизводится побитово: ssf_params(.rules = "v10").
# v10 против v9 (копия v9 — params10/ssf_proto_v9_final.R; решение автора 22.12.2026: стока без происхождения не бывает):
#   событие, в котором талая вода не преобладает, — дождевой паводок при любом слое дождя (порог rain_sum_p = 5 мм
#   больше не нужен и убран из видимых параметров, их стало 9); мелкие волны вне значимых событий получают генезис по
#   тем же признакам (.ssf_small_waves), а если на подъёме не было ни дождя, ни таяния — относятся к базису;
#   столбца Qunattr в выходе нет. v9 воспроизводится побитово: ssf_params(.rules = "v10", .all_genesis = FALSE).
# v9 против v8 (копия v8 — params9/ssf_proto_v8_final.R):
#   лаг L = min(TAU_MAX, max(lag_min, ceiling(lag_k · (пик − начало)))); lag_k (был константой LAG_RISE_K) и
#   lag_min (новый, 5 сут — вариант F1b из params9) видны пользователю;
#   половодье у события, начавшегося после схода снега, — только при доле талой воды ms >= SOFT_LO
#   (вариант F2b; скрытый .spring_ms = FALSE — как v8);
#   base_method — фильтр базиса B0: lynehollick | chapman | boughton | jakeman | maxwell (как grwat::gr_baseflow),
#   параметры filter_k, filter_c, filter_aq.
#   v8 воспроизводится побитово: ssf_params(.rules = "v10", lag_min = 0, .spring_ms = FALSE, .all_genesis = FALSE).
#   expand — раздвижение границ пиков нижнего уровня σ (три варианта НИР, гл. 3.2): "qmin" — до минимумов Q в
#   соседних впадинах (умолчание, как прежде) | "lxx" — до максимумов второй производной в соседних впадинах |
#   "none" — без раздвижения (границы — нули второй производной, «чистый» SSF). При "lxx" и "none" быстрый сток
#   между событиями делится в день минимума Q: спад — цвет предыдущего события, подъём — следующего.
# ---------------------------------------------------------------------
# Чистые функции на базовом R: без глобальных переменных, путей, source, печати и записи файлов.
# Открытые функции:
#   ssf_params()    — параметры (4 основных, дополнительные, константы) с описанием в attr "description";
#   ssf_snow()      — модель снега degree-day: Melt, Hsnow, Rain;
#   ssf_tree()      — дерево Уиткина (прямоугольники узлов) по кускам ряда;
#   ssf_events()    — значимые события, лаг талой воды события, генезис (правило порядка, мягкая зона);
#   ssf_baseflow()  — базис: фильтр по всему ряду (base_method);
#   ssf_separate()  — всё вместе, выход в формате grwat::gr_separate().
# Источник алгоритма — ssf_feature/aprime2 (конфигурация CFG_A2F), ssf_feature/aprime,
# ssf_final/ssf_separation.r. Отличия от A″:
#   1) два исправления дерева (см. .ssf_layers и .ssf_realign), отключаемые недокументированными
#      параметрами .fix_lxx и .fix_match (только для тестов регрессии);
#   2) лаг талой воды L — у каждого события свой: окно талой воды [начало − L, пик],
#      L = min(TAU_MAX, max(lag_min, ceiling(lag_k · (пик − начало)))); в A″ — один τ_m, оцениваемый по всему ряду
#      (результат зависел от длины ряда). Прежнее поведение — недокументированный параметр .tau:
#      .tau = "series" — τ_m по ряду (регрессия с A″), .tau = число — один лаг на все события;
#   3) порог таяния по умолчанию равен t_thresh (набор 2: оба 1 °C, как прежде) и следует за ним
#      при правке списка параметров после создания (.ssf_t_melt, .ssf_resolve_params);
#   4) правило порядка выключается order_rule = FALSE.
# Правки по ревью reports/review_proto.md (зам. 5, 6, 9) результат при параметрах по умолчанию не меняют —
# tests/test_proto_v8_frozen.R: identical() с params8/ssf_proto_v8.R (наборы 1–3, 5 рек).
# Внутренние функции — с префиксом .ssf_.
# =====================================================================

# --- Параметры ---------------------------------------------------------------------------------
# snow_set: набор модели снега (умолчание 2 — предварительное решение автора 12.11.2026): 1 — mf 1, T_THRESH 1, T_MELT 0;
#   2 — 3, 1, = t_thresh; 3 — 1.5, 0, 1. Явно заданные mf / t_thresh / t_melt заменяют значения набора;
#   t_melt = NULL — «как в наборе» (в наборах 1 и 3 — их t_melt; в наборе 2 — порог таяния равен t_thresh).
#   Набор 2 без явного t_melt: в p$t_melt — число (= t_thresh на момент создания), а скрытый признак
#   .t_melt_auto хранит это же число; пока p$t_melt не изменён, порог таяния СЛЕДУЕТ за t_thresh и после
#   создания (p$t_thresh <- 0, modifyList(ssf_params(), list(t_thresh = 0)) — как ssf_params(t_thresh = 0)).
#   Согласование — .ssf_resolve_params() в ssf_separate и ssf_snow.
# order_rule: правило порядка генезиса (после начала половодья t_on — оттепель -> половодье, после схода
#   снега — тоже половодье; на суточном ряду Qthaw -> Qspri после t_on). FALSE — правило не применяется.
# Недокументированные: .tau — лаг талой воды (NULL — по подъёму события; число — один лаг на все события;
#   "series" — τ_m по ряду, как A″); .fix_lxx, .fix_match — исправления дерева (тесты регрессии).
.ssf_expand_modes <- function() c("qmin", "lxx", "none")
.ssf_base_methods <- function() c("lynehollick", "chapman", "boughton", "jakeman", "maxwell", "kudelin")
.ssf_snow_sets <- function() list(`1` = list(mf = 1, t_thresh = 1, t_melt = 0), `2` = list(mf = 3, t_thresh = 1, t_melt = NULL),
                                  `3` = list(mf = 1.5, t_thresh = 0, t_melt = 1))
ssf_params <- function(snow_set = 2, ..., base_method = "lynehollick", expand = "qmin") {
  sets <- .ssf_snow_sets()
  if (length(snow_set) != 1 || !as.character(snow_set) %in% names(sets)) stop("snow_set должен быть 1, 2 или 3")
  base_method <- match.arg(base_method, .ssf_base_methods())
  expand <- match.arg(expand, .ssf_expand_modes())
  s <- sets[[as.character(snow_set)]]
  p <- list(
    # основные — видны пользователю: снег (t_melt NULL — равен t_thresh), выделение паводков, базис (filter_k, filter_c, filter_aq —
    # для однопроходных фильтров, как в grwat)
    mf = s$mf, t_thresh = s$t_thresh, t_melt = s$t_melt, sig_levels = 10, noise_k = 0, wave_h = 0.1,
    base_method = base_method, filter_a = 0.925, filter_k = 0.975, filter_c = 0.05, filter_aq = -0.5,
    # дополнительные — для исследований, в просмотрщике не показываются: результат меняют мало (params12/importance.csv)
    snow_set = as.integer(snow_set), expand = expand, lag_k = 2, lag_days = 0, order_rule = TRUE,
    # константы
    noinput_frac = 0.1, NOINPUT_MAX = 5, spring_first_day = 60,
    SIGMA_MIN = 2, SIGMA_MAX = 40, NUM_SIGMAS = 60, GAP_MAX = 30, SEG_MIN = 90,
    WY_MIN_FROM = 715L, WY_MIN_TO = 915L, WY_FALLBACK = 815L,
    SPRING_LAST_DAY = 182, SNOW_MIN = 10, SNOW_EPS = 1, MELT_MIN = 1, MELT_DAY = 0.01,
    THAW_MELT_SHARE = 0.5, SPRING_REC_K = 0.8, RAIN_WIN = 3, TAU_MAX = 60, lag_min = 3, rise_f = 0.1, MIX_MIN = 0.1,
    SOFT_LO = 0.4, SOFT_HI = 0.6,
    FILTER_PASSES = 3, FILTER_PAD = 30, LXX_EPS_REL = 1e-10, LXX_EPS_ABS = 1e-12,
    # недокументированные: лаг (прежние режимы, тесты регрессии) и исправления дерева
    .tau = NULL, .fix_lxx = TRUE, .fix_match = TRUE, .spring_ms = TRUE,
    # весь сток получает генезис (v10); FALSE — как v9: порог дождя rain_sum_p и остаток Qunattr
    .all_genesis = TRUE, rain_sum_p = 5,
    # правила v15; v14, v13, v12, v11 или v10 (прежние — для тестов регрессии; v10: порог шума — к расходу на пике, лаг по подъёму от минимума Q)
    .rules = "v15",
    # базис за сутки не падает ниже K · вчерашнего − C · средний расход года (v13; второе слагаемое — для рек, где расход доходит до нуля);
    # метод Куделина: начало и конец половодья — во впадинах, где расход не больше этой доли пика
    BASE_FALL_K = 0.95, BASE_FALL_C = 0.003, DRY_FROM = 10, DRY_TO = 30, KUD_END = 0.25, KUD_VALLEY = 1.5,
    # DRY_FROM, DRY_TO — без дождя и таяния столько суток: сток начинает переходить в базис и переходит целиком (v15)
    # быстрый сток фильтра базиса не меньше нуля в последнем проходе (v12); FALSE — как grwat::gr_baseflow и v11
    .base_pos = TRUE,
    # скрытый признак «t_melt следует за t_thresh» (набор 2 без явного t_melt): число, равное p$t_melt при создании
    .t_melt_auto = NA_real_)
  dots <- list(...)
  if (length(dots)) {
    if (is.null(names(dots)) || any(!nzchar(names(dots)))) stop("все параметры должны быть заданы по имени")
    if ("tau" %in% names(dots))
      stop("параметр tau удалён: лаг талой воды берётся по подъёму каждого события ",
           "(окно [начало − L, пик], L = длина подъёма, не больше TAU_MAX)")
    if ("LAG_RISE_K" %in% names(dots)) stop("параметр LAG_RISE_K переименован в lag_k (теперь виден пользователю)")
    if (".t_melt_auto" %in% names(dots)) stop("параметр .t_melt_auto служебный и не задаётся")
    if ("t_melt" %in% names(dots) && is.null(dots$t_melt)) dots$t_melt <- NULL   # NULL — как в наборе
    # удалённые переключатели: прежние умолчания принимаются молча (старые скрипты), другие значения — ошибка
    if (identical(dots$base, "B0")) dots$base <- NULL
    if (identical(as.numeric(dots$event_level), 0)) dots$event_level <- NULL
    if ("base" %in% names(dots)) stop("параметр base удалён: базис — фильтр по всему ряду (предел роста B2c убран)")
    if ("event_level" %in% names(dots)) stop("параметр event_level удалён: сток делится по всем событиям; число событий задаёт wave_h")
    if (isTRUE(dots$.rules %in% c("v10", "v11"))) { p$.base_pos <- FALSE; p$NOINPUT_MAX <- Inf }     # умолчания v11
    if (identical(dots$.rules, "v10")) { p$lag_k <- 1; p$lag_min <- 5; p$noise_k <- 35 }             # и v10
    bad <- setdiff(names(dots), names(p))
    if (length(bad)) stop("неизвестные параметры: ", paste(bad, collapse = ", "))
    if (length(dots)) p <- utils::modifyList(p, dots, keep.null = TRUE)
  }
  if (is.null(p$t_melt)) { p$t_melt <- p$t_thresh; p$.t_melt_auto <- p$t_thresh }   # набор 2: один порог T0
  class(p) <- c("ssf_params", "list")
  .ssf_check_params(p)
  follow <- !is.na(p$.t_melt_auto)
  set_note <- function(v_set, v) if (isTRUE(v == v_set)) "" else sprintf("; задано %g", v)
  row <- function(name, meaning, units, default, kind) c(name, meaning, units, default, kind)
  U <- "основной"; X <- "дополнительный"; K <- "константа"; NB <- "безразм."
  desc <- rbind(
    row("mf", "коэффициент стаивания: сколько миллиметров снега тает за сутки на каждый градус выше порога", "мм/°C/сут",
        sprintf("%g (набор %d)%s", s$mf, as.integer(snow_set), set_note(s$mf, p$mf)), U),
    row("t_thresh", if (follow) "граница снег / дождь: при T <= t_thresh осадки копятся снегом, выше — идут дождём и снег тает (t_melt = t_thresh)"
        else sprintf("граница снег / дождь: при T <= t_thresh осадки копятся снегом, выше — идут дождём; снег тает при T > t_melt (%g °C)", p$t_melt), "°C",
        sprintf("%g (набор %d)%s", s$t_thresh, as.integer(snow_set), set_note(s$t_thresh, p$t_thresh)), U),
    row("t_melt", paste0("порог таяния: снег тает mf·(T − t_melt) при T > t_melt; не задан (NULL) — как в наборе (набор 2 — равен t_thresh и следует за ним), задан — свой порог",
                         if (follow) "; сейчас следует за t_thresh" else "; сейчас задан отдельно"), "°C",
        paste0(if (is.null(s$t_melt)) "NULL (= t_thresh)" else sprintf("%g (набор %d)", s$t_melt, as.integer(snow_set)),
               if (follow) "" else if (is.null(s$t_melt) || p$t_melt != s$t_melt) sprintf("; задано %g", p$t_melt) else ""), U),
    row("sig_levels", "значимость по масштабу: пик живёт не меньше стольких уровней σ (σmax/σmin >= 1.66 при 10)", "уровней σ", "10", U),
    row("noise_k", "порог шума: подъём над соседними впадинами >= noise_k * медиана |Q(t) - Q(t-1)| за гидрологический год; 0 - выключен", NB, "0", U),
    row("wave_h", "наименьший паводок: подъём над более высокой соседней впадиной >= wave_h * средний расход гидрологического года", NB, "0.1", U),
    row("expand", "раздвижение границ пиков нижнего уровня σ: qmin — до минимумов Q в соседних впадинах; lxx — до максимумов второй производной в соседних впадинах; none — без раздвижения (нули второй производной)", "—", "qmin", U),
    row("base_method", "фильтр базиса (как grwat::gr_baseflow): lynehollick, chapman — параметр filter_a, 3 прохода; maxwell — filter_k; boughton — filter_k, filter_c; jakeman — filter_k, filter_c, filter_aq (один проход); kudelin — расчленение Куделина по событиям, без параметров", "—", "lynehollick", U),
    row("filter_a", "ровность базисного стока: параметр a фильтра (base_method lynehollick и chapman); больше — базис ниже и ровнее", NB, "0.925", U),
    row("filter_k", "коэффициент истощения базиса k (фильтры maxwell, boughton, jakeman)", NB, "0.975", U),
    row("filter_c", "параметр C (фильтры boughton, jakeman): больше — базис выше", NB, "0.05", U),
    row("filter_aq", "параметр aq (фильтр jakeman)", NB, "-0.5", U),
    row("snow_set", "набор снега 1/2/3 (mf, t_thresh, t_melt)", "—", as.character(as.integer(snow_set)), X),
    row("lag_k", "лаг талой воды: окно поступления талой воды продлевается назад от начала подъёма на lag_k его длин", NB, "2", X),
    row("lag_days", "лаг талой воды в сутках, один для всех событий; 0 — по длине подъёма (lag_k)", "сут", "0 (по подъёму)", X),
    row("order_rule", "правило порядка генезиса (после начала половодья оттепель -> половодье)", "—", "TRUE", X),
    row("noinput_frac, NOINPUT_MAX", "«снег без воды»: на подъёме таяние + дождь < max(MELT_MIN, min(NOINPUT_MAX, noinput_frac * снегозапас)) — модель снега отстала, событие считается снеговым", "безразм., мм", "0.1, 5", K),
    row("spring_first_day", "с этого дня года подъём при снеге без воды в модели — половодье, раньше — оттепель", "день года", "60", K),
    row("SIGMA_MIN", "минимальный масштаб σ", "сут", "2", K), row("SIGMA_MAX", "максимальный масштаб σ", "сут", "40", K),
    row("NUM_SIGMAS", "число уровней σ (геометрическая сетка)", "—", "60", K),
    row("GAP_MAX", "пропуски Q не длиннее — интерполируются, длиннее — ряд режется", "сут", "30", K), row("SEG_MIN", "минимальная длина куска ряда", "сут", "90", K),
    row("WY_MIN_FROM..WY_MIN_TO", "граница гидрологического года — день минимума Q в окне 15.07–15.09 (нет данных — 15.08)", "день года", "окно 15.07–15.09", "из ряда"),
    row("SPRING_LAST_DAY", "день года, до которого ищется весенний максимум снегозапаса t*", "день года", "182", K),
    row("SNOW_MIN", "меньший максимум снегозапаса — половодья в году нет", "мм", "10", K), row("SNOW_EPS", "снега нет (сход снега)", "мм", "1", K),
    row("MELT_MIN", "мм талой воды на подъёме — событие снеговое", "мм", "1", K), row("THAW_MELT_SHARE", "доля таяния для оттепели и позднего половодья", NB, "0.5", K),
    row("SPRING_REC_K", "слой старого события под новым другого генезиса спадает не медленнее этой доли в сутки", "1/сут", "0.8", K),
    row("RAIN_WIN", "окно дождя до начала подъёма", "сут", "3", K), row("TAU_MAX", "предел лага талой воды", "сут", "60", K),
    row("lag_min", "наименьший лаг талой воды по подъёму (как окно дождя)", "сут", "3", K),
    row("rise_f", "начало подъёма — последний день, когда Q выше минимума не больше чем на эту долю высоты подъёма", NB, "0.1", K),
    row("MIX_MIN", "смешанный генезис: доли меньше этой не выделяются", NB, "0.1", K), row("SOFT_LO..SOFT_HI", "мягкая зона по доле таяния ms", NB, "0.4–0.6", K),
    row("BASE_FALL_K, BASE_FALL_C", "базис за сутки не падает ниже K * вчерашнего - C * средний расход года (кроме метода Куделина)", NB, "0.95, 0.003", K),
    row("DRY_FROM, DRY_TO", "без дождя и таяния (меньше MELT_MIN мм за RAIN_WIN сут) столько суток: дождь и оттепели начинают переходить в базис и переходят целиком", "сут", "10, 30", K),
    row("KUD_END", "метод Куделина: начало и конец половодья - впадины с расходом не больше этой доли пика", NB, "0.25", K),
    row("KUD_VALLEY", "метод Куделина: впадина между паводками - межень, если расход в ней не больше этой доли прямой между соседними впадинами", NB, "1.5", K),
    row("FILTER_PASSES, FILTER_PAD", "проходы фильтра и отражение на краях", "—", "3, 30", K),
    row("LXX_EPS_REL, LXX_EPS_ABS", "ноль Lxx: |Lxx| <= max(REL * max|Lxx|, ABS * max|Q| * ||G''||_1)", NB, "1e-10, 1e-12", K),
    row("mean Q", "средний расход гидрологического года (для wave_h)", "м³/с", "—", "из ряда"))
  attr(p, "description") <- data.frame(name = desc[, 1], meaning = desc[, 2], units = desc[, 3], default = desc[, 4], kind = desc[, 5], stringsAsFactors = FALSE)
  p
}
# Проверка значений параметров (в ssf_params и повторно в ssf_separate — после правки списка вручную)
.ssf_check_params <- function(p) {
  num1 <- function(nm, lo = -Inf, hi = Inf) {
    v <- p[[nm]]
    if (!is.numeric(v) || length(v) != 1 || is.na(v) || v < lo || v > hi)
      stop(sprintf("параметр %s должен быть числом в [%g, %g]", nm, lo, hi), call. = FALSE)
  }
  num1("mf", 0); num1("t_thresh", -10, 10); if (!is.null(p$t_melt)) num1("t_melt", -10, 10); num1("sig_levels", 1, 59)
  num1("noise_k", 0); num1("filter_a", 0, 1); num1("noinput_frac", 0, 1); num1("rain_sum_p", 0)
  num1("wave_h", 0); num1("lag_days", 0, p$TAU_MAX); num1("NOINPUT_MAX", 0); num1("rise_f", 0, 1); num1("MIX_MIN", 0, 0.5)
  if (length(p$.rules) != 1 || !p$.rules %in% c("v15", "v14", "v13", "v12", "v11", "v10")) stop("параметр .rules должен быть v15, v14, v13, v12, v11 или v10", call. = FALSE)
  num1("BASE_FALL_K", 0.5, 1); num1("BASE_FALL_C", 0); num1("DRY_FROM", 0); num1("DRY_TO", p$DRY_FROM + 1); num1("KUD_END", 0, 1); num1("KUD_VALLEY", 1)
  num1("spring_first_day", 1, 366)
  num1("filter_k", 0, 1); num1("filter_c", 0); num1("filter_aq", -1, 1)
  if (!is.character(p$base_method) || length(p$base_method) != 1 || !p$base_method %in% .ssf_base_methods())
    stop("параметр base_method должен быть одним из: ", paste(.ssf_base_methods(), collapse = ", "), call. = FALSE)
  if (!is.character(p$expand) || length(p$expand) != 1 || !p$expand %in% .ssf_expand_modes())
    stop("параметр expand должен быть одним из: ", paste(.ssf_expand_modes(), collapse = ", "), call. = FALSE)
  if (p$base_method == "kudelin" && p$expand != "qmin") stop("метод Куделина (base_method = \"kudelin\") работает только при expand = \"qmin\"", call. = FALSE)
  if (!is.logical(p$order_rule) || length(p$order_rule) != 1 || is.na(p$order_rule))
    stop("параметр order_rule должен быть TRUE или FALSE", call. = FALSE)
  v <- p$lag_k
  if (!is.numeric(v) || length(v) != 1 || !is.finite(v) || v <= 0)
    stop("параметр lag_k должен быть конечным числом > 0 (лаг L = min(TAU_MAX, max(lag_min, ceiling(lag_k · подъём))))", call. = FALSE)
  v <- p$TAU_MAX
  if (!is.numeric(v) || length(v) != 1 || !is.finite(v) || v < 0)
    stop("параметр TAU_MAX должен быть конечным числом >= 0 (предел лага талой воды, сут)", call. = FALSE)
  num1("lag_min", 0)
  if (!is.null(p$.tau) && !identical(p$.tau, "series")) num1(".tau", 0, p$TAU_MAX)
  invisible(TRUE)
}
# Порог таяния, согласованный с t_thresh: набор 2 без явного t_melt (p$t_melt не менялся после создания) —
# t_melt = t_thresh; p$t_melt удалён (NULL) — как в наборе snow_set; иначе — p$t_melt.
.ssf_t_melt <- function(p) {
  auto <- p$.t_melt_auto
  if (is.null(p$t_melt)) {
    s <- .ssf_snow_sets()[[as.character(p$snow_set)]]$t_melt
    return(if (is.null(s)) p$t_thresh else s)
  }
  if (!is.null(auto) && !is.na(auto) && isTRUE(p$t_melt == auto)) p$t_thresh else p$t_melt
}
.ssf_resolve_params <- function(p) {
  tm <- .ssf_t_melt(p)
  follow <- if (is.null(p$t_melt)) is.null(.ssf_snow_sets()[[as.character(p$snow_set)]]$t_melt) else
    !is.null(p$.t_melt_auto) && !is.na(p$.t_melt_auto) && isTRUE(p$t_melt == p$.t_melt_auto)
  p$t_melt <- tm
  p$.t_melt_auto <- if (follow) tm else NA_real_
  p
}

# --- Мелочи -----------------------------------------------------------------------------------
# Линейная интерполяция пропусков не длиннее maxgap (края — ближайшим значением)
.ssf_fill_gaps <- function(x, maxgap = Inf) {
  ok <- !is.na(x)
  if (all(ok) || !any(ok)) return(x)
  y <- stats::approx(which(ok), x[ok], xout = seq_along(x), rule = 2)$y
  if (is.finite(maxgap)) {
    r <- rle(!ok); len <- rep(r$lengths, r$lengths)
    y[!ok & len > maxgap] <- NA
  }
  y
}
.ssf_gen2col <- function() c("Snowmelt Flood" = "Qspri", "Rainfall Flood" = "Qrain",
                             "Winter Thaw (Early)" = "Qthaw", "Winter Thaw (Late)" = "Qthaw")
.ssf_fast_df <- function(...) {
  x <- list(...); attr(x, "row.names") <- .set_row_names(length(x[[1]])); class(x) <- "data.frame"; x
}
# Календарные части дат одним вызовом (без format() в циклах)
.ssf_dateparts <- function(Date) {
  lt <- as.POSIXlt(Date)
  list(yy = lt$year + 1900L, mon = lt$mon + 1L, md = (lt$mon + 1L) * 100L + lt$mday, doy = lt$yday + 1L)
}

# --- Фильтр Лайна–Холлика (повтор grwat::gr_baseflow; совпадение с grwat 0.1 до 1e-13) ----------
.ssf_bf_pad <- function(q, padding) {
  n <- length(q)
  if (padding <= 0) return(q)
  c(rev(q[2:(padding + 1)]), q, rev(q[(n - padding):(n - 1)]))
}
# init0 (v13): каждый проход начинается с нулевого быстрого стока. В grwat он начинается со всего расхода, и в первые и последние 1-2 месяца
# ряда базис занижен даже при постоянном расходе (на треть).
# nonneg: в последнем проходе быстрый сток не бывает меньше нуля. В grwat::gr_baseflow этого условия нет: на долгом спаде быстрый
# сток накапливает «минус», и в начале следующего паводка базис повторяет расход — скачок (Протва, 22.05.2008). Условие только в
# последнем проходе: во всех трёх оно заметно занижает базис (params12/base_variants.R).
.ssf_bf_recursive <- function(q, a, padding, passes, method, nonneg = FALSE, init0 = FALSE) {
  Q <- .ssf_bf_pad(q, padding); n <- length(Q)
  lh <- method == "lynehollick"; c1 <- if (lh) a else (3 * a - 1) / (3 - a)
  for (pass in seq_len(passes)) {
    if (pass %% 2L == 0L) Q <- rev(Q)                       # проходы чередуются: вперёд, назад, вперёд
    pos <- nonneg && pass == passes; j <- seq_len(n - 1L)
    f0 <- if (pos || init0) 0 else Q[1]
    if (n > 1) {
      add <- if (lh) 0.5 * (Q[-1] - Q[j]) * (1 + a) else 2 * (Q[-1] - a * Q[j]) / (3 - a)
      if (pos) { Qf <- numeric(n); f <- Qf[1] <- f0; for (i in j) { f <- c1 * f + add[i]; if (f < 0) f <- 0; Qf[i + 1L] <- f } }
      else Qf <- c(f0, as.numeric(stats::filter(add, c1, method = "recursive", init = f0)))
    } else Qf <- f0
    Qb <- Q; k <- Qf > 0; Qb[k] <- Q[k] - Qf[k]
    Qb[1] <- if (pos || init0) Q[1] else 0
    Q <- if (pass %% 2L == 0L) rev(Qb) else Qb
  }
  Q[(padding + 1):(n - padding)]
}
.ssf_bf_singlepass <- function(q, k, C, aq, padding, method) {
  Q <- .ssf_bf_pad(q, padding); n <- length(Q); Qb <- numeric(n); Qb[1] <- Q[1]
  if (n > 1) for (i in 2:n) {
    v <- switch(method,
                maxwell  = Qb[i - 1] * k / (2 - k) + Q[i] * (1 - k) / (2 - k),
                boughton = Qb[i - 1] * k / (1 + C) + Q[i] * C / (1 + C),
                jakeman  = Qb[i - 1] * k / (1 + C) + (Q[i] + aq * Q[i - 1]) * C / (1 + C))
    Qb[i] <- if (v > Q[i]) Q[i] else v
  }
  Qb[(padding + 1):(n - padding)]
}
# Ряд режется на куски без NA; каждый кусок фильтруется отдельно (как grwat)
.ssf_lh_filter <- function(Q, a = 0.925, k = 0.975, C = 0.05, aq = -0.5, passes = 3, padding = 30,
                           method = "lynehollick", nonneg = FALSE, init0 = FALSE) {
  method <- match.arg(method, .ssf_base_methods())
  out <- as.numeric(Q); r <- rle(!is.na(out))
  ends <- cumsum(r$lengths); starts <- ends - r$lengths + 1
  for (s in which(r$values)) {
    idx <- starts[s]:ends[s]; q <- out[idx]
    pad <- min(as.integer(padding), max(length(q) - 2L, 0L))
    out[idx] <- if (method %in% c("lynehollick", "chapman")) .ssf_bf_recursive(q, a, pad, passes, method, nonneg, init0)
                else .ssf_bf_singlepass(q, k, C, aq, pad, method)
  }
  out
}

# --- Модель снега -----------------------------------------------------------------------------
# Degree-day (Е. Рец): снег копится при T <= t_thresh, тает mf * (T - t_melt). Пропуски T
# интерполируются (края — ближайшим значением), пропуски P = 0.
ssf_snow <- function(Temp, Prec, params = ssf_params()) {
  if (length(Temp) != length(Prec)) stop("Temp и Prec разной длины")
  if (!any(!is.na(Temp))) stop("в ряду нет ни одного значения температуры")
  Temp <- .ssf_fill_gaps(as.numeric(Temp)); Prec <- ifelse(is.na(Prec), 0, as.numeric(Prec))
  acc <- Prec * (Temp <= params$t_thresh)
  balance <- cumsum(acc - params$mf * pmax(Temp - .ssf_t_melt(params), 0))   # t_melt согласован с t_thresh (набор 2)
  Hsnow <- balance - cummin(pmin(balance, 0))
  data.frame(Melt = acc - diff(c(0, Hsnow)), Hsnow = Hsnow, Rain = Prec * (Temp > params$t_thresh))
}

# --- Куски ряда и scale-space -------------------------------------------------------------------
# Непрерывные куски после интерполяции пропусков <= GAP_MAX сут, длиной >= SEG_MIN
.ssf_segments <- function(Q, p) {
  q <- .ssf_fill_gaps(Q, p$GAP_MAX)
  r <- rle(!is.na(q)); ends <- cumsum(r$lengths); starts <- ends - r$lengths + 1
  k <- which(r$values & r$lengths >= p$SEG_MIN)
  Map(c, starts[k], ends[k])
}
# Ядро G'' с нулевой суммой, обрезка ±ceiling(4σ)
.ssf_kernel <- function(sigma, half) {
  xs <- -half:half
  g <- exp(-xs^2 / (2 * sigma^2)) / (sigma * sqrt(2 * pi))
  k <- ((xs^2 - sigma^2) / (sigma^4)) * g
  k - sum(k) * g / sum(g)
}
# Lxx на всех σ одним умножением (зеркальное продолжение); attr "knorm" — ||G''_σ||_1
.ssf_lxx <- function(signal, sigmas) {
  n <- length(signal)
  halves <- pmin(ceiling(4 * sigmas), n - 1); H <- max(halves)
  E <- stats::embed(c(rev(utils::head(signal, H)), signal, rev(utils::tail(signal, H))), 2 * H + 1)
  K <- vapply(seq_along(sigmas), function(j) {
    h <- halves[j]; k <- numeric(2 * H + 1)
    k[(H - h + 1):(H + h + 1)] <- .ssf_kernel(sigmas[j], h); k
  }, numeric(2 * H + 1))
  out <- E %*% K
  attr(out, "knorm") <- colSums(abs(K))
  out
}
# Интервалы между сменами знака Lxx на каждом σ. Ноль: |Lxx| <= max(eps_rel * max|Lxx_σ|, thr_abs_σ).
# Исправление 1 (.fix_lxx): thr_abs_σ = LXX_EPS_ABS * max|Q| * ||G''_σ||_1 — порог от масштаба сигнала.
# Ошибка округления свёртки не больше ~ (2H+1)·ε·max|Q|·max|k| ≈ 1e-13·max|Q|·||k||_1, поэтому у
# постоянного ряда весь Lxx — ноль (один интервал «Valley», пиков нет). В A″ порог был только
# относительным (1e-10·max|Lxx|), и на постоянном ряде он относителен к самому шуму.
.ssf_layers <- function(ss, eps_rel, thr_abs) {
  n <- nrow(ss)
  lapply(seq_len(ncol(ss)), function(j) {
    x <- ss[, j]; s <- sign(x)
    thr <- max(eps_rel * max(abs(x)), thr_abs[j])
    if (thr > 0) s[abs(x) <= thr] <- 0
    nz <- s != 0
    if (!any(nz)) s[] <- 1 else {
      idx <- cummax(seq_len(n) * nz); idx[idx == 0] <- which(nz)[1]; s <- s[idx]
    }
    b <- c(1, which(diff(s) != 0), n)
    .ssf_fast_df(left = b[-length(b)], right = b[-1], center = (b[-length(b)] + b[-1]) / 2,
                 type = ifelse(s[b[-1]] < 0, "Peak", "Valley"))
  })
}
# Границы пиков нижнего слоя — минимумы Q в соседних Valley
.ssf_expand_qmin <- function(layer1, Q) {
  n <- length(Q); m <- nrow(layer1)
  xmin <- rep(NA_real_, m); xmax <- rep(NA_real_, m)
  for (i in which(layer1$type == "Valley")) {
    L <- max(1, floor(layer1$left[i])); R <- min(n, ceiling(layer1$right[i]))
    if (layer1$left[i] <= 2 || layer1$right[i] >= n - 1 || L > R) {
      xmin[i] <- layer1$left[i]; xmax[i] <- layer1$right[i]; next
    }
    idx <- which(Q[L:R] == min(Q[L:R])) + L - 1
    xmin[i] <- min(idx); xmax[i] <- max(idx)
  }
  for (i in which(layer1$type == "Peak")) {
    xmin[i] <- if (i == 1) 1 else if (!is.na(xmax[i - 1])) xmax[i - 1] else layer1$right[i - 1]
    xmax[i] <- if (i == m) n else if (!is.na(xmin[i + 1])) xmin[i + 1] else layer1$left[i + 1]
  }
  xmin[is.na(xmin)] <- layer1$left[is.na(xmin)]
  xmax[is.na(xmax)] <- layer1$right[is.na(xmax)]
  if (layer1$type[1] == "Valley") xmin[1] <- 1
  if (layer1$type[m] == "Valley") xmax[m] <- n
  list(xmin = xmin, xmax = xmax)
}

# --- Дерево интервалов ----------------------------------------------------------------------------
# Узлы слоя j-1 (st) -> интервалы слоя j (cur) по наибольшему перекрытию, тот же тип в приоритете
.ssf_match_overlap <- function(st, cur) {
  m <- nrow(cur)
  kl <- findInterval(st$left, cur$left); kr <- findInterval(st$right, cur$left, left.open = TRUE)
  kl <- pmax(kl, 1); kr <- pmin(pmax(kr, kl), m)
  a <- rep(seq_along(st$left), kr - kl + 1)
  kk <- sequence(kr - kl + 1) + rep(kl, kr - kl + 1) - 1L
  ov <- pmin(st$right[a], cur$right[kk]) - pmax(st$left[a], cur$left[kk])
  score <- ifelse(ov > 0, ov + ifelse(cur$type[kk] == st$type[a], 1e6, 0), ov - 1e6)
  o <- order(a, -score); best <- o[!duplicated(a[o])]
  a <- a[best]; k <- kk[best]
  o <- order(k, a); list(a = a[o], k = k[o])
}

# Исправление 2 (.fix_match): согласование нулей Lxx между соседними σ там, где сопоставление по
# перекрытию нарушает топологию дерева. Причина дефекта (Che-Gl, 1937, 1940, 1991): Q «лесенкой»
# (шаг 0.1 каждые 3 сут) даёт в Lxx колебание с периодом 3 сут амплитудой 1e-7–1e-5; дискретное
# ядро G'' на этой частоте меняет знак при росте σ, а в средних днях ступенек Lxx — точный ноль
# (ничья, знак берётся у соседа слева). Поэтому между соседними уровнями все интервалы участка
# сдвигаются на 1–2 сут и меняют тип; перекрытие сопоставляет их «через один»: смены типа, слияния
# чётного числа интервалов и интервал без предка (рождение в середине ряда с границами по нулям Lxx,
# которые лезут внутрь соседнего узла — отсюда перекрытия прямоугольников).
# Исправление: «плохие» интервалы слоя j — без предка или с единственным предком другого типа
# (чётные слияния здесь не исправляются: на Протве они есть и топологию не нарушают, а их правка
# меняла бы результат там, где дефекта нет). Для каждого берётся окно между ближайшими
# «якорями» (один к одному, тот же тип) и нули Lxx слоя j-1 (границы b) сопоставляются нулям слоя j
# (границы c) с сохранением порядка: несопоставленные нули слоя j-1 уничтожаются соседними парами
# (так, и только так, нули исчезают при росте σ), сумма |b - c| минимальна (динамическое
# программирование). Если в окне нулей слоя j больше (настоящее рождение, у краёв куска) — окно
# расширяется до 3 раз, иначе остаётся исходное сопоставление. Где «плохих» интервалов нет,
# сопоставление не меняется вовсе.
.ssf_realign <- function(st, cur, pr, max_grow = 3L) {
  na <- length(st$type); m <- nrow(cur)
  f <- integer(na); f[pr$a] <- pr$k
  if (any(f == 0L) || is.unsorted(f)) return(list(pr = pr, n = 0L))
  cnt <- tabulate(f, m)
  firstA <- match(seq_len(m), f)
  # «плохие» (их и ловят тесты дерева): без предка или один к одному со сменой типа
  bad <- cnt == 0L
  one <- cnt == 1L
  bad[one] <- st$type[firstA[one]] != cur$type[one]
  if (!any(bad)) return(list(pr = pr, n = 0L))
  # якорь — один к одному без смены типа; слияния (в т.ч. чётные) якорями не служат
  anchor <- which(one & !bad)
  done_to <- 0L; n_fix <- 0L
  dp_align <- function(B, C) {                     # позиции B, сопоставленные C; NULL — нельзя
    P <- length(B); Qn <- length(C)
    if (Qn > P || (P - Qn) %% 2L) return(NULL)
    cost <- abs(outer(C, B, "-"))
    D <- matrix(Inf, Qn, P); arg <- matrix(0L, Qn, P)
    for (i in seq_len(P)) if ((i - 1L) %% 2L == 0L) D[1, i] <- cost[1, i]
    if (Qn > 1) for (t in 2:Qn) for (i in t:P) {
      ip <- seq_len(i - 1L); ip <- ip[(i - ip - 1L) %% 2L == 0L & is.finite(D[t - 1, ip])]
      if (!length(ip)) next
      v <- D[t - 1, ip]; w <- which.min(v)
      D[t, i] <- v[w] + cost[t, i]; arg[t, i] <- ip[w]
    }
    ends <- which((P - seq_len(P)) %% 2L == 0L & is.finite(D[Qn, ]))
    if (!length(ends)) return(NULL)
    pos <- integer(Qn); pos[Qn] <- ends[which.min(D[Qn, ends])]
    if (Qn > 1) for (t in Qn:2) pos[t - 1] <- arg[t, pos[t]]
    pos
  }
  for (k in which(bad)) {
    if (k <= done_to) next
    kL <- anchor[anchor < k]; kR <- anchor[anchor > k]
    if (!length(kL) || !length(kR)) next
    iL <- length(kL); iR <- 1L; ok <- FALSE
    for (g in 0:max_grow) {
      if (iL < 1 || iR > length(kR)) break
      kl <- kL[iL]; kr <- kR[iR]; al <- firstA[kl]; ar <- firstA[kr]
      if (kl < done_to) break
      pos <- dp_align(st$right[al:(ar - 1L)], cur$right[kl:(kr - 1L)])
      if (!is.null(pos)) { ok <- TRUE; break }
      iL <- iL - 1L; iR <- iR + 1L
    }
    if (!ok) next
    u <- 0:(ar - al)
    f[al + u] <- kl + findInterval(u, pos)
    done_to <- kr; n_fix <- n_fix + 1L
  }
  a <- seq_len(na)
  list(pr = list(a = a, k = f), n = n_fix)
}

# Дерево от мелкого σ к крупному (как build_tree итоговой модели; + исправление 2)
.ssf_build_tree <- function(layers, sigmas, phys, Q, fix_match) {
  L <- length(sigmas); l1 <- layers[[1]]; m1 <- nrow(l1)
  st <- list(gid = seq_len(m1), xmin = phys$xmin, xmax = phys$xmax, ymin = rep(sigmas[1], m1),
             type = l1$type, left = l1$left, right = l1$right, center = l1$center)
  next_id <- m1 + 1L; done <- vector("list", L + 1); nd <- 0L
  diag <- c(dup = 0, births = 0, type_mismatch = 0, merges = 0, realigned = 0)
  close_rows <- function(ii, ymax) list(xmin = st$xmin[ii], xmax = st$xmax[ii], ymin = st$ymin[ii],
                                        ymax = rep(ymax, length(ii)), type = st$type[ii])
  for (j in 2:L) {
    cur <- layers[[j]]; m <- nrow(cur)
    if (length(st$gid) == 0) break
    pr <- .ssf_match_overlap(st, cur)
    if (fix_match) { rr <- .ssf_realign(st, cur, pr); pr <- rr$pr; diag["realigned"] <- diag["realigned"] + rr$n }
    cnt <- tabulate(pr$k, m); sj <- sigmas[j]
    diag["dup"] <- diag["dup"] + sum(duplicated(pr$a))
    one <- cnt[pr$k] == 1
    a1 <- integer(m); a1[pr$k[one]] <- pr$a[one]
    k1 <- which(cnt == 1)
    sw <- k1[st$type[a1[k1]] != cur$type[k1]]
    diag["type_mismatch"] <- diag["type_mismatch"] + length(sw)
    newk <- which(cnt == 0 | cnt >= 2 | seq_len(m) %in% sw)
    diag["births"] <- diag["births"] + sum(cnt == 0); diag["merges"] <- diag["merges"] + sum(cnt >= 2)
    ch <- pr$a[cnt[pr$k] >= 2 | pr$k %in% sw]
    um <- setdiff(seq_along(st$gid), pr$a)
    if (length(ch) + length(um)) { nd <- nd + 1L; done[[nd]] <- close_rows(c(ch, um), sj) }
    ns <- list(gid = integer(m), xmin = numeric(m), xmax = numeric(m), ymin = numeric(m),
               type = cur$type, left = cur$left, right = cur$right, center = cur$center)
    kc <- setdiff(k1, sw)
    ns$gid[kc] <- st$gid[a1[kc]]; ns$xmin[kc] <- st$xmin[a1[kc]]; ns$xmax[kc] <- st$xmax[a1[kc]]
    ns$ymin[kc] <- st$ymin[a1[kc]]
    ns$gid[newk] <- next_id + seq_along(newk) - 1L; next_id <- next_id + length(newk)
    ns$ymin[newk] <- sj
    km <- which(cnt >= 2)
    if (length(km)) {
      sel <- cnt[pr$k] >= 2
      ns$xmin[km] <- tapply(st$xmin[pr$a[sel]], pr$k[sel], min)[as.character(km)]
      ns$xmax[km] <- tapply(st$xmax[pr$a[sel]], pr$k[sel], max)[as.character(km)]
    }
    if (length(sw)) { ns$xmin[sw] <- st$xmin[a1[sw]]; ns$xmax[sw] <- st$xmax[a1[sw]] }
    kb <- which(cnt == 0)
    if (length(kb)) { ns$xmin[kb] <- cur$left[kb]; ns$xmax[kb] <- cur$right[kb] }
    st <- ns
  }
  top <- sigmas[L]^2 / sigmas[L - 1]
  if (length(st$gid)) { nd <- nd + 1L; done[[nd]] <- close_rows(seq_along(st$gid), top) }
  done <- done[seq_len(nd)]
  D <- do.call(.ssf_fast_df, lapply(stats::setNames(nm = names(done[[1]])), function(v) unlist(lapply(done, `[[`, v))))
  # склейка по вертикали прямоугольников с одинаковыми (xmin, xmax, type)
  D <- D[order(D$xmin, D$xmax, D$ymin, method = "radix"), ]
  D <- D[order(D$xmin, D$xmax, D$type, method = "radix"), ]
  g <- c(TRUE, D$xmin[-1] != D$xmin[-nrow(D)] | D$xmax[-1] != D$xmax[-nrow(D)] |
                D$type[-1] != D$type[-nrow(D)])
  gid <- cumsum(g)
  brk <- g | c(TRUE, abs(D$ymin[-1] - D$ymax[-nrow(D)]) > 1e-7)
  sub <- stats::ave(as.integer(brk), gid, FUN = cumsum)
  key <- cumsum(brk); first <- !duplicated(key); last <- !duplicated(key, fromLast = TRUE)
  tree <- .ssf_fast_df(xmin = D$xmin[first], xmax = D$xmax[first], type = D$type[first],
                       sub_group = sub[first], ymin = D$ymin[first],
                       ymax = if (all(D$ymax[first] == D$ymax[last])) D$ymax[last] else
                         as.numeric(tapply(D$ymax, key, max)))
  tree <- tree[order(tree$ymin, tree$xmin, method = "radix"), ]
  tree$extremum_Q <- vapply(seq_len(nrow(tree)), function(i)
    max(Q[round(tree$xmin[i]):round(tree$xmax[i])], na.rm = TRUE), numeric(1))
  rownames(tree) <- NULL
  attr(tree, "diag") <- diag
  tree
}

# Дерево одного непрерывного ряда без NA (индексы 1..length(q))
# Сглаживание и слои не зависят от способа раздвижения границ (просмотрщик хранит их отдельно); lxx1 — вторая производная на нижнем σ
.ssf_scale_space <- function(q, sigmas, p) {
  ss <- .ssf_lxx(q, sigmas)
  thr_abs <- if (isTRUE(p$.fix_lxx)) p$LXX_EPS_ABS * max(abs(q)) * attr(ss, "knorm") else rep(0, length(sigmas))
  list(lxx1 = ss[, 1], layers = .ssf_layers(ss, p$LXX_EPS_REL, thr_abs))
}
.ssf_tree_piece <- function(q, sigmas, p) {
  z <- .ssf_scale_space(q, sigmas, p); layers <- z$layers
  # раздвижение границ пиков нижнего уровня: минимумы Q | максимумы Lxx (= минимумы −Lxx) в соседних впадинах | нет
  l1 <- layers[[1]]
  phys <- switch(if (is.null(p$expand)) "qmin" else p$expand,
                 qmin = .ssf_expand_qmin(l1, q),
                 lxx = .ssf_expand_qmin(l1, -z$lxx1),
                 none = list(xmin = l1$left, xmax = l1$right))
  tree <- .ssf_build_tree(layers, sigmas, phys, q, isTRUE(p$.fix_match))
  if (!identical(p$.rules, "v10") && !identical(p$expand, "qmin")) {        # узкая граница -> минимум Q в той же впадине
    k <- l1$type == "Peak"; attr(tree, "qx") <- data.frame(narrow = phys$xmin[k], qmin = .ssf_expand_qmin(l1, q)$xmin[k])
  }
  tree
}

# Дерево Уиткина по всем кускам ряда Q (суточный, NA — пропуски). Строки — узлы-прямоугольники:
# xmin, xmax (номера дней ряда), ymin/ymax (σ рождения и закрытия), type (Peak/Valley), extremum_Q,
# seg (номер куска). Атрибуты: sigmas, segs (куски), qt (Q, интерполированный внутри кусков), diag.
ssf_tree <- function(Q, params = ssf_params()) {
  Q <- as.numeric(Q); n <- length(Q)
  sig <- exp(seq(log(params$SIGMA_MIN), log(params$SIGMA_MAX), length.out = params$NUM_SIGMAS))
  segs <- .ssf_segments(Q, params)
  qt <- rep(NA_real_, n)
  tr <- lapply(seq_along(segs), function(s) {
    i0 <- segs[[s]][1]; i1 <- segs[[s]][2]
    qt[i0:i1] <<- .ssf_fill_gaps(Q[i0:i1])
    t <- .ssf_tree_piece(qt[i0:i1], sig, params)
    d <- attr(t, "diag"); qx <- attr(t, "qx"); if (!is.null(qx)) attr(t, "qx") <- qx + i0 - 1
    t$xmin <- t$xmin + i0 - 1; t$xmax <- t$xmax + i0 - 1; t$seg <- rep(s, nrow(t))
    attr(t, "diag") <- d
    t
  })
  if (length(tr)) {
    diag <- Reduce(`+`, lapply(tr, attr, "diag"))
    qx <- do.call(rbind, lapply(tr, attr, "qx")); tree <- do.call(rbind, tr); rownames(tree) <- NULL; attr(tree, "qx") <- qx
  } else {
    diag <- c(dup = 0, births = 0, type_mismatch = 0, merges = 0, realigned = 0)
    tree <- data.frame(xmin = numeric(0), xmax = numeric(0), type = character(0), sub_group = integer(0),
                       ymin = numeric(0), ymax = numeric(0), extremum_Q = numeric(0), seg = integer(0),
                       stringsAsFactors = FALSE)
  }
  attr(tree, "diag") <- diag; attr(tree, "sigmas") <- sig; attr(tree, "segs") <- segs; attr(tree, "qt") <- qt
  tree
}

# --- Гидрологические годы, значимость ---------------------------------------------------------
# Граница года — день минимума Q в окне 15.07–15.09 (первый из равных); нет Q в окне — 15.08.
# Метка года — год его весны. Векторно (в A″ — format.Date в цикле по годам).
.ssf_years <- function(dp, Q, p) {
  n <- length(Q); yy <- dp$yy; md <- dp$md
  yrs <- sort(unique(yy))
  i <- which(md >= p$WY_MIN_FROM & md <= p$WY_MIN_TO & !is.na(Q))
  o <- i[order(yy[i], Q[i], i, method = "radix")]; first <- o[!duplicated(yy[o])]
  sp <- first[match(yrs, yy[first])]
  j <- which(md == p$WY_FALLBACK); fb <- j[match(yrs, yy[j])]
  sp[is.na(sp)] <- fb[is.na(sp)]
  b <- sort(unique(c(1L, sp[!is.na(sp)], n + 1L)))
  start <- b[-length(b)]; end <- b[-1] - 1L
  list(id = rep(seq_along(start), end - start + 1L), start = start, end = end,
       label = yy[start] + as.integer(dp$mon[start] >= 7))
}
.ssf_significance <- function(tree, qt, acc, segs, p) {
  sig <- attr(tree, "sigmas"); dl <- log10(sig[2] / sig[1])
  s0 <- vapply(segs, `[`, 0, 1)[tree$seg]; s1 <- vapply(segs, `[`, 0, 2)[tree$seg]
  a <- pmax(s0, round(tree$xmin)); b <- pmin(s1, round(tree$xmax))
  tree$peak_day <- vapply(seq_len(nrow(tree)), function(i) a[i] + which.max(qt[a[i]:b[i]]) - 1L, 0)
  tree$ay <- acc$id[tree$peak_day]
  qfl <- vapply(seq_along(acc$start), function(k)
    stats::median(abs(diff(qt[acc$start[k]:acc$end[k]])), na.rm = TRUE), 0) * p$noise_k
  q_floor <- qfl[tree$ay]
  pk <- tree$type == "Peak"
  tree$persistence <- log10(tree$ymax) - log10(tree$ymin)
  tree$levels <- round(tree$persistence / dl, 6)
  pass <- tree$levels >= p$sig_levels - 1e-6
  tree$is_significant <- !pk | (pass & tree$extremum_Q > q_floor)
  if (p$.rules != "v10") {                          # высота волны над более высокой из соседних впадин; v13 — и порог шума
    qm <- vapply(seq_along(acc$start), function(k) mean(qt[acc$start[k]:acc$end[k]], na.rm = TRUE), 0)
    tree$height <- qt[tree$peak_day] - pmax(qt[a], qt[b])
    tree$is_significant <- !pk | (pass & tree$height > 0 & tree$height >= p$wave_h * qm[tree$ay] &
                                     (!p$.rules %in% c("v13", "v14", "v15") | tree$height >= q_floor))
  }
  tree$is_significant[is.na(tree$is_significant)] <- FALSE
  tree
}
# Верхние события (не вложены в значимое с бо́льшим σ) и листья (внутри нет значимого с меньшим σ)
# level — сколько событий с бо́льшим σ содержат данное, плюс 1. Проход слева направо: открытые события лежат в стопке
.ssf_nesting <- function(E) {
  m <- nrow(E); level <- rep(1, m); leaf <- rep(TRUE, m); if (!m) return(list(top = logical(0), leaf = leaf, level = level))
  x0 <- E$xmin; x1 <- E$xmax; y <- E$ymin; st <- integer(0)
  for (i in order(x0, -x1, -y, method = "radix")) {
    st <- st[x1[st] >= x0[i]]
    up <- st[x1[st] >= x1[i] & y[st] > y[i]]
    if (length(up)) { level[i] <- 1 + length(up); leaf[up] <- FALSE }
    st <- c(st, i)
  }
  list(top = level == 1, leaf = leaf, level = level)
}

# --- Сезон таяния, лаг ---------------------------------------------------------------------------
# t* — максимум Hsnow с 1 января до SPRING_LAST_DAY года весны; сход — первый день Hsnow <= SNOW_EPS
# после t* (ищется и после конца года); начало таяния — первый день таяния начиная с t*.
.ssf_seasons <- function(dp, snow, acc, p) {
  n <- length(snow$Hsnow); H <- snow$Hsnow; M <- snow$Melt; doy <- dp$doy; yy <- dp$yy
  pos <- seq_len(n); pos[!(H <= p$SNOW_EPS)] <- n + 1L
  nxt <- rev(cummin(rev(pos)))                       # первый день >= i со сходом снега
  K <- length(acc$start)
  out <- data.frame(start = rep(NA_integer_, K), end = NA_integer_, hmax_day = NA_integer_, last_day = NA_integer_)
  for (k in seq_len(K)) {
    idx <- acc$start[k]:acc$end[k]
    cand <- idx[doy[idx] <= p$SPRING_LAST_DAY]
    if (!length(cand)) next
    # окно — дни doy <= SPRING_LAST_DAY календарного года весны, т. е. ПОСЛЕДНЕГО календарного года среди
    # них (в A″ — первого: при SPRING_LAST_DAY > ~195 окно попадало в лето прошлого года; при 182 одно и то же)
    # год весны — метка гидрологического года (у последнего неполного года ряда последний календарный год
    # среди cand мог быть прошлым — тогда окно уходило в лето предыдущего года; ревью, зам. 9)
    w <- cand[yy[cand] == acc$label[k]]
    if (!length(w)) next
    out$last_day[k] <- max(w)
    if (max(H[w]) < p$SNOW_MIN) next
    imax <- w[which.max(H[w])]
    iend <- nxt[imax]
    if (iend > n) next
    fm <- which(M[imax:iend] > p$MELT_DAY)
    out$start[k] <- if (length(fm)) imax + fm[1] - 1 else imax
    out$end[k] <- iend; out$hmax_day[k] <- imax
  }
  out
}
.ssf_centroid_lag <- function(E, inputs, which_in, keep_peak, tau_max) {
  cs <- lapply(inputs, cumsum)
  jj <- which(keep_peak[E$peak_day])
  one <- function(tau) {
    lags <- numeric(0)
    for (j in jj) {
      pk <- E$peak_day[j]; a <- max(1, E$xmin[j] - tau)
      tot <- vapply(cs, function(c) c[pk] - if (a > 1) c[a - 1] else 0, 0)
      if (tot[which_in] <= 0 || which.max(tot) != which_in) next
      x <- inputs[[which_in]][a:pk]
      lags <- c(lags, pk - sum((a:pk) * x) / sum(x))
    }
    c(lag = if (length(lags)) stats::median(lags) else NA, n = length(lags))
  }
  tau <- 0; conv <- FALSE
  for (it in 1:30) {
    r <- one(round(tau)); if (is.na(r[["lag"]])) break
    if (abs(r[["lag"]] - tau) < 0.5) { conv <- TRUE; break }
    tau <- min(r[["lag"]], tau_max)
  }
  c(r, iter = it, conv = conv)
}
# Только режим .tau = "series" (регрессия с A″, диагностика). τ_m: центроидный лаг талой воды половодья (дни >= t* гидрол. года) по значимым событиям, где она
# преобладает над талой водой оттепелей и дождём (бесснежные дни после последнего дня Hsnow > SNOW_EPS)
.ssf_tau <- function(E, snow, ss, acc, obs, p) {
  n <- length(snow$Melt); Mp <- pmax(snow$Melt, 0)
  tsd <- ss$hmax_day[acc$id]
  spring <- !is.na(tsd) & seq_len(n) >= tsd
  rw <- rep(FALSE, n)
  for (k in seq_along(acc$start)) {
    idx <- acc$start[k]:acc$end[k]; ls <- suppressWarnings(max(which(snow$Hsnow[idx] > p$SNOW_EPS)))
    from <- if (is.finite(ls)) ls + 1L else 1L
    if (from <= length(idx)) rw[idx[from:length(idx)]] <- TRUE
  }
  inputs <- list(Mp * spring, Mp * !spring, snow$Rain * rw)
  r <- .ssf_centroid_lag(E, inputs, 1, obs, p$TAU_MAX)
  list(tau = round(round(r[["lag"]], 2)), n_events = r[["n"]], converged = r[["conv"]] == 1)
}

# --- Вода на подъёме и метка генезиса --------------------------------------------------------------
# a, b, pk — начало, конец и пик волны; s0 — начало куска ряда; ay — номер расчётного года; tau — лаг талой воды.
# mr, rr, hs — талая вода, дождь и наибольший снегозапас в окнах волны, ms — доля талой воды;
# label_of(msge) — генезис волны, если талая вода преобладает (msge = TRUE) или нет.
# v11: у волны без вложенных событий (leaf) начало a переносится на начало действительного подъёма — последний день, когда
# Q выше минимума не больше чем на rise_f высоты подъёма (до него расход стоял или спадал), и лаг считается от него;
# вода, растаявшая за i суток до начала, входит с весом 1 − i / (L + 1): чем раньше растаяла, тем больше её уже стекло.
# from — откуда искать начало подъёма (по умолчанию a): при expand = lxx, none волна у́же своего подъёма, и поиск идёт от минимума Q
# в ближайшей впадине перед ней (та же граница, что при qmin; attr(tree, "qx")), иначе талая вода половодья терялась бы.
.ssf_water <- function(a, b, pk, s0, ay, tau, dp, snow, acc, ss, p, qt, leaf = TRUE, from = a) {
  doy <- dp$doy; yy <- dp$yy; v11 <- p$.rules != "v10"
  if (v11) {
    leaf <- rep_len(leaf, length(a))
    rf <- p$rise_f
    a <- vapply(seq_along(a), function(i) { u <- from[i]; v <- pk[i]; if (!leaf[i] || v <= u) return(as.numeric(u))
      q <- qt[u:v]; lo <- min(q); w <- which(q <= lo + rf * (q[length(q)] - lo)); u + w[length(w)] - 1 }, 0)
    if (is.null(p$.tau)) tau <- if (p$lag_days > 0) rep(p$lag_days, length(a)) else pmin(p$TAU_MAX, pmax(p$lag_min, ceiling(p$lag_k * (pk - a))))
  }
  r0 <- pmax(s0, a - tau); r1 <- pk
  r0r <- pmax(s0, a - p$RAIN_WIN)
  Mp <- pmax(snow$Melt, 0)
  Rn <- snow$Rain; Hs <- snow$Hsnow; L <- rep_len(tau, length(a)); k <- seq_along(a)
  mr <- if (!v11) vapply(k, function(j) sum(Mp[r0[j]:r1[j]]), 0) else
    vapply(k, function(j) { i <- r0[j]:r1[j]; w <- 1 - (a[j] - i) / (L[j] + 1); w[w > 1] <- 1; sum(Mp[i] * w) }, 0)
  rr <- vapply(k, function(j) sum(Rn[r0r[j]:pk[j]]), 0)
  hs <- vapply(k, function(j) max(Hs[r0[j]:r1[j]]), 0)
  S <- ss[ay, ]; s_start <- S$start; s_end <- S$end; has <- !is.na(s_start)
  snowy <- hs > p$SNOW_EPS | mr >= p$MELT_MIN
  input <- mr + rr; ms <- mr / pmax(input, 1e-9)
  in_spring <- has & ((pk >= s_start & r0 <= s_end) | (r0 <= s_end & b >= s_end))
  # событие началось после схода снега: половодье только при доле талой воды ms >= SOFT_LO (иначе длинное окно
  # талой воды делало половодьем летний дождевой паводок — Che-Gl, август 1984); .spring_ms = FALSE — как v8;
  # в прежних режимах лага (.tau задан) правило не действует — они нужны только для регрессии с A″ и v7
  if (isTRUE(p$.spring_ms) && is.null(p$.tau)) in_spring <- in_spring & !(has & !is.na(s_end) & a > s_end & ms < p$SOFT_LO)
  sumP <- rr
  noinput <- hs > p$SNOW_EPS & input < pmax(p$MELT_MIN, pmin(p$NOINPUT_MAX, p$noinput_frac * hs))
  noinput_spring <- noinput & has & yy[pk] == yy[pmax(1, s_end)] & doy[pk] >= p$spring_first_day & pk <= s_end
  last_day <- ifelse(is.na(S$last_day), acc$end[ay], S$last_day)
  y_sp <- yy[S$last_day]
  early <- !is.na(y_sp) & yy[pk] == y_sp & ifelse(has, pk < s_start, pk <= last_day)
  early[is.na(early)] <- FALSE
  label_of <- function(msge) {
    late <- has & r0 > s_end & pk <= last_day & msge
    spring <- (snowy & (in_spring | late)) | noinput_spring
    thaw <- snowy & !spring & (msge | noinput)
    spring[is.na(spring)] <- FALSE; thaw[is.na(thaw)] <- FALSE
    ifelse(spring, "Snowmelt Flood", ifelse(thaw & early, "Winter Thaw (Early)",
           ifelse(thaw, "Winter Thaw (Late)", if (isTRUE(p$.all_genesis)) "Rainfall Flood" else
                  ifelse(sumP > p$rain_sum_p, "Rainfall Flood", "Mixed / Recession"))))
  }
  list(mr = mr, rr = rr, hs = hs, ms = ms, label_of = label_of, has = has, s_end = s_end, a = a, tau = rep_len(tau, length(a)))
}

# --- Генезис (classify_events2 A″: окно a, nis a, order thaw; лаг — по подъёму события) -------------
# tau: NULL — лаг каждого события L = min(TAU_MAX, max(lag_min, ceiling(lag_k * (пик − начало)))); число — один
# лаг на все события (режимы .tau). Окно талой воды события — [начало − L, пик]; L пишется в tree$lag.
.ssf_classify <- function(tree, dp, snow, acc, ss, segs, p, tau, leaf, qt) {
  THAWS <- c("Winter Thaw (Early)", "Winter Thaw (Late)")
  tree$genesis <- ifelse(tree$type == "Valley", "Baseflow", "Noise")
  ev <- which(tree$type == "Peak" & tree$is_significant)
  tree$melt_rise <- NA_real_; tree$rain_rise <- NA_real_; tree$Hsnow_rise <- NA_real_; tree$lag <- NA_real_
  if (!length(ev)) {
    attr(tree, "flags") <- data.frame(tid = integer(0), ms = numeric(0), label_hi = character(0),
                                      label_lo = character(0), genesis0 = character(0), stringsAsFactors = FALSE)
    attr(tree, "t_on_year") <- rep(NA_real_, length(acc$start))
    return(tree)
  }
  doy <- dp$doy; yy <- dp$yy
  s0 <- vapply(segs, `[`, 0, 1)[tree$seg[ev]]; s1 <- vapply(segs, `[`, 0, 2)[tree$seg[ev]]
  a <- pmax(s0, round(tree$xmin[ev])); b <- pmin(s1, round(tree$xmax[ev])); pk <- tree$peak_day[ev]
  if (is.null(tau)) tau <- pmin(p$TAU_MAX, pmax(p$lag_min, ceiling(p$lag_k * (pk - a))))
  from <- a; qx <- attr(tree, "qx")
  if (!is.null(qx)) { m <- match(a, round(qx$narrow)); from <- ifelse(is.na(m) | qx$qmin[m] >= pk, a, round(qx$qmin[m])) }
  W <- .ssf_water(a, b, pk, s0, tree$ay[ev], tau, dp, snow, acc, ss, p, qt, leaf[ev], from)
  if (p$.rules != "v10") { tau <- W$tau; tree$rise_day <- NA_real_; tree$rise_day[ev] <- W$a }
  mr <- W$mr; rr <- W$rr; hs <- W$hs; ms <- W$ms; label_of <- W$label_of; has <- W$has; s_end <- W$s_end; sumP <- rr
  msge <- ms >= p$THAW_MELT_SHARE
  lab <- label_of(msge)
  hi <- label_of(rep(TRUE, length(ev))); lo <- label_of(rep(FALSE, length(ev)))
  lab0 <- lab
  isleaf <- leaf[ev]; kk <- tree$ay[ev]
  fl_leaf <- isleaf & lab0 == "Snowmelt Flood"
  t_on <- if (any(fl_leaf)) unname(tapply(a[fl_leaf], kk[fl_leaf], min)[as.character(kk)]) else rep(NA_real_, length(ev))
  on <- if (p$.rules %in% c("v14", "v15") && any(fl_leaf)) .ssf_onset(a, b, pk, from, isleaf, lab0 == "Snowmelt Flood", kk, ss, snow, qt, p) else NULL
  if (!is.null(on)) t_on <- on$t[kk]
  # правило порядка: после начала половодья (t_on) до схода снега оттепель -> половодье;
  # после схода снега — тоже половодье, как и на суточном ряду: вся талая вода года после t_on — половодье
  # (.all_genesis = FALSE — как в v9); на шести реках таких событий нет
  ok <- has & !is.na(t_on) & !is.na(s_end)
  in1 <- ok & pk >= t_on & pk <= s_end; aft <- ok & pk > s_end
  after_lab <- if (!isTRUE(p$.all_genesis)) ifelse(sumP > p$rain_sum_p, "Rainfall Flood", "Mixed / Recession") else
    rep("Snowmelt Flood", length(ev))
  promote <- function(L) {
    if (!isTRUE(p$order_rule)) return(L)            # order_rule = FALSE — правило порядка не применяется
    th <- L %in% THAWS; L[in1 & th] <- "Snowmelt Flood"; dn <- aft & th; L[dn] <- after_lab[dn]; L
  }
  lab <- promote(lab); hi <- promote(hi); lo <- promote(lo)
  tree$genesis[ev] <- lab
  tree$melt_rise[ev] <- mr; tree$rain_rise[ev] <- rr; tree$Hsnow_rise[ev] <- hs; tree$lag[ev] <- tau
  fl <- data.frame(tid = ev, ms = ms, label_hi = hi, label_lo = lo, genesis0 = lab0, stringsAsFactors = FALSE)
  attr(tree, "flags") <- fl
  ty <- rep(NA_real_, length(acc$start))
  if (any(fl_leaf)) { tt <- tapply(a[fl_leaf], kk[fl_leaf], min); ty[as.integer(names(tt))] <- tt }
  if (!is.null(on)) { ty <- on$t; attr(tree, "onset") <- on$hold }
  attr(tree, "t_on_year") <- ty
  tree
}

# Значимые события ряда с генезисом. tree — ssf_tree(df$Q); df — Date, Q (как в ssf_separate);
# snow — ssf_snow(). Выход: таблица значимых пиков (xmax > xmin) — tid (строка дерева), даты и индексы
# начала/пика/конца, σ рождения/закрытия, Qpeak, гидрологический год, top/leaf, генезис до и после
# правила порядка, label_hi/lo, ms (доля таяния), окрашивание (col, w_keep, alt — мягкая зона),
# melt_rise, rain_rise, Hsnow_rise (на окне талой воды), lag — лаг талой воды события L, сут.
# Атрибуты: tree (с значимостью и генезисом), acc (годы), seasons, tau (по умолчанию — медиана lag половодий;
# в режимах .tau — лаг на все события), tau_info (только .tau = "series"), t_on_year, E, cut (только режимы .tau).
ssf_events <- function(tree, df, snow, params = ssf_params(), dp = .ssf_dateparts(df$Date)) {
  p <- params; G2C <- .ssf_gen2col()
  n <- nrow(df); segs <- attr(tree, "segs"); qt <- attr(tree, "qt"); obs <- !is.na(df$Q)
  acc <- .ssf_years(dp, df$Q, p)
  tree <- .ssf_significance(tree, qt, acc, segs, p)
  s0 <- vapply(segs, `[`, 0, 1)[tree$seg]; s1 <- vapply(segs, `[`, 0, 2)[tree$seg]
  E <- data.frame(tid = seq_len(nrow(tree)), xmin = pmax(s0, round(tree$xmin)), xmax = pmin(s1, round(tree$xmax)),
                  ymin = tree$ymin, seg = tree$seg, peak_day = tree$peak_day, ay = tree$ay)
  E <- E[tree$type == "Peak" & tree$is_significant & E$xmax > E$xmin, ]
  rownames(E) <- NULL
  tl <- .ssf_nesting(E)
  if (p$.rules != "v10") E$level <- tl$level           # уровень вложенности (1 — внешнее) — для показа
  E$top <- tl$top; E$leaf <- tl$leaf
  ss <- .ssf_seasons(dp, snow, acc, p)
  tau_info <- NULL; tau <- NULL                       # NULL — лаг по подъёму каждого события
  if (identical(p$.tau, "series")) {                  # прежний режим A″: один τ_m по всему ряду
    tau_info <- .ssf_tau(E, snow, ss, acc, obs, p); tau <- tau_info$tau
    if (is.na(tau)) {
      warning(sprintf("τ_m не оценивается (нет событий с преобладающим весенним таянием) — взято RAIN_WIN = %g сут",
                      p$RAIN_WIN), call. = FALSE)
      tau <- p$RAIN_WIN
    }
  } else if (!is.null(p$.tau)) tau <- p$.tau
  if (!is.null(tau)) ss$cut <- ss$end + tau
  tree <- .ssf_classify(tree, dp, snow, acc, ss, segs, p, tau, seq_len(nrow(tree)) %in% E$tid[E$leaf], qt)
  fl <- attr(tree, "flags")
  # окрашенные события и мягкая зона (ms ∈ [SOFT_LO, SOFT_HI], метки hi и lo разные)
  col_of <- function(g) ifelse(g %in% names(G2C), unname(G2C[g]), "Qunattr")
  j <- match(E$tid, fl$tid)
  ev <- data.frame(tid = E$tid, genesis = tree$genesis[E$tid], genesis0 = fl$genesis0[j], label_hi = fl$label_hi[j],
                   label_lo = fl$label_lo[j], ms = fl$ms[j], stringsAsFactors = FALSE)
  ev$col <- ifelse(ev$genesis %in% names(G2C), unname(G2C[ev$genesis]), NA_character_)
  ms <- ev$ms; hi <- ev$label_hi; lo <- ev$label_lo; f <- pmin(1, pmax(0, (ms - p$SOFT_LO) / (p$SOFT_HI - p$SOFT_LO)))
  colored <- !is.na(ev$col)
  bl <- colored & ms >= p$SOFT_LO & ms <= p$SOFT_HI & hi != lo
  if (p$.rules != "v10") {                             # смешанный генезис вне половодья: дождь и оттепель — по доле талой воды
    pr <- colored & hi %in% c("Winter Thaw (Early)", "Winter Thaw (Late)") & lo == "Rainfall Flood"
    f[pr] <- ms[pr]; bl[pr] <- (ms >= p$MIX_MIN & ms <= 1 - p$MIX_MIN)[pr]
  }
  hard_is_hi <- colored & ev$col == col_of(hi)
  ev$w_keep <- ifelse(bl, ifelse(hard_is_hi, f, 1 - f), NA)
  ev$alt <- ifelse(bl, ifelse(hard_is_hi, col_of(lo), col_of(hi)), "")
  ev$w_keep[bl & col_of(hi) == col_of(lo)] <- NA
  # только .all_genesis = FALSE: мягкая зона с жёсткой меткой «смеш./спад»: доля f — метка hi, остаток — Qunattr
  bm <- !colored & ms >= p$SOFT_LO & ms <= p$SOFT_HI & col_of(hi) != col_of(lo) & col_of(hi) != "Qunattr" &
        col_of(lo) == "Qunattr"
  bm[is.na(bm)] <- FALSE
  ev$col[bm] <- col_of(hi[bm]); ev$w_keep[bm] <- f[bm]; ev$alt[bm] <- "Qunattr"
  ev$alt[is.na(ev$col)] <- ""
  d <- df$Date
  out <- data.frame(tid = E$tid, start = d[E$xmin], peak = d[E$peak_day], end = d[E$xmax],
                    xmin = E$xmin, peak_day = E$peak_day, xmax = E$xmax, seg = E$seg,
                    sigma_min = E$ymin, sigma_max = tree$ymax[E$tid], Qpeak = tree$extremum_Q[E$tid],
                    wy = acc$label[E$ay], top = E$top, leaf = E$leaf, ev[-1],
                    melt_rise = tree$melt_rise[E$tid], rain_rise = tree$rain_rise[E$tid],
                    Hsnow_rise = tree$Hsnow_rise[E$tid], lag = tree$lag[E$tid], stringsAsFactors = FALSE)
  if (p$.rules != "v10") { out$level <- E$level; out$rise <- d[tree$rise_day[E$tid]] }
  # attr "tau": по умолчанию — медиана L по событиям с генезисом половодья (для справки; NA, если их нет)
  if (is.null(tau)) {
    sp <- out$lag[out$genesis == "Snowmelt Flood"]
    tau <- if (length(sp)) stats::median(sp) else NA_real_
  }
  attr(out, "tree") <- tree; attr(out, "acc") <- acc; attr(out, "seasons") <- ss; attr(out, "tau") <- tau
  attr(out, "tau_info") <- tau_info; attr(out, "t_on_year") <- attr(tree, "t_on_year"); attr(out, "E") <- E
  attr(out, "cut") <- ss$cut
  attr(out, "onset") <- attr(tree, "onset")            # v14: дни между минимумом расхода и первым таянием
  if (p$.rules %in% c("v14", "v15")) out <- .ssf_onset_events(out, d)
  out
}

# --- Начало половодья по первому таянию (v14) -------------------------------------------------------
# Минимум расхода перед половодьем часто приходится на середину морозной межени: расход уже чуть растёт, а снег ещё копится. Поэтому
# половодье начинается с первого таяния: это день, когда после максимума снегозапаса t* накопилось MELT_MIN мм талой воды.
# x0 — минимум расхода перед первым листом-половодьем года (интервал дерева Уиткина), u — начало крупного события-половодья вокруг него.
#   таяние между u и пиком листа — половодье начинается в этот день;
#   таяния нет, или расход к этому дню уже поднялся на rise_f высоты половодья (модель снега отстаёт от реки) — остаётся x0.
# При узких границах (expand = lxx, none) начало может сдвинуться только вперёд: раньше границы события его не ищут.
# Выход: t — начало половодья по годам; hold (a, s) — дни [a, s − 1] между минимумом расхода и таянием: ещё межень (.ssf_onset_base).
.ssf_first_melt <- function(cM, i0, i1, tstar, p) {
  if (is.na(tstar) || max(i0, tstar) > i1) return(NA_real_)
  i0 <- max(i0, tstar); i <- i0:i1; z <- which(cM[i + 1] - cM[max(tstar, i0 - p$RAIN_WIN)] >= p$MELT_MIN)
  if (length(z)) i[z[1]] else NA_real_
}
.ssf_onset <- function(a, b, pk, from, leaf, flood, ay, ss, snow, qt, p) {
  t <- rep(NA_real_, nrow(ss)); hold <- NULL; cM <- c(0, cumsum(pmax(snow$Melt, 0))); wide <- identical(p$expand, "qmin")
  for (k in unique(ay[leaf & flood])) {
    j <- which(leaf & flood & ay == k); f <- j[which.min(a[j])]; x0 <- a[f]; t[k] <- x0
    u <- if (wide) min(a[flood & ay == k & a <= x0 & b >= x0]) else from[f]
    m <- .ssf_first_melt(cM, u, pk[f] - 1, ss$hmax_day[k], p); if (is.na(m)) next
    if (m > from[f]) {
      lo <- min(qt[from[f]:pk[f]]); if (qt[m] > lo + p$rise_f * (max(qt[pk[j]]) - lo)) next
      hold <- rbind(hold, data.frame(a = from[f], s = m))
    }
    if (wide || m > x0) t[k] <- m
  }
  list(t = t, hold = hold)
}
# Строка события в полосе: на единицу ниже самого нижнего события, с которым оно пересекается. Пока события вложены друг в друга, это уровень
# вложенности; после сдвига начала половодья крупная оттепель и половодье могут пересечься частично, и в одной строке они бы наложились.
.ssf_rows <- function(E) {
  row <- rep(1, nrow(E)); st <- integer(0)
  for (i in order(E$xmin, -E$xmax, -E$ymin, method = "radix")) { st <- st[E$xmax[st] > E$xmin[i]]; row[i] <- 1 + max(0, row[st]); st <- c(st, i) }
  row
}
# События-половодья, внутри которых оказалось начало половодья, начинаются с него; вложенность пересчитывается
.ssf_onset_events <- function(out, Date) {
  ty <- attr(out, "t_on_year"); E <- attr(out, "E"); acc <- attr(out, "acc")
  for (k in which(!is.na(ty))) {
    j <- which(out$col %in% "Qspri" & acc$id[out$peak_day] == k & out$xmin < ty[k] & out$peak_day > ty[k]); out$xmin[j] <- E$xmin[j] <- ty[k]
  }
  out$top <- E$top <- .ssf_nesting(E)$top; out$level <- E$level <- .ssf_rows(E); out$start <- Date[out$xmin]
  attr(out, "E") <- E; out
}
# Подъём половодья вне событий: небольшой пик на нём не стал значимым, и событие начинается уже с впадины на середине подъёма.
# Тогда начало — первое таяние на этом подъёме (непрерывный сток половодья прямо перед событием).
.ssf_onset_join <- function(S, ty, moved, ss, snow, acc, p) {
  S[is.na(S)] <- 0; g <- c(TRUE, diff(S > 0) != 0); st <- which(g)[cumsum(g)]; cM <- c(0, cumsum(pmax(snow$Melt, 0)))
  for (k in which(!is.na(ty) & ty > 1 & !moved)) if (S[ty[k] - 1] > 0) {
    m <- .ssf_first_melt(cM, max(st[ty[k] - 1], acc$start[k]), ty[k] - 1, ss$hmax_day[k], p); if (!is.na(m)) ty[k] <- m
  }
  ty
}
# До начала половодья небольшой прирост расхода относится к базису. Базис растёт не быстрее, чем спадает (BASE_FALL_K в сутки): прирост круче
# остаётся быстрым стоком (оттепель). После начала половодья базис так же плавно возвращается к кривой метода.
.ssf_onset_base <- function(bt, qt, hold, qm, p) {
  n <- length(bt)
  for (z in seq_len(NROW(hold))) {
    a <- hold$a[z]; s <- hold$s[z]; i <- a:(s - 1); if (anyNA(bt[i])) next
    up <- pmax(bt[i], qt[i] - max(0, qt[a] - bt[a])); for (k in seq_along(i)[-1]) up[k] <- min(up[k], max(bt[i[k]], up[k - 1] / p$BASE_FALL_K + p$BASE_FALL_C * qm[i[k]]))
    bt[i] <- pmin(qt[i], up); v <- bt[s - 1]; t <- s
    while (t <= n && !is.na(bt[t]) && (v <- v * p$BASE_FALL_K - p$BASE_FALL_C * qm[t]) > bt[t]) { bt[t] <- min(v, qt[t]); t <- t + 1 }
    i <- a:min(t, n); if (!anyNA(bt[i])) bt[i] <- .ssf_limit_fall(bt[i], p$BASE_FALL_K, p$BASE_FALL_C * qm[i])
  }
  bt
}

# --- Базис ----------------------------------------------------------------------------------------
# Базис по кускам ряда (NA вне кусков): фильтр base_method по всему ряду расхода (куски без NA), интерполированный в пропусках.
# От событий и их границ не зависит (кроме метода Куделина — .ssf_kudelin). qm — средний расход года на каждый день (NULL — среднее ряда).
# v13: подземное питание не иссякает так быстро, как спадает паводок. Фильтр этого не знает: на спаде кривая упирается в расход и падает вместе
# с ним (на треть за три дня). .ssf_limit_fall обратным проходом опускает кривую заранее, чтобы к впадине она подходила плавно.
.ssf_limit_fall <- function(b, k, add) {
  n <- length(b); if (n > 1) for (i in (n - 1L):1L) { m <- b[i + 1L] / k + add[i]; if (b[i] > m) b[i] <- m }
  b
}
ssf_baseflow <- function(Q, params = ssf_params(), qm = NULL) {
  p <- params; Q <- as.numeric(Q); bt <- rep(NA_real_, length(Q))
  if (p$base_method == "kudelin") stop("метод Куделина строится по событиям: базис — в результате ssf_separate()", call. = FALSE)
  if (is.null(qm)) qm <- rep(mean(Q, na.rm = TRUE), length(Q))
  qm[!is.finite(qm)] <- 0
  qf <- .ssf_lh_filter(Q, a = p$filter_a, k = p$filter_k, C = p$filter_c, aq = p$filter_aq, passes = p$FILTER_PASSES,
                       padding = p$FILTER_PAD, method = p$base_method, nonneg = isTRUE(p$.base_pos), init0 = p$.rules %in% c("v13", "v14", "v15"))
  for (s in .ssf_segments(Q, p)) {
    i <- s[1]:s[2]; bt[i] <- .ssf_fill_gaps(qf[i])
    if (p$.rules %in% c("v13", "v14", "v15") && p$BASE_FALL_K < 1) bt[i] <- .ssf_limit_fall(pmin(bt[i], .ssf_fill_gaps(Q[i])), p$BASE_FALL_K, p$BASE_FALL_C * qm[i])
  }
  bt
}
# Расчленение Б. И. Куделина (1960), как в grwat (filter = "kudelin"): в межень (вне событий) подземный сток равен расходу; под паводком —
# прямая от начала до конца верхнего события (высокая впадина между двумя паводками меженью не считается), а если прямая пересекает
# гидрограф — ломаная через нижние впадины (нижняя выпуклая оболочка);
# в половодье из-за подпора — прямая от расхода в день начала до нуля в день пика и обратно до расхода в день конца.
# Начало и конец половодья — ближайшие к снеговым событиям года впадины с расходом не больше KUD_END от пика (нет таких — самая низкая впадина).
.ssf_lower_hull <- function(q) {
  n <- length(q); if (n < 3) return(q)
  h <- integer(n); m <- 0L
  for (i in seq_len(n)) {
    while (m > 1 && (q[h[m]] - q[h[m - 1L]]) * (i - h[m]) >= (q[i] - q[h[m]]) * (h[m] - h[m - 1L])) m <- m - 1L
    m <- m + 1L; h[m] <- i
  }
  stats::approx(h[seq_len(m)], q[h[seq_len(m)]], seq_len(n))$y
}
.ssf_kudelin <- function(qt, segs, events, acc, p) {
  n <- length(qt); bt <- rep(NA_real_, n); for (s in segs) bt[s[1]:s[2]] <- qt[s[1]:s[2]]
  if (is.null(events) || !nrow(events)) return(bt)
  leaf <- events[events$leaf, ]; top <- events[events$top, ]; V <- sort(unique(c(leaf$xmin, leaf$xmax)))
  cov <- .ssf_covered(events$xmin, events$xmax, n)
  run <- cumsum(c(TRUE, diff(cov) != 0)); fl <- NULL                                   # непрерывные цепочки событий
  sp <- leaf[leaf$col %in% "Qspri", ]
  for (e in split(sp, acc$id[sp$peak_day])) {
    a <- min(e$xmin); b <- max(e$xmax); tp <- e$peak_day[which.max(qt[e$peak_day])]; lim <- p$KUD_END * qt[tp]
    v <- V[run[V] == run[a] & V <= a]; a <- if (any(qt[v] <= lim)) max(v[qt[v] <= lim]) else v[which.min(qt[v])]
    v <- V[run[V] == run[b] & V >= b]; b <- if (any(qt[v] <= lim)) min(v[qt[v] <= lim]) else v[which.min(qt[v])]
    fl <- rbind(fl, c(a, tp, b))
  }
  inf <- rep(FALSE, n)
  for (j in seq_len(NROW(fl))) {
    f <- fl[j, ]; if (f[1] >= f[2] || f[2] >= f[3]) next
    d <- f[1]:f[3]; bt[d] <- pmin(qt[d], stats::approx(f, c(qt[f[1]], 0, qt[f[3]]), d)$y); if (length(d) > 2) inf[d[-c(1, length(d))]] <- TRUE
  }
  d <- which(cov & !inf); J0 <- sort(unique(c(top$xmin, top$xmax)))                    # события вне половодья: цепочки от межени до межени
  for (z in split(d, cumsum(c(TRUE, diff(d) != 1)))) {
    a <- z[1]; b <- z[length(z)]; J <- c(a, J0[J0 > a & J0 < b], b)
    # высокая впадина между двумя паводками — не межень: расход в ней больше KUD_VALLEY · прямая между соседними опорными впадинами
    while (length(J) > 2) {
      i <- 2:(length(J) - 1); x <- qt[J[i]] / pmax(1e-12, qt[J[i - 1]] + (qt[J[i + 1]] - qt[J[i - 1]]) * (J[i] - J[i - 1]) / (J[i + 1] - J[i - 1]))
      if (max(x) <= p$KUD_VALLEY) break
      J <- J[-i[which.max(x)]]
    }
    for (i in seq_len(length(J) - 1L)) { k <- J[i]:J[i + 1L]; bt[k] <- pmin(bt[k], .ssf_lower_hull(qt[k])) }
  }
  bt
}

# --- Расчленение -----------------------------------------------------------------------------------
# Дни, покрытые отрезками [x0, x1]
.ssf_covered <- function(x0, x1, n) cumsum(tabulate(x0, n + 1L) - tabulate(x1 + 1L, n + 1L))[seq_len(n)] > 0
# Хозяин хвоста спада: быстрый сток (Q - b > 0) вне всех значимых событий сразу после конца события —
# самое внутреннее окрашенное событие из кончившихся в последний покрытый день
# head = TRUE (expand != "qmin"): промежуток между событиями делится в день (последнего) минимума Q — дни после
# минимума (подъём) получают хозяином событие, начинающееся сразу за промежутком (самое внутреннее окрашенное):
# без раздвижения границ событие — только «ядро» волны, и его генезис переносится на подъём и на спад.
.ssf_tail_owner <- function(qt, bt, segs, E, n, colored, head = FALSE) {
  x0 <- E$xmin; x1 <- E$xmax; covered <- .ssf_covered(x0, x1, n)
  quick <- qt - pmin(qt, bt)
  owner <- rep(NA_integer_, n); is_col <- E$tid %in% colored
  segof <- rep(NA_integer_, n); for (s in seq_along(segs)) segof[segs[[s]][1]:segs[[s]][2]] <- s
  s0 <- vapply(segs, `[`, 0, 1)
  cand_d <- which(!covered & !is.na(quick) & quick > 0)
  cand_d <- cand_d[!is.na(segof[cand_d]) & cand_d > s0[segof[cand_d]]]
  if (length(cand_d)) {                              # внутри непрерывного промежутка хозяин один и тот же
    o <- order(x1, !is_col, E$ymin, method = "radix"); aft <- covered[cand_d - 1L]
    own <- ifelse(aft, E$tid[o][match(cand_d - 1L, x1[o])], NA_integer_)
    brk <- aft | c(TRUE, diff(cand_d) != 1L); owner[cand_d] <- own[brk][cumsum(brk)]
  }
  if (head) {
    is_cand <- rep(FALSE, n); is_cand[cand_d] <- TRUE
    last <- cummax(ifelse(covered, seq_len(n), 0L)); o <- order(x0, !is_col, E$ymin, method = "radix")
    for (j in o[!duplicated(x0[o])]) {
      s <- x0[j]
      if (!is_col[j] || s <= 1 || covered[s - 1L] || is.na(segof[s - 1L]) || segof[s - 1L] != segof[s]) next
      run <- max(last[s - 1L] + 1L, s0[segof[s]]):(s - 1L)
      q <- qt[run]; w <- which(q == min(q)); m <- run[w[length(w)]]
      if (m >= s - 1L) next
      dd <- (m + 1L):(s - 1L); dd <- dd[is_cand[dd]]
      owner[dd] <- E$tid[j]
    }
  }
  owner
}
# Послойное расчленение куска (mask): подошва верхнего события — базис, у вложенного — хорда;
# слой старого события под новым другого генезиса спадает не медленнее SPRING_REC_K в сутки
# (половодье защищено до схода снега + L события); мягкая зона делит объём источника (w_keep / alt).
.ssf_separate_segment <- function(idx, Q, base, ev, p) {
  n <- length(idx); off <- idx[1] - 1L
  comp <- matrix(0, n, 3, dimnames = list(NULL, c("Qspri", "Qrain", "Qthaw")))
  qbase <- pmin(Q, base)
  if (nrow(ev)) {
    ev <- ev[order(-ev$ymin, ev$xmin, method = "radix"), ]
    xs <- ev$xmin - off; xe <- ev$xmax - off; ce <- ev$cut - off
    col <- match(ev$col, colnames(comp)); wk <- ev$w_keep; alt <- match(ev$alt, colnames(comp))     # alt = "Qunattr" (только .all_genesis = FALSE) — NA
    len <- xe - xs + 1L; ee <- rep(seq_along(xs), len); dd <- sequence(len, xs)
    o <- order(dd, ee, method = "radix"); ee <- ee[o]; dd <- dd[o]                                   # строка — слой события ee в день dd
    f <- which(!duplicated(dd)); m <- diff(c(f, length(dd) + 1L)); lev <- sequence(m); rows <- split(seq_along(dd), lev)
    Qd <- Q[dd]; Fl <- pmin(Qd, base[dd])
    for (r in rows[-1]) {
      e <- ee[r]; h <- Q[xs[e]] + (Q[xe[e]] - Q[xs[e]]) * (dd[r] - xs[e]) / (xe[e] - xs[e])
      Fl[r] <- pmin(Qd[r], pmax(Fl[r - 1L], h))
    }
    last <- rep(f + m - 1L, m); up <- c(Fl[-1], 0); up[f + m - 1L] <- Qd[f + m - 1L]; amt <- up - Fl
    tsrc <- ee[last]; tgt <- col[tsrc]; K <- p$SPRING_REC_K
    # слой события своего цвета идёт хозяину дня; слой другого цвета — сначала прежнему генезису (g1, a1), остаток — хозяину дня
    g1 <- s1 <- rep(NA_integer_, length(dd)); a1 <- numeric(length(dd)); a2 <- amt
    mix <- unique(ee[col[ee] != tgt])
    if (length(mix)) for (R in split(seq_along(ee), factor(ee, levels = mix))) {
      e <- ee[R[1]]; g <- col[e]; gs <- e; cp <- amt[R[1]]
      for (r in R) {
        A <- amt[r]
        if (g == tgt[r]) { cp <- A; next }
        prot <- is.na(K) || (g == 1L && (is.na(ce[e]) || dd[r] <= ce[e]))
        al <- if (prot) A else min(A, cp * K)
        g1[r] <- g; s1[r] <- gs; a1[r] <- al; a2[r] <- A - al; cp <- al
        if (!prot && al <= 1e-9 * max(1, Qd[r])) { g <- tgt[r]; gs <- tsrc[r]; cp <- A - al }
      }
    }
    put <- function(d, k, A, s) {                                                                 # дни d не повторяются
      w <- wk[s]; x <- comp[cbind(d, k)] + A; h <- which(!is.na(w) & A != 0)
      if (length(h)) { mv <- A[h] * (1 - w[h]); x[h] <- x[h] - mv }
      comp[cbind(d, k)] <<- x
      if (length(h)) { z <- !is.na(alt[s[h]]); i <- cbind(d[h], alt[s[h]])[z, , drop = FALSE]; comp[i] <<- comp[i] + mv[z] }
    }
    for (r in rows) {
      z <- r[!is.na(g1[r])]; if (length(z)) put(dd[z], g1[z], a1[z], s1[z])
      put(dd[r], tgt[r], a2[r], tsrc[r])
    }
  }
  quick <- Q - qbase
  cbind(Qbase = qbase, comp, Qunattr = pmax(0, quick - rowSums(comp)))
}

# Быстрый сток вне значимых событий (мелкие волны) получает генезис по тем же правилам, что и события: каждый
# непрерывный участок — отдельная волна. Если на её подъёме не было ни дождя, ни таяния (меньше MELT_MIN мм), вода могла
# прийти только из запасов водосбора — базисный сток. После этого Qunattr = 0 во все дни.
# v12: базис не должен повторять подъём паводка, поэтому «базисная» волна проверяется ещё раз (.ssf_join_waves):
#   подъём, который без разрыва переходит в событие (SSF отрезал его мелкой рябью), — часть этого события;
#   новый подъём не ниже порога паводка (wave_h · средний расход года) получает генезис по снегу и сезону, как событие «снег без
#   воды» (label_of: снег есть — таяние, нет — дождь; модель воды не дала, но паводок был). Подъём — над бо́льшим из двух
#   предыдущих дней: однодневный провал расхода (ошибка ряда, ледостав) — не начало паводка;
#   в базисе остаются только колебания межени ниже порога. v13: и они получают генезис по снегу и сезону — базис всегда кривая метода.
.ssf_year_mean <- function(Q, acc) vapply(seq_along(acc$start), function(k) mean(Q[acc$start[k]:acc$end[k]], na.rm = TRUE), 0)[acc$id]
.ssf_join_waves <- function(d, a, b, g, u, Q, events, seg, col, lab, thr) {
  day <- col[g]; own <- rep(NA_integer_, length(d)); n <- length(Q); E <- which(events$leaf & !is.na(events$col))
  for (j in which(col == "Qbase")) {
    k <- which(g == j); A <- a[j]; B <- b[j]; m <- B + 1L                  # [A, m-1] — сама волна, [m, B] — подъём следующего события
    e <- if (B < n && seg[B + 1L] == seg[B]) E[events$xmin[E] <= B + 1L & events$xmax[E] >= B + 1L] else integer(0)
    if (length(e)) {
      lo <- max(which(u[A:B] == min(u[A:B]))) + A - 1L
      if (Q[B] > Q[lo]) { m <- lo; e <- e[which.min(events$xmin[e])]; day[k[d[k] >= m]] <- events$col[e]; own[k[d[k] >= m]] <- events$tid[e] }
    }
    if (m > A && A > 2L && seg[A - 2L] == seg[A] && isTRUE(max(Q[A:(m - 1L)]) - max(Q[A - 2:1]) >= thr[A])) day[k[d[k] < m]] <- lab[j]
  }
  list(col = day, tid = own)
}
.ssf_small_waves <- function(M, Q, segs, events, dp, snow, acc, ss, p) {
  n <- nrow(M); cov <- .ssf_covered(events$xmin, events$xmax, n)
  G2C <- .ssf_gen2col(); u <- M[, "Qunattr"]; u[is.na(u)] <- 0; seg <- rep(0L, n); for (s in seq_along(segs)) seg[segs[[s]][1]:segs[[s]][2]] <- s
  i <- which(u > 0 & ((cov & p$.rules == "v10") | u <= 1e-9 * pmax(1, Q)))   # остатки округления — базису
  M[i, "Qbase"] <- M[i, "Qbase"] + u[i]; u[i] <- 0
  i <- which(u > 0)
  if (length(i)) {
    g <- cumsum(c(TRUE, diff(i) != 1 | diff(seg[i]) != 0)); a <- i[!duplicated(g)]; b <- i[!duplicated(g, fromLast = TRUE)]
    pk <- a + vapply(seq_along(a), function(j) which.max(Q[a[j]:b[j]]), 0L) - 1L
    W <- .ssf_water(a, b, pk, vapply(segs, `[`, 0, 1)[seg[a]], acc$id[pk], pmin(p$TAU_MAX, pmax(p$lag_min, ceiling(p$lag_k * (pk - a)))), dp, snow, acc, ss, p, Q)
    col <- unname(G2C[W$label_of(W$ms >= p$THAW_MELT_SHARE)])
    lab <- col; col[W$mr + W$rr < p$MELT_MIN] <- "Qbase"
    day <- col[g]; tid <- rep(NA_integer_, length(i))
    if (p$.rules %in% c("v12", "v13", "v14", "v15")) {
      z <- .ssf_join_waves(i, a, b, g, u, Q, events, seg, col, lab, p$wave_h * .ssf_year_mean(Q, acc)); day <- z$col; tid <- z$tid
      if (p$.rules %in% c("v13", "v14", "v15")) { k <- day == "Qbase"; day[k] <- lab[g[k]] }
      g2 <- cumsum(c(TRUE, diff(g) != 0 | day[-1] != day[-length(day)] | diff(ifelse(is.na(tid), 0L, tid)) != 0)); f <- !duplicated(g2); w <- g[f]      # волны — по дням с одним генезисом
      a <- i[f]; b <- i[!duplicated(g2, fromLast = TRUE)]; pk <- a + vapply(seq_along(a), function(j) which.max(Q[a[j]:b[j]]), 0L) - 1L
      col <- day[f]; tid1 <- tid[f]; W <- lapply(W[c("ms", "tau", "mr", "rr")], function(x) x[w])
    }
    k <- cbind(i, match(day, colnames(M))); M[k] <- M[k] + u[i]
    # таблица мелких волн: границы, пик, вода на подъёме и генезис (attr(events, "waves"); только v11)
    if (p$.rules != "v10") attr(M, "waves") <- data.frame(xmin = a, peak_day = pk, xmax = b, col = col, ms = W$ms, lag = W$tau, melt_rise = W$mr, rain_rise = W$rr)
    if (p$.rules %in% c("v12", "v13", "v14", "v15")) attr(M, "waves")$tid <- tid1       # событие, частью которого стала волна (NA — отдельная волна)
  }
  M[!is.na(M[, "Qunattr"]), "Qunattr"] <- 0
  M
}

# --- Нет воды — базисный сток (v15) -----------------------------------------------------------------
# Сток не может быть дождём или оттепелью, если давно не было ни дождя, ни таяния: паводок уже стёк, река питается запасами водосбора.
# Сухие сутки считаются с последнего дня, когда за RAIN_WIN суток набралось MELT_MIN мм воды. До DRY_FROM суток ничего не меняется, к DRY_TO
# дождь и оттепели целиком переходят в базис. w — доля, которая ещё считается быстрым стоком (1 — вода была недавно, 0 — чистый базис).
# Базис при этом растёт и спадает не быстрее 1 − BASE_FALL_K в сутки (+ BASE_FALL_C среднего расхода года, qm). Поэтому крутой подъём в сухое
# время остаётся быстрым стоком: вода была, но модель снега её не увидела (температура — средняя по водосбору); иначе базис повторял бы паводок.
.ssf_dry_share <- function(snow, p) {
  n <- nrow(snow); w <- snow$Rain + pmax(snow$Melt, 0); w[is.na(w)] <- 0; k <- p$RAIN_WIN; cw <- c(numeric(k), cumsum(w))
  wet <- cw[seq_len(n) + k] - cw[seq_len(n)] >= p$MELT_MIN; i <- seq_len(n)
  dry <- i - cummax(ifelse(wet, i, 0L)); pmin(1, pmax(0, (p$DRY_TO - dry) / (p$DRY_TO - p$DRY_FROM)))
}
.ssf_dry <- function(M, Q, w, qm, p) {
  rt <- M[, "Qrain"] + M[, "Qthaw"]; sp <- M[, "Qspri"]; b0 <- M[, "Qbase"]; ok <- !is.na(rt) & !is.na(b0) & !is.na(sp); mv <- ifelse(ok, rt * (1 - w), 0)
  if (!any(mv > 0)) return(M)
  n <- nrow(M); a <- s <- numeric(n); e <- 0; b <- sp1 <- left <- NA_real_       # a — в базис из дождя и оттепелей, s — из половодья, e = a + s
  K <- p$BASE_FALL_K; add <- p$BASE_FALL_C * qm
  for (i in seq_len(n)) {                                                       # без min и max — так в несколько раз быстрее
    e <- e * K - add[i]; if (e < 0) e <- 0; if (!ok[i]) { sp1 <- NA_real_; next }
    m <- mv[i]; S <- sp[i]
    if (m == 0 && e == 0 && (is.na(sp1) || S > sp1 || S <= left)) { b <- b0[i]; sp1 <- left <- S; next }
    if (m > 0 && !is.na(b)) { g <- b / K + add[i] - b0[i]; if (g < 0) g <- 0; if (m > g) m <- g }
    r <- rt[i]; if (e < m) e <- m; if (e > r + S) e <- r + S
    z <- e - m; if (z > S) z <- S
    if (!is.na(sp1) && S <= sp1 && z < S - left) z <- S - left                   # на спаде половодья его остаток не растёт
    y <- e - z; if (y < m) y <- m; if (y > r) y <- r
    a[i] <- y; s[i] <- z; e <- y + z; b <- b0[i] + e; sp1 <- S; left <- S - z
  }
  f <- ifelse(ok & rt > 0, 1 - a / rt, 1)
  M[, "Qrain"] <- M[, "Qrain"] * f; M[, "Qthaw"] <- M[, "Qthaw"] * f; M[, "Qspri"] <- ifelse(s > 0, pmax(0, sp - s), sp); M[, "Qbase"] <- ifelse(a + s > 0, pmin(b0 + a + s, Q), b0)
  M
}
# Событие (не половодье) с пиком в сухое время, от которого над базисом осталось меньше порога паводка thr, — не паводок: убирается из таблицы
# (внешнее — если внутри ничего не осталось), в дереве — «Baseflow». Мелкие волны — так же.
.ssf_dry_events <- function(ev, w, quick, thr, p) {
  low <- w == 0 & !is.na(quick) & quick < thr; dry <- low[ev$peak_day] & !ev$col %in% "Qspri"; drop <- dry & ev$leaf
  for (j in which(dry & !ev$leaf)) { i <- ev$leaf & ev$xmin >= ev$xmin[j] & ev$xmax <= ev$xmax[j]; drop[j] <- all(drop[i]) }
  wv <- attr(ev, "waves"); if (!is.null(wv)) { wv$col[low[wv$peak_day] & wv$col != "Qspri"] <- "Qbase"; wv$tid[wv$tid %in% ev$tid[drop]] <- NA }
  at <- attributes(ev); E <- at$E; tr <- at$tree; tr$genesis[ev$tid[drop]] <- "Baseflow"
  out <- ev[!drop, , drop = FALSE]; E <- E[!E$tid %in% ev$tid[drop], , drop = FALSE]; rownames(out) <- rownames(E) <- NULL
  if (any(drop)) { N <- .ssf_nesting(E); out$top <- E$top <- N$top; out$leaf <- E$leaf <- N$leaf; out$level <- E$level <- .ssf_rows(E) }
  for (v in setdiff(names(at), c("names", "row.names", "class", "E", "tree", "waves"))) attr(out, v) <- at[[v]]
  attr(out, "E") <- E; attr(out, "tree") <- tr; attr(out, "waves") <- wv; out
}

# Проверка и приведение входа: Date, Q, Temp, Prec (по именам, иначе — 4 столбца по позициям)
.ssf_check_input <- function(df) {
  if (!is.data.frame(df)) stop("df должен быть data.frame")
  nm <- c("Date", "Q", "Temp", "Prec")
  if (!all(nm %in% names(df))) {
    if (ncol(df) == 4) names(df) <- nm
    else stop("нужны столбцы Date, Q, Temp, Prec (или ровно 4 столбца в этом порядке)")
  }
  df <- df[nm]
  if (!inherits(df$Date, "Date")) stop("столбец Date должен иметь класс Date")
  if (anyNA(df$Date)) stop("в Date есть пропуски")
  if (anyDuplicated(df$Date)) stop("в Date есть повторяющиеся даты")
  for (v in nm[-1]) if (!is.numeric(df[[v]])) stop("столбец ", v, " должен быть числовым")
  if (any(df$Q < 0, na.rm = TRUE)) stop("в Q есть отрицательные значения")
  if (any(df$Prec < 0, na.rm = TRUE)) stop("в Prec есть отрицательные значения")
  if (!any(!is.na(df$Q))) stop("в Q нет ни одного значения")
  if (!any(!is.na(df$Temp))) stop("в Temp нет ни одного значения")
  df <- df[order(df$Date), ]
  full <- seq(df$Date[1], df$Date[nrow(df)], by = "day")
  if (length(full) != nrow(df)) {                  # дополнение до сплошного суточного ряда (как grwat)
    i <- match(full, df$Date)
    df <- data.frame(Date = full, Q = df$Q[i], Temp = df$Temp[i], Prec = df$Prec[i])
  }
  rownames(df) <- NULL
  df
}

# Расчленение суточного гидрографа. df — Date, Q, Temp, Prec (пропуски допускаются; недостающие даты
# дополняются). Выход — data.frame Date, Q, Qbase, Quick, Qspri, Qrain, Qthaw
# (Qbase + Qspri + Qrain + Qthaw = Q; при .all_genesis = FALSE — ещё Qunattr, как в v9; Quick = Q - Qbase; дни без Q и вне кусков ряда — NA).
# Атрибуты: events (ssf_events), params, tau (сут; по умолчанию медиана L половодий — для справки), snow (сезоны таяния по гидрологическим годам).
ssf_separate <- function(df, params = ssf_params()) {
  if (!inherits(params, "ssf_params")) stop("params — результат ssf_params()")
  .ssf_check_params(params)                                # список могли поправить после ssf_params()
  p <- .ssf_resolve_params(params); G2C <- .ssf_gen2col(); COMP5 <- c("Qbase", "Qspri", "Qrain", "Qthaw", "Qunattr")
  df <- .ssf_check_input(df)
  n <- nrow(df); obs <- !is.na(df$Q)
  snow <- ssf_snow(df$Temp, df$Prec, p)
  tree <- ssf_tree(df$Q, p)
  segs <- attr(tree, "segs"); qt <- attr(tree, "qt")
  M <- matrix(NA_real_, n, 5, dimnames = list(NULL, COMP5))
  if (!length(segs)) {
    warning(sprintf("нет кусков ряда Q длиной >= %d сут — расчленение не выполнено", p$SEG_MIN), call. = FALSE)
    events <- NULL; tau <- NA_real_; ss <- NULL; acc <- NULL; t_on_year <- NULL
  } else {
    dp <- .ssf_dateparts(df$Date); events <- ssf_events(tree, df, snow, p, dp)
    tau <- attr(events, "tau"); ss <- attr(events, "seasons"); acc <- attr(events, "acc"); E <- attr(events, "E")
    t_on_year <- attr(events, "t_on_year")
    if (p$base_method == "kudelin") BT <- .ssf_kudelin(qt, segs, events, acc, p) else {
      qm <- .ssf_year_mean(df$Q, acc); BT <- ssf_baseflow(df$Q, p, qm)
      if (NROW(attr(events, "onset"))) BT <- .ssf_onset_base(BT, qt, attr(events, "onset"), ifelse(is.finite(qm), qm, 0), p)
    }
    cut <- ss$end[acc$id[events$peak_day]] + events$lag     # защита половодья: сход снега + L события
    ev_all <- data.frame(tid = events$tid, xmin = events$xmin, xmax = events$xmax, ymin = events$sigma_min,
                         seg = events$seg, cut = cut, col = events$col, w_keep = events$w_keep, alt = events$alt,
                         stringsAsFactors = FALSE)
    ev_all <- ev_all[!is.na(ev_all$col), ]
    TOW <- .ssf_tail_owner(qt, BT, segs, E, n, colored = ev_all$tid, head = !identical(p$expand, "qmin"))
    for (s in seq_along(segs)) {
      idx <- segs[[s]][1]:segs[[s]][2]
      M[idx, ] <- .ssf_separate_segment(idx, qt[idx], BT[idx], ev_all[ev_all$seg == s, ], p)
    }
    M[!obs, ] <- NA
    # хвосты спада — цвет хозяина (событие мягкой зоны — доля w_keep, остаток alt)
    td <- which(!is.na(TOW) & obs)
    k <- match(TOW[td], ev_all$tid)
    ok <- !is.na(k); td <- td[ok]; k <- k[ok]
    cc <- ev_all$col[k]; full <- M[td, "Qunattr"]; amt <- full
    if (p$.rules != "v10" && length(td)) {                 # хвост — только спад: не выше вчерашнего; новый подъём — отдельная волна
      quick <- pmax(0, qt - pmin(qt, BT)); lim <- 0
      tail <- td >= ev_all$xmin[k]                         # подъём перед событием (expand = lxx, none) — не хвост
      cont <- c(FALSE, diff(td) == 1L & diff(k) == 0L); q0 <- numeric(length(td)); q0[td > 1] <- quick[td[td > 1] - 1L]
      for (z in which(tail)) { lim <- min(full[z], if (cont[z]) lim else q0[z]); amt[z] <- lim }
    }
    wkeep <- ifelse(is.na(ev_all$w_keep[k]), 1, ev_all$w_keep[k]); altc <- ifelse(is.na(ev_all$w_keep[k]), "", ev_all$alt[k])
    for (c in c("Qspri", "Qrain", "Qthaw")) {
      i <- cc == c; M[td[i], c] <- M[td[i], c] + amt[i] * wkeep[i]
      j <- altc == c; M[td[j], c] <- M[td[j], c] + amt[j] * (1 - wkeep[j])
    }
    M[td, "Qunattr"] <- (full - amt) + amt * ifelse(altc == "Qunattr", 1 - wkeep, 0)
    if (p$.rules != "v10") {                               # после схода снега слой половодья вне его событий только убывает
      j <- events$leaf & events$col %in% "Qspri"; own <- .ssf_covered(events$xmin[j], events$xmax[j], n)
      se <- ss$end[acc$id]; S <- M[, "Qspri"]
      for (t1 in which(!is.na(se) & seq_len(n) > se & !own & !is.na(S))) if (t1 > 1 && !is.na(S[t1 - 1]) && S[t1] > S[t1 - 1]) {
        M[t1, "Qunattr"] <- M[t1, "Qunattr"] + S[t1] - S[t1 - 1]; S[t1] <- S[t1 - 1]
      }
      M[, "Qspri"] <- S
    }
    if (isTRUE(p$.all_genesis)) M <- .ssf_small_waves(M, df$Q, segs, events, dp, snow, acc, ss, p)
    waves <- attr(M, "waves"); attr(M, "waves") <- NULL
    if (!is.null(waves)) attr(events, "waves") <- cbind(start = df$Date[waves$xmin], peak = df$Date[waves$peak_day], end = df$Date[waves$xmax], waves)
    if (p$.rules %in% c("v14", "v15") && identical(p$expand, "qmin")) {  # подъём, примыкающий к первому событию-половодью, — его начало
      t0 <- t_on_year; t_on_year <- .ssf_onset_join(M[, "Qspri"], t0, t0 %in% attr(events, "onset")$s, ss, snow, acc, p); w <- attr(events, "waves")
      for (k in which(t_on_year < t0)) {
        a <- t_on_year[k]; j <- events$xmin == t0[k] & events$col %in% "Qspri"; events$xmin[j] <- a; E$xmin[E$tid %in% events$tid[j]] <- a
        for (z in which(w$xmax >= a & w$xmin < t0[k])) {     # волна или её часть вошла в событие
          if (w$xmin[z] < a) { w <- rbind(w, w[z, ]); w$xmax[z] <- a - 1; w$peak_day[z] <- w$xmin[z] - 1 + which.max(qt[w$xmin[z]:(a - 1)]); z <- nrow(w); w$xmin[z] <- a; w$peak_day[z] <- a - 1 + which.max(qt[a:w$xmax[z]]) }
          w$tid[z] <- events$tid[j][which.max(events$sigma_min[j] == min(events$sigma_min[j]))]
        }
      }
      events$level <- E$level <- .ssf_rows(E); events$start <- df$Date[events$xmin]; attr(events, "t_on_year") <- t_on_year; attr(events, "E") <- E
      # порядок «оттепели, потом половодье»: талая вода до начала половодья — оттепель
      ton <- t_on_year[acc$id]
      if (isTRUE(p$order_rule)) {
        pre <- which(!is.na(ton) & seq_len(n) < ton & !is.na(M[, "Qspri"]) & M[, "Qspri"] != 0)
        M[pre, "Qthaw"] <- M[pre, "Qthaw"] + M[pre, "Qspri"]; M[pre, "Qspri"] <- 0
        if (!is.null(w)) w$col[w$col == "Qspri" & w$xmax < ton[w$peak_day]] <- "Qthaw"
      }
      if (!is.null(w)) { w <- w[order(w$xmin), ]; w$start <- df$Date[w$xmin]; w$peak <- df$Date[w$peak_day]; w$end <- df$Date[w$xmax]; rownames(w) <- NULL; attr(events, "waves") <- w }
    }
    # порядок на суточном ряду: с t_on до конца гидрологического года Qthaw -> Qspri (order_rule)
    if (isTRUE(p$order_rule)) {
      ton <- t_on_year[acc$id]
      after <- which(!is.na(ton) & seq_len(n) >= ton & !is.na(M[, "Qthaw"]) & M[, "Qthaw"] != 0)
      M[after, "Qspri"] <- M[after, "Qspri"] + M[after, "Qthaw"]; M[after, "Qthaw"] <- 0
    }
    if (p$.rules == "v15") {                            # давно нет ни дождя, ни таяния — базис
      w <- .ssf_dry_share(snow, p); qm <- .ssf_year_mean(df$Q, acc); qm[!is.finite(qm)] <- 0; M <- .ssf_dry(M, df$Q, w, qm, p)
      events <- .ssf_dry_events(events, w, df$Q - M[, "Qbase"], p$wave_h * qm, p)
    }
  }
  out <- data.frame(Date = df$Date, Q = df$Q, Qbase = M[, "Qbase"], Quick = df$Q - M[, "Qbase"],
                    Qspri = M[, "Qspri"], Qrain = M[, "Qrain"], Qthaw = M[, "Qthaw"], Qunattr = M[, "Qunattr"])
  snow_tab <- if (is.null(ss)) NULL else {
    d <- df$Date; dd <- function(i) { i <- as.integer(i); i[!is.na(i) & i > n] <- NA_integer_; d[i] }
    data.frame(wy = acc$label, wy_start = d[acc$start], wy_end = d[acc$end], tstar = dd(ss$hmax_day),
               melt_start = dd(ss$start), snow_end = dd(ss$end), t_on = dd(t_on_year))
  }
  if (isTRUE(p$.all_genesis)) out$Qunattr <- NULL         # весь сток отнесён к четырём составляющим
  attr(out, "events") <- events; attr(out, "params") <- p; attr(out, "tau") <- tau; attr(out, "snow") <- snow_tab
  out
}
