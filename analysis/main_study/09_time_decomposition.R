suppressPackageStartupMessages({
  library(tidyverse)
  library(jsonlite)
  library(car)
  library(lavaan)
})

RAW_FILE <- "raw_data/main_study_data.csv"
args <- commandArgs(trailingOnly = TRUE)
if (length(args) >= 1) RAW_FILE <- args[1]

OUTPUT_DIR <- "output/"
dir.create(paste0(OUTPUT_DIR, "tables"), showWarnings = FALSE, recursive = TRUE)

df <- readRDS(paste0(OUTPUT_DIR, "data/df_full.rds"))
RATINGS <- intersect(c("Trust", "Satisfaction", "Transparency", "Agency", "Personalisation"), names(df))
time_col <- intersect(c("task_time", "task_completion_seconds", "task_seconds"), names(df))[1]
df$task_sec <- as.numeric(df[[time_col]])

round_df <- function(x) as_tibble(x) %>% mutate(across(where(is.numeric), ~ round(., 3)))
zs <- function(x) if (sd(x, na.rm = TRUE) > 0) as.numeric(scale(x)) else rep(0, length(x))

parse_payload <- function(x) {
  x <- as.character(x)
  x <- str_replace(x, '^"', '')
  x <- str_replace(x, '"$', '')
  x <- str_replace_all(x, '""', '"')
  tryCatch(jsonlite::fromJSON(x, simplifyVector = TRUE), error = function(e) list())
}

num_first <- function(p, keys) {
  for (k in keys) {
    v <- p[[k]]
    if (!is.null(v) && length(v) > 0 && !all(is.na(v))) return(suppressWarnings(as.numeric(v[1])))
  }
  NA_real_
}

EVENTS <- c("task_complete", "task_gate_reached", "task_gate_modal_closed",
            "article_read_time", "article_click", "survey_complete")

cat("Reading raw log...\n")
ev <- readLines(RAW_FILE, warn = FALSE) %>%
  str_split_fixed(",", 5) %>%
  as_tibble(.name_repair = "minimal") %>%
  setNames(c("ts", "sid", "cond", "event", "raw")) %>%
  filter(event %in% EVENTS, sid %in% df$sid) %>%
  mutate(tsn = as.POSIXct(ts, format = "%Y-%m-%dT%H:%M:%OS", tz = "UTC"),
         p = map(raw, parse_payload))

cat("\nPayload keys seen per event:\n")
for (e in EVENTS) {
  k <- ev %>% filter(event == e) %>% pull(p) %>% map(names) %>% unlist() %>% unique()
  cat(sprintf("  %-24s %s\n", e, paste(k, collapse = ", ")))
}

tc <- ev %>% filter(event == "task_complete") %>% group_by(sid) %>%
  summarise(ts_task_complete = max(tsn), .groups = "drop")

gate <- ev %>% filter(event == "task_gate_reached") %>% arrange(sid, tsn) %>% group_by(sid) %>%
  summarise(gate_sec = first(map_dbl(p, ~ num_first(.x, "seconds"))),
            gate_articles = first(map_dbl(p, ~ num_first(.x, "articles_read"))), .groups = "drop")

modal <- ev %>% filter(event == "task_gate_modal_closed") %>% arrange(sid, tsn) %>% group_by(sid) %>%
  summarise(modal_sec = first(map_dbl(p, ~ num_first(.x, "seconds_open"))), .groups = "drop")

rd <- ev %>% filter(event == "article_read_time") %>%
  mutate(sec = map_dbl(p, ~ num_first(.x, c("seconds", "duration", "read_time", "readTime", "time", "dwell")))) %>%
  group_by(sid) %>%
  summarise(read_total = sum(sec, na.rm = TRUE), n_reads = sum(!is.na(sec)), read_median = median(sec, na.rm = TRUE), .groups = "drop")

fc <- ev %>% filter(event == "article_click") %>% group_by(sid) %>%
  summarise(first_click_ts = min(tsn), .groups = "drop")

sv <- ev %>% filter(event == "survey_complete") %>% group_by(sid) %>%
  summarise(ts_survey = max(tsn), .groups = "drop")

df <- df %>%
  left_join(tc, by = "sid") %>% left_join(gate, by = "sid") %>% left_join(modal, by = "sid") %>%
  left_join(rd, by = "sid") %>% left_join(fc, by = "sid") %>% left_join(sv, by = "sid") %>%
  mutate(
    start_ts   = ts_task_complete - task_sec,
    ttfc       = as.numeric(difftime(first_click_ts, start_ts, units = "secs")),
    survey_sec = as.numeric(difftime(ts_survey, ts_task_complete, units = "secs")),
    extra_sec  = pmax(task_sec - gate_sec, 0),
    over_floor = pmax(gate_sec - 180, 0),
    read_share = pmin(pmax(read_total / task_sec, 0), 1),
    log_task   = log(task_sec),
    log_gate   = log(gate_sec),
    log_extra  = log1p(extra_sec),
    log_over   = log1p(over_floor),
    log_read   = log1p(read_total),
    log_ttfc   = log1p(pmax(ttfc, 0)),
    log_survey = log(pmax(survey_sec, 1)),
    expl_c  = explanation - mean(explanation),
    contr_c = control_iv - mean(control_iv)
  )

cat(sprintf("\nCoverage: gate %d | read time %d | first click %d | survey duration %d | of %d\n",
            sum(!is.na(df$gate_sec)), sum(!is.na(df$read_total)), sum(!is.na(df$ttfc)),
            sum(!is.na(df$survey_sec)), nrow(df)))

COMPS <- c("log_task", "log_gate", "log_extra", "log_over", "read_share", "log_read", "log_ttfc", "log_survey")
COMPS <- COMPS[map_lgl(COMPS, ~ sum(!is.na(df[[.x]])) > 30 && sd(df[[.x]], na.rm = TRUE) > 0)]

samples <- list(Full = df)
if (all(c("att_pass", "mc1_pass") %in% names(df))) {
  samples[["Attention_passed"]] <- df %>% filter(att_pass == TRUE)
  samples[["Attention_and_MC_passed"]] <- df %>% filter(att_pass == TRUE, mc1_pass == TRUE)
}

coef_get <- function(m, term) {
  s <- summary(m)$coefficients
  if (!term %in% rownames(s)) return(c(b = NA_real_, p = NA_real_))
  c(b = s[term, 1], p = s[term, 4])
}

for (sname in names(samples)) {
  d <- samples[[sname]]
  for (v in COMPS) d[[paste0(v, "_z")]] <- zs(d[[v]])

  cat("\n\n==============================================================\n")
  cat(sprintf("SAMPLE: %s (N = %d)\n", sname, nrow(d)))
  cat("==============================================================\n")

  cat("\n-- 1. Time components in seconds (distribution) --\n")
  vars <- intersect(c("task_sec", "gate_sec", "extra_sec", "over_floor", "read_total", "ttfc", "survey_sec"), names(d))
  dq <- map_dfr(vars, function(v) {
    x <- d[[v]]
    tibble(Variable = v, n = sum(!is.na(x)), mean = mean(x, na.rm = TRUE),
           q10 = quantile(x, .1, na.rm = TRUE), q25 = quantile(x, .25, na.rm = TRUE),
           median = median(x, na.rm = TRUE), q75 = quantile(x, .75, na.rm = TRUE),
           q90 = quantile(x, .9, na.rm = TRUE))
  })
  print(round_df(dq), n = Inf, width = Inf)
  cat(sprintf("Left within 15 s of the gate opening: %.1f%% | lingered more than 60 s: %.1f%% | needed more than 30 s beyond 3 min to meet the gate: %.1f%%\n",
              100 * mean(d$extra_sec <= 15, na.rm = TRUE), 100 * mean(d$extra_sec > 60, na.rm = TRUE),
              100 * mean(d$over_floor > 30, na.rm = TRUE)))

  cat("\n-- 2. Medians by condition --\n")
  bycond <- d %>% group_by(condition) %>%
    summarise(n = n(), task = median(task_sec, na.rm = TRUE), gate = median(gate_sec, na.rm = TRUE),
              extra = median(extra_sec, na.rm = TRUE), over_floor = median(over_floor, na.rm = TRUE),
              read_total = median(read_total, na.rm = TRUE), read_share = mean(read_share, na.rm = TRUE),
              ttfc = median(ttfc, na.rm = TRUE), survey = median(survey_sec, na.rm = TRUE), .groups = "drop")
  print(round_df(bycond), width = Inf)

  cat("\n-- 3. Do the conditions change time? (OLS on log scale, 2x2) --\n")
  tcond <- map_dfr(COMPS, function(v) {
    m <- lm(reformulate("expl_c * contr_c", v), data = d)
    map_dfr(c("expl_c", "contr_c", "expl_c:contr_c"), function(t) {
      cg <- coef_get(m, t)
      tibble(Component = v, Term = t, b = cg["b"], p = cg["p"])
    })
  })
  print(round_df(tcond), n = Inf)

  cat("\n-- 4. Time components vs ratings (Spearman, Holm across all) --\n")
  tcor <- map_dfr(COMPS, function(q) map_dfr(RATINGS, function(v) {
    ok <- complete.cases(d[[q]], d[[v]])
    sp <- suppressWarnings(cor.test(d[[q]][ok], d[[v]][ok], method = "spearman", exact = FALSE))
    tibble(Component = q, DV = v, n = sum(ok), rho = unname(sp$estimate), p = sp$p.value)
  }))
  tcor$p_holm <- p.adjust(tcor$p, "holm")
  print(round_df(tcor), n = Inf)

  cat("\n-- 5. Condition effects on ratings with each time component as covariate --\n")
  tadj <- map_dfr(COMPS, function(q) map_dfr(RATINGS, function(v) {
    dd <- d %>% filter(!is.na(.data[[paste0(q, "_z")]]), !is.na(.data[[v]]))
    m0 <- lm(reformulate("expl_c * contr_c", v), data = dd)
    m1 <- lm(reformulate(paste0("expl_c * contr_c + ", q, "_z"), v), data = dd)
    tibble(Component = q, DV = v, n = nobs(m1),
           b_comp = coef_get(m1, paste0(q, "_z"))["b"], p_comp = coef_get(m1, paste0(q, "_z"))["p"],
           expl_base = coef_get(m0, "expl_c")["b"], expl_adj = coef_get(m1, "expl_c")["b"], expl_p_adj = coef_get(m1, "expl_c")["p"],
           contr_base = coef_get(m0, "contr_c")["b"], contr_adj = coef_get(m1, "contr_c")["b"], contr_p_adj = coef_get(m1, "contr_c")["p"])
  }))
  print(round_df(tadj), n = Inf, width = Inf)

  cat("\n-- 6. Does time moderate the condition effects? (interaction terms, p < .10 shown) --\n")
  tmod <- map_dfr(COMPS, function(q) map_dfr(RATINGS, function(v) {
    dd <- d %>% filter(!is.na(.data[[paste0(q, "_z")]]), !is.na(.data[[v]]))
    m <- lm(reformulate(sprintf("expl_c * contr_c + %s_z + expl_c:%s_z + contr_c:%s_z", q, q, q), v), data = dd)
    bind_rows(
      tibble(Component = q, DV = v, Term = "expl x time", b = coef_get(m, paste0("expl_c:", q, "_z"))["b"], p = coef_get(m, paste0("expl_c:", q, "_z"))["p"]),
      tibble(Component = q, DV = v, Term = "contr x time", b = coef_get(m, paste0("contr_c:", q, "_z"))["b"], p = coef_get(m, paste0("contr_c:", q, "_z"))["p"]))
  }))
  print(round_df(tmod %>% filter(p < .10)), n = Inf)

  cat("\n-- 7. Ratings by tertile of lingering (extra time after the gate) and of time needed to meet the gate --\n")
  d2 <- d %>% filter(!is.na(extra_sec), !is.na(gate_sec)) %>%
    mutate(extra_t = cut(extra_sec, quantile(extra_sec, c(0, 1/3, 2/3, 1)), labels = c("Low", "Mid", "High"), include.lowest = TRUE),
           gate_t  = cut(gate_sec, unique(quantile(gate_sec, c(0, 1/3, 2/3, 1))), include.lowest = TRUE))
  print(round_df(d2 %>% group_by(extra_t) %>%
                   summarise(n = n(), med_extra = median(extra_sec), across(all_of(RATINGS), ~ mean(.x, na.rm = TRUE), .names = "M_{.col}"), .groups = "drop")), width = Inf)
  print(round_df(d2 %>% group_by(gate_t) %>%
                   summarise(n = n(), med_gate = median(gate_sec), across(all_of(RATINGS), ~ mean(.x, na.rm = TRUE), .names = "M_{.col}"), .groups = "drop")), width = Inf)

  cat("\n-- 8. Fast survey completers: effects with and without the fastest 10% --\n")
  thr <- quantile(d$survey_sec, .10, na.rm = TRUE)
  cat(sprintf("Fastest 10%% finished the survey in under %.0f s\n", thr))
  spd <- map_dfr(RATINGS, function(v) {
    a <- d %>% filter(!is.na(.data[[v]]))
    b <- a %>% filter(is.na(survey_sec) | survey_sec > thr)
    ma <- lm(reformulate("expl_c * contr_c", v), data = a)
    mb <- lm(reformulate("expl_c * contr_c", v), data = b)
    tibble(DV = v, n_all = nobs(ma), n_trim = nobs(mb),
           expl_all = coef_get(ma, "expl_c")["b"], p_all = coef_get(ma, "expl_c")["p"],
           expl_trim = coef_get(mb, "expl_c")["b"], p_trim = coef_get(mb, "expl_c")["p"],
           contr_all = coef_get(ma, "contr_c")["b"], pc_all = coef_get(ma, "contr_c")["p"],
           contr_trim = coef_get(mb, "contr_c")["b"], pc_trim = coef_get(mb, "contr_c")["p"])
  })
  print(round_df(spd), n = Inf, width = Inf)

  tag <- sname
  write_csv(dq,    paste0(OUTPUT_DIR, "tables/timedec_distribution__", tag, ".csv"))
  write_csv(bycond, paste0(OUTPUT_DIR, "tables/timedec_by_condition__", tag, ".csv"))
  write_csv(tcond, paste0(OUTPUT_DIR, "tables/timedec_condition_effects__", tag, ".csv"))
  write_csv(tcor,  paste0(OUTPUT_DIR, "tables/timedec_correlations__", tag, ".csv"))
  write_csv(tadj,  paste0(OUTPUT_DIR, "tables/timedec_adjusted_effects__", tag, ".csv"))
  write_csv(tmod,  paste0(OUTPUT_DIR, "tables/timedec_moderation__", tag, ".csv"))
  write_csv(spd,   paste0(OUTPUT_DIR, "tables/timedec_survey_speeders__", tag, ".csv"))
}

cat("\n\n==============================================================\n")
cat("9. SEM: main model vs main model + gate time and lingering time\n")
cat("==============================================================\n")

categorical_items <- c("tr1","tr2","tr3","tr4","ss1","ss2","ss3","ss4","t1","t2","t3","a1","a3","a4")
measurement <- '
  trust  =~ tr1 + tr2 + tr3 + tr4
  sat    =~ ss1 + ss2 + ss3 + ss4
  transp =~ t1 + t2 + t3
  agency =~ a1 + a3 + a4
'
mk_model <- function(extra_a = "", extra_c = "", extra_e = "", extra_f = "") {
  paste0(measurement, sprintf('
  agency ~ a_expl*expl_c + a_contr*contr_c + a_int*contXexp + a_refresh*refresh_combined + a_contXref*contXref + a_explXref*explXref + a_warmup*warmup_selected_z%s
  transp ~ b_agency*agency + c_expl*expl_c + c_contr*contr_c + c_int*contXexp + c_refresh*refresh_combined + c_contXref*contXref + c_explXref*explXref + c_warmup*warmup_selected_z%s
  sat    ~ d_transp*transp + e_expl*expl_c + e_contr*contr_c + e_int*contXexp + e_warmup*warmup_selected_z%s
  trust  ~ f_transp*transp%s

  sat_ind_expl     := (a_expl*b_agency + c_expl) * d_transp
  sat_ind_contr    := (a_contr*b_agency + c_contr) * d_transp
  trust_ind_expl   := (a_expl*b_agency + c_expl) * f_transp
  trust_ind_contr  := (a_contr*b_agency + c_contr) * f_transp
  total_sat_expl   := sat_ind_expl + e_expl
  total_sat_contr  := sat_ind_contr + e_contr
', extra_a, extra_c, extra_e, extra_f))
}
model_main <- mk_model()
model_time <- mk_model(" + a_g*gate_z + a_x*extra_z", " + c_g*gate_z + c_x*extra_z",
                       " + e_g*gate_z + e_x*extra_z", " + f_g*gate_z + f_x*extra_z")

sem_samples <- list(
  N180 = df %>% filter(att_pass %in% TRUE, mc1_pass %in% TRUE),
  N258 = df
)

for (s in names(sem_samples)) {
  d <- sem_samples[[s]] %>% filter(!is.na(gate_sec), !is.na(extra_sec)) %>%
    mutate(
      contXexp = (explanation - mean(explanation)) * (control_iv - mean(control_iv)),
      expl_c = explanation - mean(explanation), contr_c = control_iv - mean(control_iv),
      contXexp = expl_c * contr_c,
      refresh_combined = (n_refreshes + n_removals) - mean(n_refreshes + n_removals),
      contXref = contr_c * refresh_combined, explXref = expl_c * refresh_combined,
      warmup_selected_z = zs(warmup_n_selected),
      gate_z = zs(log_gate), extra_z = zs(log_extra))
  cat(sprintf("\n--- %s (N = %d) ---\n", s, nrow(d)))
  f0 <- tryCatch(sem(model_main, data = d, ordered = categorical_items, std.lv = TRUE, estimator = "WLSMV"), error = function(e) NULL)
  f1 <- tryCatch(sem(model_time, data = d, ordered = categorical_items, std.lv = TRUE, estimator = "WLSMV"), error = function(e) NULL)
  if (is.null(f0) || is.null(f1) || !lavInspect(f0, "converged") || !lavInspect(f1, "converged")) { cat("  NOT CONVERGED\n"); next }
  p0 <- parameterEstimates(f0, standardized = TRUE) %>% as_tibble()
  p1 <- parameterEstimates(f1, standardized = TRUE) %>% as_tibble()

  cat("\nTime-component paths:\n")
  print(round_df(p1 %>% filter(op == "~", rhs %in% c("gate_z", "extra_z")) %>%
                   transmute(lhs, rhs, est, std = std.all, se, p = pvalue)), n = Inf)

  key <- function(pe, tag) pe %>% filter(op %in% c("~", ":="), !(op == "~" & rhs %in% c("gate_z", "extra_z"))) %>%
    transmute(Param = if_else(op == "~", paste(lhs, "~", rhs), lhs), !!paste0("est_", tag) := est, !!paste0("p_", tag) := pvalue)
  cmp <- full_join(key(p0, "main"), key(p1, "time"), by = "Param") %>%
    mutate(diff = est_time - est_main, sig_changed = (p_main < .05) != (p_time < .05))
  cat("\nMain vs time-component model:\n")
  print(round_df(cmp), n = Inf, width = Inf)
  cat("\nParameters whose p < .05 status changed:\n")
  print(round_df(cmp %>% filter(sig_changed)), n = Inf, width = Inf)
  write_csv(cmp, paste0(OUTPUT_DIR, "tables/timedec_sem_comparison__", s, ".csv"))
}

cat("\n\n=== Done ===\n")
