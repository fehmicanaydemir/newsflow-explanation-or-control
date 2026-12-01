suppressPackageStartupMessages({
  library(tidyverse)
  library(jsonlite)
  library(car)
  library(lavaan)
})

# ---------------------------------------------------------------------------
# 15. Time on task as a robustness check (not a change to the main SEM)
#   1. Does time differ by condition? Task time (descriptives, 2x2 ANOVA on log time, Kruskal-Wallis)
#      AND total reading time (same tests; decides whether reading time can be used at all).
#   2. Re-run the paper's SEM (M0_main, same as 04c) on engaged subsamples of N=180:
#        - slower half (task time above the median) and faster half, for comparison
#        - drop the fastest quartile
#        - reading-time threshold sweep: >= 30, >= 60, >= 90 s (no single cut-off to cherry-pick)
#   3. Does time moderate the paths?
#        (a) median-split interaction terms inside the single-group SEM (kept for comparison),
#        (b) a multi-group fast-vs-slow SEM with a formal chi-square difference test (unstable at ~90 per group),
#        (c) CONTINUOUS: z-scored log task time x explanation / control terms (preferred test),
#        (d) CONTINUOUS: z-scored log reading time x explanation / control terms (secondary;
#            interpret only if reading time does not differ by condition, see section 1).
#
# Caution built into the output: task time is affected by the conditions (post-treatment), so any
# split on it conditions on something the manipulation influences. Treat results as robustness checks.
# Mean split is not run; the script reports why (unequal groups) and uses the median.
# ---------------------------------------------------------------------------

RAW_FILE <- "raw_data/main_study_data.csv"
args <- commandArgs(trailingOnly = TRUE)
if (length(args) >= 1) RAW_FILE <- args[1]

OUTPUT_DIR <- "output/"
dir.create(paste0(OUTPUT_DIR, "tables"), showWarnings = FALSE, recursive = TRUE)

df <- readRDS(paste0(OUTPUT_DIR, "data/df_full.rds"))
round_df <- function(x) as_tibble(x) %>% mutate(across(where(is.numeric), ~ round(., 3)))
zs <- function(x) if (sd(x, na.rm = TRUE) > 0) as.numeric(scale(x)) else rep(0, length(x))

time_col <- intersect(c("task_time", "task_completion_seconds", "task_seconds"), names(df))[1]
if (is.na(time_col)) stop("No task-time column found in df_full.rds")
df$task_sec <- as.numeric(df[[time_col]])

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

# total article reading time from the raw log (for the threshold-based check) ----
df <- df %>% select(-any_of("read_total"))
if (file.exists(RAW_FILE)) {
  read_tab <- readLines(RAW_FILE, warn = FALSE) %>%
    str_split_fixed(",", 5) %>%
    as_tibble(.name_repair = "minimal") %>%
    setNames(c("ts", "sid", "cond", "event", "raw")) %>%
    filter(event == "article_read_time", sid %in% df$sid) %>%
    mutate(sec = map_dbl(raw, ~ num_first(parse_payload(.x), c("seconds", "duration", "read_time", "readTime", "time", "dwell")))) %>%
    group_by(sid) %>% summarise(read_total = sum(sec, na.rm = TRUE), .groups = "drop")
  df <- df %>% left_join(read_tab, by = "sid")
} else {
  cat("Raw log not found: the reading-time threshold check will be skipped.\n")
  df$read_total <- NA_real_
}

df <- df %>% mutate(
  expl_c = explanation - mean(explanation),
  contr_c = control_iv - mean(control_iv),
  log_task = log(task_sec)
)

d_full <- df
d_att  <- df %>% filter(att_pass %in% TRUE)
d180   <- df %>% filter(att_pass %in% TRUE, mc1_pass %in% TRUE)
cat(sprintf("Samples: Full N=%d, Attention_passed N=%d, analytic N=%d\n", nrow(d_full), nrow(d_att), nrow(d180)))

# ===========================================================================
# 1. Does time on task differ by condition?
# ===========================================================================
cat("\n\n==============================================================\n")
cat("1. Does time on task differ by condition?\n")
cat("==============================================================\n")

for (s in list(list("Full", d_full), list("Attention_passed", d_att), list("Analytic N=180", d180))) {
  d <- s[[2]]
  d$expl_c <- d$explanation - mean(d$explanation); d$contr_c <- d$control_iv - mean(d$control_iv)
  cat(sprintf("\n--- %s (N = %d) ---\n", s[[1]], nrow(d)))
  print(round_df(d %>% group_by(condition) %>%
    summarise(n = n(), mean_sec = mean(task_sec), median_sec = median(task_sec), sd_sec = sd(task_sec),
              q25 = quantile(task_sec, .25), q75 = quantile(task_sec, .75), .groups = "drop")), width = Inf)
  m <- lm(log_task ~ expl_c * contr_c, data = d)
  a <- as.data.frame(car::Anova(m, type = 2)) %>% rownames_to_column("Term")
  ss_res <- a$`Sum Sq`[a$Term == "Residuals"]
  a <- a %>% filter(Term != "Residuals") %>%
    mutate(partial_eta2 = `Sum Sq` / (`Sum Sq` + ss_res))
  cf <- summary(m)$coefficients
  eff <- tibble(Term = c("expl_c", "contr_c", "expl_c:contr_c"),
                b_log = cf[c("expl_c", "contr_c", "expl_c:contr_c"), "Estimate"],
                pct_difference = 100 * (exp(cf[c("expl_c", "contr_c", "expl_c:contr_c"), "Estimate"]) - 1))
  print(round_df(left_join(a %>% select(Term, F = `F value`, p = `Pr(>F)`, partial_eta2), eff, by = "Term")), width = Inf)
  cat(sprintf("Kruskal-Wallis across A to D: p = %.3f\n", kruskal.test(task_sec ~ condition, data = d)$p.value))
}
cat("\n(pct_difference: how much longer, in percent, the offered group took than the not-offered group,\n")
cat(" averaged over the other factor; effect-coded, so the interaction row is on the log scale.)\n")

# --- 1b. Does total READING time differ by condition? (decides whether it can be used as a moderator) ---
cat("\n--- 1b. Total article reading time by condition ---\n")
READ_P <- NA_real_
if (any(!is.na(df$read_total))) {
  for (s in list(list("Full", d_full), list("Analytic N=180", d180))) {
    d <- s[[2]]
    n_na <- sum(is.na(d$read_total))
    d <- d %>% filter(!is.na(read_total))
    d$expl_c <- d$explanation - mean(d$explanation); d$contr_c <- d$control_iv - mean(d$control_iv)
    d$log_read <- log1p(d$read_total)
    cat(sprintf("\n--- %s (N = %d with reading time; %d missing) ---\n", s[[1]], nrow(d), n_na))
    print(round_df(d %>% group_by(condition) %>%
      summarise(n = n(), mean_sec = mean(read_total), median_sec = median(read_total), sd_sec = sd(read_total),
                q25 = quantile(read_total, .25), q75 = quantile(read_total, .75), .groups = "drop")), width = Inf)
    m <- lm(log_read ~ expl_c * contr_c, data = d)
    a <- as.data.frame(car::Anova(m, type = 2)) %>% rownames_to_column("Term") %>% filter(Term != "Residuals")
    print(round_df(a %>% select(Term, F = `F value`, p = `Pr(>F)`)), width = Inf)
    kw_p <- kruskal.test(read_total ~ condition, data = d)$p.value
    cat(sprintf("Kruskal-Wallis across A to D: p = %.3f\n", kw_p))
    if (s[[1]] == "Analytic N=180") READ_P <- min(a$`Pr(>F)`, kw_p)
  }
  cat("\nIf any p above is below about .10, reading time depends on condition: it is post-treatment and\n")
  cat("should be described, not used to define 'engaged' users (see section 3d).\n")
} else cat("No reading-time data (raw log not found); section 1b skipped.\n")

# ===========================================================================
# 2. Engaged subsamples of N=180
# ===========================================================================
cat("\n\n==============================================================\n")
cat("2. The paper's SEM (M0_main) on engaged subsamples of N=180\n")
cat("==============================================================\n")

med_t <- median(d180$task_sec); q25_t <- quantile(d180$task_sec, .25); mean_t <- mean(d180$task_sec)
cat(sprintf("\nTask time in N=180: mean %.0f s, median %.0f s, 25th percentile %.0f s\n", mean_t, med_t, q25_t))
cat(sprintf("A mean split would put %d people (%.0f%%) above the mean and %d below, so the groups are unequal;\n",
            sum(d180$task_sec > mean_t), 100 * mean(d180$task_sec > mean_t), sum(d180$task_sec <= mean_t)))
cat("the median split below gives near-equal halves.\n")

subsets <- list(
  "N180 (all)" = d180,
  "Slower half (above median task time)" = d180 %>% filter(task_sec > med_t),
  "Faster half (at or below median)" = d180 %>% filter(task_sec <= med_t),
  "Drop fastest quartile" = d180 %>% filter(task_sec >= q25_t)
)
if (any(!is.na(d180$read_total))) {
  # threshold sweep: the question is whether estimates move smoothly, not whether one cut-off works
  for (thr in c(30, 60, 90)) {
    subsets[[sprintf("Reading time >= %d s", thr)]] <- d180 %>% filter(!is.na(read_total), read_total >= thr)
  }
}

cat("\n-- 2a. Who is in each subsample (counts by condition) and does inclusion depend on condition? --\n")
size_tab <- map_dfr(names(subsets), function(nm) {
  d <- subsets[[nm]]
  tibble(Subsample = nm, n = nrow(d),
         A = sum(d$condition == "A"), B = sum(d$condition == "B"), C = sum(d$condition == "C"), D = sum(d$condition == "D"))
})
print(size_tab, width = Inf)
for (nm in names(subsets)[-1]) {
  inc <- d180$sid %in% subsets[[nm]]$sid
  set.seed(1)
  p <- suppressWarnings(chisq.test(table(d180$condition, inc), simulate.p.value = TRUE, B = 20000)$p.value)
  cat(sprintf("Inclusion x condition, %-40s p = %.3f\n", nm, p))
}

categorical_items <- c("tr1","tr2","tr3","tr4","ss1","ss2","ss3","ss4","t1","t2","t3","a1","a3","a4")
measurement <- '
  trust  =~ tr1 + tr2 + tr3 + tr4
  sat    =~ ss1 + ss2 + ss3 + ss4
  transp =~ t1 + t2 + t3
  agency =~ a1 + a3 + a4
'
sat_trust <- '
  sat   ~ d_transp*transp + e_expl*expl_c + e_contr*contr_c + e_int*contXexp + e_warmup*warmup_selected_z
  trust ~ f_transp*transp
'
effects_direct <- '
  sat_ind_expl     := (a_expl*b_agency + c_expl) * d_transp
  sat_ind_contr    := (a_contr*b_agency + c_contr) * d_transp
  sat_ind_contXexp := (a_int*b_agency + c_int) * d_transp
  trust_ind_expl   := (a_expl*b_agency + c_expl) * f_transp
  trust_ind_contr  := (a_contr*b_agency + c_contr) * f_transp
  total_sat_expl     := sat_ind_expl + e_expl
  total_sat_contr    := sat_ind_contr + e_contr
  total_sat_contXexp := sat_ind_contXexp + e_int
'
M0 <- paste0(measurement, '
  agency ~ a_expl*expl_c + a_contr*contr_c + a_int*contXexp + a_refresh*refresh_combined + a_contXref*contXref + a_explXref*explXref + a_warmup*warmup_selected_z
  transp ~ b_agency*agency + c_expl*expl_c + c_contr*contr_c + c_int*contXexp + c_refresh*refresh_combined + c_contXref*contXref + c_explXref*explXref + c_warmup*warmup_selected_z
', sat_trust, effects_direct)

KEY <- c("agency ~ expl_c", "agency ~ contr_c", "agency ~ contXexp",
         "transp ~ agency", "transp ~ expl_c", "transp ~ contr_c", "transp ~ contXexp",
         "sat ~ transp", "sat ~ expl_c", "sat ~ contr_c", "sat ~ contXexp", "trust ~ transp",
         "sat_ind_expl", "sat_ind_contr", "trust_ind_expl", "trust_ind_contr",
         "total_sat_expl", "total_sat_contr")

prep <- function(d) {
  d %>% mutate(
    expl_c   = explanation - mean(explanation),
    contr_c  = control_iv - mean(control_iv),
    contXexp = expl_c * contr_c,
    refresh_raw      = n_refreshes + n_removals,
    refresh_combined = refresh_raw - mean(refresh_raw),
    contXref = contr_c * refresh_combined,
    explXref = expl_c * refresh_combined,
    warmup_selected_z = zs(warmup_n_selected)
  )
}

fit_sem <- function(d, model, ...) {
  tryCatch({
    fit <- suppressWarnings(sem(model, data = d, ordered = categorical_items, std.lv = TRUE, estimator = "WLSMV", ...))
    if (!lavInspect(fit, "converged")) { message("  not converged"); NULL } else fit
  }, error = function(e) { message("  lavaan error: ", conditionMessage(e)); NULL })
}

param_table <- function(fit) {
  parameterEstimates(fit, standardized = TRUE) %>% as_tibble() %>% filter(op %in% c("~", ":=")) %>%
    transmute(Param = if_else(op == "~", paste(lhs, "~", rhs), lhs), est, se, std = std.all, p = pvalue)
}

cat("\n-- 2b. Fits --\n")
long <- list()
for (nm in names(subsets)) {
  d <- prep(subsets[[nm]])
  cat(sprintf("Fitting %s (N = %d) ...\n", nm, nrow(d)))
  if (nrow(d) < 80) cat("  Warning: small sample, estimates will be unstable.\n")
  fit <- fit_sem(d, M0)
  if (is.null(fit)) { cat("  FAILED\n"); next }
  fm <- fitMeasures(fit, c("cfi.scaled", "tli.scaled", "rmsea.scaled", "srmr"))
  cat(sprintf("  CFI %.3f | TLI %.3f | RMSEA %.3f | SRMR %.3f\n", fm[1], fm[2], fm[3], fm[4]))
  long[[nm]] <- param_table(fit) %>% mutate(Subsample = nm, n = nrow(d))
}
long <- bind_rows(long)
write_csv(long, paste0(OUTPUT_DIR, "tables/time_engagement_sem_long.csv"))

cat("\n-- 2c. Key paths: estimate [standardized] (p) by subsample --\n")
wide <- long %>% filter(Param %in% KEY) %>%
  mutate(cell = sprintf("%.2f [%.2f] (%.3f)", est, std, p)) %>%
  select(Param, Subsample, cell) %>% pivot_wider(names_from = Subsample, values_from = cell) %>%
  mutate(Param = factor(Param, levels = KEY)) %>% arrange(Param)
print(wide, n = Inf, width = Inf)

cat("\n-- 2d. Does the pattern hold? Same sign and significance as the full N=180 model --\n")
ref <- long %>% filter(Subsample == "N180 (all)", Param %in% KEY) %>% select(Param, est_ref = est, p_ref = p)
pattern <- long %>% filter(Subsample != "N180 (all)", Param %in% KEY) %>% left_join(ref, by = "Param") %>%
  mutate(same_sign = sign(est) == sign(est_ref),
         sig = p < .05, sig_ref = p_ref < .05,
         status = case_when(!same_sign ~ "sign flips",
                            sig == sig_ref ~ "same",
                            sig & !sig_ref ~ "newly significant",
                            TRUE ~ "no longer significant")) %>%
  select(Subsample, Param, est_ref, est, p_ref, p, status)
print(round_df(pattern %>% filter(Param %in% c("agency ~ expl_c", "transp ~ agency", "transp ~ contr_c", "sat ~ transp",
                                               "trust ~ transp", "sat ~ expl_c", "sat_ind_expl", "trust_ind_expl"))),
      n = Inf, width = Inf)
cat("\nCount of key paths by status per subsample:\n")
print(pattern %>% count(Subsample, status) %>% pivot_wider(names_from = status, values_from = n, values_fill = 0), width = Inf)
write_csv(pattern, paste0(OUTPUT_DIR, "tables/time_engagement_pattern.csv"))

# ===========================================================================
# 3. Does time moderate the paths?
# ===========================================================================
cat("\n\n==============================================================\n")
cat("3. Does time on task moderate the paths? (N=180)\n")
cat("==============================================================\n")

d3 <- prep(d180) %>% mutate(
  time_hi = as.numeric(task_sec > med_t),
  time_hi_c = time_hi - mean(time_hi),
  tXe = time_hi_c * expl_c,
  tXc = time_hi_c * contr_c
)

M0_tmod <- paste0(measurement, '
  agency ~ a_expl*expl_c + a_contr*contr_c + a_int*contXexp + a_refresh*refresh_combined + a_contXref*contXref + a_explXref*explXref + a_warmup*warmup_selected_z + t_ag*time_hi_c + t_ag_e*tXe + t_ag_c*tXc
  transp ~ b_agency*agency + c_expl*expl_c + c_contr*contr_c + c_int*contXexp + c_refresh*refresh_combined + c_contXref*contXref + c_explXref*explXref + c_warmup*warmup_selected_z + t_tr*time_hi_c + t_tr_e*tXe + t_tr_c*tXc
', '
  sat   ~ d_transp*transp + e_expl*expl_c + e_contr*contr_c + e_int*contXexp + e_warmup*warmup_selected_z + t_sa*time_hi_c + t_sa_e*tXe + t_sa_c*tXc
  trust ~ f_transp*transp
', effects_direct)

cat("\n-- 3a. Single-group SEM with MEDIAN-SPLIT time main effect and interactions (slower half = 1; kept for comparison, see 3c for the continuous test) --\n")
fit_tmod <- fit_sem(d3, M0_tmod)
if (!is.null(fit_tmod)) {
  pt <- param_table(fit_tmod)
  newterms <- c("agency ~ time_hi_c", "agency ~ tXe", "agency ~ tXc",
                "transp ~ time_hi_c", "transp ~ tXe", "transp ~ tXc",
                "sat ~ time_hi_c", "sat ~ tXe", "sat ~ tXc")
  cat("New terms (tXe = time x explanation, tXc = time x control):\n")
  print(round_df(pt %>% filter(Param %in% newterms)), n = Inf, width = Inf)
  cat("\nKey paths with the time terms added vs the main model:\n")
  cmp <- pt %>% filter(Param %in% KEY) %>% select(Param, est_tmod = est, p_tmod = p) %>%
    left_join(ref, by = "Param") %>% mutate(Param = factor(Param, levels = KEY)) %>% arrange(Param)
  print(round_df(cmp), n = Inf, width = Inf)
  write_csv(pt, paste0(OUTPUT_DIR, "tables/time_moderation_sem.csv"))
} else cat("Moderation model did not run.\n")

cat("\n-- 3b. Multi-group SEM, slower vs faster half: formal test that the structural paths are equal --\n")
cat("(about 90 people per group, with ordered items: treat as exploratory and expect instability)\n")
regs_nolabel <- '
  agency ~ expl_c + contr_c + contXexp + refresh_combined + contXref + explXref + warmup_selected_z
  transp ~ agency + expl_c + contr_c + contXexp + refresh_combined + contXref + explXref + warmup_selected_z
  sat    ~ transp + expl_c + contr_c + contXexp + warmup_selected_z
  trust  ~ transp
'
M_mg <- paste0(measurement, regs_nolabel)
d3$time_group <- if_else(d3$time_hi == 1, "slower", "faster")
mg <- tryCatch({
  f_free <- suppressWarnings(sem(M_mg, data = d3, ordered = categorical_items, std.lv = TRUE, estimator = "WLSMV",
                                 group = "time_group", group.equal = "loadings"))
  f_eq <- suppressWarnings(sem(M_mg, data = d3, ordered = categorical_items, std.lv = TRUE, estimator = "WLSMV",
                               group = "time_group", group.equal = c("loadings", "regressions")))
  list(free = f_free, eq = f_eq)
}, error = function(e) { message("  multi-group error: ", conditionMessage(e)); NULL })
if (!is.null(mg) && lavInspect(mg$free, "converged") && lavInspect(mg$eq, "converged")) {
  lrt <- tryCatch(lavTestLRT(mg$free, mg$eq), error = function(e) NULL)
  if (!is.null(lrt)) {
    cat("Chi-square difference test, paths free vs paths equal across groups:\n")
    print(round_df(as.data.frame(lrt) %>% rownames_to_column("Model")), width = Inf)
    cat("p < .05 would mean the structural paths differ between slower and faster participants.\n")
  } else cat("Could not compute the difference test.\n")
  pe <- parameterEstimates(mg$free, standardized = TRUE) %>% as_tibble() %>% filter(op == "~") %>%
    transmute(Group = group, Param = paste(lhs, "~", rhs), est, p = pvalue)
  cat("\nPaths by group (group 1/2 order follows lavaan's group labels):\n")
  print(round_df(pe %>% filter(paste(Param) %in% c("agency ~ expl_c", "transp ~ agency", "transp ~ contr_c",
                                                   "sat ~ transp", "sat ~ expl_c", "trust ~ transp"))), n = Inf, width = Inf)
  cat("Group labels:", paste(lavInspect(mg$free, "group.label"), collapse = ", "), "\n")
} else cat("Multi-group models did not converge; rely on 3a.\n")

# ---------------------------------------------------------------------------
# 3c / 3d. CONTINUOUS moderation: z-scored log time x explanation / control, inside the single-group SEM
# ---------------------------------------------------------------------------
M0_cmod <- paste0(measurement, '
  agency ~ a_expl*expl_c + a_contr*contr_c + a_int*contXexp + a_refresh*refresh_combined + a_contXref*contXref + a_explXref*explXref + a_warmup*warmup_selected_z + t_ag*mod_c + t_ag_e*mXe + t_ag_c*mXc
  transp ~ b_agency*agency + c_expl*expl_c + c_contr*contr_c + c_int*contXexp + c_refresh*refresh_combined + c_contXref*contXref + c_explXref*explXref + c_warmup*warmup_selected_z + t_tr*mod_c + t_tr_e*mXe + t_tr_c*mXc
', '
  sat   ~ d_transp*transp + e_expl*expl_c + e_contr*contr_c + e_int*contXexp + e_warmup*warmup_selected_z + t_sa*mod_c + t_sa_e*mXe + t_sa_c*mXc
  trust ~ f_transp*transp
', effects_direct)

run_cont_mod <- function(d, var, title) {
  d <- d %>% mutate(mod_c = zs(.data[[var]]), mXe = mod_c * expl_c, mXc = mod_c * contr_c)
  cat(sprintf("\n-- %s (N = %d) --\n", title, nrow(d)))
  fit <- fit_sem(d, M0_cmod)
  if (is.null(fit)) { cat("Model did not run.\n"); return(invisible(NULL)) }
  pt <- param_table(fit)
  newterms <- c("agency ~ mod_c", "agency ~ mXe", "agency ~ mXc",
                "transp ~ mod_c", "transp ~ mXe", "transp ~ mXc",
                "sat ~ mod_c", "sat ~ mXe", "sat ~ mXc")
  cat("New terms (mod_c = z-scored log time, mXe = time x explanation, mXc = time x control):\n")
  print(round_df(pt %>% filter(Param %in% newterms)), n = Inf, width = Inf)
  cat("\nKey paths with the continuous time terms added vs the main model (est = path at average time):\n")
  cmp <- pt %>% filter(Param %in% KEY) %>% select(Param, est_cont = est, p_cont = p) %>%
    left_join(ref, by = "Param") %>% mutate(Param = factor(Param, levels = KEY)) %>% arrange(Param)
  print(round_df(cmp), n = Inf, width = Inf)
  invisible(pt %>% mutate(Moderator = title))
}

cat("\n\n==============================================================\n")
cat("3c. CONTINUOUS moderation by log task time (N=180) - preferred test\n")
cat("==============================================================\n")
cmod <- list()
cmod[["task"]] <- run_cont_mod(prep(d180) %>% mutate(log_task = log(task_sec)), "log_task", "3c. log task time")
cat("\nRead: mXe / mXc ps well above .05 mean the explanation and control paths do not change with time spent.\n")

cat("\n\n==============================================================\n")
cat("3d. CONTINUOUS moderation by log reading time (secondary)\n")
cat("==============================================================\n")
if (any(!is.na(d180$read_total))) {
  if (!is.na(READ_P) && READ_P < .10) {
    cat(sprintf("Caution: reading time differs by condition in N=180 (smallest p = %.3f in section 1b).\n", READ_P))
    cat("It is then post-treatment: report this model as descriptive, not as evidence about 'engaged' users.\n")
  }
  d3d <- prep(d180 %>% filter(!is.na(read_total))) %>% mutate(log_read = log1p(read_total))
  cmod[["read"]] <- run_cont_mod(d3d, "log_read", "3d. log reading time")
} else cat("No reading-time data; skipped.\n")

cmod <- bind_rows(cmod)
if (nrow(cmod) > 0) write_csv(cmod, paste0(OUTPUT_DIR, "tables/time_moderation_continuous_sem.csv"))

# ===========================================================================
# 4. Do RATINGS and BEHAVIOUR differ between longer and shorter time-on-task groups? (N=180)
#    Splits: (i) task time above vs below the median (about 4 min), (ii) reading time >= 60 s vs < 60 s.
#    4a ratings: group difference (Cohen's d, high minus low) and whether the explanation / control
#        effects on each rating differ by group (group x explanation, group x control).
#    4b behaviour: clicks, refreshes, explanation views (B/D), removals (C/D), plus % who used each feature.
#    Behaviour differences by time group are partly mechanical (more time, more actions); the substantive
#    question is whether RATINGS and the condition effects on them differ.
# ===========================================================================
cat("\n\n==============================================================\n")
cat("4. Ratings and behaviour by time group (N=180)\n")
cat("==============================================================\n")

rate_items <- list(Trust = c("tr1", "tr2", "tr3", "tr4"), Satisfaction = c("ss1", "ss2", "ss3", "ss4"),
                   Transparency = c("t1", "t2", "t3"), Agency = c("a1", "a3", "a4"))
d4 <- prep(d180)
if (all(unlist(rate_items) %in% names(d4))) {
  for (k in names(rate_items)) d4[[k]] <- rowMeans(sapply(d4[rate_items[[k]]], as.numeric), na.rm = TRUE)
  cat("(Ratings = item means on the original 1-7 scale, for readability; the SEM results above use the latent variables.)\n")

  splits4 <- list(
    "Task time above vs below the median (about 4 min)" = list(g = as.numeric(d4$task_sec > med_t), skip = "task_sec"),
    "Reading time >= 60 s vs < 60 s"                    = list(g = as.numeric(d4$read_total >= 60), skip = "read_total")
  )
  cohen_d <- function(x, g) {
    x1 <- x[g == 1]; x0 <- x[g == 0]
    sp <- sqrt(((length(x1) - 1) * var(x1) + (length(x0) - 1) * var(x0)) / (length(x1) + length(x0) - 2))
    (mean(x1) - mean(x0)) / sp
  }
  beh_defs <- list(
    list(label = "Article clicks",            col = "n_clicks",    conds = c("A", "B", "C", "D"), zero_fill = FALSE),
    list(label = "Feed refreshes",            col = "n_refreshes", conds = c("A", "B", "C", "D"), zero_fill = FALSE),
    list(label = "Explanation views (B/D)",   col = "n_exp_views", conds = c("B", "D"),           zero_fill = TRUE),
    list(label = "History removals (C/D)",    col = "n_removals",  conds = c("C", "D"),           zero_fill = TRUE),
    list(label = "Task time, s",              col = "task_sec",    conds = c("A", "B", "C", "D"), zero_fill = FALSE),
    list(label = "Total reading time, s",     col = "read_total",  conds = c("A", "B", "C", "D"), zero_fill = FALSE)
  )
  out_rat <- list(); out_beh <- list()

  for (sn in names(splits4)) {
    d <- d4 %>% mutate(grp = splits4[[sn]]$g) %>% filter(!is.na(grp)) %>% mutate(grp_c = grp - mean(grp))
    if (length(unique(d$grp)) < 2) { cat(sprintf("\n--- %s: only one group present, skipped ---\n", sn)); next }
    cat(sprintf("\n=== %s (higher-time group n = %d, lower-time group n = %d) ===\n", sn, sum(d$grp == 1), sum(d$grp == 0)))

    # 4a. ratings
    rat <- map_dfr(names(rate_items), function(k) {
      y <- d[[k]]
      m <- lm(y ~ expl_c * contr_c + grp_c * expl_c + grp_c * contr_c, data = d)
      cm <- summary(m)$coefficients
      pull_p <- function(a, b) {
        nm <- intersect(c(paste0(a, ":", b), paste0(b, ":", a)), rownames(cm))
        if (length(nm) == 0) NA_real_ else cm[nm[1], 4]
      }
      tibble(Rating = k, mean_lower_time = mean(y[d$grp == 0]), mean_higher_time = mean(y[d$grp == 1]),
             d_high_minus_low = cohen_d(y, d$grp), p_group = cm["grp_c", 4],
             p_group_x_explanation = pull_p("grp_c", "expl_c"), p_group_x_control = pull_p("grp_c", "contr_c"))
    })
    cat("\n-- 4a. Ratings: group difference and group x condition interactions (OLS, effect-coded conditions) --\n")
    print(round_df(rat), width = Inf)
    cat("p_group: do the two groups rate differently on average? p_group_x_*: does the explanation / control\n")
    cat("effect on that rating differ between the groups? (all well above .05 = no evidence it does)\n")
    out_rat[[sn]] <- rat %>% mutate(Split = sn)

    # 4b. behaviour
    beh <- map_dfr(beh_defs, function(b) {
      if (!(b$col %in% names(d)) || b$col == splits4[[sn]]$skip) return(NULL)
      dd <- d %>% filter(condition %in% b$conds)
      x <- as.numeric(dd[[b$col]])
      if (b$zero_fill) x[is.na(x)] <- 0
      g <- dd$grp
      ok <- !is.na(x)
      x <- x[ok]; g <- g[ok]
      if (sum(g == 0) < 2 || sum(g == 1) < 2) return(NULL)
      tibble(Behaviour = b$label, n_lower = sum(g == 0), n_higher = sum(g == 1),
             median_lower = median(x[g == 0]), median_higher = median(x[g == 1]),
             mean_lower = mean(x[g == 0]), mean_higher = mean(x[g == 1]),
             p_wilcoxon = suppressWarnings(wilcox.test(x ~ g)$p.value))
    })
    cat("\n-- 4b. Behaviour by group (each row only over the conditions where the behaviour is possible) --\n")
    print(round_df(beh), width = Inf)
    out_beh[[sn]] <- beh %>% mutate(Split = sn)

    prop_row <- function(label, dd, flag) {
      if (nrow(dd) < 4) return(NULL)
      t2 <- table(group = dd$grp, used = flag)
      if (!all(dim(t2) == c(2, 2))) return(NULL)
      tibble(Feature = label, pct_lower_time = 100 * mean(flag[dd$grp == 0]), pct_higher_time = 100 * mean(flag[dd$grp == 1]),
             p_fisher = fisher.test(t2)$p.value)
    }
    props <- bind_rows(
      if ("n_exp_views" %in% names(d)) {
        dd <- d %>% filter(condition %in% c("B", "D"))
        prop_row("% who opened an explanation (B/D)", dd, as.numeric(coalesce(as.numeric(dd$n_exp_views), 0) > 0))
      },
      if ("n_removals" %in% names(d)) {
        dd <- d %>% filter(condition %in% c("C", "D"))
        prop_row("% who removed a history item (C/D)", dd, as.numeric(coalesce(as.numeric(dd$n_removals), 0) > 0))
      }
    )
    if (nrow(props) > 0) { cat("\n-- Feature use by group --\n"); print(round_df(props), width = Inf) }
  }
  write_csv(bind_rows(out_rat), paste0(OUTPUT_DIR, "tables/time_group_ratings.csv"))
  write_csv(bind_rows(out_beh), paste0(OUTPUT_DIR, "tables/time_group_behaviour.csv"))
} else cat("Rating item columns not found in df_full.rds; section 4 skipped.\n")

cat("\n\n=== Done ===\n")
