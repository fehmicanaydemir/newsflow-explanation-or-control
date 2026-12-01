library(tidyverse)
library(lavaan)

OUTPUT_DIR <- "output/data/"

df_full <- readRDS(paste0(OUTPUT_DIR, "df_full.rds"))

time_col <- intersect(c("task_time", "task_completion_seconds", "task_seconds"), names(df_full))[1]
if (is.na(time_col)) stop("No task time column in df_full. Columns: ", paste(names(df_full), collapse = ", "))
df_full$task_time_sec <- as.numeric(df_full[[time_col]])

df_mplus <- df_full %>%
  filter(att_pass == TRUE, mc1_pass == TRUE)

cat(sprintf("Filtered sample (att_pass & mc1_pass): N = %d\n", nrow(df_mplus)))
cat(sprintf("Missing or non-positive task time: %d\n", sum(is.na(df_mplus$task_time_sec) | df_mplus$task_time_sec <= 0)))

df_mplus <- df_mplus %>%
  mutate(
    expl_c   = explanation - mean(explanation),
    contr_c  = control_iv  - mean(control_iv),
    contXexp = expl_c * contr_c,

    refresh_raw       = n_refreshes + n_removals,
    refresh_combined  = refresh_raw - mean(refresh_raw),
    contXref  = contr_c * refresh_combined,
    explXref  = expl_c  * refresh_combined,

    warmup_selected_z = if (sd(warmup_n_selected, na.rm = TRUE) > 0) {
      as.numeric(scale(warmup_n_selected))
    } else NA_real_,

    time_log = log(task_time_sec),
    time_z   = as.numeric(scale(time_log))
  )

cat("\nTask time (seconds), analysis sample:\n")
print(summary(df_mplus$task_time_sec))
cat("\nCorrelations of time_z with design and engagement variables:\n")
print(round(cor(df_mplus[, c("time_z", "expl_c", "contr_c", "refresh_combined", "warmup_selected_z")],
                use = "pairwise.complete.obs")["time_z", ], 3))

categorical_items <- c("tr1","tr2","tr3","tr4","ss1","ss2","ss3","ss4","t1","t2","t3","a1","a3","a4")

report_sem <- function(fit, label) {
  cat(sprintf("\n--- %s ---\n", label))
  converged <- lavInspect(fit, "converged")
  cat(sprintf("Converged: %s | N used: %d\n", converged, lavInspect(fit, "ntotal")))
  pe <- parameterEstimates(fit, standardized = TRUE) %>% as_tibble()
  if (!converged) {
    cat("NOT CONVERGED.\n")
    return(invisible(list(fit = fit, pe = pe, converged = FALSE)))
  }
  fm <- fitMeasures(fit, c("chisq.scaled","df.scaled","pvalue.scaled",
                           "cfi.scaled","tli.scaled","rmsea.scaled","srmr"))
  print(round(fm, 3))
  invisible(list(fit = fit, pe = pe, fm = fm, converged = TRUE))
}

measurement <- '
  trust  =~ tr1 + tr2 + tr3 + tr4
  sat    =~ ss1 + ss2 + ss3 + ss4
  transp =~ t1 + t2 + t3
  agency =~ a1 + a3 + a4
'

model_main <- paste0(measurement, '
  agency ~ a_expl*expl_c + a_contr*contr_c + a_int*contXexp + a_refresh*refresh_combined + a_contXref*contXref + a_explXref*explXref + a_warmup*warmup_selected_z

  transp ~ b_agency*agency + c_expl*expl_c + c_contr*contr_c + c_int*contXexp + c_refresh*refresh_combined + c_contXref*contXref + c_explXref*explXref + c_warmup*warmup_selected_z

  sat ~ d_transp*transp + e_expl*expl_c + e_contr*contr_c + e_int*contXexp + e_warmup*warmup_selected_z

  trust ~ f_transp*transp

  sat_ind_expl     := (a_expl*b_agency     + c_expl)     * d_transp
  sat_ind_contr    := (a_contr*b_agency    + c_contr)    * d_transp
  sat_ind_contXexp := (a_int*b_agency      + c_int)      * d_transp
  sat_ind_refresh  := (a_refresh*b_agency  + c_refresh)  * d_transp
  sat_ind_contXref := (a_contXref*b_agency + c_contXref) * d_transp
  sat_ind_explXref := (a_explXref*b_agency + c_explXref) * d_transp

  trust_ind_expl     := (a_expl*b_agency     + c_expl)     * f_transp
  trust_ind_contr    := (a_contr*b_agency    + c_contr)    * f_transp
  trust_ind_contXexp := (a_int*b_agency      + c_int)      * f_transp
  trust_ind_refresh  := (a_refresh*b_agency  + c_refresh)  * f_transp
  trust_ind_contXref := (a_contXref*b_agency + c_contXref) * f_transp
  trust_ind_explXref := (a_explXref*b_agency + c_explXref) * f_transp

  total_sat_expl     := sat_ind_expl     + e_expl
  total_sat_contr    := sat_ind_contr    + e_contr
  total_sat_contXexp := sat_ind_contXexp + e_int
')

model_time <- paste0(measurement, '
  agency ~ a_expl*expl_c + a_contr*contr_c + a_int*contXexp + a_refresh*refresh_combined + a_contXref*contXref + a_explXref*explXref + a_warmup*warmup_selected_z + a_time*time_z

  transp ~ b_agency*agency + c_expl*expl_c + c_contr*contr_c + c_int*contXexp + c_refresh*refresh_combined + c_contXref*contXref + c_explXref*explXref + c_warmup*warmup_selected_z + c_time*time_z

  sat ~ d_transp*transp + e_expl*expl_c + e_contr*contr_c + e_int*contXexp + e_warmup*warmup_selected_z + e_time*time_z

  trust ~ f_transp*transp + f_time*time_z

  sat_ind_expl     := (a_expl*b_agency     + c_expl)     * d_transp
  sat_ind_contr    := (a_contr*b_agency    + c_contr)    * d_transp
  sat_ind_contXexp := (a_int*b_agency      + c_int)      * d_transp
  sat_ind_refresh  := (a_refresh*b_agency  + c_refresh)  * d_transp
  sat_ind_contXref := (a_contXref*b_agency + c_contXref) * d_transp
  sat_ind_explXref := (a_explXref*b_agency + c_explXref) * d_transp
  sat_ind_time     := (a_time*b_agency     + c_time)     * d_transp

  trust_ind_expl     := (a_expl*b_agency     + c_expl)     * f_transp
  trust_ind_contr    := (a_contr*b_agency    + c_contr)    * f_transp
  trust_ind_contXexp := (a_int*b_agency      + c_int)      * f_transp
  trust_ind_refresh  := (a_refresh*b_agency  + c_refresh)  * f_transp
  trust_ind_contXref := (a_contXref*b_agency + c_contXref) * f_transp
  trust_ind_explXref := (a_explXref*b_agency + c_explXref) * f_transp
  trust_ind_time     := (a_time*b_agency     + c_time)     * f_transp

  total_sat_expl     := sat_ind_expl     + e_expl
  total_sat_contr    := sat_ind_contr    + e_contr
  total_sat_contXexp := sat_ind_contXexp + e_int
  total_sat_time     := sat_ind_time     + e_time
')

df_t <- df_mplus %>% filter(!is.na(time_z))

fit_main <- sem(model_main, data = df_t, ordered = categorical_items, std.lv = TRUE, estimator = "WLSMV")
r_main <- report_sem(fit_main, "Main model (same N as time-adjusted model)")

fit_time <- sem(model_time, data = df_t, ordered = categorical_items, std.lv = TRUE, estimator = "WLSMV")
r_time <- report_sem(fit_time, "Main model + log task time (time_z)")

if (r_main$converged && r_time$converged) {

  cat("\n--- Time-on-task paths ---\n")
  r_time$pe %>%
    filter(op == "~", rhs == "time_z") %>%
    mutate(across(where(is.numeric), ~round(., 3)),
           sig = case_when(pvalue<.001~"***",pvalue<.01~"**",pvalue<.05~"*",pvalue<.10~".",TRUE~"")) %>%
    select(lhs, rhs, est, std.all, se, pvalue, sig) %>% print(n = Inf)

  key <- function(pe, tag) {
    pe %>%
      filter(op %in% c("~", ":="), !(op == "~" & rhs == "time_z"), !str_detect(lhs, "_time$")) %>%
      transmute(Param = if_else(op == "~", paste(lhs, "~", rhs), lhs),
                !!paste0("est_", tag) := est,
                !!paste0("std_", tag) := std.all,
                !!paste0("p_", tag)   := pvalue)
  }

  comparison <- full_join(key(r_main$pe, "main"), key(r_time$pe, "time"), by = "Param") %>%
    mutate(diff_est = est_time - est_main,
           pct_change = 100 * diff_est / abs(est_main),
           sig_changed = (p_main < .05) != (p_time < .05))

  cat("\n--- Main vs time-adjusted: structural paths and indirect/total effects ---\n")
  comparison %>% mutate(across(where(is.numeric), ~round(., 3))) %>% print(n = Inf, width = Inf)

  cat("\nParameters whose p < .05 status changed after adjusting for time:\n")
  comparison %>% filter(sig_changed) %>% mutate(across(where(is.numeric), ~round(., 3))) %>% print(n = Inf, width = Inf)

  cat("\n--- Fit comparison ---\n")
  print(rbind(main = round(r_main$fm, 3), time_adjusted = round(r_time$fm, 3)))

  dir.create("output/tables", showWarnings = FALSE, recursive = TRUE)
  write_csv(comparison, "output/tables/sem_main_vs_time_adjusted.csv")
  write_csv(r_time$pe,  "output/tables/sem_time_adjusted_estimates.csv")
  saveRDS(fit_time, paste0(OUTPUT_DIR, "fit_main_model_time_adjusted.rds"))
}

cat("\n\n=== Done ===\n")
