# ============================================================
# Structural Equation Models: Explanation and Control Effects on
# Agency, Transparency, Trust, and Satisfaction
# NewsFlow Main Study (N=180, attention- and manipulation-check
# passed subsample)
# ============================================================
# Contains three models, each corresponding to a specific reported
# result in the manuscript:
#   1. MAIN MODEL      -> Section [sec:sem], Table [tab:app-sem-paths]
#   2. AGENCY ROBUSTNESS -> "Robustness check: Does Agency have a
#                            direct effect beyond Transparency?"
#                            paragraph, Table [tab:app-sem-agency-robustness]
#   3. CONTROL x WARM-UP MODERATION -> the contrXwarmup finding
#                            reported in the appendix
#
# WLSMV estimation throughout (lavaan). Explanation and Control are
# grand-mean centered on the achieved sample proportions rather
# than the theoretical 0.5 midpoint.

# ---- 0. PACKAGES ----
library(tidyverse)
library(lavaan)

OUTPUT_DIR <- "output/data/"  # matches where 01_data_preparation.R actually saves df_full.rds
dir.create(paste0(OUTPUT_DIR), showWarnings = FALSE, recursive = TRUE)

# ---- 1. LOAD + FILTER DATA ----
# Expects df_full.rds, produced by 01_data_preparation.R
df_full <- readRDS(paste0(OUTPUT_DIR, "df_full.rds"))

df_mplus <- df_full %>%
  filter(att_pass == TRUE, mc1_pass == TRUE)

cat(sprintf("Filtered sample (att_pass & mc1_pass): N = %d\n", nrow(df_mplus)))

# ---- 2. DERIVED VARIABLES — grand-mean centered on actual sample means ----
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

    contrXwarmup = contr_c * warmup_selected_z
  )

categorical_items <- c(
  "tr1","tr2","tr3","tr4","ss1","ss2","ss3","ss4",
  "t1","t2","t3","a1","a3","a4"
)

# ---- Helper: convergence check + fit reporting ----
report_sem <- function(fit, label) {
  cat(sprintf("\n--- %s ---\n", label))
  converged <- lavInspect(fit, "converged")
  cat(sprintf("Converged: %s | N used: %d\n",
              converged, lavInspect(fit, "ntotal")))

  pe <- parameterEstimates(fit, standardized = TRUE) %>% as_tibble()

  if (!converged) {
    cat("NOT CONVERGED.\n")
    return(invisible(list(fit = fit, pe = pe, converged = FALSE)))
  }

  fm <- fitMeasures(fit, c("chisq.scaled","df.scaled","pvalue.scaled",
                           "cfi.scaled","tli.scaled","rmsea.scaled","srmr"))
  cat("Fit indices:\n")
  print(round(fm, 3))
  invisible(list(fit = fit, pe = pe, fm = fm, converged = TRUE))
}

# ============================================================
# MODEL 1: MAIN MODEL (Section [sec:sem])
# ============================================================
model_main <- '
  trust  =~ tr1 + tr2 + tr3 + tr4
  sat    =~ ss1 + ss2 + ss3 + ss4
  transp =~ t1 + t2 + t3
  agency =~ a1 + a3 + a4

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

# H2a: Explanation -> Transparency, via Agency and in total
transp_ind_expl   := a_expl*b_agency
transp_total_expl := a_expl*b_agency + c_expl

# Trust has no direct paths, so its totals equal the indirect effects
total_trust_expl     := trust_ind_expl
total_trust_contr    := trust_ind_contr
total_trust_contXexp := trust_ind_contXexp
'


fit_main <- sem(model_main, data = df_mplus,
                ordered = categorical_items, std.lv = TRUE,
                estimator = "WLSMV")

r_main <- report_sem(fit_main, "Main Model")

if (r_main$converged) {
  cat("\n--- Structural paths ---\n")
  r_main$pe %>% filter(op == "~") %>%
    mutate(across(where(is.numeric), ~round(., 3))) %>%
    select(lhs, op, rhs, est, std.all, se, pvalue) %>% print(n = Inf)

  cat("\n--- Indirect effects ---\n")
  r_main$pe %>%
    filter(op == ":=", str_detect(lhs, "^(sat_ind|trust_ind)_")) %>%
    mutate(across(where(is.numeric), ~round(., 3)),
           sig = case_when(pvalue<.001~"***",pvalue<.01~"**",
                           pvalue<.05~"*",pvalue<.10~".",TRUE~"")) %>%
    select(lhs, est, std.all, se, pvalue, sig, ci.lower, ci.upper) %>% print(n = Inf)

  cat("\n--- Total effects on Satisfaction ---\n")
  r_main$pe %>%
    filter(op == ":=", str_starts(lhs, "total_sat_")) %>%
    mutate(across(where(is.numeric), ~round(., 3)),
           sig = case_when(pvalue<.001~"***",pvalue<.01~"**",
                           pvalue<.05~"*",pvalue<.10~".",TRUE~"")) %>%
    select(lhs, est, std.all, se, pvalue, sig, ci.lower, ci.upper) %>% print(n = Inf)

  cat("\n--- Transparency (via Agency) and Trust totals ---\n")
  r_main$pe %>%
    filter(op == ":=", str_detect(lhs, "^(transp_ind|transp_total|total_trust)_")) %>%
    mutate(across(where(is.numeric), ~round(., 3)),
           sig = case_when(pvalue<.001~"***",pvalue<.01~"**",
                           pvalue<.05~"*",pvalue<.10~".",TRUE~"")) %>%
    select(lhs, est, std.all, se, pvalue, sig, ci.lower, ci.upper) %>% print(n = Inf)

  cat("\n--- Factor loadings ---\n")
  r_main$pe %>% filter(op == "=~") %>%
    mutate(across(where(is.numeric), ~round(., 3))) %>%
    select(lhs, rhs, est, std.all, se, pvalue) %>% print(n = Inf)

  cat("\n--- Residual covariance: Trust and Satisfaction ---\n")
  r_main$pe %>%
    filter(op == "~~", lhs %in% c("trust", "sat"), rhs %in% c("trust", "sat"), lhs != rhs) %>%
    mutate(across(where(is.numeric), ~round(., 3))) %>%
    select(lhs, rhs, est, std.all, se, pvalue) %>% print(n = Inf)

  r2 <- lavInspect(fit_main, "rsquare")
  r2 <- r2[intersect(c("agency", "transp", "sat", "trust"), names(r2))]
  cat("\n--- R-squared (latent outcomes) ---\n")
  print(round(r2, 3))

  write_csv(tibble(measure = names(r_main$fm), value = as.numeric(r_main$fm)),
            paste0(OUTPUT_DIR, "main_model_fit.csv"))
  write_csv(tibble(variable = names(r2), r2 = as.numeric(r2)),
            paste0(OUTPUT_DIR, "main_model_rsquare.csv"))

  saveRDS(fit_main, paste0(OUTPUT_DIR, "fit_main_model.rds"))
  write_csv(r_main$pe, paste0(OUTPUT_DIR, "main_model_estimates.csv"))
}
# ============================================================
# MODEL 2: AGENCY ROBUSTNESS CHECK
# "Robustness check: Does Agency have a direct effect beyond
# Transparency?" paragraph; Table [tab:app-sem-agency-robustness]
# ============================================================
# Adds direct Agency -> Satisfaction and Agency -> Trust paths to
# the main model, testing whether Agency's influence is only
# partially routed through Transparency rather than fully mediated.
model_agency_direct <- '
  trust  =~ tr1 + tr2 + tr3 + tr4
  sat    =~ ss1 + ss2 + ss3 + ss4
  transp =~ t1 + t2 + t3
  agency =~ a1 + a3 + a4

  agency ~ a_expl*expl_c + a_contr*contr_c + a_int*contXexp + a_refresh*refresh_combined + a_contXref*contXref + a_explXref*explXref + a_warmup*warmup_selected_z

  transp ~ b_agency*agency + c_expl*expl_c + c_contr*contr_c + c_int*contXexp + c_refresh*refresh_combined + c_contXref*contXref + c_explXref*explXref + c_warmup*warmup_selected_z

  sat ~ d_transp*transp + g_agency*agency + e_expl*expl_c + e_contr*contr_c + e_int*contXexp + e_warmup*warmup_selected_z

  trust ~ f_transp*transp + h_agency*agency
'

fit_agency_direct <- sem(model_agency_direct, data = df_mplus,
                         ordered = categorical_items, std.lv = TRUE,
                         estimator = "WLSMV")

r_agency_direct <- report_sem(fit_agency_direct, "Agency Robustness Check (direct paths added)")

if (r_agency_direct$converged) {
  cat("\n--- Key test: direct Agency -> Satisfaction / Trust paths ---\n")
  r_agency_direct$pe %>%
    filter(op == "~", rhs == "agency", lhs %in% c("sat", "trust")) %>%
    mutate(across(where(is.numeric), ~round(., 3)),
           sig = case_when(pvalue<.001~"***",pvalue<.01~"**",
                           pvalue<.05~"*",pvalue<.10~".",TRUE~"")) %>%
    select(lhs, rhs, est, std.all, se, pvalue, sig) %>% print(n = Inf)

  saveRDS(fit_agency_direct, paste0(OUTPUT_DIR, "fit_agency_robustness.rds"))
  write_csv(r_agency_direct$pe, paste0(OUTPUT_DIR, "agency_robustness_estimates.csv"))
}

# Nested model comparison against the main model
if (r_main$converged && r_agency_direct$converged) {
  cat("\n--- Nested comparison: Main Model vs. Agency Robustness Check ---\n")
  print(lavTestLRT(fit_main, fit_agency_direct, method = "satorra.2000"))
}

# ============================================================
# MODEL 3: CONTROL x WARM-UP MODERATION (contrXwarmup)
# Appendix — exploratory finding, reported with a main-text pointer
# ============================================================
# Free model: contrXwarmup freely estimated on Agency, Transparency,
# and Satisfaction.
model_contrXwarmup <- '
  trust  =~ tr1 + tr2 + tr3 + tr4
  sat    =~ ss1 + ss2 + ss3 + ss4
  transp =~ t1 + t2 + t3
  agency =~ a1 + a3 + a4

  agency ~ a_expl*expl_c + a_contr*contr_c + a_int*contXexp + a_refresh*refresh_combined + a_contXref*contXref + a_explXref*explXref + a_warmup*warmup_selected_z + a_contrXwarmup*contrXwarmup

  transp ~ b_agency*agency + c_expl*expl_c + c_contr*contr_c + c_int*contXexp + c_refresh*refresh_combined + c_contXref*contXref + c_explXref*explXref + c_warmup*warmup_selected_z + c_contrXwarmup*contrXwarmup

  sat ~ d_transp*transp + e_expl*expl_c + e_contr*contr_c + e_int*contXexp + e_warmup*warmup_selected_z + e_contrXwarmup*contrXwarmup

  trust ~ f_transp*transp
'

fit_contrXwarmup <- sem(model_contrXwarmup, data = df_mplus,
                        ordered = categorical_items, std.lv = TRUE,
                        estimator = "WLSMV")

r_contrXwarmup <- report_sem(fit_contrXwarmup, "Control x Warm-up Moderation (free)")

if (r_contrXwarmup$converged) {
  cat("\n--- Control x Warm-up interaction (key test) ---\n")
  r_contrXwarmup$pe %>%
    filter(op == "~", rhs == "contrXwarmup") %>%
    mutate(across(where(is.numeric), ~round(., 3)),
           sig = case_when(pvalue<.001~"***",pvalue<.01~"**",
                           pvalue<.05~"*",pvalue<.10~".",TRUE~"")) %>%
    select(lhs, rhs, est, std.all, se, pvalue, sig) %>% print(n = Inf)

  saveRDS(fit_contrXwarmup, paste0(OUTPUT_DIR, "fit_contrXwarmup.rds"))
  write_csv(r_contrXwarmup$pe, paste0(OUTPUT_DIR, "contrXwarmup_estimates.csv"))
}

# Restricted model (contrXwarmup fixed to 0) for the formal nested LRT
model_contrXwarmup_restricted <- '
  trust  =~ tr1 + tr2 + tr3 + tr4
  sat    =~ ss1 + ss2 + ss3 + ss4
  transp =~ t1 + t2 + t3
  agency =~ a1 + a3 + a4

  agency ~ a_expl*expl_c + a_contr*contr_c + a_int*contXexp + a_refresh*refresh_combined + a_contXref*contXref + a_explXref*explXref + a_warmup*warmup_selected_z + a_contrXwarmup*contrXwarmup

  transp ~ b_agency*agency + c_expl*expl_c + c_contr*contr_c + c_int*contXexp + c_refresh*refresh_combined + c_contXref*contXref + c_explXref*explXref + c_warmup*warmup_selected_z + c_contrXwarmup*contrXwarmup

  sat ~ d_transp*transp + e_expl*expl_c + e_contr*contr_c + e_int*contXexp + e_warmup*warmup_selected_z + e_contrXwarmup*contrXwarmup

  trust ~ f_transp*transp

  a_contrXwarmup == 0
  c_contrXwarmup == 0
  e_contrXwarmup == 0
'

fit_contrXwarmup_restricted <- sem(model_contrXwarmup_restricted, data = df_mplus,
                                   ordered = categorical_items, std.lv = TRUE,
                                   estimator = "WLSMV")

report_sem(fit_contrXwarmup_restricted, "Control x Warm-up Moderation (restricted, contrXwarmup = 0)")

if (r_contrXwarmup$converged) {
  cat("\n--- Nested comparison: free vs. restricted (the reported finding) ---\n")
  print(lavTestLRT(fit_contrXwarmup_restricted, fit_contrXwarmup))
}

cat("\n\n=== Done ===\n")
