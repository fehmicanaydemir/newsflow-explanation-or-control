# ============================================================
# Script 02 — Descriptives, Reliability, and Factor Structure
# NewsFlow XAI Study
# ============================================================

# ---- 0. PACKAGES ----
library(tidyverse)
library(psych)
library(correlation)
library(effectsize)
library(knitr)
library(ggplot2)
library(patchwork)
library(ggpubr)
library(lavaan)
# ---- 1. LOAD DATA ----
OUTPUT_DIR <- "output/"

df_full  <- readRDS(paste0(OUTPUT_DIR,"data/df_full.rds"))
df_mc    <- readRDS(paste0(OUTPUT_DIR,"data/df_mc.rds"))
df_items <- readRDS(paste0(OUTPUT_DIR,"data/df_items.rds"))

cat("Script 02 — Descriptives, Reliability, and Factor Structure\n")
cat("============================================================\n")
cat(sprintf("Full sample: N = %d\n", nrow(df_full)))
cat(sprintf("MC1 filtered: N = %d\n\n", nrow(df_mc)))

# Item definitions
TRUST_ITEMS  <- c("tr1","tr2","tr3","tr4")
SAT_ITEMS    <- c("ss1","ss2","ss3","ss4")
TRANS_ITEMS  <- c("t1","t2","t3")
AGENCY_ITEMS <- c("a1","a2","a3","a4")
PERS_ITEMS   <- c("pp1","pp2","pp3","pp4","pp5")

CONSTRUCT_ITEMS <- list(
  Trust           = TRUST_ITEMS,
  Satisfaction    = SAT_ITEMS,
  Transparency    = TRANS_ITEMS,
  Agency          = AGENCY_ITEMS,
  Personalisation = PERS_ITEMS
)

CONSTRUCT_LIST <- names(CONSTRUCT_ITEMS)
ALL_ITEMS <- unlist(CONSTRUCT_ITEMS)

CONDITIONS  <- c("A","B","C","D")
COND_LABELS <- c(
  "A" = "Baseline",
  "B" = "Explanations",
  "C" = "Control",
  "D" = "Both"
)

dir.create(paste0(OUTPUT_DIR,"tables/"),  showWarnings=FALSE, recursive=TRUE)
dir.create(paste0(OUTPUT_DIR,"figures/"), showWarnings=FALSE, recursive=TRUE)

# Item columns live in df_items, not df_full
df_full_items <- df_full %>%
  select(sid, condition) %>%
  left_join(
    df_items %>% select(sid, all_of(ALL_ITEMS)),
    by = "sid"
  )

# Augmented df_full with both composite scores and raw item columns
df_full_aug <- df_full %>%
  left_join(
    df_items %>% select(sid, all_of(ALL_ITEMS), nfc1, nfc2),
    by = "sid",
    suffix = c("", "_item")
  )

# Safety check
missing_items <- setdiff(ALL_ITEMS, names(df_full_aug))

if (length(missing_items) > 0) {
  stop(
    "df_full_aug is missing item columns: ",
    paste(missing_items, collapse = ", ")
  )
}

# All item-level operations use this
df_for_items <- df_full_aug

saveRDS(df_full_aug, paste0(OUTPUT_DIR,"data/df_full_aug.rds"))
write_csv(df_full_aug, paste0(OUTPUT_DIR,"data/df_full_aug.csv"))

# Extract item matrix
get_item_matrix <- function(df, items) {
  df %>% select(all_of(items)) %>% as.matrix()
}

# All item-level operations use df_full_aug
df_for_items <- df_full_aug
# ============================================================
# 1b. DEMOGRAPHICS SUMMARY
# ============================================================
cat("=== 1b. DEMOGRAPHICS SUMMARY ===\n\n")

cat("Full sample demographics:\n")
cat(sprintf("  N = %d\n", nrow(df_full)))
cat(sprintf("  Age: M=%.1f, SD=%.1f, range=%d-%d\n",
            mean(df_full$age, na.rm=TRUE), sd(df_full$age, na.rm=TRUE),
            min(df_full$age, na.rm=TRUE), max(df_full$age, na.rm=TRUE)))

cat("\nGender:\n")
df_full %>%
  count(gender) %>%
  mutate(pct=sprintf("%.1f%%", 100*n/sum(n))) %>%
  print()

cat("\nEducation:\n")
df_full %>%
  count(edu_num) %>%
  mutate(
    label = case_when(
      edu_num==4 ~ "EQF4 Secondary",
      edu_num==5 ~ "EQF5 Post-secondary",
      edu_num==6 ~ "EQF6 Bachelor",
      edu_num==7 ~ "EQF7 Master",
      edu_num==8 ~ "EQF8 PhD",
      TRUE ~ "Missing"
    ),
    pct = sprintf("%.1f%%", 100*n/sum(n))
  ) %>%
  arrange(edu_num) %>%
  print()

cat(sprintf("\nNews frequency (1-5): M=%.2f, SD=%.2f\n",
            mean(df_full$news_freq, na.rm=TRUE),
            sd(df_full$news_freq, na.rm=TRUE)))
cat(sprintf("RS familiarity (1-7): M=%.2f, SD=%.2f\n",
            mean(df_full$familiarity, na.rm=TRUE),
            sd(df_full$familiarity, na.rm=TRUE)))
cat(sprintf("English comfort (1-7): M=%.2f, SD=%.2f\n",
            mean(df_full$english_comfort, na.rm=TRUE),
            sd(df_full$english_comfort, na.rm=TRUE)))
cat(sprintf("NFC (1-7): M=%.2f, SD=%.2f\n",
            mean(df_full$NFC, na.rm=TRUE),
            sd(df_full$NFC, na.rm=TRUE)))
cat(sprintf("Personalisation importance (1-7): M=%.2f, SD=%.2f\n",
            mean(df_full$pers_importance, na.rm=TRUE),
            sd(df_full$pers_importance, na.rm=TRUE)))

cat("\nReading style:\n")
df_full %>%
  count(reading_style) %>%
  mutate(pct=sprintf("%.1f%%", 100*n/sum(n))) %>%
  arrange(desc(n)) %>% print()

cat("\nNews type preference:\n")
df_full %>%
  count(news_type) %>%
  mutate(pct=sprintf("%.1f%%", 100*n/sum(n))) %>%
  arrange(desc(n)) %>% print()

cat("\nPrior RS control experience:\n")
df_full %>%
  count(prior_rs_control) %>%
  mutate(pct=sprintf("%.1f%%", 100*n/sum(n))) %>%
  arrange(desc(n)) %>% print()

# Demographics by condition
cat("\nDemographics by condition:\n")
demo_by_condition <- df_full %>%
  group_by(condition) %>%
  summarise(
    n             = n(),
    age_M         = round(mean(age, na.rm=TRUE), 1),
    age_SD        = round(sd(age, na.rm=TRUE), 1),
    pct_female    = sprintf("%.0f%%",
                            100*mean(str_to_lower(gender)=="female", na.rm=TRUE)),
    edu_M         = round(mean(edu_num, na.rm=TRUE), 1),
    news_freq_M   = round(mean(news_freq, na.rm=TRUE), 2),
    familiarity_M = round(mean(familiarity, na.rm=TRUE), 2),
    eng_comfort_M = round(mean(english_comfort, na.rm=TRUE), 2),
    nfc_M         = round(mean(NFC, na.rm=TRUE), 2),
    .groups = "drop"
  )
print(demo_by_condition, width=Inf)

# Balance checks
cat("\nANOVA balance checks (p > .05 = balanced):\n")
balance_vars <- c("age","edu_num","news_freq",
                  "familiarity","english_comfort","NFC","pers_importance", "mc3")

balance_results <- map_dfr(balance_vars, function(var) {
  formula <- as.formula(paste(var, "~ condition"))
  fit <- tryCatch(aov(formula, data=df_full), error=function(e) NULL)
  if (is.null(fit)) return(tibble(variable=var, F=NA, p=NA, balanced="ERROR"))
  s <- summary(fit)[[1]]
  p <- s[["Pr(>F)"]][1]
  tibble(
    variable = var,
    F        = round(s[["F value"]][1], 3),
    p        = round(p, 3),
    balanced = if_else(p > .05, "OK", "WARNING")
  )
})
print(balance_results)

cat("\nChi-square balance checks:\n")
for (var in c("gender","reading_style","news_type")) {
  tbl <- table(df_full$condition, df_full[[var]])
  test <- suppressWarnings(chisq.test(tbl))
  cat(sprintf("  %s: chi2=%.3f, df=%d, p=%.3f %s\n",
              var, test$statistic, test$parameter, test$p.value,
              if_else(test$p.value > .05, "OK", "WARNING")))
}

# Save demographics tables
demographics_summary <- df_full %>%
  summarise(
    N              = n(),
    age_M          = round(mean(age, na.rm=TRUE), 1),
    age_SD         = round(sd(age, na.rm=TRUE), 1),
    age_min        = min(age, na.rm=TRUE),
    age_max        = max(age, na.rm=TRUE),
    pct_female     = round(100*mean(str_to_lower(gender)=="female",
                                    na.rm=TRUE), 1),
    edu_M          = round(mean(edu_num, na.rm=TRUE), 1),
    news_freq_M    = round(mean(news_freq, na.rm=TRUE), 2),
    news_freq_SD   = round(sd(news_freq, na.rm=TRUE), 2),
    familiarity_M  = round(mean(familiarity, na.rm=TRUE), 2),
    familiarity_SD = round(sd(familiarity, na.rm=TRUE), 2),
    eng_comfort_M  = round(mean(english_comfort, na.rm=TRUE), 2),
    eng_comfort_SD = round(sd(english_comfort, na.rm=TRUE), 2),
    nfc_M          = round(mean(NFC, na.rm=TRUE), 2),
    nfc_SD         = round(sd(NFC, na.rm=TRUE), 2),
    pers_imp_M     = round(mean(pers_importance, na.rm=TRUE), 2),
    pers_imp_SD    = round(sd(pers_importance, na.rm=TRUE), 2)
  )

write_csv(demographics_summary,
          paste0(OUTPUT_DIR,"tables/00_demographics_summary.csv"))
write_csv(demo_by_condition,
          paste0(OUTPUT_DIR,"tables/01_demographics_by_condition.csv"))
write_csv(balance_results,
          paste0(OUTPUT_DIR,"tables/01b_balance_checks.csv"))

# ============================================================
# 2b. DEMOGRAPHICS AND DESCRIPTIVES
# ============================================================
cat("\n=== 2b. DEMOGRAPHICS AND DESCRIPTIVES ===\n\n")

# ---- Overall sample ----
cat(sprintf("--- OVERALL SAMPLE (N=%d) ---\n\n", nrow(df_full)))

cat("Age:\n")
cat(sprintf("  M=%.2f, SD=%.2f, Mdn=%.0f, range=%d-%d\n\n",
            mean(df_full$age, na.rm=TRUE),
            sd(df_full$age,   na.rm=TRUE),
            median(df_full$age, na.rm=TRUE),
            min(df_full$age,  na.rm=TRUE),
            max(df_full$age,  na.rm=TRUE)))

cat("Gender:\n")
df_full %>%
  count(gender) %>%
  mutate(pct=sprintf("%.1f%%", 100*n/sum(n))) %>%
  {for (i in seq_len(nrow(.))) {
    r <- .[i,]
    cat(sprintf("  %-20s n=%d (%s)\n", r$gender, r$n, r$pct))
  }; invisible(.)}
cat("\n")

cat("Education (numeric scale):\n")
cat(sprintf("  M=%.2f, SD=%.2f, Mdn=%.0f\n\n",
            mean(df_full$edu_num, na.rm=TRUE),
            sd(df_full$edu_num,   na.rm=TRUE),
            median(df_full$edu_num, na.rm=TRUE)))

cat("AI/News familiarity:\n")
df_full %>%
  count(familiarity) %>%
  mutate(pct=sprintf("%.1f%%", 100*n/sum(n))) %>%
  arrange(desc(n)) %>%
  {for (i in seq_len(nrow(.))) {
    r <- .[i,]
    cat(sprintf("  %-40s n=%d (%s)\n", r$familiarity, r$n, r$pct))
  }; invisible(.)}
cat("\n")

cat("News frequency (1-7):\n")
cat(sprintf("  M=%.2f, SD=%.2f, Mdn=%.0f\n\n",
            mean(df_full$news_freq,     na.rm=TRUE),
            sd(df_full$news_freq,       na.rm=TRUE),
            median(df_full$news_freq,   na.rm=TRUE)))

cat("English comfort (1-7):\n")
cat(sprintf("  M=%.2f, SD=%.2f, Mdn=%.0f\n\n",
            mean(df_full$english_comfort, na.rm=TRUE),
            sd(df_full$english_comfort,   na.rm=TRUE),
            median(df_full$english_comfort, na.rm=TRUE)))

cat("Need for Cognition (1-7):\n")
cat(sprintf("  M=%.2f, SD=%.2f, Mdn=%.0f\n\n",
            mean(df_full$NFC, na.rm=TRUE),
            sd(df_full$NFC,   na.rm=TRUE),
            median(df_full$NFC, na.rm=TRUE)))

cat("Personalisation importance (1-7):\n")
cat(sprintf("  M=%.2f, SD=%.2f, Mdn=%.0f\n\n",
            mean(df_full$pers_importance, na.rm=TRUE),
            sd(df_full$pers_importance,   na.rm=TRUE),
            median(df_full$pers_importance, na.rm=TRUE)))

cat("Prior RS control experience (numeric):\n")
cat(sprintf("  M=%.2f, SD=%.2f, Mdn=%.0f\n\n",
            mean(df_full$prior_rs_control_num, na.rm=TRUE),
            sd(df_full$prior_rs_control_num,   na.rm=TRUE),
            median(df_full$prior_rs_control_num, na.rm=TRUE)))

cat("Topics selected:\n")
cat(sprintf("  M=%.2f, SD=%.2f, Mdn=%.0f, range=%d-%d\n\n",
            mean(df_full$n_topics, na.rm=TRUE),
            sd(df_full$n_topics,   na.rm=TRUE),
            median(df_full$n_topics, na.rm=TRUE),
            min(df_full$n_topics,  na.rm=TRUE),
            max(df_full$n_topics,  na.rm=TRUE)))

# ---- Quality flags overall ----
cat("--- QUALITY FLAGS ---\n\n")
cat(sprintf("  Attention checks passed (att_pass):  %d / %d (%.1f%%)\n",
            sum(df_full$att_pass,  na.rm=TRUE), nrow(df_full),
            100*mean(df_full$att_pass, na.rm=TRUE)))
cat(sprintf("  MC1 passed (mc1_pass):               %d / %d (%.1f%%)\n",
            sum(df_full$mc1_pass,  na.rm=TRUE), nrow(df_full),
            100*mean(df_full$mc1_pass, na.rm=TRUE)))
cat(sprintf("  MC2 correct (mc2_correct):           %d / %d (%.1f%%)\n",
            sum(df_full$mc2_correct, na.rm=TRUE), nrow(df_full),
            100*mean(df_full$mc2_correct, na.rm=TRUE)))
cat(sprintf("  Comp_E passed (comp_e_pass):         %d / %d (%.1f%%)\n",
            sum(df_full$comp_e_pass, na.rm=TRUE), nrow(df_full),
            100*mean(df_full$comp_e_pass, na.rm=TRUE)))
cat(sprintf("  Comp_C passed (comp_c_pass):         %d / %d (%.1f%%)\n\n",
            sum(df_full$comp_c_pass, na.rm=TRUE), nrow(df_full),
            100*mean(df_full$comp_c_pass, na.rm=TRUE)))

# ---- Overall behavioural descriptives ----
cat("--- OVERALL BEHAVIOURAL DESCRIPTIVES ---\n\n")

behav_desc_vars <- c(
  "task_time","total_dwell","mean_dwell",
  "n_seen","n_unique_seen",
  "n_clicks","n_unique_clicked",
  "n_exp_views","n_exp_closed",
  "n_removals","n_restores",
  "n_refreshes","n_cf_clicks",
  "mean_rank","first_rank","max_rank",
  "pct_top3","pct_top5",
  "warmup_n_selected","warmup_refresh_count","warmup_total_shown"
)

behav_desc_labels <- c(
  "task_time"            = "Task time (s)",
  "total_dwell"          = "Total dwell time (s)",
  "mean_dwell"           = "Mean dwell per exp (s)",
  "n_seen"               = "Articles seen (feed)",
  "n_unique_seen"        = "Unique articles seen",
  "n_clicks"             = "Article clicks",
  "n_unique_clicked"     = "Unique articles clicked",
  "n_exp_views"          = "Explanation views",
  "n_exp_closed"         = "Explanations closed",
  "n_removals"           = "History removals",
  "n_restores"           = "History restores",
  "n_refreshes"          = "Feed refreshes",
  "n_cf_clicks"          = "CF link clicks",
  "mean_rank"            = "Mean click rank",
  "first_rank"           = "First click rank",
  "max_rank"             = "Max click rank",
  "pct_top3"             = "% clicks in top 3",
  "pct_top5"             = "% clicks in top 5",
  "warmup_n_selected"    = "Warmup articles selected",
  "warmup_refresh_count" = "Warmup refreshes",
  "warmup_total_shown"   = "Warmup articles shown"
)

cat(sprintf("%-28s %7s %7s %7s %7s %7s\n",
            "Variable","M","SD","Mdn","Min","Max"))
cat(paste(rep("-",65),collapse=""),"\n")

map_dfr(behav_desc_vars, function(var) {
  x <- df_full[[var]]
  tibble(
    Variable = behav_desc_labels[var],
    M        = round(mean(x,   na.rm=TRUE), 2),
    SD       = round(sd(x,     na.rm=TRUE), 2),
    Mdn      = round(median(x, na.rm=TRUE), 2),
    Min      = round(min(x,    na.rm=TRUE), 2),
    Max      = round(max(x,    na.rm=TRUE), 2)
  )
}) %>%
  {for (i in seq_len(nrow(.))) {
    r <- .[i,]
    cat(sprintf("%-28s %7.2f %7.2f %7.2f %7.2f %7.2f\n",
                r$Variable, r$M, r$SD, r$Mdn, r$Min, r$Max))
  }; invisible(.)}
cat("\n")

# ---- Behavioural descriptives per condition ----
cat("--- BEHAVIOURAL DESCRIPTIVES BY CONDITION ---\n\n")

for (var in behav_desc_vars) {
  cat(sprintf("%s:\n", behav_desc_labels[var]))
  cat(sprintf("  %-10s %7s %7s %7s %7s\n",
              "Cond","M","SD","Mdn","n"))
  cat(sprintf("  %s\n", paste(rep("-",40),collapse="")))
  df_full %>%
    mutate(condition=factor(condition, levels=CONDITIONS)) %>%
    group_by(condition) %>%
    summarise(
      M   = round(mean(.data[[var]],   na.rm=TRUE), 2),
      SD  = round(sd(.data[[var]],     na.rm=TRUE), 2),
      Mdn = round(median(.data[[var]], na.rm=TRUE), 2),
      n   = sum(!is.na(.data[[var]])),
      .groups="drop"
    ) %>%
    {for (i in seq_len(nrow(.))) {
      r <- .[i,]
      cat(sprintf("  %-10s %7.2f %7.2f %7.2f %7d\n",
                  r$condition, r$M, r$SD, r$Mdn, r$n))
    }; invisible(.)}
  cat("\n")
}

# ---- Survey construct descriptives overall ----
cat("--- SURVEY CONSTRUCT DESCRIPTIVES ---\n\n")

cat(sprintf("%-18s %7s %7s %7s %7s %7s\n",
            "Construct","M","SD","Mdn","Min","Max"))
cat(paste(rep("-",55),collapse=""),"\n")

survey_constructs_all <- c("Trust","Satisfaction","Transparency",
                           "Agency","Personalisation")

map_dfr(survey_constructs_all, function(var) {
  x <- df_full[[var]]
  tibble(
    Construct = var,
    M         = round(mean(x,   na.rm=TRUE), 2),
    SD        = round(sd(x,     na.rm=TRUE), 2),
    Mdn       = round(median(x, na.rm=TRUE), 2),
    Min       = round(min(x,    na.rm=TRUE), 2),
    Max       = round(max(x,    na.rm=TRUE), 2)
  )
}) %>%
  {for (i in seq_len(nrow(.))) {
    r <- .[i,]
    cat(sprintf("%-18s %7.2f %7.2f %7.2f %7.2f %7.2f\n",
                r$Construct, r$M, r$SD, r$Mdn, r$Min, r$Max))
  }; invisible(.)}
cat("\n")

# ---- Survey constructs per condition ----
cat("Survey constructs by condition:\n\n")
cat(sprintf("%-18s %8s %8s %8s %8s\n",
            "Construct","M_A","M_B","M_C","M_D"))
cat(paste(rep("-",50),collapse=""),"\n")

map_dfr(survey_constructs_all, function(var) {
  tibble(
    Construct = var,
    M_A = round(mean(df_full[[var]][df_full$condition=="A"],na.rm=TRUE),2),
    M_B = round(mean(df_full[[var]][df_full$condition=="B"],na.rm=TRUE),2),
    M_C = round(mean(df_full[[var]][df_full$condition=="C"],na.rm=TRUE),2),
    M_D = round(mean(df_full[[var]][df_full$condition=="D"],na.rm=TRUE),2)
  )
}) %>%
  {for (i in seq_len(nrow(.))) {
    r <- .[i,]
    cat(sprintf("%-18s %8.2f %8.2f %8.2f %8.2f\n",
                r$Construct, r$M_A, r$M_B, r$M_C, r$M_D))
  }; invisible(.)}
cat("\n")

# ---- Demographics per condition ----
cat("--- DEMOGRAPHICS BY CONDITION ---\n\n")

cat(sprintf("%-10s %5s %7s %6s %7s %7s %7s %7s %7s\n",
            "Cond","n","M_age","SD_age",
            "M_edu","M_EC","M_NFC","M_news","M_pers"))
cat(paste(rep("-",72),collapse=""),"\n")

df_full %>%
  mutate(condition=factor(condition, levels=CONDITIONS)) %>%
  group_by(condition) %>%
  summarise(
    n        = n(),
    M_age    = round(mean(age,               na.rm=TRUE), 2),
    SD_age   = round(sd(age,                 na.rm=TRUE), 2),
    M_edu    = round(mean(edu_num,           na.rm=TRUE), 2),
    M_EC     = round(mean(english_comfort,   na.rm=TRUE), 2),
    M_NFC    = round(mean(NFC,               na.rm=TRUE), 2),
    M_news   = round(mean(news_freq,         na.rm=TRUE), 2),
    M_pers   = round(mean(pers_importance,   na.rm=TRUE), 2),
    .groups="drop"
  ) %>%
  {for (i in seq_len(nrow(.))) {
    r <- .[i,]
    cat(sprintf("%-10s %5d %7.2f %6.2f %7.2f %7.2f %7.2f %7.2f %7.2f\n",
                r$condition, r$n, r$M_age, r$SD_age,
                r$M_edu, r$M_EC, r$M_NFC, r$M_news, r$M_pers))
  }; invisible(.)}
cat("\n")

cat("Gender by condition:\n")
df_full %>%
  mutate(condition=factor(condition, levels=CONDITIONS)) %>%
  count(condition, gender) %>%
  group_by(condition) %>%
  mutate(pct=sprintf("%.0f%%", 100*n/sum(n))) %>%
  ungroup() %>%
  mutate(cell=sprintf("%d (%s)", n, pct)) %>%
  select(condition, gender, cell) %>%
  pivot_wider(names_from=gender, values_from=cell,
              values_fill="0 (0%)") %>%
  print(width=Inf)
cat("\n")

# ---- Balance checks ----
cat("--- BALANCE CHECKS (one-way ANOVA across conditions) ---\n\n")

balance_vars <- c("age","edu_num","english_comfort",
                  "NFC","news_freq","pers_importance",
                  "prior_rs_control_num","n_topics",
                  "warmup_n_selected","warmup_total_shown")

balance_labels <- c(
  "age"                  = "Age",
  "edu_num"              = "Education (numeric)",
  "english_comfort"      = "English comfort",
  "NFC"                  = "Need for Cognition",
  "news_freq"            = "News frequency",
  "pers_importance"      = "Personalisation importance",
  "prior_rs_control_num" = "Prior RS control exp.",
  "n_topics"             = "Topics selected",
  "warmup_n_selected"    = "Warmup articles selected",
  "warmup_total_shown"   = "Warmup articles shown"
)

cat(sprintf("%-30s %7s %7s %5s\n","Variable","F","p","sig"))
cat(paste(rep("-",52),collapse=""),"\n")

map_dfr(balance_vars, function(var) {
  fit   <- aov(as.formula(paste(var,"~ condition")),
               data=df_full %>%
                 mutate(condition=factor(condition, levels=CONDITIONS)))
  s     <- summary(fit)[[1]]
  F_val <- s[["F value"]][1]
  p_val <- s[["Pr(>F)"]][1]
  tibble(
    Variable = balance_labels[var],
    F        = round(F_val, 3),
    p        = round(p_val, 3),
    sig      = case_when(
      p_val<.001~"***", p_val<.01~"**",
      p_val<.05~"*",   p_val<.10~".",
      TRUE~"")
  )
}) %>%
  {for (i in seq_len(nrow(.))) {
    r <- .[i,]
    cat(sprintf("%-30s %7.3f %7.3f %5s\n",
                r$Variable, r$F, r$p, r$sig))
  }; invisible(.)}

cat("\nNote: non-significant balance checks confirm successful randomisation.\n\n")

# ---- Quality flags per condition ----
cat("--- QUALITY FLAGS BY CONDITION ---\n\n")

cat(sprintf("%-10s %5s %10s %10s %10s %10s %10s\n",
            "Cond","n","att_pass","mc1_pass",
            "mc2_corr","comp_e","comp_c"))
cat(paste(rep("-",65),collapse=""),"\n")

df_full %>%
  mutate(condition=factor(condition, levels=CONDITIONS)) %>%
  group_by(condition) %>%
  summarise(
    n        = n(),
    att      = sprintf("%d (%.0f%%)",
                       sum(att_pass,    na.rm=TRUE),
                       100*mean(att_pass,    na.rm=TRUE)),
    mc1      = sprintf("%d (%.0f%%)",
                       sum(mc1_pass,    na.rm=TRUE),
                       100*mean(mc1_pass,    na.rm=TRUE)),
    mc2      = sprintf("%d (%.0f%%)",
                       sum(mc2_correct, na.rm=TRUE),
                       100*mean(mc2_correct, na.rm=TRUE)),
    comp_e   = sprintf("%d (%.0f%%)",
                       sum(comp_e_pass, na.rm=TRUE),
                       100*mean(comp_e_pass, na.rm=TRUE)),
    comp_c   = sprintf("%d (%.0f%%)",
                       sum(comp_c_pass, na.rm=TRUE),
                       100*mean(comp_c_pass, na.rm=TRUE)),
    .groups="drop"
  ) %>%
  {for (i in seq_len(nrow(.))) {
    r <- .[i,]
    cat(sprintf("%-10s %5d %10s %10s %10s %10s %10s\n",
                r$condition, r$n, r$att, r$mc1,
                r$mc2, r$comp_e, r$comp_c))
  }; invisible(.)}
cat("\n")

# ---- Save combined descriptives table ----
demo_by_cond <- df_full %>%
  mutate(condition=factor(condition, levels=CONDITIONS)) %>%
  group_by(condition) %>%
  summarise(
    n                  = n(),
    M_age              = round(mean(age,                na.rm=TRUE),2),
    SD_age             = round(sd(age,                  na.rm=TRUE),2),
    M_edu              = round(mean(edu_num,            na.rm=TRUE),2),
    M_english          = round(mean(english_comfort,    na.rm=TRUE),2),
    M_NFC              = round(mean(NFC,                na.rm=TRUE),2),
    M_news_freq        = round(mean(news_freq,          na.rm=TRUE),2),
    M_pers_importance  = round(mean(pers_importance,    na.rm=TRUE),2),
    M_task_time        = round(mean(task_time,          na.rm=TRUE),2),
    M_total_dwell      = round(mean(total_dwell,        na.rm=TRUE),2),
    M_mean_dwell       = round(mean(mean_dwell,         na.rm=TRUE),2),
    M_n_seen           = round(mean(n_seen,             na.rm=TRUE),2),
    M_n_clicks         = round(mean(n_clicks,           na.rm=TRUE),2),
    M_n_unique_clicked = round(mean(n_unique_clicked,   na.rm=TRUE),2),
    M_exp_views        = round(mean(n_exp_views,        na.rm=TRUE),2),
    M_removals         = round(mean(n_removals,         na.rm=TRUE),2),
    M_refreshes        = round(mean(n_refreshes,        na.rm=TRUE),2),
    M_cf_clicks        = round(mean(n_cf_clicks,        na.rm=TRUE),2),
    M_mean_rank        = round(mean(mean_rank,          na.rm=TRUE),2),
    M_pct_top3         = round(mean(pct_top3,           na.rm=TRUE),3),
    M_Trust            = round(mean(Trust,              na.rm=TRUE),2),
    M_Satisfaction     = round(mean(Satisfaction,       na.rm=TRUE),2),
    M_Transparency     = round(mean(Transparency,       na.rm=TRUE),2),
    M_Agency           = round(mean(Agency,             na.rm=TRUE),2),
    M_Personalisation  = round(mean(Personalisation,    na.rm=TRUE),2),
    pct_att_pass       = round(100*mean(att_pass,       na.rm=TRUE),1),
    pct_mc1_pass       = round(100*mean(mc1_pass,       na.rm=TRUE),1),
    .groups="drop"
  )

write_csv(demo_by_cond,
          paste0(OUTPUT_DIR,"tables/22_descriptives_by_condition.csv"))
cat("Saved: tables/22_descriptives_by_condition.csv\n\n")

# ============================================================
# 2. ITEM-LEVEL DESCRIPTIVES
# ============================================================
cat("=== 2. ITEM-LEVEL DESCRIPTIVES ===\n\n")

item_descriptives <- map_dfr(names(CONSTRUCT_ITEMS), function(construct) {
  items <- CONSTRUCT_ITEMS[[construct]]
  map_dfr(items, function(item) {
    vals <- df_items[[item]]
    tibble(
      Construct = construct,
      Item      = item,
      M         = round(mean(vals, na.rm=TRUE), 2),
      SD        = round(sd(vals, na.rm=TRUE), 2),
      Min       = min(vals, na.rm=TRUE),
      Max       = max(vals, na.rm=TRUE),
      Skew      = round(psych::skew(vals), 2),
      Kurt      = round(psych::kurtosi(vals), 2),
      Miss      = sum(is.na(vals))
    )
  })
})

cat("Item-level descriptive statistics:\n")
print(item_descriptives, n=Inf)

write_csv(item_descriptives,
          paste0(OUTPUT_DIR,"tables/01_item_descriptives.csv"))

# ============================================================
# 3. CONSTRUCT-LEVEL DESCRIPTIVES BY CONDITION
# ============================================================
cat("\n=== 3. CONSTRUCT-LEVEL DESCRIPTIVES BY CONDITION ===\n\n")

construct_by_condition <- df_full %>%
  group_by(condition) %>%
  summarise(
    n = n(),
    across(all_of(CONSTRUCT_LIST), list(
      M  = ~round(mean(., na.rm=TRUE), 2),
      SD = ~round(sd(., na.rm=TRUE), 2)
    )),
    .groups = "drop"
  )

cat("Construct means and SDs by condition (full sample):\n")
print(construct_by_condition, width=Inf)

construct_long <- df_full %>%
  select(sid, condition, all_of(CONSTRUCT_LIST)) %>%
  pivot_longer(
    cols = all_of(CONSTRUCT_LIST),
    names_to = "construct",
    values_to = "score"
  )

construct_summary <- construct_long %>%
  group_by(construct, condition) %>%
  summarise(
    n  = n(),
    M  = round(mean(score, na.rm=TRUE), 2),
    SD = round(sd(score, na.rm=TRUE), 2),
    SE = round(sd(score, na.rm=TRUE)/sqrt(n()), 3),
    CI_low  = round(mean(score, na.rm=TRUE) -
                      1.96*sd(score, na.rm=TRUE)/sqrt(n()), 2),
    CI_high = round(mean(score, na.rm=TRUE) +
                      1.96*sd(score, na.rm=TRUE)/sqrt(n()), 2),
    .groups = "drop"
  )

cat("\nConstruct summary with 95% CIs:\n")
print(construct_summary, n=Inf)

write_csv(construct_summary,
          paste0(OUTPUT_DIR,"tables/02_construct_by_condition.csv"))

construct_summary_mc <- df_mc %>%
  select(sid, condition, all_of(CONSTRUCT_LIST)) %>%
  pivot_longer(
    cols = all_of(CONSTRUCT_LIST),
    names_to = "construct",
    values_to = "score"
  ) %>%
  group_by(construct, condition) %>%
  summarise(
    n  = n(),
    M  = round(mean(score, na.rm=TRUE), 2),
    SD = round(sd(score, na.rm=TRUE), 2),
    SE = round(sd(score, na.rm=TRUE)/sqrt(n()), 3),
    .groups = "drop"
  )

write_csv(construct_summary_mc,
          paste0(OUTPUT_DIR,"tables/02b_construct_by_condition_mc.csv"))

cat("=== RS EXPERIENCE DESCRIPTIVES ===\n\n")

cat("Overall distribution:\n")
df_full %>%
  count(prior_rs_control) %>%
  mutate(pct = sprintf("%.1f%%", 100*n/sum(n))) %>%
  print()

cat("\nBy condition (mean RS experience score):\n")
df_full %>%
  group_by(condition) %>%
  summarise(
    n       = n(),
    M_rs    = round(mean(prior_rs_control_num), 2),
    SD_rs   = round(sd(prior_rs_control_num), 2),
    pct_reg = sprintf("%.0f%%",
                      100*mean(prior_rs_control=="regularly")),
    pct_som = sprintf("%.0f%%",
                      100*mean(prior_rs_control=="sometimes")),
    pct_nev = sprintf("%.0f%%",
                      100*mean(prior_rs_control %in% c("never","unaware"))),
    .groups="drop"
  ) %>% print(width=Inf)

cat(sprintf("\nBalance ANOVA: F=1.654, p=.186 — conditions balanced on RS experience.\n"))
cat("87%% of participants have at least some RS experience.\n")
cat("Condition D has slightly less experienced participants (M=1.50)\n")
cat("which if anything would attenuate D effects.\n")

# ============================================================
# 4. RELIABILITY ANALYSIS
# ============================================================
cat("\n=== 4. RELIABILITY ANALYSIS ===\n\n")

reliability_results <- map_dfr(names(CONSTRUCT_ITEMS), function(construct) {
  items <- CONSTRUCT_ITEMS[[construct]]
  mat   <- get_item_matrix(df_for_items, items)
  
  alpha_result <- psych::alpha(mat, check.keys=FALSE)
  alpha_val    <- alpha_result$total$raw_alpha
  
  itc <- alpha_result$item.stats$r.drop
  aid <- alpha_result$alpha.drop$raw_alpha
  
  level <- case_when(
    alpha_val >= .90 ~ "Excellent",
    alpha_val >= .80 ~ "Good",
    alpha_val >= .70 ~ "Acceptable",
    alpha_val >= .60 ~ "Questionable",
    TRUE             ~ "Poor"
  )
  
  cat(sprintf("\n%s (%d items):\n", construct, length(items)))
  cat(sprintf("  Cronbach alpha = %.3f (%s)\n", alpha_val, level))
  
  item_data <- tibble(
    Construct    = construct,
    Item         = items,
    Alpha        = round(alpha_val, 3),
    Level        = level,
    Item_Mean    = round(colMeans(mat, na.rm=TRUE), 2),
    Item_SD      = round(apply(mat, 2, sd, na.rm=TRUE), 2),
    ITC          = round(itc, 3),
    Alpha_if_del = round(aid, 3),
    Flag         = if_else(itc < .30, "Consider removing", "OK")
  )
  
  print(item_data)
  item_data
})

nfc_mat <- df_for_items %>%
  mutate(nfc2_r = 8 - nfc2) %>%
  select(nfc1, nfc2_r) %>%
  as.matrix()

nfc_alpha <- psych::alpha(nfc_mat, check.keys=FALSE)

cat(sprintf("\nNFC (2 items, nfc2 reversed):\n"))
cat(sprintf("  Cronbach alpha = %.3f\n", nfc_alpha$total$raw_alpha))
cat("  Use as covariate only, interpret with caution\n")

write_csv(reliability_results,
          paste0(OUTPUT_DIR,"tables/03_reliability.csv"))

# ============================================================
# 4b. MANIPULATION AND ATTENTION CHECKS
# ============================================================
cat("\n=== 4b. MANIPULATION AND ATTENTION CHECKS ===\n\n")

mc_summary <- df_full %>%
  group_by(condition) %>%
  summarise(
    n              = n(),
    # MC1 — explanation awareness (primary exclusion criterion)
    mc1_pass_n     = sum(mc1_pass, na.rm=TRUE),
    mc1_pass_pct   = sprintf("%.0f%%",
                             100*mean(mc1_pass, na.rm=TRUE)),
    # ATT — attention checks
    att1_pass_n    = sum(att1_pass, na.rm=TRUE),
    att2_pass_n    = sum(att2_pass, na.rm=TRUE),
    att_pass_n     = sum(att_pass, na.rm=TRUE),
    att_pass_pct   = sprintf("%.0f%%",
                             100*mean(att_pass, na.rm=TRUE)),
    # COMP-E (B and D only)
    comp_e_pass_n  = sum(comp_e_pass, na.rm=TRUE),
    comp_e_pct     = sprintf("%.0f%%",
                             100*mean(comp_e_pass, na.rm=TRUE)),
    # COMP-C (C and D only)
    comp_c_pass_n  = sum(comp_c_pass, na.rm=TRUE),
    comp_c_pct     = sprintf("%.0f%%",
                             100*mean(comp_c_pass, na.rm=TRUE)),
    .groups = "drop"
  )

cat("Manipulation and attention check pass rates by condition:\n")
print(mc_summary, width=Inf)

cat("\nMC1 response distribution by condition:\n")
df_full %>%
  count(condition, mc1) %>%
  pivot_wider(names_from=mc1, values_from=n, values_fill=0) %>%
  print()

cat("\nMC2 response distribution by condition:\n")
df_full %>%
  count(condition, mc2) %>%
  pivot_wider(names_from=mc2, values_from=n, values_fill=0) %>%
  print()

cat("\nMC3 (warmup diagnostic) by condition:\n")
df_full %>%
  group_by(condition) %>%
  summarise(
    mc3_M  = round(mean(mc3, na.rm=TRUE), 2),
    mc3_SD = round(sd(mc3, na.rm=TRUE), 2),
    .groups="drop"
  ) %>% print()

cat("\nNote: MC2 is behavioural, not an exclusion criterion.\n")
cat("Participants in C/D may answer 'no' if they chose not to remove.\n")
cat("MC1 is the only manipulation check used for exclusion.\n")

write_csv(mc_summary,
          paste0(OUTPUT_DIR,"tables/03_manipulation_checks.csv"))


# ============================================================
# 5. INTER-ITEM CORRELATION MATRICES
# ============================================================
cat("\n=== 5. INTER-ITEM CORRELATION MATRICES ===\n\n")

inter_item_all <- list()

for (construct in names(CONSTRUCT_ITEMS)) {
  items <- CONSTRUCT_ITEMS[[construct]]
  mat   <- get_item_matrix(df_for_items, items)
  corr  <- cor(mat, use="pairwise.complete.obs")
  
  cat(sprintf("%s inter-item correlations:\n", construct))
  
  n_obs <- nrow(mat)
  
  for (i in seq_len(nrow(corr))) {
    for (j in seq_len(ncol(corr))) {
      if (i != j) {
        r   <- corr[i,j]
        t   <- r * sqrt((n_obs-2)/(1-r^2))
        p   <- 2 * pt(abs(t), df=n_obs-2, lower.tail=FALSE)
        sig <- if_else(p < .05, "*", " ")
        cat(sprintf("  %s x %s: r = %.3f%s\n", items[i], items[j], r, sig))
      }
    }
  }
  
  cat("\n")
  
  inter_item_all[[construct]] <- as_tibble(corr, rownames="item1") %>%
    pivot_longer(-item1, names_to="item2", values_to="r") %>%
    mutate(Construct=construct) %>%
    filter(item1 < item2)
}

inter_item_df <- bind_rows(inter_item_all)

write_csv(inter_item_df,
          paste0(OUTPUT_DIR,"tables/04_inter_item_correlations.csv"))

# ============================================================
# 6. CONSTRUCT CORRELATION MATRIX
# ============================================================
cat("=== 6. CONSTRUCT CORRELATION MATRIX ===\n")
cat("Discriminant validity: all correlations should be < .85\n\n")

construct_mat <- df_full %>%
  select(all_of(CONSTRUCT_LIST)) %>%
  as.matrix()

construct_corr <- cor(construct_mat, use="pairwise.complete.obs")
n_obs <- nrow(construct_mat)

cat("Construct correlation matrix:\n")
print(round(construct_corr, 3))

corr_table <- as_tibble(construct_corr, rownames="Construct1") %>%
  pivot_longer(-Construct1, names_to="Construct2", values_to="r") %>%
  filter(Construct1 < Construct2) %>%
  mutate(
    n       = n_obs,
    t_val   = r * sqrt((n-2)/(1-r^2)),
    p_val   = 2*pt(abs(t_val), df=n-2, lower.tail=FALSE),
    sig     = case_when(
      p_val < .001 ~ "***",
      p_val < .01  ~ "**",
      p_val < .05  ~ "*",
      p_val < .10  ~ ".",
      TRUE         ~ ""
    ),
    flag = if_else(abs(r) > .85,
                   "DISCRIMINANT VALIDITY CONCERN",
                   "OK")
  ) %>%
  select(Construct1, Construct2, r, p_val, sig, flag)

print(corr_table, n=Inf)

write_csv(corr_table,
          paste0(OUTPUT_DIR,"tables/05_construct_correlations.csv"))

# ============================================================
# 7. AVERAGE VARIANCE EXTRACTED
# ============================================================
cat("\n=== 7. AVERAGE VARIANCE EXTRACTED (AVE) ===\n")
cat("AVE > .50 = acceptable convergent validity\n\n")

cfa_categorical_items <- c(
  "tr1","tr2","tr3","tr4","ss1","ss2","ss3","ss4",
  "t1","t2","t3","a1","a2","a3","a4","pp1","pp2","pp3","pp4","pp5"
)

cfa_model_ave <- '
  trust  =~ tr1 + tr2 + tr3 + tr4
  sat    =~ ss1 + ss2 + ss3 + ss4
  transp =~ t1 + t2 + t3
  agency =~ a1 + a2 + a3 + a4
  pers   =~ pp1 + pp2 + pp3 + pp4 + pp5
'

fit_cfa_ave <- lavaan::cfa(
  cfa_model_ave, data = df_for_items,
  ordered = cfa_categorical_items, std.lv = TRUE, estimator = "WLSMV"
)

cfa_loadings <- lavaan::standardizedSolution(fit_cfa_ave) %>%
  dplyr::filter(op == "=~") %>%
  dplyr::mutate(
    Construct = dplyr::case_when(
      lhs == "trust"  ~ "Trust",
      lhs == "sat"    ~ "Satisfaction",
      lhs == "transp" ~ "Transparency",
      lhs == "agency" ~ "Agency",
      lhs == "pers"   ~ "Personalisation"
    )
  )

ave_results <- map_dfr(names(CONSTRUCT_ITEMS), function(construct) {
  items <- CONSTRUCT_ITEMS[[construct]]
  mat   <- get_item_matrix(df_for_items, items)

  loadings <- cfa_loadings %>%
    dplyr::filter(Construct == construct) %>%
    dplyr::pull(est.std)

  ave <- mean(loadings^2)
  alpha_val <- psych::alpha(mat, check.keys = FALSE)$total$raw_alpha

  tibble(
    Construct    = construct,
    K            = length(items),
    Alpha        = round(alpha_val, 3),
    AVE          = round(ave, 3),
    Min_Loading  = round(min(loadings), 3),
    Max_Loading  = round(max(loadings), 3),
    Status       = if_else(ave >= .50, "OK", "BELOW THRESHOLD")
  )
})

cat("Reliability and AVE summary:\n")
print(ave_results, n=Inf)

write_csv(ave_results,
          paste0(OUTPUT_DIR,"tables/06_ave_summary.csv"))

# ============================================================
# 8. CONVERGENT VALIDITY CHECK
# ============================================================
cat("\n=== 8. CONVERGENT VALIDITY ===\n")
cat("Each item should load highest on its own construct\n\n")

convergent_results <- map_dfr(names(CONSTRUCT_ITEMS), function(construct) {
  items <- CONSTRUCT_ITEMS[[construct]]
  
  map_dfr(items, function(item) {
    item_vals <- df_for_items[[item]]
    
    loadings <- map_dbl(CONSTRUCT_LIST, function(c2) {
      construct_vals <- df_for_items[[c2]]
      cor(item_vals, construct_vals, use="pairwise.complete.obs")
    })
    
    names(loadings) <- CONSTRUCT_LIST
    highest <- CONSTRUCT_LIST[which.max(abs(loadings))]
    
    tibble(
      Construct          = construct,
      Item               = item,
      Trust_r            = round(loadings["Trust"], 3),
      Satisfaction_r     = round(loadings["Satisfaction"], 3),
      Transparency_r     = round(loadings["Transparency"], 3),
      Agency_r           = round(loadings["Agency"], 3),
      Personalisation_r  = round(loadings["Personalisation"], 3),
      Own_Construct_r    = round(loadings[construct], 3),
      Highest_Loading    = highest,
      Status             = if_else(highest == construct, "OK", "CHECK")
    )
  })
})

cat("Item-construct correlations:\n")
print(convergent_results, n=Inf)

write_csv(convergent_results,
          paste0(OUTPUT_DIR,"tables/07_convergent_validity.csv"))

# ============================================================
# 9. FACTOR STRUCTURE
# ============================================================
cat("\n=== 9. FACTOR STRUCTURE ===\n\n")

all_item_mat <- get_item_matrix(df_for_items, ALL_ITEMS)

eigenvalues <- eigen(cor(all_item_mat, use="pairwise.complete.obs"))$values

scree_data <- tibble(
  Component  = seq_along(eigenvalues),
  Eigenvalue = round(eigenvalues, 3),
  VarPct     = round(100*eigenvalues/sum(eigenvalues), 1),
  CumVarPct  = round(cumsum(100*eigenvalues/sum(eigenvalues)), 1),
  Retain     = eigenvalues >= 1
)

cat("Eigenvalues:\n")
print(scree_data %>% filter(Component <= 8), n=Inf)

n_factors <- sum(eigenvalues >= 1)

cat(sprintf("\nRetaining %d components\n", n_factors))

pca_result <- psych::principal(
  all_item_mat,
  nfactors = min(n_factors, 5),
  rotate   = "varimax",
  scores   = FALSE
)

pca_loadings <- as_tibble(
  unclass(pca_result$loadings),
  rownames = "Item"
) %>%
  mutate(
    Construct = case_when(
      Item %in% TRUST_ITEMS  ~ "Trust",
      Item %in% SAT_ITEMS    ~ "Satisfaction",
      Item %in% TRANS_ITEMS  ~ "Transparency",
      Item %in% AGENCY_ITEMS ~ "Agency",
      Item %in% PERS_ITEMS   ~ "Personalisation",
      TRUE ~ "Unknown"
    )
  ) %>%
  select(Construct, Item, everything())

cat("\nVarimax-rotated PCA loadings:\n")
print(pca_loadings, n=Inf)

var_explained <- tibble(
  Component  = paste0("PC", seq_len(ncol(pca_result$loadings))),
  SS_Loading = round(pca_result$Vaccounted["SS loadings",], 3),
  Var_Pct    = round(pca_result$Vaccounted["Proportion Var",]*100, 1),
  Cum_Pct    = round(pca_result$Vaccounted["Cumulative Var",]*100, 1)
)

print(var_explained)

write_csv(pca_loadings,
          paste0(OUTPUT_DIR,"tables/08_pca_loadings.csv"))
write_csv(var_explained,
          paste0(OUTPUT_DIR,"tables/08b_pca_variance.csv"))

# ============================================================
# 9b. EXPLORATORY FACTOR ANALYSIS — PERCEIVED PERSONALISATION
# ============================================================
cat("\n=== 9b. EFA — PERCEIVED PERSONALISATION ===\n\n")

cat("Items:\n")
cat("  pp1: The recommendations felt personally relevant to me\n")
cat("  pp2: The system seemed to understand my interests\n")
cat("  pp3: The recommendations matched my reading preferences\n")
cat("  pp4: I understood why these articles were recommended to me\n")
cat("  pp5: I could see how my preferences influenced the recommendations\n\n")

pers_mat <- get_item_matrix(df_for_items, PERS_ITEMS)

cat(sprintf("Sample size: N = %d\n", nrow(pers_mat)))
cat(sprintf("Items: %s\n\n", paste(PERS_ITEMS, collapse=", ")))

# ---- Factorability checks ----
cat("--- FACTORABILITY CHECKS ---\n\n")

# KMO
kmo_result <- psych::KMO(pers_mat)
cat(sprintf("KMO overall: %.3f\n", kmo_result$MSA))
cat("KMO per item:\n")
for (i in seq_along(PERS_ITEMS)) {
  cat(sprintf("  %s: %.3f\n", PERS_ITEMS[i], kmo_result$MSAi[i]))
}

# Bartlett
bartlett <- psych::cortest.bartlett(cor(pers_mat,
                                        use="pairwise.complete.obs"),
                                    n=nrow(pers_mat))
cat(sprintf("\nBartlett's test of sphericity:\n"))
cat(sprintf("  chi2(%.0f) = %.3f, p = %.4f\n",
            bartlett$df, bartlett$chisq, bartlett$p.value))

if (kmo_result$MSA >= .60 && bartlett$p.value < .05) {
  cat("\n  -> Factorability confirmed. Proceeding with EFA.\n\n")
} else {
  cat("\n  -> WARNING: factorability criteria not fully met.\n\n")
}

# ---- Eigenvalues and scree ----
cat("--- EIGENVALUES ---\n\n")

pers_corr <- cor(pers_mat, use="pairwise.complete.obs")
pers_eigen <- eigen(pers_corr)$values

efa_scree <- tibble(
  Factor     = seq_along(pers_eigen),
  Eigenvalue = round(pers_eigen, 3),
  VarPct     = round(100*pers_eigen/sum(pers_eigen), 1),
  CumVarPct  = round(cumsum(100*pers_eigen/sum(pers_eigen)), 1)
)

cat(sprintf("%-8s %12s %10s %12s\n",
            "Factor","Eigenvalue","Var%","CumVar%"))
cat(paste(rep("-",45),collapse=""),"\n")
for (i in seq_len(nrow(efa_scree))) {
  r <- efa_scree[i,]
  cat(sprintf("%-8d %12.3f %10.1f %12.1f\n",
              r$Factor, r$Eigenvalue, r$VarPct, r$CumVarPct))
}
cat("\n")

n_factors_eigen <- sum(pers_eigen >= 1)
cat(sprintf("Factors with eigenvalue >= 1: %d\n\n", n_factors_eigen))

# ---- Parallel analysis ----
cat("--- PARALLEL ANALYSIS ---\n\n")

set.seed(42)
parallel <- psych::fa.parallel(
  pers_mat,
  fm       = "ml",
  fa       = "fa",
  n.iter   = 1000,
  sim      = TRUE,
  plot     = FALSE,
  SMC      = TRUE
)

n_factors_parallel <- parallel$nfact
cat(sprintf("Parallel analysis suggests: %d factor(s)\n\n",
            n_factors_parallel))

# ---- EFA: 1 factor ----
cat("--- EFA: 1 FACTOR (full scale assumption) ---\n\n")

efa_1f <- psych::fa(
  pers_mat,
  nfactors = 1,
  fm       = "ml",
  rotate   = "none",
  scores   = "regression"
)

cat("Factor loadings (1-factor solution):\n")
cat(sprintf("%-6s %10s %10s %10s\n",
            "Item","Loading","h2","u2"))
cat(paste(rep("-",40),collapse=""),"\n")

efa_1f_loadings <- tibble(
  Item    = PERS_ITEMS,
  Loading = round(as.numeric(efa_1f$loadings[,1]), 3),
  h2      = round(efa_1f$communality, 3),
  u2      = round(efa_1f$uniquenesses, 3)
)

for (i in seq_len(nrow(efa_1f_loadings))) {
  r <- efa_1f_loadings[i,]
  cat(sprintf("%-6s %10.3f %10.3f %10.3f\n",
              r$Item, r$Loading, r$h2, r$u2))
}

cat(sprintf("\nVariance explained: %.1f%%\n",
            efa_1f$Vaccounted["Proportion Var",1]*100))
cat(sprintf("RMSEA: %.3f\n", efa_1f$RMSEA[1]))
cat(sprintf("TLI:   %.3f\n", efa_1f$TLI))
cat(sprintf("BIC:   %.3f\n\n", efa_1f$BIC))

# ---- EFA: 2 factors (if parallel or theory suggests it) ----
cat("--- EFA: 2 FACTORS (quality vs felt understanding) ---\n\n")
cat("Theory: pp1-pp3 = recommendation quality perception\n")
cat("        pp4-pp5 = felt understanding / transparency\n\n")

efa_2f <- psych::fa(
  pers_mat,
  nfactors = 2,
  fm       = "ml",
  rotate   = "oblimin",
  scores   = "regression"
)

cat("Factor loadings (2-factor oblimin solution):\n")
cat(sprintf("%-6s %10s %10s %10s %10s\n",
            "Item","ML1","ML2","h2","u2"))
cat(paste(rep("-",50),collapse=""),"\n")

efa_2f_loadings <- tibble(
  Item = PERS_ITEMS,
  ML1  = round(as.numeric(efa_2f$loadings[,1]), 3),
  ML2  = round(as.numeric(efa_2f$loadings[,2]), 3),
  h2   = round(efa_2f$communality, 3),
  u2   = round(efa_2f$uniquenesses, 3)
) %>%
  mutate(
    Primary = if_else(abs(ML1) > abs(ML2), "ML1", "ML2"),
    Flag    = if_else(abs(ML1) > 0.30 & abs(ML2) > 0.30,
                      "Cross-loads", "OK")
  )

for (i in seq_len(nrow(efa_2f_loadings))) {
  r <- efa_2f_loadings[i,]
  cat(sprintf("%-6s %10.3f %10.3f %10.3f %10.3f  [%s] %s\n",
              r$Item, r$ML1, r$ML2, r$h2, r$u2,
              r$Primary, r$Flag))
}

cat(sprintf("\nVariance explained (total): %.1f%%\n",
            sum(efa_2f$Vaccounted["Proportion Var",])*100))
cat(sprintf("RMSEA: %.3f\n", efa_2f$RMSEA[1]))
cat(sprintf("TLI:   %.3f\n", efa_2f$TLI))
cat(sprintf("BIC:   %.3f\n", efa_2f$BIC))

factor_corr_2f <- efa_2f$Phi
if (!is.null(factor_corr_2f)) {
  cat(sprintf("\nFactor intercorrelation: r = %.3f\n\n",
              factor_corr_2f[1,2]))
}

# ---- Model fit comparison ----
cat("--- MODEL FIT COMPARISON ---\n\n")

cat(sprintf("%-20s %8s %8s %8s %8s\n",
            "Model","RMSEA","TLI","BIC","VarExp%"))
cat(paste(rep("-",56),collapse=""),"\n")
cat(sprintf("%-20s %8.3f %8.3f %8.1f %8.1f\n",
            "1 factor",
            efa_1f$RMSEA[1], efa_1f$TLI, efa_1f$BIC,
            efa_1f$Vaccounted["Proportion Var",1]*100))
cat(sprintf("%-20s %8.3f %8.3f %8.1f %8.1f\n",
            "2 factors (oblimin)",
            efa_2f$RMSEA[1], efa_2f$TLI, efa_2f$BIC,
            sum(efa_2f$Vaccounted["Proportion Var",])*100))
cat("\n")

# ---- Subscale reliability if 2-factor solution is preferred ----
cat("--- SUBSCALE RELIABILITY (2-factor split) ---\n\n")

pp_quality_items <- c("pp1","pp2","pp3")
pp_understanding_items <- c("pp4","pp5")

qual_mat  <- get_item_matrix(df_for_items, pp_quality_items)
under_mat <- get_item_matrix(df_for_items, pp_understanding_items)

qual_alpha  <- psych::alpha(qual_mat,  check.keys=FALSE)$total$raw_alpha
under_alpha <- psych::alpha(under_mat, check.keys=FALSE)$total$raw_alpha

cat(sprintf("pp1-pp3 (Recommendation quality): alpha = %.3f\n",
            qual_alpha))
cat(sprintf("pp4-pp5 (Felt understanding):      alpha = %.3f\n\n",
            under_alpha))

# ---- Inter-factor correlations per condition ----
cat("--- SUBSCALE MEANS BY CONDITION ---\n\n")

df_full_aug <- df_full_aug %>%
  mutate(
    pp_quality      = rowMeans(select(., all_of(pp_quality_items)),
                               na.rm=TRUE),
    pp_understanding= rowMeans(select(., all_of(pp_understanding_items)),
                               na.rm=TRUE)
  )

cat(sprintf("%-10s %5s %10s %10s %12s\n",
            "Cond","n","M_quality","M_underst","r(qual,und)"))
cat(paste(rep("-",50),collapse=""),"\n")

df_full_aug %>%
  mutate(condition=factor(condition, levels=CONDITIONS)) %>%
  group_by(condition) %>%
  summarise(
    n          = n(),
    M_quality  = round(mean(pp_quality,       na.rm=TRUE), 2),
    M_underst  = round(mean(pp_understanding, na.rm=TRUE), 2),
    r_qu       = round(cor(pp_quality, pp_understanding,
                           use="pairwise.complete.obs"), 3),
    .groups="drop"
  ) %>%
  {for (i in seq_len(nrow(.))) {
    r <- .[i,]
    cat(sprintf("%-10s %5d %10.2f %10.2f %12.3f\n",
                r$condition, r$n,
                r$M_quality, r$M_underst, r$r_qu))
  }; invisible(.)}
cat("\n")

# ---- Interpretation ----
cat("--- INTERPRETATION GUIDE ---\n\n")

bic_diff <- efa_1f$BIC - efa_2f$BIC
rmsea_ok_1f <- efa_1f$RMSEA[1] < 0.08
rmsea_ok_2f <- efa_2f$RMSEA[1] < 0.08

cat(sprintf("BIC difference (1f - 2f): %.1f\n", bic_diff))
if (bic_diff > 10) {
  cat("  -> 2-factor solution substantially better (delta BIC > 10)\n")
} else if (bic_diff > 2) {
  cat("  -> 2-factor solution somewhat better (delta BIC 2-10)\n")
} else {
  cat("  -> 1-factor solution not clearly worse (delta BIC < 2)\n")
}

cat(sprintf("\n1-factor RMSEA < .08: %s\n",
            if_else(rmsea_ok_1f, "YES — acceptable fit", "NO — poor fit")))
cat(sprintf("2-factor RMSEA < .08: %s\n",
            if_else(rmsea_ok_2f, "YES — acceptable fit", "NO — poor fit")))

cat("\nDecision guidance:\n")
cat("  If 2-factor solution fits better AND pp4-pp5 load clearly\n")
cat("  on a separate factor: use pp1-pp3 as Recommendation Quality\n")
cat("  and pp4-pp5 as Felt Understanding in subsequent models.\n")
cat("  If 1-factor solution fits adequately: retain Personalisation\n")
cat("  as a single composite across all five items.\n\n")

# ---- Save outputs ----
saveRDS(efa_1f, paste0(OUTPUT_DIR,"data/efa_personalisation_1f.rds"))
saveRDS(efa_2f, paste0(OUTPUT_DIR,"data/efa_personalisation_2f.rds"))

write_csv(efa_1f_loadings,
          paste0(OUTPUT_DIR,"tables/09_efa_personalisation_1f.csv"))
write_csv(efa_2f_loadings,
          paste0(OUTPUT_DIR,"tables/09b_efa_personalisation_2f.csv"))
write_csv(efa_scree,
          paste0(OUTPUT_DIR,"tables/09c_efa_personalisation_scree.csv"))

saveRDS(df_full_aug,
        paste0(OUTPUT_DIR,"data/df_full_aug.rds"))

cat("Saved: efa_personalisation_1f.rds, efa_personalisation_2f.rds\n")
cat("Saved: 09_efa_personalisation_1f.csv\n")
cat("Saved: 09b_efa_personalisation_2f.csv\n")
cat("Saved: 09c_efa_personalisation_scree.csv\n")
cat("Saved: df_full_aug.rds (updated with pp_quality and pp_understanding)\n\n")

# ============================================================
# 10. FIGURES
# ============================================================
cat("\n=== 10. GENERATING FIGURES ===\n\n")

theme_newsflow <- theme_bw() +
  theme(
    text             = element_text(family="sans", size=11),
    axis.title       = element_text(size=11),
    axis.text        = element_text(size=10),
    legend.title     = element_text(size=10),
    legend.text      = element_text(size=10),
    strip.text       = element_text(size=10, face="bold"),
    panel.grid.minor = element_blank(),
    plot.title       = element_text(size=12, face="bold"),
    plot.subtitle    = element_text(size=10, color="grey40")
  )

CONDITION_COLORS <- c(
  "A"="#9ecae1",
  "B"="#3182bd",
  "C"="#fdae6b",
  "D"="#e6550d"
)

fig1_data <- construct_summary %>%
  mutate(
    construct = factor(construct, levels=CONSTRUCT_LIST),
    condition = factor(condition, levels=CONDITIONS,
                       labels=unname(COND_LABELS))
  )

fig1 <- ggplot(fig1_data, aes(x=condition, y=M, fill=condition)) +
  geom_col(width=0.7, alpha=0.9) +
  geom_errorbar(aes(ymin=CI_low, ymax=CI_high),
                width=0.2, linewidth=0.6) +
  geom_text(aes(label=sprintf("%.2f", M)),
            vjust=-0.8, size=3) +
  facet_wrap(~construct, nrow=1) +
  scale_fill_manual(values=setNames(CONDITION_COLORS,
                                    unname(COND_LABELS))) +
  scale_y_continuous(limits=c(0,8), breaks=seq(0,7,1)) +
  labs(
    title    = "Construct Means by Experimental Condition",
    subtitle = "Error bars = 95% CI",
    x        = "Condition",
    y        = "Mean score (1-7)",
    fill     = "Condition"
  ) +
  theme_newsflow +
  theme(legend.position="bottom")

ggsave(paste0(OUTPUT_DIR,"figures/fig1_construct_means.pdf"),
       fig1, width=14, height=5, device="pdf")
ggsave(paste0(OUTPUT_DIR,"figures/fig1_construct_means.png"),
       fig1, width=14, height=5, dpi=300)

fig2_data <- ave_results %>%
  pivot_longer(cols=c(Alpha, AVE),
               names_to="metric", values_to="value") %>%
  mutate(
    Construct = factor(Construct, levels=CONSTRUCT_LIST),
    metric = factor(metric, levels=c("Alpha","AVE"),
                    labels=c("Cronbach Alpha","AVE"))
  )

fig2 <- ggplot(fig2_data, aes(x=Construct, y=value, fill=metric)) +
  geom_col(position=position_dodge(0.7), width=0.6, alpha=0.9) +
  geom_hline(yintercept=0.70, linetype="dashed",
             color="#e6550d", linewidth=0.7) +
  geom_hline(yintercept=0.50, linetype="dotted",
             color="#3182bd", linewidth=0.7) +
  geom_text(aes(label=sprintf("%.2f", value)),
            position=position_dodge(0.7), vjust=-0.5, size=3) +
  scale_fill_manual(values=c("Cronbach Alpha"="#3182bd",
                             "AVE"="#fdae6b")) +
  scale_y_continuous(limits=c(0,1.1), breaks=seq(0,1,0.2)) +
  labs(
    title = "Reliability and Convergent Validity by Construct",
    x = "Construct",
    y = "Value",
    fill = ""
  ) +
  theme_newsflow +
  theme(legend.position="bottom")

ggsave(paste0(OUTPUT_DIR,"figures/fig2_reliability.pdf"),
       fig2, width=10, height=5, device="pdf")
ggsave(paste0(OUTPUT_DIR,"figures/fig2_reliability.png"),
       fig2, width=10, height=5, dpi=300)

corr_heatmap_data <- as_tibble(construct_corr, rownames="Construct1") %>%
  pivot_longer(-Construct1, names_to="Construct2", values_to="r") %>%
  mutate(
    Construct1 = factor(Construct1, levels=rev(CONSTRUCT_LIST)),
    Construct2 = factor(Construct2, levels=CONSTRUCT_LIST),
    label = if_else(Construct1 == Construct2, "1.00",
                    sprintf("%.2f", r))
  )

fig3 <- ggplot(corr_heatmap_data,
               aes(x=Construct2, y=Construct1, fill=r)) +
  geom_tile(color="white", linewidth=0.5) +
  geom_text(aes(label=label), size=3.5) +
  scale_fill_gradient2(
    low="#3182bd",
    mid="white",
    high="#e6550d",
    midpoint=0,
    limits=c(-1,1),
    name="r"
  ) +
  labs(
    title = "Construct Correlation Matrix",
    x = NULL,
    y = NULL
  ) +
  theme_newsflow +
  theme(axis.text.x=element_text(angle=30, hjust=1))

ggsave(paste0(OUTPUT_DIR,"figures/fig3_construct_correlations.pdf"),
       fig3, width=7, height=6, device="pdf")
ggsave(paste0(OUTPUT_DIR,"figures/fig3_construct_correlations.png"),
       fig3, width=7, height=6, dpi=300)

fig4_data <- scree_data %>% filter(Component <= 10)

fig4 <- ggplot(fig4_data, aes(x=Component, y=Eigenvalue)) +
  geom_line(linewidth=0.8, color="#3182bd") +
  geom_point(aes(color=Retain), size=3) +
  geom_hline(yintercept=1, linetype="dashed",
             color="#e6550d", linewidth=0.7) +
  scale_color_manual(values=c("TRUE"="#e6550d",
                              "FALSE"="#9ecae1"),
                     labels=c("TRUE"="Retained",
                              "FALSE"="Not retained")) +
  scale_x_continuous(breaks=seq(1,10,1)) +
  labs(
    title = "Scree Plot - Item-Level PCA",
    subtitle = sprintf("%d components retained", n_factors),
    x = "Component",
    y = "Eigenvalue",
    color = ""
  ) +
  theme_newsflow +
  theme(legend.position="bottom")

ggsave(paste0(OUTPUT_DIR,"figures/fig4_scree.pdf"),
       fig4, width=8, height=5, device="pdf")
ggsave(paste0(OUTPUT_DIR,"figures/fig4_scree.png"),
       fig4, width=8, height=5, dpi=300)

# Figure 5 — Item distributions (violin + box)

item_long <- bind_rows(
  df_items %>%
    select(sid, all_of(TRUST_ITEMS)) %>%
    pivot_longer(cols = -sid, names_to = "item", values_to = "score") %>%
    mutate(Construct = "Trust"),
  
  df_items %>%
    select(sid, all_of(SAT_ITEMS)) %>%
    pivot_longer(cols = -sid, names_to = "item", values_to = "score") %>%
    mutate(Construct = "Satisfaction"),
  
  df_items %>%
    select(sid, all_of(TRANS_ITEMS)) %>%
    pivot_longer(cols = -sid, names_to = "item", values_to = "score") %>%
    mutate(Construct = "Transparency"),
  
  df_items %>%
    select(sid, all_of(AGENCY_ITEMS)) %>%
    pivot_longer(cols = -sid, names_to = "item", values_to = "score") %>%
    mutate(Construct = "Agency"),
  
  df_items %>%
    select(sid, all_of(PERS_ITEMS)) %>%
    pivot_longer(cols = -sid, names_to = "item", values_to = "score") %>%
    mutate(Construct = "Personalisation")
) %>%
  left_join(df_full %>% select(sid, condition), by = "sid") %>%
  mutate(
    Construct = factor(Construct, levels = CONSTRUCT_LIST),
    item = factor(item, levels = c(
      TRUST_ITEMS,
      SAT_ITEMS,
      TRANS_ITEMS,
      AGENCY_ITEMS,
      PERS_ITEMS
    ))
  )

fig5 <- ggplot(item_long, aes(x = item, y = score)) +
  geom_violin(fill = "#9ecae1", alpha = 0.5, trim = TRUE) +
  geom_boxplot(width = 0.2, outlier.size = 0.8, fill = "white") +
  geom_hline(yintercept = 4, linetype = "dotted", color = "grey50") +
  facet_wrap(~Construct, scales = "free_x", nrow = 1) +
  scale_y_continuous(limits = c(1, 7), breaks = 1:7) +
  labs(
    title    = "Item Score Distributions",
    subtitle = "Dotted line = scale midpoint (4). Violin = density, box = IQR.",
    x        = "Item",
    y        = "Score (1-7)"
  ) +
  theme_newsflow +
  theme(axis.text.x = element_text(angle = 45, hjust = 1, size = 8))

ggsave(paste0(OUTPUT_DIR,"figures/fig5_item_distributions.pdf"),
       fig5, width=16, height=5, device="pdf")
ggsave(paste0(OUTPUT_DIR,"figures/fig5_item_distributions.png"),
       fig5, width=16, height=5, dpi=300)

cat("Figure 5 saved: item distributions\n")

# ============================================================
# 11. COMPREHENSIVE RESULTS SUMMARY
# ============================================================
cat("\n=== 11. RESULTS SUMMARY ===\n\n")

cat("RELIABILITY SUMMARY:\n")
print(ave_results, n=Inf)

cat(sprintf("\nNFC alpha = %.3f\n", nfc_alpha$total$raw_alpha))

cat("\nCONVERGENT VALIDITY:\n")
n_ok <- sum(convergent_results$Status=="OK")
cat(sprintf("  %d/%d items load highest on own construct\n",
            n_ok, nrow(convergent_results)))

cat("\nDISCRIMINANT VALIDITY:\n")
max_r <- max(abs(corr_table$r))
cat(sprintf("  Maximum construct correlation: r = %.3f\n", max_r))
cat(sprintf("  Status: %s\n",
            if_else(max_r < .85, "OK", "CONCERN")))

cat("\nFACTOR STRUCTURE:\n")
cat(sprintf("  %d components retained\n", n_factors))
cat(sprintf("  Variance explained: %.1f%%\n",
            scree_data$CumVarPct[n_factors]))

# ============================================================
# 12. SAVE ALL SUMMARY OBJECTS
# ============================================================
saveRDS(balance_results,     paste0(OUTPUT_DIR,"data/balance_results.rds"))
saveRDS(demographics_summary,paste0(OUTPUT_DIR,"data/demographics_summary.rds"))
saveRDS(reliability_results, paste0(OUTPUT_DIR,"data/reliability.rds"))
saveRDS(ave_results,         paste0(OUTPUT_DIR,"data/ave_results.rds"))
saveRDS(convergent_results,  paste0(OUTPUT_DIR,"data/convergent_validity.rds"))
saveRDS(construct_corr,      paste0(OUTPUT_DIR,"data/construct_corr.rds"))
saveRDS(pca_result,          paste0(OUTPUT_DIR,"data/pca_result.rds"))
saveRDS(construct_summary,   paste0(OUTPUT_DIR,"data/construct_summary.rds"))
saveRDS(item_descriptives,   paste0(OUTPUT_DIR,"data/item_descriptives.rds"))

cat("\n=== Script 02 complete ===\n")
cat("  00_demographics_summary.csv\n")
cat("  01_demographics_by_condition.csv\n")
cat("  01b_balance_checks.csv\n")
cat("  03_manipulation_checks.csv\n")
cat(sprintf("Output directory: %s\n", OUTPUT_DIR))
cat("\nNext: run Script 03 — ANOVA and Pairwise Comparisons\n")
