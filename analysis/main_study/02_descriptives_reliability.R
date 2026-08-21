# ============================================================
# Script 02 — Descriptives, Reliability, and Factor Structure
# NewsFlow Main Study (N=258, IDEA instrument)
# ============================================================
# Adds a reliability check for the Attitude Toward Personalization
# (aacr) control, which is a late addition not in the original
# instrument's validation — see Section 4.

# ---- 0. PACKAGES ----
library(tidyverse)
library(psych)
library(correlation)
library(effectsize)
library(knitr)
library(ggplot2)
library(patchwork)
library(lavaan)
# ---- 0b. HELPER FUNCTIONS (copied from 01_data_preparation.R) ----
# Script 02 needs these for the WHY-E/WHY-C branching-reason
# extraction. Copied here rather than re-sourcing Script 01, since
# Script 01 also re-parses and re-saves the full dataset -- copying
# just the needed pure functions is cheaper and keeps this script
# runnable standalone.

clean_json_raw <- function(x) {
  x <- as.character(x)
  x <- str_replace(x, '^"', '')
  x <- str_replace(x, '"$', '')
  x <- str_replace_all(x, '""', '"')
  x
}

parse_payload <- function(x) {
  x_clean <- clean_json_raw(x)
  tryCatch(
    jsonlite::fromJSON(x_clean, simplifyVector = TRUE),
    error = function(e) list()
  )
}

payload_get <- function(raw, keys) {
  out <- vector("list", length(raw))
  for (i in seq_along(raw)) {
    payload <- parse_payload(raw[i])
    value <- NA
    for (key in keys) {
      if (!is.null(payload[[key]])) {
        value <- payload[[key]]
        break
      }
    }
    if (length(value) == 0 || is.null(value)) value <- NA
    out[[i]] <- value
  }
  out
}

value_to_chr <- function(x) {
  if (length(x) == 0 || is.null(x) || all(is.na(x))) return(NA_character_)
  if (is.data.frame(x) || is.list(x)) {
    return(jsonlite::toJSON(x, auto_unbox = TRUE) %>% as.character())
  }
  x <- as.character(x)
  x <- x[!is.na(x) & x != ""]
  if (length(x) == 0) NA_character_ else paste(unique(x), collapse = "; ")
}

payload_get_chr <- function(raw, keys) {
  map_chr(payload_get(raw, keys), value_to_chr)
}

get_str_item <- function(raw, key) {
  patterns <- c(
    paste0('""', key, '"": ""([^""]*)""'),
    paste0('"',  key, '": "([^"]*)"')
  )
  out <- rep(NA_character_, length(raw))
  for (pattern in patterns) {
    m     <- str_match(raw, pattern)
    found <- !is.na(m[,2]) & is.na(out)
    out[found] <- m[found,2]
  }
  coalesce(out, payload_get_chr(raw, key))
}
library(ggpubr)

# ---- 1. LOAD DATA ----
OUTPUT_DIR <- "output/"

df_full  <- readRDS(paste0(OUTPUT_DIR,"data/df_full.rds"))
df_mc    <- readRDS(paste0(OUTPUT_DIR,"data/df_mc.rds"))
df_items <- readRDS(paste0(OUTPUT_DIR,"data/df_items.rds"))
survey_events <- readRDS(paste0(OUTPUT_DIR,"data/survey_events.rds"))
cat("Script 02 — Descriptives, Reliability, and Factor Structure\n")
cat("============================================================\n")
cat(sprintf("Full sample: N = %d\n", nrow(df_full)))
cat(sprintf("MC1 filtered: N = %d\n\n", nrow(df_mc)))

# Item definitions
TRUST_ITEMS  <- c("tr1","tr2","tr3","tr4")
SAT_ITEMS    <- c("ss1","ss2","ss3","ss4")
TRANS_ITEMS  <- c("t1","t2","t3")
AGENCY_ITEMS <- c("a1","a3","a4")
# a2 excluded from the Agency composite: poor factor loading,
# identified from a prior run of this script. Excluding it here
# means a2 no longer appears in Agency's own reliability/eigenvalue
# checks below (Section 4, Section 9a) — see the standalone
# justification block right after Section 4 for the original 4-item
# comparison that documents WHY it was dropped.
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
      edu_num==1 ~ "EQF1 Primary",
      edu_num==2 ~ "EQF2 Lower secondary",
      edu_num==3 ~ "EQF3 Upper secondary",
      edu_num==4 ~ "EQF4 Post-secondary",
      edu_num==5 ~ "EQF5 Short-cycle higher",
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
    aacr_M        = round(mean(aacr, na.rm=TRUE), 2),
    .groups = "drop"
  )
print(demo_by_condition, width=Inf)

# Balance checks
cat("\nANOVA balance checks (p > .05 = balanced):\n")
balance_vars <- c("age","edu_num","news_freq",
                  "familiarity","english_comfort","NFC","pers_importance","aacr","mc3")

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


rs_exp_anova <- aov(prior_rs_control_num ~ condition, data = df_full)
rs_exp_summary <- summary(rs_exp_anova)[[1]]
cat(sprintf("\nBalance ANOVA: F=%.3f, p=%.3f — %s\n",
            rs_exp_summary[["F value"]][1], rs_exp_summary[["Pr(>F)"]][1],
            if_else(rs_exp_summary[["Pr(>F)"]][1] > .05,
                    "conditions balanced on RS experience.",
                    "WARNING: conditions not balanced on RS experience.")))

cat(sprintf("%.1f%% of participants have at least some RS experience.\n",
            100 * mean(df_full$prior_rs_control %in% c("regularly", "sometimes"), na.rm = TRUE)))

rs_by_condition <- df_full %>%
  group_by(condition) %>%
  summarise(M_rs = round(mean(prior_rs_control_num, na.rm = TRUE), 2), .groups = "drop")
lowest_condition <- rs_by_condition$condition[which.min(rs_by_condition$M_rs)]
cat(sprintf("Condition %s has the lowest mean RS experience (M=%.2f), which if anything would attenuate effects in that condition.\n",
            lowest_condition, min(rs_by_condition$M_rs)))
# ============================================================
# SELF-REPORT vs. BEHAVIORAL VALIDATION
# Does MC1 ("did you see explanations?") match actual explanation
# views (n_exp_views > 0)? Does MC2 ("did you remove articles?")
# match actual removals (n_removals > 0)?
# ============================================================

behavioral_validation <- df_full %>%
  select(sid, cond, mc1, mc2, n_exp_views, n_exp_closed, n_removals) %>%
  mutate(
    behaviorally_viewed_exp = n_exp_views > 0,
    behaviorally_removed    = n_removals  > 0,
    
    # MC1 is only meaningful for B/D (explanations available) —
    # for A/C the "correct" self-report is no/notsure regardless
    # of behavior, since there was nothing to view.
    mc1_self_report = case_when(
      cond %in% c("B", "D") & str_to_lower(mc1) == "yes"                ~ "Reported: Yes",
      cond %in% c("B", "D") & str_to_lower(mc1) %in% c("no", "notsure") ~ "Reported: No/Unsure",
      TRUE ~ NA_character_
    ),
    mc2_self_report = case_when(
      cond %in% c("C", "D") & str_to_lower(mc2) == "yes" ~ "Reported: Yes",
      cond %in% c("C", "D") & str_to_lower(mc2) == "no"  ~ "Reported: No",
      TRUE ~ NA_character_
    )
  )

# ---- MC1 vs actual explanation-viewing behavior (B/D only) ----
cat("=== MC1 SELF-REPORT vs. BEHAVIORAL EXPLANATION VIEWING (conditions B/D) ===\n\n")

mc1_validation <- behavioral_validation %>%
  filter(cond %in% c("B", "D"), !is.na(mc1_self_report)) %>%
  mutate(behavior = if_else(behaviorally_viewed_exp, "Behavior: Viewed", "Behavior: Never viewed"))

mc1_crosstab <- mc1_validation %>%
  count(mc1_self_report, behavior) %>%
  pivot_wider(names_from = behavior, values_from = n, values_fill = 0)

cat("Cross-tabulation (n):\n")
print(mc1_crosstab)

# Agreement / mismatch summary
mc1_agree_yes_viewed   <- sum(mc1_validation$mc1_self_report == "Reported: Yes" & mc1_validation$behaviorally_viewed_exp)
mc1_agree_no_notviewed <- sum(mc1_validation$mc1_self_report == "Reported: No/Unsure" & !mc1_validation$behaviorally_viewed_exp)
mc1_false_positive     <- sum(mc1_validation$mc1_self_report == "Reported: Yes" & !mc1_validation$behaviorally_viewed_exp)  # said yes, never viewed
mc1_false_negative     <- sum(mc1_validation$mc1_self_report == "Reported: No/Unsure" & mc1_validation$behaviorally_viewed_exp)  # said no, actually viewed
mc1_n <- nrow(mc1_validation)

cat(sprintf("\nAgreement: %d/%d (%.1f%%)\n",
            mc1_agree_yes_viewed + mc1_agree_no_notviewed, mc1_n,
            100 * (mc1_agree_yes_viewed + mc1_agree_no_notviewed) / mc1_n))
cat(sprintf("  Said Yes, actually viewed (true positive):    %d (%.1f%%)\n",
            mc1_agree_yes_viewed, 100 * mc1_agree_yes_viewed / mc1_n))
cat(sprintf("  Said No/Unsure, never viewed (true negative):  %d (%.1f%%)\n",
            mc1_agree_no_notviewed, 100 * mc1_agree_no_notviewed / mc1_n))
cat(sprintf("  Said Yes, but NEVER viewed (false positive):   %d (%.1f%%)\n",
            mc1_false_positive, 100 * mc1_false_positive / mc1_n))
cat(sprintf("  Said No/Unsure, but DID view (false negative): %d (%.1f%%)\n",
            mc1_false_negative, 100 * mc1_false_negative / mc1_n))

# By condition
cat("\nBy condition:\n")
mc1_validation %>%
  group_by(cond) %>%
  summarise(
    n = n(),
    pct_agree = round(100 * mean(
      (mc1_self_report == "Reported: Yes" & behaviorally_viewed_exp) |
        (mc1_self_report == "Reported: No/Unsure" & !behaviorally_viewed_exp)
    ), 1),
    pct_false_positive = round(100 * mean(mc1_self_report == "Reported: Yes" & !behaviorally_viewed_exp), 1),
    pct_false_negative = round(100 * mean(mc1_self_report == "Reported: No/Unsure" & behaviorally_viewed_exp), 1),
    .groups = "drop"
  ) %>%
  print()

# ---- MC2 vs actual removal behavior (C/D only) ----
cat("\n\n=== MC2 SELF-REPORT vs. BEHAVIORAL REMOVAL (conditions C/D) ===\n\n")

mc2_validation <- behavioral_validation %>%
  filter(cond %in% c("C", "D"), !is.na(mc2_self_report)) %>%
  mutate(behavior = if_else(behaviorally_removed, "Behavior: Removed", "Behavior: Never removed"))

mc2_crosstab <- mc2_validation %>%
  count(mc2_self_report, behavior) %>%
  pivot_wider(names_from = behavior, values_from = n, values_fill = 0)

cat("Cross-tabulation (n):\n")
print(mc2_crosstab)

mc2_agree_yes_removed    <- sum(mc2_validation$mc2_self_report == "Reported: Yes" & mc2_validation$behaviorally_removed)
mc2_agree_no_notremoved  <- sum(mc2_validation$mc2_self_report == "Reported: No" & !mc2_validation$behaviorally_removed)
mc2_false_positive       <- sum(mc2_validation$mc2_self_report == "Reported: Yes" & !mc2_validation$behaviorally_removed)
mc2_false_negative       <- sum(mc2_validation$mc2_self_report == "Reported: No" & mc2_validation$behaviorally_removed)
mc2_n <- nrow(mc2_validation)

cat(sprintf("\nAgreement: %d/%d (%.1f%%)\n",
            mc2_agree_yes_removed + mc2_agree_no_notremoved, mc2_n,
            100 * (mc2_agree_yes_removed + mc2_agree_no_notremoved) / mc2_n))
cat(sprintf("  Said Yes, actually removed (true positive):    %d (%.1f%%)\n",
            mc2_agree_yes_removed, 100 * mc2_agree_yes_removed / mc2_n))
cat(sprintf("  Said No, never removed (true negative):        %d (%.1f%%)\n",
            mc2_agree_no_notremoved, 100 * mc2_agree_no_notremoved / mc2_n))
cat(sprintf("  Said Yes, but NEVER removed (false positive):  %d (%.1f%%)\n",
            mc2_false_positive, 100 * mc2_false_positive / mc2_n))
cat(sprintf("  Said No, but DID remove (false negative):      %d (%.1f%%)\n",
            mc2_false_negative, 100 * mc2_false_negative / mc2_n))

cat("\nBy condition:\n")
mc2_validation %>%
  group_by(cond) %>%
  summarise(
    n = n(),
    pct_agree = round(100 * mean(
      (mc2_self_report == "Reported: Yes" & behaviorally_removed) |
        (mc2_self_report == "Reported: No" & !behaviorally_removed)
    ), 1),
    pct_false_positive = round(100 * mean(mc2_self_report == "Reported: Yes" & !behaviorally_removed), 1),
    pct_false_negative = round(100 * mean(mc2_self_report == "Reported: No" & behaviorally_removed), 1),
    .groups = "drop"
  ) %>%
  print()

# ---- Save ----
write_csv(mc1_validation, paste0(OUTPUT_DIR, "tables/21_mc1_behavioral_validation.csv"))
write_csv(mc2_validation, paste0(OUTPUT_DIR, "tables/21b_mc2_behavioral_validation.csv"))
cat("\nSaved: 21_mc1_behavioral_validation.csv, 21b_mc2_behavioral_validation.csv\n")
# ============================================================
# BRANCHING REASON ITEMS — whyExplanation, whyControl
# Confirmed schema: nested list with mc1_answer/mc2_answer,
# selected (codes), selected_labels (text), other_text (free text)
#
# CORRECTED: reason frequencies are grouped by CODE, not by
# label text. Two respondents in the "Did not see / unsure" branch
# answered in Japanese (私は主に記事そのものを読むことに集中し
# ていました / この機能があることに気づきませんでした); their
# underlying codes (focused_reading / not_notice) are identical to
# the English-language respondents who picked the same options, but
# grouping by label text split them into separate rows and
# undercounted the English labels by 1 each. Grouping by code and
# attaching a single canonical English label via lookup fixes this.
# ============================================================

extract_why_field <- function(raw_vec, key, echo_key) {
  map_dfr(seq_along(raw_vec), function(i) {
    payload <- parse_payload(raw_vec[i])
    obj <- payload[[key]]
    
    if (is.null(obj)) {
      return(tibble(
        row_id = i, mc_echo = NA_character_,
        selected_codes = NA_character_,
        selected_labels = NA_character_,
        other_text = NA_character_
      ))
    }
    
    codes  <- obj[["selected"]]
    labels <- obj[["selected_labels"]]
    other  <- obj[["other_text"]]
    echo   <- obj[[echo_key]]
    
    tibble(
      row_id = i,
      mc_echo = if (is.null(echo) || length(echo) == 0) NA_character_ else echo,
      selected_codes  = if (is.null(codes)  || length(codes)  == 0) NA_character_ else paste(codes,  collapse = "; "),
      selected_labels = if (is.null(labels) || length(labels) == 0) NA_character_ else paste(labels, collapse = "; "),
      other_text = if (is.null(other) || length(other) == 0) NA_character_ else other
    )
  })
}

why_explanation_extracted <- extract_why_field(survey_events$raw, "whyExplanation", "mc1_answer")
why_control_extracted     <- extract_why_field(survey_events$raw, "whyControl",     "mc2_answer")

why_data <- survey_events %>%
  mutate(row_id = row_number()) %>%
  left_join(why_explanation_extracted, by = "row_id",
            suffix = c("", "_exp")) %>%
  rename(
    why_exp_mc1_echo   = mc_echo,
    why_exp_codes      = selected_codes,
    why_exp_labels     = selected_labels,
    why_exp_other_text = other_text
  ) %>%
  left_join(why_control_extracted, by = "row_id",
            suffix = c("", "_ctrl")) %>%
  rename(
    why_ctrl_mc2_echo   = mc_echo,
    why_ctrl_codes      = selected_codes,
    why_ctrl_labels     = selected_labels,
    why_ctrl_other_text = other_text
  ) %>%
  mutate(
    mc1 = get_str_item(raw, "mc1"),
    mc2 = get_str_item(raw, "mc2"),
    
    # Sanity check: does the echoed mc1/mc2 inside the object match
    # the top-level mc1/mc2 field? Should always agree.
    mc1_echo_mismatch = !is.na(why_exp_mc1_echo) &
      str_to_lower(mc1) != str_to_lower(why_exp_mc1_echo),
    mc2_echo_mismatch = !is.na(why_ctrl_mc2_echo) &
      str_to_lower(mc2) != str_to_lower(why_ctrl_mc2_echo),
    
    why_explanation_branch = case_when(
      !cond %in% c("B", "D")                    ~ NA_character_,
      str_to_lower(mc1) == "yes"                 ~ "Saw explanations (MC1 = yes)",
      str_to_lower(mc1) %in% c("no", "notsure")  ~ "Did not see / unsure (MC1 = no/notsure)",
      TRUE                                       ~ NA_character_
    ),
    why_control_branch = case_when(
      !cond %in% c("C", "D")     ~ NA_character_,
      str_to_lower(mc2) == "yes" ~ "Removed articles (MC2 = yes)",
      str_to_lower(mc2) == "no"  ~ "Did not remove (MC2 = no)",
      TRUE                       ~ NA_character_
    )
  ) %>%
  select(sid, cond, mc1, mc2,
         why_explanation_branch, why_exp_codes, why_exp_labels, why_exp_other_text,
         mc1_echo_mismatch,
         why_control_branch, why_ctrl_codes, why_ctrl_labels, why_ctrl_other_text,
         mc2_echo_mismatch)

# ---- Data-quality check: echo mismatches would indicate a
# frontend/logging bug worth flagging before trusting the branches ----
cat(sprintf("mc1 echo mismatches: %d\n", sum(why_data$mc1_echo_mismatch, na.rm = TRUE)))
cat(sprintf("mc2 echo mismatches: %d\n", sum(why_data$mc2_echo_mismatch, na.rm = TRUE)))

# ---- Response rates by branch ----
report_response_rate <- function(df, branch_col, raw_col, label) {
  df2 <- df %>% filter(!is.na(.data[[branch_col]]))
  summary_tbl <- df2 %>%
    group_by(branch = .data[[branch_col]]) %>%
    summarise(
      n_eligible = n(),
      n_responded = sum(!is.na(.data[[raw_col]])),
      pct_responded = round(100 * n_responded / n_eligible, 1),
      .groups = "drop"
    )
  cat(sprintf("\n%s — response rate by branch:\n", label))
  cat(sprintf("%-45s %10s %10s %10s\n", "Branch", "Eligible", "Responded", "% Resp."))
  cat(paste(rep("-", 78), collapse = ""), "\n")
  for (i in seq_len(nrow(summary_tbl))) {
    r <- summary_tbl[i, ]
    cat(sprintf("%-45s %10d %10d %9.1f%%\n",
                r$branch, r$n_eligible, r$n_responded, r$pct_responded))
  }
  invisible(summary_tbl)
}

resp_explanation <- report_response_rate(why_data, "why_explanation_branch", "why_exp_codes", "whyExplanation")
resp_control     <- report_response_rate(why_data, "why_control_branch",     "why_ctrl_codes", "whyControl")

# ---- Canonical code -> English label lookup ----
# English labels are taken as-is from the data; the two Japanese-only
# instances (focused_reading, not_notice) are translated here so
# every respondent who picked that option — regardless of the
# language they answered in — is grouped and labeled identically.
canonical_reason_labels <- c(
  # whyExplanation codes
  curious                 = "I was curious about why articles were being recommended to me",
  check_sense             = "I wanted to check whether the recommendation made sense to me",
  influence_future        = "I wanted to see if I could influence my future recommendations",
  suspicious              = "I was suspicious about why a particular article was being shown to me",
  no_particular_reason    = "No particular reason",
  other                   = "Other",
  trusted_no_need         = "I trusted the recommendations and didn't feel I needed an explanation",
  not_notice              = "I didn't notice this feature was available",             
  not_useful              = "I didn't think it would be useful to me",
  button_unclear          = "The button didn't seem clear or obvious to me",
  assumed_uninformative   = "I assumed the explanation wouldn't be very informative",
  too_much_effort         = "It seemed like it would take too much time or effort",
  focused_reading         = "I was mainly focused on reading the articles themselves",
  forgot                  = "I forgot the feature was there",
  
  # whyControl codes
  test_change              = "I wanted to see if it would change my recommendations",
  more_control              = "I wanted more control over what I was being shown",
  no_longer_relevant         = "An article I had picked earlier no longer felt relevant",
  curiosity                   = "I clicked it out of curiosity, to see what would happen",
  no_longer_wanted_topic        = "I no longer wanted that topic recommended to me",
  satisfied_as_is                 = "I was satisfied with my recommendations as they were",
  unsure_why_remove                 = "I wasn't sure why I would want to remove something I had already picked myself",
  didnt_want_undo                     = "I didn't want to undo a choice I'd already made",
  worried_worse                         = "I was worried removing something might make my recommendations worse"
)

# ---- Reason frequency, grouped by CODE (locale-stable), with
# canonical English labels attached via lookup ----
summarize_reasons <- function(df, branch_col, code_col, other_col, label, lookup) {
  long_df <- df %>%
    filter(!is.na(.data[[code_col]])) %>%
    separate_rows(!!sym(code_col), sep = "; ") %>%
    rename(reason_code = !!sym(code_col))
  
  n_by_branch <- df %>%
    filter(!is.na(.data[[code_col]])) %>%
    count(branch = .data[[branch_col]], name = "n_respondents")
  
  reason_summary <- long_df %>%
    count(branch = .data[[branch_col]], reason_code, name = "n_selected") %>%
    left_join(n_by_branch, by = "branch") %>%
    mutate(
      reason_label = coalesce(lookup[reason_code], reason_code),
      pct = round(100 * n_selected / n_respondents, 1)
    ) %>%
    arrange(branch, desc(pct))
  
  cat(sprintf("\n%s — reasons selected (%% of respondents in that branch):\n", label))
  for (b in unique(reason_summary$branch)) {
    sub <- reason_summary %>% filter(branch == b)
    n_r <- unique(sub$n_respondents)
    cat(sprintf("\n  %s (n = %d respondents):\n", b, n_r))
    cat(sprintf("  %-70s %6s %8s\n", "Reason", "n", "%"))
    cat(sprintf("  %s\n", paste(rep("-", 86), collapse = "")))
    for (i in seq_len(nrow(sub))) {
      r <- sub[i, ]
      cat(sprintf("  %-70s %6d %7.1f%%\n", r$reason_label, r$n_selected, r$pct))
    }
  }
  
  # Report "other" free-text separately, qualitatively — not
  # counted as a percentage alongside fixed-choice options.
  other_texts <- df %>%
    filter(!is.na(.data[[other_col]])) %>%
    select(sid, cond, branch = .data[[branch_col]], other_text = .data[[other_col]])
  if (nrow(other_texts) > 0) {
    cat(sprintf("\n  'Other' free-text responses (n = %d):\n", nrow(other_texts)))
    for (i in seq_len(nrow(other_texts))) {
      r <- other_texts[i, ]
      cat(sprintf("    [%s, cond %s] %s\n", r$branch, r$cond, r$other_text))
    }
  }
  
  invisible(list(summary = reason_summary, other_text = other_texts))
}

reasons_explanation <- summarize_reasons(
  why_data, "why_explanation_branch", "why_exp_codes", "why_exp_other_text",
  "whyExplanation", canonical_reason_labels)
reasons_control <- summarize_reasons(
  why_data, "why_control_branch", "why_ctrl_codes", "why_ctrl_other_text",
  "whyControl", canonical_reason_labels)

# ---- By-condition breakdown, also grouped by CODE ----
summarize_reasons_by_condition <- function(df, branch_col, code_col, lookup) {
  long_df <- df %>%
    filter(!is.na(.data[[code_col]])) %>%
    separate_rows(!!sym(code_col), sep = "; ") %>%
    rename(reason_code = !!sym(code_col))
  
  n_by_branch_cond <- df %>%
    filter(!is.na(.data[[code_col]])) %>%
    count(branch = .data[[branch_col]], cond, name = "n_respondents")
  
  long_df %>%
    count(branch = .data[[branch_col]], cond, reason_code, name = "n_selected") %>%
    left_join(n_by_branch_cond, by = c("branch", "cond")) %>%
    mutate(
      reason_label = coalesce(lookup[reason_code], reason_code),
      pct = round(100 * n_selected / n_respondents, 1)
    ) %>%
    arrange(branch, cond, desc(pct))
}

reasons_explanation_by_cond <- summarize_reasons_by_condition(
  why_data, "why_explanation_branch", "why_exp_codes", canonical_reason_labels)
reasons_control_by_cond <- summarize_reasons_by_condition(
  why_data, "why_control_branch", "why_ctrl_codes", canonical_reason_labels)

# ---- Save ----
write_csv(resp_explanation,            paste0(OUTPUT_DIR, "tables/17_why_explanation_response_rate.csv"))
write_csv(resp_control,                paste0(OUTPUT_DIR, "tables/17b_why_control_response_rate.csv"))
write_csv(reasons_explanation$summary, paste0(OUTPUT_DIR, "tables/18_why_explanation_reasons_pct.csv"))
write_csv(reasons_control$summary,     paste0(OUTPUT_DIR, "tables/18b_why_control_reasons_pct.csv"))
write_csv(reasons_explanation_by_cond, paste0(OUTPUT_DIR, "tables/19_why_explanation_reasons_by_cond.csv"))
write_csv(reasons_control_by_cond,     paste0(OUTPUT_DIR, "tables/19b_why_control_reasons_by_cond.csv"))
write_csv(reasons_explanation$other_text, paste0(OUTPUT_DIR, "tables/20_why_explanation_other_text.csv"))
write_csv(reasons_control$other_text,     paste0(OUTPUT_DIR, "tables/20b_why_control_other_text.csv"))
saveRDS(why_data, paste0(OUTPUT_DIR, "data/why_data.rds"))

cat("\nSaved: response rates, reason percentages (overall + by condition), other-text responses\n")

# ============================================================
# OPEN FEEDBACK — extraction and response-rate summary
# ============================================================

feedback_data <- survey_events %>%
  mutate(
    feedback = get_str_item(raw, "feedback")
  ) %>%
  select(sid, cond, feedback) %>%
  mutate(
    feedback_given = !is.na(feedback) & str_trim(feedback) != ""
  )

cat(sprintf("Overall feedback response rate: %d / %d (%.1f%%)\n",
            sum(feedback_data$feedback_given),
            nrow(feedback_data),
            100 * mean(feedback_data$feedback_given)))

cat("\nFeedback response rate by condition:\n")
feedback_data %>%
  group_by(cond) %>%
  summarise(
    n = n(),
    n_responded = sum(feedback_given),
    pct = round(100 * mean(feedback_given), 1),
    .groups = "drop"
  ) %>%
  print()

# ---- Print all non-empty feedback, by condition, for review ----
cat("\n=== ALL FEEDBACK RESPONSES ===\n\n")
feedback_data %>%
  filter(feedback_given) %>%
  arrange(cond, sid) %>%
  mutate(anon_id = row_number()) %>%
  {for (i in seq_len(nrow(.))) {
    r <- .[i, ]
    cat(sprintf("[%s | #%d] %s\n\n", r$cond, r$anon_id, r$feedback))
  }}

write_csv(feedback_data %>% filter(feedback_given),
          paste0(OUTPUT_DIR, "tables/21_open_feedback.csv"))
cat(sprintf("\nSaved: %d feedback responses to 21_open_feedback.csv\n",
            sum(feedback_data$feedback_given)))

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

# aacr1/aacr2/aacr3 live in df_full directly (joined from the
# demographics event in Script 01), not in df_items/df_for_items —
# this is a late-added control, never through item-level validation
# before, so report its alpha here for the writeup.
aacr_mat <- df_full %>%
  select(aacr1, aacr2, aacr3) %>%
  as.matrix()

aacr_alpha <- psych::alpha(aacr_mat, check.keys=FALSE)

cat(sprintf("\nAttitude Toward Personalization / aacr (3 items, native 1-5 scale):\n"))
cat(sprintf("  Cronbach alpha = %.3f\n", aacr_alpha$total$raw_alpha))
cat("  Late addition to the instrument — not previously validated.\n")
cat("  Item-total correlations:\n")
print(round(aacr_alpha$item.stats$r.drop, 3))

write_csv(reliability_results,
          paste0(OUTPUT_DIR,"tables/03_reliability.csv"))

# ---- Justification: why a2 was excluded from Agency ----
# AGENCY_ITEMS above already excludes a2, so the composite Agency
# score used everywhere downstream is the 3-item version (a1,a3,a4).
# This block exists purely to document the comparison: original
# 4-item reliability (with a2's own item-total correlation visible)
# vs the 3-item version actually used. Keep this in any writeup that
# reports Agency's psychometrics, since a reader will otherwise
# wonder why Agency is a 3-item scale when the instrument had 4 items.
cat("\n--- Justification: Agency 4-item (original) vs 3-item (used) ---\n\n")

agency_4item_mat <- df_for_items %>%
  select(a1, a2, a3, a4) %>%
  as.matrix()
agency_4item_alpha <- psych::alpha(agency_4item_mat, check.keys = FALSE)

cat("Original 4-item Agency (a1,a2,a3,a4):\n")
cat(sprintf("  Cronbach alpha = %.3f\n", agency_4item_alpha$total$raw_alpha))
cat("  Item-total correlations (a2's poor loading should show here):\n")
print(round(agency_4item_alpha$item.stats$r.drop, 3))

agency_3item_mat <- df_for_items %>%
  select(a1, a3, a4) %>%
  as.matrix()
agency_3item_alpha <- psych::alpha(agency_3item_mat, check.keys = FALSE)

cat(sprintf("\n3-item Agency, a2 excluded (a1,a3,a4) — USED THROUGHOUT PIPELINE:\n"))
cat(sprintf("  Cronbach alpha = %.3f\n", agency_3item_alpha$total$raw_alpha))
cat("  Item-total correlations:\n")
print(round(agency_3item_alpha$item.stats$r.drop, 3))

cat(sprintf("\nAlpha change from dropping a2: %.3f -> %.3f (%s)\n",
            agency_4item_alpha$total$raw_alpha,
            agency_3item_alpha$total$raw_alpha,
            if_else(agency_3item_alpha$total$raw_alpha >= agency_4item_alpha$total$raw_alpha,
                    "improved or unchanged, supports exclusion",
                    "decreased — worth double-checking the exclusion decision")))

write_csv(
  bind_rows(
    tibble(item = c("a1","a2","a3","a4"),
           r_item_total = round(agency_4item_alpha$item.stats$r.drop, 3),
           version = "4-item (original)"),
    tibble(item = c("a1","a3","a4"),
           r_item_total = round(agency_3item_alpha$item.stats$r.drop, 3),
           version = "3-item (used)")
  ),
  paste0(OUTPUT_DIR, "tables/03b_agency_a2_exclusion_justification.csv")
)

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
# 4c. RELIABILITY ANALYSIS — CFA SUBSAMPLE (N = 180)
# Same items/logic as Section 4, but restricted to participants
# who passed both the attention check and MC1 — the sample the
# CFA and SEM are actually estimated on. Reported here so the
# reliability figures match the sample the fit indices/loadings/
# correlations in the CFA writeup come from.
# ============================================================

df_cfa_sample <- df_for_items %>%
  filter(att_pass == TRUE, mc1_pass == TRUE)

cat(sprintf("\nCFA subsample: N = %d\n", nrow(df_cfa_sample)))

cat("\n=== 4c. RELIABILITY ANALYSIS (CFA SUBSAMPLE, N = 180) ===\n\n")

reliability_results_cfa <- map_dfr(names(CONSTRUCT_ITEMS), function(construct) {
  items <- CONSTRUCT_ITEMS[[construct]]
  mat   <- get_item_matrix(df_cfa_sample, items)
  
  alpha_result <- psych::alpha(mat, check.keys = FALSE)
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
  
  tibble(
    Construct    = construct,
    Item         = items,
    Alpha        = round(alpha_val, 3),
    Level        = level,
    Item_Mean    = round(colMeans(mat, na.rm = TRUE), 2),
    Item_SD      = round(apply(mat, 2, sd, na.rm = TRUE), 2),
    ITC          = round(itc, 3),
    Alpha_if_del = round(aid, 3),
    Flag         = if_else(itc < .30, "Consider removing", "OK")
  )
})

write_csv(reliability_results_cfa,
          paste0(OUTPUT_DIR, "tables/03c_reliability_cfa_subsample.csv"))

# ---- Agency 4-item vs 3-item comparison, CFA subsample ----
cat("\n--- Agency 4-item vs 3-item (CFA subsample, N = 180) ---\n\n")

agency_4item_mat_cfa <- df_cfa_sample %>%
  select(a1, a2, a3, a4) %>%
  as.matrix()
agency_4item_alpha_cfa <- psych::alpha(agency_4item_mat_cfa, check.keys = FALSE)

cat("Original 4-item Agency (a1,a2,a3,a4):\n")
cat(sprintf("  Cronbach alpha = %.3f\n", agency_4item_alpha_cfa$total$raw_alpha))

agency_3item_mat_cfa <- df_cfa_sample %>%
  select(a1, a3, a4) %>%
  as.matrix()
agency_3item_alpha_cfa <- psych::alpha(agency_3item_mat_cfa, check.keys = FALSE)

cat(sprintf("\n3-item Agency, a2 excluded (a1,a3,a4):\n"))
cat(sprintf("  Cronbach alpha = %.3f\n", agency_3item_alpha_cfa$total$raw_alpha))

cat(sprintf("\nAlpha change from dropping a2 (CFA subsample): %.3f -> %.3f\n",
            agency_4item_alpha_cfa$total$raw_alpha,
            agency_3item_alpha_cfa$total$raw_alpha))
# ============================================================
# 7c. AVERAGE VARIANCE EXTRACTED — CFA SUBSAMPLE (N = 180)
# ============================================================
cat("\n=== 7c. AVERAGE VARIANCE EXTRACTED (CFA SUBSAMPLE, N = 180) ===\n\n")

cfa_categorical_items <- c(
  "tr1","tr2","tr3","tr4","ss1","ss2","ss3","ss4",
  "t1","t2","t3","a1","a3","a4","pp1","pp2","pp3","pp4","pp5"
)

cfa_model_ave <- '
  trust  =~ tr1 + tr2 + tr3 + tr4
  sat    =~ ss1 + ss2 + ss3 + ss4
  transp =~ t1 + t2 + t3
  agency =~ a1 + a3 + a4
  pers   =~ pp1 + pp2 + pp3 + pp4 + pp5
'

fit_cfa_ave <- lavaan::cfa(
  cfa_model_ave, data = df_cfa_sample,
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

ave_results_cfa <- map_dfr(names(CONSTRUCT_ITEMS), function(construct) {
  items <- CONSTRUCT_ITEMS[[construct]]
  mat   <- get_item_matrix(df_cfa_sample, items)

  loadings <- cfa_loadings %>%
    dplyr::filter(Construct == construct) %>%
    dplyr::pull(est.std)

  ave <- mean(loadings^2)
  alpha_val <- psych::alpha(mat, check.keys = FALSE)$total$raw_alpha

  tibble(
    Construct   = construct,
    K           = length(items),
    Alpha       = round(alpha_val, 3),
    AVE         = round(ave, 3),
    Min_Loading = round(min(loadings), 3),
    Max_Loading = round(max(loadings), 3),
    Status      = if_else(ave >= .50, "OK", "BELOW THRESHOLD")
  )
})

cat("Reliability and AVE summary (CFA subsample, N = 180):\n")
print(ave_results_cfa, n = Inf)

write_csv(ave_results_cfa,
          paste0(OUTPUT_DIR, "tables/06c_ave_summary_cfa_subsample.csv"))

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

cfa_categorical_items_full <- c(
  "tr1","tr2","tr3","tr4","ss1","ss2","ss3","ss4",
  "t1","t2","t3","a1","a3","a4","pp1","pp2","pp3","pp4","pp5"
)

cfa_model_ave_full <- '
  trust  =~ tr1 + tr2 + tr3 + tr4
  sat    =~ ss1 + ss2 + ss3 + ss4
  transp =~ t1 + t2 + t3
  agency =~ a1 + a3 + a4
  pers   =~ pp1 + pp2 + pp3 + pp4 + pp5
'

fit_cfa_ave_full <- lavaan::cfa(
  cfa_model_ave_full, data = df_for_items,
  ordered = cfa_categorical_items_full, std.lv = TRUE, estimator = "WLSMV"
)

cfa_loadings_full <- lavaan::standardizedSolution(fit_cfa_ave_full) %>%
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

  loadings <- cfa_loadings_full %>%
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
# 7c. AVERAGE VARIANCE EXTRACTED — CFA SUBSAMPLE (N = 180)
# ============================================================
cat("\n=== 7c. AVERAGE VARIANCE EXTRACTED (CFA SUBSAMPLE, N = 180) ===\n\n")

cfa_categorical_items <- c(
  "tr1","tr2","tr3","tr4","ss1","ss2","ss3","ss4",
  "t1","t2","t3","a1","a3","a4","pp1","pp2","pp3","pp4","pp5"
)

cfa_model_ave <- '
  trust  =~ tr1 + tr2 + tr3 + tr4
  sat    =~ ss1 + ss2 + ss3 + ss4
  transp =~ t1 + t2 + t3
  agency =~ a1 + a3 + a4
  pers   =~ pp1 + pp2 + pp3 + pp4 + pp5
'

fit_cfa_ave <- lavaan::cfa(
  cfa_model_ave, data = df_cfa_sample,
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

ave_results_cfa <- map_dfr(names(CONSTRUCT_ITEMS), function(construct) {
  items <- CONSTRUCT_ITEMS[[construct]]
  mat   <- get_item_matrix(df_cfa_sample, items)

  loadings <- cfa_loadings %>%
    dplyr::filter(Construct == construct) %>%
    dplyr::pull(est.std)

  ave <- mean(loadings^2)
  alpha_val <- psych::alpha(mat, check.keys = FALSE)$total$raw_alpha

  tibble(
    Construct   = construct,
    K           = length(items),
    Alpha       = round(alpha_val, 3),
    AVE         = round(ave, 3),
    Min_Loading = round(min(loadings), 3),
    Max_Loading = round(max(loadings), 3),
    Status      = if_else(ave >= .50, "OK", "BELOW THRESHOLD")
  )
})

cat("Reliability and AVE summary (CFA subsample, N = 180):\n")
print(ave_results_cfa, n = Inf)

write_csv(ave_results_cfa,
          paste0(OUTPUT_DIR, "tables/06c_ave_summary_cfa_subsample.csv"))

# ---- Side-by-side comparison: full sample vs CFA subsample ----
cat("\n=== SIDE-BY-SIDE: FULL SAMPLE (N=258) vs CFA SUBSAMPLE (N=180) ===\n\n")

alpha_comparison <- ave_results %>%
  select(Construct, Alpha_full = Alpha, AVE_full = AVE) %>%
  left_join(
    ave_results_cfa %>% select(Construct, Alpha_cfa = Alpha, AVE_cfa = AVE),
    by = "Construct"
  )

print(alpha_comparison, n = Inf)
write_csv(alpha_comparison, paste0(OUTPUT_DIR, "tables/06d_alpha_comparison_samples.csv"))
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

cat("RELIABILITY SUMMARY (FULL SAMPLE, N=258 -- NOT the N=180 CFA-subsample figures reported in the paper; see Section 4c above for those):\n")
print(ave_results, n=Inf)

cat(sprintf("\nNFC alpha = %.3f\n", nfc_alpha$total$raw_alpha))
cat(sprintf("aacr alpha = %.3f (late addition, 3 items)\n", aacr_alpha$total$raw_alpha))

cat("\nCONVERGENT VALIDITY:\n")
n_ok <- sum(convergent_results$Status=="OK")
cat(sprintf("  %d/%d items load highest on own construct\n",
            n_ok, nrow(convergent_results)))

cat("\nDISCRIMINANT VALIDITY:\n")
max_r <- max(abs(corr_table$r))
cat(sprintf("  Maximum construct correlation: r = %.3f\n", max_r))
cat(sprintf("  Status: %s\n",
            if_else(max_r < .85, "OK", "CONCERN")))


# ============================================================
# 12. SAVE ALL SUMMARY OBJECTS
# ============================================================
saveRDS(balance_results,     paste0(OUTPUT_DIR,"data/balance_results.rds"))
saveRDS(demographics_summary,paste0(OUTPUT_DIR,"data/demographics_summary.rds"))
saveRDS(reliability_results, paste0(OUTPUT_DIR,"data/reliability.rds"))
saveRDS(aacr_alpha,          paste0(OUTPUT_DIR,"data/aacr_alpha.rds"))
saveRDS(ave_results,         paste0(OUTPUT_DIR,"data/ave_results.rds"))
saveRDS(convergent_results,  paste0(OUTPUT_DIR,"data/convergent_validity.rds"))
saveRDS(construct_corr,      paste0(OUTPUT_DIR,"data/construct_corr.rds"))
saveRDS(construct_summary,   paste0(OUTPUT_DIR,"data/construct_summary.rds"))
saveRDS(item_descriptives,   paste0(OUTPUT_DIR,"data/item_descriptives.rds"))

cat("\n=== Script 02 complete ===\n")
cat("  00_demographics_summary.csv\n")
cat("  01_demographics_by_condition.csv\n")
cat("  01b_balance_checks.csv\n")
cat("  03_manipulation_checks.csv\n")
cat(sprintf("Output directory: %s\n", OUTPUT_DIR))
cat("\nNext: run Script 03 — ANOVA and Pairwise Comparisons\n")
