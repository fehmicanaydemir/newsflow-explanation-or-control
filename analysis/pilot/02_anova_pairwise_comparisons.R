# ============================================================
# Script 03 — ANOVA, Factorial Effects, and Pairwise Comparisons
# NewsFlow XAI Study
# ============================================================

# ---- 0. PACKAGES ----
required_packages <- c(
  "tidyverse",
  "car",
  "effectsize"
)

missing_packages <- required_packages[
  !vapply(required_packages, requireNamespace, logical(1), quietly = TRUE)
]

if (length(missing_packages) > 0) {
  stop(
    "Missing required package(s): ",
    paste(missing_packages, collapse = ", "),
    ". Install them before running this script."
  )
}

suppressPackageStartupMessages({
  library(tidyverse)
  library(car)
  library(effectsize)
})

# ============================================================
# 1. PATHS AND DATA
# ============================================================

# Project root detection:
# 1) first command-line argument, if supplied;
# 2) NEWSFLOW_PROJECT_DIR environment variable, if set;
# 3) current working directory;
# 4) parent directories of the above.
#
# A valid project root must contain:
#   data/df_full.rds
#   data/df_mc.rds
#   data/df_att.rds

args <- commandArgs(trailingOnly = TRUE)

project_dir_env <- Sys.getenv(
  "NEWSFLOW_PROJECT_DIR",
  unset = ""
)

starting_dirs <- c(
  if (length(args) >= 1 && nzchar(args[[1]])) args[[1]] else NULL,
  if (nzchar(project_dir_env)) project_dir_env else NULL,
  getwd()
)

starting_dirs <- unique(starting_dirs)

get_parent_dirs <- function(path) {
  path <- normalizePath(
    path,
    winslash = "/",
    mustWork = FALSE
  )
  
  dirs <- character()
  
  repeat {
    dirs <- c(dirs, path)
    
    parent <- dirname(path)
    
    if (identical(parent, path)) {
      break
    }
    
    path <- parent
  }
  
  unique(dirs)
}

candidate_roots <- unique(
  unlist(
    lapply(
      starting_dirs,
      get_parent_dirs
    )
  )
)

required_filenames <- c(
  "df_full.rds",
  "df_mc.rds",
  "df_att.rds"
)

has_required_data <- function(root) {
  all(
    file.exists(
      file.path(
        root,
        "data",
        required_filenames
      )
    )
  )
}

valid_roots <- candidate_roots[
  vapply(
    candidate_roots,
    has_required_data,
    logical(1)
  )
]

if (length(valid_roots) == 0) {
  stop(
    paste0(
      "Could not locate the NewsFlow project root automatically.\n\n",
      "Expected a data/ folder containing:\n",
      "  - df_full.rds\n",
      "  - df_mc.rds\n",
      "  - df_att.rds\n\n",
      "Current working directory:\n",
      "  ", getwd(), "\n\n",
      "Set NEWSFLOW_PROJECT_DIR, pass the project directory as the first ",
      "command-line argument, or run the script from the project root."
    )
  )
}

PROJECT_DIR <- normalizePath(
  valid_roots[[1]],
  winslash = "/",
  mustWork = TRUE
)

DATA_DIR   <- file.path(PROJECT_DIR, "data")
TABLE_DIR  <- file.path(PROJECT_DIR, "tables")
FIGURE_DIR <- file.path(PROJECT_DIR, "figures")

dir.create(
  TABLE_DIR,
  showWarnings = FALSE,
  recursive = TRUE
)

dir.create(
  FIGURE_DIR,
  showWarnings = FALSE,
  recursive = TRUE
)

required_files <- c(
  df_full = file.path(DATA_DIR, "df_full.rds"),
  df_mc   = file.path(DATA_DIR, "df_mc.rds"),
  df_att  = file.path(DATA_DIR, "df_att.rds")
)

missing_files <- required_files[
  !file.exists(required_files)
]

if (length(missing_files) > 0) {
  stop(
    "Missing required data file(s):\n",
    paste(
      sprintf("  - %s", missing_files),
      collapse = "\n"
    )
  )
}

df_full <- readRDS(
  required_files[["df_full"]]
)

df_mc <- readRDS(
  required_files[["df_mc"]]
)

df_att <- readRDS(
  required_files[["df_att"]]
)

cat("Script 03 — ANOVA, Factorial Effects, and Pairwise Comparisons\n")
cat("=============================================================\n")
cat(sprintf("Project directory:  %s\n", PROJECT_DIR))
cat(sprintf("Full sample:        N = %d\n", nrow(df_full)))
cat(sprintf("MC1 filtered:       N = %d\n", nrow(df_mc)))
cat(sprintf("Attention filtered: N = %d\n\n", nrow(df_att)))

# ============================================================
# 2. CONFIGURATION AND VALIDATION
# ============================================================

CONSTRUCT_LIST <- c(
  "Trust",
  "Satisfaction",
  "Transparency",
  "Agency",
  "Personalisation"
)

CONDITIONS <- c("A", "B", "C", "D")

COND_LABELS <- c(
  "A" = "Baseline",
  "B" = "Explanations",
  "C" = "Control",
  "D" = "Both"
)

CONDITION_COLORS <- c(
  "Baseline"     = "#9ecae1",
  "Explanations" = "#3182bd",
  "Control"      = "#fdae6b",
  "Both"         = "#e6550d"
)

required_columns <- c(
  "condition",
  CONSTRUCT_LIST
)

validate_data <- function(df, object_name) {
  missing_cols <- setdiff(required_columns, names(df))
  if (length(missing_cols) > 0) {
    stop(
      object_name,
      " is missing required column(s): ",
      paste(missing_cols, collapse = ", ")
    )
  }
  
  observed_conditions <- unique(as.character(df$condition))
  
  unexpected_conditions <- setdiff(
    observed_conditions,
    CONDITIONS
  )
  
  if (length(unexpected_conditions) > 0) {
    stop(
      object_name,
      " contains unexpected condition value(s): ",
      paste(unexpected_conditions, collapse = ", ")
    )
  }
  
  missing_conditions <- setdiff(CONDITIONS, observed_conditions)
  
  if (length(missing_conditions) > 0) {
    stop(
      object_name,
      " is missing experimental condition(s): ",
      paste(missing_conditions, collapse = ", ")
    )
  }
  
  invisible(TRUE)
}

validate_data(df_full, "df_full")
validate_data(df_mc,   "df_mc")
validate_data(df_att,  "df_att")

# Experimental design mapping. This is study-design configuration, not
# hardcoded statistical output. Deriving the factorial indicators from
# condition ensures the coding used here cannot disagree with stale columns
# stored in an RDS file.
CONDITION_DESIGN <- tibble(
  condition = CONDITIONS,
  explanation = c(0L, 1L, 0L, 1L),
  control_iv  = c(0L, 0L, 1L, 1L)
)

prepare_data <- function(df) {
  df %>%
    mutate(condition = as.character(condition)) %>%
    select(-any_of(c(
      "explanation",
      "control_iv",
      "exp_factor",
      "ctrl_factor"
    ))) %>%
    left_join(CONDITION_DESIGN, by = "condition") %>%
    mutate(
      condition = factor(condition, levels = CONDITIONS),
      exp_factor = factor(
        explanation,
        levels = c(0L, 1L),
        labels = c("No Explanation", "Explanation")
      ),
      ctrl_factor = factor(
        control_iv,
        levels = c(0L, 1L),
        labels = c("No Control", "Control")
      )
    )
}

df_full <- prepare_data(df_full)
df_mc   <- prepare_data(df_mc)
df_att  <- prepare_data(df_att)

if (anyNA(df_full$explanation) || anyNA(df_full$control_iv)) {
  stop("Failed to derive factorial indicators for one or more full-sample rows.")
}

if (nlevels(df_full$exp_factor) != 2L) {
  stop("exp_factor must have exactly two levels in df_full.")
}

if (nlevels(df_full$ctrl_factor) != 2L) {
  stop("ctrl_factor must have exactly two levels in df_full.")
}

theme_newsflow <- theme_bw() +
  theme(
    text             = element_text(family = "sans", size = 11),
    axis.title       = element_text(size = 11),
    axis.text        = element_text(size = 10),
    legend.title     = element_text(size = 10),
    legend.text      = element_text(size = 10),
    strip.text       = element_text(size = 10, face = "bold"),
    panel.grid.minor = element_blank(),
    plot.title       = element_text(size = 12, face = "bold"),
    plot.subtitle    = element_text(size = 10, color = "grey40")
  )

p_symbol <- function(p) {
  case_when(
    is.na(p)   ~ "",
    p < .001   ~ "***",
    p < .01    ~ "**",
    p < .05    ~ "*",
    p < .10    ~ ".",
    TRUE       ~ ""
  )
}

format_p <- function(p, digits = 3) {
  ifelse(
    is.na(p),
    NA_character_,
    ifelse(
      p < 10^(-digits),
      paste0("<.", paste(rep("0", digits - 1), collapse = ""), "1"),
      sub("^0", "", sprintf(paste0("%.", digits, "f"), p))
    )
  )
}

write_results_csv <- function(df, filename, digits = 6) {
  out <- df %>%
    mutate(
      across(
        where(is.numeric),
        ~ round(.x, digits = digits)
      )
    )
  
  readr::write_csv(out, file.path(TABLE_DIR, filename))
}

# ============================================================
# 3. HELPERS
# ============================================================

cohens_d_manual <- function(x, y) {
  x <- x[is.finite(x)]
  y <- y[is.finite(y)]
  
  nx <- length(x)
  ny <- length(y)
  
  if (nx < 2L || ny < 2L) {
    return(NA_real_)
  }
  
  vx <- stats::var(x)
  vy <- stats::var(y)
  
  pooled_sd <- sqrt(
    ((nx - 1) * vx + (ny - 1) * vy) /
      (nx + ny - 2)
  )
  
  if (!is.finite(pooled_sd) || pooled_sd == 0) {
    return(NA_real_)
  }
  
  (mean(x) - mean(y)) / pooled_sd
}

run_oneway_anova <- function(df, sample_label) {
  map_dfr(CONSTRUCT_LIST, function(construct) {
    fit <- aov(
      reformulate("condition", response = construct),
      data = df
    )
    
    s <- summary(fit)[[1]]
    
    F_val <- unname(s[["F value"]][1])
    p_val <- unname(s[["Pr(>F)"]][1])
    df_b  <- unname(s[["Df"]][1])
    df_w  <- unname(s[["Df"]][2])
    SS_b  <- unname(s[["Sum Sq"]][1])
    SS_w  <- unname(s[["Sum Sq"]][2])
    
    eta2 <- SS_b / (SS_b + SS_w)
    
    tibble(
      Sample = sample_label,
      Construct = construct,
      df_b = df_b,
      df_w = df_w,
      F = F_val,
      p = p_val,
      eta2 = eta2,
      sig = p_symbol(p_val),
      interpretation = case_when(
        eta2 >= .14 ~ "Large",
        eta2 >= .06 ~ "Medium",
        eta2 >= .01 ~ "Small",
        TRUE        ~ "Negligible"
      )
    )
  })
}

pairwise_for_construct <- function(df, construct) {
  pairs <- list(
    c("D", "A"),
    c("D", "B"),
    c("D", "C"),
    c("B", "A"),
    c("C", "A"),
    c("B", "C")
  )
  
  map_dfr(pairs, function(pair) {
    g1 <- df %>%
      filter(condition == pair[1]) %>%
      pull(all_of(construct))
    g1 <- g1[is.finite(g1)]
    
    g2 <- df %>%
      filter(condition == pair[2]) %>%
      pull(all_of(construct))
    g2 <- g2[is.finite(g2)]
    
    tt <- t.test(g1, g2, var.equal = FALSE)
    
    tibble(
      Construct  = construct,
      Comparison = paste0(pair[1], " vs ", pair[2]),
      n1         = length(g1),
      n2         = length(g2),
      M1         = mean(g1),
      M2         = mean(g2),
      Diff       = mean(g1) - mean(g2),
      t          = unname(tt$statistic),
      df_t       = unname(tt$parameter),
      p          = unname(tt$p.value),
      d          = cohens_d_manual(g1, g2),
      sig        = p_symbol(unname(tt$p.value))
    )
  })
}

run_marginal_effect_sizes <- function(df) {
  map_dfr(CONSTRUCT_LIST, function(construct) {
    exp_yes <- df %>%
      filter(explanation == 1) %>%
      pull(all_of(construct))
    
    exp_no <- df %>%
      filter(explanation == 0) %>%
      pull(all_of(construct))
    
    ctrl_yes <- df %>%
      filter(control_iv == 1) %>%
      pull(all_of(construct))
    
    ctrl_no <- df %>%
      filter(control_iv == 0) %>%
      pull(all_of(construct))
    
    tibble(
      Construct = construct,
      Exp_yes_M = mean(exp_yes, na.rm = TRUE),
      Exp_no_M  = mean(exp_no, na.rm = TRUE),
      Exp_diff  = mean(exp_yes, na.rm = TRUE) -
        mean(exp_no, na.rm = TRUE),
      Exp_d = cohens_d_manual(exp_yes, exp_no),
      Ctrl_yes_M = mean(ctrl_yes, na.rm = TRUE),
      Ctrl_no_M  = mean(ctrl_no, na.rm = TRUE),
      Ctrl_diff  = mean(ctrl_yes, na.rm = TRUE) -
        mean(ctrl_no, na.rm = TRUE),
      Ctrl_d = cohens_d_manual(ctrl_yes, ctrl_no)
    )
  })
}

run_factorial_anova_type3 <- function(df, sample_label) {
  # Work on a local copy to avoid changing factor contrasts elsewhere.
  dat <- df
  
  contrasts(dat$exp_factor)  <- contr.sum(nlevels(dat$exp_factor))
  contrasts(dat$ctrl_factor) <- contr.sum(nlevels(dat$ctrl_factor))
  
  map_dfr(CONSTRUCT_LIST, function(construct) {
    fit <- lm(
      reformulate(
        c("exp_factor", "ctrl_factor", "exp_factor:ctrl_factor"),
        response = construct
      ),
      data = dat
    )
    
    tab <- car::Anova(fit, type = 3)
    
    residual_row <- "Residuals"
    exp_row      <- "exp_factor"
    ctrl_row     <- "ctrl_factor"
    int_row      <- "exp_factor:ctrl_factor"
    
    required_rows <- c(
      exp_row,
      ctrl_row,
      int_row,
      residual_row
    )
    
    missing_rows <- setdiff(required_rows, rownames(tab))
    
    if (length(missing_rows) > 0) {
      stop(
        "Could not find expected Type III ANOVA row(s) for ",
        construct,
        ": ",
        paste(missing_rows, collapse = ", ")
      )
    }
    
    SS_error <- unname(tab[residual_row, "Sum Sq"])
    df_error <- unname(tab[residual_row, "Df"])
    
    extract_effect <- function(row_name) {
      SS_effect <- unname(tab[row_name, "Sum Sq"])
      df_effect <- unname(tab[row_name, "Df"])
      F_value   <- unname(tab[row_name, "F value"])
      p_value   <- unname(tab[row_name, "Pr(>F)"])
      
      eta_p2 <- SS_effect / (SS_effect + SS_error)
      
      list(
        df_num = df_effect,
        df_den = df_error,
        F = F_value,
        p = p_value,
        eta_p2 = eta_p2,
        sig = p_symbol(p_value)
      )
    }
    
    exp_effect  <- extract_effect(exp_row)
    ctrl_effect <- extract_effect(ctrl_row)
    int_effect  <- extract_effect(int_row)
    
    tibble(
      Sample = sample_label,
      Construct = construct,
      
      Exp_df_num = exp_effect$df_num,
      Exp_df_den = exp_effect$df_den,
      Exp_F      = exp_effect$F,
      Exp_p      = exp_effect$p,
      Exp_eta_p2 = exp_effect$eta_p2,
      Exp_sig    = exp_effect$sig,
      
      Ctrl_df_num = ctrl_effect$df_num,
      Ctrl_df_den = ctrl_effect$df_den,
      Ctrl_F      = ctrl_effect$F,
      Ctrl_p      = ctrl_effect$p,
      Ctrl_eta_p2 = ctrl_effect$eta_p2,
      Ctrl_sig    = ctrl_effect$sig,
      
      Int_df_num = int_effect$df_num,
      Int_df_den = int_effect$df_den,
      Int_F      = int_effect$F,
      Int_p      = int_effect$p,
      Int_eta_p2 = int_effect$eta_p2,
      Int_sig    = int_effect$sig
    )
  })
}

cohens_d_with_ci <- function(x, y, ci = 0.95) {
  x <- x[is.finite(x)]
  y <- y[is.finite(y)]
  
  if (length(x) < 2L || length(y) < 2L) {
    return(
      tibble(
        d = NA_real_,
        CI_low = NA_real_,
        CI_high = NA_real_
      )
    )
  }
  
  eff <- effectsize::cohens_d(
    x,
    y,
    pooled_sd = TRUE,
    ci = ci
  )
  
  if (!all(c("Cohens_d", "CI_low", "CI_high") %in% names(eff))) {
    stop(
      "Unexpected output from effectsize::cohens_d(). ",
      "Expected Cohens_d, CI_low, and CI_high columns."
    )
  }
  
  tibble(
    d = unname(eff$Cohens_d[1]),
    CI_low = unname(eff$CI_low[1]),
    CI_high = unname(eff$CI_high[1])
  )
}

# ============================================================
# 4. NORMALITY CHECKS — ONE-WAY ANOVA RESIDUALS
# ============================================================

cat("=== 4. NORMALITY CHECKS: ONE-WAY ANOVA RESIDUALS ===\n\n")

normality_results <- map_dfr(CONSTRUCT_LIST, function(construct) {
  fit <- lm(
    reformulate("condition", response = construct),
    data = df_full
  )
  
  model_residuals <- residuals(fit)
  sw <- shapiro.test(model_residuals)
  
  qq_df <- tibble(
    residual = rstandard(fit)
  )
  
  p_qq <- ggplot(qq_df, aes(sample = residual)) +
    stat_qq() +
    stat_qq_line() +
    labs(
      title = paste("Q-Q plot of residuals:", construct),
      x = "Theoretical quantiles",
      y = "Standardized residuals"
    ) +
    theme_newsflow
  
  ggsave(
    filename = file.path(
      FIGURE_DIR,
      paste0("qq_", tolower(construct), ".png")
    ),
    plot = p_qq,
    width = 5,
    height = 4,
    dpi = 300
  )
  
  std_residuals <- rstandard(fit)
  
  tibble(
    Construct = construct,
    SW_W_residuals = unname(sw$statistic),
    SW_p_residuals = unname(sw$p.value),
    max_abs_std_residual = max(abs(std_residuals), na.rm = TRUE),
    n_abs_std_residual_gt3 = sum(abs(std_residuals) > 3, na.rm = TRUE)
  )
})

print(
  normality_results %>%
    mutate(
      SW_W_residuals = round(SW_W_residuals, 3),
      SW_p_residuals = format_p(SW_p_residuals),
      max_abs_std_residual = round(max_abs_std_residual, 3)
    ),
  n = Inf
)

cat(
  "\nInterpret Shapiro-Wilk tests together with the Q-Q plots; ",
  "p > .05 is not proof of normality.\n\n",
  sep = ""
)

write_results_csv(
  normality_results,
  "09a_normality_residuals.csv"
)

# ============================================================
# 5. ONE-WAY ANOVA — FOUR CONDITIONS
# ============================================================

cat(sprintf(
  "=== 5. ONE-WAY ANOVA (FULL SAMPLE, N=%d) ===\n\n",
  nrow(df_full)
))

anova_full <- run_oneway_anova(
  df_full,
  sprintf("Full (N=%d)", nrow(df_full))
)

anova_mc <- run_oneway_anova(
  df_mc,
  sprintf("MC1 filtered (N=%d)", nrow(df_mc))
)

anova_att <- run_oneway_anova(
  df_att,
  sprintf("ATT filtered (N=%d)", nrow(df_att))
)

cat("Full-sample one-way ANOVA results:\n")
print(
  anova_full %>%
    transmute(
      Construct,
      df = paste0(df_b, ", ", df_w),
      F = round(F, 3),
      p = format_p(p),
      eta2 = round(eta2, 3),
      Effect = interpretation
    ),
  n = Inf
)

anova_combined <- bind_rows(
  anova_full,
  anova_mc,
  anova_att
)

write_results_csv(
  anova_combined,
  "09_anova_results.csv"
)

# ============================================================
# 6. TUKEY HSD POST-HOC COMPARISONS
# ============================================================

cat("\n=== 6. TUKEY HSD POST-HOC COMPARISONS ===\n\n")

tukey_results <- map_dfr(CONSTRUCT_LIST, function(construct) {
  fit <- aov(
    reformulate("condition", response = construct),
    data = df_full
  )
  
  tukey <- TukeyHSD(fit, "condition")$condition
  
  as_tibble(tukey, rownames = "Comparison") %>%
    transmute(
      Construct = construct,
      Comparison,
      diff = diff,
      lwr = lwr,
      upr = upr,
      p_tukey = `p adj`,
      sig = p_symbol(`p adj`)
    )
})

key_tukey <- tukey_results %>%
  filter(Comparison %in% c("D-A", "D-B", "D-C"))

cat("Key Tukey HSD comparisons:\n")
print(
  key_tukey %>%
    mutate(
      across(c(diff, lwr, upr), ~ round(.x, 3)),
      p_tukey = format_p(p_tukey)
    ),
  n = Inf
)

write_results_csv(
  tukey_results,
  "09b_tukey_hsd.csv"
)

saveRDS(
  tukey_results,
  file.path(DATA_DIR, "tukey_results.rds")
)

# ============================================================
# 7. LEVENE TEST — HOMOGENEITY OF VARIANCE
# ============================================================

cat("\n=== 7. LEVENE TEST FOR HOMOGENEITY OF VARIANCE ===\n\n")

levene_results <- map_dfr(CONSTRUCT_LIST, function(construct) {
  lev <- car::leveneTest(
    reformulate("condition", response = construct),
    data = df_full,
    center = median
  )
  
  F_value <- unname(lev[["F value"]][1])
  p_value <- unname(lev[["Pr(>F)"]][1])
  
  tibble(
    Construct = construct,
    F_Levene = F_value,
    p_Levene = p_value,
    Note = if_else(
      p_value < .05,
      "Heterogeneous — consider Welch ANOVA or robust methods",
      "No evidence of variance heterogeneity"
    )
  )
})

print(
  levene_results %>%
    mutate(
      F_Levene = round(F_Levene, 3),
      p_Levene = format_p(p_Levene)
    ),
  n = Inf
)

write_results_csv(
  levene_results,
  "10_levene_tests.csv"
)

# ============================================================
# 8. DESCRIPTIVE MARGINAL EFFECT SIZES
# ============================================================

cat("\n=== 8. DESCRIPTIVE MARGINAL EFFECT SIZES ===\n\n")

marginal_effect_sizes <- run_marginal_effect_sizes(df_full)

print(
  marginal_effect_sizes %>%
    mutate(
      across(where(is.numeric), ~ round(.x, 3))
    ),
  n = Inf
)

write_results_csv(
  marginal_effect_sizes,
  "11_marginal_effect_sizes.csv"
)

# ============================================================
# 9. WELCH PAIRWISE COMPARISONS
#    Secondary/sensitivity analysis; Tukey HSD remains primary.
# ============================================================

cat("\n=== 9. WELCH PAIRWISE COMPARISONS ===\n\n")

pairwise_full <- map_dfr(
  CONSTRUCT_LIST,
  ~ pairwise_for_construct(df_full, .x)
)

pairwise_mc <- map_dfr(
  CONSTRUCT_LIST,
  ~ pairwise_for_construct(df_mc, .x)
)

pairwise_att <- map_dfr(
  CONSTRUCT_LIST,
  ~ pairwise_for_construct(df_att, .x)
)

key_comparisons <- c(
  "D vs A",
  "D vs B",
  "D vs C"
)

cat("Key Welch pairwise comparisons (full sample):\n")
print(
  pairwise_full %>%
    filter(Comparison %in% key_comparisons) %>%
    mutate(
      across(c(M1, M2, Diff, t, df_t, d), ~ round(.x, 3)),
      p = format_p(p)
    ),
  n = Inf
)

pairwise_combined <- bind_rows(
  pairwise_full %>%
    mutate(Sample = sprintf("Full (N=%d)", nrow(df_full))),
  pairwise_mc %>%
    mutate(Sample = sprintf("MC1 filtered (N=%d)", nrow(df_mc))),
  pairwise_att %>%
    mutate(Sample = sprintf("ATT filtered (N=%d)", nrow(df_att)))
)

write_results_csv(
  pairwise_combined,
  "12_pairwise_comparisons.csv"
)

# ============================================================
# 10. BENJAMINI-HOCHBERG FDR CORRECTION
#     Applied within each construct across all six unadjusted
#     Welch pairwise comparisons.
# ============================================================

cat("\n=== 10. FDR-CORRECTED WELCH PAIRWISE COMPARISONS ===\n\n")

pairwise_fdr <- pairwise_full %>%
  group_by(Construct) %>%
  mutate(
    p_fdr = p.adjust(p, method = "BH"),
    sig_fdr = p_symbol(p_fdr)
  ) %>%
  ungroup()

cat("Key FDR-corrected comparisons:\n")
print(
  pairwise_fdr %>%
    filter(Comparison %in% key_comparisons) %>%
    transmute(
      Construct,
      Comparison,
      Diff = round(Diff, 3),
      p_unadjusted = format_p(p),
      p_fdr = format_p(p_fdr),
      sig_fdr
    ),
  n = Inf
)

write_results_csv(
  pairwise_fdr,
  "13_pairwise_fdr.csv"
)

# ============================================================
# 11. FACTORIAL 2 x 2 ANOVA — TYPE III SUMS OF SQUARES
# ============================================================

cat("\n=== 11. FACTORIAL 2 x 2 ANOVA: TYPE III ===\n\n")

factorial_results <- run_factorial_anova_type3(
  df_full,
  sprintf("Full (N=%d)", nrow(df_full))
)

print(
  factorial_results %>%
    transmute(
      Construct,
      
      Exp_F = round(Exp_F, 3),
      Exp_p = format_p(Exp_p),
      Exp_eta_p2 = round(Exp_eta_p2, 3),
      
      Ctrl_F = round(Ctrl_F, 3),
      Ctrl_p = format_p(Ctrl_p),
      Ctrl_eta_p2 = round(Ctrl_eta_p2, 3),
      
      Int_F = round(Int_F, 3),
      Int_p = format_p(Int_p),
      Int_eta_p2 = round(Int_eta_p2, 3)
    ),
  n = Inf
)

write_results_csv(
  factorial_results,
  "14_factorial_anova_type3.csv"
)

# ============================================================
# 12. CONSOLIDATED EFFECT-SIZE TABLE
# ============================================================

cat("\n=== 12. CONSOLIDATED EFFECT-SIZE TABLE ===\n\n")

da_welch <- pairwise_full %>%
  filter(Comparison == "D vs A") %>%
  select(
    Construct,
    DA_diff = Diff,
    DA_d = d,
    DA_welch_p = p
  )

da_tukey <- tukey_results %>%
  filter(Comparison == "D-A") %>%
  select(
    Construct,
    DA_tukey_diff = diff,
    DA_tukey_lwr = lwr,
    DA_tukey_upr = upr,
    DA_tukey_p = p_tukey
  )

da_fdr <- pairwise_fdr %>%
  filter(Comparison == "D vs A") %>%
  select(
    Construct,
    DA_fdr_p = p_fdr
  )

effect_size_table <- anova_full %>%
  select(
    Construct,
    ANOVA_F = F,
    ANOVA_p = p,
    ANOVA_eta2 = eta2,
    ANOVA_effect = interpretation
  ) %>%
  left_join(
    marginal_effect_sizes %>%
      select(
        Construct,
        Exp_d,
        Ctrl_d
      ),
    by = "Construct"
  ) %>%
  left_join(
    factorial_results %>%
      select(
        Construct,
        Exp_p,
        Exp_eta_p2,
        Ctrl_p,
        Ctrl_eta_p2,
        Int_p,
        Int_eta_p2
      ),
    by = "Construct"
  ) %>%
  left_join(
    da_welch,
    by = "Construct"
  ) %>%
  left_join(
    da_tukey,
    by = "Construct"
  ) %>%
  left_join(
    da_fdr,
    by = "Construct"
  )

print(
  effect_size_table %>%
    mutate(
      across(
        where(is.numeric),
        ~ round(.x, 3)
      )
    ),
  n = Inf
)

write_results_csv(
  effect_size_table,
  "11b_effect_sizes.csv"
)

# ============================================================
# 13. ADDITIVE PREDICTION CHECK
#     Descriptive/exploratory only.
# ============================================================

cat("\n=== 13. ADDITIVE PREDICTION CHECK ===\n\n")

additive_check <- map_dfr(CONSTRUCT_LIST, function(construct) {
  means <- df_full %>%
    group_by(condition) %>%
    summarise(
      M = mean(.data[[construct]], na.rm = TRUE),
      .groups = "drop"
    )
  
  get_mean <- function(cond) {
    means %>%
      filter(condition == cond) %>%
      pull(M)
  }
  
  M_A <- get_mean("A")
  M_B <- get_mean("B")
  M_C <- get_mean("C")
  M_D <- get_mean("D")
  
  additive_pred <- M_B + M_C - M_A
  synergy <- M_D - additive_pred
  
  tibble(
    Construct = construct,
    M_A = M_A,
    M_B = M_B,
    M_C = M_C,
    M_D = M_D,
    Additive_pred = additive_pred,
    Synergy = synergy,
    Direction = if_else(
      synergy > 0,
      "D above additive prediction",
      "D at or below additive prediction"
    )
  )
})

print(
  additive_check %>%
    mutate(
      across(
        c(M_A, M_B, M_C, M_D, Additive_pred, Synergy),
        ~ round(.x, 3)
      )
    ),
  n = Inf
)

write_results_csv(
  additive_check,
  "15_additive_check.csv"
)

# ============================================================
# 14. SENSITIVITY ANALYSES
# ============================================================

cat("\n=== 14. SENSITIVITY ANALYSES ===\n\n")

sensitivity_anova <- bind_rows(
  anova_full,
  anova_mc,
  anova_att
)

cat("One-way ANOVA results across analysis samples:\n")
print(
  sensitivity_anova %>%
    transmute(
      Sample,
      Construct,
      F = round(F, 3),
      p = format_p(p),
      eta2 = round(eta2, 3)
    ),
  n = Inf
)

sensitivity_DA <- bind_rows(
  pairwise_full %>%
    filter(Comparison == "D vs A") %>%
    mutate(Sample = sprintf("Full (N=%d)", nrow(df_full))),
  pairwise_mc %>%
    filter(Comparison == "D vs A") %>%
    mutate(Sample = sprintf("MC1 filtered (N=%d)", nrow(df_mc))),
  pairwise_att %>%
    filter(Comparison == "D vs A") %>%
    mutate(Sample = sprintf("ATT filtered (N=%d)", nrow(df_att)))
)

cat("\nD vs A Welch comparisons across analysis samples:\n")
print(
  sensitivity_DA %>%
    transmute(
      Sample,
      Construct,
      Diff = round(Diff, 3),
      d = round(d, 3),
      p = format_p(p)
    ),
  n = Inf
)

write_results_csv(
  sensitivity_anova,
  "16_sensitivity_anova.csv"
)

write_results_csv(
  sensitivity_DA,
  "16b_sensitivity_DA.csv"
)

# ============================================================
# 15. HYPOTHESIS EVALUATION
#     Inferential verdicts use the Type III factorial ANOVA.
# ============================================================

cat("\n=== 15. HYPOTHESIS EVALUATION ===\n\n")

get_factorial_row <- function(construct) {
  factorial_results %>%
    filter(Construct == construct)
}

get_marginal_row <- function(construct) {
  marginal_effect_sizes %>%
    filter(Construct == construct)
}

print_factorial_effect <- function(
    construct,
    effect = c("Explanation", "Control", "Interaction")
) {
  effect <- match.arg(effect)
  
  f <- get_factorial_row(construct)
  m <- get_marginal_row(construct)
  
  if (nrow(f) != 1L) {
    stop("Expected exactly one factorial row for ", construct, ".")
  }
  
  if (nrow(m) != 1L) {
    stop("Expected exactly one marginal-effect row for ", construct, ".")
  }
  
  if (effect == "Explanation") {
    cat(sprintf(
      paste0(
        "%s — Explanation: ",
        "M_yes=%.2f, M_no=%.2f, d=%.3f; ",
        "F(%d,%d)=%.3f, p=%s, partial eta2=%.3f\n"
      ),
      construct,
      m$Exp_yes_M,
      m$Exp_no_M,
      m$Exp_d,
      as.integer(f$Exp_df_num),
      as.integer(f$Exp_df_den),
      f$Exp_F,
      format_p(f$Exp_p),
      f$Exp_eta_p2
    ))
    
    return(invisible(f$Exp_p < .05))
  }
  
  if (effect == "Control") {
    cat(sprintf(
      paste0(
        "%s — Control: ",
        "M_yes=%.2f, M_no=%.2f, d=%.3f; ",
        "F(%d,%d)=%.3f, p=%s, partial eta2=%.3f\n"
      ),
      construct,
      m$Ctrl_yes_M,
      m$Ctrl_no_M,
      m$Ctrl_d,
      as.integer(f$Ctrl_df_num),
      as.integer(f$Ctrl_df_den),
      f$Ctrl_F,
      format_p(f$Ctrl_p),
      f$Ctrl_eta_p2
    ))
    
    return(invisible(f$Ctrl_p < .05))
  }
  
  cat(sprintf(
    paste0(
      "%s — Explanation x Control: ",
      "F(%d,%d)=%.3f, p=%s, partial eta2=%.3f\n"
    ),
    construct,
    as.integer(f$Int_df_num),
    as.integer(f$Int_df_den),
    f$Int_F,
    format_p(f$Int_p),
    f$Int_eta_p2
  ))
  
  invisible(f$Int_p < .05)
}

cat("Confirmatory mediator hypotheses:\n")

h1_supported <- print_factorial_effect("Agency", "Control")
cat(sprintf(
  "H1 verdict: %s\n\n",
  if_else(h1_supported, "SUPPORTED", "NOT SUPPORTED")
))

h2a_supported <- print_factorial_effect(
  "Transparency",
  "Explanation"
)
cat(sprintf(
  "H2a verdict: %s\n\n",
  if_else(h2a_supported, "SUPPORTED", "NOT SUPPORTED")
))

h2b_supported <- print_factorial_effect(
  "Personalisation",
  "Explanation"
)
cat(sprintf(
  "H2b verdict: %s\n\n",
  if_else(h2b_supported, "SUPPORTED", "NOT SUPPORTED")
))

cat("Direct effects on outcome variables:\n")

for (dv in c("Trust", "Satisfaction")) {
  print_factorial_effect(dv, "Explanation")
  print_factorial_effect(dv, "Control")
  cat("\n")
}

cat("Interaction hypotheses:\n")

for (construct in c(
  "Agency",
  "Transparency",
  "Personalisation"
)) {
  print_factorial_effect(construct, "Interaction")
}

cat("\nCombined condition versus baseline (primary Tukey comparisons):\n")

combined_vs_baseline <- tukey_results %>%
  filter(Comparison == "D-A") %>%
  left_join(
    pairwise_full %>%
      filter(Comparison == "D vs A") %>%
      select(
        Construct,
        M_D = M1,
        M_A = M2,
        d
      ),
    by = "Construct"
  ) %>%
  left_join(
    pairwise_fdr %>%
      filter(Comparison == "D vs A") %>%
      select(
        Construct,
        p_fdr
      ),
    by = "Construct"
  )

print(
  combined_vs_baseline %>%
    transmute(
      Construct,
      M_D = round(M_D, 2),
      M_A = round(M_A, 2),
      Difference = round(diff, 3),
      d = round(d, 3),
      CI = sprintf(
        "[%.3f, %.3f]",
        lwr,
        upr
      ),
      p_Tukey = format_p(p_tukey),
      p_FDR_Welch = format_p(p_fdr)
    ),
  n = Inf
)

# ============================================================
# 16. FIGURES
# ============================================================

cat("\n=== 16. GENERATING FIGURES ===\n\n")

# ---- Figure: marginal effect sizes ----
# Cohen's d is descriptive; significance stars are taken from the
# corresponding Type III factorial ANOVA main-effect tests.

forest_data <- marginal_effect_sizes %>%
  select(
    Construct,
    Exp_d,
    Ctrl_d
  ) %>%
  left_join(
    factorial_results %>%
      select(
        Construct,
        Exp_p,
        Ctrl_p,
        Exp_sig,
        Ctrl_sig
      ),
    by = "Construct"
  ) %>%
  pivot_longer(
    cols = c(Exp_d, Ctrl_d),
    names_to = "Effect_key",
    values_to = "d"
  ) %>%
  mutate(
    Effect = case_when(
      Effect_key == "Exp_d"  ~ "Explanation",
      Effect_key == "Ctrl_d" ~ "Control",
      TRUE ~ NA_character_
    ),
    p = if_else(
      Effect_key == "Exp_d",
      Exp_p,
      Ctrl_p
    ),
    sig = if_else(
      Effect_key == "Exp_d",
      Exp_sig,
      Ctrl_sig
    ),
    Construct = factor(
      Construct,
      levels = rev(CONSTRUCT_LIST)
    ),
    label = sprintf("d=%.2f%s", d, sig)
  )

fig_marginal_effects <- ggplot(
  forest_data,
  aes(
    x = d,
    y = Construct,
    color = Effect,
    shape = Effect
  )
) +
  geom_vline(
    xintercept = 0,
    linetype = "solid",
    color = "grey70",
    linewidth = 0.5
  ) +
  geom_vline(
    xintercept = c(0.2, 0.5, 0.8),
    linetype = "dotted",
    color = "grey80",
    linewidth = 0.4
  ) +
  geom_point(
    size = 3.5,
    position = position_dodge(width = 0.5)
  ) +
  geom_text(
    aes(label = label),
    position = position_dodge(width = 0.5),
    hjust = -0.15,
    size = 3
  ) +
  scale_color_manual(
    values = c(
      "Explanation" = CONDITION_COLORS[["Explanations"]],
      "Control" = CONDITION_COLORS[["Both"]]
    )
  ) +
  scale_shape_manual(
    values = c(
      "Explanation" = 16,
      "Control" = 17
    )
  ) +
  labs(
    title = "Marginal Effects of Explanation and Control",
    subtitle = paste0(
      "Cohen's d shown descriptively; significance stars correspond ",
      "to Type III factorial ANOVA main-effect tests."
    ),
    x = "Cohen's d",
    y = NULL,
    color = NULL,
    shape = NULL
  ) +
  theme_newsflow +
  theme(
    legend.position = "bottom",
    plot.margin = margin(5.5, 50, 5.5, 5.5)
  ) +
  coord_cartesian(clip = "off")

ggsave(
  file.path(
    FIGURE_DIR,
    "fig_marginal_effects_forest.pdf"
  ),
  fig_marginal_effects,
  width = 9,
  height = 5,
  device = "pdf"
)

ggsave(
  file.path(
    FIGURE_DIR,
    "fig_marginal_effects_forest.png"
  ),
  fig_marginal_effects,
  width = 9,
  height = 5,
  dpi = 300
)

cat("Saved marginal-effects forest plot.\n")

# ---- Figure: D vs A Cohen's d with proper 95% CI ----

da_effects_ci <- map_dfr(CONSTRUCT_LIST, function(construct) {
  g_D <- df_full %>%
    filter(condition == "D") %>%
    pull(all_of(construct))
  
  g_A <- df_full %>%
    filter(condition == "A") %>%
    pull(all_of(construct))
  
  ci_result <- cohens_d_with_ci(g_D, g_A, ci = 0.95)
  
  tibble(
    Construct = construct
  ) %>%
    bind_cols(ci_result)
})

da_plot_data <- da_effects_ci %>%
  left_join(
    tukey_results %>%
      filter(Comparison == "D-A") %>%
      select(
        Construct,
        p_tukey
      ),
    by = "Construct"
  ) %>%
  mutate(
    sig = p_symbol(p_tukey),
    Construct = factor(
      Construct,
      levels = rev(CONSTRUCT_LIST)
    ),
    label = sprintf("d=%.2f%s", d, sig)
  )

fig_DA <- ggplot(
  da_plot_data,
  aes(
    x = d,
    y = Construct
  )
) +
  geom_vline(
    xintercept = 0,
    linetype = "solid",
    color = "grey70",
    linewidth = 0.5
  ) +
  geom_vline(
    xintercept = c(0.2, 0.5, 0.8),
    linetype = "dotted",
    color = "grey80",
    linewidth = 0.4
  ) +
  geom_segment(
    aes(
      x = CI_low,
      xend = CI_high,
      yend = Construct
    ),
    linewidth = 0.7
  ) +
  geom_point(size = 3.8) +
  geom_text(
    aes(label = label),
    hjust = -0.2,
    size = 3.3
  ) +
  labs(
    title = "Combined Condition vs Baseline (D vs A)",
    subtitle = paste0(
      "Cohen's d with 95% confidence intervals; ",
      "significance stars correspond to Tukey-adjusted comparisons."
    ),
    x = "Cohen's d (positive = D > A)",
    y = NULL
  ) +
  theme_newsflow +
  theme(
    plot.margin = margin(5.5, 55, 5.5, 5.5)
  ) +
  coord_cartesian(clip = "off")

ggsave(
  file.path(
    FIGURE_DIR,
    "fig_DA_comparison.pdf"
  ),
  fig_DA,
  width = 8,
  height = 5,
  device = "pdf"
)

ggsave(
  file.path(
    FIGURE_DIR,
    "fig_DA_comparison.png"
  ),
  fig_DA,
  width = 8,
  height = 5,
  dpi = 300
)

cat("Saved D-vs-A effect-size plot.\n")

# ---- Figure: 2 x 2 interaction means ----

interaction_data <- df_full %>%
  select(
    exp_factor,
    ctrl_factor,
    all_of(CONSTRUCT_LIST)
  ) %>%
  pivot_longer(
    cols = all_of(CONSTRUCT_LIST),
    names_to = "Construct",
    values_to = "score"
  ) %>%
  group_by(
    Construct,
    exp_factor,
    ctrl_factor
  ) %>%
  summarise(
    n = sum(!is.na(score)),
    M = mean(score, na.rm = TRUE),
    SD = sd(score, na.rm = TRUE),
    SE = SD / sqrt(n),
    .groups = "drop"
  ) %>%
  mutate(
    Construct = factor(
      Construct,
      levels = CONSTRUCT_LIST
    )
  )

fig_interaction <- ggplot(
  interaction_data,
  aes(
    x = ctrl_factor,
    y = M,
    color = exp_factor,
    group = exp_factor
  )
) +
  geom_line(linewidth = 0.9) +
  geom_point(size = 3) +
  geom_errorbar(
    aes(
      ymin = M - SE,
      ymax = M + SE
    ),
    width = 0.1,
    linewidth = 0.6
  ) +
  facet_wrap(
    ~ Construct,
    nrow = 1
  ) +
  labs(
    title = "Interaction Plot: Explanation x Control",
    subtitle = "Error bars show ±1 standard error.",
    x = "Control",
    y = "Mean score",
    color = "Explanation"
  ) +
  theme_newsflow +
  theme(
    legend.position = "bottom"
  )

ggsave(
  file.path(
    FIGURE_DIR,
    "fig_interaction.pdf"
  ),
  fig_interaction,
  width = 14,
  height = 5,
  device = "pdf"
)

ggsave(
  file.path(
    FIGURE_DIR,
    "fig_interaction.png"
  ),
  fig_interaction,
  width = 14,
  height = 5,
  dpi = 300
)

cat("Saved interaction plot.\n")

# ============================================================
# 16.5. DESCRIPTIVE COMPARISON ACROSS CONDITIONS
#       (for reporting purposes: supervisor requested a descriptive
#       summary figure for the paper's pilot section, in place of
#       inferential ANOVA reporting there — the ANOVA analyses above
#       are retained in this script and remain available for
#       supplementary/robustness reporting if needed.)
# ============================================================

cat("=== 16.5. DESCRIPTIVE COMPARISON ACROSS CONDITIONS ===\n\n")

descriptive_means <- df_full %>%
  select(condition, all_of(CONSTRUCT_LIST)) %>%
  pivot_longer(
    cols = all_of(CONSTRUCT_LIST),
    names_to = "Construct",
    values_to = "score"
  ) %>%
  group_by(Construct, condition) %>%
  summarise(
    n  = sum(!is.na(score)),
    M  = mean(score, na.rm = TRUE),
    SD = sd(score, na.rm = TRUE),
    SE = SD / sqrt(n),
    CI_low  = M - qt(0.975, df = n - 1) * SE,
    CI_high = M + qt(0.975, df = n - 1) * SE,
    .groups = "drop"
  ) %>%
  mutate(
    Construct = factor(Construct, levels = CONSTRUCT_LIST),
    condition_label = factor(
      COND_LABELS[as.character(condition)],
      levels = COND_LABELS[CONDITIONS]
    )
  )

cat("Descriptive means by construct and condition:\n")
print(
  descriptive_means %>%
    transmute(
      Construct,
      Condition = condition_label,
      n,
      M = round(M, 2),
      SD = round(SD, 2),
      CI = sprintf("[%.2f, %.2f]", CI_low, CI_high)
    ),
  n = Inf
)

write_results_csv(
  descriptive_means,
  "17_descriptive_means_by_condition.csv"
)

# ---- Figure: grouped bar chart, constructs x conditions ----

fig_descriptive_means <- ggplot(
  descriptive_means,
  aes(
    x = Construct,
    y = M,
    fill = condition_label
  )
) +
  geom_col(
    position = position_dodge(width = 0.75),
    width = 0.7,
    color = "black",
    linewidth = 0.3
  ) +
  geom_errorbar(
    aes(ymin = CI_low, ymax = CI_high),
    position = position_dodge(width = 0.75),
    width = 0.2,
    linewidth = 0.5
  ) +
  scale_fill_manual(
    values = CONDITION_COLORS,
    name = "Condition"
  ) +
  coord_cartesian(ylim = c(1, 7.5)) +
  labs(
    title = "Construct Means by Condition",
    subtitle = "Error bars show 95% confidence intervals.",
    x = NULL,
    y = "Mean score (1-7 scale)"
  ) +
  theme_newsflow +
  theme(
    legend.position = "bottom",
    legend.text     = element_text(size = 16),
    legend.title    = element_text(size = 16, face = "bold"),
    legend.key.size = unit(1, "cm"),
    axis.text.x     = element_text(angle = 0, size = 14),
    axis.text.y     = element_text(size = 14),
    axis.title.y    = element_text(size = 14)
  )

ggsave(
  file.path(FIGURE_DIR, "fig_descriptive_means.pdf"),
  fig_descriptive_means,
  width = 7,
  height = 4.6,
  device = "pdf"
)

ggsave(
  file.path(FIGURE_DIR, "fig_descriptive_means.png"),
  fig_descriptive_means,
  width = 7,
  height = 4.6,
  dpi = 300
)

cat("\nSaved descriptive means plot: fig_descriptive_means.pdf/png\n")

saveRDS(
  descriptive_means,
  file.path(DATA_DIR, "descriptive_means.rds")
)

# ============================================================
# 17. SAVE ANALYSIS OBJECTS
# ============================================================

saveRDS(
  anova_full,
  file.path(DATA_DIR, "anova_full.rds")
)

saveRDS(
  anova_mc,
  file.path(DATA_DIR, "anova_mc.rds")
)

saveRDS(
  anova_att,
  file.path(DATA_DIR, "anova_att.rds")
)

saveRDS(
  marginal_effect_sizes,
  file.path(DATA_DIR, "marginal_effect_sizes.rds")
)

saveRDS(
  pairwise_full,
  file.path(DATA_DIR, "pairwise_full.rds")
)

saveRDS(
  pairwise_mc,
  file.path(DATA_DIR, "pairwise_mc.rds")
)

saveRDS(
  pairwise_att,
  file.path(DATA_DIR, "pairwise_att.rds")
)

saveRDS(
  pairwise_fdr,
  file.path(DATA_DIR, "pairwise_fdr.rds")
)

saveRDS(
  factorial_results,
  file.path(DATA_DIR, "factorial_results.rds")
)

saveRDS(
  additive_check,
  file.path(DATA_DIR, "additive_check.rds")
)

saveRDS(
  tukey_results,
  file.path(DATA_DIR, "tukey_results.rds")
)

saveRDS(
  effect_size_table,
  file.path(DATA_DIR, "effect_size_table.rds")
)

saveRDS(
  normality_results,
  file.path(DATA_DIR, "normality_results.rds")
)

saveRDS(
  sensitivity_anova,
  file.path(DATA_DIR, "sensitivity_anova.rds")
)

saveRDS(
  sensitivity_DA,
  file.path(DATA_DIR, "sensitivity_DA.rds")
)

# ============================================================
# 18. COMPLETION SUMMARY
# ============================================================

cat("\n=== Script 03 complete ===\n")
cat(sprintf("Project directory: %s\n\n", PROJECT_DIR))

cat("Tables saved:\n")
cat("  09_anova_results.csv             — one-way ANOVA across samples\n")
cat("  09a_normality_residuals.csv       — Shapiro-Wilk tests of ANOVA residuals\n")
cat("  09b_tukey_hsd.csv                 — Tukey HSD post-hoc comparisons\n")
cat("  10_levene_tests.csv               — homogeneity-of-variance checks\n")
cat("  11_marginal_effect_sizes.csv       — descriptive marginal means and Cohen's d\n")
cat("  11b_effect_sizes.csv               — consolidated effect-size/inference table\n")
cat("  12_pairwise_comparisons.csv        — Welch pairwise comparisons across samples\n")
cat("  13_pairwise_fdr.csv                — BH-corrected Welch comparisons\n")
cat("  14_factorial_anova_type3.csv       — Type III 2 x 2 factorial ANOVA\n")
cat("  15_additive_check.csv              — descriptive additivity check\n")
cat("  16_sensitivity_anova.csv           — one-way ANOVA sensitivity analysis\n")
cat("  16b_sensitivity_DA.csv             — D-vs-A sensitivity analysis\n")
cat("  17_descriptive_means_by_condition.csv — construct means/SDs/CIs by condition\n")

cat("\nFigures saved:\n")
cat("  qq_<construct>.png\n")
cat("  fig_marginal_effects_forest.pdf/png\n")
cat("  fig_DA_comparison.pdf/png\n")
cat("  fig_interaction.pdf/png\n")
cat("  fig_descriptive_means.pdf/png\n")

