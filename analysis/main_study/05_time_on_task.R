suppressPackageStartupMessages({
  library(tidyverse)
  library(car)
  library(effectsize)
})

OUTPUT_DIR <- "output/"
dir.create(paste0(OUTPUT_DIR, "tables"), showWarnings = FALSE, recursive = TRUE)
dir.create(paste0(OUTPUT_DIR, "figures"), showWarnings = FALSE, recursive = TRUE)

df <- readRDS(paste0(OUTPUT_DIR, "data/df_full.rds"))

pick <- function(cands) {
  hit <- intersect(cands, names(df))
  if (length(hit) == 0) NA_character_ else hit[1]
}

TIME_COL <- pick(c("task_time", "task_completion_seconds", "task_seconds", "task_duration"))
if (is.na(TIME_COL)) stop("No task time column found. Columns: ", paste(names(df), collapse = ", "))

df$task_time <- as.numeric(df[[TIME_COL]])

if (!all(c("exp_f", "ctrl_f") %in% names(df))) {
  e <- pick(c("has_explanation", "explanation", "exp"))
  c_ <- pick(c("has_control", "control", "ctrl"))
  if (!is.na(e) && !is.na(c_)) {
    df$exp_f  <- factor(as.integer(df[[e]]), levels = c(0, 1), labels = c("No explanation", "Explanation"))
    df$ctrl_f <- factor(as.integer(df[[c_]]), levels = c(0, 1), labels = c("No control", "Control"))
  } else {
    cond <- pick(c("condition", "cond"))
    df$exp_f  <- factor(df[[cond]] %in% c("B", "D"), levels = c(FALSE, TRUE), labels = c("No explanation", "Explanation"))
    df$ctrl_f <- factor(df[[cond]] %in% c("C", "D"), levels = c(FALSE, TRUE), labels = c("No control", "Control"))
  }
}
if (!"cond" %in% names(df)) {
  cn <- pick(c("condition", "cond_label"))
  df$cond <- if (!is.na(cn)) as.character(df[[cn]]) else
    case_when(df$exp_f == "No explanation" & df$ctrl_f == "No control" ~ "A",
              df$exp_f == "Explanation" & df$ctrl_f == "No control" ~ "B",
              df$exp_f == "No explanation" & df$ctrl_f == "Control" ~ "C",
              TRUE ~ "D")
}

RATINGS <- intersect(c("Trust", "Satisfaction", "Transparency", "Agency", "Personalisation"), names(df))

beh_map <- list(
  Clicks            = c("n_clicks", "clicks"),
  Unique_clicked    = c("n_unique_clicked"),
  Articles_seen     = c("n_seen", "seen"),
  Refreshes         = c("n_refreshes", "refresh"),
  Removals          = c("n_removals", "remove"),
  Explanation_views = c("n_exp_views", "view"),
  Total_dwell_sec   = c("total_dwell", "dwellsec"),
  CF_clicks         = c("n_cf_clicks"),
  Mean_click_rank   = c("mean_rank", "mean_click_rank"),
  Pct_top3          = c("pct_top3")
)
BEH <- map_chr(beh_map, ~ { h <- intersect(.x, names(df)); if (length(h)) h[1] else NA_character_ })
BEH <- BEH[!is.na(BEH)]

only_cond <- list(Removals = c("C", "D"), Explanation_views = c("B", "D"), CF_clicks = c("B", "D"))

pass_att <- pick(c("att_pass", "attention_pass", "attchk", "passed_attention"))
pass_mc  <- pick(c("mc1_pass", "manip_pass", "manipchk", "passed_mc1"))

samples <- list(Full = df)
if (!is.na(pass_att)) {
  d <- df %>% filter(.data[[pass_att]] %in% c(1, TRUE))
  samples[["Attention_passed"]] <- d
  if (!is.na(pass_mc)) samples[["Attention_and_MC_passed"]] <- d %>% filter(.data[[pass_mc]] %in% c(1, TRUE))
}

FIXED_THRESHOLD_SEC <- 240

cat("\n=== TASK TIME DISTRIBUTION (seconds) ===\n")
print(summary(df$task_time))
print(quantile(df$task_time, c(.1, .25, .5, .75, .9), na.rm = TRUE))

make_split <- function(d, type) {
  cut <- if (type == "median") median(d$task_time, na.rm = TRUE) else FIXED_THRESHOLD_SEC
  d %>%
    filter(!is.na(task_time)) %>%
    mutate(time_group = factor(if_else(task_time >= cut, "Slow", "Fast"), levels = c("Fast", "Slow")),
           cutoff = cut)
}

welch_row <- function(d, v) {
  d2 <- d %>% filter(!is.na(.data[[v]]))
  g <- split(d2[[v]], d2$time_group)
  if (length(g$Fast) < 3 || length(g$Slow) < 3) return(NULL)
  tt <- t.test(g$Slow, g$Fast)
  wt <- suppressWarnings(wilcox.test(g$Slow, g$Fast, exact = FALSE))
  dd <- suppressWarnings(effectsize::cohens_d(g$Slow, g$Fast))
  tibble(Variable = v, n_Fast = length(g$Fast), n_Slow = length(g$Slow),
         M_Fast = mean(g$Fast), SD_Fast = sd(g$Fast),
         M_Slow = mean(g$Slow), SD_Slow = sd(g$Slow),
         Diff = mean(g$Slow) - mean(g$Fast),
         t = unname(tt$statistic), df = unname(tt$parameter), p_welch = tt$p.value,
         d = dd$Cohens_d, d_lo = dd$CI_low, d_hi = dd$CI_high,
         p_wilcoxon = wt$p.value)
}

group_compare <- function(d, vars, label) {
  rows <- map_dfr(vars, function(v) {
    nm <- names(BEH)[match(v, BEH)]
    dd <- d
    if (!is.na(nm) && nm %in% names(only_cond)) dd <- d %>% filter(cond %in% only_cond[[nm]])
    welch_row(dd, v)
  })
  if (nrow(rows) == 0) return(rows)
  rows %>% mutate(p_welch_fdr = p.adjust(p_welch, "BH"),
                  p_wilcoxon_fdr = p.adjust(p_wilcoxon, "BH"), Family = label)
}

anova_in_group <- function(d, dv) {
  d2 <- d %>% filter(!is.na(.data[[dv]]))
  if (nrow(d2) < 20) return(NULL)
  old <- options(contrasts = c("contr.sum", "contr.poly"))
  on.exit(options(old))
  m <- lm(reformulate("exp_f * ctrl_f", dv), data = d2)
  a <- as.data.frame(car::Anova(m, type = 3))
  a$Term <- rownames(a)
  a <- a %>% filter(Term %in% c("exp_f", "ctrl_f", "exp_f:ctrl_f"))
  ss_res <- a$`Sum Sq`[match("Residuals", rownames(as.data.frame(car::Anova(m, type = 3))))]
  a$partial_eta2 <- a$`Sum Sq` / (a$`Sum Sq` + sum(residuals(m)^2))
  tibble(DV = dv, Term = a$Term, F = a$`F value`, df1 = a$Df, df2 = df.residual(m),
         p = a$`Pr(>F)`, partial_eta2 = a$partial_eta2)
}

moderation <- function(d, dv) {
  d2 <- d %>% filter(!is.na(.data[[dv]]))
  if (nrow(d2) < 30) return(NULL)
  old <- options(contrasts = c("contr.sum", "contr.poly"))
  on.exit(options(old))
  m <- lm(reformulate("exp_f * ctrl_f * time_group", dv), data = d2)
  a <- as.data.frame(car::Anova(m, type = 3))
  a$Term <- rownames(a)
  a <- a %>% filter(grepl("time_group", Term))
  tibble(DV = dv, Term = a$Term, F = a$`F value`, df1 = a$Df, df2 = df.residual(m), p = a$`Pr(>F)`)
}

continuous_time <- function(d, dv) {
  d2 <- d %>% filter(!is.na(.data[[dv]]), !is.na(task_time), task_time > 0) %>%
    mutate(log_time = log(task_time))
  if (nrow(d2) < 20) return(NULL)
  sp <- suppressWarnings(cor.test(d2$task_time, d2[[dv]], method = "spearman", exact = FALSE))
  old <- options(contrasts = c("contr.sum", "contr.poly"))
  on.exit(options(old))
  m <- lm(reformulate("exp_f * ctrl_f + log_time", dv), data = d2)
  a <- as.data.frame(car::Anova(m, type = 3))
  a$Term <- rownames(a)
  lt <- a %>% filter(Term == "log_time")
  tibble(DV = dv, n = nrow(d2), spearman_rho = unname(sp$estimate), spearman_p = sp$p.value,
         F_logtime = lt$`F value`, p_logtime = lt$`Pr(>F)`,
         b_logtime = coef(m)[["log_time"]])
}

results <- list()

for (sname in names(samples)) {
  s <- samples[[sname]]
  for (type in c("median", "fixed")) {
    d <- make_split(s, type)
    cut <- unique(d$cutoff)
    tag <- paste(sname, type, sep = "__")
    cat("\n\n==============================================================\n")
    cat(sprintf("SAMPLE: %s | SPLIT: %s | cutoff = %.1f s (%.2f min)\n", sname, type, cut, cut / 60))
    cat("==============================================================\n")
    print(table(d$time_group))

    comp <- d %>% count(cond, time_group) %>% pivot_wider(names_from = time_group, values_from = n, values_fill = 0)
    print(comp)
    chi <- suppressWarnings(chisq.test(table(d$cond, d$time_group)))
    cat(sprintf("Condition x time-group: chi2(%d) = %.2f, p = %.3f\n", chi$parameter, chi$statistic, chi$p.value))

    r_rat <- group_compare(d, RATINGS, "Ratings")
    r_beh <- group_compare(d, unname(BEH), "Behaviour")
    cat("\n-- Ratings: Slow vs Fast --\n"); print(r_rat %>% mutate(across(where(is.numeric), ~ round(.x, 3))), n = Inf, width = Inf)
    cat("\n-- Behaviour: Slow vs Fast --\n"); print(r_beh %>% mutate(across(where(is.numeric), ~ round(.x, 3))), n = Inf, width = Inf)

    an <- map_dfr(c("Fast", "Slow"), function(g) {
      map_dfr(RATINGS, ~ anova_in_group(d %>% filter(time_group == g), .x)) %>% mutate(Group = g)
    })
    cat("\n-- 2x2 ANOVA (Type III) within each time group --\n")
    print(an %>% mutate(across(where(is.numeric), ~ round(.x, 3))), n = Inf, width = Inf)

    mod <- map_dfr(RATINGS, ~ moderation(d, .x))
    cat("\n-- Moderation by time group (terms involving time_group) --\n")
    print(mod %>% mutate(across(where(is.numeric), ~ round(.x, 3))), n = Inf, width = Inf)

    cont <- map_dfr(RATINGS, ~ continuous_time(d, .x))
    cat("\n-- Continuous task time (Spearman; log-time covariate in 2x2) --\n")
    print(cont %>% mutate(across(where(is.numeric), ~ round(.x, 3))), n = Inf, width = Inf)

    write_csv(bind_rows(r_rat, r_beh), paste0(OUTPUT_DIR, "tables/time_on_task_group_comparison__", tag, ".csv"))
    write_csv(an, paste0(OUTPUT_DIR, "tables/time_on_task_anova_within_group__", tag, ".csv"))
    write_csv(mod, paste0(OUTPUT_DIR, "tables/time_on_task_moderation__", tag, ".csv"))
    write_csv(cont, paste0(OUTPUT_DIR, "tables/time_on_task_continuous__", tag, ".csv"))

    results[[tag]] <- list(data = d, ratings = r_rat, behaviour = r_beh)
  }
}

time_by_cond <- df %>%
  filter(!is.na(task_time)) %>%
  group_by(cond) %>%
  summarise(n = n(), Median = median(task_time), Mean = mean(task_time), SD = sd(task_time),
            Q1 = quantile(task_time, .25), Q3 = quantile(task_time, .75), .groups = "drop")
cat("\n\n=== TASK TIME BY CONDITION (seconds) ===\n")
print(time_by_cond %>% mutate(across(where(is.numeric), ~ round(.x, 1))))
kw <- kruskal.test(task_time ~ factor(cond), data = df)
cat(sprintf("Kruskal-Wallis: chi2(%d) = %.2f, p = %.3f\n", kw$parameter, kw$statistic, kw$p.value))
old <- options(contrasts = c("contr.sum", "contr.poly"))
m_time <- lm(log(task_time) ~ exp_f * ctrl_f, data = df %>% filter(task_time > 0))
print(car::Anova(m_time, type = 3))
options(old)
write_csv(time_by_cond, paste0(OUTPUT_DIR, "tables/time_on_task_by_condition.csv"))

p_hist <- ggplot(df %>% filter(!is.na(task_time)), aes(task_time / 60)) +
  geom_histogram(bins = 30, fill = "grey70", colour = "white") +
  geom_vline(xintercept = median(df$task_time, na.rm = TRUE) / 60, linetype = "dashed") +
  geom_vline(xintercept = FIXED_THRESHOLD_SEC / 60, linetype = "dotted", colour = "firebrick") +
  facet_wrap(~cond) +
  labs(x = "Task time (minutes)", y = "Participants",
       caption = "Dashed: overall median. Dotted: fixed threshold.") +
  theme_minimal(base_size = 12)
ggsave(paste0(OUTPUT_DIR, "figures/time_on_task_histogram.png"), p_hist, width = 8, height = 5, dpi = 300)

main_key <- if ("Attention_and_MC_passed__median" %in% names(results)) "Attention_and_MC_passed__median" else "Full__median"
dd <- results[[main_key]]$data %>%
  select(time_group, cond, all_of(RATINGS)) %>%
  pivot_longer(all_of(RATINGS), names_to = "Construct", values_to = "Score") %>%
  group_by(Construct, time_group) %>%
  summarise(M = mean(Score, na.rm = TRUE), SE = sd(Score, na.rm = TRUE) / sqrt(sum(!is.na(Score))), .groups = "drop")
p_bar <- ggplot(dd, aes(Construct, M, fill = time_group)) +
  geom_col(position = position_dodge(.8), width = .75) +
  geom_errorbar(aes(ymin = M - 1.96 * SE, ymax = M + 1.96 * SE), position = position_dodge(.8), width = .2) +
  scale_fill_manual(values = c(Fast = "grey70", Slow = "grey25"), name = NULL) +
  coord_cartesian(ylim = c(1, 7)) +
  labs(x = NULL, y = "Mean rating (95% CI)", caption = main_key) +
  theme_minimal(base_size = 12)
ggsave(paste0(OUTPUT_DIR, "figures/time_on_task_ratings.png"), p_bar, width = 8, height = 4.5, dpi = 300)
