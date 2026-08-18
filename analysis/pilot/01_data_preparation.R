# ============================================================
# Script 01 — Data Loading and Preparation
# NewsFlow XAI Study
# ============================================================

# ---- 0. PACKAGES ----
library(tidyverse)
library(stringr)
library(readr)
library(jsonlite)

# ---- 1. CONFIGURATION ----
DATA_FILE     <- "raw_data/pilot_data.csv"  # NOT included in this repo -- see README
LAUNCH_CUTOFF <- "2026-06-12T16:00"
OUTPUT_DIR    <- "output/"

TRUST_ITEMS  <- c("tr1","tr2","tr3","tr4")
SAT_ITEMS    <- c("ss1","ss2","ss3","ss4")
TRANS_ITEMS  <- c("t1","t2","t3")
AGENCY_ITEMS <- c("a1","a2","a3","a4")
PERS_ITEMS   <- c("pp1","pp2","pp3","pp4","pp5")
NFC_ITEMS    <- c("nfc1","nfc2")

ATT1_CORRECT  <- 4
ATT2_CORRECT  <- 1
COMPE_CORRECT <- "B"
COMPC_CORRECT <- "B"

MC1_EXP_PASS   <- "yes"
MC1_NOEXP_PASS <- c("no","notsure")

# ---- 2. HELPER FUNCTIONS ----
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

value_to_num <- function(x) {
  if (length(x) == 0 || is.null(x) || all(is.na(x))) return(NA_real_)
  suppressWarnings(as.numeric(x[1]))
}

payload_get_chr <- function(raw, keys) {
  map_chr(payload_get(raw, keys), value_to_chr)
}

payload_get_num <- function(raw, keys) {
  map_dbl(payload_get(raw, keys), value_to_num)
}

get_num_item <- function(raw, key) {
  patterns <- c(
    paste0('""', key, '"": ""([0-9.]+)""'),
    paste0('"',  key, '": "([0-9.]+)"'),
    paste0('""', key, '"": ([0-9.]+)'),
    paste0('"',  key, '": ([0-9.]+)')
  )
  out <- rep(NA_real_, length(raw))
  for (pattern in patterns) {
    m     <- str_match(raw, pattern)
    found <- !is.na(m[,2]) & is.na(out)
    out[found] <- as.numeric(m[found,2])
  }
  coalesce(out, payload_get_num(raw, key))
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

get_num_any <- function(raw, keys) {
  out <- rep(NA_real_, length(raw))
  for (key in keys) out <- coalesce(out, get_num_item(raw, key))
  out
}

get_str_any <- function(raw, keys) {
  out <- rep(NA_character_, length(raw))
  for (key in keys) out <- coalesce(out, get_str_item(raw, key))
  out
}

collapse_unique <- function(x) {
  x <- x[!is.na(x) & x != ""]
  if (length(x) == 0) NA_character_ else paste(unique(x), collapse = "; ")
}

# Helper to parse id strings back to vectors in later scripts
parse_id_string <- function(x) {
  str_split(x, "; ") %>% map(~.x[!is.na(.x) & .x != ""])
}

# ---- 3. LOAD RAW DATA ----
cat("Loading raw data...\n")
raw_lines <- readLines(DATA_FILE, warn = FALSE)

events_raw <- raw_lines %>%
  str_split_fixed(",", 5) %>%
  as_tibble(.name_repair = "minimal") %>%
  setNames(c("ts","sid","cond","event","raw")) %>%
  filter(ts > LAUNCH_CUTOFF) %>%
  filter(!str_detect(raw, '"feedback": "test"')) %>%
  filter(!str_detect(raw, '""feedback"": ""test""'))

cat(sprintf("Total events post-launch: %d\n", nrow(events_raw)))

# ---- 4. IDENTIFY VALID SESSIONS ----
completed_sids <- events_raw %>%
  filter(event == "survey_complete") %>%
  pull(sid) %>% unique()

consented_sids <- events_raw %>%
  filter(event == "retro_consent") %>%
  filter(str_detect(raw, "accepted")) %>%
  pull(sid) %>% unique()

valid_sids <- intersect(completed_sids, consented_sids)
cat(sprintf("Valid sessions (completed + consented): %d\n", length(valid_sids)))

events <- events_raw %>% filter(sid %in% valid_sids)

# ---- 4b. EVENT CATALOGUE ----
event_catalog <- events %>% count(event, sort = TRUE)
cat("\nEvent catalogue:\n")
print(event_catalog, n = Inf)

# ---- 5. PARSE SURVEY_COMPLETE ----
cat("\nParsing survey responses...\n")

survey_events <- events %>%
  filter(event == "survey_complete") %>%
  select(sid, cond, raw)

df_items <- survey_events %>%
  mutate(
    # Trust (Jian et al. 2000 — Not at all to Extremely anchor)
    tr1 = get_num_item(raw,"tr1"), tr2 = get_num_item(raw,"tr2"),
    tr3 = get_num_item(raw,"tr3"), tr4 = get_num_item(raw,"tr4"),
    
    # Satisfaction (Knijnenburg et al. 2012 + Pu et al. 2011)
    ss1 = get_num_item(raw,"ss1"), ss2 = get_num_item(raw,"ss2"),
    ss3 = get_num_item(raw,"ss3"), ss4 = get_num_item(raw,"ss4"),
    
    # Transparency (researcher-written, K&W 2012 SSA framework)
    t1 = get_num_item(raw,"t1"), t2 = get_num_item(raw,"t2"),
    t3 = get_num_item(raw,"t3"),
    
    # Agency (researcher-written, Tsai & Brusilovsky 2021 inspired)
    a1 = get_num_item(raw,"a1"), a2 = get_num_item(raw,"a2"),
    a3 = get_num_item(raw,"a3"), a4 = get_num_item(raw,"a4"),
    
    # Personalisation (Knijnenburg et al. 2012 + Komiak & Benbasat 2006)
    pp1 = get_num_item(raw,"pp1"), pp2 = get_num_item(raw,"pp2"),
    pp3 = get_num_item(raw,"pp3"), pp4 = get_num_item(raw,"pp4"),
    pp5 = get_num_item(raw,"pp5"),
    
    # Need for Cognition (2-item scale, nfc2 reverse-coded)
    nfc1 = get_num_item(raw,"nfc1"),
    nfc2 = get_num_item(raw,"nfc2"),
    
    # Attention checks (ATT1 correct=4, ATT2 correct=1)
    att1 = get_num_item(raw,"att1"),
    att2 = get_num_item(raw,"att2"),
    
    # Manipulation checks
    # MC1: saw explanations? (yes/no/notsure)
    # MC2: removed history items? (yes/no) -- behavioural, not exclusion criterion
    # MC3: topic selection affected feed? (7-pt Likert, warmup diagnostic)
    mc1 = get_str_item(raw,"mc1"),
    mc2 = get_str_item(raw,"mc2"),
    mc3 = get_num_item(raw,"mc3"),
    
    # Comprehension checks (condition-specific)
    # COMP-E: shown to B and D only, correct answer = B
    # COMP-C: shown to C and D only, correct answer = B
    comp_e = get_str_item(raw,"compE"),
    comp_c = get_str_item(raw,"compC"),
    
    # Reading habits
    # RH1: reading style (quick/deep/broad/mixed)
    # RH2: news type preference (breaking/analysis/features/nopref)
    # RH3: personalisation importance (7-pt Likert)
    reading_style    = get_str_item(raw,"readingStyle"),
    news_type        = get_str_item(raw,"newsType"),
    pers_importance  = get_num_item(raw,"personalizationImportance"),
    
    # Prior RS control experience (4-point categorical)
    prior_rs_control = get_str_item(raw,"rsControlExp"),
    
    # Open feedback (optional, all conditions)
    feedback = get_str_item(raw,"feedback")
  )

# Diagnostic: check item recovery
cat("\nItem recovery check (n non-NA per item):\n")
df_items %>%
  select(tr1:pp5, nfc1, nfc2, att1, att2) %>%
  summarise(across(everything(), ~sum(!is.na(.)))) %>%
  pivot_longer(everything(), names_to="item", values_to="n_nonmissing") %>%
  print(n=Inf)

# ---- 6. SCORE COMPOSITE CONSTRUCTS ----
# na.rm=FALSE ensures any missing item produces NA for the composite
# This forces explicit handling of missingness rather than silently dropping items
df_scores <- df_items %>%
  mutate(
    Trust           = rowMeans(across(all_of(TRUST_ITEMS)),  na.rm=FALSE),
    Satisfaction    = rowMeans(across(all_of(SAT_ITEMS)),    na.rm=FALSE),
    Transparency    = rowMeans(across(all_of(TRANS_ITEMS)),  na.rm=FALSE),
    Agency          = rowMeans(across(all_of(AGENCY_ITEMS)), na.rm=FALSE),
    Personalisation = rowMeans(across(all_of(PERS_ITEMS)),   na.rm=FALSE),
    # NFC: nfc2 is reverse-coded on 1-7 scale: reversed = 8 - nfc2
    NFC             = (nfc1 + (8 - nfc2)) / 2,
    complete_constructs = !is.na(Trust) & !is.na(Satisfaction) &
      !is.na(Transparency) & !is.na(Agency) &
      !is.na(Personalisation)
  )

cat(sprintf("\nComplete construct scores: %d / %d\n",
            sum(df_scores$complete_constructs), nrow(df_scores)))

# ---- 7. CODE EXPERIMENTAL VARIABLES ----
df_scores <- df_scores %>%
  mutate(
    # Condition as factor with reference level A (baseline)
    condition   = factor(cond, levels=c("A","B","C","D")),
    
    # Binary treatment indicators
    explanation = as.integer(cond %in% c("B","D")),  # 1 = has explanations
    control_iv  = as.integer(cond %in% c("C","D")),  # 1 = has control
    both        = as.integer(cond == "D"),            # 1 = has both (for D vs A)
    
    # Labelled factors for ANOVA and plots
    exp_factor  = factor(explanation, labels=c("No Explanation","Explanation")),
    ctrl_factor = factor(control_iv,  labels=c("No Control","Control")),
    
    # Prior RS control experience recoded to numeric
    # Instrument: regularly=1, sometimes=2, never=3, unaware=4
    prior_rs_control_num = case_when(
      prior_rs_control == "regularly"  ~ 1,
      prior_rs_control == "sometimes"  ~ 2,
      prior_rs_control == "never"      ~ 3,
      prior_rs_control == "unaware"    ~ 4,
      TRUE ~ NA_real_
    )
  )

# ---- 8. CODE QUALITY CHECKS ----
df_scores <- df_scores %>%
  mutate(
    # Attention checks
    # ATT1 correct = 4 (embedded in Likert block items 8-12)
    # ATT2 correct = 1 (embedded in Likert block items 18-22)
    att1_pass = !is.na(att1) & att1 == ATT1_CORRECT,
    att2_pass = !is.na(att2) & att2 == ATT2_CORRECT,
    att_pass  = att1_pass & att2_pass,
    
    # MC1 — explanation awareness — PRIMARY exclusion criterion
    # Explanation conditions (B,D): correct = "yes"
    # Control/baseline conditions (A,C): correct = "no" or "notsure"
    mc1_pass = case_when(
      cond %in% c("B","D") ~ str_to_lower(mc1) == str_to_lower(MC1_EXP_PASS),
      cond %in% c("A","C") ~ str_to_lower(mc1) %in% str_to_lower(MC1_NOEXP_PASS),
      TRUE ~ NA
    ),
    
    # MC2 — behavioural removal check — NOT used as exclusion criterion
    # Removing articles is a behaviour choice, not an awareness check
    # Participants in C/D may legitimately answer "no" if they chose not to remove
    mc2_correct = case_when(
      cond %in% c("C","D") ~ str_to_lower(mc2) == "yes",
      cond %in% c("A","B") ~ str_to_lower(mc2) == "no",
      TRUE ~ NA
    ),
    
    # Comprehension checks — condition-specific, not used as exclusion criterion
    # COMP-E: shown to B and D — correct = "B" (change future recommendations)
    # COMP-C: shown to C and D — correct = "B" (change recommendations in feed)
    comp_e_pass = case_when(
      cond %in% c("B","D") ~ str_to_lower(comp_e) == str_to_lower(COMPE_CORRECT),
      TRUE ~ NA
    ),
    comp_c_pass = case_when(
      cond %in% c("C","D") ~ str_to_lower(comp_c) == str_to_lower(COMPC_CORRECT),
      TRUE ~ NA
    )
  )

# Report quality check rates
cat("\nManipulation check pass rates by condition:\n")
df_scores %>%
  filter(complete_constructs) %>%
  group_by(cond) %>%
  summarise(
    n           = n(),
    mc1_pass    = sum(mc1_pass, na.rm=TRUE),
    mc1_pct     = sprintf("%.0f%%", 100*mean(mc1_pass, na.rm=TRUE)),
    att_pass    = sum(att_pass, na.rm=TRUE),
    att_pct     = sprintf("%.0f%%", 100*mean(att_pass, na.rm=TRUE)),
    comp_e_pass = sum(comp_e_pass, na.rm=TRUE),
    comp_c_pass = sum(comp_c_pass, na.rm=TRUE),
    .groups = "drop"
  ) %>% print()

cat("\nMC1 response distribution by condition:\n")
df_scores %>%
  filter(complete_constructs) %>%
  count(cond, mc1) %>%
  pivot_wider(names_from=mc1, values_from=n, values_fill=0) %>%
  print()

cat("\nMC2 response distribution by condition:\n")
df_scores %>%
  filter(complete_constructs) %>%
  count(cond, mc2) %>%
  pivot_wider(names_from=mc2, values_from=n, values_fill=0) %>%
  print()

cat("\nAttention check pass rates:\n")
df_scores %>%
  filter(complete_constructs) %>%
  count(att1_pass, att2_pass, att_pass) %>%
  print()

# ---- 9. PARSE DEMOGRAPHICS ----
cat("\nParsing demographics...\n")

demo_events <- events %>%
  filter(event == "demographics") %>%
  select(sid, raw) %>%
  mutate(
    age           = get_num_any(raw, c("age")),
    gender        = get_str_any(raw, c("gender","sex")),
    education     = get_str_any(raw, c("education","edu","educationLevel")),
    news_freq_str = get_str_any(raw, c("news-freq","newsFreq","news_frequency")),
    familiarity   = get_num_any(raw, c("familiarity","rsFamiliarity",
                                       "recommenderFamiliarity")),
    english_comfort = get_num_any(raw, c("english_comfort","englishComfort",
                                         "english","languageComfort"))
  ) %>%
  mutate(
    # Education recoded to EQF numeric scale
    edu_num = case_when(
      education == "eqf1" ~ 1, education == "eqf2" ~ 2, education == "eqf3" ~ 3,
      education == "eqf4" ~ 4, education == "eqf5" ~ 5,
      education == "eqf6" ~ 6, education == "eqf7" ~ 7,
      education == "eqf8" ~ 8, TRUE ~ NA_real_
    ),
    # News frequency: "weekly" was used by some participants instead of "once-week"
    # Adding both as valid values mapping to 3
    news_freq = case_when(
      news_freq_str == "daily"        ~ 5,
      news_freq_str == "several-week" ~ 4,
      news_freq_str == "once-week"    ~ 3,
      news_freq_str == "weekly"       ~ 3,  # alternative label
      news_freq_str == "rarely"       ~ 2,
      news_freq_str == "never"        ~ 1,
      TRUE ~ NA_real_
    )
  ) %>%
  select(sid, age, gender, edu_num, news_freq, familiarity, english_comfort)

# Diagnostics
cat("\nParticipants missing demographics entirely:\n")
df_scores %>%
  filter(complete_constructs) %>%
  anti_join(demo_events, by="sid") %>%
  select(sid, cond) %>% print()

cat("\nParticipants with partial demographics (missing news_freq):\n")
demo_events %>%
  filter(is.na(news_freq)) %>%
  select(sid, familiarity, english_comfort) %>%
  print()

cat("\nRaw news_freq values that did not match recode:\n")
events %>%
  filter(event == "demographics") %>%
  mutate(news_freq_str = get_str_any(raw, c("news-freq","newsFreq"))) %>%
  filter(!is.na(news_freq_str)) %>%
  count(news_freq_str, sort=TRUE) %>%
  print()

# ---- 10. PARSE BEHAVIOURAL EVENTS ----
cat("\nParsing behavioural events...\n")

complete_sids <- df_scores %>%
  filter(complete_constructs) %>%
  pull(sid)

# Session start timestamps
# Used for temporal analyses (engagement decay) in script 05
# Takes earliest of session_start, warmup_complete, or first article_click
session_starts <- events %>%
  filter(sid %in% complete_sids) %>%
  filter(event %in% c("session_start","warmup_complete","article_click")) %>%
  group_by(sid) %>%
  summarise(first_event_ts = min(ts), .groups="drop")

# Aggregate event counts per session
behavioural <- events %>%
  filter(sid %in% complete_sids) %>%
  group_by(sid) %>%
  summarise(
    n_exp_views  = sum(event == "explanation_viewed"),
    n_exp_closed = sum(event == "explanation_closed"),
    n_removals   = sum(event == "history_remove"),
    n_restores   = sum(event == "history_restore"),
    n_refreshes  = sum(event == "feed_refreshed"),
    n_clicks     = sum(event == "article_click"),
    n_seen       = sum(event == "article_seen"),
    n_cf_clicks  = sum(event == "cf_history_link_clicked"),
    .groups = "drop"
  )

# Dwell time from explanation_closed events
# explanation_closed fires when participant closes the explanation panel
# seconds = time spent reading the explanation
dwell_data <- events %>%
  filter(event == "explanation_closed") %>%
  mutate(seconds = get_num_any(raw, c("seconds","duration","durationSeconds"))) %>%
  filter(!is.na(seconds)) %>%
  group_by(sid) %>%
  summarise(
    mean_dwell  = mean(seconds),
    total_dwell = sum(seconds),
    n_dwell     = n(),
    .groups = "drop"
  )

# Task time from task_complete event
task_time_data <- events %>%
  filter(event == "task_complete") %>%
  mutate(task_time = get_num_any(raw, c("seconds","duration","taskTime","time"))) %>%
  group_by(sid) %>%
  summarise(
    task_time = if_else(all(is.na(task_time)), NA_real_, max(task_time, na.rm=TRUE)),
    .groups = "drop"
  )

# Click ranks
# rank = position of article in feed when clicked (1 = top of feed)
# Used for position bias analysis in script 06
click_ranks <- events %>%
  filter(event == "article_click") %>%
  mutate(rank = get_num_any(raw, c("rank","position","articleRank","index","pos"))) %>%
  group_by(sid) %>%
  summarise(
    mean_rank  = if_else(all(is.na(rank)), NA_real_, mean(rank, na.rm=TRUE)),
    first_rank = if_else(all(is.na(rank)), NA_real_, first(na.omit(rank))),
    max_rank   = if_else(all(is.na(rank)), NA_real_, max(rank, na.rm=TRUE)),
    pct_top3   = if_else(all(is.na(rank)), NA_real_, mean(rank <= 3, na.rm=TRUE)),
    pct_top5   = if_else(all(is.na(rank)), NA_real_, mean(rank <= 5, na.rm=TRUE)),
    .groups = "drop"
  )

# Diagnose missing ranks
cat("\nParticipants with article clicks but missing rank values:\n")
events %>%
  filter(event == "article_click", sid %in% complete_sids) %>%
  mutate(rank = get_num_any(raw, c("rank","position","articleRank","index","pos"))) %>%
  filter(is.na(rank)) %>%
  select(sid, raw) %>%
  slice_head(n=10) %>% print()

# ---- 10b. EXPLANATION-ARTICLE LINKAGE ----
# Tracks which article each explanation was viewed for
# explanation_viewed: fires when Why? button clicked
# explanation_closed: fires when panel closed, includes dwell seconds
# Used in script 05 for explanation-action coupling and stuckness analysis
explanation_events <- events %>%
  filter(event %in% c("explanation_viewed","explanation_closed")) %>%
  mutate(
    article_id = get_str_item(raw, "article_id"),
    seconds    = get_num_item(raw, "seconds")
  ) %>%
  select(sid, ts, event, article_id, seconds) %>%
  arrange(sid, ts)

cat(sprintf("\nExplanation events: %d total (viewed=%d, closed=%d)\n",
            nrow(explanation_events),
            sum(explanation_events$event=="explanation_viewed"),
            sum(explanation_events$event=="explanation_closed")))

cat("Note: viewed > closed is expected — participants may view without closing\n")

# ---- 10c. HISTORY REMOVAL AND RESTORE TRACKING ----
# Tracks article-level removal and restore behaviour
# Used in script 06 for removal asymmetry and quality analyses
removal_events <- events %>%
  filter(event %in% c("history_remove","history_restore")) %>%
  mutate(article_id = get_str_item(raw, "article_id")) %>%
  select(sid, ts, event, article_id) %>%
  arrange(sid, ts)

restore_summary <- removal_events %>%
  filter(event == "history_restore") %>%
  group_by(sid) %>%
  summarise(
    n_restores_detail = n(),
    restored_ids      = collapse_unique(article_id),
    .groups = "drop"
  )

cat(sprintf("\nRemoval events: %d removes, %d restores\n",
            sum(removal_events$event=="history_remove"),
            sum(removal_events$event=="history_restore")))

# ---- 10d. WARMUP DATA ----
# warmup_complete fires when participant submits warmup article selections
# selected = JSON array of article IDs chosen in warmup
# refresh_count = how many times participant refreshed the warmup pool
# total_articles_shown = total articles shown across all pools
warmup_raw_events <- events %>%
  filter(event == "warmup_complete") %>%
  mutate(
    warmup_refresh_count = get_num_item(raw, "refresh_count"),
    warmup_total_shown   = get_num_item(raw, "total_articles_shown")
  )

extract_warmup_ids <- function(raw_vec) {
  map_chr(raw_vec, function(r) {
    payload <- parse_payload(r)
    ids <- payload[["selected"]]
    if (is.null(ids) || length(ids) == 0) return(NA_character_)
    paste(ids, collapse="; ")
  })
}

warmup_summary <- warmup_raw_events %>%
  mutate(
    warmup_article_ids   = extract_warmup_ids(raw),
    warmup_n_selected    = str_count(warmup_article_ids, "N\\d+"),
    warmup_refresh_count = warmup_refresh_count,
    warmup_total_shown   = warmup_total_shown
  ) %>%
  select(sid, warmup_article_ids, warmup_n_selected,
         warmup_refresh_count, warmup_total_shown)

cat(sprintf("\nWarmup: %d sessions with warmup_complete event\n",
            nrow(warmup_summary)))
cat("Warmup selection summary:\n")
warmup_summary %>%
  summarise(
    M_selected = round(mean(warmup_n_selected, na.rm=TRUE),1),
    SD_selected = round(sd(warmup_n_selected, na.rm=TRUE),1),
    M_refreshes = round(mean(warmup_refresh_count, na.rm=TRUE),2),
    n_refreshed_at_all = sum(warmup_refresh_count > 0, na.rm=TRUE)
  ) %>% print()

# ---- 10e. CLICKED ARTICLES ----
# article_click fires when participant clicks Read Article button
# rank = position of article in feed at time of click
clicked_articles <- events %>%
  filter(event == "article_click") %>%
  mutate(
    article_id = get_str_item(raw, "article_id"),
    rank       = get_num_any(raw, c("rank","position","index"))
  ) %>%
  select(sid, ts, article_id, rank) %>%
  arrange(sid, ts)

clicked_summary <- clicked_articles %>%
  group_by(sid) %>%
  summarise(
    clicked_article_ids = collapse_unique(article_id),
    n_unique_clicked    = n_distinct(article_id, na.rm=TRUE),
    .groups = "drop"
  )

# ---- 10f. SEEN ARTICLES ----
# article_seen fires when article card is at least 50% visible in viewport
# Used for feed exposure and diversity analyses
seen_articles <- events %>%
  filter(event == "article_seen") %>%
  mutate(article_id = get_str_item(raw, "article_id")) %>%
  select(sid, ts, article_id) %>%
  arrange(sid, ts)

seen_summary <- seen_articles %>%
  group_by(sid) %>%
  summarise(
    seen_article_ids = collapse_unique(article_id),
    n_unique_seen    = n_distinct(article_id, na.rm=TRUE),
    .groups = "drop"
  )

# ---- 10g. TOPICS SELECTED ----
# topics_selected fires after topic selection stage
# topics = JSON array of selected topic strings
topics_data <- events %>%
  filter(event == "topics_selected") %>%
  mutate(
    topics_raw = map_chr(raw, function(r) {
      payload <- parse_payload(r)
      topics  <- payload[["topics"]]
      if (is.null(topics) || length(topics)==0) return(NA_character_)
      paste(topics, collapse="; ")
    }),
    n_topics = str_count(topics_raw, ";") + 1
  ) %>%
  select(sid, topics_selected=topics_raw, n_topics)

# ---- 11. JOIN ALL DATA ----
cat("\nJoining all data...\n")

df_full <- df_scores %>%
  filter(complete_constructs) %>%
  left_join(demo_events,     by="sid") %>%
  left_join(behavioural,     by="sid") %>%
  left_join(dwell_data,      by="sid") %>%
  left_join(task_time_data,  by="sid") %>%
  left_join(click_ranks,     by="sid") %>%
  left_join(warmup_summary,  by="sid") %>%
  left_join(clicked_summary, by="sid") %>%
  left_join(seen_summary,    by="sid") %>%
  left_join(topics_data,     by="sid") %>%
  left_join(session_starts,  by="sid") %>%
  mutate(
    # Zero-fill behavioural counts
    across(c(n_exp_views, n_exp_closed, n_removals, n_restores,
             n_refreshes, n_clicks, n_seen, n_cf_clicks),
           ~replace_na(., 0)),
    mean_dwell           = replace_na(mean_dwell, 0),
    total_dwell          = replace_na(total_dwell, 0),
    n_dwell              = replace_na(n_dwell, 0),
    warmup_n_selected    = replace_na(warmup_n_selected, 0),
    warmup_refresh_count = replace_na(warmup_refresh_count, 0),
    n_unique_clicked     = replace_na(n_unique_clicked, 0),
    n_unique_seen        = replace_na(n_unique_seen, 0)
  )

# ---- 11b. PARTICIPANT EXCLUSIONS ----
# Exclusion criteria applied after full dataset is assembled
# so that all downstream filtered samples also exclude these participants

cat("\n=== PARTICIPANT EXCLUSIONS ===\n")
cat(sprintf("Before exclusions: N = %d\n", nrow(df_full)))

# Exclude participant 9ac970ca
# Justification — four independent grounds:
#   1. Failed attention check (att_pass = FALSE)
#   2. No demographic data (age, gender, education,
#      english_comfort, familiarity all NA)
#   3. Zero behavioural engagement (n_clicks=0, n_seen=0)
#      — did not interact with the recommendation feed at all
#   4. Near-ceiling survey responses inconsistent with zero engagement
#      (Trust=6.25, Satisfaction=6.50, Agency=6.75, Personalisation=6.60)
#      — responses cannot reflect genuine system experience
# This participant completed the survey form but did not engage
# with the NewsFlow system. Their responses are not interpretable
# as evaluations of the recommendation experience.

EXCLUDED_SIDS <- c("9ac970ca")

df_full <- df_full %>%
  filter(!sid %in% EXCLUDED_SIDS)

cat(sprintf("Excluded: %d participant(s)\n", length(EXCLUDED_SIDS)))
cat("  9ac970ca — condition D, failed ATT, no demographics,\n")
cat("             zero engagement (n_clicks=0, n_seen=0),\n")
cat("             near-ceiling survey responses\n")
cat(sprintf("After exclusions: N = %d\n\n", nrow(df_full)))

cat("Condition breakdown after exclusions:\n")
df_full %>%
  count(condition) %>%
  mutate(pct = sprintf("%.0f%%", 100*n/sum(n))) %>%
  print()

# ---- 11c. FILTERED SAMPLES ----
# df_mc:  primary sensitivity analysis — excludes MC1 failures
# df_att: secondary sensitivity analysis — excludes attention check failures
# Both inherit the participant exclusions from df_full above

df_mc  <- df_full %>% filter(mc1_pass == TRUE)
df_att <- df_full %>% filter(att_pass == TRUE)

cat(sprintf("\ndf_full: N = %d\n", nrow(df_full)))
cat(sprintf("df_mc:   N = %d (MC1 filtered)\n", nrow(df_mc)))
cat(sprintf("df_att:  N = %d (attention filtered)\n", nrow(df_att)))

cat("\nBy condition (full sample):\n")
print(table(df_full$condition))
cat("\nBy condition (MC1 filtered):\n")
print(table(df_mc$condition))
cat("\nBy condition (attention filtered):\n")
print(table(df_att$condition))

# ---- 12. MISSING VALUE DIAGNOSTICS ----
cat("\n=== MISSING VALUE REPORT ===\n")

missing_summary <- df_full %>%
  summarise(across(everything(), ~sum(is.na(.)))) %>%
  pivot_longer(everything(), names_to="variable", values_to="n_missing") %>%
  filter(n_missing > 0) %>%
  arrange(desc(n_missing))

print(missing_summary, n=Inf)

cat("\nExpected missing values (not data quality issues):\n")
cat("  comp_e/comp_e_pass: NA for conditions A and C — not shown to these conditions\n")
cat("  comp_c/comp_c_pass: NA for conditions A and B — not shown to these conditions\n")
cat("  mean_rank etc:      NA for participants with zero article clicks\n")
cat("  Demographic fields: NA for the one participant missing demographics event\n")

# Diagnose news_freq missingness
if (any(is.na(df_full$news_freq))) {
  cat("\nParticipants missing news_freq — raw news-freq values:\n")
  events %>%
    filter(sid %in% (df_full %>% filter(is.na(news_freq)) %>% pull(sid))) %>%
    filter(event == "demographics") %>%
    mutate(news_freq_raw = get_str_any(raw, c("news-freq","newsFreq"))) %>%
    select(sid, news_freq_raw) %>%
    print()
  cat("Action: if raw value exists but did not match recode, add to recode map above\n")
}

# Diagnose missing click ranks
if (any(is.na(df_full$mean_rank))) {
  cat("\nParticipants with missing click ranks:\n")
  df_full %>%
    filter(is.na(mean_rank)) %>%
    select(sid, cond, n_clicks) %>% print()
  cat("n_clicks=0 means no article clicks recorded — rank is genuinely undefined\n")
}

# ---- 13. DEMOGRAPHICS SUMMARY ----
cat("\n=== DEMOGRAPHICS SUMMARY ===\n")

cat("\nFull sample:\n")
cat(sprintf("  N = %d\n", nrow(df_full)))
cat(sprintf("  Age: M=%.1f, SD=%.1f, range=%d-%d, n=%d\n",
            mean(df_full$age, na.rm=TRUE), sd(df_full$age, na.rm=TRUE),
            min(df_full$age, na.rm=TRUE), max(df_full$age, na.rm=TRUE),
            sum(!is.na(df_full$age))))

cat("\nGender distribution:\n")
df_full %>%
  count(gender) %>%
  mutate(pct = sprintf("%.1f%%", 100*n/sum(n))) %>%
  print()

cat("\nEducation distribution:\n")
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

cat(sprintf("\nNews frequency (1=never, 5=daily): M=%.2f, SD=%.2f, n=%d\n",
            mean(df_full$news_freq, na.rm=TRUE),
            sd(df_full$news_freq, na.rm=TRUE),
            sum(!is.na(df_full$news_freq))))

cat(sprintf("RS familiarity (1-7): M=%.2f, SD=%.2f, n=%d\n",
            mean(df_full$familiarity, na.rm=TRUE),
            sd(df_full$familiarity, na.rm=TRUE),
            sum(!is.na(df_full$familiarity))))

cat(sprintf("English comfort (1-7): M=%.2f, SD=%.2f, n=%d\n",
            mean(df_full$english_comfort, na.rm=TRUE),
            sd(df_full$english_comfort, na.rm=TRUE),
            sum(!is.na(df_full$english_comfort))))

cat(sprintf("NFC (1-7): M=%.2f, SD=%.2f, n=%d\n",
            mean(df_full$NFC, na.rm=TRUE),
            sd(df_full$NFC, na.rm=TRUE),
            sum(!is.na(df_full$NFC))))

cat(sprintf("Personalisation importance (1-7): M=%.2f, SD=%.2f, n=%d\n",
            mean(df_full$pers_importance, na.rm=TRUE),
            sd(df_full$pers_importance, na.rm=TRUE),
            sum(!is.na(df_full$pers_importance))))

cat("\nReading style distribution:\n")
df_full %>%
  count(reading_style) %>%
  mutate(pct = sprintf("%.1f%%", 100*n/sum(n))) %>%
  arrange(desc(n)) %>% print()

cat("\nNews type preference distribution:\n")
df_full %>%
  count(news_type) %>%
  mutate(pct = sprintf("%.1f%%", 100*n/sum(n))) %>%
  arrange(desc(n)) %>% print()

cat("\nPrior RS control experience:\n")
df_full %>%
  count(prior_rs_control) %>%
  mutate(pct = sprintf("%.1f%%", 100*n/sum(n))) %>%
  arrange(desc(n)) %>% print()

# ---- 14. RANDOMISATION BALANCE CHECKS ----
cat("\n=== RANDOMISATION BALANCE CHECKS ===\n")

cat("\nConstruct means by condition:\n")
df_full %>%
  group_by(condition) %>%
  summarise(
    n               = n(),
    Trust_M         = round(mean(Trust, na.rm=TRUE),2),
    Trust_SD        = round(sd(Trust, na.rm=TRUE),2),
    Satisfaction_M  = round(mean(Satisfaction, na.rm=TRUE),2),
    Satisfaction_SD = round(sd(Satisfaction, na.rm=TRUE),2),
    Transparency_M  = round(mean(Transparency, na.rm=TRUE),2),
    Transparency_SD = round(sd(Transparency, na.rm=TRUE),2),
    Agency_M        = round(mean(Agency, na.rm=TRUE),2),
    Agency_SD       = round(sd(Agency, na.rm=TRUE),2),
    Person_M        = round(mean(Personalisation, na.rm=TRUE),2),
    Person_SD       = round(sd(Personalisation, na.rm=TRUE),2),
    .groups = "drop"
  ) %>% print(width=Inf)

cat("\nDemographics by condition:\n")
df_full %>%
  group_by(condition) %>%
  summarise(
    n              = n(),
    age_M          = round(mean(age, na.rm=TRUE),1),
    age_SD         = round(sd(age, na.rm=TRUE),1),
    pct_female     = sprintf("%.0f%%",
                             100*mean(str_to_lower(gender)=="female", na.rm=TRUE)),
    edu_M          = round(mean(edu_num, na.rm=TRUE),1),
    news_freq_M    = round(mean(news_freq, na.rm=TRUE),2),
    familiarity_M  = round(mean(familiarity, na.rm=TRUE),2),
    eng_comfort_M  = round(mean(english_comfort, na.rm=TRUE),2),
    nfc_M          = round(mean(NFC, na.rm=TRUE),2),
    pers_imp_M     = round(mean(pers_importance, na.rm=TRUE),2),
    .groups = "drop"
  ) %>% print(width=Inf)

cat("\nANOVA balance checks (p > .05 = balanced):\n")
balance_vars <- c("age","edu_num","news_freq","familiarity",
                  "english_comfort","NFC","pers_importance")
balance_results <- map_dfr(balance_vars, function(var) {
  formula <- as.formula(paste(var, "~ condition"))
  fit <- tryCatch(
    aov(formula, data=df_full),
    error = function(e) NULL
  )
  if (is.null(fit)) return(tibble(variable=var, F=NA_real_, p=NA_real_))
  s <- summary(fit)[[1]]
  tibble(
    variable = var,
    F        = round(s[["F value"]][1], 3),
    p        = round(s[["Pr(>F)"]][1], 3),
    balanced = if_else(s[["Pr(>F)"]][1] > .05, "OK", "WARNING")
  )
})
print(balance_results)

cat("\nChi-square balance checks for categorical variables:\n")
cat("Gender:\n")
chisq.test(table(df_full$condition, df_full$gender)) %>%
  {cat(sprintf("  chi2=%.3f, df=%d, p=%.3f\n", .$statistic, .$parameter, .$p.value))}

cat("Reading style:\n")
chisq.test(table(df_full$condition, df_full$reading_style)) %>%
  {cat(sprintf("  chi2=%.3f, df=%d, p=%.3f\n", .$statistic, .$parameter, .$p.value))}

cat("News type:\n")
chisq.test(table(df_full$condition, df_full$news_type)) %>%
  {cat(sprintf("  chi2=%.3f, df=%d, p=%.3f\n", .$statistic, .$parameter, .$p.value))}

# ---- 15. DATA VALIDATION ----
cat("\n=== DATA VALIDATION SUMMARY ===\n")

cat(sprintf("N total:            %d\n", nrow(df_full)))
cat(sprintf("By condition: A=%d, B=%d, C=%d, D=%d\n",
            sum(df_full$condition=="A"), sum(df_full$condition=="B"),
            sum(df_full$condition=="C"), sum(df_full$condition=="D")))
cat(sprintf("MC1 pass:           %d/%d (%.1f%%)\n",
            sum(df_full$mc1_pass, na.rm=TRUE), nrow(df_full),
            100*mean(df_full$mc1_pass, na.rm=TRUE)))
cat(sprintf("ATT pass:           %d/%d (%.1f%%)\n",
            sum(df_full$att_pass, na.rm=TRUE), nrow(df_full),
            100*mean(df_full$att_pass, na.rm=TRUE)))
cat(sprintf("COMP-E pass (B+D):  %d/%d\n",
            sum(df_full$comp_e_pass, na.rm=TRUE),
            sum(!is.na(df_full$comp_e_pass))))
cat(sprintf("COMP-C pass (C+D):  %d/%d\n",
            sum(df_full$comp_c_pass, na.rm=TRUE),
            sum(!is.na(df_full$comp_c_pass))))

cat("\nConstruct score descriptives (full sample):\n")
df_full %>%
  select(Trust, Satisfaction, Transparency, Agency, Personalisation) %>%
  summarise(across(everything(), list(
    M    = ~round(mean(., na.rm=TRUE), 2),
    SD   = ~round(sd(., na.rm=TRUE), 2),
    Min  = ~round(min(., na.rm=TRUE), 2),
    Max  = ~round(max(., na.rm=TRUE), 2),
    Miss = ~sum(is.na(.))
  ))) %>%
  pivot_longer(everything(),
               names_to  = c("construct",".value"),
               names_sep = "_") %>%
  print()

cat("\nBehavioural descriptives by condition:\n")
df_full %>%
  group_by(condition) %>%
  summarise(
    n          = n(),
    exp_views  = round(mean(n_exp_views), 2),
    removals   = round(mean(n_removals), 2),
    refreshes  = round(mean(n_refreshes), 2),
    clicks     = round(mean(n_clicks), 2),
    dwell_s    = round(mean(mean_dwell), 2),
    task_s     = round(mean(task_time, na.rm=TRUE), 1),
    .groups = "drop"
  ) %>% print(width=Inf)

# Flag out-of-range construct scores
out_of_range <- df_full %>%
  select(Trust, Satisfaction, Transparency, Agency, Personalisation) %>%
  summarise(across(everything(), ~sum(. < 1 | . > 7, na.rm=TRUE)))

if (any(out_of_range > 0)) {
  cat("\nWARNING: Out-of-range construct scores detected:\n")
  print(out_of_range)
} else {
  cat("\nAll construct scores within valid 1-7 range. OK.\n")
}

# ---- 16. SAVE OUTPUTS ----
cat("\nSaving outputs...\n")

dir.create(OUTPUT_DIR,               showWarnings=FALSE, recursive=TRUE)
dir.create(paste0(OUTPUT_DIR,"data/"), showWarnings=FALSE, recursive=TRUE)

# Primary analysis dataframes
saveRDS(df_full,  paste0(OUTPUT_DIR,"data/df_full.rds"))
saveRDS(df_mc,    paste0(OUTPUT_DIR,"data/df_mc.rds"))
saveRDS(df_att,   paste0(OUTPUT_DIR,"data/df_att.rds"))
saveRDS(df_items, paste0(OUTPUT_DIR,"data/df_items.rds"))

# Event-level data (needed by scripts 05 and 06)
saveRDS(events,             paste0(OUTPUT_DIR,"data/events.rds"))
saveRDS(explanation_events, paste0(OUTPUT_DIR,"data/explanation_events.rds"))
saveRDS(removal_events,     paste0(OUTPUT_DIR,"data/removal_events.rds"))
saveRDS(clicked_articles,   paste0(OUTPUT_DIR,"data/clicked_articles.rds"))
saveRDS(seen_articles,      paste0(OUTPUT_DIR,"data/seen_articles.rds"))
saveRDS(warmup_summary,     paste0(OUTPUT_DIR,"data/warmup_summary.rds"))
saveRDS(session_starts,     paste0(OUTPUT_DIR,"data/session_starts.rds"))
saveRDS(dwell_data,         paste0(OUTPUT_DIR,"data/dwell_data.rds"))

# Reference and diagnostic files
saveRDS(event_catalog,   paste0(OUTPUT_DIR,"data/event_catalog.rds"))
saveRDS(missing_summary, paste0(OUTPUT_DIR,"data/missing_summary.rds"))
saveRDS(demo_events,     paste0(OUTPUT_DIR,"data/demo_events.rds"))

# CSV exports for inspection and sharing
write_csv(df_full,         paste0(OUTPUT_DIR,"data/df_full.csv"))
write_csv(df_mc,           paste0(OUTPUT_DIR,"data/df_mc.csv"))
write_csv(df_att,          paste0(OUTPUT_DIR,"data/df_att.csv"))
write_csv(df_items,        paste0(OUTPUT_DIR,"data/df_items.csv"))
write_csv(event_catalog,   paste0(OUTPUT_DIR,"data/event_catalog.csv"))
write_csv(missing_summary, paste0(OUTPUT_DIR,"data/missing_summary.csv"))
write_csv(warmup_summary,  paste0(OUTPUT_DIR,"data/warmup_summary.csv"))
write_csv(balance_results, paste0(OUTPUT_DIR,"data/balance_checks.csv"))

cat("\n=== Script 01 complete ===\n")
cat(sprintf("Output directory:     %s\n", OUTPUT_DIR))
cat(sprintf("Primary sample:       N = %d\n", nrow(df_full)))
cat(sprintf("MC1 filtered:         N = %d\n", nrow(df_mc)))
cat(sprintf("Attention filtered:   N = %d\n", nrow(df_att)))
cat("\nKey objects saved:\n")
cat(sprintf("  df_full            — primary analysis dataframe (N=%d)\n", nrow(df_full)))
cat("  df_mc              — MC1 filtered dataframe\n")
cat("  df_att             — attention filtered dataframe\n")
cat("  df_items           — item-level scores\n")
cat("  events             — all parsed events\n")
cat("  explanation_events — article-level explanation data\n")
cat("  removal_events     — article-level removal/restore data\n")
cat("  clicked_articles   — click sequences with ranks\n")
cat("  seen_articles      — exposure sequences\n")
cat("  warmup_summary     — warmup article selections\n")
cat("  session_starts     — first event timestamps\n")
cat("  dwell_data         — explanation dwell times\n")
cat("  balance_results    — randomisation balance checks\n")
cat("\nNext: run Script 02 — Descriptives and Reliability\n")
