############################## MA Code ##############################

# =============================================================================
# 1) Setup
# =============================================================================

##### 1.1 Loading Packages #####
library(solitude)
library(readr)
library(dplyr)
library(lubridate)
library(mgcv)
library(tidyr)
library(car)
library(psych)
library(tibble)
library(ggplot2)
library(nlme)
library(tidyverse)
library(stringr)
library(janitor)
library(purrr)
library(gratia)


##### 1.2 Preference Settings #####
options(scipen = 999) # number display setting


# =============================================================================
# 2) Data Ingestion
# =============================================================================

#Intrusions:
#eventbased: x_Intrusionsfragebogen_adhoc_self
#timebased 1: d_Reminder_substanceintrusionssincelast
#timebased 2: f_Reminder_substanceintrusionssincelast_2
#timebased 3: h_Reminder_substanceintrusionssincelast_3
# Postmonitoring: j_postmonitoring_ema

# ---------- File 1: d_Reminder_substanceintrusionssincelast.csv ----------
d1 <- read_csv("d_Reminder_substanceintrusionssincelast.csv", show_col_types = FALSE) %>%  # read raw EMA data
  mutate(session = as.character(session)) %>%                                              # ensure 'session' is character (because IDs often are)
  filter(!is.na(session), str_trim(session) != "", tolower(session) != "na") %>%           # drop missing/blank/'na' sessions
  rename(participant_id = session, timestamp = created) %>%                                # rename to clearer column names
  mutate(
    had_intrusion_since_last = case_when(                                                  # logical flag: any intrusions since last alarm?
      d_current_mc_moreintrusions == 2 ~ TRUE,                                             # 2 = participant reported intrusions
      d_current_mc_moreintrusions %in% c(1, 3) ~ FALSE,                                    # 1 or 3 = explicitly no intrusions
      TRUE ~ NA                                                                            # anything else (missing/other) = NA
    ),
    n_intrusions_since_last = suppressWarnings(as.numeric(d_current_mc_moreintrusions_howmany)), # count of intrusions (coerce to numeric)
    vividness = suppressWarnings(as.numeric(d_intrusion_vividness)),                        # intrusion vividness rating (1–10)
    nowness   = suppressWarnings(as.numeric(d_intrusion_nowness)),                          # “here-and-now” quality rating (1–10)
    distress  = suppressWarnings(as.numeric(d_intrusion_distress))                          # fear/distress rating (1–10)
  )

write_csv(d1, "d_Reminder_substanceintrusionssincelast_clean.csv")  # save cleaned dataset


# ---------- File 2: f_Reminder_substanceintrusionssincelast_2.csv ----------
d2 <- read_csv("f_Reminder_substanceintrusionssincelast_2.csv", show_col_types = FALSE) %>%
  mutate(session = as.character(session)) %>%
  filter(!is.na(session), str_trim(session) != "", tolower(session) != "na") %>%
  rename(participant_id = session, timestamp = created) %>%
  mutate(
    had_intrusion_since_last = case_when(
      f_current_mc_moreintrusions == 2 ~ TRUE,
      f_current_mc_moreintrusions %in% c(1, 3) ~ FALSE,
      TRUE ~ NA
    ),
    n_intrusions_since_last = suppressWarnings(as.numeric(f_current_mc_moreintrusions_howmany)),
    vividness = suppressWarnings(as.numeric(f_intrusionvividness)),
    nowness   = suppressWarnings(as.numeric(f_intrusion_nowness)),
    distress  = suppressWarnings(as.numeric(f_intrusion_distress))
  )
write_csv(d2, "f_Reminder_substanceintrusionssincelast_2_clean.csv")

# ---------- File 3: h_Reminder_substanceintrusionssincelast_3.csv ----------
d3 <- read_csv("h_Reminder_substanceintrusionssincelast_3.csv", show_col_types = FALSE) %>%
  mutate(session = as.character(session)) %>%
  filter(!is.na(session), str_trim(session) != "", tolower(session) != "na") %>%
  rename(participant_id = session, timestamp = created) %>%
  mutate(
    had_intrusion_since_last = case_when(
      h_current_mc_moreintrusions == 2 ~ TRUE,
      h_current_mc_moreintrusions %in% c(1, 3) ~ FALSE,
      TRUE ~ NA
    ),
    n_intrusions_since_last = suppressWarnings(as.numeric(h_current_mc_moreintrusions_howmany)),
    vividness = suppressWarnings(as.numeric(h_intrusion_vividness)),
    nowness   = suppressWarnings(as.numeric(h_intrusion_nowness)),
    distress  = suppressWarnings(as.numeric(h_intrusion_distress))
  )
write_csv(d3, "h_Reminder_substanceintrusionssincelast_3_clean.csv")


###### merge ######

# ---------- unify names to x_* and tag wave ----------
d1 <- d1 %>%
  rename_with(~ sub("^d_", "x_", .x)) %>%
  rename_with(~ sub("^x_intrusion(?=[A-Za-z])", "x_intrusion_", .x, perl=TRUE)) %>%
  rename(
    x_moreintrusions_flag  = had_intrusion_since_last,
    x_moreintrusions_count = n_intrusions_since_last
  ) %>%
  mutate(timepoint = "time1") %>%
  relocate(participant_id, timestamp, timepoint)

d2 <- d2 %>%
  rename_with(~ sub("^f_", "x_", .x)) %>%
  rename_with(~ sub("^x_intrusion(?=[A-Za-z])", "x_intrusion_", .x, perl=TRUE)) %>%
  rename(
    x_moreintrusions_flag  = had_intrusion_since_last,
    x_moreintrusions_count = n_intrusions_since_last
  ) %>%
  mutate(timepoint = "time2") %>%
  relocate(participant_id, timestamp, timepoint)

d3 <- d3 %>%
  rename_with(~ sub("^h_", "x_", .x)) %>%
  rename_with(~ sub("^x_intrusion(?=[A-Za-z])", "x_intrusion_", .x, perl=TRUE)) %>%
  rename(
    x_moreintrusions_flag  = had_intrusion_since_last,
    x_moreintrusions_count = n_intrusions_since_last
  ) %>%
  mutate(timepoint = "time3") %>%
  relocate(participant_id, timestamp, timepoint)

# fix: character to allow merge to work
d1$x_current_mc_substances_type <- as.character(d1$x_current_mc_substances_type)
d2$x_current_mc_substances_type <- as.character(d2$x_current_mc_substances_type)
d3$x_current_mc_substances_type <- as.character(d3$x_current_mc_substances_type)

# ---------- merge----------
timebased_all <- bind_rows(d1, d2, d3) %>%
  mutate(timepoint = factor(timepoint, levels = c("time1","time2","time3"))) %>%
  arrange(participant_id, timestamp)
# ---------- & save ----------
dir.create("cleaned", showWarnings = FALSE)
ts <- format(Sys.time(), "%Y%m%d-%H%M%S")
write_csv(timebased_all, file.path("cleaned", paste0("substanceintrusions_timebased_merged_xschema_", ts, ".csv")))


#### event based data ####
ev <- read_csv("x_Intrusionsfragebogen_adhoc_self.csv", show_col_types = FALSE) %>%
  filter(!is.na(session), str_trim(session) != "", tolower(session) != "na") %>%
  rename(participant_id = session, timestamp = created) %>%
  mutate(timepoint = "event") %>%
  relocate(participant_id, timestamp, timepoint)




# drop rows where ALL four are NA; keep everything else 
ev_pruned <- ev %>%
  filter(!(is.na(x_intrusion_distress) &
             is.na(x_intrusion_nowness) &
             is.na(x_intrusion_vividness) &
             is.na(x_intrusion_timesince)))

# stack with your time-based data and sort
all_intrusions <- bind_rows(timebased_all, ev_pruned) %>%
  arrange(participant_id, timestamp)

# postmonitoring data
post <- read_csv("j_postmonitoring_ema.csv", show_col_types = FALSE) %>%
  filter(!is.na(session), str_trim(session) != "", tolower(session) != "na") %>%
  rename(participant_id = session,
         post_timestamp = created) %>%
  rename_with(~ paste0("post_", sub("^j_", "", .x)), starts_with("j_")) %>%
  relocate(participant_id, post_timestamp)

# fix duplicate values. keep newest per participant
post_one <- post %>%
  arrange(participant_id, desc(post_timestamp)) %>%
  distinct(participant_id, .keep_all = TRUE)

# clean join (many rows in all_intrusions → one row in post_one)
all_with_post <- all_intrusions %>%
  left_join(post_one, by = "participant_id")

# deleting all vars I don't need for better overview
cols_keep <- c(
  "participant_id",
  "timestamp",
  "timepoint",
  "x_current_mc_moreintrusions",
  "x_current_mc_moreintrusions_howmany",
  "x_current_time_moreintrusions_1",
  "x_current_time_moreintrusions_1ofmore",
  "x_current_time_moreintrusions_2",
  "x_current_time_moreintrusions_3",
  "x_current_time_moreintrusions_4",
  "x_current_time_moreintrusions_morethan4",
  "x_current_mc_mostdistressing_2",
  "x_current_mc_mostdistressing_3",
  "x_current_mc_mostdistressing_4",
  "x_current_mc_mostdistressing_morethan4",
  "x_current_mc_mostdistressing_morethan4_when",
  "x_intrusion_vividness",
  "x_intrusion_nowness",
  "x_intrusion_distress",
  "x_moreintrusions_flag",
  "x_moreintrusions_count",
  "vividness",
  "nowness",
  "distress",
  "x_intrusion_timesince",
  "post_mc_postmonitoring_coverage",
  "post_mc_postmonitoring_frequency",
  "post_text_postmonitoring_changeinintrusionstext"
)

all_with_post <- all_with_post %>%
  dplyr::select(dplyr::any_of(cols_keep)) %>%
  dplyr::relocate(participant_id, timestamp, timepoint)



# add the matching MIMIC IDs & force non-matches to NA
all_with_post <- all_with_post %>%
  mutate(
    baseline_text_ID = dplyr::recode(
      participant_id,
      "m_pZb1shEIZNSwJR1H0lOXZZbLak6EiokiiTpJeFTz6iIbvo3AsPcREUT0KQyxNn" = "mimic_001",
      "GtrOPMGCXUIHZpH7rxp9cnm-fOv3Wk96uetB-UxEXgan6GsOIytkLOTkZ66XlEuL" = "mimic_002",
      "fv3CRy4yRDAJQ0jFR65Rlu7zynoV_DXrCanTjKeB1_icEgVviv4uxj6H0G6m6vu1" = "mimic_003",
      "SzR_p81Ij-dcwYUUABNUEuI9TvIyLN4Fk52cPRS-j6cgBkjzMfsuSLzw4dqx4CL3" = "mimic_004",
      "AbEkOy9WNE0UPxriOZY2uu8WOt_AHZNGMU2gM3PaTmiWpozj1tEfNfNogyhjSkKh" = "mimic_005",
      .default = NA_character_           # <= important: unmatched -> NA
    )
  ) %>%
  filter(!is.na(baseline_text_ID) & str_starts(baseline_text_ID, "mimic"))




# list all unique participant IDs (sorted) from all_with_post
ids <- all_with_post %>%
  dplyr::filter(!is.na(participant_id)) %>%
  dplyr::distinct(participant_id) %>%
  dplyr::arrange(participant_id)

ids




# ---- Spaghetti plot (RAW / before cleaning) ---- for first look

pre_spag <- all_with_post %>%
  filter(timepoint %in% c("time1","time2","time3")) %>%  # scheduled prompts only
  mutate(ts = suppressWarnings(lubridate::ymd_hms(timestamp, tz = "Europe/Zurich"))) %>%  # parse to POSIXct
  group_by(participant_id) %>%
  mutate(day_idx = dense_rank(as.Date(ts))) %>%  # within-person study-day index (1,2,3,...)
  ungroup()


# mark overlaps (allow tiny rounding tolerance just in case)
eps <- 1e-8
plot_df <- pre_spag %>%
  mutate(
    overlap = !is.na(x_intrusion_vividness) & !is.na(x_intrusion_distress) &
      abs(x_intrusion_vividness - x_intrusion_distress) <= eps
  )

ggplot(plot_df, aes(x = day_idx)) +
  # vividness (blue) where not overlapping
  geom_point(
    data = subset(plot_df, !overlap & !is.na(x_intrusion_vividness)),
    aes(y = x_intrusion_vividness),
    color = "#0038A8", size = 1.9, alpha = 0.95
  ) +
  # distress (red) where not overlapping
  geom_point(
    data = subset(plot_df, !overlap & !is.na(x_intrusion_distress)),
    aes(y = x_intrusion_distress),
    color = "#D60270", size = 1.9, alpha = 0.95
  ) +
  # overlapping points (purple)
  geom_point(
    data = subset(plot_df, overlap),
    aes(y = x_intrusion_vividness),              # same as distress when overlap == TRUE
    color = "#9B4F96", size = 2.3, alpha = 0.95
  ) +
  facet_wrap(~ baseline_text_ID, ncol = 4) +
  theme_bw() +
  labs(
    title = "Vividness & Distress over time (raw, pre-clean)",
    x = "Study day (per baseline ID)",
    y = "Rating (vividness = blue, distress = red, overlap = purple)"
  )  +
  coord_cartesian(ylim = c(0, 10)) +                     # view range 0–10 without dropping data
  scale_y_continuous(breaks = 0:10, expand = c(0, 0))    # ticks at every integer, no padding



# display content of "post_text_postmonitoring_change_inintrusionstext" var for each participant

all_with_post %>%
  dplyr::select(
    baseline_text_ID, participant_id,
    post_free_text = dplyr::matches("^post_text_postmonitoring_change")
  ) %>%
  dplyr::distinct() %>%
  dplyr::mutate(post_free_text = stringr::str_squish(as.character(post_free_text))) %>%
  dplyr::filter(!is.na(post_free_text), nzchar(post_free_text)) %>%
  dplyr::arrange(baseline_text_ID, participant_id) %>%
  print(n = Inf)




####REMIDNER that mimic_006s ema for the first 3 days needs to be deleted, bc its for a diff memory.



# =============================================================================
# 3) Cleaning with Compliance Rules
# =============================================================================

# ---- Compliance table: counts, percentages, post items, keep-flag ----
compliance <- all_with_post %>%
  filter(timepoint %in% c("time1","time2","time3")) %>%   # only scheduled prompts
  group_by(baseline_text_ID) %>%                          # aggregate by mimic code
  summarise(
    n_answered = sum(!is.na(x_current_mc_moreintrusions)),# #answered time-based prompts
    .groups = "drop"
  ) %>%
  # add post-monitoring self-report items (coverage & frequency) per participant
  left_join(
    all_with_post %>%
      distinct(
        baseline_text_ID,                                 # one row per participant
        post_mc_postmonitoring_coverage,                  # self-reported coverage
      ),
    by = "baseline_text_ID"
  ) %>%
  # bring back the original participant_id alongside the mimic code
  # (in case you still want to filter by participant_id downstream)
  left_join(
    all_with_post %>%
      distinct(baseline_text_ID, participant_id),         # stable mapping: mimic <-> participant_id
    by = "baseline_text_ID"
  ) %>%
  mutate(
    expected  = 24L,                                      # expected prompts (8 days * 3/day)
    pct       = n_answered / expected,                    # compliance proportion
    pct_label = sprintf("%.1f%%", 100 * pct),             # readable percentage label
    # coerce post items to numeric for the keep-rule comparisons
    post_cov  = as.numeric(post_mc_postmonitoring_coverage),
    # keep-rule:
    #  - keep if >= 17 answered
    #  - OR if 9 answered AND (coverage >= 3)
    keep = (n_answered >= 17) | (n_answered >= 9 & (post_cov >= 3 ))
  ) %>%
  arrange(desc(pct), baseline_text_ID) %>%                 # sort by compliance, then by ID
  rename(mimic_code = baseline_text_ID)                    # nicer display name for mimic code

# quick look (optional)
compliance %>%
  select(mimic_code, participant_id, n_answered, expected, pct_label, post_cov, keep)

# ---- Build keepers using participant_id ----
keepers <- compliance %>%
  filter(keep) %>%
  select(participant_id)

# ---- Filter the full dataset to compliant participants ----
ma_data <- all_with_post %>%
  semi_join(keepers, by = "participant_id") %>%           # keep only rows from kept participants
  arrange(baseline_text_ID, timestamp) %>%                  # tidy ordering
  relocate(baseline_text_ID, .before = 1)                # put baseline_text_ID as the leftmost column






# ---- Spaghetti plot (POST / after cleaning) ----

post_spag <- ma_data %>%
  filter(timepoint %in% c("time1","time2","time3")) %>%
  mutate(ts = suppressWarnings(lubridate::ymd_hms(timestamp, tz = "Europe/Zurich"))) %>%
  group_by(baseline_text_ID) %>%                             # index per mimic code
  mutate(day_idx = dense_rank(as.Date(ts))) %>%
  ungroup()

# detect exact overlaps (set eps > 0 if you want tolerance)
eps <- 0
plot_df <- post_spag %>%
  mutate(
    overlap = !is.na(x_intrusion_vividness) & !is.na(x_intrusion_distress) &
      abs(x_intrusion_vividness - x_intrusion_distress) <= eps
  )

# daily means for clean lines (one value per day per metric)
vivid_day <- post_spag %>%
  group_by(baseline_text_ID, day_idx) %>%
  summarise(vivid = mean(x_intrusion_vividness, na.rm = TRUE), .groups = "drop") %>%
  arrange(baseline_text_ID, day_idx) %>%
  group_by(baseline_text_ID) %>%
  mutate(n_days = sum(!is.na(vivid))) %>%
  ungroup()

distr_day <- post_spag %>%
  group_by(baseline_text_ID, day_idx) %>%
  summarise(distr = mean(x_intrusion_distress, na.rm = TRUE), .groups = "drop") %>%
  arrange(baseline_text_ID, day_idx) %>%
  group_by(baseline_text_ID) %>%
  mutate(n_days = sum(!is.na(distr))) %>%
  ungroup()

ggplot() +
  # lines: only if that metric has ≥2 valid days for the participant
  geom_line(data = subset(vivid_day, n_days >= 2 & !is.na(vivid)),
            aes(day_idx, vivid, group = baseline_text_ID),
            color = "#6495ED", linewidth = 0.7) +
  geom_line(data = subset(distr_day, n_days >= 2 & !is.na(distr)),
            aes(day_idx, distr, group = baseline_text_ID),
            color = "#B22222", linewidth = 0.7) +
  # dots: vividness (blue), distress (red), overlaps (purple)
  geom_point(data = plot_df, aes(day_idx, x_intrusion_vividness),
             color = "#6495ED", size = 1.9, alpha = 0.95) +
  geom_point(data = plot_df, aes(day_idx, x_intrusion_distress),
             color = "#B22222", size = 1.9, alpha = 0.95) +
  geom_point(data = subset(plot_df, overlap),
             aes(day_idx, x_intrusion_vividness),
             color = "#8A2BE2", size = 2.3, alpha = 0.95) +
  facet_wrap(~ baseline_text_ID, ncol = 4) +
  theme_bw() +
  labs(
    title = "Vividness & Distress over time (post-clean)",
    x = "Study day (per baseline ID)",
    y = "Rating"
  ) +
  coord_cartesian(ylim = c(0, 10)) +                     # view range 0–10 without dropping data
  scale_y_continuous(breaks = 0:10, expand = c(0, 0))    # ticks at every integer, no padding



# =============================================================================
# 4) Baseline Merge (BY baseline_text_ID, after compliance) + Prescreening for age
# =============================================================================

# 1) Load baseline
baseline_raw <- read_csv2("baseline_06102025.csv", show_col_types = FALSE)

# 2) Keep only needed columns + fix the mimic_03 typo
baseline_keep <- c(
  "session_id",
  "baseline_mc_STADI_17_traitaufgeregtheit_gelassenheitfehlen",
  "baseline_mc_STADI_18_traitbesorgnis_besorgtueberzukunft",
  "baseline_mc_STADI_13_traitaufgeregtheit_leichtnervoes",
  "baseline_mc_STADI_14_traitbesorgnis_schlimmstesausmalen",
  "baseline_mc_STADI_9_traitaufgeregtheit_hektisch",
  "baseline_mc_STADI_10_traitbesorgnis_beunruhigtueberzukunft",
  "baseline_mc_STADI_5_traitaufgeregtheit_schnellangespannt",
  "baseline_mc_STADI_6_traitbesorgnis_furchtvorzukunft",
  "baseline_mc_STADI_1_traitaufgeregtheit_gespanntenerven",
  "baseline_mc_STADI_2_traitbesorgnis_sorgenueberprobleme",
  "baseline_mc_DEMO_education",
  "baseline_text_DEMO_education_other",
  "baseline_number_DEMO_education_years",
  "baseline_text_ID",
  "baseline_mc_DEMO_sex",
  "baseline_binary_DEMO_genderdysphoria",
  "baseline_binary_DEMO_gender"
)

baseline_raw <- baseline_raw %>%
  dplyr::select(dplyr::any_of(baseline_keep)) %>%
  mutate(baseline_text_ID = dplyr::if_else(baseline_text_ID == "mimic_03",
                                           "mimic_003", baseline_text_ID)) %>%
  relocate(baseline_text_ID, .before = 1)

# 3) Merge onto ma_data by baseline_text_ID (assumes ma_data already has it)
stopifnot("baseline_text_ID" %in% names(ma_data))

ma_data <- ma_data %>%
  relocate(baseline_text_ID, .before = 1) %>%
  left_join(baseline_raw, by = "baseline_text_ID")

# (Optional) peek IDs
ids <- ma_data %>%
  dplyr::filter(!is.na(participant_id)) %>%
  dplyr::distinct(participant_id) %>%
  dplyr::arrange(participant_id)
ids




# --- Rename baseline-derived columns inside ma_data ---

ma_data <- ma_data %>%
  rename(
    participant_id_baseline = session_id,
    
    # STADI → arousal (Traitaufgeregtheit)
    stadi_trait_arousal_1 = baseline_mc_STADI_1_traitaufgeregtheit_gespanntenerven,
    stadi_trait_arousal_2 = baseline_mc_STADI_5_traitaufgeregtheit_schnellangespannt,
    stadi_trait_arousal_3 = baseline_mc_STADI_9_traitaufgeregtheit_hektisch,
    stadi_trait_arousal_4 = baseline_mc_STADI_13_traitaufgeregtheit_leichtnervoes,
    stadi_trait_arousal_5 = baseline_mc_STADI_17_traitaufgeregtheit_gelassenheitfehlen,
    
    # STADI → worry (Traitbesorgnis)
    stadi_trait_worry_1   = baseline_mc_STADI_2_traitbesorgnis_sorgenueberprobleme,
    stadi_trait_worry_2   = baseline_mc_STADI_6_traitbesorgnis_furchtvorzukunft,
    stadi_trait_worry_3   = baseline_mc_STADI_10_traitbesorgnis_beunruhigtueberzukunft,
    stadi_trait_worry_4   = baseline_mc_STADI_14_traitbesorgnis_schlimmstesausmalen,
    stadi_trait_worry_5   = baseline_mc_STADI_18_traitbesorgnis_besorgtueberzukunft,
    
    # Demographics
    years_education       = baseline_number_DEMO_education_years,
    gender                = baseline_mc_DEMO_sex
  ) %>%
  relocate(participant_id_baseline, .after = participant_id)




# gender as text
ma_data <- ma_data %>%
  mutate(
    gender = stringr::str_trim(as.character(gender)),
    gender = dplyr::case_when(
      gender == "1" ~ "male",
      gender == "2" ~ "female",
      TRUE          ~ "other"
    ),
    gender = factor(gender, levels = c("female","male","other"))
  )


 
#### Prescreening for age

# --- Load prescreening (semicolon-delimited) ---
prescreening_raw <- readr::read_delim(
  "prescreening_06102025.csv",
  delim = ";",
  show_col_types = FALSE,
  locale = readr::locale(encoding = "UTF-8")
)

# add the matching MIMIC IDs (using prescreening_text_studyID_creation)
prescreening_raw <- prescreening_raw %>%
  dplyr::mutate(
    baseline_text_ID = dplyr::recode(
      as.character(prescreening_text_studyID_creation),
      "WAIN10" = "mimic_001",
      "ADNI03" = "mimic_002",
      "DAAV07" = "mimic_003",
      "TEEL05" = "mimic_004",
      "ALSI02" = "mimic_005",
      .default = NA_character_
    )
  )

# delete all that have NA in the new var
prescreening_raw <- prescreening_raw %>%
  dplyr::filter(!is.na(baseline_text_ID))

# fix: delete duplicate mimic_002:
prescreening_raw <- prescreening_raw %>%
  dplyr::filter(!(prescreening_consent_continuation %in% c(-77, "-77")))

# fix: mimic_005 missing age (verbally confiremd on study day one, documented on the verbal fluency-files)
prescreening_raw <- prescreening_raw %>%
  dplyr::mutate(
    prescreening_number_age = dplyr::if_else(
      baseline_text_ID == "mimic_005",
      31,
      suppressWarnings(as.numeric(prescreening_number_age))
    )
  )

#fix: rename
prescreening_raw <- prescreening_raw %>%
  dplyr::rename(age = prescreening_number_age)



# merge into ma_data
# Prescreening: keep ID + numeric age, one row per ID
prescreening_age <- prescreening_raw %>%
  dplyr::select(baseline_text_ID, age) %>%                 # only what we need
  dplyr::mutate(age = suppressWarnings(as.numeric(age))) %>% # ensure numeric
  dplyr::filter(!is.na(baseline_text_ID)) %>%
  dplyr::distinct(baseline_text_ID, .keep_all = TRUE)      # unique per ID

# Join to ma_data -> this creates a new column `age`
ma_data <- ma_data %>%
  dplyr::left_join(prescreening_age, by = "baseline_text_ID") %>%
  dplyr::relocate(age, .after = gender)                    #place age near demographics






#fix because condition currently not anywhere in the data files


# make a condition map (cathodal, anodal, sham, repeat)
conds <- c("cathodal","anodal","sham")

cond_map <- ma_data %>%
  distinct(participant_id) %>%
  arrange(participant_id) %>%
  mutate(condition = factor(conds[(row_number()-1) %% length(conds) + 1],
                            levels = conds))

# attach to your data
ma_data <- ma_data %>% left_join(cond_map, by = "participant_id")

# quick check
ma_data %>% count(condition)





###### Additional vars: build time_of_intrusion_1..5 from the survey fields ######

# fields that can hold clock times
time_cols <- c(
  "x_current_time_moreintrusions_1",          # used when exactly 1 intrusion
  "x_current_time_moreintrusions_1ofmore",    # the first when there were 2+
  "x_current_time_moreintrusions_2",
  "x_current_time_moreintrusions_3",
  "x_current_time_moreintrusions_4",
  "x_current_time_moreintrusions_morethan4",  # the 5th/“>4” bucket
  "x_current_mc_mostdistressing_morethan4_when" # time of most-distressing when >4
)

ma_data <- ma_data %>%
  # treat empty strings as NA for the time columns
  dplyr::mutate(across(dplyr::all_of(time_cols),
                       ~ dplyr::na_if(as.character(.x), ""))) %>%
  # helpers
  mutate(
    flag    = suppressWarnings(as.numeric(x_current_mc_moreintrusions)),          # 2 = yes
    howmany = suppressWarnings(as.numeric(x_current_mc_moreintrusions_howmany)),
    ts      = suppressWarnings(lubridate::ymd_hms(timestamp, tz = "Europe/Zurich")),
    d       = as.Date(ts),
    
    # do we have at least one intrusion?
    has_one = (flag == 2) & (
      (!is.na(howmany) & howmany >= 1) |
        (is.na(howmany) & (!is.na(x_current_time_moreintrusions_1) |
                             !is.na(x_current_time_moreintrusions_1ofmore)))
    ),
    
    # pick raw clock strings for each slot
    t1_str = dplyr::case_when(
      !has_one ~ NA_character_,
      # exactly one → time lives in *_1
      is.na(howmany) | howmany <= 1 ~ as.character(x_current_time_moreintrusions_1),
      # 2+ → first lives in *_1ofmore (fallback to *_1 if needed)
      howmany >= 2 ~ as.character(dplyr::coalesce(
        x_current_time_moreintrusions_1ofmore,
        x_current_time_moreintrusions_1
      ))
    ),
    t2_str = dplyr::if_else(has_one & !is.na(howmany) & howmany >= 2,
                            as.character(x_current_time_moreintrusions_2), NA_character_),
    t3_str = dplyr::if_else(has_one & !is.na(howmany) & howmany >= 3,
                            as.character(x_current_time_moreintrusions_3), NA_character_),
    t4_str = dplyr::if_else(has_one & !is.na(howmany) & howmany >= 4,
                            as.character(x_current_time_moreintrusions_4), NA_character_),
    # represent “5 or more” with the *_morethan4 field as the 5th slot
    t5_str = dplyr::if_else(has_one & !is.na(howmany) & howmany > 4,
                            as.character(x_current_time_moreintrusions_morethan4), NA_character_),
    
    # combine each clock string with the row's date
    time_of_intrusion_1 = suppressWarnings(lubridate::ymd_hms(paste(d, t1_str), tz = "Europe/Zurich")),
    time_of_intrusion_2 = suppressWarnings(lubridate::ymd_hms(paste(d, t2_str), tz = "Europe/Zurich")),
    time_of_intrusion_3 = suppressWarnings(lubridate::ymd_hms(paste(d, t3_str), tz = "Europe/Zurich")),
    time_of_intrusion_4 = suppressWarnings(lubridate::ymd_hms(paste(d, t4_str), tz = "Europe/Zurich")),
    time_of_intrusion_5 = suppressWarnings(lubridate::ymd_hms(paste(d, t5_str), tz = "Europe/Zurich"))
  ) %>%
  # apply the “if clock time is later than prompt, it happened the day before” rule
  mutate(
    across(
      c(time_of_intrusion_1, time_of_intrusion_2, time_of_intrusion_3,
        time_of_intrusion_4, time_of_intrusion_5),
      ~ dplyr::if_else(!is.na(.x) & !is.na(ts) & .x > ts,
                       .x - lubridate::days(1), .x)
    )
  ) %>%
  # choose the PRIMARY intrusion time (most distressing if 2+; else the only one)
  mutate(
    # if >4 and a special "most distressing WHEN" clock is provided, build that first
    md_gt4_when = suppressWarnings(
      lubridate::ymd_hms(paste(d, as.character(x_current_mc_mostdistressing_morethan4_when)), tz = "Europe/Zurich")
    ),
    md_gt4_when = dplyr::if_else(!is.na(md_gt4_when) & !is.na(ts) & md_gt4_when > ts,
                                 md_gt4_when - lubridate::days(1), md_gt4_when),
    
    primary_idx = dplyr::case_when(
      # single (or unknown) count → slot 1
      flag == 2 & (is.na(howmany) | howmany <= 1) ~ 1L,
      # choose among 1..2, 1..3, 1..4 depending on howmany
      !is.na(howmany) & howmany == 2 ~ suppressWarnings(as.integer(x_current_mc_mostdistressing_2)),
      !is.na(howmany) & howmany == 3 ~ suppressWarnings(as.integer(x_current_mc_mostdistressing_3)),
      !is.na(howmany) & howmany >= 4 ~ suppressWarnings(as.integer(x_current_mc_mostdistressing_4)),
      TRUE ~ NA_integer_
    ),
    
    time_of_intrusion_primary = dplyr::coalesce(
      # if >4 and a specific “when” for the most-distressing exists, use it
      dplyr::if_else(!is.na(howmany) & howmany > 4 & !is.na(md_gt4_when), md_gt4_when, as.POSIXct(NA_real_, origin="1970-01-01", tz="Europe/Zurich")),
      # otherwise map the chosen index to the corresponding slot
      dplyr::case_when(
        !is.na(primary_idx) & primary_idx == 1L ~ time_of_intrusion_1,
        !is.na(primary_idx) & primary_idx == 2L ~ time_of_intrusion_2,
        !is.na(primary_idx) & primary_idx == 3L ~ time_of_intrusion_3,
        !is.na(primary_idx) & primary_idx == 4L ~ time_of_intrusion_4,
        TRUE ~ as.POSIXct(NA_real_, origin="1970-01-01", tz="Europe/Zurich")
      ),
      # ultimate fallback
      time_of_intrusion_1
    )
  ) %>%
  # clean up helper columns
  select(-flag, -howmany, -has_one, -t1_str, -t2_str, -t3_str, -t4_str, -t5_str, -d, -ts, -md_gt4_when, -primary_idx)







# derive event intrusion time = timestamp - x_intrusion_timesince (minutes)
ma_data <- ma_data %>%
  mutate(
    timestamp = suppressWarnings(lubridate::ymd_hms(timestamp, tz = "Europe/Zurich")),
    mins_since = suppressWarnings(as.numeric(x_intrusion_timesince)),
    mins_since = dplyr::if_else(is.na(mins_since), NA_real_, pmax(mins_since, 0)),  # no negatives
    time_of_intrusion_event = dplyr::case_when(
      timepoint == "event" & !is.na(mins_since) ~ timestamp - lubridate::minutes(mins_since),
      timepoint == "event" &  is.na(mins_since) ~ timestamp,  # fallback if minutes missing
      TRUE ~ as.POSIXct(NA_real_, origin = "1970-01-01", tz = "Europe/Zurich")
    )
  ) %>%
  select(-mins_since)

# final single time variable used everywhere downstream:
# prefer primary (most-distressing) > event-based derived time > first slot as fallback
ma_data <- ma_data %>%
  mutate(time_of_intrusion = dplyr::coalesce(
    time_of_intrusion_primary,
    time_of_intrusion_event,
    time_of_intrusion_1
  ))



#-----------------------------------------------------------------------------
# Note: >4 intrusions should be handled via x_current_mc_mostdistressing_morethan4_when.
# This logic is implemented, but if we ever have a participant with >4 in a time EMA,
# double-check that the “most distressing WHEN” time was captured and applied correctly.
#----------------------------------------------------------------------------- 


# keep a version with all rows
ma_data_full <- ma_data


# delete all rows without an intrusion
ma_data <- ma_data %>%
  dplyr::filter(!is.na(time_of_intrusion)) %>%   # keep only rows where an intrusion time exists
  dplyr::arrange(participant_id, time_of_intrusion)






# =============================================================================
# Start date (based on final time_of_intrusion) + study day
# =============================================================================


# Allowed start dates (European dmy)
valid_start_dates <- dmy(c("13.09.2025", "20.09.2025", "04.10.2025", "13.10.2025"))

# First intrusion day per participant
first_seen <- ma_data %>%
  filter(!is.na(participant_id), !is.na(time_of_intrusion)) %>%
  group_by(participant_id) %>%
  summarise(first_date = date(min(time_of_intrusion, na.rm = TRUE)), .groups = "drop")

# Vectorized nearest valid start date ≤ first_date
idx <- findInterval(first_seen$first_date, valid_start_dates)  # 0..length(valid_start_dates)
start_date_vec <- as.Date(NA)
start_date_vec[idx > 0] <- valid_start_dates[idx[idx > 0]]

starts <- first_seen %>%
  mutate(start_date = start_date_vec)

# Merge and compute study_day from time_of_intrusion
ma_data <- ma_data %>%
  left_join(starts, by = "participant_id") %>%
  mutate(
    intrusion_date = date(time_of_intrusion),
    study_day = if_else(
      !is.na(start_date) & !is.na(intrusion_date),
      as.integer(intrusion_date - start_date) + 1L,
      NA_integer_
    )
  ) %>%
  select(-intrusion_date)



##### making the within vars


# Anchor within-person time to the VALID cohort start date (not first logged intrusion)
# Assumes: start_date (Date) and time_of_intrusion (POSIXct) already exist.

ma_data <- ma_data %>%
  dplyr::mutate(
    t0_anchor = dplyr::if_else(
      !is.na(start_date),
      as.POSIXct(start_date, tz = "Europe/Zurich"),  # midnight on valid start day
      as.POSIXct(NA)
    )
  ) %>%
  dplyr::group_by(participant_id) %>%
  dplyr::mutate(
    time_hours_within = dplyr::if_else(
      !is.na(time_of_intrusion) & !is.na(t0_anchor),
      as.numeric(difftime(time_of_intrusion, t0_anchor, units = "hours")),
      NA_real_
    ),
    time_days_within  = time_hours_within / 24,                  # continuous days since valid start
    prompt_index      = dplyr::if_else(!is.na(time_of_intrusion), # keeps your per-person ordering
                                       as.integer(dplyr::dense_rank(time_of_intrusion)),
                                       NA_integer_)
  ) %>%
  dplyr::ungroup() %>%
  dplyr::select(-t0_anchor)



# add these new vars to ma_data_full aswell

# Make sure timestamp is parsed
ma_data_full <- ma_data_full %>%
  dplyr::mutate(timestamp = suppressWarnings(lubridate::ymd_hms(timestamp, tz = "Europe/Zurich")))

# Add start_date, study_day (based on the row's calendar day), and within-person vars
ma_data_full <- ma_data_full %>%
  dplyr::left_join(starts, by = "participant_id") %>%
  dplyr::mutate(
    row_time = dplyr::coalesce(time_of_intrusion, timestamp),   # use intrusion time if present, else prompt time
    row_day  = lubridate::date(row_time),
    study_day = dplyr::if_else(
      !is.na(start_date) & !is.na(row_day),
      as.integer(row_day - start_date) + 1L,
      NA_integer_
    ),
    t0_anchor = dplyr::if_else(
      !is.na(start_date),
      as.POSIXct(start_date, tz = "Europe/Zurich"),             # midnight of valid start
      as.POSIXct(NA)
    )
  ) %>%
  dplyr::group_by(participant_id) %>%
  dplyr::mutate(
    # within-person time only makes sense for actual intrusions → NA for non-intrusion rows
    time_hours_within = dplyr::if_else(
      !is.na(time_of_intrusion) & !is.na(t0_anchor),
      as.numeric(difftime(time_of_intrusion, t0_anchor, units = "hours")),
      NA_real_
    ),
    time_days_within  = time_hours_within / 24,
    prompt_index      = dplyr::if_else(!is.na(time_of_intrusion),
                                       as.integer(dplyr::dense_rank(time_of_intrusion)),
                                       NA_integer_)
  ) %>%
  dplyr::ungroup() %>%
  dplyr::select(-t0_anchor, -row_time, -row_day)



# daily frequency calculation

# ---- 1) Count ALL intrusions per participant × day (uses all slots, not just 'primary') ----
intrusion_time_cols <- c("time_of_intrusion_event",
                         "time_of_intrusion_1","time_of_intrusion_2",
                         "time_of_intrusion_3","time_of_intrusion_4",
                         "time_of_intrusion_5")

intrusions_per_day <- ma_data_full %>%
  # keep only the columns that actually exist in your data
  dplyr::select(participant_id, dplyr::any_of(intrusion_time_cols)) %>%
  tidyr::pivot_longer(
    cols = -participant_id,
    values_to = "intrusion_time",
    values_drop_na = TRUE
  ) %>%
  transmute(participant_id, day_date = lubridate::date(intrusion_time)) %>%
  count(participant_id, day_date, name = "x_intrusion_frequency")

# ---- 2) Span: from valid start_date to max(start_date+7, last observed day in ma_data_full) ----
span <- ma_data_full %>%
  group_by(participant_id) %>%
  summarise(
    start_date = first(na.omit(start_date)),
    last_obs_day = suppressWarnings(max(lubridate::date(coalesce(time_of_intrusion, timestamp)), na.rm = TRUE)),
    .groups = "drop"
  ) %>%
  mutate(
    last_obs_day = ifelse(is.finite(as.numeric(last_obs_day)), last_obs_day, as.Date(NA)),
    end_date = coalesce(pmax(start_date + lubridate::days(7), last_obs_day), start_date + lubridate::days(7))
  ) %>%
  filter(!is.na(start_date), end_date >= start_date)

# ---- 3) Full daily grid + attach frequency + study_day ----
df_freq_complete <- span %>%
  rowwise() %>%
  mutate(day_date = list(seq.Date(start_date, end_date, by = "day"))) %>%
  unnest(day_date) %>%
  ungroup() %>%
  left_join(intrusions_per_day, by = c("participant_id","day_date")) %>%
  mutate(
    x_intrusion_frequency = coalesce(x_intrusion_frequency, 0L),
    study_day = as.integer(day_date - start_date) + 1L
  ) %>%
  arrange(participant_id, day_date)





# --- Sort ma_data by baseline + time ---
ma_data <- ma_data %>%
  dplyr::arrange(baseline_text_ID, time_of_intrusion, timestamp)



# --- Ensure baseline_text_ID is on the daily frequency table and sort it ---
# map participant -> baseline once
id_map <- ma_data_full %>%
  dplyr::distinct(participant_id, baseline_text_ID)


# covariates to add
covars <- ma_data_full %>%
  dplyr::distinct(participant_id, age, years_education, condition, gender)

df_freq_complete <- df_freq_complete %>%
  dplyr::left_join(id_map,  by = "participant_id") %>%
  dplyr::left_join(covars,  by = "participant_id") %>%
  dplyr::relocate(baseline_text_ID, age, years_education, gender, .before = 1) %>%
  dplyr::arrange(baseline_text_ID, participant_id, day_date)


#--------------------------------------------------------------------------------------------------------------------
# INSPECT Participants with a mimic code that don't show up here. why? did they have 0 intrusions? of compliace-issues?
#-------------------------------------------------------------------------------------------------------------------









##### final Spaghetti Plot ###### Graph 
# Visualizes vividness & distress trajectories across study days for each participant
# Includes:
# - lines: daily means from time-based prompts only
# - dots: all intrusions with ratings (vividness = blue, distress = red, overlap = purple)
# - grey stack at bottom: counts ALL intrusions per day (event + 1..5 slots), at 0.25, 0.5, 0.75, ...

# ---- build plotting dataset with *true* intrusion time & study day ----
merged_spag <- ma_data %>%
  dplyr::filter(!is.na(time_of_intrusion) & (!is.na(x_intrusion_vividness) | !is.na(x_intrusion_distress))) %>%
  dplyr::mutate(
    ts = suppressWarnings(lubridate::ymd_hms(time_of_intrusion, tz = "Europe/Zurich")),
    study_day = dplyr::if_else(!is.na(study_day),
                               study_day,
                               as.integer(lubridate::date(ts) - start_date) + 1L)
  )

# detect exact overlaps (set eps > 0 if you want tolerance)
eps <- 0
plot_df <- merged_spag %>%
  dplyr::mutate(
    overlap = !is.na(x_intrusion_vividness) & !is.na(x_intrusion_distress) &
      abs(x_intrusion_vividness - x_intrusion_distress) <= eps
  )

# daily means for clean lines (one value per day per metric)
vivid_day <- merged_spag %>%
  dplyr::group_by(baseline_text_ID, study_day) %>%
  dplyr::summarise(vivid = mean(x_intrusion_vividness, na.rm = TRUE), .groups = "drop") %>%
  dplyr::arrange(baseline_text_ID, study_day) %>%
  dplyr::group_by(baseline_text_ID) %>%
  dplyr::mutate(n_days = sum(!is.na(vivid))) %>%
  dplyr::ungroup()

distr_day <- merged_spag %>%
  dplyr::group_by(baseline_text_ID, study_day) %>%
  dplyr::summarise(distr = mean(x_intrusion_distress, na.rm = TRUE), .groups = "drop") %>%
  dplyr::arrange(baseline_text_ID, study_day) %>%
  dplyr::group_by(baseline_text_ID) %>%
  dplyr::mutate(n_days = sum(!is.na(distr))) %>%
  dplyr::ungroup()

###### Grey stack: all intrusions per day (event + 1..5), stacked at 0.25, 0.5, 0.75, ... ######
intrusion_time_cols <- c(
  "time_of_intrusion_event",
  "time_of_intrusion_1","time_of_intrusion_2",
  "time_of_intrusion_3","time_of_intrusion_4",
  "time_of_intrusion_5"
)

dots_all <- ma_data_full %>%
  dplyr::select(
    baseline_text_ID, participant_id, start_date,
    dplyr::any_of(intrusion_time_cols)
  ) %>%
  tidyr::pivot_longer(
    cols = dplyr::any_of(intrusion_time_cols),
    names_to = "slot",
    values_to = "intrusion_time",
    values_drop_na = TRUE
  ) %>%
  dplyr::mutate(
    day_date  = lubridate::date(intrusion_time),
    study_day = as.integer(day_date - start_date) + 1L
  ) %>%
  dplyr::filter(!is.na(study_day), is.finite(study_day)) %>%
  dplyr::count(baseline_text_ID, participant_id, study_day, name = "n_intrusions") %>%
  tidyr::uncount(weights = n_intrusions, .remove = FALSE, .id = "i") %>%
  dplyr::mutate(y_stack = 0.25 * i)

# ---- Plot ----
ggplot() +
  # lines: only if that metric has ≥2 valid days for the participant
  geom_line(data = subset(vivid_day, n_days >= 2 & !is.na(vivid)),
            aes(study_day, vivid, group = baseline_text_ID),
            color = "#6495ED", linewidth = 0.7) +
  geom_line(data = subset(distr_day, n_days >= 2 & !is.na(distr)),
            aes(study_day, distr, group = baseline_text_ID),
            color = "#B22222", linewidth = 0.7) +
  
  # ---- grey stack at bottom: all intrusions that day (event + additional slots) ----
geom_point(data = dots_all,
           aes(study_day, y_stack),
           color = "grey40", size = 1.7, alpha = 0.85) +
  
  # dots: vividness (blue), distress (red), overlaps (purple)
  geom_point(data = plot_df, aes(study_day, x_intrusion_vividness),
             color = "#6495ED", size = 1.9, alpha = 0.95) +
  geom_point(data = plot_df, aes(study_day, x_intrusion_distress),
             color = "#B22222", size = 1.9, alpha = 0.95) +
  geom_point(data = subset(plot_df, overlap),
             aes(study_day, x_intrusion_vividness),
             color = "#8A2BE2", size = 2.3, alpha = 0.95) +
  
  facet_wrap(~ baseline_text_ID, ncol = 4) +
  theme_bw() +
  labs(
    title = "Intrusion characteristics over time",
    x = "Study day",
    y = "Rating (vividness = blue, distress = red, overlap = purple)"
  ) +
  coord_cartesian(ylim = c(0, 10)) +
  scale_y_continuous(breaks = 0:10, expand = c(0, 0))


# =============================================================================
# 5) Demographics & Centered Covariates
# =============================================================================

#### making sure R makes a dummy variable for gender ####
# Turn gender into a factor and set the reference group (e.g., "female")
ma_data <- ma_data %>%
  mutate(gender = factor(gender),
         gender = forcats::fct_relevel(gender, "female"))

df_freq_complete <- df_freq_complete %>%
  mutate(gender = factor(gender),
         gender = forcats::fct_relevel(gender, "female"))

# R will automatically create dummy variables for gender
# when you include it in a model formula (no need to hand-code).

### Centered age variable ####
ma_data <- ma_data %>%
  mutate(age_c = scale(age, center = TRUE, scale = FALSE)[,1])

df_freq_complete <- df_freq_complete %>%
  mutate(age_c = scale(age, center = TRUE, scale = FALSE)[,1])

### Centered years of education variable ####
ma_data <- ma_data %>%
  mutate(edu_c = scale(years_education, center = TRUE, scale = FALSE)[,1])

df_freq_complete <- df_freq_complete %>%
  mutate(edu_c = scale(years_education, center = TRUE, scale = FALSE)[,1])




# =============================================================================
# 5) Demographics: Graphs
# =============================================================================

# small helper: condition palette (only used for condition panels)
cond_pal <- c(sham = "grey60", anodal = "#8FBC8F", cathodal = "#CD5C5C")

# ---- 0) Quick numeric summary (prints to console) ----
ma_data %>%
  dplyr::distinct(baseline_text_ID, .keep_all = TRUE) %>%   # 1 row per participant
  dplyr::summarise(
    n_participants = dplyr::n(),
    age_mean  = mean(age, na.rm = TRUE),
    age_sd    = sd(age, na.rm = TRUE),
    edu_mean  = mean(years_education, na.rm = TRUE),
    edu_sd    = sd(years_education, na.rm = TRUE)
  )

# ---- 1) Gender distribution (overall) ----
ma_data %>%
  dplyr::distinct(baseline_text_ID, gender) %>%             # 1 row per participant
  ggplot(aes(x = gender)) +
  geom_bar(fill = "grey40", alpha = 0.9) +
  theme_bw() +
  labs(
    title = "Gender distribution",
    x = NULL, y = "Count"
  )

# ---- 2) Gender by condition (stacked counts) ----
ma_data %>%
  dplyr::distinct(baseline_text_ID, gender, condition) %>%
  ggplot(aes(x = condition, fill = gender)) +
  geom_bar(alpha = 0.9, position = "stack") +
  scale_fill_manual(values = c(male = "#99AFD7", female = "#DCA1A1", other = "#D5B56E"), na.value = "grey80") +
  scale_x_discrete(drop = FALSE) +
  theme_bw() +
  labs(
    title = "Gender by condition",
    x = "Condition", y = "Count", fill = "Gender"
  )

# ---- 3) Age: histogram + density with mean line ----
age_mean <- ma_data %>%
  dplyr::distinct(baseline_text_ID, age) %>%
  dplyr::summarise(mean_age = mean(age, na.rm = TRUE)) %>%
  dplyr::pull(mean_age)

ma_data %>%
  dplyr::distinct(baseline_text_ID, age) %>%
  ggplot(aes(x = age)) +
  geom_histogram(bins = 10, fill = "grey65", color = "white", alpha = 0.9) +
  geom_density(linewidth = 1, alpha = 0.5) +
  geom_vline(xintercept = age_mean, linetype = 2) +
  theme_bw() +
  labs(
    title = "Age distribution",
    x = "Age (years)",
    y = "Density / Count (overlay)"
  )


# ---- 4) Age by condition (violin + box + points) ----
ma_data %>%
  dplyr::distinct(baseline_text_ID, age, condition) %>%
  ggplot(aes(condition, age, fill = condition)) +
  geom_violin(alpha = 0.35, color = NA, trim = FALSE) +
  geom_boxplot(width = 0.12, outlier.shape = NA, alpha = 0.9) +
  geom_jitter(width = 0.05, height = 0, size = 1.8, alpha = 0.8) +
  scale_fill_manual(values = cond_pal, drop = FALSE) +
  theme_bw() +
  labs(
    title = "Age by condition",
    x = "Condition", y = "Age (years)"
  )

# ---- 5) Years of education: histogram ----
edu_mean <- ma_data %>%
  dplyr::distinct(baseline_text_ID, years_education) %>%
  dplyr::summarise(mean_edu = mean(years_education, na.rm = TRUE)) %>%
  dplyr::pull(mean_edu)

ma_data %>%
  dplyr::distinct(baseline_text_ID, years_education) %>%
  ggplot(aes(x = years_education)) +
  geom_histogram(bins = 10, fill = "grey65", color = "white", alpha = 0.9) +
  geom_vline(xintercept = edu_mean, linetype = 2) +
  theme_bw() +
  labs(
    title = "Years of education",
    x = "Years",
    y = "Count"
  )


# ---- 6) Years of education by condition (box + jitter) ----
ma_data %>%
  dplyr::distinct(baseline_text_ID, years_education, condition) %>%
  ggplot(aes(condition, years_education, fill = condition)) +
  geom_boxplot(outlier.shape = NA, alpha = 0.9) +
  geom_jitter(width = 0.05, height = 0, size = 1.8, alpha = 0.8) +
  scale_fill_manual(values = cond_pal, drop = FALSE) +
  theme_bw() +
  labs(
    title = "Education by condition",
    x = "Condition", y = "Years of education"
  )







# =============================================================================
# 6) Trait Anxiety: Scoring, Checks, & Grouping
# =============================================================================

######## Trait Anxiety: Scoring and Psychometrics ########

# items
anx_items <- grep("^stadi_trait_(worry|arousal)_", names(ma_data), value = TRUE)

# 1) trait sum in ma_data (≥80% answered)
ma_data <- ma_data %>%
  dplyr::rowwise() %>%
  dplyr::mutate(stadi_trait_anxiety_sum = {v <- c_across(dplyr::all_of(anx_items));
  if (sum(!is.na(v)) >= ceiling(0.8*length(v))) sum(v, na.rm=TRUE) else NA_real_ }) %>%
  dplyr::ungroup()

# 2) add it to df_freq_complete
df_freq_complete <- df_freq_complete %>%
  dplyr::left_join(dplyr::distinct(ma_data, participant_id, stadi_trait_anxiety_sum),
                   by = "participant_id")



# center for interpretability
ma_data$stadi_trait_anxiety_c <- scale(ma_data$stadi_trait_anxiety_sum,
                                       center = TRUE, scale = FALSE)[,1]
df_freq_complete$stadi_trait_anxiety_c <- scale(df_freq_complete$stadi_trait_anxiety_sum,
                                                center = TRUE, scale = FALSE)[,1]

# Reliability Trait Anxiety
# Cronbach's Alpha
rel <- psych::alpha(ma_data[anx_items])
rel$total$raw_alpha      # want ≥ .70 (ok), ≥ .80 (good)
rel$item.stats$r.drop    # item–total correlations; want ~≥ .30

# which one is low
cbind(item = rownames(rel$item.stats),
      rdrop = rel$item.stats$r.drop)


#original names & content:
# STADI → arousal (Traitaufgeregtheit)
        #stadi_trait_arousal_1 = baseline_mc_STADI_1_traitaufgeregtheit_gespanntenerven, "Meine Nerven sind gespannt"
        #stadi_trait_arousal_2 = baseline_mc_STADI_5_traitaufgeregtheit_schnellangespannt, "Ich bin schnell angespannt"
        #stadi_trait_arousal_3 = baseline_mc_STADI_9_traitaufgeregtheit_hektisch, "Ich bin hektisch"
        #stadi_trait_arousal_4 = baseline_mc_STADI_13_traitaufgeregtheit_leichtnervoes, "Ich werde leicht nervös"
        #stadi_trait_arousal_5 = baseline_mc_STADI_17_traitaufgeregtheit_gelassenheitfehlen, "Mir fehlt es an Gelassenheit"

# STADI → worry (Traitbesorgnis)
        #stadi_trait_worry_1   = baseline_mc_STADI_2_traitbesorgnis_sorgenueberprobleme, "Ich mache mir Sorgen über Probleme, die sich ergeben könnten"
        #stadi_trait_worry_2   = baseline_mc_STADI_6_traitbesorgnis_furchtvorzukunft, "Ich fürchte mich vor dem, was auf mich zukommt"
        #stadi_trait_worry_3   = baseline_mc_STADI_10_traitbesorgnis_beunruhigtueberzukunft,"Ich bin beunruhigt über mögliche Ereignisse in der Zukunft"
        #stadi_trait_worry_4   = baseline_mc_STADI_14_traitbesorgnis_schlimmstesausmalen, "Ich male mir das Schlimmste aus."
        #stadi_trait_worry_5   = baseline_mc_STADI_18_traitbesorgnis_besorgtueberzukunft, "Ich bin besorgt, dass etwas passieren könnte."


# means in items
library(dplyr)

ma_data %>%
  summarise(across(starts_with("stadi_"), ~ mean(.x, na.rm = TRUE)))



# McDonald's Omega
psych::omega(ma_data[anx_items])
 # if its not working its because one item has no variance and needs to be excluded bc of this


#### Trait Anxiety T-Scores for grouping#####
# add empty column
ma_data$stadi_trait_anxiety_T <- NA

# show sum score / gender / age for each participant
ma_data %>%
  dplyr::distinct(
    baseline_text_ID, participant_id, gender, age, stadi_trait_anxiety_sum
  ) %>%
  dplyr::arrange(baseline_text_ID, participant_id) %>%
  print(n = Inf)


# then fill in manually by row number (-> STADI-Manual ab Seite 125, gender und alter)
ma_data$stadi_trait_anxiety_T[ma_data$baseline_text_ID == "mimic_001"] <- 46
ma_data$stadi_trait_anxiety_T[ma_data$baseline_text_ID == "mimic_002"] <- 67
ma_data$stadi_trait_anxiety_T[ma_data$baseline_text_ID == "mimic_004"] <- 62
ma_data$stadi_trait_anxiety_T[ma_data$baseline_text_ID == "mimic_005"] <- 49
#ma_data$stadi_trait_anxiety_T[ma_data$baseline_text_ID == "mimic_006"] <- 
#ma_data$stadi_trait_anxiety_T[ma_data$baseline_text_ID == "mimic_007"] <- 
#ma_data$stadi_trait_anxiety_T[ma_data$baseline_text_ID == "mimic_008"] <- 
#ma_data$stadi_trait_anxiety_T[ma_data$baseline_text_ID == "mimic_009"] <- 

# make low/med/high groups
ma_data$stadi_trait_group <- with(ma_data, ifelse(
  is.na(stadi_trait_anxiety_T), NA_character_,
  ifelse(stadi_trait_anxiety_T < 40, "low",
         ifelse(stadi_trait_anxiety_T >= 60, "high", "medium")) # everything else (40–59) is medium
))
# chekc if those cutoff-numbers are correct
 
## Violin plot (idk if this is right or if its making those shapes up tbh)
ggplot(ma_data, aes(x = "", y = stadi_trait_anxiety_T)) +
  geom_violin(fill = "#6495ED", alpha = 0.5) +
  geom_boxplot(width = 0.1, outlier.shape = NA) + 
  labs(
    y = "Trait Anxiety (T-score)",
    x = NULL,
    title = "Distribution of Trait Anxiety"
  ) +
  theme_minimal()

## comparing the groups
ggplot(ma_data, aes(x = stadi_trait_group, y = stadi_trait_anxiety_T, fill = stadi_trait_group)) +
  geom_violin(trim = FALSE, alpha = 0.5) +
  geom_boxplot(width = 0.1, outlier.shape = NA) +
  labs(x = "Anxiety Group", y = "Trait Anxiety (T-score)")

## comparing anxiety groups for distress
ggplot(ma_data, aes(x = stadi_trait_group, y = x_intrusion_distress, fill = stadi_trait_group)) +
  geom_violin(trim = FALSE) + geom_boxplot(width = 0.1, outlier.shape = NA)

## comparing anxiety groups for vividness
ggplot(ma_data, aes(x = stadi_trait_group, y = x_intrusion_vividness, fill = stadi_trait_group)) +
  geom_violin(trim = FALSE) + 
  geom_boxplot(width = 0.1, outlier.shape = NA)

# overlays the ind. points
pal <- c(low = "#6495ED", medium = "#FFBF66", high = "#B22222")  

ggplot(ma_data, aes(stadi_trait_group, x_intrusion_vividness, fill = stadi_trait_group)) +
  geom_violin(trim = FALSE, alpha = 0.6, color = NA) +
  geom_boxplot(width = 0.12, outlier.shape = NA, color = "black", alpha = 0.9) +
  geom_jitter(width = 0.1, size = 2, color = "black") +
  scale_fill_manual(values = pal, na.value = "grey80") +
  labs(x = "Anxiety Group", y = "Vividness") +
  guides(fill = guide_legend(title = "Trait group"))




# =============================================================================
# 7) Outlier Detection (Isolation Forest, revised by variable type)
# =============================================================================


## ---------- A) Prompt-level vividness & distress ----------
dv_cols_event <- c("x_intrusion_vividness", "x_intrusion_distress")

# keep only rows where both exist
dv_event <- ma_data %>%
  dplyr::mutate(row_id = dplyr::row_number()) %>%
  dplyr::select(row_id, dplyr::all_of(dv_cols_event)) %>%
  tidyr::drop_na()

# safe z-scoring
zsafe <- function(v) {
  v <- as.numeric(v)
  m <- mean(v, na.rm = TRUE)
  s <- sd(v, na.rm = TRUE)
  if (!is.finite(s) || s == 0) return(v - m)
  z <- (v - m) / s
  z[!is.finite(z)] <- 0
  z
}

X_event <- dv_event %>%
  dplyr::mutate(dplyr::across(dplyr::all_of(dv_cols_event), zsafe))

if (nrow(X_event) >= 8) {
  iso_event <- isolationForest$new(sample_size = max(8, min(128, nrow(X_event))), seed = 123)
  iso_event$fit(X_event[dv_cols_event])
  X_event$outlier_score_event <- iso_event$predict(X_event[dv_cols_event])$anomaly_score
} else {
  X_event$outlier_score_event <- NA_real_
}

# attach to ma_data
ma_data <- ma_data %>%
  dplyr::mutate(row_id = dplyr::row_number()) %>%
  dplyr::left_join(X_event %>% dplyr::select(row_id, outlier_score_event), by = "row_id") %>%
  dplyr::select(-row_id)



## ---------- B) Daily frequency (aggregated) ----------
freq_summary <- df_freq_complete %>%
  dplyr::group_by(participant_id) %>%
  dplyr::summarise(total_freq = sum(x_intrusion_frequency, na.rm = TRUE), .groups = "drop") %>%
  dplyr::mutate(z_freq = zsafe(log1p(total_freq)))

if (nrow(freq_summary) >= 8) {
  iso_freq <- isolationForest$new(sample_size = max(8, min(128, nrow(freq_summary))), seed = 456)
  iso_freq$fit(freq_summary["z_freq"])
  freq_summary$outlier_score_freq <- iso_freq$predict(freq_summary["z_freq"])$anomaly_score
} else {
  freq_summary$outlier_score_freq <- NA_real_
}

# attach to df_freq_complete (and also ma_data by participant_id)
df_freq_complete <- df_freq_complete %>%
  dplyr::left_join(freq_summary %>% dplyr::select(participant_id, outlier_score_freq),
                   by = "participant_id")

ma_data <- ma_data %>%
  dplyr::left_join(freq_summary %>% dplyr::select(participant_id, outlier_score_freq),
                   by = "participant_id")



## ---------- C) Inspect & flag high-anomaly cases ----------
# set threshold (e.g., >0.65) for visual inspection
outliers_event <- ma_data %>%
  dplyr::filter(!is.na(outlier_score_event) & outlier_score_event > 0.65) %>%
  dplyr::arrange(desc(outlier_score_event)) %>%
  dplyr::select(baseline_text_ID, participant_id, study_day,
                x_intrusion_vividness, x_intrusion_distress, outlier_score_event)

outliers_freq <- freq_summary %>%
  dplyr::filter(!is.na(outlier_score_freq) & outlier_score_freq > 0.65) %>%
  dplyr::arrange(desc(outlier_score_freq))

# quick summaries
cat("Event-level outliers (vividness/distress):", nrow(outliers_event), "\n")
cat("Frequency-level outliers:", nrow(outliers_freq), "\n")

print(outliers_event)
print(outliers_freq)




# =============================================================================
# 9) Sanity Checks & Basic Summaries
# =============================================================================

### Sanity Checks #### 
str(ma_data[, c("x_intrusion_vividness","condition","time_days_within","participant_id")])
summary(ma_data$time_days_within)
table(ma_data$condition, useNA = "ifany")
ma_data %>% count(participant_id) %>% print(n=Inf)

ma_data %>%
  filter(!is.na(timestamp)) %>%     # keep only real prompts, not synthetic rows
  group_by(condition) %>%
  summarise(
    min_t = min(time_days_within, na.rm = TRUE),
    max_t = max(time_days_within, na.rm = TRUE)
  )

any(is.na(ma_data$x_intrusion_vividness) | is.na(ma_data$condition) | is.na(ma_data$time_days_within))

##### FIXES ####
# making condition a factor
ma_data$condition <- factor(ma_data$condition,
                            levels = c("sham", "anodal", "cathodal")) 

# making participant_id / baseline_text_ID a factor 
ma_data <- ma_data %>% mutate(participant_id = factor(participant_id))
ma_data <- ma_data %>% mutate(baseline_text_ID = factor(baseline_text_ID))

# =============================================================================
# 10) Distribution & Assumption Checks (Pre-Model)
# =============================================================================

#### Assumption checks ####
# Test Normality and Homoskedasticity for all important variables across all participants so we can be sure we can use gaussian.
# if not, -> NB or Poisson

## Vividness (continuous)
hist(ma_data$x_intrusion_vividness, main = "Histogram: Vividness")
qqnorm(ma_data$x_intrusion_vividness); qqline(ma_data$x_intrusion_vividness)
shapiro.test(ma_data$x_intrusion_vividness)   # normality test

# shapiro wilk utterly failed -> ist da sjetzt ein problem oder kommt auf die residuals nach dem model an??
# hab ich den shapiro-wilk test richtig angewendet?? weil die plots siehen gut aus. ist der test eif so scheisse?

## Distress (continuous)
hist(ma_data$x_intrusion_distress, main = "Histogram: Distress")
qqnorm(ma_data$x_intrusion_distress); qqline(ma_data$x_intrusion_distress)
shapiro.test(ma_data$x_intrusion_distress)    # normality test

## Frequency (count)
hist(df_freq_complete$x_intrusion_frequency, main = "Histogram: Frequency")
mean(df_freq_complete$x_intrusion_frequency, na.rm = TRUE)  # mean
var(df_freq_complete$x_intrusion_frequency, na.rm = TRUE)   # variance
mean(df_freq_complete$x_intrusion_frequency == 0, na.rm = TRUE) * 100  # % zeros

# auch da weiss ich nicht was anfangen damit, wenn die nicht passen
# valerie schlägt vor, das evtl. auf noch groberem level (3 tage) zu machen...






# look at Prompt-level correlations
corr_df <- ma_data %>%
  select(
    x_intrusion_vividness,
    x_intrusion_distress,
    # optional covariates if present:
    stadi_trait_anxiety_sum,
    age,
    years_education
  )

corr_mat <- cor(corr_df, use = "pairwise.complete.obs")

corr_long <- as.data.frame(corr_mat) %>%
  rownames_to_column("Var1") %>%
  pivot_longer(-Var1, names_to = "Var2", values_to = "value")

ggplot(corr_long, aes(Var1, Var2, fill = value)) +
  geom_tile() +
  geom_text(aes(label = sprintf("%.2f", value)), size = 4) +  # <- numbers on tiles
  scale_fill_gradient2(low = "#6495ED", mid = "white", high = "#B22222", limits = c(-1,1)) +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1)) +
  labs(title = "Correlation Heatmap (Prompt-level)", x = "", y = "")















############# save the 2 main frames

# Save final datasets as CSV files
write.csv(ma_data, "ma_data_final.csv", row.names = FALSE)
write.csv(df_freq_complete, "df_freq_complete_final.csv", row.names = FALSE)



##### overwrite with extended versions


# Read the extended CSVs
# ma_data <- read.csv("ma_data_extended.csv")
# df_freq_complete <- read.csv("df_freq_extended.csv")


# factor fixes #
ma_data$condition <- as.factor(ma_data$condition)
ma_data$participant_id <- as.factor(ma_data$participant_id)

df_freq_complete$condition <- as.factor(df_freq_complete$condition)
df_freq_complete$participant_id <- as.factor(df_freq_complete$participant_id)





# =============================================================================
# 11) Models: GAM vs GAMM (Vividness, Distress, Frequency)
# =============================================================================

########### Generalized Additive Mixed Models ############
######################## GAMM vs. GAM ############################

############ VIVIDNESS ############
# Plain GAM (no random effect)
m_vivid_gam <- gam(
  x_intrusion_vividness ~ condition +
    s(time_days_within, by = condition, k = 5) +
    age_c + edu_c + gender,
  data = ma_data, method = "REML", na.action = na.omit
)

plot(m_vivid_gam)
library(gratia)

# Partial effect (smooth) plots
draw(m_vivid_gam)


### model check is neccessary to know if the distribution chosen is the right one
### thus the gam.check is neccasary for each model.
gam.check(m_vivid_gam, rep = 500)

# GAMM (with random intercepts)
m_vivid_gamm <- gam(
  x_intrusion_vividness ~ condition +
    s(time_days_within, by = condition, k = 5) +
    age_c + edu_c + gender +
    s(participant_id, bs = "re"),
  data = ma_data, method = "REML", na.action = na.omit
)

cat("\n=== Vividness: GAM vs GAMM ===\n")
print(anova(m_vivid_gam, m_vivid_gamm, test = "Chisq"))
print(AIC(m_vivid_gam, m_vivid_gamm))

gam.check(m_vivid_gamm, rep = 500)

############ DISTRESS ############
# Plain GAM
m_distr_gam <- gam(
  x_intrusion_distress ~ condition +
    s(time_days_within, by = condition, k = 5) +
    age_c + edu_c + gender,
  data = ma_data, method = "REML", 
  na.action = na.omit
)

plot(m_distr_gam, pages = 1, shade = TRUE)
gam.check(m_distr_gam, rep = 500)

# GAMM
m_distr_gamm <- gam(
  x_intrusion_distress ~ condition +
    s(time_days_within, by = condition, k = 5) +
    age_c + edu_c + gender +
    s(participant_id, bs = "re"),
  data = ma_data, method = "REML", na.action = na.omit
)

plot(m_distr_gamm, pages = 1, shade = TRUE)
gam.check(m_distr_gamm, rep = 500)

cat("\n=== Distress: GAM vs GAMM ===\n")
print(anova(m_distr_gam, m_distr_gamm, test = "Chisq"))
print(AIC(m_distr_gam, m_distr_gamm))

############ FREQUENCY (daily counts) ############

# Plain GAM (Negative Binomial)
## time is defined by the day column here. so there's no within-day variation anymore, because frequency is on a day-level
m_freq_gam <- gam(
  x_intrusion_frequency ~ condition +
    s(study_day, condition, bs = "fs", k = 5) +
    age_c + edu_c + gender,
  family = nb(),
  data   = df_freq_complete,
  method = "REML",
  na.action = na.omit
)

plot(m_freq_gam, pages = 1, shade = TRUE)
draw(m_freq_gam)
gam.check(m_freq_gam, rep = 500)


library(gratia)
library(ggplot2)

# Extract smooth estimates
smooths <- smooth_estimates(m_freq_gam)

# Faceted plot: one panel per condition
ggplot(smooths, aes(x = study_day, y = .estimate, colour = condition, fill = condition)) +
  geom_line(linewidth = 1.1, show.legend = FALSE) +
  geom_ribbon(aes(ymin = .estimate - 2*.se, ymax = .estimate + 2*.se),
              alpha = 0.25, colour = NA, show.legend = FALSE) +
  facet_wrap(~ condition, ncol = 3) +
  theme_bw() +
  labs(
    title = "Predicted daily intrusion frequency over time",
    x = "Study day",
    y = "Partial effect (centered)"
  )


# GAMM (Negative Binomial)
m_freq_gamm <- gam(
  x_intrusion_frequency ~ condition +
    s(day, condition, bs = "fs", k = 5) +
    age_c + edu_c + gender +
    s(participant_id, bs = "re"),
  family = nb(),
  data   = df_freq_complete,
  method = "REML", na.action = na.omit
)

gam.check(m_freq_gamm, rep = 500)
plot(m_freq_gamm, pages = 1, shade = TRUE)

## If the real data will present as this one then this is not the right model 
## This based on the qqplot produced by the gam.check function which assesses the 
## model assumptions and in this case we can see an obvious violation.
## -> maybe a multinomial logistic regression model would be more appropriate

cat("\n=== Frequency: GAM vs GAMM ===\n")
print(anova(m_freq_gam, m_freq_gamm, test = "Chisq"))
print(AIC(m_freq_gam, m_freq_gamm))

###For the simulated data, for frequency, the fitted smooths had effective degrees of freedom near 1, 
# indicating that the trajectories were essentially linear. 
# This suggests that a linear time effect adequately captured the data.”

#### Checking if Negative Binomial was the right choice
with(df_freq_complete, {
  cat("Frequency mean =", mean(x_intrusion_frequency, na.rm=TRUE), "\n")
  cat("Frequency var  =", var(x_intrusion_frequency,  na.rm=TRUE), "\n")
  cat("Var/Mean       =", var(x_intrusion_frequency, na.rm=TRUE) / 
        mean(x_intrusion_frequency, na.rm=TRUE), "\n")
  cat("Zeros (%)      =", mean(x_intrusion_frequency == 0, na.rm=TRUE) * 100, "\n")
})
# Rule of thumb: Var/Mean > 1 → NB justified. Lots of zeros is common; NB usually handles it.
#If overdispersion is detected (variance > mean), a Negative Binomial family will be used; 
#otherwise, if Var/Mean is < 1, a Poisson family is appropriate.

# NOTE: If the frequency count data shows poor fit (QQ-plot/gam.check bad),
# consider switching to a multinomial/ordinal logistic regression
# treating counts as categories instead of using NB/Poisson GAMs.
# but then we're no longer doing GAM(M)


# =============================================================================
# 12) k Checks, Smoothing, and Alternative Fits
# =============================================================================

#### checking if k is appropriate
gam.check(m_vivid_gamm)
gam.check(m_distr_gamm)
gam.check(m_freq_gamm)

# k-index: if < 1.1, likely need higher k
# edf close to k-1 also hints at needing more room
# -> adjust k where necessary

#### Random Slopes / Random Smooths ####
##### The random effects I tested for were limited to random intercepts, as random slopes 
# and random smooths require larger sample sizes and more clusters than were available in the present study.
# Source: (Sóskuthy, 2017)
# still not fully sure if random slopes are even a thing in GAMMs or if thats what a random smooth is.

###### Adjusting Wiggliness and Smoothing #####
### wiggliness is the maximum amout of bends the curve can make. you choose a reasonably large number
### smoothing parameter is like a filter that lets the curve (over)fit to the data. it's set automatically, but you can overrride it.

#check if k (wiggliness) is at an appropriate number
gam.check(m_freq_gam)

### overriding the smoothing parameter to allow for more movement
m_vivid_loose <- gam(
  x_intrusion_vividness ~ condition +
    s(time_days_within, by = condition, k = 8, sp = 0.01) +  # sp small = less smoothing
    age_c + edu_c + gender +
    s(participant_id, bs = "re"),
  data = ma_data, method = "REML", na.action = na.omit
)

# grafische darstellung
plot(m_vivid_loose, pages = 1, shade = TRUE)



# =============================================================================
# 13) Anxiety
# =============================================================================

#make sure groups are factors
ma_data <- ma_data %>%
  mutate(
    stadi_trait_group = factor(stadi_trait_group, 
                               levels = c("low", "medium", "high")),
    condition         = factor(condition, 
                               levels = c("sham", "anodal", "cathodal")),
    gender            = factor(gender),
    participant_id    = factor(participant_id)
  )

# making a factor for the specific subgroup combiantion
ma_data <- ma_data %>%
  mutate(
    stadi_trait_group = factor(stadi_trait_group, levels = c("low","medium","high")),
    condition         = factor(condition, levels = c("sham","anodal","cathodal")),
    cond_trait        = interaction(condition, stadi_trait_group, drop = TRUE)
  )

ma_data <- droplevels(ma_data)


m_vivid_groups <- gam(
  x_intrusion_vividness ~ condition * stadi_trait_group +
    s(time_days_within, cond_trait, bs = "fs", k = 5) +
    age_c + edu_c + gender +
    s(participant_id, bs = "re"),
  data   = ma_data,
  family = gaussian(),
  method = "REML",
  na.action = na.omit
)

summary(m_vivid_groups)
plot(m_vivid_groups, pages = 1, scheme = 1, rug = FALSE)


library(gratia)

draw(m_vivid_groups, select = "s(time_days_within,cond_trait)")




## 1) Get all factor–smooth estimates in one shot
se_raw <- smooth_estimates(
  m_vivid_groups,
  select = "s(time_days_within,cond_trait)"  # new arg name
)

## 2) Make it version-robust (column names differ across gratia versions)
cols   <- names(se_raw)
estcol <- if ("est" %in% cols) "est" else if ("estimate" %in% cols) "estimate" else ".estimate"
secol  <- if ("se"  %in% cols) "se"  else if ("std.error" %in% cols) "std.error" else ".se"
xcol   <- if ("time_days_within" %in% cols) "time_days_within" else "x"

se <- se_raw %>%
  mutate(group = as.character(cond_trait)) %>%  # label each curve
  transmute(
    group,
    x   = .data[[xcol]],
    est = .data[[estcol]],
    se  = .data[[secol]]
  )

## 3) Plot with CI ribbons and a clear legend
ggplot(se, aes(x, est, color = group, fill = group)) +
  geom_ribbon(aes(ymin = est - 2*se, ymax = est + 2*se), alpha = 0.15, linewidth = 0) +
  geom_line(size = 1) +
  labs(
    x = "Study day within",
    y = "Partial effect",
    color = "Condition × Anxiety group",
    fill  = "Condition × Anxiety group",
    title = "Vividness smooths by condition × anxiety group"
  ) +
  theme_minimal()



# =============================================================================
# 14) Diagnostics: Residuals, Concurvity, Collinearity, Autocorrelation
# =============================================================================

##### TESTING ASSUPTIONS AND DIAGNOSTICS of the final 3 models + the 3 models with moderation? ######

# Creating a function to create residual plots
check_residuals <- function(model, label=""){
  res <- residuals(model, type="pearson")
  fit <- fitted(model)
  op <- par(mfrow=c(2,2))
  plot(fit, res, main=paste("Residuals vs Fitted", label)); abline(h=0,lty=2)
  qqnorm(res, main=paste("Q-Q plot", label)); qqline(res)
  hist(res, breaks=30, main=paste("Residuals histogram", label))
  plot(seq_along(res), res, type="l", main=paste("Residuals over index", label))
  par(op)
}

check_residuals(m_vivid_gamm, "(Vividness)")
check_residuals(m_distr_gamm, "(Distress)")
# check_residuals(m_freq_gamm, "(Frequency)")

gam.check(m_vivid_gamm) -> #makes 4 figures as well..
  
  # Residual diagnostics (4 plots) Interpretation:
  # 1. Residuals vs Fitted → should look like a random cloud (no funnel).
  # 2. Q–Q plot → points roughly along the straight line.
  # 3. Histogram → roughly bell-shaped, centered on 0.
  # 4. Residuals over index → should bounce around 0 (no drift/patterns).
  #
  # Main focus = (1) and (2). The others are extra context.
  #
  # If any of these look clearly wrong: note as a limitation; for serious issues
  # consider variance transforms, weighted models, or AR(1) sensitivity.???
  
  ####Concurvity (are smooths/terms overlapping too much?)
  cat("\n=== Concurvity: Vividness ===\n"); print(concurvity(m_vivid_gamm, full=TRUE))
cat("\n=== Concurvity: Distress  ===\n"); print(concurvity(m_distr_gamm,  full=TRUE))

# “worst” values under 0.8 are accepted. (-> Noam Ross course, chapter 2, section 10)
# If higher → consider simplifying (e.g., slightly lower k or remove redundant terms). If not sure, just report it.
# and you can ignore the participant_id one, that's always gonna be 1

#### Collinearity (VIF among linear predictors) ####
cat("\n=== VIF: Baseline covariates (Vividness dataset) ===\n")
print(vif(lm(x_intrusion_vividness ~ age_c + edu_c + gender, data = ma_data)))

cat("\n=== VIF: Baseline covariates (Distress dataset) ===\n")
print(vif(lm(x_intrusion_distress ~ age_c + edu_c + gender, data = ma_data)))

cat("\n=== VIF: Baseline covariates (Frequency dataset) ===\n")
print(vif(lm(x_intrusion_frequency ~ age_c + edu_c + gender, data = df_freq_complete)))

# Interpretation:
# - Look at the last column ("GVIF^(1/(2*Df))") in the output
# - < 5 = acceptable
# - 5–10 = moderate collinearity; note in report
# - > 10 = strong collinearity; consider investigating or simplifying predictors
# An Introduction to Statistical Learning: With Applications in R (safed citation in Zotero) 
# -> says that a VIF over 5 or 10 indicates a problematic amount of colinearity




##### Autocorrealtion####

## ======== MINIMAL AR(1) SENSITIVITY FOR 3 MODELS ========
##### kei Ahnig was ich da mache ######

## --- 1) VIVIDNESS (uneven timing -> CAR(1)) ---
m_vivid_car1 <- gamm(
  x_intrusion_vividness ~ condition +
    s(time_days_within, by = condition, k = 7) +
    age_c + edu_c + gender,
  data = subset(ma_data, !is.na(timestamp)),
  correlation = corCAR1(~ time_days_within | participant_id),
  method = "REML"
)
cat("\nVIVIDNESS: AIC (plain GAM vs. GAMM CAR1)\n")
print(AIC(m_vivid_gam, m_vivid_car1$lme))

## --- 2) DISTRESS (uneven timing -> CAR(1)) ---
m_distr_car1 <- gamm(
  x_intrusion_distress ~ condition +
    s(time_days_within, by = condition, k = 7) +
    age_c + edu_c + gender,
  data = subset(ma_data, !is.na(timestamp)),
  correlation = corCAR1(~ time_days_within | participant_id),
  method = "REML"
)
cat("\nDISTRESS: AIC (plain GAM vs. GAMM CAR1)\n")
print(AIC(m_distr_gam, m_distr_car1$lme))

## --- 3) FREQUENCY (daily, even timing -> AR(1) via bam) ---
# estimate rho from residuals of plain model
rho_freq <- acf(residuals(m_freq_gam, type="pearson"), plot = FALSE)$acf[2]

# mark series starts for AR(1)
df_freq_complete <- df_freq_complete %>%
  arrange(participant_id, day) %>%
  dplyr::group_by(participant_id) %>%
  dplyr::mutate(AR_start = dplyr::row_number() == 1L) %>%
  dplyr::ungroup()

m_freq_ar1 <- bam(
  x_intrusion_frequency ~ condition +
    s(day, condition, bs = "fs", k = 7) +
    age_c + edu_c + gender +
    s(participant_id, bs = "re"),
  family = nb(),
  data   = df_freq_complete,
  method = "fREML",
  rho    = rho_freq,
  AR.start = df_freq_complete$AR_start
)
cat("\nFREQUENCY: AIC (plain GAM vs. BAM AR1)\n")
print(AIC(m_freq_gam, m_freq_ar1))


# TL;DR: If the first bar (lag 1) is modest (not a big spike), you're fine.
# If it’s clearly large across many participants, note as a limitation.
# If residuals are autocorrelated, the standard errors can be too small.
# That means p-values might look more “significant” than they really are.
# The effect sizes (βs, smooth estimates) themselves are usually okay.
# a statistical / variance problem


#
# #
# # #
# # # #
# # # # # maybe include autocorrelation as a covariate???
# # # #
# # #
# #
#


# =============================================================================
# 15) Renunning Models with and witout the outliers detected in the Random Forest
# =============================================================================







# =============================================================================
# 15) Notes & Considerations
# =============================================================================

############ additional things to consider
# adding select=TRUE in the GAM(M) models allows it to not be unnessecarily wiggly (?)
# consider adding this, but right now it just looks like it's deminishing any of my effects because they're too small (?)
# This option lets the model automatically drop smooth terms that don’t help explain the data. 
# It can sometimes make curves look too flat if the effects are small. 
# So you don’t need it unless your model is clearly overfitting.

# do i need to use z-wert for anything? do i need to scale the variables? 
# Scaling (turning variables into z-scores) is usually helpful if predictors 
# have very different ranges (e.g., age in years vs. income in thousands). 
# It makes the model more stable. But if variables are already on a reasonable scale (like age in decades, years of education, 
# or gender as a factor), then scaling is not necessary.


# are there places where the code uses particiipant_id where it should really use baseline_text_ID?