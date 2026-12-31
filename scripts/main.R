library(tidyverse)
library(here)
library(jsonlite)
library(sf)
library(ggspatial)
library(cowplot)
library(ggfortify)
library(patchwork)
library(tsibble)

# Setup helper functions
source(here("scripts/my_label_date_short.R"))
source(here("scripts/import_responses.R"))

# Setup parameters
colors <- c("#2C5696",
            "#39870C",
            "#EEA230",
            "#D92321",
            "#CCE0F1",
            "lightgray")
old <- theme_set(
  theme_minimal() +
    theme(
      text = element_text(size = 12),
      plot.caption = element_text(color = "gray40", hjust = 0)
    )
)
this_monday <- floor_date(today(), "week", week_start = 1)
last_4_weeks <- lubridate::interval(
  this_monday - weeks(4), 
  this_monday - 1
)
# %m-% rolls back to the last valid day instead of returning NA when the
# target month is short (e.g. 2026-08-31 - 6 months would be "2026-02-31").
last_6_months <- lubridate::interval(
  ceiling_date(this_monday %m-% months(6), "week", week_start = 1), 
  this_monday - 1
)

# Import weekly responses
weekly_responses <- parse_responses("weekly") %>%
  select(intvl, submitted_date, participantID, 
         symptoms = "Have you had any of the following symptoms since your last questionnaire (or in the past week, if this the first tie you are taking this questionnaire)?", 
         suddenly = "Did your symptoms develop suddenly over a few hours?") %>% 
  unnest(symptoms)

# Import intake responses
intake_responses <- parse_responses("intake") %>%
  select(participantID, gender, age_group, ov_home, mk_home)

# Flu season runs from 1 July to 30 June. Pick the season that contains today.
season_start <- if (month(today()) >= 7) {
  make_date(year(today()), 7, 1)
} else {
  make_date(year(today()) - 1, 7, 1)
}
season_label <- sprintf("%d/%02d", year(season_start), (year(season_start) + 1) %% 100)

# Vaccination question titles carry the season in them and change every year,
# so look the column names up by the stable question key instead.
vaccination_survey_info <- parse_survey_info(here("data/vaccination_survey_info.csv"))
vacc_question <- function(question_key) {
  vaccination_survey_info %>%
    filter(question == question_key) %>%
    pull(title) %>%
    unique()
}

# Import vaccination responses (latest answer per participant within the season)
vaccination_responses <- parse_responses("vaccination") %>%
  filter(submitted_date >= season_start) %>%
  select(
    participantID, submitted_date,
    flu_this_season = all_of(vacc_question("vaccination.HV.Q10"))
  ) %>%
  group_by(participantID) %>%
  filter(submitted_date == max(submitted_date)) %>%
  slice(1) %>%
  ungroup()

# Import translations
languages <- read_csv(here("data/languages.csv")) %>%
  mutate(label = en) %>%
  pivot_longer(cols = c(et, en, ru),
               names_to = "lang",
               values_to = "text")

# Merge symptoms with translations
symptoms_lang <- weekly_responses %>%
  filter(submitted_date %within% last_4_weeks) %>% 
  left_join(languages, by = join_by(symptoms == label), relationship = "many-to-many")

# Dashboard data and plots
# Unique users
weekly_responses_6mo <- weekly_responses %>%
  filter(submitted_date %within% last_6_months)
active_users_n <- n_distinct(weekly_responses_6mo$participantID)
active_pids_6mo <- unique(weekly_responses_6mo$participantID)
active_users <- weekly_responses_6mo %>%
  group_by(intvl) %>%
  summarise(
    n = n_distinct(participantID)
  ) %>%
  ungroup()

# Vaccination headline numbers for the current season
# (denominator: active weekly users in 6mo who answered the vaccination survey this season)
vacc_active <- vaccination_responses %>%
  filter(participantID %in% active_pids_6mo)
vacc_n <- nrow(vacc_active)
flu_vacc_pct <- if (vacc_n > 0) {
  scales::percent(mean(str_starts(vacc_active$flu_this_season, "Yes"), na.rm = TRUE), accuracy = 0.1)
} else "—"

# Weekly users plot
active_users_p <- active_users %>%
  ggplot(aes(intvl, n)) +
  geom_line(color = colors[1]) +
  geom_point(color = colors[1]) +
  scale_y_continuous(limits = c(0, NA)) +
  scale_x_yearmonth(date_breaks = "1 month",
               labels = my_label_date_short(format = c("%Y", "%b", "%d", "%H:%M"), sep = "-")) +
  theme(axis.title.x = element_blank())

# Symptoms plot function
symptoms_p_fun <- function(data, lang = lang) {
  data %>%
    ggplot(aes(fct_reorder(text, n / npid, .desc = TRUE), n / npid, fill = as.factor(intvl))) +
    geom_col(position = position_dodge(preserve = "single")) +
    scale_y_continuous(labels = scales::percent) +
    scale_x_discrete(labels = \(x) str_wrap(x, 20)) +
    theme(
      legend.position = "bottom",
      axis.title = element_blank(),
      axis.text.x = element_text(
        angle = 90,
        vjust = 0.5,
        hjust = 1
      )
    )
}

nosymptoms_p_fun <- function(data, lang = lang) {
  data %>%
    ggplot(aes(intvl, n / npid)) +
    geom_point(color = colors[1]) +
    geom_line(aes(group = 1), color = colors[1]) +
    scale_y_continuous(labels = scales::percent, limits = c(0, NA)) +
    theme(axis.title = element_blank(),
          axis.text.x = element_text(angle = 20, vjust = 1, hjust = 1))
}

# ILI plot.
# Case definition: sudden onset + systemic + respiratory symptoms. We count
# INCIDENT cases — an observed transition from a non-ILI to an ILI report —
# rather than prevalence, expressed as a share of at-risk responders. Each
# participant's first observed week is excluded (no prior report to confirm the
# onset is new), which removes the enrolment cold-start. The per-participant
# series is built over the FULL history so the rolling windows below don't
# misclassify an in-window first appearance as a new onset.
ili_onsets <- weekly_responses %>%
  group_by(intvl, participantID) %>%
  summarise(
    has_systemic = any(str_detect(str_to_lower(symptoms), "fever|malaise|headache|myalgia")),
    has_resp = any(str_detect(str_to_lower(symptoms), "cough|sore throat|shortness of breath")),
    has_sudden = any(str_detect(suddenly, "Yes"), na.rm = TRUE),
    .groups = "drop"
  ) %>%
  mutate(is_ili = has_systemic & has_resp & has_sudden,
         intvl_num = as.numeric(intvl)) %>%
  arrange(participantID, intvl_num) %>%
  group_by(participantID) %>%
  mutate(prev_ili = lag(is_ili),
         at_risk = !is.na(prev_ili),
         new_ili = is_ili & at_risk & !prev_ili) %>%
  ungroup()

weeks_6mo <- unique(weekly_responses_6mo$intvl)

# The smooth is fitted on the FULL weekly history, not the 6-month display
# window. Six summer months hold ~50 events, too few for REML to tell a trend
# from noise, so the fit collapsed to a flat line. Over the full history
# (2024-12 onward, 210 events by 2026-09) the same model resolves the season
# and the end of the curve is steadier. In a real-time backtest over autumn
# 2025, both fits crossed the baseline in the same week (2025-09-29), but the
# 6-month fit dropped back below baseline in two December weeks while the
# full-history fit stayed above it. Only the plotted range is limited to
# 6 months.
ili <- ili_onsets %>%
  group_by(intvl) %>%
  summarise(
    total = sum(at_risk),   # at-risk responders (have a prior report)
    ili_n = sum(new_ili),   # new non-ILI -> ILI onsets
    .groups = "drop"
  ) %>%
  filter(total > 0) %>%
  mutate(
    raw_rate = ili_n / total,
    intvl_num = as.numeric(intvl)
  )

# Smooth on the logit scale via a binomial GAM, then back-transform.
# Gives a temporally coherent rate and 95% CI ribbon that doesn't
# whip around with single-week noise.
# REML rather than the default GCV: with 1-3 cases per ~200 at-risk
# responders the GCV score is multimodal, and which optimum it lands in
# varies by mgcv version. The 2026-09-01 build undersmoothed into a
# right-edge blow-up to 17% against raw weekly rates below 1.5%; the same
# code and data fit a flat line under mgcv 1.9-4. REML is stable, and k is
# capped low so worst-case wiggliness stays bounded either way.
# With too few weeks to fit a smooth, fall back to the raw weekly rate so a
# sparse window degrades the plot instead of failing the render.
# k scales with the series length (about one basis function per 3 weeks, at
# most 40). REML picks the actual wiggliness; k only sets the upper limit.
ili_k <- min(nrow(ili) %/% 3, 40)
if (ili_k >= 3) {
  ili_gam <- mgcv::gam(
    cbind(ili_n, total - ili_n) ~ s(intvl_num, k = ili_k),
    family = binomial,
    data = ili,
    method = "REML"
  )
  ili_pred <- predict(ili_gam, newdata = ili, type = "link", se.fit = TRUE)
  ili_fit <- as.numeric(ili_pred$fit)
  ili_se <- as.numeric(ili_pred$se.fit)
  # Refuse to publish a broken fit. The 2026-12-28 build drew the smooth at
  # 100% for every week (headline "100.0%") while the raw weekly rates sat at
  # 1-2%; the same commit, data and image fit 1.4% on another machine. For a
  # binomial logit model with an unpenalised intercept, the fitted number of
  # cases equals the observed number at convergence, so a ratio away from 1
  # means the fit is wrong. Stopping fails the render, which skips the deploy
  # and leaves last week's page up.
  ili_fitted_cases <- sum(plogis(ili_fit) * ili$total)
  ili_fit_ok <- isTRUE(ili_gam$converged) &&
    all(is.finite(ili_fit)) && all(is.finite(ili_se)) &&
    abs(ili_fitted_cases / sum(ili$ili_n) - 1) < 0.05
  if (!ili_fit_ok) {
    stop(sprintf(
      "ILI smooth failed its sanity check: fitted %.1f cases vs %d observed (converged: %s). Not publishing.",
      ili_fitted_cases, sum(ili$ili_n), isTRUE(ili_gam$converged)
    ))
  }
} else {
  ili_fit <- qlogis(pmin(pmax(ili$raw_rate, 1e-6), 1 - 1e-6))
  ili_se <- rep(0, nrow(ili))
}
ili <- ili %>%
  mutate(
    estimate = plogis(ili_fit),
    conf_int_1 = plogis(ili_fit - 1.96 * ili_se),
    conf_int_2 = plogis(ili_fit + 1.96 * ili_se)
  )

# Baseline: the pooled off-season rate over ISO weeks 20-35 (mid-May to
# August) of all past weeks. September is left out because the back-to-school
# rise starts there (2025-09: 1.8% vs ~0.8% in summer). A week where the lower
# 95% limit of the smooth is above the baseline is marked as elevated.
ili_baseline_weeks <- ili %>%
  filter(between(isoweek(as.Date(intvl)), 20, 35), intvl < yearweek(this_monday))
ili_baseline <- if (sum(ili_baseline_weeks$total) > 0) {
  sum(ili_baseline_weeks$ili_n) / sum(ili_baseline_weeks$total)
} else NA_real_

ili <- ili %>%
  mutate(elevated = !is.na(ili_baseline) & conf_int_1 > ili_baseline) %>%
  filter(intvl %in% weeks_6mo)

ili_p <- ili %>%
  ggplot(aes(intvl, estimate)) +
  geom_hline(yintercept = ili_baseline, linetype = 2, color = "gray55") +
  geom_ribbon(aes(ymin = conf_int_1, ymax = conf_int_2), alpha = 0.2, fill = colors[1]) +
  geom_line(aes(group = 1), color = colors[1], linewidth = 0.8) +
  geom_point(aes(y = raw_rate), color = colors[1], alpha = 0.4, size = 1.5) +
  geom_point(data = \(d) filter(d, elevated), color = colors[4], size = 2) +
  labs(y = "ILI") +
  scale_y_continuous(labels = scales::percent, limits = c(0, NA)) +
  scale_x_yearmonth(date_breaks = "1 month",
                    labels = my_label_date_short(format = c("%Y", "%b", "%d", "%H:%M"), sep = "-")) +
  theme(axis.title.x = element_blank())

ili_last <- ili %>%
  filter(intvl == max(intvl)) %>%
  pull(estimate) %>%
  scales::percent(accuracy = 0.1)

# ILI by age group — weekly rate per age group, shrunk the same way as the
# county map. The 0-4 and 5-18 groups hold 5 and 13 participants, so their
# cells never cleared the old n >= 5 rule and the two rows stayed grey all
# year; no amount of waiting would have filled them in.
#
# Fit one weekly trend shared across age groups plus an age-group random
# effect, and let sparse groups shrink toward that trend.
#
# Deliberately no age x time interaction. With 52 events spread over 130
# week-by-age cells it is not estimable: a factor-smooth interaction term
# (s(intvl_num, age_f, bs = "fs")) shrinks to edf 0 with a worse AIC on both
# the current window and the 2025/26 winter peak. So each age group's series
# is the common trend shifted by its own offset, and any apparent age-by-week
# structure in the panel would be an artefact rather than a finding.
ili_age <- ili_onsets %>%
  filter(intvl %in% weeks_6mo) %>%
  left_join(intake_responses %>% select(participantID, age_group) %>% distinct(),
            by = "participantID") %>%
  filter(!is.na(age_group)) %>%
  group_by(intvl, age_group) %>%
  summarise(
    n = sum(at_risk),
    ili_n = sum(new_ili),
    .groups = "drop"
  ) %>%
  filter(n > 0) %>%
  mutate(
    raw_rate = ili_n / n,
    age_f = factor(age_group),
    intvl_num = as.numeric(intvl)
  )

age_k <- min(n_distinct(ili_age$intvl) - 2, 8)
if (nrow(ili_age) >= 5 && sum(ili_age$ili_n) > 0 && age_k >= 3) {
  ili_age_gam <- mgcv::gam(
    cbind(ili_n, n - ili_n) ~ s(intvl_num, k = age_k) + s(age_f, bs = "re"),
    family = binomial,
    data = ili_age,
    method = "REML"
  )
  ili_age$rate <- as.numeric(predict(ili_age_gam, type = "response"))
} else {
  ili_age_gam <- NULL
  ili_age$rate <- NA_real_
}

# One row per age group over the whole window, not a week-by-age heatmap.
# Since the model carries no age x time interaction, every column of such a
# heatmap was the same curve redrawn and the panel spent its space showing one
# trend five times. A point range says the useful thing instead: where each age
# group sits, how uncertain that is, and what the raw data looked like. When
# the groups genuinely separate in season, the points spread on their own.
age_national <- sum(ili_age$ili_n) / sum(ili_age$n)

ili_age_summary <- ili_age %>%
  group_by(age_group, age_f) %>%
  summarise(
    person_weeks = sum(n),
    ili_n = sum(ili_n),
    .groups = "drop"
  ) %>%
  mutate(
    raw_rate = ili_n / person_weeks,
    intvl_num = mean(ili_age$intvl_num)
  )

if (!is.null(ili_age_gam)) {
  age_pred <- predict(ili_age_gam, newdata = ili_age_summary,
                      type = "link", se.fit = TRUE)
  age_fit <- as.numeric(age_pred$fit)
  age_se <- as.numeric(age_pred$se.fit)
  ili_age_summary <- ili_age_summary %>%
    mutate(
      estimate = plogis(age_fit),
      conf_int_1 = plogis(age_fit - 1.96 * age_se),
      conf_int_2 = plogis(age_fit + 1.96 * age_se)
    )
} else {
  ili_age_summary <- ili_age_summary %>%
    mutate(estimate = raw_rate, conf_int_1 = NA_real_, conf_int_2 = NA_real_)
}

ili_age_p <- ili_age_summary %>%
  ggplot(aes(estimate, age_group)) +
  geom_vline(xintercept = age_national, linetype = 2, color = "gray55") +
  geom_linerange(aes(xmin = conf_int_1, xmax = conf_int_2),
                 color = colors[1], linewidth = 1.1) +
  geom_point(color = colors[1], size = 2.8) +
  # Observed (raw) rate drawn last and in black so it reads clearly next to
  # the model estimate; the model stays the primary mark (colour + CI).
  geom_point(aes(x = raw_rate), shape = 4, color = "black",
             size = 2.6, stroke = 1.3) +
  scale_x_continuous("ILI", labels = scales::percent, limits = c(0, NA)) +
  theme(
    axis.title.y = element_blank(),
    panel.grid.minor = element_blank()
  )

# Demographics plot
intake_responses_6mo <- intake_responses %>%
  filter(participantID %in% unique(weekly_responses_6mo$participantID))
demographics_p <- intake_responses_6mo %>%
  filter(gender %in% c("Female", "Male")) %>% 
  count(gender, age_group) %>%
  mutate(p = n / sum(n)) %>%
  ggplot(aes(if_else(gender == "Female", -p, p), age_group, fill = gender)) +
  geom_col() +
  scale_x_continuous(labels = \(x) scales::percent(abs(x))) +
  theme(legend.title = element_blank(), axis.title.x = element_blank())

others <- intake_responses_6mo %>% 
  filter(gender == "Other") %>% 
  pull(participantID) %>% 
  n_distinct()

mk <- st_read(here("data/maakond_shp/maakond.shp"), quiet = TRUE) %>%
  st_simplify(dTolerance = 200)

# Per-maakond ILI incidence, pooled over the last mk_window_weeks weeks.
# Same onset-based case count as the headline: ili_n / at-risk person_weeks
# gives an average weekly ILI incidence per county, comparable to the headline.
#
# Counties outside Tartu and Harju carry 1-19 participants each, so a raw rate
# is dominated by whether one person happened to fall ill: in the 4 weeks to
# 2026-08-30, Ida-Viru read 11.1% off a single case in 9 person-weeks against a
# national 0.9%. Hard-suppressing those counties (the previous n >= 5 rule) hid
# 10 of 15 counties and still let 1-case spikes through.
#
# Instead, shrink each county toward the national rate with a binomial GAM
# carrying a county random effect — empirical Bayes, and mgcv is already a
# dependency. Counties with little data are pulled almost entirely to the
# national rate; counties with enough person-weeks keep their own signal. When
# between-county variation isn't detectable the fit collapses to a single flat
# rate, which is the honest answer rather than a failure.
#
# The window is 12 weeks, not 4: a 4-week window holds only ~7-11 events
# nationally, too few for the model to separate any county from the mean, so
# the map would be flat nearly year-round. 12 weeks carries 18-37 events and
# resolves real geography, at the cost of some timeliness.
mk_window_weeks <- 12
mk_window <- lubridate::interval(
  this_monday - weeks(mk_window_weeks),
  this_monday - 1
)
weeks_mk <- weekly_responses %>%
  filter(submitted_date %within% mk_window) %>%
  pull(intvl) %>%
  unique()

mk_ili <- ili_onsets %>%
  filter(intvl %in% weeks_mk) %>%
  left_join(intake_responses %>% select(participantID, mk_home) %>% distinct(),
            by = "participantID") %>%
  filter(!is.na(mk_home)) %>%
  group_by(mk_home) %>%
  summarise(
    n = n_distinct(participantID),
    person_weeks = sum(at_risk),
    ili_n = sum(new_ili),
    .groups = "drop"
  ) %>%
  filter(person_weeks > 0) %>%
  mutate(
    raw_rate = ili_n / person_weeks,
    mk_f = factor(mk_home)
  )

if (nrow(mk_ili) >= 3 && sum(mk_ili$ili_n) > 0) {
  mk_gam <- mgcv::gam(
    cbind(ili_n, person_weeks - ili_n) ~ s(mk_f, bs = "re"),
    family = binomial,
    data = mk_ili,
    method = "REML"
  )
  mk_ili$rate <- as.numeric(predict(mk_gam, type = "response"))
} else {
  mk_ili$rate <- NA_real_
}

mk_ili_sf <- mk %>%
  left_join(mk_ili, by = c("MNIMI" = "mk_home"))

# One colour per map bin (<0.5, 0.5-1, 1-2, 2-3, 3-5, >5%): blues at or below
# the usual summer level, yellow to dark red above it.
ili_map_colors <- c("#74ADD1", "#C6E2F0", "#FEE090", "#FDAE61", "#F46D43", "#B2182B")

geo_p <- ggplot(mk_ili_sf) +
  geom_sf(aes(fill = rate), color = "white") +
  coord_sf() +
  theme(
    panel.grid.major = element_blank(),
    panel.background = element_blank(),
    axis.text = element_blank()
  )

