# This scripts reads in estimates of casualties and dead in the Russia-Ukraine war and uses them to construct a meta-estimate of those fallen in the conflict. There is currently not enough data on Ukrainian casualties or deaths to produce a live-updating estimate.

# 1. Load packages ------------------------------------------------------------
library(lubridate)
library(dplyr)
library(tidyr)
library(readr)
library(ggplot2)
library(scales)

# And existing estimates (for test):
sq_casualties <- read_csv('output-data/tracker/meta-estimate-casualties.csv')
sq_deaths <- read_csv('output-data/tracker/meta-estimate-deaths.csv')
tests <- T

# 2. Load source data ------------------------------------------------------------
all <- read_csv('source-data/deaths-and-casualties-data/Soldier deaths_casualties in Ukraine - estimates.csv') %>%
  filter(is.na(`ignore for chart, data from warring parties`)) %>%
  filter(!is.na(date)) %>%
  mutate(date = as.Date(date, format = '%d/%m/%Y'),
         source = ifelse(source == 'UK Ministry of Defence', 'UK MoD', source)) %>%
  mutate(source = ifelse(source == 'Pentagon leak', 'US DoD', source))
# Keep the MIVD source-table note out of the agency name used for grouping.
all$source <- sub(' [(]MIVD;.*$', ' (MIVD)', all$source)
all$source_id <- paste0('all_df_', all$source, '_', seq_len(nrow(all)))

casualties_via_mod <- read_csv('source-data/deaths-and-casualties-data/Soldier deaths_casualties in Ukraine - uk mod month-by-month estimates.csv') %>%
  mutate(date = as.Date(as.character(`date (at beginning of next month)`), format = '%d/%m/%Y')) %>%
  mutate(estimate_low = NA,
         estimate_high = NA,
         estimate = `cumulative casualties`,
         country = 'russia',
         source = 'UK MoD')
casualties_via_mod$source_id <- paste0('casualties_via_mod_', seq_len(nrow(casualties_via_mod)))

# Define invasion start date:
invasion_start <- as.Date('2022-02-24')

# Test for recent data availability. This is coupled with a "date updated" as part of the exports of this script:
if (max(casualties_via_mod$date, na.rm = TRUE) < Sys.Date() - 30*5 &&
    max(all$date, na.rm = TRUE)        < Sys.Date() - 30*5) {
  stop("No recent enough data available, declining update.")
}

# Weekly increments are dated by week of death. Apply them at the end of the week.
meduza_weekly <- arrow::read_parquet(
  'source-data/deaths-and-casualties-data/Meduza-dec-2026.parquet',
  col_select = c('WeekStart', 'Source', 'Estimate', 'EstimateLow', 'EstimateHigh', 'Visible')
) %>%
  arrange(WeekStart) %>%
  mutate(date = WeekStart + 6L)
stopifnot(
  nrow(meduza_weekly) > 0,
  meduza_weekly$WeekStart[1] == floor_date(invasion_start, 'week', week_start = 1),
  all(diff(as.numeric(meduza_weekly$WeekStart)) == 7),
  all(!is.na(meduza_weekly$Source)),
  all(vapply(meduza_weekly[c('Visible', 'Estimate', 'EstimateLow', 'EstimateHigh')],
             function(x) all(is.finite(x) & x >= 0), logical(1))),
  all(meduza_weekly$EstimateLow <= meduza_weekly$EstimateHigh)
)

# Visible counts deaths already in the registry, including during forecast weeks.
meduza_floor <- meduza_weekly %>%
  transmute(date, minimum = cumsum(Visible))

# Accumulate across source transitions, including the weeks with forecast MIA.
meduza_estimates <- meduza_weekly %>%
  transmute(
    date,
    source = 'Meduza',
    country = 'russia',
    source_id = paste0('deaths_via_meduza_', gsub(' ', '', tolower(Source), fixed = TRUE), '_', WeekStart),
    estimate = cumsum(Estimate),
    # Keep the two published bounds for the raw export.
    estimate_low = cumsum(EstimateLow),
    estimate_high = cumsum(EstimateHigh)
  )

ggplot(meduza_estimates, aes(x = date, y = estimate)) +
  geom_line() +
  labs(title = 'Cumulative Meduza/Mediazona weekly deaths estimates', x = '', y = '')

# 3. Construct two data sources -----------------------------------------------
all <- all %>%
  filter(
    !(is.na(estimate_low)  & !is.na(estimate_high)),
    !(!is.na(estimate_low) &  is.na(estimate_high)),
    country == 'russia'
  )

deaths_cumulative     <- all %>% filter(type == 'deaths') %>%
  select(-source_url)

casualties_cumulative <- all %>% filter(type == 'casualties') %>%
  select(-source_url)

# Drop only the recoded UK MoD rows here
casualties_cumulative <- casualties_cumulative %>%
  filter(!source %in% 'UK MoD')

# Merge in UK MoD data
casualties_cumulative <- rbind(casualties_cumulative %>%
                                 select(-type, -`ignore for chart, data from warring parties`),
                               casualties_via_mod[, colnames(casualties_via_mod) %in% colnames(casualties_cumulative)])

# The December weekly series replaces the older joint estimates and the two
# headline totals from the November 2026 study in the manual source table.
deaths_cumulative <- deaths_cumulative %>%
  filter(
    !grepl('^Mediazona; Meduza', source),
    !(source == 'Meduza' & date %in% as.Date(c('2025-12-31', '2026-09-30')))
  )

deaths_cumulative <- bind_rows(
  select(deaths_cumulative, all_of(names(meduza_estimates))),
  meduza_estimates
)

# Finally, transfer both datasets to long format: we take lower, upper, and central estimates as our prediction target. This is not perfect: for a small number of sources we only have a lower bound.
casualties_cumulative <- casualties_cumulative %>%
  pivot_longer(cols=c(estimate, estimate_low, estimate_high),
               names_to = 'estimate_type',
               values_to = 'estimate')

deaths_cumulative <- deaths_cumulative %>%
  pivot_longer(cols=c(estimate, estimate_low, estimate_high),
               names_to = 'estimate_type',
               values_to = 'estimate')

# 4. Load covariates and merge these in ---------------------------------------

# Because the fires data output is based on a probabilistic model it will sometimes change from day to day. Extreme "draws" for early dates can affect the GAM models, and so as to ensure this does not affect our estimates, we use a stable set for most of the war.
fires_stable <- read_csv('source-data/deaths-and-casualties-data/strikes_by_location_and_day_archive.csv')
fires   <- read_csv('source-data/deaths-and-casualties-data/strikes_by_location_and_day.csv')
fires <- rbind(fires_stable, fires[fires$date > max(fires_stable$date), ])
fires_rows_before_dedup <- nrow(fires)
fires <- fires %>%
  arrange(date) %>%
  distinct(date, .keep_all = TRUE)
fires_rows_deduped <- fires_rows_before_dedup - nrow(fires)
message("Deduplicated fires rows: ", fires_rows_deduped)

control <- read_csv('source-data/deaths-and-casualties-data/area_assessed_as_controlled_by_russia.csv')
control_rows_before_dedup <- nrow(control)
control <- control %>%
  arrange(date) %>%
  distinct(date, .keep_all = TRUE)
control_rows_deduped <- control_rows_before_dedup - nrow(control)
message("Deduplicated control rows: ", control_rows_deduped)

covars <- fires %>% left_join(control) %>% mutate(days_since_invasion = as.numeric(date) - as.numeric(invasion_start)) %>% filter(date >= invasion_start)

# Process covariates and convert them to cumulative format:
covars_cumulative <- covars %>%
  arrange(date) %>%
  mutate(
    # Cumulative exposure measures based on the sum of daily fires by area, logged
    total_daily_log_war_fires_to_date = cumsum(ifelse(is.na(war_fires_per_day), 0, ifelse(war_fires_per_day > 0, log(war_fires_per_day), 0))),
    total_daily_log_war_fires_to_date_in_ukraine_held_area = cumsum(ifelse(is.na(war_fires_per_day_in_ukraine_held_area), 0, ifelse(war_fires_per_day_in_ukraine_held_area > 0, log(war_fires_per_day_in_ukraine_held_area), 0))),
    total_daily_log_war_fires_to_date_in_russia_held_area = cumsum(ifelse(is.na(war_fires_per_day_in_russia_held_area), 0, ifelse(war_fires_per_day_in_russia_held_area > 0, log(war_fires_per_day_in_russia_held_area), 0))),
    total_cloud_cover_in_east_of_country_to_date = cumsum(ifelse(is.na(cloud_cover_in_country), 0, cloud_cover_in_country)),
    total_change_in_area_assessed_as_russia_controlled = cumsum(abs(ifelse(is.na(change_in_area_assessed_as_russia_controlled), 0, change_in_area_assessed_as_russia_controlled)))) %>%

  # Select applicable covariates
  select(
    date,
    total_daily_log_war_fires_to_date,
    total_daily_log_war_fires_to_date_in_russia_held_area,
    total_daily_log_war_fires_to_date_in_ukraine_held_area,
    total_cloud_cover_in_east_of_country_to_date,
    total_change_in_area_assessed_as_russia_controlled,
  )
covars_cumulative_rows_before_dedup <- nrow(covars_cumulative)
covars_cumulative <- covars_cumulative %>%
  distinct(date, .keep_all = TRUE)
covars_cumulative_rows_deduped <- covars_cumulative_rows_before_dedup - nrow(covars_cumulative)
message("Deduplicated covars_cumulative rows: ", covars_cumulative_rows_deduped)

# Ensure we have all dates since the war began:
war <- tibble(date = seq.Date(from = invasion_start, to = Sys.Date(), by = "day")) %>%
  mutate(days_since_invasion = as.numeric(date - min(date)))
covars <- covars %>% full_join(war, by = c("date", 'days_since_invasion')) %>% filter(date >= invasion_start)
covars_cumulative <- covars_cumulative %>% full_join(war, by = "date") %>% filter(date >= invasion_start)

# Merge in covariates:
casualties_cumulative <- casualties_cumulative %>% full_join(covars_cumulative, by='date')
deaths_cumulative <- deaths_cumulative %>% full_join(covars_cumulative, by='date')

# Compute weights (each estimate given the same weight, even if upper + lower bound given, for instance):
casualties_cumulative <- casualties_cumulative %>%
  group_by(source_id) %>%
  mutate(weight = 1 / sum(!is.na(estimate))) %>%
  ungroup() %>%
  mutate(days_since_invasion = as.numeric(date - min(date)))

deaths_cumulative <- deaths_cumulative %>%
  group_by(source_id) %>%
  mutate(weight = 1 / sum(!is.na(estimate))) %>%
  ungroup() %>%
  mutate(
    weight = if_else(source_id %in% meduza_estimates$source_id,
                     as.numeric(estimate_type == 'estimate'), weight),
    days_since_invasion = as.numeric(date - min(date))
  )

# A floor on cumulative deaths alone can still leave a week's increase below
# the deaths registered for that week. Project the excess over the registry
# onto a non-decreasing series at Sunday closes, fixing the latest total.
adjust_weekly_deaths <- function(predictions, minimum) {
  dates <- predictions$date
  total <- predictions$fit
  stopifnot(length(minimum) == length(total), all(is.finite(total)),
            all(diff(total) >= 0), all(total >= minimum))

  # Include the latest day even if the current week is incomplete.
  ends <- unique(c(which(wday(dates, week_start = 1) == 7L), length(dates)))
  if (length(ends) == 1L) return(predictions)
  excess <- total[ends] - minimum[ends]
  final <- tail(excess, 1)
  fitted <- isoreg(head(excess, -1))$yf
  target <- minimum[ends] + c(pmin(final, pmax(0, fitted)), final)
  # Leave untouched weeks bit-for-bit identical despite isoreg rounding.
  changed <- abs(target - total[ends]) >= 1e-6
  target[!changed] <- total[ends][!changed]

  # Rescale daily increments within each changed week. Only a completely
  # flat week lacks daily shares, in which case split its increase evenly.
  adjusted <- total
  starts <- c(1L, head(ends, -1) + 1L)
  before <- c(0, head(total[ends], -1))
  new_before <- c(0, head(target, -1))
  for (i in which(changed | before != new_before)) {
    days <- seq.int(starts[i], ends[i])
    increase <- total[ends[i]] - before[i]
    share <- if (increase > 0) {
      (total[days] - before[i]) / increase
    } else {
      seq_along(days) / length(days)
    }
    adjusted[days] <- new_before[i] + share * (target[i] - new_before[i])
    adjusted[ends[i]] <- target[i]
  }
  stopifnot(all(diff(adjusted) >= -1e-6),
            all(diff(c(0, adjusted[ends] - minimum[ends])) >= -1e-6),
            tail(adjusted, 1) == tail(total, 1))

  # Keep the original cumulative bands unless a boundary would exclude
  # the adjusted point estimate. These are not intervals for weekly changes.
  predictions %>%
    mutate(fit = adjusted,
           ci_lower = pmin(ci_lower, fit), ci_upper = pmax(ci_upper, fit),
           pi_low = pmin(pi_low, fit), pi_high = pmax(pi_high, fit))
}

# 5. Generate GAM predictions for casualties and deaths -----------------------
generate_gam_prediction <- function(estimate_df = casualties_cumulative,
                                    pred_df = covars_cumulative,
                                    gtitle = "Casualties",
                                    weekly_floor = NULL,
                                    gam_formula = estimate ~

                                      # baseline trend using days since invasion
                                      s(days_since_invasion, k = 10) +
                                      days_since_invasion +

                                      # war-fires and visibility
                                      te(total_daily_log_war_fires_to_date,
                                         total_cloud_cover_in_east_of_country_to_date, k = c(4, 4)) +
                                      te(total_daily_log_war_fires_to_date_in_ukraine_held_area,
                                         total_cloud_cover_in_east_of_country_to_date, k = c(4, 4)) +
                                      te(total_daily_log_war_fires_to_date_in_russia_held_area,
                                         total_cloud_cover_in_east_of_country_to_date, k = c(4, 4)) +

                                      # change in territory over time
                                      s(total_change_in_area_assessed_as_russia_controlled, k = 5)){

  library(mgcv)
  gam_model <- gam(
    formula = gam_formula,
    data    = filter(estimate_df, weight > 0),
    weights = weight,
    family  = tw(link = "log"),
    method  = "REML",
    select  = TRUE
  )

  # Generate predictions:
  casualty_preds <- predict(
    gam_model,
    newdata = pred_df,
    type = "link",
    se.fit = TRUE
  )

  expected_dates <- seq.Date(from = invasion_start, to = Sys.Date(), by = "day")
  pred_dates <- pred_df %>%
    arrange(date) %>%
    pull(date)

  if (anyDuplicated(pred_dates) > 0) {
    stop("pred_df contains duplicated dates.")
  }

  pred_matches_expected <-
    length(pred_dates) == length(expected_dates) &&
    all(pred_dates == expected_dates)
  pred_missing_latest_only <-
    length(pred_dates) == length(expected_dates) - 1 &&
    all(pred_dates == expected_dates[-length(expected_dates)])

  if (!pred_matches_expected && !pred_missing_latest_only) {
    stop(
      paste0(
        "pred_df$date does not match the expected daily grid from invasion_start to Sys.Date(). ",
        "The only tolerated discrepancy is that pred_df may be missing the most recent date."
      )
    )
  }

  # Build predictions from the actual newdata used in predict(); this avoids
  # row-count mismatches if the global date grid and pred_df drift out of sync.
  predictions <- pred_df %>%
    arrange(date) %>%
    transmute(
      date = date,
      days_since_invasion = if ("days_since_invasion" %in% names(pred_df)) {
        days_since_invasion
      } else {
        as.numeric(date - invasion_start)
      }
    ) %>%
    mutate(
      fit_link = casualty_preds$fit,
      se_link  = casualty_preds$se.fit,
      fit      = exp(fit_link),
      ci_lower = exp(fit_link - 1.96 * se_link),
      ci_upper = exp(fit_link + 1.96 * se_link)
    )

  # retrieve Tweedie parameters
  phi   <- summary(gam_model)$dispersion
  p     <- gam_model$family$getTheta(TRUE)
  mu    <- predictions$fit  # on response scale
  var_y <- phi * mu^p

  # on link scale, approximate pi-se:
  se_pi_link <- sqrt(predictions$se_link^2 + (var_y / mu^2))

  predictions <- predictions %>%
    mutate(
      pi_low  = exp(fit_link - 1.96*se_pi_link),
      pi_high = exp(fit_link + 1.96*se_pi_link)
    )

  # Plot
  p <- ggplot(predictions, aes(x = date)) +
    geom_ribbon(aes(ymin = pi_low, ymax = pi_high), alpha = 0.2) +
    geom_ribbon(aes(ymin = ci_lower, ymax = ci_upper), fill = "steelblue", alpha = 0.3) +
    geom_line(aes(y = fit), color = "steelblue", size = 1) +
    labs(
      title = paste0("Predicted ", gtitle, ": mean ±95% CI (darker) and 95% PI (lighter)"),
      subtitle = 'Dots = data. Narrow band is confidence interval, wide is prediction interval',
      y     = "Casualties",
      x     = "Date"
    ) +
    theme_minimal()+
    geom_point(data=estimate_df, aes(x=date, y=estimate))
  print(p)

  # Smooth to lowest level of the estimates (7-day), ensure monotonically increasing
  predictions <- predictions %>% arrange(date)
  if(sum(duplicated(predictions$date))> 0){
    stop('Duplicated dates!')
  }



  # Set a rolling average for the specified columns with dynamic window size
  library(zoo)
  for(i in c('fit', 'ci_lower', 'ci_upper', 'pi_low', 'pi_high')) {
    predictions[, i] <- rollapply(predictions[, i], width = 7, FUN = function(x) mean(x, na.rm = T), fill = NA, align = 'right', partial = TRUE)
  }

  # Ensure all monotonically increasing
  for(i in c('fit', 'ci_lower', 'ci_upper', 'pi_low', 'pi_high')){
    predictions[, i] <- cummax(predictions[, i])
  }

  if (!is.null(weekly_floor)) {
    # The registry floor stays constant after the last reported Sunday.
    floor_index <- findInterval(predictions$date, weekly_floor$date)
    minimum <- c(0, weekly_floor$minimum)[floor_index + 1L]
    predictions <- predictions %>%
      mutate(across(c(fit, ci_lower, ci_upper, pi_low, pi_high), ~ pmax(.x, minimum))) %>%
      adjust_weekly_deaths(minimum)
  }

  p <- ggplot(predictions, aes(x = date)) +
    geom_ribbon(aes(ymin = pi_low, ymax = pi_high), alpha = 0.2) +
    geom_ribbon(aes(ymin = ci_lower, ymax = ci_upper), fill = "steelblue", alpha = 0.3) +
    geom_line(aes(y = fit), color = "steelblue", size = 1) +
    labs(
      title = paste0("Predicted ", gtitle, ": mean ±95% CI (darker) and 95% PI (lighter)"),
      subtitle = 'Dots = data. Narrow band is confidence interval, wide is prediction interval',
      y     = "Casualties",
      x     = "Date"
    ) +
    theme_minimal()+
    geom_point(data=estimate_df, aes(x=date, y=estimate))
  print(p)

  predictions <- predictions %>% rename(estimate = fit) %>% select(-fit_link, -se_link)

  return(predictions)}

# Casualties:
gam_casualties <- generate_gam_prediction(estimate_df = casualties_cumulative, gtitle="Casualties") %>%
  mutate(type = 'casualties',
         country = 'russia')

# Deaths:
gam_deaths <- generate_gam_prediction(estimate_df = deaths_cumulative, gtitle='Deaths',
                                      weekly_floor = meduza_floor) %>%
  mutate(type = 'deaths',
         country = 'russia')

# Test for large changes:
if(tests){
  diagnostic_data <- rbind(gam_casualties %>% 
                             filter(date == max(date[!is.na(estimate)])), 
                           sq_casualties %>% 
                             filter(date == max(date[!is.na(estimate)])),
                           gam_deaths %>% 
                             filter(date == max(date[!is.na(estimate)])),
                           sq_deaths %>% 
                             filter(date == max(date[!is.na(estimate)]))) %>%
    select(-type) %>%
    rename(type = date) %>%
    mutate(type = c('casualties new', 'casualties old',
                    'deaths new', 'deaths old'))

  for(i in c("estimate", "ci_lower", "ci_upper", "pi_low", "pi_high")){
    if(abs(max(gam_casualties[, i], na.rm = T) - max(sq_casualties[, i], na.rm = T)) > 50000){
      print(diagnostic_data)
      stop(paste('Problem for casualties data: unexpectedly large change in', i, '-- please inspect'))
    }
    if(abs(max(gam_deaths[, i], na.rm = T) - max(sq_deaths[, i], na.rm = T)) > 10000){
      print(diagnostic_data)
      stop(paste('Problem for deaths data: unexpectedly large change in', i, '-- please inspect'))
    }
    if(abs(min(gam_casualties[, i], na.rm = T) - min(sq_casualties[, i], na.rm = T)) > 50000){
      print(diagnostic_data)
      stop(paste('Problem for casualties data: unexpectedly large change in start of ', i, '-- please inspect'))
    }
    if(abs(min(gam_deaths[, i], na.rm = T) - min(sq_deaths[, i], na.rm = T)) > 10000){
      print(diagnostic_data)
      stop(paste('Problem for deaths data: unexpectedly large change in start of', i, '-- please inspect'))
    }
  }
}
# Export data
write_csv(gam_casualties %>% arrange(desc(date)), 'output-data/tracker/meta-estimate-casualties.csv')
write_csv(gam_deaths %>% arrange(desc(date)), 'output-data/tracker/meta-estimate-deaths.csv')

# Export chart
library(scales)
rosstat_label <- "Soldier deaths registered by August 28, 2026,\nin records from claimed Rosstat hack"
method_note <- "*Meta-estimate based on trends in war intensity, territory shifts and\ncredible open-source and intelligence assessments"
note_style <- element_text(size = 9, lineheight = 1.1, colour = '#4d4d4d', hjust = 0)
tracker_plot <- ggplot(gam_casualties, aes(x = date)) +
  geom_ribbon(aes(ymin = pi_low, ymax = pi_high), alpha = 0.2) +
  geom_ribbon(aes(ymin = ci_lower, ymax = ci_upper), fill = "steelblue", alpha = 0.3) +
  geom_line(aes(y = estimate, colour = 'Casualties'), linewidth = 1) +
  geom_point(data = casualties_cumulative, aes(y = estimate), colour = 'steelblue', alpha = 0.5, na.rm = TRUE) +

  geom_ribbon(data = gam_deaths, aes(ymin = pi_low, ymax = pi_high), alpha = 0.2) +
  geom_ribbon(data = gam_deaths, aes(ymin = ci_lower, ymax = ci_upper), fill = "darkblue", alpha = 0.3) +
  geom_line(data = gam_deaths, aes(y = estimate, colour = 'Deaths'), linewidth = 1) +
  geom_point(data = filter(deaths_cumulative, source != 'Meduza' | estimate_type == 'estimate'),
             aes(y = estimate), colour = 'darkblue', alpha = 0.5, na.rm = TRUE) +
  geom_step(data = meduza_floor, aes(y = minimum, linetype = rosstat_label),
            colour = '#666666', linewidth = 0.75, key_glyph = 'path') +
  scale_colour_manual(
    name = NULL,
    values = c('Casualties' = 'steelblue', 'Deaths' = 'darkblue')
  ) +
  scale_linetype_manual(
    name = NULL, values = 'dotted',
    guide = guide_legend(position = 'bottom', theme = theme(legend.text = note_style))
  ) +

  labs(
    title = "Predicted Russian casualties and deaths*",
    subtitle = "Solid lines show central estimates. Darker bands show 95% confidence intervals and lighter bands show 95% prediction intervals.",
    caption = expression("Source:" ~ italic("The Economist")),
    y     = "",
    x     = ""
  ) +
  theme_minimal() +
  theme(
    legend.position = 'top',
    legend.justification = 'left',
    legend.justification.bottom = 'right',
    plot.caption = element_text(hjust = 0, colour = '#4d4d4d'),
    panel.background = element_rect(fill = "white"),  # White background for the plot panel
    plot.background = element_rect(fill = "white")   # White background for the entire plot
  )+
  scale_y_continuous(labels = label_comma())
# Share the bottom legend row so both two-line notes align above the source.
tracker_layout <- ggplotGrob(tracker_plot)
footer <- subset(tracker_layout$layout, name == 'guide-box-bottom')
tracker_layout <- gtable::gtable_add_grob(
  tracker_layout, element_grob(note_style, label = method_note, x = 0, y = 0.5, vjust = 0.5),
  t = footer$t, l = footer$l, r = footer$r
)
ggsave('plots/meta-estimate.png', plot = tracker_layout, width = 12, height = 8)

# Add a column to identify the source of the data (deaths or casualties)
deaths_cumulative <- deaths_cumulative %>%
  mutate(source_type = "deaths")
casualties_cumulative <- casualties_cumulative %>%
  mutate(source_type = "casualties")

# Export raw estimates
raw_data <- rbind(deaths_cumulative, casualties_cumulative) %>%
  filter(!is.na(estimate))
write_csv(raw_data, 'output-data/tracker/raw_estimates.csv')

# Number of estimates used:

# Combine the data, filter out NAs in 'estimate', and select 'source' and 'source_type'
combined_data <- rbind(deaths_cumulative, casualties_cumulative) %>%
  filter(!is.na(estimate), weight > 0) %>%
  select(source, source_type, source_id)

# Create a table counting the occurrences for each source
source_count <- combined_data %>%
  group_by(source, source_type) %>%
  summarise(count = n_distinct(source_id)) %>%
  spread(key = source_type, value = count, fill = 0)

# Create the overall count for each source
overall_count <- combined_data %>%
  group_by(source) %>%
  summarise(Overall = n_distinct(source_id))

# Merge overall count with deaths and casualties counts
final_table <- source_count %>%
  left_join(overall_count, by = "source")

# Add a final row with the sum across all sources
final_row <- tibble(
  source = "Total",
  deaths = sum(final_table$deaths, na.rm = TRUE),
  casualties = sum(final_table$casualties, na.rm = TRUE),
  Overall = sum(final_table$Overall, na.rm = TRUE)
)

# Combine the final table with the summary row
final_table_with_total <- bind_rows(final_table, final_row)

# Write the final table with the total row to CSV
write_csv(final_table_with_total, "output-data/tracker/meta_estimate_sources_summary.csv")
