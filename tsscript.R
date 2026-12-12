library(tidyverse)
library(rstanarm)
library(performance)
library(see)
library(readr)
library(janitor)
library(mgcv)
CAOS_Ticket_History <- read_csv("c:/Users/User/Downloads/CAOS Ticket History.csv") |> janitor::clean_names()
caos_panel <- CAOS_Ticket_History %>%
  # 1. Pivot all seasonal columns into long format
  pivot_longer(
    cols = -number_of_days_until_concert,
    names_to = c("season", ".value"),
    names_pattern = "^([a-z]+[0-9]{4})_(.*)"
  ) |>
  # 4. Organize logically as a panel dataset
  arrange(season, desc(number_of_days_until_concert)) |>
mutate(season=factor(season),
  is_winter = factor(if_else(str_detect(season, "winter"), 1, 0)),
  change_tickets=tickets-lag(tickets)) |>
    mutate(tickets_lag1 = lag(tickets, 1)) %>%
  ungroup() %>%
  filter(!is.na(tickets_lag1))
caos_panel <- caos_panel %>%
  group_by(season) %>% # Replace 'concert_id' with your actual concert ID column name
  mutate(
    release_lead_time = max(number_of_days_until_concert, na.rm = TRUE),
    first_3_days = as.integer(number_of_days_until_concert >= (release_lead_time - 2))
  ) %>%
  ungroup()
Book1 <- read_excel("c:/Users/User/Downloads/Book1.xlsx", sheet = "Sheet3")
new_season = data.frame(tickets = Book1$Count,
season = c(sapply(rep(1,16),FUN = function(x) print("winter2026"))),
is_winter = c(seq(1:16)^0),
number_of_days_until_concert = c(15,14,13,12,11,10,9,8,7,6,5,4,3,2,1,0))

new_season <- new_season %>%
  mutate(is_winter = as.factor(is_winter))

caos_panel <- bind_rows(caos_panel, new_season)
simplegam = gam(tickets~s(number_of_days_until_concert,by=is_winter)+s(season,bs="re"),data = caos_panel)
simplegamp = gam(tickets~s(number_of_days_until_concert,by=is_winter)+s(season,bs="re")+lag(change_tickets,1),data = caos_panel,family = nb(),method = "MLE")
simplegamp_null = gam(tickets~s(number_of_days_until_concert)+s(season,bs="re")+lag(change_tickets,1),data = caos_panel,family = nb(),method = "MLE")
simplegamp = stan_gamm4(change_tickets~s(number_of_days_until_concert,by=is_winter)+lag(change_tickets,1),data = caos_panel,cores=8,chains=8,adapt_delta = 0.99,prior_smooth = exponential(2))
simplegamp_null = stan_gamm4(change_tickets~s(number_of_days_until_concert)+lag(change_tickets,1),data = caos_panel,cores=8,chains=8,adapt_delta = 0.99,prior_smooth = exponential(2))
simplegamp = gam(change_tickets~s(number_of_days_until_concert,by=is_winter)+lag(change_tickets,1),data = caos_panel)
simplegamp_null = gam(change_tickets~s(number_of_days_until_concert)+lag(change_tickets,1),data = caos_panel)
set.seed(123)
simplegamp = stan_gamm4(tickets~s(number_of_days_until_concert,by=is_winter),random=~(1|season),data = caos_panel,cores=6,chains=6,adapt_delta = 0.99,prior_smooth = exponential(2),family = neg_binomial_2())
simplegamp_null = stan_gamm4(tickets~s(number_of_days_until_concert)+tickets_lag1,random=~(1|season),data = caos_panel,cores=8,chains=8,adapt_delta = 0.99,prior_smooth = exponential(2),family=neg_binomial_2())
fullloo = loo(simplegamp,cores = 8,k_threshold = 0.7)
nullloo = loo(simplegamp_null,cores = 8,k_threshold = 0.7)

simplegamp_rs <- stan_gamm4(
  tickets ~
    s(number_of_days_until_concert, by = is_winter) +
    s(number_of_days_until_concert, season, bs = "fs"),
  random = ~(1 | season),
  data = caos_panel,
  cores = 6,
  chains = 6,
  adapt_delta = 0.99,
  prior_smooth = exponential(2),
  family = neg_binomial_2()
)
loo_compare(fullloo,nullloo)
saveRDS(simplegamp, file = "caos_modelup2026.rds")
saveRDS(simplegamp_rs, file = "caos_modelrs.rds")
# Load the saved model later
simplegampl <- readRDS(file = "caos_model.rds")
simplegampl <- readRDS(file = "caos_model.rds")
# Code not mine as i hate making prediction grids#
library(ggplot2)

# 1. Known status at 6 days before the concert
current_day     <- 6
current_tickets <- 247

# 2. Create prediction grid ONLY for the remaining days (5 down to 0)
future_data <- data.frame(
  number_of_days_until_concert = (current_day - 1):0, # Days 5, 4, 3, 2, 1, 0
  is_winter = factor(1, levels = c(0, 1)),            # Change to 1 if numeric in your data
  tickets_lag1 = 5,                                   # Optional: set to actual Day 6 sales if known the slope is close to zero anyways
  season = NA                                         # Or set to current season name without re.form = NA
)

# 3. Simulate daily ticket counts for the remaining 6 days (Days 5 -> 0)
future_draws <- posterior_predict(simplegampl, newdata = future_data, re.form = NA)

# 4. Add cumulative future sales onto the 220 tickets already sold
cum_future_draws <- current_tickets + t(apply(future_draws, 1, cumsum))

# 5. Summarize predictions for Days 5 -> 0
future_data$cum_median <- apply(cum_future_draws, 2, median)
future_data$cum_low90  <- apply(cum_future_draws, 2, quantile, 0.05)
future_data$cum_high90 <- apply(cum_future_draws, 2, quantile, 0.95)
future_data$cum_low50  <- apply(cum_future_draws, 2, quantile, 0.25)
future_data$cum_high50 <- apply(cum_future_draws, 2, quantile, 0.75)

# 6. Prepend the Day 6 anchor row (zero uncertainty at Day 6 since 220 is known)
anchor_row <- data.frame(
  number_of_days_until_concert = current_day,
  is_winter = factor(1, levels = c(0, 1)),
  tickets_lag1 = NA,
  season = NA,
  cum_median = current_tickets,
  cum_low90  = current_tickets,
  cum_high90 = current_tickets,
  cum_low50  = current_tickets,
  cum_high50 = current_tickets
)

plot_df <- rbind(anchor_row, future_data)

# 7. Plot the updated forecast from Day 6 to Concert Day (0)
ggplot(plot_df, aes(x = number_of_days_until_concert)) +
  geom_ribbon(aes(ymin = cum_low90, ymax = cum_high90, fill = "90% Prediction Interval"), alpha = 0.2) +
  geom_ribbon(aes(ymin = cum_low50, ymax = cum_high50, fill = "50% Prediction Interval"), alpha = 0.4) +
  geom_line(aes(y = cum_median), color = "#1e8449", linewidth = 1.2) +
  geom_point(data = anchor_row, aes(y = cum_median), color = "#145a32", size = 3) +
  scale_x_reverse(breaks = 6:0) +
  scale_fill_manual(
    name = "Uncertainty",
    values = c("90% Prediction Interval" = "#58d68d", "50% Prediction Interval" = "#28b463")
  ) +
  labs(
    title = "Updated Cumulative Ticket Sales Forecast",
    subtitle = "Anchored at actual tickets sold n days before the concert",
    x = "Days Until Concert",
    y = "Cumulative Tickets Sold"
  ) +
  theme_minimal() +
  theme(legend.position = "top")

# 8. Print updated final total projection for Concert Day (Day 0)
final_totals <- cum_future_draws[, ncol(cum_future_draws)]
cat("Updated Median Total Tickets:", median(final_totals), "\n")
cat("Updated 90% Prediction Interval:", quantile(final_totals, c(0.05, 0.95)), "\n")
