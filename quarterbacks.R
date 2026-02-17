library(tidyverse)
library(slider)
library(tidyr)
library(purrr)
library(mgcv)

team_plays <- pbp_rp %>% 
  filter(is_kneel != TRUE, is_spike != TRUE) %>% 
  group_by(game_id, season, week, pos_team, def_pos_team) %>% 
  summarize(plays = n())

qb_game <- pbp_rp %>%
  mutate(week = as.integer(week)) %>%
  filter(is_kneel != TRUE, is_spike != TRUE) %>%
  filter(is.na(penalty_no_play) | penalty_no_play == 0) %>%
  filter(!is.na(name), id != "", position == "QB") %>%
  group_by(game_id, season, week, pos_team, def_pos_team, def_div, id) %>%
  summarize(
    name = first(na.omit(name)),
    dropbacks = n(),
    epa_sum = sum(EPA, na.rm = TRUE),
    success_sum = sum(success, na.rm = TRUE),
    epa_per_db = epa_sum / dropbacks,
    success_rate = success_sum / dropbacks,
    .groups = "drop"
  ) %>%
  left_join(team_div_lookup, by = c("def_pos_team" = "team", "season")) %>% 
  mutate(div = ifelse(is.na(div), "iii", div),
         def_team_join = ifelse(div != "fbs", div, def_pos_team)) %>% 
  left_join(
    team_week_ratings %>% 
      mutate(team_id = ifelse(is.na(team_id), div, team_id)) %>% 
      select(season, week, team_id, def_epa),
    by = c("season", "week", "def_team_join" = "team_id")
  ) %>%
  arrange(id, season, week) %>% 
  mutate(def_epa = ifelse(is.na(def_epa), mean(team_week_ratings$def_epa, na.rm = T), def_epa)) 

qb_game2 <- qb_game %>%
  mutate(
    qb_id = factor(id)
  ) %>%
  filter(dropbacks >= 12, !is.na(def_epa))

fit <- lm(epa_per_db ~ qb_id + def_epa, data = qb_game2, weights = dropbacks)

b <- coef(fit)
mu <- unname(b["(Intercept)"])
beta_def <- unname(b["def_epa"])

qb_game3 <- qb_game2 %>%
  mutate(
    exp_epa = mu + beta_def * def_epa,
    epa_adj = epa_per_db - exp_epa,
    rating = 100*percent_rank(epa_adj)
  )

team_games <- bind_rows(
  schedule %>% transmute(game_id, season, week, team = home_team, opp = away_team),
  schedule %>% transmute(game_id, season, week, team = away_team, opp = home_team)
)

qb_rosters <- rosters %>%
  filter(position == "QB") %>%
  transmute(
    id = athlete_id,
    season,
    team,
    qb_name = paste(first_name, last_name)
  ) %>%
  distinct() %>% 
  arrange(season) %>% 
  group_by(id, qb_name) %>% 
  mutate(years_exp = row_number()) %>% 
  ungroup()

qb_game_panel <- team_games %>%
  inner_join(qb_rosters, by = c("season", "team"))
qb_game_panel$id <- as.double(qb_game_panel$id)

qb_game_panel <- qb_game_panel %>%
  left_join(
    qb_game3 %>%
      transmute(game_id, season, week, team = pos_team, id,
                played_dropbacks = dropbacks,
                epa_adj = epa_adj,      # or your preferred signal
                game_rating = rating),  # optional
    by = c("game_id","season","week","team","id")
  ) %>%
  mutate(
    played = !is.na(played_dropbacks) & played_dropbacks > 0
  ) %>% 
  arrange(season, week) %>% 
  group_by(qb_name, id) %>% 
  mutate(game_num = row_number(),
            games_played = cumsum(played)) %>% 
  ungroup() 

QBs <- c("QB", "DUAL", "PRO", "ATH")
priors_df_epa <- qb_game_panel %>%
  left_join(recruiting %>% filter(position%in% QBs) %>%
              transmute(id=as.double(athlete_id), recruit_rating=rating),
            by="id") %>%
  filter(played, games_played <= 8, !is.na(epa_adj)) %>%
  group_by(id, qb_name, recruit_rating) %>%
  summarise(
    avg_epa_adj_1to8 = mean(epa_adj, na.rm=TRUE),
    n_games = n(),
    .groups="drop"
  ) %>% 
  filter(n_games > 5)

fit_prior_mean_epa <- gam(
  avg_epa_adj_1to8 ~ s(recruit_rating, k = 6),
  data = priors_df_epa,
  weights = n_games,
  method = "REML"
)
plot(fit_prior_mean_epa, shade = TRUE)

qb_game_panel2 <- qb_game_panel %>%
  left_join(
    recruiting %>%
      filter(position %in% QBs) %>%
      transmute(id = as.double(athlete_id),
                recruit_rating = rating),
    by = "id"
  ) %>% 
  mutate(
    prior_mean_epa = if_else(
      !is.na(recruit_rating),
      as.numeric(predict(fit_prior_mean_epa, newdata = ., type = "response")),
      NA_real_
    )
  )

K0 <- 120  # tune later (acts like prior dropbacks)

qb_game_season <- qb_game_panel2 %>%
  arrange(id, season, week) %>%
  group_by(id, season) %>%
  mutate(
    # values only when they played
    db_played = if_else(played, played_dropbacks, 0),
    epa_played = if_else(played, epa_adj, 0),
    
    # cumulative evidence THROUGH PRIOR GAME (no leakage):
    cum_db_prev  = lag(cumsum(db_played), default = 0),
    cum_epadb_prev = lag(cumsum(epa_played * db_played), default = 0),
    
    # entering-game projection (posterior mean before this game)
    qb_epa_enter = (prior_mean_epa * K0 + cum_epadb_prev) / (K0 + cum_db_prev),
    
    # after-game posterior mean (optional, mostly for debugging)
    cum_db_post  = cumsum(db_played),
    cum_epadb_post = cumsum(epa_played * db_played),
    qb_epa_post  = (prior_mean_epa * K0 + cum_epadb_post) / (K0 + cum_db_post)
  ) %>%
  ungroup()


# qb_seasons <- qb_game3 %>% 
#   group_by(name, id, pos_team, season) %>% 
#   summarize(games = n(),
#             avg_def = mean(exp_epa),
#             avg_rating = mean(rating)) %>% 
#   filter(games > 7) %>% 
#   arrange(-avg_rating)

# qb_game_filtered <- qb_game %>% 
#   filter(dropbacks > quantile(qb_game$dropbacks, probs = 0.33, na.rm = TRUE))
# 
# min_values <- c(10, 20, 40, 60, 80, 120, 160, 200, 240, 280, 320)
# window_values <- c(1, 2, 3, 4, 6, 8)
# weight_values <- c(0.1, 0.2, 0.3, 0.4, 0.5, 0.6, 0.7, 0.8, 0.9, 1.0)
# 
# grid <- tidyr::crossing(
#   MIN_DROPBACKS = min_values,
#   rolling_window_games = window_values,
#   weight = weight_values
# )
# 
# results_epa <- grid %>%
#   mutate(mse = purrr::pmap_dbl(
#     list(MIN_DROPBACKS, rolling_window_games, weight),
#     ~ best_mse_db(qb_game_filtered, epa_sum, dropbacks, ..1, ..2, ..3, "qb_epa")
#   )) %>%
#   arrange(mse)
# 
# best_epa_params <- results_epa %>% slice(1)
# best_epa_params
# 
# # create prior before the season using recruting rating + previous performance + years of experience + coaching effects(?)
# 
# qb_game_epa <- qb_game %>%
#   weighted_metric(
#     id_col = id,
#     num_col = epa_sum,
#     den_col = dropbacks,
#     MIN_DROPBACKS = best_epa_params$MIN_DROPBACKS,
#     rolling_window_games = best_epa_params$rolling_window_games,
#     weight = best_epa_params$weight,
#     out_prefix = "qb_epa"
#   ) %>%
#   mutate(epa_per_db = epa_sum / dropbacks)
# 
# summary(lm(epa_per_db ~ qb_epa_prev, data = qb_game_epa %>% filter(dropbacks >= 15)))$r.squared # 0.389
# summary(lm(success_rate ~ qb_epa_prev, data = qb_game_epa %>% filter(dropbacks >= 15)))$r.squared # 0.0442
# 
