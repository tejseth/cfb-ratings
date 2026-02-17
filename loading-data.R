pbp <- cfbfastR::load_cfb_pbp(2019:2025)
rosters <- map_dfr(
  2019:2025,
  ~ cfbfastR::load_cfb_rosters(.x) %>%
    mutate(season = .x)
)
schedule <- cfbfastR::load_cfb_schedules(2019:2025)

qbs <- rosters %>%
  select(athlete_id, position, season) %>%
  filter(position == "QB") %>%
  distinct() %>%
  mutate(qb_athlete_id = athlete_id) %>% 
  rename(year = season)
qbs$qb_athlete_id <- as.double(qbs$qb_athlete_id)

team_div_lookup <- bind_rows(
  schedule %>%
    filter(!is.na(home_division)) %>%
    transmute(team = home_team, season, div = home_division),
  schedule %>%
    filter(!is.na(away_division)) %>%
    transmute(team = away_team, season, div = away_division)
) %>%
  group_by(team, season) %>%
  summarize(div = dplyr::first(div), .groups = "drop")

pbp_rp <- pbp %>%
  left_join(team_div_lookup %>% rename(pos_div = div), by = c("pos_team" = "team", "season")) %>% 
  left_join(team_div_lookup %>% rename(def_div = div), by = c("def_pos_team" = "team", "season")) %>% 
  mutate(week = ifelse(season_type == "postseason", week + max(pbp$week), week)) %>% 
  filter(pass == 1 | rush == 1) %>% 
  mutate(
    play_text_lc = str_to_lower(coalesce(play_text, "")),
    is_kneel = str_detect(play_text_lc, "kneel"),
    is_spike = str_detect(play_text_lc, "spike"),
    is_scramble = rush == 1 &
      str_detect(play_text_lc, "scrambl") &
      !is_kneel & !is_spike,
    passer_player_id = case_when(
      !is.na(completion_player_id) ~ completion_player_id,
      .default = incompletion_player_id
    ),
    passer_player_name = case_when(
      !is.na(completion_player_id) ~ completion_player,
      .default = incompletion_player
    ),
    id = ifelse(is.na(rush_player_id), passer_player_id, rush_player_id),
    name = ifelse(is.na(rusher_player_name), passer_player_name, rusher_player_name),
    hfa = dplyr::case_when(
      neutral_site ~ 0,
      pos_team == home_team ~ 1,
      TRUE ~ -1
    ),
    pos_div = ifelse(is.na(pos_div), "iii", pos_div),
    def_div = ifelse(is.na(def_div), "iii", def_div)
  ) %>% 
  left_join(qbs, by = c("id" = "qb_athlete_id", "year" = "year")) %>%
  mutate(
    rush_by_qb = !is.na(position),
    is_dropback = (pass_attempt == 1 | sack == 1 | rush_by_qb)
  )


recruiting <- map_dfr(
  2019:2025,
  ~ cfbfastR::cfbd_recruiting_player(.x) %>%
    mutate(season = .x)
)
recruiting$athlete_id <- as.double(recruiting$athlete_id)

recruiting$clean_name <- nflreadr::clean_player_names(recruiting$name)
