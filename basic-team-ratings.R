library(dplyr)
library(stringr)
library(tidyr)
library(glmnet)
library(Matrix)

# -------------------------
# 1) Prep: game-level EPA rows
# -------------------------
make_game_level <- function(pbp_rp,
                            use_competitive_wp = FALSE,
                            wp_lo = 0.1, wp_hi = 0.9) {
  
  x <- pbp_rp %>%
    mutate(
      week = as.integer(week),
      # make sure these exist in pbp_rp already; if not, create earlier from schedule join
      pos_key = if_else(pos_div == "fbs", paste0("T_", as.character(pos_team)), paste0("DIV_", pos_div)),
      def_key = if_else(def_div == "fbs", paste0("T_", as.character(def_pos_team)), paste0("DIV_", def_div))
    ) %>%
    filter(!is.na(EPA)) %>%
    filter(is_kneel != TRUE, is_spike != TRUE) %>%
    filter(is.na(penalty_no_play) | penalty_no_play == 0)
  
  if (use_competitive_wp && ("wp_before" %in% names(x))) {
    x <- x %>% filter(wp_before >= wp_lo, wp_before <= wp_hi)
  }
  
  # game-aggregated: one row per offense-defense-game (weights = plays)
  x %>%
    group_by(season, week, game_id, pos_key, def_key, hfa) %>%
    summarize(
      n = n(),
      epa = mean(EPA, na.rm = TRUE),
      .groups = "drop"
    ) %>%
    arrange(season, week)
}

# -------------------------
# 2) Ridge fit (fast)
# -------------------------
fit_team_effects_ridge_fast <- function(train_g, lambda = 200, use_elo = FALSE) {
  
  # if you want, you can include elo_diff (must be in train_g)
  if (use_elo) {
    stopifnot("elo_diff" %in% names(train_g))
    X <- Matrix::sparse.model.matrix(~ 0 + hfa + elo_diff + pos_key + def_key, data = train_g)
  } else {
    X <- Matrix::sparse.model.matrix(~ 0 + hfa + pos_key + def_key, data = train_g)
  }
  
  y <- train_g$epa
  w <- train_g$n
  
  fit <- glmnet::glmnet(X, y, alpha = 0, lambda = lambda, weights = w, standardize = TRUE)
  
  coef_mat <- as.matrix(coef(fit, s = lambda))
  tibble(term = rownames(coef_mat), value = coef_mat[, 1])
}

# -------------------------
# 3) Priors: division baselines + season carryover decay
# -------------------------
div_priors_default <- function() {
  tibble(
    div = c("fbs", "fcs", "ii", "iii", "na"),
    off_prior = c(0, -0.00010, -0.00014, -0.00018, -0.00012),
    def_prior = c(0,  0.00012,  0.00018,  0.00024,  0.00015)
  )
}

key_to_div <- function(team_key) {
  ifelse(str_detect(team_key, "^DIV_"), str_remove(team_key, "^DIV_"), "fbs")
}

build_priors_for_season <- function(keys,
                                    prev_end = NULL,
                                    carryover = 0.60,
                                    div_priors = div_priors_default()) {
  
  pri <- tibble(team_key = keys) %>%
    mutate(
      div = key_to_div(team_key),
      is_div = str_detect(team_key, "^DIV_")
    ) %>%
    left_join(div_priors, by = "div")
  
  if (!is.null(prev_end)) {
    pri <- pri %>%
      left_join(prev_end, by = "team_key") %>%
      mutate(
        # ONLY carry over for real teams (T_*). DIV_* stays at hard-coded priors.
        off_prior = if_else(!is_div & !is.na(off_end), carryover * off_end, off_prior),
        def_prior = if_else(!is_div & !is.na(def_end), carryover * def_end, def_prior)
      ) %>%
      select(team_key, div, off_prior, def_prior)
  } else {
    pri <- pri %>% select(team_key, div, off_prior, def_prior)
  }
  
  pri
}

# -------------------------
# 4) Weekly ratings with shrinkage (no leakage)
# -------------------------
get_weekly_team_ratings_better <- function(game_g,
                                           min_week = 2,
                                           lambda = 200,
                                           min_train_games = 200,
                                           use_elo = FALSE,
                                           # shrinkage: prior "sample size" in play units
                                           prior_k_plays = 800,
                                           # between-seasons uncertainty (0..1): lower => more reset each year
                                           carryover = 0.60,
                                           div_priors = div_priors_default()) {
  
  seasons <- sort(unique(game_g$season))
  out_weeks <- list()
  prev_end <- NULL
  
  for (s in seasons) {
    g_s <- game_g %>% filter(season == s)
    weeks <- sort(unique(g_s$week))
    
    keys_s <- sort(unique(c(g_s$pos_key, g_s$def_key)))
    pri_s <- build_priors_for_season(keys_s, prev_end = prev_end, carryover = carryover, div_priors = div_priors)
    
    for (w in weeks[weeks >= min_week]) {
      
      train <- g_s %>% filter(week < w)
      
      # counts for shrinkage (plays seen entering week)
      off_counts <- train %>% group_by(pos_key) %>% summarize(n_off = sum(n), .groups = "drop")
      def_counts <- train %>% group_by(def_key) %>% summarize(n_def = sum(n), .groups = "drop")
      
      # fit ridge if enough data; otherwise just use priors
      if (nrow(train) >= min_train_games) {
        coef_df <- fit_team_effects_ridge_fast(train, lambda = lambda, use_elo = use_elo)
        
        off_est <- coef_df %>%
          filter(str_detect(term, "^pos_key")) %>%
          transmute(team_key = str_remove(term, "^pos_key"), off_est = value)
        
        def_est <- coef_df %>%
          filter(str_detect(term, "^def_key")) %>%
          transmute(team_key = str_remove(term, "^def_key"), def_est = value)
      } else {
        off_est <- tibble(team_key = character(), off_est = numeric())
        def_est <- tibble(team_key = character(), def_est = numeric())
      }
      
      wk_tbl <- pri_s %>%
        mutate(season = s, week = w) %>%
        left_join(off_est, by = "team_key") %>%
        left_join(def_est, by = "team_key") %>%
        left_join(off_counts, by = c("team_key" = "pos_key")) %>%
        left_join(def_counts, by = c("team_key" = "def_key")) %>%
        mutate(
          n_off = replace_na(n_off, 0),
          n_def = replace_na(n_def, 0),
          is_div = str_detect(team_key, "^DIV_"),
          
          off_epa = if_else(
            !is.na(off_est),
            (off_est * n_off + off_prior * prior_k_plays) / (n_off + prior_k_plays),
            off_prior
          ),
          def_epa = if_else(
            !is.na(def_est),
            (def_est * n_def + def_prior * prior_k_plays) / (n_def + prior_k_plays),
            def_prior
          ),
          
          # FREEZE non-FBS buckets (DIV_*) to priors
          off_epa = if_else(is_div, off_prior, off_epa),
          def_epa = if_else(is_div, def_prior, def_epa),
          
          team_id = if_else(str_detect(team_key, "^T_"), str_remove(team_key, "^T_"), NA_character_)
        ) %>%
        select(season, week, team_key, team_id, div, off_epa, def_epa, n_off, n_def)
      
      out_weeks[[length(out_weeks) + 1]] <- wk_tbl
    }
    
    # end-of-season ratings to carry into next season (entering next year)
    # use all weeks as training, and extract final shrunk ratings at week = max_week + 1
    w_end <- max(weeks, na.rm = TRUE) + 1
    train_end <- g_s
    
    off_counts_end <- train_end %>% group_by(pos_key) %>% summarize(n_off = sum(n), .groups = "drop")
    def_counts_end <- train_end %>% group_by(def_key) %>% summarize(n_def = sum(n), .groups = "drop")
    
    if (nrow(train_end) >= min_train_games) {
      coef_df_end <- fit_team_effects_ridge_fast(train_end, lambda = lambda, use_elo = use_elo)
      
      off_end_est <- coef_df_end %>%
        filter(str_detect(term, "^pos_key")) %>%
        transmute(team_key = str_remove(term, "^pos_key"), off_est = value)
      
      def_end_est <- coef_df_end %>%
        filter(str_detect(term, "^def_key")) %>%
        transmute(team_key = str_remove(term, "^def_key"), def_est = value)
    } else {
      off_end_est <- tibble(team_key = character(), off_est = numeric())
      def_end_est <- tibble(team_key = character(), def_est = numeric())
    }
    
    end_tbl <- pri_s %>%
      left_join(off_end_est, by = "team_key") %>%
      left_join(def_end_est, by = "team_key") %>%
      left_join(off_counts_end, by = c("team_key" = "pos_key")) %>%
      left_join(def_counts_end, by = c("team_key" = "def_key")) %>%
      mutate(
        n_off = replace_na(n_off, 0),
        n_def = replace_na(n_def, 0),
        is_div = str_detect(team_key, "^DIV_"),
        
        off_end = if_else(
          !is.na(off_est),
          (off_est * n_off + off_prior * prior_k_plays) / (n_off + prior_k_plays),
          off_prior
        ),
        def_end = if_else(
          !is.na(def_est),
          (def_est * n_def + def_prior * prior_k_plays) / (n_def + prior_k_plays),
          def_prior
        ),
        
        # FREEZE non-FBS buckets
        off_end = if_else(is_div, off_prior, off_end),
        def_end = if_else(is_div, def_prior, def_end)
      ) %>%
      select(team_key, off_end, def_end)
    
    prev_end <- end_tbl
  }
  
  team_week <- bind_rows(out_weeks) %>% arrange(season, week, team_key)
  list(team_week = team_week)
}

# -------------------------
# 5) Run it
# -------------------------
# game-level (fast)
game_g <- make_game_level(pbp_rp, use_competitive_wp = FALSE)

ratings <- get_weekly_team_ratings_better(
  game_g,
  min_week = 2,
  lambda = 200,            # tune if you want
  min_train_games = 200,   # game-rows threshold, not plays
  use_elo = FALSE,         # set TRUE if you add elo_diff to game_g
  prior_k_plays = 800,     # bigger => more shrink early 
  carryover = 0.60         # smaller => more "reset" each season
)

team_week_ratings <- ratings$team_week
# View(team_week_ratings)
