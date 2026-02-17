weighted_metric <- function(df, id_col, num_col, den_col,
                            MIN_DROPBACKS, rolling_window_games, weight, out_prefix) {
  stopifnot(weight >= 0, weight <= 1)
  
  id_col <- rlang::ensym(id_col)
  num_col <- rlang::ensym(num_col)
  den_col <- rlang::ensym(den_col)
  
  # league prior rate (you can swap this to season-only if you want)
  league_avg <- sum(dplyr::pull(df, !!num_col), na.rm = TRUE) /
    sum(dplyr::pull(df, !!den_col), na.rm = TRUE)
  
  df %>%
    arrange(!!id_col, season, week) %>%
    group_by(!!id_col) %>%
    mutate(
      # lag to enforce "entering game" (no leakage)
      num_lag = dplyr::lag(!!num_col),
      den_lag = dplyr::lag(!!den_col),
      
      # career totals entering game
      career_num = cumsum(replace_na(num_lag, 0)),
      career_den = cumsum(replace_na(den_lag, 0)),
      
      # rolling totals entering game
      roll_num = slide_dbl(num_lag, ~ sum(.x, na.rm = TRUE),
                           .before = rolling_window_games - 1, .complete = FALSE),
      roll_den = slide_dbl(den_lag, ~ sum(.x, na.rm = TRUE),
                           .before = rolling_window_games - 1, .complete = FALSE),
      
      # shrink BOTH career and rolling to league avg using MIN_DROPBACKS
      career_shrunk = if_else(
        career_den > 0,
        (career_num + league_avg * MIN_DROPBACKS) / (career_den + MIN_DROPBACKS),
        NA_real_
      ),
      rolling_shrunk = if_else(
        roll_den > 0,
        (roll_num + league_avg * MIN_DROPBACKS) / (roll_den + MIN_DROPBACKS),
        NA_real_
      ),
      
      # blend career vs rolling
      blended = weight * career_shrunk + (1 - weight) * rolling_shrunk,
      
      # if one side is missing early, fall back to the other (optional but recommended)
      "{out_prefix}_prev" := coalesce(blended, career_shrunk, rolling_shrunk)
    ) %>%
    ungroup()
}

best_mse_db <- function(data, num_col, den_col, MIN_DROPBACKS, rolling_window_games, weight, prefix) {
  tmp <- weighted_metric(
    df = data,
    id_col = id,
    num_col = {{ num_col }},
    den_col = {{ den_col }},
    MIN_DROPBACKS = MIN_DROPBACKS,
    rolling_window_games = rolling_window_games,
    weight = weight,
    out_prefix = prefix
  )
  
  prev_col <- paste0(prefix, "_prev")
  
  actual <- tmp[[rlang::as_name(rlang::ensym(num_col))]] /
    tmp[[rlang::as_name(rlang::ensym(den_col))]]
  
  keep <- !is.na(tmp[[prev_col]])
  mean((actual[keep] - tmp[[prev_col]][keep])^2, na.rm = TRUE)
}


