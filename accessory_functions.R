pull_player_id <- function(name, players_df = NULL){
  
  if (is.null(players_df)) {
    if (exists("all_players_df", envir = .GlobalEnv, inherits = TRUE)) {
      players_df <- get("all_players_df", envir = .GlobalEnv, inherits = TRUE)
    } else {
      stop("No players_df detected. You probably forgot to load all_players_df.")
    }
  }

  hits <- players_df$playerId[players_df$name == name]
  
  if (length(hits) == 0) return(NA_integer_)
  if (length(hits) > 1) stop("Multiple matches for name: ", name)
  
  hits[[1]]
}

summarize_record <- function(results) {
  n_w <- sum(results == "W", na.rm = TRUE)
  n_l <- sum(results == "L", na.rm = TRUE)
  n_otl <- sum(results == "OTL", na.rm = TRUE)
  n_games <- length(results)
  record <- paste0(n_w, "-", n_l, "-", n_otl)
  points <- n_w * 2 + n_otl
  points_pct <- if (n_games > 0) points / (n_games * 2) else NA_real_
  list(
    record = record,
    points = points,
    points_pct = points_pct
  )
}