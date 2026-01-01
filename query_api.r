# Helper function to query the NHL API:
query_api <- function(link,
                      type = 'json',
                      request_fn = httr2::request,
                      perform_fn = httr2::req_perform,
                      json_fn = httr2::resp_body_json,
                      text_fn = httr2::resp_body_string){
  resp <- request_fn(link) |>
    perform_fn()
  
  if(type == 'json'){
    return(json_fn(resp))
  } else if(type == 'text'){
    return(text_fn(resp))
  }
}

# Helper function to recursively search for a value in a nested list
# Most useful for finding if a team played in a game (i.e. is in the boxscore)
contains_value <- function(x, pattern, ignore.case = TRUE) {
  if (is.atomic(x)) {
    any(grepl(pattern, x, ignore.case = ignore.case, fixed = FALSE))
  } else if (is.list(x)) {
    any(vapply(x, contains_value, logical(1), pattern = pattern, ignore.case = ignore.case))
  } else {
    FALSE
  }
}

get_boxscore <-  function(id){
  base_url <- 'https://api-web.nhle.com'
  url_to_query <- paste0(base_url, '/v1/gamecenter/', id, '/boxscore')
  query_api(url_to_query)
}

get_team_stats <-  function(team, season, game_type=2){
  base_url <- 'https://api-web.nhle.com'
  url_to_query <- paste0(base_url, '/v1/club-stats/', team, '/', season,'/',  game_type)
  query_api(url_to_query)
}

get_games_by_team_and_season <- function(team, season){
  base_url <- 'https://api-web.nhle.com'
  url_to_query <- paste0(base_url, '/v1/club-schedule-season/', team, '/', season)
  query_api(url_to_query)
}

pull_game_result <- function(team, gameid){
  boxscore <- get_boxscore(gameid)
  away_team_score <- boxscore$awayTeam$score
  home_team_score <- boxscore$homeTeam$score
  game_needed_overtime <- !(boxscore$gameOutcome$lastPeriodType == "REG")

  home_abbrev <- toupper(boxscore$homeTeam$abbrev)
  away_abbrev <- toupper(boxscore$awayTeam$abbrev)
  team_abbrev <- toupper(team)

  if (!(team_abbrev %in% c(home_abbrev, away_abbrev))) {
    stop(paste0(team, " did not play in the specified game."))
  }

  if (identical(team_abbrev, home_abbrev)) {
    if (home_team_score > away_team_score) {
      return('W')
    }
    if (game_needed_overtime) {
      return('OTL')
    }
    return('L')
  }

  if (identical(team_abbrev, away_abbrev)) {
    if (away_team_score > home_team_score) {
      return('W')
    }
    if (game_needed_overtime) {
      return('OTL')
    }
    return('L')
  }
}


# F
obtain_player_info_by_season <- function(player_id, season, game_type=2, ...) {
  base_url <- 'https://api-web.nhle.com'
  url_to_query <- paste0(base_url, '/v1/player/', player_id, '/game-log/', season, '/', game_type)
  res <- query_api(url_to_query, ...)
  game_log <- res$gameLog 
  df <- dplyr::bind_rows(game_log) |> dplyr::distinct(gameId, .keep_all = TRUE)
  df
}

obtain_team_info_by_season <- function(team, season, type = 2){
  games <- get_games_by_team_and_season(team, season)$games
  games <- games[vapply(games, function(g) g$gameType == type, logical(1))]

  game_rows <- lapply(games, function(g) {
    boxscore <- get_boxscore(g$id)

    home_abbrev <- boxscore$homeTeam$abbrev
    away_abbrev <- boxscore$awayTeam$abbrev
    game_needed_overtime <- !(boxscore$gameOutcome$lastPeriodType == "REG")

    if (identical(toupper(team), toupper(home_abbrev))) {
      opponent <- away_abbrev
      game_type <- "home"
      team_score <- boxscore$homeTeam$score
      opponent_score <- boxscore$awayTeam$score
    } else if (identical(toupper(team), toupper(away_abbrev))) {
      opponent <- home_abbrev
      game_type <- "away"
      team_score <- boxscore$awayTeam$score
      opponent_score <- boxscore$homeTeam$score
    } else {
      stop(paste0("The ", team, " did not play in game ", g$id, "."))
    }

    result <- if (team_score > opponent_score) {
      "W"
    } else if (team_score < opponent_score && game_needed_overtime) {
      "OTL"
    } else if (team_score < opponent_score) {
      "L"
    } else {
      NA_character_
    }

    data.frame(
      gameID = g$id,
      gameDate = as.Date(g$gameDate),
      opponent = opponent,
      type = game_type,
      team_score = team_score,
      opponent_score = opponent_score,
      result = result,
      stringsAsFactors = FALSE
    )
  })

  dplyr::bind_rows(game_rows)
}

obtain_skater_stats <- function(team, season, game_type = 2){
  stats <- get_team_stats(team, season, game_type)
  skaters <- if (!is.null(stats$skaters)) stats$skaters else list()
  df <- dplyr::bind_rows(skaters)
  df <- dplyr::filter(df, !is.na(positionCode))
  df <- dplyr::distinct(df, playerId, .keep_all = TRUE)
  df <- dplyr::arrange(df, dplyr::desc(points))
  df
}

obtain_goalie_stats <- function(team, season, game_type = 2){
  stats <- get_team_stats(team, season, game_type)
  goalies <- if (!is.null(stats$goalies)) stats$goalies else list()
  df <- dplyr::bind_rows(goalies)
  df <- dplyr::distinct(df, playerId, .keep_all = TRUE)
  df <- dplyr::arrange(df, dplyr::desc(gamesPlayed), dplyr::desc(savePct))
  df
}