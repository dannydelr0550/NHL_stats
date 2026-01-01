# Tests exercising the control flow inside query_api.R functions
query_api_env <- new.env(parent = globalenv())
source('query_api.r', local = query_api_env)
getwd()
query_api <- query_api_env$query_api
get_boxscore <- query_api_env$get_boxscore
get_games_by_team <- query_api_env$get_games_by_team
obtain_player_info_by_season <- query_api_env$obtain_player_info_by_season
obtain_team_info_by_season <- query_api_env$obtain_team_info_by_season
pull_game_result <- query_api_env$pull_game_result

# Verify the JSON branch of query_api()
testthat::test_that('query_api returns parsed JSON when requested', {
  fake_resp <- list(tag = 'resp')
  request_stub <- function(link) {
    testthat::expect_equal(link, 'https://example.com/json')
    list(link = link)
  }
  perform_stub <- function(req) {
    testthat::expect_equal(req$link, 'https://example.com/json')
    fake_resp
  }
  json_stub <- function(resp) {
    testthat::expect_identical(resp, fake_resp)
    list(parsed = TRUE)
  }
  text_stub <- function(resp) stop('text branch should not run')
  result <- query_api(
    'https://example.com/json',
    type = 'json',
    request_fn = request_stub,
    perform_fn = perform_stub,
    json_fn = json_stub,
    text_fn = text_stub
  )
  testthat::expect_equal(result, list(parsed = TRUE))
})

# Verify the text branch of query_api()
testthat::test_that('query_api returns raw text when requested', {
  fake_resp <- list(tag = 'resp')
  request_stub <- function(link) {
    testthat::expect_equal(link, 'https://example.com/text')
    list(link = link)
  }
  perform_stub <- function(req) {
    testthat::expect_equal(req$link, 'https://example.com/text')
    fake_resp
  }
  json_stub <- function(resp) stop('json branch should not run')
  text_stub <- function(resp) {
    testthat::expect_identical(resp, fake_resp)
    'plain-response-body'
  }
  result <- query_api(
    'https://example.com/text',
    type = 'text',
    request_fn = request_stub,
    perform_fn = perform_stub,
    json_fn = json_stub,
    text_fn = text_stub
  )
  testthat::expect_identical(result, 'plain-response-body')
})

# Tests (for now, they actually call the API)

# Get boxscore data for a known game ID
# First preseason game of 2023-2024 season: Oct 3, 2023, TOR (L) vs OTT (W)
testthat::test_that('get_boxscore fetches boxscore data', {
  boxscore <- get_boxscore('2023010007')
  testthat::expect_true(is.list(boxscore))
  testthat::expect_true(!is.null(boxscore$homeTeam))
  testthat::expect_true(!is.null(boxscore$awayTeam))
})

# Test pull_game_result function
# This arose from a weird case where "TOR" mapped to both "SENATORS" and " TOR"
testthat::test_that('pull_game_result errors if team did not play in game', {
    testthat::expect_error(
    pull_game_result('MTL', '2023010007'),
  "did not play in the specified game.")
}
)

testthat::test_that('pull_game_result returns correct result for winning team', {
    testthat::expect_equal(
    pull_game_result('OTT', '2023010007'),
        'W')
}
)

testthat::test_that('pull_game_result returns correct result for losing team', {
    testthat::expect_equal(
    pull_game_result('TOR', '2023010007'),
        'L')
}
)

testthat::test_that('pull_game_result returns correct result irrespective of ID used', {
    testthat::expect_equal(
    pull_game_result('OTT', '2023010007'),
    pull_game_result('Ott', '2023010007'))
}
)

testthat::test_that('obtain_team_info_by_season returns expected columns and values', {
  df <- obtain_team_info_by_season('WSH', '20232024', type = 2)
  expected_cols <- c('gameID', 'gameDate', 'opponent', 'type', 'team_score', 'opponent_score', 'result')
  testthat::expect_s3_class(df, 'data.frame')
  testthat::expect_true(all(expected_cols %in% names(df)))
  testthat::expect_true(nrow(df) > 0)
  testthat::expect_true(all(df$type %in% c('home', 'away')))
  testthat::expect_true(all(df$result %in% c('W', 'L', 'OTL', NA)))
})