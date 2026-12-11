# Landing-spot grade: how much opportunity a team offers a rookie at a position.
# Built as of a given draft so it can be tested on past classes.

z <- function(x) {
  s <- sd(x, na.rm = TRUE)
  if (is.na(s) || s == 0) return(rep(0, length(x)))
  coalesce((x - mean(x, na.rm = TRUE)) / s, 0)
}

# Weights: competition (subtracted), supporting cast, scheme. Set by judgment.
LANDING_WEIGHTS <- list(QB = c(0.70, 0.15, 0.15), RB = c(0.65, 0.10, 0.25),
                        WR = c(0.65, 0.20, 0.15), TE = c(0.65, 0.20, 0.15))

build_landing <- function(draft_year, stats, picks, contracts, teams) {
  team_stats <- stats %>%
    filter(season_type == "REG", season >= draft_year - 2, season < draft_year) %>%
    mutate(team = nflreadr::clean_team_abbrs(team),
           pos = ifelse(position == "FB", "RB", position)) %>%
    group_by(team) %>%
    summarise(
      pass_rate = sum(attempts) / (sum(attempts) + sum(carries)),
      qb_value = sum(passing_yards) + 20 * sum(passing_tds) - 45 * sum(passing_interceptions),
      catch_yds = sum(receiving_yards),
      share_RB = sum(targets[pos == "RB"], na.rm = TRUE) / sum(targets),
      share_WR = sum(targets[pos == "WR"], na.rm = TRUE) / sum(targets),
      share_TE = sum(targets[pos == "TE"], na.rm = TRUE) / sum(targets), .groups = "drop")

  capital <- picks %>%
    filter(season >= draft_year - 3, season < draft_year, position %in% SKILL_POS) %>%
    mutate(team = nflreadr::clean_team_abbrs(team)) %>%
    group_by(team, position) %>%
    summarise(capital = sum(1 / sqrt(pick)), .groups = "drop")

  # Contracts signed before this draft and still running.
  salary <- contracts %>%
    filter(year_signed > 0, year_signed < draft_year, year_signed + years > draft_year,
           position %in% SKILL_POS) %>%
    inner_join(select(teams, team_nick, abbr = team_abbr), by = c("team" = "team_nick")) %>%
    group_by(team = nflreadr::clean_team_abbrs(abbr), position) %>%
    summarise(salary = max(apy_cap_pct, na.rm = TRUE), .groups = "drop")

  expand_grid(team = team_stats$team, position = SKILL_POS) %>%
    left_join(team_stats, by = "team") %>%
    left_join(capital, by = c("team", "position")) %>%
    left_join(salary, by = c("team", "position")) %>%
    mutate(across(c(capital, salary), ~ coalesce(.x, 0))) %>%
    group_by(position) %>%
    mutate(
      competition = z(capital) + 0.25 * z(salary),
      support = if (first(position) == "QB") z(catch_yds) else z(qb_value),
      scheme = switch(first(position), QB = z(pass_rate), RB = z(1 - pass_rate) + z(share_RB),
                      WR = z(pass_rate) + z(share_WR), TE = z(pass_rate) + z(share_TE)),
      w = LANDING_WEIGHTS[first(position)],
      multiplier = 1 + 0.25 * tanh(w[[1]][2] * support + w[[1]][3] * scheme -
                                     w[[1]][1] * competition)) %>%
    ungroup() %>%
    transmute(draft_year = draft_year, team, position, multiplier)
}

load_landing_inputs <- function(seasons) {
  list(stats = as_tibble(nflreadr::load_player_stats(seasons)),
       picks = as_tibble(nflreadr::load_draft_picks()),
       contracts = as_tibble(nflreadr::load_contracts()) %>%
         select(team, position, year_signed, years, apy_cap_pct),
       teams = as_tibble(nflreadr::load_teams()))
}
