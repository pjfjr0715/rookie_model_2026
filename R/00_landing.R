# =============================================================================
# 00_landing.R  --  Build the landing-spot multiplier table.
# =============================================================================
# Opportunity for a rookie to produce =
#     supporting cast (other positions)        [+]
#   + scheme fit (pass/run + position targets) [+]
#   - invested capital at the SAME position    [-]   (a franchise incumbent
#                                                      blocks the rookie)
#
# Each component is z-scored across the 32 teams, blended with position-specific
# weights, and squashed to a 0.75-1.25 multiplier. Writes the wide CSV the
# prediction pipeline reads (team, QB_mult, RB_mult, WR_mult, TE_mult, + grades).
#
# Example the design must get right: a QB drafted to a team that spent recent
# high draft capital on a QB (Maye/Daniels/Williams) should get a LOW multiplier.
# =============================================================================

suppressPackageStartupMessages({
  library(nflreadr); library(dplyr); library(tidyr)
  library(stringr); library(purrr); library(readr)
})

# Defensive fallbacks so this works standalone from the repo root too.
if (!exists("OUT_DIR"))      OUT_DIR      <- file.path(getwd(), "outputs")
if (!exists("PREDICT_YEAR")) PREDICT_YEAR <- 2026
if (!exists("CONTEXT_SEASONS"))
  CONTEXT_SEASONS <- (PREDICT_YEAR - 2):(PREDICT_YEAR - 1)   # last 2 completed NFL seasons

# z-score that is safe when a column is constant/empty
.zs <- function(x) {
  s <- stats::sd(x, na.rm = TRUE)
  if (is.na(s) || s == 0) return(rep(0, length(x)))
  (x - mean(x, na.rm = TRUE)) / s
}

build_landing_grades <- function(context_seasons = CONTEXT_SEASONS,
                                  predict_year    = PREDICT_YEAR,
                                  out_path = file.path(OUT_DIR, "all_landing_grades_2026.csv")) {

  ps    <- nflreadr::load_player_stats(seasons = context_seasons)
  draft <- nflreadr::load_draft_picks()

  team_col <- intersect(c("team", "recent_team"), names(ps))[1]
  ps <- ps %>% rename(team = !!team_col) %>% filter(!is.na(team), team != "")

  # make sure the stat columns exist (schema varies across nflreadr versions)
  ensure <- function(df, cols) { for (c in cols) if (!c %in% names(df)) df[[c]] <- 0; df }
  ps <- ensure(ps, c("attempts","carries","targets","receiving_yards",
                     "rushing_yards","passing_yards","passing_tds","interceptions"))

  # --- team scheme + QB production -------------------------------------------
  tm <- ps %>% group_by(team) %>% summarise(
    pass_att = sum(attempts, na.rm = TRUE),
    rush_att = sum(carries,  na.rm = TRUE),
    pass_yds = sum(passing_yards, na.rm = TRUE),
    pass_td  = sum(passing_tds,   na.rm = TRUE),
    pass_int = sum(interceptions, na.rm = TRUE),
    tgt_tot  = sum(targets, na.rm = TRUE),
    .groups  = "drop"
  ) %>% mutate(
    pass_rate  = pass_att / pmax(pass_att + rush_att, 1),
    qb_quality = pass_yds + 20 * pass_td - 45 * pass_int   # crude adjusted passing value
  )

  # --- by-position receiving / rushing (supporting cast + target shares) -----
  pos_tab <- ps %>%
    mutate(pos = case_when(position == "WR" ~ "WR", position == "TE" ~ "TE",
                           position %in% c("RB","FB") ~ "RB", TRUE ~ "OTH")) %>%
    group_by(team, pos) %>%
    summarise(rec_yds = sum(receiving_yards, na.rm = TRUE),
              rush_yds = sum(rushing_yards, na.rm = TRUE),
              tgts = sum(targets, na.rm = TRUE), .groups = "drop") %>%
    pivot_wider(names_from = pos, values_from = c(rec_yds, rush_yds, tgts),
                values_fill = 0)
  pos_tab <- ensure(pos_tab, c("rec_yds_WR","rec_yds_TE","rec_yds_RB",
                               "rush_yds_RB","tgts_WR","tgts_TE","tgts_RB"))

  ctx <- tm %>% left_join(pos_tab, by = "team") %>% mutate(
    wr_tgt_share  = tgts_WR / pmax(tgt_tot, 1),
    te_tgt_share  = tgts_TE / pmax(tgt_tot, 1),
    rb_tgt_share  = tgts_RB / pmax(tgt_tot, 1),
    passcatch_yds = rec_yds_WR + rec_yds_TE + rec_yds_RB
  )

  # --- same-position invested capital (the competition the rookie faces) -----
  dval <- function(pick) 1 / sqrt(pmax(pick, 1))   # early picks worth far more
  recent_draft <- draft %>%
    filter(season >= predict_year - 3, season < predict_year,   # exclude the rookie's own class
           position %in% c("QB","RB","WR","TE")) %>%
    mutate(team = nflreadr::clean_team_abbrs(team), v = dval(pick)) %>%
    group_by(team, position) %>% summarise(dc = sum(v), .groups = "drop") %>%
    pivot_wider(names_from = position, values_from = dc, values_fill = 0,
                names_glue = "draftcap_{position}")
  recent_draft <- ensure(recent_draft,
    c("draftcap_QB","draftcap_RB","draftcap_WR","draftcap_TE"))

  # optional: veteran contract capital (max cap % at each position). The
  # contracts table labels teams by nickname/full name, so map to standard
  # abbreviations via load_teams() before joining.
  cap <- tryCatch({
    ct    <- nflreadr::load_contracts()
    teams <- nflreadr::load_teams()
    stopifnot(all(c("team","position","apy_cap_pct") %in% names(ct)))
    lab2abbr <- dplyr::bind_rows(
      dplyr::transmute(teams, .lab = team_nick, team = team_abbr),
      dplyr::transmute(teams, .lab = team_name, team = team_abbr),
      dplyr::transmute(teams, .lab = team_abbr, team = team_abbr)
    ) %>% dplyr::distinct(.lab, .keep_all = TRUE)
    ct %>%
      dplyr::mutate(.lab = as.character(team)) %>%
      dplyr::select(-team) %>%
      dplyr::inner_join(lab2abbr, by = ".lab") %>%
      dplyr::filter(position %in% c("QB","RB","WR","TE"), !is.na(apy_cap_pct)) %>%
      dplyr::group_by(team, position) %>%
      dplyr::summarise(cp = max(apy_cap_pct, na.rm = TRUE), .groups = "drop") %>%
      tidyr::pivot_wider(names_from = position, values_from = cp, values_fill = 0,
                         names_glue = "cap_{position}")
  }, error = function(e) NULL)

  ctx <- ctx %>% mutate(team = nflreadr::clean_team_abbrs(team)) %>%
    left_join(recent_draft, by = "team")
  if (!is.null(cap)) ctx <- ctx %>% left_join(cap, by = "team")
  ctx <- ensure(ctx, c("cap_QB","cap_RB","cap_WR","cap_TE"))

  # --- z-scored components ---------------------------------------------------
  ctx <- ctx %>% mutate(
    comp_QB = .zs(draftcap_QB) + 0.25 * .zs(cap_QB),  # competition: DRAFT CAPITAL dominant
    comp_RB = .zs(draftcap_RB) + 0.25 * .zs(cap_RB),
    comp_WR = .zs(draftcap_WR) + 0.25 * .zs(cap_WR),
    comp_TE = .zs(draftcap_TE) + 0.25 * .zs(cap_TE),
    supp_QB = .zs(passcatch_yds),               # weapons around the QB
    supp_RB = .zs(qb_quality),                  # passing threat -> lighter boxes
    supp_WR = .zs(qb_quality),                  # QB quality
    supp_TE = .zs(qb_quality),
    scheme_QB = .zs(pass_rate),                 # pass-heavy helps QB
    scheme_WR = .zs(pass_rate) + .zs(wr_tgt_share),
    scheme_TE = .zs(pass_rate) + .zs(te_tgt_share),
    scheme_RB = .zs(1 - pass_rate) + .zs(rb_tgt_share)
  )

  # weights per position: c(competition, support, scheme); competition subtracts
  # and is intentionally the dominant term -- same-position capital is the
  # strongest signal of how blocked a rookie's opportunity is.
  W <- list(QB = c(0.70, 0.15, 0.15), RB = c(0.65, 0.10, 0.25),
            WR = c(0.65, 0.20, 0.15), TE = c(0.65, 0.20, 0.15))
  mult <- function(comp, supp, scheme, w)
    1 + 0.25 * tanh(w[2]*supp + w[3]*scheme - w[1]*comp)

  ctx <- ctx %>% mutate(
    QB_mult = round(mult(comp_QB, supp_QB, scheme_QB, W$QB), 3),
    RB_mult = round(mult(comp_RB, supp_RB, scheme_RB, W$RB), 3),
    WR_mult = round(mult(comp_WR, supp_WR, scheme_WR, W$WR), 3),
    TE_mult = round(mult(comp_TE, supp_TE, scheme_TE, W$TE), 3)
  )

  # multiplier -> 60-100 grade -> letter
  g  <- function(m) round(60 + (m - 0.75) / 0.5 * 40, 0)   # 0.75->60, 1.0->80, 1.25->100
  lt <- function(grade) as.character(cut(grade,
          breaks = c(-Inf,60,67,70,77,80,87,90,97,Inf),
          labels = c("F","D","D+","C","C+","B","B+","A-","A"), right = FALSE))

  out <- ctx %>% transmute(
    team,
    QB_grade = g(QB_mult), QB_letter = lt(g(QB_mult)), QB_mult,
    RB_grade = g(RB_mult), RB_letter = lt(g(RB_mult)), RB_mult,
    WR_grade = g(WR_mult), WR_letter = lt(g(WR_mult)), WR_mult,
    TE_grade = g(TE_mult), TE_letter = lt(g(TE_mult)), TE_mult
  ) %>%
    mutate(avg_grade  = round((QB_grade + RB_grade + WR_grade + TE_grade) / 4, 0),
           avg_letter = lt(avg_grade)) %>%
    arrange(desc(avg_grade))

  readr::write_csv(out, out_path)
  message("Wrote ", out_path, " (", nrow(out), " teams)")
  out
}