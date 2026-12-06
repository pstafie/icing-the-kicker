# =============================================================================
# 01_build_data.R
# Build the field-goal analysis dataset for "Does icing the kicker work?"
# BIOSTAT 681 final project
#
# Input : nflverse play-by-play, seasons 2010-2025
#         (nflreadr::load_pbp(), or the .rds release files on GitHub)
# Output: data/fg_analysis.rds  (one row per field-goal attempt)
# =============================================================================

suppressPackageStartupMessages({
  library(data.table)
})

SEASONS  <- 2010:2025
RAW_DIR  <- Sys.getenv("PBP_DIR", "data/raw")   # where raw .rds files are kept
OUT_FILE <- "data/fg_analysis.rds"

# ---- 1. Load play-by-play ---------------------------------------------------
# On your own computer, nflreadr::load_pbp(SEASONS) does the download.
# Otherwise the official release files are downloaded once into RAW_DIR.
cols <- c("game_id", "play_id", "season", "season_type", "week", "posteam", "defteam",
          "home_team", "posteam_type", "play_type", "desc", "timeout", "timeout_team",
          "field_goal_attempt", "field_goal_result", "kick_distance",
          "kicker_player_id", "kicker_player_name",
          "qtr", "half_seconds_remaining", "game_seconds_remaining",
          "score_differential", "defteam_timeouts_remaining",
          "posteam_timeouts_remaining", "incomplete_pass", "out_of_bounds",
          "penalty", "qb_spike", "roof", "surface", "temp", "wind",
          "spread_line", "home_coach", "away_coach", "stadium")

load_season <- function(y) {
  f <- file.path(RAW_DIR, sprintf("play_by_play_%d.rds", y))
  if (!file.exists(f)) {
    dir.create(RAW_DIR, showWarnings = FALSE, recursive = TRUE)
    url <- sprintf("https://github.com/nflverse/nflverse-data/releases/download/pbp/play_by_play_%d.rds", y)
    download.file(url, f, mode = "wb", quiet = TRUE)
  }
  d <- as.data.table(readRDS(f))
  d[, intersect(cols, names(d)), with = FALSE]
}

if (requireNamespace("nflreadr", quietly = TRUE) && Sys.getenv("PBP_DIR") == "") {
  pbp <- as.data.table(nflreadr::load_pbp(SEASONS))[, ..cols]
} else {
  pbp <- rbindlist(lapply(SEASONS, load_season), fill = TRUE)
}
setorder(pbp, game_id, play_id)

# ---- 2. Link each field goal to what happened just before it ----------------
# "Real" rows are plays with a play type, excluding timeout rows.
# A timeout row sits between real play k and real play k+1, so within a game
# grp = cumulative number of real rows: a timeout after play k has grp = k,
# and the next real play (e.g. the field goal) has grp = k + 1.
pbp[, is_to   := !is.na(timeout) & timeout == 1 & !is.na(timeout_team)]
pbp[, is_real := !is_to & !is.na(play_type)]
pbp[, is_2min := !is_real & grepl("Two-Minute Warning", desc, fixed = TRUE)]
pbp[, grp := cumsum(is_real), by = game_id]

# Timeouts and two-minute warnings in the gap before each real play
gap <- pbp[is_to | is_2min, .(
  to_teams   = list(unique(timeout_team[is_to])),
  to_clock   = suppressWarnings(min(half_seconds_remaining[is_to], na.rm = TRUE)),
  two_min    = any(is_2min)
), by = .(game_id, grp)]
gap[, grp := grp + 1L]   # attach to the NEXT real play

# The real play immediately before (to judge whether the clock was stopped)
prev <- pbp[is_real == TRUE, .(game_id, grp = grp + 1L,
                               prev_incomplete = incomplete_pass %in% 1 | qb_spike %in% 1,
                               # out of bounds only stops the clock late in a half
                               # (last 2 min of the 2nd quarter / last 5 min of the 4th / OT)
                               prev_oob        = out_of_bounds %in% 1 &
                                 ((qtr == 2 & half_seconds_remaining <= 120) |
                                  (qtr == 4 & half_seconds_remaining <= 300) | qtr == 5),
                               prev_penalty    = penalty %in% 1 | play_type == "no_play",
                               prev_clock      = half_seconds_remaining)]

fg <- pbp[is_real == TRUE & play_type == "field_goal" & field_goal_attempt %in% 1]
fg <- merge(fg, gap,  by = c("game_id", "grp"), all.x = TRUE)
fg <- merge(fg, prev, by = c("game_id", "grp"), all.x = TRUE)

has_team <- function(lst, team) mapply(function(l, t) !is.null(l) && t %in% l, lst, team)
fg[, iced_any   := as.integer(has_team(to_teams, defteam))]   # defensive timeout right before
fg[, off_to     := has_team(to_teams, posteam)]
fg[is.na(two_min), two_min := FALSE]

# ---- 3. Variables -----------------------------------------------------------
fg[, made := as.integer(field_goal_result == "made")]

# Timeouts the defense had BEFORE the kick (the recorded value is after any
# icing timeout, i.e. a post-treatment variable).
fg[, def_to_before := defteam_timeouts_remaining + iced_any]

# "Clock-free" situation: a defensive timeout cannot help the defense with the
# clock, so any timeout here is icing (consistency). Defined for ALL kicks.
fg[, clock_stopped := prev_incomplete %in% TRUE | prev_oob %in% TRUE |
                      prev_penalty %in% TRUE | off_to | two_min]
fg[, def_leading   := score_differential < 0]          # differential is kicking team minus defense
fg[, no_time_left  := half_seconds_remaining <= 5]
fg[, clock_free    := clock_stopped | def_leading | no_time_left]

# Game situation
fg[, late_half  := as.integer(half_seconds_remaining <= 120)]
fg[, log_secs   := log1p(half_seconds_remaining)]
fg[, second_half := as.integer(qtr >= 3)]
fg[, overtime   := as.integer(qtr == 5)]
fg[, margin     := score_differential]
fg[, close_game := as.integer(abs(score_differential) <= 8)]
fg[, tie_or_trail3 := as.integer(score_differential %between% c(-3, 0))]  # kick ties or wins
fg[, home       := as.integer(posteam_type == "home")]
fg[, playoff    := as.integer(season_type == "POST")]

# Venue and weather (no weather indoors)
fg[, roof4  := fifelse(roof %in% c("dome", "closed"), "indoor",
               fifelse(roof %in% c("open"), "open", "outdoors"))]
fg[, indoor := as.integer(roof4 == "indoor")]
fg[, surface_miss := as.integer(is.na(surface) | surface == "")]   # coded as not grass below
fg[, grass  := as.integer(grepl("grass", tolower(surface)))]
fg[, temp_c := fifelse(indoor == 1 | is.na(temp), NA_real_, temp)]
fg[, wind_c := fifelse(indoor == 1 | is.na(wind), 0, wind)]
fg[, temp_miss := as.integer(indoor == 0 & is.na(temp))]
fg[, temp_c := fifelse(is.na(temp_c), 70, temp_c)]     # indoor / missing set to 70F (+ indicators)
fg[, mile_high := as.integer(grepl("Mile High|Broncos Stadium|Empower|Sports Authority", stadium))]

# ---- 4. Kicker skill from EARLIER kicks only --------------------------------
# League distance curve (pooled), then each kicker's cumulative
# makes-above-expected on prior attempts, shrunk toward 0 with 20 pseudo-kicks.
dist_fit <- glm(made ~ poly(kick_distance, 3), family = binomial, data = fg)
fg[, exp_make := predict(dist_fit, newdata = fg, type = "response")]
setorder(fg, kicker_player_id, game_id, play_id)
fg[, `:=`(
  prior_att = seq_len(.N) - 1L,
  prior_mae = cumsum(made - exp_make) - (made - exp_make)
), by = kicker_player_id]
fg[, kicker_skill := prior_mae / (prior_att + 20)]       # shrunken makes-above-expected per kick
fg[, log_prior_att := log1p(prior_att)]

# Missed an earlier kick in this game (field goal attempts only)
setorder(fg, game_id, play_id)
fg[, missed_earlier := as.integer((cumsum(1 - made) - (1 - made)) > 0), by = .(game_id, kicker_player_id)]

# ---- 5. Analysis populations and treatment ----------------------------------
fg[, can_ice := def_to_before >= 1 & !is.na(def_to_before)]

# Main: defense has a timeout AND a timeout has no clock value.
fg[, pop_main := can_ice & clock_free]
fg[, iced := iced_any]

keep <- c("game_id", "play_id", "season", "week", "posteam", "defteam", "kicker_player_id",
          "kicker_player_name", "home_coach", "away_coach", "iced", "made", "field_goal_result",
          "kick_distance", "qtr", "half_seconds_remaining", "log_secs", "late_half", "second_half",
          "overtime", "margin", "close_game", "tie_or_trail3", "home", "playoff", "roof4", "indoor", "grass",
          "temp_c", "temp_miss", "wind_c", "surface_miss", "mile_high", "spread_line", "kicker_skill", "prior_att",
          "log_prior_att", "missed_earlier", "def_to_before", "can_ice", "clock_stopped",
          "def_leading", "no_time_left", "clock_free", "pop_main", "off_to", "prev_clock", "to_clock")
out <- fg[, ..keep]
dir.create(dirname(OUT_FILE), showWarnings = FALSE, recursive = TRUE)
saveRDS(out, OUT_FILE)

cat("Field-goal attempts:", nrow(out), "\n")
cat("Iced (any defensive timeout right before):", sum(out$iced), "\n")
cat("Defense had a timeout before the kick:", sum(out$can_ice), "\n")
cat("Main population (timeout available, clock-free):", sum(out$pop_main),
    " of which iced:", sum(out$iced[out$pop_main]), "\n")
m <- out[pop_main == TRUE]
cat("Missing data in main sample (report Appendix A): indoor kicks (no weather recorded):", sum(m$indoor),
    "| outdoor kicks missing temperature/wind:", sum(m$temp_miss),
    "| kicks missing surface:", sum(m$surface_miss), "\n")
