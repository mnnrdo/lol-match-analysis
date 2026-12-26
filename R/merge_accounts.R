library(dplyr)

#' Merge multiple parsed account data frames into a single anonymized analysis dataset
#'
#' Performs chronological sorting, deduplication on raw Riot game IDs, removal of
#' raw identifiers (replaced with sequential anonymous `match_id` values), and
#' feature engineering for play phases (>30-day inactivity breaks), game sessions
#' (<=3-hour gaps), and consecutive win/loss streaks.
#'
#' @param account_dfs List of data frames returned by `parse_matches_json()` (unlimited accounts).
#' @param phase_gap_days Inactivity threshold in days to start a new phase (default: 30).
#' @param phase_strategy How to define chronological periods: `"pauses"` (default, >30-day breaks),
#'   `"auto"` (cascade: real pauses >30d -> calendar four-month blocks -> calendar months -> single period;
#'   never creates artificial equal quartiles), `"splits"`, or `"months"`.
#' @param session_gap_hours Maximum gap in hours between two games in the same session (default: 3).
#' @param tz Timezone for timestamps (default: "Europe/Paris").
#' @return A clean data frame ready for statistical modeling and publishing.
merge_and_enrich_accounts <- function(account_dfs,
                                      phase_gap_days = 30,
                                      phase_strategy = c("pauses", "auto", "splits", "months"),
                                      session_gap_hours = 3,
                                      tz = "Europe/Paris",
                                      private_index = NULL) {
  phase_strategy <- match.arg(phase_strategy)
  if (length(account_dfs) == 0) {
    stop("`account_dfs` must contain at least one account data frame.")
  }

  # Helper: assign calendar blocks (approximation) (S1: Jan-Apr, S2: May-Aug, S3: Sep-Dec)
  to_lol_split <- function(dt_vec) {
    yr <- format(dt_vec, "%Y")
    mo <- as.integer(format(dt_vec, "%m"))
    sp <- ifelse(mo <= 4L, "S1", ifelse(mo <= 8L, "S2", "S3"))
    paste0(yr, " ", sp)
  }

  df_all <- bind_rows(account_dfs) %>%
    mutate(dt = if ("raw_utc" %in% names(.)) as.POSIXct(raw_utc, origin = "1970-01-01", tz = tz) else as.POSIXct(date_heure, tz = tz)) %>%
    arrange(dt, account) %>%
    # Deduplicate on raw Riot game ID + account in case of overlapping exports
    distinct(raw_game_id, account, .keep_all = TRUE) %>%
    mutate(
      # Replace raw Riot game ID with a non-traceable sequential ID
      match_id = sprintf("M%04d", row_number()),
      # Flag clean PvP Summoner's Rift matches (Normal Draft, Ranked Solo/Flex, Swiftplay, excl. remakes)
      is_pvp_sr = (queue_id %in% c(400L, 420L, 440L, 480L)) & !is_remake,
      # Coarse mode grouping for statistical modeling
      mode_clean = dplyr::case_when(
        queue_id %in% c(400L, 420L, 440L) ~ "Classic (Draft/Ranked)",
        queue_id == 480L ~ "Swiftplay",
        queue_id == 450L ~ "ARAM",
        queue_id %in% c(830L, 840L, 850L, 870L, 880L, 890L) ~ "Co-op vs. AI",
        TRUE ~ "Other"
      ),
      # Global chronological gaps across all matches
      gap_days_all = as.numeric(difftime(dt, lag(dt), units = "days")),
      is_return_phase = coalesce(gap_days_all > phase_gap_days, FALSE),
      gap_days_all = ifelse(is.na(gap_days_all), 0, round(gap_days_all, 3))
    )

  if (anyNA(df_all$dt) || anyNA(df_all$win)) stop("Invalid date or outcome.")
  if (is.environment(private_index)) private_index$keys <- select(df_all, account, raw_game_id, match_id)

  # Compute period/phase column using real structural breakpoints (zero artificial quartiles)
  pause_phases <- paste("Phase", cumsum(df_all$is_return_phase) + 1L)
  n_pause_phases <- length(unique(pause_phases))
  split_phases <- to_lol_split(df_all$dt)
  n_split_phases <- length(unique(split_phases))
  month_phases <- format(df_all$dt, "%Y-%m")
  n_month_phases <- length(unique(month_phases))

  if (phase_strategy == "pauses") {
    df_all$phase <- pause_phases
    attr(df_all, "phase_method") <- "pauses"
  } else if (phase_strategy == "splits") {
    df_all$phase <- split_phases
    attr(df_all, "phase_method") <- "splits"
  } else if (phase_strategy == "months") {
    df_all$phase <- month_phases
    attr(df_all, "phase_method") <- "months"
  } else {
    # Auto cascade: real pauses (>30d) -> calendar four-month blocks -> real calendar months -> single period
    if (n_pause_phases >= 2L && n_pause_phases <= 8L) {
      df_all$phase <- pause_phases
      attr(df_all, "phase_method") <- "pauses"
    } else if (n_split_phases >= 2L) {
      df_all$phase <- split_phases
      attr(df_all, "phase_method") <- "splits"
    } else if (n_month_phases >= 2L) {
      df_all$phase <- month_phases
      attr(df_all, "phase_method") <- "months"
    } else {
      df_all$phase <- "Période unique"
      attr(df_all, "phase_method") <- "single"
    }
  }

  # Compute session & streak variables specifically on valid PvP Summoner's Rift sequence
  pvp_idx <- which(df_all$is_pvp_sr)
  n_all <- nrow(df_all)

  gap_hours_pvp       <- rep(NA_real_, n_all)
  session_id          <- rep(NA_integer_, n_all)
  game_in_session     <- rep(NA_integer_, n_all)
  game_in_phase       <- rep(NA_integer_, n_all)
  prev_win            <- rep(NA_integer_, n_all)
  prev_win_2          <- rep(NA_integer_, n_all)
  prev_loss_streak    <- rep(NA_integer_, n_all)
  prev_win_streak     <- rep(NA_integer_, n_all)
  sess_loss_streak    <- rep(NA_integer_, n_all)
  sess_win_streak     <- rep(NA_integer_, n_all)

  if (length(pvp_idx) > 0) {
    sub <- df_all[pvp_idx, ]
    n_p <- nrow(sub)

    gh <- c(NA_real_, as.numeric(difftime(sub$dt[-1], sub$dt[-n_p], units = "hours")))
    new_sess <- c(TRUE, gh[-1] > session_gap_hours)
    s_id <- cumsum(new_sess)

    g_in_s <- integer(n_p)
    g_in_p <- integer(n_p)
    p_w1   <- rep(NA_integer_, n_p)
    p_w2   <- rep(NA_integer_, n_p)
    pl_str <- integer(n_p)
    pw_str <- integer(n_p)
    sl_str <- integer(n_p)
    sw_str <- integer(n_p)

    for (i in seq_len(n_p)) {
      if (i == 1L) {
        g_in_s[i] <- 1L
        g_in_p[i] <- 1L
        pl_str[i] <- 0L
        pw_str[i] <- 0L
        sl_str[i] <- 0L
        sw_str[i] <- 0L
      } else {
        g_in_s[i] <- if (s_id[i] == s_id[i - 1L]) g_in_s[i - 1L] + 1L else 1L
        g_in_p[i] <- if (sub$phase[i] == sub$phase[i - 1L]) g_in_p[i - 1L] + 1L else 1L

        p_w1[i] <- sub$win[i - 1L]
        if (i >= 3L) p_w2[i] <- sub$win[i - 2L]

        # Global consecutive streaks
        if (sub$win[i - 1L] == 0L) {
          pl_str[i] <- pl_str[i - 1L] + 1L
          pw_str[i] <- 0L
        } else {
          pl_str[i] <- 0L
          pw_str[i] <- pw_str[i - 1L] + 1L
        }

        # Same-session consecutive streaks (reset on new session)
        if (s_id[i] == s_id[i - 1L]) {
          if (sub$win[i - 1L] == 0L) {
            sl_str[i] <- sl_str[i - 1L] + 1L
            sw_str[i] <- 0L
          } else {
            sl_str[i] <- 0L
            sw_str[i] <- sw_str[i - 1L] + 1L
          }
        } else {
          sl_str[i] <- 0L
          sw_str[i] <- 0L
        }
      }
    }

    gap_hours_pvp[pvp_idx]    <- round(gh, 2)
    session_id[pvp_idx]       <- s_id
    game_in_session[pvp_idx]  <- g_in_s
    game_in_phase[pvp_idx]    <- g_in_p
    prev_win[pvp_idx]         <- p_w1
    prev_win_2[pvp_idx]       <- p_w2
    prev_loss_streak[pvp_idx] <- pl_str
    prev_win_streak[pvp_idx]  <- pw_str
    sess_loss_streak[pvp_idx] <- sl_str
    sess_win_streak[pvp_idx]  <- sw_str
  }

  df_all %>%
    mutate(
      gap_hours_pvp    = gap_hours_pvp,
      session_id       = session_id,
      game_in_session  = game_in_session,
      game_in_phase    = game_in_phase,
      prev_win         = prev_win,
      prev_win_2       = prev_win_2,
      prev_loss_streak = prev_loss_streak,
      prev_win_streak  = prev_win_streak,
      sess_loss_streak = sess_loss_streak,
      sess_win_streak  = sess_win_streak
    ) %>%
    select(-raw_game_id, -dt, -any_of("raw_utc")) %>%
    relocate(match_id, account, date_heure, phase, is_pvp_sr, queue_id, queue_type, mode_clean)
}
