
#Load libraries
library(jsonlite)
library(dplyr)
library(purrr)
library(tibble)
library(tidyr)
library(ggplot2)

#Read match data
base <- "https://raw.githubusercontent.com/statsbomb/open-data/master/data/"
read_json <- function(path) {
  fromJSON(paste0(base, path), simplifyVector = FALSE)
}
matches <- read_json("matches/43/106.json")
match_table <- map_dfr(matches, function(m) {
  tibble(match_id = m$match_id, date = m$match_date,
         stage = m$competition_stage$name)
})
print(count(match_table, stage))
ids <- match_table |>
  filter(grepl("group", stage, ignore.case = TRUE)) |>
  pull(match_id)
stopifnot(length(ids) > 0)


#Reconstruct player exposure
clock_minutes <- function(s, period, default = NA_real_) {
  if (is.null(s) || length(s) == 0) return(default)
  v <- as.numeric(strsplit(s, ":", fixed = TRUE)[[1]])
  stopifnot(length(v) == 2, all(is.finite(v)))
  t <- v[1] + v[2] / 60
  if (is.null(period)) return(t)
  if (period == 1) return(max(0, min(45, t)))
  if (period == 2) return(max(45, min(90, t)))
  stop("Unexpected period in group-stage lineup")
}

load_exposure <- function(id) {
  teams <- read_json(sprintf("lineups/%s.json", id))
  map_dfr(teams, function(team) {
    map_dfr(team$lineup, function(p) {
      if (length(p$positions) == 0) return(NULL)
      map_dfr(p$positions, function(pos) {
        start <- clock_minutes(pos$from, pos$from_period)
        end <- clock_minutes(pos$to, pos$to_period, default = 90)
        stopifnot(is.finite(start), is.finite(end), end >= start)
        tibble(match_id = id, player_id = as.character(p$player_id),
               player = p$player_name, team = team$team_name,
               position = pos$position, minutes = end - start,
               central = grepl("Center Midfield|Defensive Midfield",
                               pos$position, ignore.case = TRUE))
      })
    })
  })
}

# Download and cache; reruns do not require new requests.
cache <- "scouting_wc2022_exposure.rds"
exposure <- if (file.exists(cache)) readRDS(cache) else {
  x <- map_dfr(ids, load_exposure)
  saveRDS(x, cache)
  x
}

player_match_exposure <- exposure |>
  group_by(match_id, player_id, player, team) |>
  summarise(minutes = sum(minutes),
            central_minutes = sum(minutes[central]),
            .groups = "drop") |>
  filter(minutes > 0)

# Detect duplicated or overlapping intervals before using the data.
stopifnot(all(player_match_exposure$minutes <= 90 + 1e-6))
head(player_match_exposure)
dim(player_match_exposure)

#Extract player actions from event data
distance_to_goal <- function(loc) {
  if (length(loc) < 2) return(NA_real_)
  sqrt((120 - as.numeric(loc[[1]]))^2 +
         (40 - as.numeric(loc[[2]]))^2)
}

is_progressive <- function(start, end) {
  gain <- distance_to_goal(start) - distance_to_goal(end)
  is.finite(gain) && gain >= 10
}

load_actions <- function(id) {
  raw <- read_json(sprintf("events/%s.json", id))
  map_dfr(raw, function(e) {
    type <- e$type$name
    if (is.null(e$player$id)) return(NULL)
    if (!type %in% c("Pass", "Carry", "Interception", "Ball Recovery"))
      return(NULL)
    # Count actions within nominal first- and second-half time only.
    if (!((e$period == 1 && e$minute < 45) ||
          (e$period == 2 && e$minute < 90))) return(NULL)
    # Exclude restart-origin sequences other than counterattacks.
    if (!e$play_pattern$name %in% c("Regular Play", "From Counter"))
      return(NULL)
    
    pass <- type == "Pass"
    complete <- pass && is.null(e$pass$outcome)
    carry <- type == "Carry"
    # Exclude explicitly failed recoveries and unsuccessful interceptions.
    recovery <- type == "Ball Recovery" && !isTRUE(e$ball_recovery$recovery_failure)
    interception <- type == "Interception" &&
      !is.null(e$interception$outcome$name) &&
      e$interception$outcome$name %in% c("Won", "Success", "Success In Play", "Success Out")
    
    tibble(match_id = id, player_id = as.character(e$player$id),
           attempted = as.integer(pass), completed = as.integer(complete),
           progressive_pass = as.integer(complete &&
                                           is_progressive(e$location, e$pass$end_location)),
           progressive_carry = as.integer(carry &&
                                            is_progressive(e$location, e$carry$end_location)),
           regains = as.integer(recovery || interception),
           shot_assist = as.integer(complete && isTRUE(e$pass$shot_assist)))
  })
}
cache <- "scouting_wc2022_actions.rds"
actions <- if (file.exists(cache)) readRDS(cache) else {
  x <- map_dfr(ids, load_actions)
  saveRDS(x, cache)
  x
}
count_names <- c("attempted", "completed", "progressive_pass",
                 "progressive_carry", "regains", "shot_assist")
action_totals <- actions |>
  group_by(match_id, player_id) |>
  summarise(across(all_of(count_names), sum), .groups = "drop")
# A missing action row represents zero selected actions, not zero minutes.
player_match <- player_match_exposure |>
  left_join(action_totals, by = c("match_id", "player_id")) |>
  mutate(across(all_of(count_names), ~ coalesce(.x, 0)))

aggregate_players <- function(data) {
  data |>
    group_by(player_id, player, team) |>
    summarise(matches = n_distinct(match_id), minutes = sum(minutes),
              central_minutes = sum(central_minutes),
              across(all_of(count_names), sum), .groups = "drop") |>
    mutate(central_share = central_minutes / minutes) |>
    filter(minutes >= 135, central_share >= 0.60, attempted >= 20)
}
players <- aggregate_players(player_match)
stopifnot(nrow(players) >= 5, all(players$completed <= players$attempted))
head(players)

#Estimate stabilised player performance rates
rate_columns <- c("progressive_pass", "progressive_carry",
                  "regains", "shot_assist")
fit_rates <- function(data, tau = 90, kappa = 30) {
  stopifnot(tau >= 0, kappa >= 0, nrow(data) > 1)
  pooled <- colSums(data[, rate_columns]) / sum(data$minutes)
  p0 <- sum(data$completed) / sum(data$attempted)
  out <- data
  for (metric in rate_columns) {
    out[[paste0(metric, "_raw90")]] <- 90 * data[[metric]] / data$minutes
    out[[paste0(metric, "_90")]] <- 90 *
      (data[[metric]] + tau * pooled[[metric]]) / (data$minutes + tau)
  }
  out$raw_accuracy <- data$completed / data$attempted
  out$pass_accuracy <- (data$completed + kappa * p0) / (data$attempted + kappa)
  out
}
profiles <- fit_rates(players)
profiles |> select(player, minutes, progressive_pass_raw90,
                   progressive_pass_90, raw_accuracy, pass_accuracy) |>
  print(n = 10)

#Build role specific model
weights <- c(progressive_pass_90 = 0.30,
             pass_accuracy = 0.25,
             progressive_carry_90 = 0.20,
             regains_90 = 0.15,
             shot_assist_90 = 0.10)

percentile01 <- function(x) {
  stopifnot(all(is.finite(x)), length(x) > 1)
  (rank(x, ties.method = "average") - 1) / (length(x) - 1)
}
score_candidates <- function(data, w) {
  stopifnot(all(names(w) %in% names(data)),
            all(is.finite(w)), all(w >= 0), sum(w) > 0)
  w <- w / sum(w)
  P <- sapply(data[, names(w), drop = FALSE], percentile01)
  score <- as.numeric(100 * P %*% w)
  data |>
    mutate(score = score) |>
    arrange(desc(score), player_id) |>
    mutate(rank = row_number())
}
ranking <- score_candidates(profiles, weights)
ranking |> select(rank, player, team, minutes,
                  progressive_pass_90, pass_accuracy, score) |>
  slice_head(n = 15) |>
  print(n = 15)

#Visualise scouting targets
top <- ranking |> slice_head(n = 15)
shortlist_plot <- ggplot(top, aes(x = score, y = reorder(player, score))) +
  geom_col(fill = "#0f766e", width = 0.68) +
  geom_text(aes(label = sprintf("%.1f", score)), hjust = -0.15, size = 3.5) +
  scale_x_continuous(limits = c(0, 110), breaks = seq(0, 100, 20)) +
  labs(title = "Central midfield recruitment shortlist",
       subtitle = "Illustrative role-fit score | 2022 World Cup group stage",
       x = "Weighted percentile score (0–100)", y = NULL,
       caption = "Data: StatsBomb Open Data | RProgrammingBooks.com") +
  theme_minimal(base_size = 13) +
  theme(panel.grid.major.y = element_blank())

# Feature-level percentiles for the top candidates, using the full pool.
heat <- profiles |>
  mutate(across(all_of(names(weights)), ~ 100 * percentile01(.x))) |>
  semi_join(top, by = "player_id") |>
  select(player, all_of(names(weights))) |>
  pivot_longer(-player, names_to = "metric", values_to = "percentile")
heat$player <- factor(heat$player, levels = rev(top$player))
heat_plot <- ggplot(heat, aes(metric, player, fill = percentile)) +
  geom_tile(colour = "white") + geom_text(aes(label = round(percentile)), size = 3) +
  scale_fill_gradient(low = "#f1f5f9", high = "#14b8a6", limits = c(0, 100)) +
  labs(title = "Why each candidate fits the recruitment brief",
       x = NULL, y = NULL, fill = "Percentile") +
  theme_minimal(base_size = 12) +
  theme(axis.text.x = element_text(angle = 30, hjust = 1))

#Change tactical profile and test ranking stability
scenarios <- list(
  baseline = weights,
  possession = setNames(c(.35, .40, .10, .05, .10), names(weights)),
  transition = setNames(c(.25, .10, .40, .10, .15), names(weights)),
  defensive = setNames(c(.20, .20, .10, .40, .10), names(weights))
)
scenario_ranks <- imap_dfr(scenarios, function(w, label) {
  score_candidates(profiles, w) |>
    transmute(player_id, player, scenario = label, rank, score)
})
stability <- scenario_ranks |>
  group_by(player_id, player) |>
  summarise(best_rank = min(rank), worst_rank = max(rank),
            mean_rank = mean(rank), top10_share = mean(rank <= 10),
            .groups = "drop") |>
  arrange(mean_rank)
print(stability, n = 15)

# Compare the impact of alternative shrinkage assumptions.
shrinkage_results <- map_dfr(c(0, 90, 180), function(tau) {
  score_candidates(fit_rates(players, tau = tau), weights) |>
    transmute(player_id, player, tau, rank, score)
})
shrinkage_results |>
  filter(player_id %in% head(ranking$player_id, 10)) |>
  select(player, tau, rank) |>
  pivot_wider(names_from = tau, values_from = rank, names_prefix = "tau_")

#Export results
write.csv(ranking, "football_recruitment_ranking.csv", row.names = FALSE)
write.csv(stability, "football_recruitment_stability.csv", row.names = FALSE)

