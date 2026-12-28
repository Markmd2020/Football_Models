###### Monte Carlo Simulation League Table#####

###Load Libraries###
library(dplyr)
library(tidyr)
library(tibble)
library(ggplot2)
library(scales)

###Load data###
url <- "https://www.football-data.co.uk/mmz4281/2223/E0.csv"
raw <- read.csv(url, stringsAsFactors = FALSE)
stopifnot(all(c("Date", "HomeTeam", "AwayTeam", "FTHG", "FTAG") %in% names(raw)))

matches <- raw |>
  transmute(date = as.Date(Date, format = "%d/%m/%Y"),
            home = HomeTeam, away = AwayTeam,
            hg = as.integer(FTHG), ag = as.integer(FTAG)) |>
  arrange(date, home, away)

teams <- sort(unique(c(matches$home, matches$away)))
stopifnot(nrow(matches) == 380, length(teams) == 20,
          !anyNA(matches), all(matches$hg >= 0), all(matches$ag >= 0),
          all(matches$home != matches$away),
          !anyDuplicated(matches[c("home", "away")]))
head(matches)

#Select historical cutoff
cutoff <- as.Date("2023-01-15")
played <- matches |> filter(date <= cutoff)
held_out <- matches |> filter(date > cutoff)

# Generate every directed fixture from the known 20-team roster.
schedule <- expand_grid(home = teams, away = teams) |>
  filter(home != away)
remaining <- anti_join(schedule, played, by = c("home", "away"))

stopifnot(nrow(schedule) == 380, nrow(played) + nrow(remaining) == 380,
          nrow(played) > 0, nrow(remaining) > 0,
          setequal(teams, unique(played$home)),
          setequal(teams, unique(played$away)))
cat("Completed matches:", nrow(played), "
")
cat("Remaining matches:", nrow(remaining), "
")

#Estimate Offensive and Defensive Team Strengths
long <- bind_rows(
  played |> transmute(date, goals = hg, attack = home, defense = away, home_adv = 1),
  played |> transmute(date, goals = ag, attack = away, defense = home, home_adv = 0)
) |>
  mutate(attack = factor(attack, levels = teams),
         defense = factor(defense, levels = teams))

fit <- glm(goals ~ home_adv + attack + defense,
           family = poisson(link = "log"), data = long)
stopifnot(fit$converged, all(is.finite(coef(fit))))
summary(fit)
exp(coef(fit)["home_adv"])

# Convert a schedule into expected goals for both opponents.
predict_rates <- function(fixtures, model = fit) {
  h <- data.frame(attack = factor(fixtures$home, levels = teams),
                  defense = factor(fixtures$away, levels = teams), home_adv = 1)
  a <- data.frame(attack = factor(fixtures$away, levels = teams),
                  defense = factor(fixtures$home, levels = teams), home_adv = 0)
  out <- fixtures |> mutate(lambda_home = as.numeric(predict(model, h, type = "response")),
                            lambda_away = as.numeric(predict(model, a, type = "response")))
  stopifnot(all(is.finite(out$lambda_home)), all(is.finite(out$lambda_away)),
            all(out$lambda_home > 0), all(out$lambda_away > 0))
  out
}
future <- predict_rates(remaining)
head(future)

#Convert scores into league standings
points_home <- function(h, a) 3 * (h > a) + (h == a)
points_away <- function(h, a) 3 * (a > h) + (h == a)

# Rows correspond to fixtures; columns correspond to teams.
incidence <- function(fixtures, teams) {
  H <- outer(fixtures$home, teams, FUN = "==") * 1
  A <- outer(fixtures$away, teams, FUN = "==") * 1
  stopifnot(all(rowSums(H) == 1), all(rowSums(A) == 1))
  list(H = H, A = A)
}

observed_totals <- function(played, teams) {
  if (nrow(played) == 0) {
    return(list(points = rep(0, length(teams)), gf = rep(0, length(teams)),
                ga = rep(0, length(teams)), played = rep(0, length(teams))))
  }
  M <- incidence(played, teams)
  list(points = drop(crossprod(M$H, points_home(played$hg, played$ag)) +
                       crossprod(M$A, points_away(played$hg, played$ag))),
       gf = drop(crossprod(M$H, played$hg) + crossprod(M$A, played$ag)),
       ga = drop(crossprod(M$H, played$ag) + crossprod(M$A, played$hg)),
       played = colSums(M$H + M$A))
}

base <- observed_totals(played, teams)
current_table <- tibble(team = teams, played = base$played, points = base$points,
                        gf = base$gf, ga = base$ga, gd = gf - ga) |>
  arrange(desc(points), desc(gd), desc(gf), team)
current_table

#Simulate 10000 seasons
simulate_league <- function(fixtures, base, teams, n_sim = 10000L) {
  stopifnot(nrow(fixtures) > 0, n_sim >= 1)
  n <- nrow(fixtures)
  M <- incidence(fixtures, teams)
  stopifnot(all(base$played + colSums(M$H + M$A) == 38))
  
  # Each column is one possible collection of remaining match results.
  hg <- matrix(rpois(n * n_sim, lambda = rep(fixtures$lambda_home, n_sim)),
               nrow = n, ncol = n_sim)
  ag <- matrix(rpois(n * n_sim, lambda = rep(fixtures$lambda_away, n_sim)),
               nrow = n, ncol = n_sim)
  
  pts <- crossprod(M$H, points_home(hg, ag)) +
    crossprod(M$A, points_away(hg, ag))
  gf <- crossprod(M$H, hg) + crossprod(M$A, ag)
  ga <- crossprod(M$H, ag) + crossprod(M$A, hg)
  pts <- sweep(pts, 1, base$points, "+")
  gf <- sweep(gf, 1, base$gf, "+")
  ga <- sweep(ga, 1, base$ga, "+")
  gd <- gf - ga
  
  # Each match awards 3 points for a decisive result, 2 for a draw.
  stopifnot(all(colSums(pts) == sum(base$points) + 3*n - colSums(hg == ag)),
            all(colSums(gd) == 0))
  
  position <- matrix(0L, nrow = length(teams), ncol = n_sim)
  for (s in seq_len(n_sim)) {
    # Randomly resolve otherwise exact ties; not the official final tie-break.
    ranked <- order(-pts[, s], -gd[, s], -gf[, s], runif(length(teams)))
    position[ranked, s] <- seq_along(teams)
  }
  rownames(pts) <- rownames(gd) <- rownames(position) <- teams
  list(points = pts, goal_difference = gd, position = position)
}

set.seed(135)
sim <- simulate_league(future, base, teams, n_sim = 10000L)
dim(sim$position)
stopifnot(all(colSums(sim$position == 1) == 1),
          all(colSums(sim$position <= 4) == 4),
          all(colSums(sim$position >= 18) == 3))

#Estimate champion, top 4 and relegation
summarize_league <- function(sim, teams) {
  tibble(
    team = teams,
    expected_points = rowMeans(sim$points),
    points_p05 = apply(sim$points, 1, quantile, probs = .05),
    points_p50 = apply(sim$points, 1, quantile, probs = .50),
    points_p95 = apply(sim$points, 1, quantile, probs = .95),
    mean_position = rowMeans(sim$position),
    title_probability = rowMeans(sim$position == 1),
    top4_probability = rowMeans(sim$position <= 4),
    bottom3_probability = rowMeans(sim$position >= 18)
  ) |> arrange(desc(expected_points))
}
forecast <- summarize_league(sim, teams)
forecast |>
  mutate(across(ends_with("probability"), ~ percent(.x, accuracy = .1))) |>
  print(n = 20)

stopifnot(abs(sum(forecast$title_probability) - 1) < 1e-10,
          abs(sum(forecast$top4_probability) - 4) < 1e-10,
          abs(sum(forecast$bottom3_probability) - 3) < 1e-10)

#Visualise simulations
title_plot <- ggplot(forecast,
                     aes(x = title_probability, y = reorder(team, title_probability))) +
  geom_col(fill = "#0f766e", width = .7) +
  geom_text(aes(label = percent(title_probability, accuracy = .1)),
            hjust = -.1, size = 3) +
  scale_x_continuous(labels = label_percent(), limits = c(0, 1.15),
                     breaks = seq(0, 1, .2)) +
  labs(title = "Premier League title probabilities",
       subtitle = "Historical forecast from 15 January 2023 | 10,000 simulations",
       x = "Probability", y = NULL,
       caption = "Data: Football-Data.co.uk | RProgrammingBooks.com") +
  theme_minimal(base_size = 13) +
  theme(panel.grid.major.y = element_blank())
title_plot

points_plot <- ggplot(forecast, aes(y = reorder(team, expected_points))) +
  geom_segment(aes(x = points_p05, xend = points_p95,
                   yend = reorder(team, expected_points)),
               colour = "#94a3b8", linewidth = 1.5) +
  geom_point(aes(x = expected_points), colour = "#0f766e", size = 3.2) +
  labs(title = "Predicted final league points",
       subtitle = "Points: model mean | Bars: central 90% predictive interval",
       x = "Final points", y = NULL) +
  theme_minimal(base_size = 13) +
  theme(panel.grid.major.y = element_blank())
points_plot

position_prob <- t(vapply(seq_along(teams), function(i) {
  tabulate(sim$position[i, ], nbins = length(teams)) / ncol(sim$position)
}, numeric(length(teams))))
rownames(position_prob) <- teams
colnames(position_prob) <- seq_along(teams)
stopifnot(all(abs(rowSums(position_prob) - 1) < 1e-10),
          all(abs(colSums(position_prob) - 1) < 1e-10))

position_df <- as.data.frame(as.table(position_prob))
names(position_df) <- c("team", "position", "probability")
position_df$position <- as.integer(as.character(position_df$position))
position_df$team <- factor(position_df$team, levels = rev(forecast$team))
position_plot <- ggplot(position_df, aes(position, team, fill = probability)) +
  geom_tile(colour = "white", linewidth = .15) +
  scale_fill_viridis_c(option = "C", labels = label_percent(), name = "Probability") +
  scale_x_continuous(breaks = 1:20) +
  labs(title = "Distribution of final Premier League positions",
       subtitle = "Each row is a complete finishing-position distribution",
       x = "Final position", y = NULL) +
  theme_minimal(base_size = 12)
position_plot

ggsave("premier-league-title-probabilities.png", title_plot,
       width = 10, height = 8, dpi = 300, bg = "white")
ggsave("premier-league-position-probabilities.png", position_plot,
       width = 12, height = 8, dpi = 300, bg = "white")

#Simulate entire season
full_schedule <- predict_rates(schedule)
empty_season <- observed_totals(played[0, ], teams)

set.seed(135)
full_sim <- simulate_league(full_schedule, empty_season, teams, n_sim = 10000L)
full_forecast <- summarize_league(full_sim, teams)

comparison <- forecast |>
  select(team, conditional_points = expected_points,
         conditional_title = title_probability) |>
  left_join(full_forecast |>
              select(team, fresh_season_points = expected_points,
                     fresh_season_title = title_probability), by = "team") |>
  arrange(desc(conditional_title))
comparison

#Model Evaluation
outcome_prob <- function(lh, la) {
  k <- 0:qpois(1 - 1e-12, lh)
  ph <- dpois(k, lh)
  p <- c(home = sum(ph * ppois(k - 1, la)),
         draw = sum(ph * dpois(k, la)),
         away = sum(ph * ppois(k, la, lower.tail = FALSE)))
  p / sum(p)
}

actual <- predict_rates(held_out)
P <- t(vapply(seq_len(nrow(actual)), function(i) {
  outcome_prob(actual$lambda_home[i], actual$lambda_away[i])
}, c(home = 0, draw = 0, away = 0)))
Y <- cbind(home = as.integer(actual$hg > actual$ag),
           draw = as.integer(actual$hg == actual$ag),
           away = as.integer(actual$hg < actual$ag))

# Multiclass Brier score: mean sum of three squared errors.
brier <- mean(rowSums((P - Y)^2))
observed_prob <- rowSums(P * Y)
log_loss <- -mean(log(pmax(observed_prob, 1e-15)))
scoreline_nll <- -mean(dpois(actual$hg, actual$lambda_home, log = TRUE) +
                         dpois(actual$ag, actual$lambda_away, log = TRUE))

# Compare against a simple empirical outcome-frequency baseline from training.
prior_outcome <- colMeans(cbind(played$hg > played$ag,
                                played$hg == played$ag,
                                played$hg < played$ag))


prior_matrix <- matrix(prior_outcome, nrow(Y), 3, byrow = TRUE)
baseline_brier <- mean(rowSums((prior_matrix - Y)^2))
baseline_log <- -mean(log(pmax(rowSums(prior_matrix * Y), 1e-15)))

tibble(model = c("Poisson", "Training outcome frequencies"),
       brier = c(brier, baseline_brier), log_loss = c(log_loss, baseline_log))
scoreline_nll

observed_final <- observed_totals(matches, teams)
validation <- forecast |>
  left_join(tibble(team = teams, actual_points = observed_final$points), by = "team") |>
  mutate(error = expected_points - actual_points,
         covered = actual_points >= points_p05 & actual_points <= points_p95)
validation |> select(team, expected_points, actual_points, points_p05, points_p95, covered)
mean(abs(validation$error))  # final points MAE
mean(validation$covered)    # empirical interval coverage across clubs