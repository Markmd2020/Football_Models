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


# Simulate goals from a Dixon-Coles distribution
r_dixon_coles <- function(lambda_home, lambda_away,
                          n_sim, rho = -0.10) {
  
  n <- length(lambda_home)
  
  stopifnot(
    length(lambda_away) == n,
    all(is.finite(lambda_home)),
    all(is.finite(lambda_away)),
    all(lambda_home > 0),
    all(lambda_away > 0),
    is.finite(rho),
    length(rho) == 1L
  )
  
  # Dixon-Coles correction factors must be nonnegative
  tau00 <- 1 - lambda_home * lambda_away * rho
  tau10 <- 1 + lambda_away * rho
  tau01 <- 1 + lambda_home * rho
  tau11 <- 1 - rho
  
  stopifnot(all(c(tau00, tau10, tau01, tau11) >= 0))
  
  # Maximum correction factor for rejection sampling
  tau_max <- max(1, tau00, tau10, tau01, tau11)
  
  # Initial independent Poisson draws
  hg <- matrix(
    rpois(n * n_sim, rep(lambda_home, n_sim)),
    nrow = n
  )
  
  ag <- matrix(
    rpois(n * n_sim, rep(lambda_away, n_sim)),
    nrow = n
  )
  
  # Match-specific expected goals
  lh <- matrix(lambda_home, n, n_sim)
  la <- matrix(lambda_away, n, n_sim)
  
  # Dixon-Coles correction
  tau <- function(h, a, lh, la) {
    out <- rep(1, length(h))
    
    i <- h == 0 & a == 0
    out[i] <- 1 - lh[i] * la[i] * rho
    
    i <- h == 1 & a == 0
    out[i] <- 1 + la[i] * rho
    
    i <- h == 0 & a == 1
    out[i] <- 1 + lh[i] * rho
    
    i <- h == 1 & a == 1
    out[i] <- 1 - rho
    
    out
  }
  
  # Accept or reject the proposed scores
  accepted <- matrix(
    runif(n * n_sim) <=
      tau(hg, ag, lh, la) / tau_max,
    nrow = n
  )
  
  while (any(!accepted)) {
    
    idx <- which(!accepted)
    rows <- ((idx - 1L) %% n) + 1L
    
    h_new <- rpois(length(idx), lambda_home[rows])
    a_new <- rpois(length(idx), lambda_away[rows])
    
    hg[idx] <- h_new
    ag[idx] <- a_new
    
    accepted[idx] <- runif(length(idx)) <=
      tau(h_new, a_new,
          lambda_home[rows],
          lambda_away[rows]) / tau_max
  }
  
  list(hg = hg, ag = ag)
}


simulate_league <- function(fixtures, base, teams,
                            n_sim = 10000L,
                            rho = -0.10) {
  
  stopifnot(nrow(fixtures) > 0, n_sim >= 1)
  
  n <- nrow(fixtures)
  M <- incidence(fixtures, teams)
  
  stopifnot(
    all(base$played + colSums(M$H + M$A) == 38)
  )
  
  # Simulate remaining fixtures using Dixon-Coles
  goals <- r_dixon_coles(
    lambda_home = fixtures$lambda_home,
    lambda_away = fixtures$lambda_away,
    n_sim = n_sim,
    rho = rho
  )
  
  hg <- goals$hg
  ag <- goals$ag
  
  # Calculate league points
  pts <- crossprod(M$H, points_home(hg, ag)) +
    crossprod(M$A, points_away(hg, ag))
  
  # Goals for and against
  gf <- crossprod(M$H, hg) + crossprod(M$A, ag)
  ga <- crossprod(M$H, ag) + crossprod(M$A, hg)
  
  # Add existing league results
  pts <- sweep(pts, 1, base$points, "+")
  gf <- sweep(gf, 1, base$gf, "+")
  ga <- sweep(ga, 1, base$ga, "+")
  
  gd <- gf - ga
  
  # Validate simulations
  stopifnot(
    all(colSums(pts) ==
          sum(base$points) + 3*n - colSums(hg == ag)),
    all(colSums(gd) == 0)
  )
  
  # Determine final league positions
  position <- matrix(
    0L,
    nrow = length(teams),
    ncol = n_sim
  )
  
  for (s in seq_len(n_sim)) {
    
    ranked <- order(
      -pts[, s],
      -gd[, s],
      -gf[, s],
      runif(length(teams))
    )
    
    position[ranked, s] <- seq_along(teams)
  }
  
  rownames(pts) <- teams
  rownames(gd) <- teams
  rownames(position) <- teams
  
  list(
    points = pts,
    goal_difference = gd,
    position = position
  )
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
       caption = "Data: Football-Data.co.uk | Table Simulation") +
  theme_minimal(base_size = 13) +
  theme(panel.grid.major.y = element_blank())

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