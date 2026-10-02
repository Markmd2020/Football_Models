#Load libraries
library(worldfootballR)
library(rvest)
library(psych)
library(tidyverse)


# Bundesliga 2025–26
bund <- read.csv("https://www.football-data.co.uk/mmz4281/2526/D1.csv")

# Compute points for each match
library(dplyr)

# Compute points for each match
bund <- bund %>%
  mutate(
    HomePts = case_when(
      FTR == "H" ~ 3,
      FTR == "D" ~ 1,
      TRUE       ~ 0
    ),
    AwayPts = case_when(
      FTR == "A" ~ 3,
      FTR == "D" ~ 1,
      TRUE       ~ 0
    )
  )

# Aggregate to team level
home_stats <- bund %>%
  group_by(HomeTeam) %>%
  summarise(
    PLD = n(),
    GF  = sum(FTHG),
    GA  = sum(FTAG),
    PTS = sum(HomePts)
  ) %>%
  rename(Team = HomeTeam)

away_stats <- bund %>%
  group_by(AwayTeam) %>%
  summarise(
    PLD = n(),
    GF  = sum(FTAG),
    GA  = sum(FTHG),
    PTS = sum(AwayPts)
  ) %>%
  rename(Team = AwayTeam)

# Combine home + away
df <- bind_rows(home_stats, away_stats) %>%
  group_by(Team) %>%
  summarise(
    PLD = sum(PLD),
    GF  = sum(GF),
    GA  = sum(GA),
    PTS = sum(PTS)
  ) %>%
  ungroup()


# Pythagorean points model with four coefficients
pythag_points <- function(PLD, GF, GA, a, b, c, d) {
  # Compute the Pythagorean fraction:
  # frac = GF^b / (GF^c + GA^d)
  frac <- (GF^b) / (GF^c + GA^d)
  
  # Predicted points:
  # hat_PTS = a * frac * PLD
  hat_pts <- a * frac * PLD
  
  return(hat_pts)
}


start_vals <- list(
  a = 2.8,   # reasonable starting point
  b = 1.2,
  c = 1.2,
  d = 1.2
)

fit_nls <- nls(
  PTS ~ pythag_points(PLD, GF, GA, a, b, c, d),
  data  = df,
  start = start_vals,
  control = nls.control(maxiter = 500)
)


summary(fit_nls)
coef(fit_nls)

# Extract tuned coefficients
a_hat <- coef(fit_nls)["a"]
b_hat <- coef(fit_nls)["b"]
c_hat <- coef(fit_nls)["c"]
d_hat <- coef(fit_nls)["d"]

# Your original function, now parameterised
pythag_pred <- function(PLD, GF, GA, PTS, nGames,
                        a = a_hat, b = b_hat, c = c_hat, d = d_hat) {
  
  # Pythagorean fraction with tuned exponents
  pythag_frac <- (GF^b) / ((GF^c) + (GA^d))
  
  # Expected points so far
  pythag_pts  <- a * pythag_frac * PLD
  
  # Difference between actual and expected
  pythag_diff <- PTS - pythag_pts
  
  # Points still available in the season
  points_avail <- (nGames - PLD) * 3
  
  # Predicted points from remaining games
  pred_pts <- pythag_frac * a * (nGames - PLD)
  
  # Predicted final total
  pred_total <- PTS + pred_pts
  
  # Pythagorean total (expected so far + expected remaining)
  pythag_total <- pythag_pts + pred_pts
  
  results <- round(c(PLD, GF, GA, PTS, pythag_frac, pythag_pts,
                     pythag_diff, points_avail, pred_pts,
                     pred_total, pythag_total), 1)
  return(results)
}
 