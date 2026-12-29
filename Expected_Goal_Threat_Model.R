######Expected Threats Models#####

#Load libraries
library(jsonlite)
library(dplyr)
library(purrr)
library(tibble)
library(ggplot2)
library(scales)
library(viridis)

#Load data
base_url <- paste0(
  "https://raw.githubusercontent.com/",
  "statsbomb/open-data/master/data/"
)

matches <- jsonlite::fromJSON(
  paste0(base_url, "matches/43/106.json")
)

matches <- matches |>
  arrange(match_date, match_id)

head(matches[, c("match_id", "match_date")])

nrow(matches)

#Split matches chronologically
match_dates <- sort(unique(matches$match_date))

cutoff <- match_dates[
  floor(0.75 * length(match_dates))
]

train_ids <- matches |>
  filter(match_date <= cutoff) |>
  pull(match_id)

test_ids <- matches |>
  filter(match_date > cutoff) |>
  pull(match_id)

length(train_ids)
length(test_ids)

##Create Football Event Data

#Create a function to extract coordinates
get_coord <- function(location, index) {
  
  if (length(location) < index) {
    return(NA_real_)
  }
  
  as.numeric(location[[index]])
}

#Create a function as a reusable event downloader
load_events <- function(match_id) {
  
  url <- paste0(
    base_url,
    "events/",
    match_id,
    ".json"
  )
  
  raw <- jsonlite::fromJSON(
    url,
    simplifyVector = FALSE
  )
  
  purrr::map_dfr(raw, function(e) {
    
    action <- e$type$name
    
    if (!(action %in% c(
      "Pass", "Carry", "Shot"
    ))) {
      return(NULL)
    }
    
    if (!identical(
      e$play_pattern$name,
      "Regular Play"
    )) {
      return(NULL)
    }
    
    end_location <- switch(
      action,
      Pass = e$pass$end_location,
      Carry = e$carry$end_location,
      Shot = e$shot$end_location
    )
    
    successful <- switch(
      action,
      Pass = is.null(e$pass$outcome),
      Carry = TRUE,
      Shot = NA
    )
    
    goal <- action == "Shot" &&
      identical(
        e$shot$outcome$name,
        "Goal"
      )
    
    tibble(
      match_id = match_id,
      possession = e$possession,
      event_index = e$index,
      player = e$player$name,
      team = e$team$name,
      action = action,
      x = get_coord(e$location, 1),
      y = get_coord(e$location, 2),
      end_x = get_coord(end_location, 1),
      end_y = get_coord(end_location, 2),
      successful = successful,
      goal = goal
    )
  })
}

#Download training and  testing events
train_events <- map_dfr(
  train_ids,
  load_events
)

test_events <- map_dfr(
  test_ids,
  load_events
)

saveRDS(train_events, "xt_train_events.rds")
saveRDS(test_events, "xt_test_events.rds")

glimpse(train_events) 

train_events |>
  count(action) 

train_events |>
  count(action)

#Read Data
train_events <- readRDS("xt_train_events.rds")
test_events <-readRDS("xt_test_events.rds")

#Create a Spatial Football Grid

nx <- 16L
ny <- 12L

pitch_length <- 120
pitch_width <- 80

n_states <- nx * ny

zone_id <- function(x, y) {
  
  valid <- is.finite(x) &
    is.finite(y) &
    x >= 0 & x <= pitch_length &
    y >= 0 & y <= pitch_width
  
  out <- rep(NA_integer_, length(x))
  
  ix <- pmin(
    nx,
    floor(x[valid] / pitch_length * nx) + 1
  )
  
  iy <- pmin(
    ny,
    floor(y[valid] / pitch_width * ny) + 1
  )
  
  out[valid] <- as.integer(
    (iy - 1) * nx + ix
  )
  
  out
}

#Assign spatial states to football actions
prepare_actions <- function(events) {
  
  events |>
    mutate(
      start_zone = zone_id(x, y),
      end_zone = zone_id(end_x, end_y),
      is_move = action %in% c("Pass", "Carry")
    ) |>
    filter(!is.na(start_zone))
}

train <- prepare_actions(train_events)
test <- prepare_actions(test_events)

head(train)

#Estimate Shooting and Movement Probabilities
zone_stats <- train |>
  group_by(start_zone) |>
  summarise(
    n_actions = n(),
    n_shots = sum(action == "Shot"),
    n_goals = sum(goal),
    n_moves = sum(is_move),
    .groups = "drop"
  )

zone_stats <- tibble(
  start_zone = seq_len(n_states)
) |>
  left_join(
    zone_stats,
    by = "start_zone"
  ) |>
  mutate(
    across(
      c(n_actions, n_shots, n_goals, n_moves),
      ~ coalesce(.x, 0L)
    ),
    p_shot = if_else(
      n_actions > 0,
      n_shots / pmax(n_actions, 1),
      0
    ),
    p_goal = if_else(
      n_shots > 0,
      n_goals / pmax(n_shots, 1),
      0
    ),
    p_move = if_else(
      n_actions > 0,
      n_moves / pmax(n_actions, 1),
      0
    )
  )

head(zone_stats)

reward <- with(
  zone_stats,
  p_shot * p_goal
)

summary(reward)

#Build Spatial Transition Matrix
transition_counts <- matrix(
  0,
  nrow = n_states,
  ncol = n_states
)

successful_moves <- train |>
  filter(
    is_move,
    successful,
    !is.na(end_zone)
  ) |>
  count(start_zone, end_zone, name = "n")

transition_counts[
  cbind(
    successful_moves$start_zone,
    successful_moves$end_zone
  )
] <- successful_moves$n

dim(transition_counts)

#Convert transition counts into probabilities
T_matrix <- sweep(
  transition_counts,
  MARGIN = 1,
  STATS = pmax(zone_stats$n_moves, 1),
  FUN = "/"
)

summary(rowSums(T_matrix))

#Construct movement probability matrix
Q <- sweep(
  T_matrix,
  MARGIN = 1,
  STATS = zone_stats$p_move,
  FUN = "*"
)

stopifnot(
  all(Q >= 0),
  all(rowSums(Q) + reward <= 1 + 1e-10)
)

#Calculate Expected Threat
fit_xt <- function(
    reward,
    Q,
    tolerance = 1e-10,
    max_iter = 10000L
) {
  
  V <- numeric(length(reward))
  
  history <- vector("list", max_iter)
  
  for (iteration in seq_len(max_iter)) {
    
    V_new <- as.numeric(
      reward + Q %*% V
    )
    
    difference <- max(abs(V_new - V))
    
    history[[iteration]] <- tibble(
      iteration = iteration,
      error = difference
    )
    
    V <- V_new
    
    if (difference < tolerance) {
      
      return(list(
        value = V,
        converged = TRUE,
        iterations = iteration,
        history = bind_rows(
          history[seq_len(iteration)]
        )
      ))
    }
  }
  
  warning("Maximum iterations reached.")
  
  list(
    value = V,
    converged = FALSE,
    iterations = max_iter,
    history = bind_rows(history)
  )
}

xt_model <- fit_xt(
  reward,
  Q
)

xt_values <- xt_model$value

xt_model$converged
xt_model$iterations

summary(xt_values)

#Visualise Model Convergence
ggplot(
  xt_model$history |>
    filter(error > 0),
  aes(iteration, error)
) +
  geom_line(
    color = "#2563eb",
    linewidth = 1.2
  ) +
  scale_y_log10() +
  labs(
    title = "Expected Threat Model Convergence",
    subtitle = "Maximum change between iterations",
    x = "Iteration",
    y = "Maximum absolute error"
  ) +
  theme_minimal(base_size = 14)

#Compare with direct matrix solution
A <- diag(n_states) - Q

if (rcond(A) > 1e-12) {
  
  xt_direct <- as.numeric(
    solve(A, reward)
  )
  
  max(abs(xt_direct - xt_values))
  
} else {
  
  message(
    "Direct solution is numerically unstable."
  )
}

#Visualise Expected Threat On Football Pitch
cell_width <- pitch_length / nx
cell_height <- pitch_width / ny

xt_grid <- tibble(
  zone = seq_len(n_states),
  xt = xt_values
) |>
  mutate(
    ix = (zone - 1) %% nx,
    iy = (zone - 1) %/% nx,
    x = (ix + 0.5) * cell_width,
    y = (iy + 0.5) * cell_height
  )

head(xt_grid)

pitch_layers <- function(
    line_colour = "white"
) {
  
  theta <- seq(
    0,
    2 * pi,
    length.out = 150
  )
  
  list(
    
    annotate(
      "rect",
      xmin = 0, xmax = 120,
      ymin = 0, ymax = 80,
      fill = NA,
      colour = line_colour
    ),
    
    annotate(
      "segment",
      x = 60, xend = 60,
      y = 0, yend = 80,
      colour = line_colour
    ),
    
    annotate(
      "path",
      x = 60 + 10 * cos(theta),
      y = 40 + 10 * sin(theta),
      colour = line_colour
    ),
    
    annotate(
      "rect",
      xmin = 0, xmax = 18,
      ymin = 18, ymax = 62,
      fill = NA,
      colour = line_colour
    ),
    
    annotate(
      "rect",
      xmin = 102, xmax = 120,
      ymin = 18, ymax = 62,
      fill = NA,
      colour = line_colour
    ),
    
    annotate(
      "rect",
      xmin = 0, xmax = 6,
      ymin = 30, ymax = 50,
      fill = NA,
      colour = line_colour
    ),
    
    annotate(
      "rect",
      xmin = 114, xmax = 120,
      ymin = 30, ymax = 50,
      fill = NA,
      colour = line_colour
    ),
    
    annotate(
      "point",
      x = c(12, 60, 108),
      y = c(40, 40, 40),
      colour = line_colour
    )
  )
}

#Generate Expected Threat Heatmap
xt_plot <- ggplot(
  xt_grid,
  aes(x, y, fill = xt)
) +
  geom_tile(
    width = cell_width,
    height = cell_height
  ) +
  pitch_layers() +
  scale_fill_viridis_c(
    option = "magma",
    labels = label_percent(
      accuracy = 0.1
    ),
    name = "Expected Threat"
  ) +
  scale_y_reverse() +
  coord_fixed(
    xlim = c(0, 120),
    ylim = c(80, 0),
    expand = FALSE
  ) +
  labs(
    title = "Expected Threat in Football",
    subtitle = paste(
      "2022 FIFA World Cup",
      "| Attacking direction: left to right"
    ),
    caption = paste(
      "Data: StatsBomb Open Data",
      "| RProgrammingBooks.com"
    )
  ) +
  theme_void(base_size = 14) +
  theme(
    legend.position = "bottom",
    plot.background = element_rect(
      fill = "#0f172a",
      colour = NA
    ),
    plot.title = element_text(
      colour = "white",
      face = "bold",
      size = 20
    ),
    plot.subtitle = element_text(
      colour = "#cbd5e1"
    ),
    plot.caption = element_text(
      colour = "#94a3b8"
    ),
    legend.text = element_text(
      colour = "white"
    ),
    legend.title = element_text(
      colour = "white"
    ),
    plot.margin = margin(20, 20, 20, 20)
  )

xt_plot

#Export the visualisation
ggsave(
  filename = "expected-threat-football-r.png",
  plot = xt_plot,
  width = 12,
  height = 7,
  dpi = 300,
  bg = "#0f172a"
)

#Calculate Expected Threat For Individual Actions
rated_actions <- test |>
  filter(
    is_move,
    successful,
    !is.na(end_zone)
  ) |>
  mutate(
    xt_start = xt_values[start_zone],
    xt_end = xt_values[end_zone],
    xt_added = xt_end - xt_start
  )

rated_actions |>
  arrange(desc(xt_added)) |>
  select(
    player,
    team,
    action,
    xt_start,
    xt_end,
    xt_added
  ) |>
  head(15)

#Visualise the most dangerous ball movements
top_actions <- rated_actions |>
  filter(xt_added > 0) |>
  slice_max(
    xt_added,
    n = 30,
    with_ties = FALSE
  )

ggplot() +
  annotate(
    "rect",
    xmin = 0, xmax = 120,
    ymin = 0, ymax = 80,
    fill = "#166534"
  ) +
  pitch_layers() +
  geom_segment(
    data = top_actions,
    aes(
      x = x,
      y = y,
      xend = end_x,
      yend = end_y,
      colour = xt_added
    ),
    arrow = grid::arrow(
      length = grid::unit(2.5, "mm")
    ),
    linewidth = 1.1,
    alpha = 0.85
  ) +
  scale_colour_viridis_c(
    option = "plasma",
    name = "xT added"
  ) +
  scale_y_reverse() +
  coord_fixed(
    xlim = c(0, 120),
    ylim = c(80, 0),
    expand = FALSE
  ) +
  labs(
    title = "Most Threatening Ball Movements",
    subtitle = "Top successful actions in held-out matches",
    caption = "Data: StatsBomb Open Data"
  ) +
  theme_void(base_size = 14) +
  theme(
    legend.position = "bottom"
  )

#Ranking Football Players By Expected Threat
player_rankings <- rated_actions |>
  group_by(player, team) |>
  summarise(
    matches = n_distinct(match_id),
    actions = n(),
    total_xt = sum(xt_added),
    positive_xt = sum(pmax(xt_added, 0)),
    xt_per_action = mean(xt_added),
    .groups = "drop"
  ) |>
  filter(actions >= 30) |>
  arrange(desc(total_xt))

head(player_rankings, 20)

#Visualise Player Rankings
top_players <- player_rankings |>
  slice_head(n = 15)

ggplot(
  top_players,
  aes(
    x = total_xt,
    y = reorder(player, total_xt),
    fill = total_xt
  )
) +
  geom_col(width = 0.7) +
  scale_fill_viridis_c(
    option = "C",
    guide = "none"
  ) +
  labs(
    title = "Football Players Ranked by Expected Threat",
    subtitle = "Net xT added in held-out matches",
    x = "Total Expected Threat Added",
    y = NULL,
    caption = paste(
      "Data: StatsBomb Open Data",
      "| RProgrammingBooks.com"
    )
  ) +
  theme_minimal(base_size = 13) +
  theme(
    panel.grid.major.y = element_blank(),
    plot.title = element_text(
      face = "bold"
    )
  )

#Incorporate unsuccessful actions
risk_adjusted_actions <- test |>
  filter(
    is_move,
    !successful | !is.na(end_zone)
  ) |>
  mutate(
    xt_start = xt_values[start_zone],
    xt_end = if_else(
      successful,
      xt_values[end_zone],
      0
    ),
    action_value = xt_end - xt_start
  )

risk_adjusted_rankings <- risk_adjusted_actions |>
  group_by(player, team) |>
  summarise(
    actions = n(),
    completion_rate = mean(successful),
    adjusted_xt = sum(action_value),
    .groups = "drop"
  ) |>
  filter(actions >= 30) |>
  arrange(desc(adjusted_xt))

head(risk_adjusted_rankings, 15)

#Validate Expected Threats Model
possession_predictions <- test |>
  arrange(match_id, event_index) |>
  group_by(match_id, possession, team) |>
  summarise(
    initial_zone = first(start_zone),
    predicted = xt_values[initial_zone],
    observed = as.integer(any(goal)),
    .groups = "drop"
  ) |>
  filter(!is.na(predicted))

brier_score <- with(
  possession_predictions,
  mean((predicted - observed)^2)
)

#Calibration Curve
calibration <- possession_predictions |>
  mutate(
    probability_bin = cut(
      predicted,
      breaks = seq(0, 1, by = 0.025),
      include.lowest = TRUE
    )
  ) |>
  group_by(probability_bin) |>
  summarise(
    n = n(),
    mean_prediction = mean(predicted),
    observed_rate = mean(observed),
    .groups = "drop"
  )

ggplot(
  calibration,
  aes(mean_prediction, observed_rate)
) +
  geom_abline(
    intercept = 0,
    slope = 1,
    linetype = "dashed",
    colour = "grey50"
  ) +
  geom_point(
    aes(size = n),
    colour = "#2563eb",
    alpha = 0.8
  ) +
  scale_x_continuous(
    labels = label_percent()
  ) +
  scale_y_continuous(
    labels = label_percent()
  ) +
  labs(
    title = "Expected Threat Calibration",
    subtitle = "Approximate evaluation on unseen possessions",
    x = "Mean predicted probability",
    y = "Observed scoring frequency",
    size = "Possessions"
  ) +
  coord_equal() +
  theme_minimal(base_size = 14)

#Bayesian Approach
alpha_prior <- 1
beta_prior <- 9

zone_stats <- zone_stats |>
  mutate(
    posterior_alpha = n_goals + alpha_prior,
    posterior_beta =
      n_shots - n_goals + beta_prior,
    
    p_goal_bayes =
      posterior_alpha /
      (posterior_alpha + posterior_beta),
    
    lower = qbeta(
      0.025,
      posterior_alpha,
      posterior_beta
    ),
    
    upper = qbeta(
      0.975,
      posterior_alpha,
      posterior_beta
    )
  ) 

bayesian_reward <- with(
  zone_stats,
  p_shot * p_goal_bayes
)

bayesian_xt <- fit_xt(
  bayesian_reward,
  Q
)