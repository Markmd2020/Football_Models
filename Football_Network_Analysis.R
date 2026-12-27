##########Football Network Analysis############


#Load libraries
library(jsonlite)
library(dplyr)
library(purrr)
library(tibble)
library(igraph)
library(ggplot2)
library(ggrepel)
library(scales)

#Download data
match_id <- 3869685

base_url <- paste0(
  "https://raw.githubusercontent.com/",
  "statsbomb/open-data/master/data/events/"
)

url <- paste0(
  base_url,
  match_id,
  ".json"
)

events <- fromJSON(
  url,
  simplifyVector = FALSE
)

length(events)

#Examine available event types
event_types <- map_chr(
  events,
  function(e) e$type$name
)

sort(
  table(event_types),
  decreasing = TRUE
)

# Extract the starting line up
team_name <- "Argentina"

starting_xi <- keep(
  events,
  function(e) {
    identical(e$type$name, "Starting XI") &&
      identical(e$team$name, team_name)
  }
)

stopifnot(length(starting_xi) == 1L)

lineup <- map_dfr(
  starting_xi[[1]]$tactics$lineup,
  function(p) {
    tibble(
      player_id = as.character(p$player$id),
      player = p$player$name,
      number = p$jersey_number,
      position = p$position$name
    )
  }
)

lineup

#Identify substitutions
substitutions <- keep(
  events,
  function(e) {
    identical(e$type$name, "Substitution") &&
      identical(e$team$name, team_name) &&
      e$period == 1
  }
)

cutoff_index <- if (
  length(substitutions) > 0
) {
  min(map_dbl(substitutions, "index"))
} else {
  Inf
}

#Extract completed passes
get_coord <- function(location, i) {
  if (length(location) < i) {
    return(NA_real_)
  }
  as.numeric(location[[i]])
}

passes <- map_dfr(events, function(e) {
  
  if (!identical(e$type$name, "Pass")) {
    return(NULL)
  }
  
  if (!identical(e$team$name, team_name)) {
    return(NULL)
  }
  
  if (e$period != 1 ||
      e$index >= cutoff_index) {
    return(NULL)
  }
  
  if (!is.null(e$pass$outcome)) {
    return(NULL)
  }
  
  if (is.null(e$pass$recipient$id)) {
    return(NULL)
  }
  
  tibble(
    event_index = e$index,
    possession = e$possession,
    minute = e$minute,
    second = e$second,
    passer = as.character(e$player$id),
    receiver = as.character(
      e$pass$recipient$id
    ),
    x = get_coord(e$location, 1),
    y = get_coord(e$location, 2),
    end_x = get_coord(
      e$pass$end_location, 1
    ),
    end_y = get_coord(
      e$pass$end_location, 2
    )
  )
  
}) |>
  filter(
    passer %in% lineup$player_id,
    receiver %in% lineup$player_id,
    passer != receiver,
    is.finite(x),
    is.finite(y),
    is.finite(end_x),
    is.finite(end_y)
  )

stopifnot(nrow(passes) > 0)

head(passes)

#Building passing network
edges <- passes |>
  count(
    passer,
    receiver,
    name = "weight"
  ) |>
  arrange(desc(weight))

head(edges, 10)

#Create the graph object
vertices <- lineup |>
  rename(name = player_id) |>
  select(
    name,
    player,
    number,
    position
  )

passing_graph <- graph_from_data_frame(
  d = edges,
  directed = TRUE,
  vertices = vertices
)

passing_graph

vcount(passing_graph)
ecount(passing_graph)

#Generate the adjacency matrix
A <- as.matrix(
  as_adjacency_matrix(
    passing_graph,
    attr = "weight",
    sparse = FALSE
  )
)

A

stopifnot(
  sum(A) == nrow(passes)
)

#Estimate Average Player Positions
pass_locations <- passes |>
  transmute(
    player_id = passer,
    x = x,
    y = y
  )

receive_locations <- passes |>
  transmute(
    player_id = receiver,
    x = end_x,
    y = end_y
  )

player_locations <- bind_rows(
  pass_locations,
  receive_locations
) |>
  group_by(player_id) |>
  summarise(
    x = mean(x),
    y = mean(y),
    involvements = n(),
    .groups = "drop"
  ) |>
  left_join(
    lineup,
    by = "player_id"
  )

player_locations

#Visualise football passing networks

#Football Pitch Function
football_pitch <- function() {
  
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
      fill = "#166534",
      colour = "white"
    ),
    
    annotate(
      "segment",
      x = 60, xend = 60,
      y = 0, yend = 80,
      colour = "white"
    ),
    
    annotate(
      "path",
      x = 60 + 10 * cos(theta),
      y = 40 + 10 * sin(theta),
      colour = "white"
    ),
    
    annotate(
      "rect",
      xmin = 0, xmax = 18,
      ymin = 18, ymax = 62,
      fill = NA,
      colour = "white"
    ),
    
    annotate(
      "rect",
      xmin = 102, xmax = 120,
      ymin = 18, ymax = 62,
      fill = NA,
      colour = "white"
    ),
    
    annotate(
      "rect",
      xmin = 0, xmax = 6,
      ymin = 30, ymax = 50,
      fill = NA,
      colour = "white"
    ),
    
    annotate(
      "rect",
      xmin = 114, xmax = 120,
      ymin = 30, ymax = 50,
      fill = NA,
      colour = "white"
    ),
    
    annotate(
      "point",
      x = c(12, 60, 108),
      y = c(40, 40, 40),
      colour = "white"
    )
  )
}

#Prepare Spatial Passing Connections
plot_edges <- edges |>
  left_join(
    player_locations |>
      select(
        passer = player_id,
        x_start = x,
        y_start = y
      ),
    by = "passer"
  ) |>
  left_join(
    player_locations |>
      select(
        receiver = player_id,
        x_end = x,
        y_end = y
      ),
    by = "receiver"
  ) |>
  filter(weight >= 3) |>
  mutate(
    dx = x_end - x_start,
    dy = y_end - y_start,
    distance = sqrt(dx^2 + dy^2)
  ) |>
  filter(distance > 0) |>
  mutate(
    trim = pmin(2.5, distance / 4),
    x_start = x_start + trim * dx / distance,
    y_start = y_start + trim * dy / distance,
    x_end = x_end - trim * dx / distance,
    y_end = y_end - trim * dy / distance
  )

#Create Network Plot
network_plot <- ggplot() +
  
  football_pitch() +
  
  geom_curve(
    data = plot_edges,
    aes(
      x = x_start,
      y = y_start,
      xend = x_end,
      yend = y_end,
      linewidth = weight
    ),
    curvature = 0.12,
    colour = "#facc15",
    alpha = 0.75,
    arrow = grid::arrow(
      length = grid::unit(2.5, "mm"),
      type = "closed"
    )
  ) +
  
  geom_point(
    data = player_locations,
    aes(
      x = x,
      y = y,
      size = involvements
    ),
    shape = 21,
    fill = "#38bdf8",
    colour = "white",
    stroke = 1.2
  ) +
  
  geom_text(
    data = player_locations,
    aes(
      x = x,
      y = y,
      label = number
    ),
    colour = "#0f172a",
    fontface = "bold",
    size = 3
  ) +
  
  geom_text_repel(
    data = player_locations,
    aes(
      x = x,
      y = y,
      label = player
    ),
    colour = "white",
    size = 3,
    seed = 42,
    max.overlaps = Inf,
    box.padding = 0.4,
    point.padding = 0.7,
    min.segment.length = 0
  ) +
  
  scale_size_continuous(
    range = c(5, 12),
    name = "Passing involvement"
  ) +
  
  scale_linewidth_continuous(
    range = c(0.4, 3),
    name = "Completed passes"
  ) +
  
  scale_y_reverse(
    limits = c(80, 0)
  ) +
  
  coord_fixed(
    xlim = c(0, 120),
    expand = FALSE
  ) +
  
  labs(
    title = "Argentina Passing Network",
    subtitle = paste(
      "2022 FIFA World Cup Final",
      "| First-half starting lineup"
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
      size = 22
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

#Export passing networks
ggsave(
  filename = "argentina-passing-network-r.png",
  plot = network_plot,
  width = 12,
  height = 8,
  dpi = 300,
  bg = "#0f172a"
)

#Calculate centrality metrics
edge_distance <- 1 / E(
  passing_graph
)$weight

centrality <- tibble(
  
  player_id = V(passing_graph)$name,
  
  in_degree = degree(
    passing_graph,
    mode = "in"
  ),
  
  out_degree = degree(
    passing_graph,
    mode = "out"
  ),
  
  passes_received = strength(
    passing_graph,
    mode = "in"
  ),
  
  passes_completed = strength(
    passing_graph,
    mode = "out"
  ),
  
  betweenness = betweenness(
    passing_graph,
    directed = TRUE,
    weights = edge_distance,
    normalized = TRUE
  ),
  
  pagerank = page_rank(
    passing_graph,
    directed = TRUE,
    weights = E(passing_graph)$weight
  )$vector
  
) |>
  left_join(
    lineup,
    by = "player_id"
  ) |>
  arrange(desc(pagerank))

centrality

#Visualise player centrality
ggplot(
  centrality,
  aes(
    x = pagerank,
    y = reorder(player, pagerank),
    fill = pagerank
  )
) +
  
  geom_col(width = 0.7) +
  
  scale_fill_gradient(
    low = "#93c5fd",
    high = "#1e3a8a",
    guide = "none"
  ) +
  
  labs(
    title = "Player Importance in the Passing Network",
    subtitle = "Weighted PageRank centrality",
    x = "PageRank",
    y = NULL,
    caption = "Data: StatsBomb Open Data"
  ) +
  
  theme_minimal(base_size = 14) +
  
  theme(
    panel.grid.major.y = element_blank(),
    plot.title = element_text(
      face = "bold"
    )
  )

#Team Level Passing Networks

#Herfindahl-Hirschman Index  Calculation
#can be used to measure how concentrated connections, influence,
#or edge weights are across nodes in a network

out_strength <- strength(
  passing_graph,
  mode = "out"
)

pass_share <- out_strength /
  sum(out_strength)

hhi <- sum(pass_share^2)

n_players <- vcount(passing_graph)

normalized_hhi <- (
  hhi - 1 / n_players
) / (
  1 - 1 / n_players
)

team_metrics <- tibble(
  
  players = n_players,
  
  total_passes = sum(
    E(passing_graph)$weight
  ),
  
  connections = ecount(
    passing_graph
  ),
  
  density = edge_density(
    passing_graph,
    loops = FALSE
  ),
  
  reciprocity = reciprocity(
    passing_graph,
    mode = "default"
  ),
  
  concentration = hhi,
  
  normalized_concentration =
    normalized_hhi
  
)

team_metrics

#Calculate Passing Entropy
shannon_entropy <- function(weights) {
  
  if (sum(weights) == 0) {
    return(NA_real_)
  }
  
  p <- weights[weights > 0] /
    sum(weights)
  
  -sum(p * log(p))
}

entropy_values <- apply(
  A,
  1,
  shannon_entropy
)

player_entropy <- tibble(
  player_id = rownames(A),
  entropy = entropy_values,
  normalized_entropy =
    entropy_values / log(nrow(A) - 1)
) |>
  left_join(
    lineup,
    by = "player_id"
  ) |>
  arrange(desc(normalized_entropy))

player_entropy

#Create a Passing Matrix Heatmap
matrix_df <- as.data.frame(
  as.table(A),
  stringsAsFactors = FALSE
)

names(matrix_df) <- c(
  "passer",
  "receiver",
  "passes"
)

matrix_df <- matrix_df |>
  mutate(
    passer = as.character(passer),
    receiver = as.character(receiver)
  ) |>
  left_join(
    lineup |>
      select(
        passer = player_id,
        passer_number = number
      ),
    by = "passer"
  ) |>
  left_join(
    lineup |>
      select(
        receiver = player_id,
        receiver_number = number
      ),
    by = "receiver"
  )

ggplot(
  matrix_df,
  aes(
    x = factor(receiver_number),
    y = factor(passer_number),
    fill = passes
  )
) +
  
  geom_tile(
    colour = "white"
  ) +
  
  geom_text(
    aes(label = passes),
    size = 3.5
  ) +
  
  scale_fill_gradient(
    low = "#f8fafc",
    high = "#0891b2"
  ) +
  
  coord_equal() +
  
  labs(
    title = "Argentina Passing Matrix",
    subtitle = "Completed passes between players",
    x = "Receiving player (shirt number)",
    y = "Passing player (shirt number)",
    fill = "Passes"
  ) +
  
  theme_minimal(base_size = 13)

#Build progressive passing networks
progressive_passes <- passes |>
  mutate(
    forward_distance = end_x - x
  ) |>
  filter(forward_distance >= 15)

progressive_edges <- progressive_passes |>
  count(
    passer,
    receiver,
    name = "weight"
  )

progressive_graph <- graph_from_data_frame(
  progressive_edges,
  directed = TRUE,
  vertices = vertices
)

progressive_rankings <- tibble(
  player_id = V(progressive_graph)$name,
  progressive_passes = strength(
    progressive_graph,
    mode = "out"
  ),
  progressive_receptions = strength(
    progressive_graph,
    mode = "in"
  )
) |>
  left_join(
    lineup,
    by = "player_id"
  ) |>
  arrange(desc(progressive_passes))

progressive_rankings 


