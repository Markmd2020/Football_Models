# Empirical distribution p(x)
set.seed(135)
x <- rnorm(500, mean = 2, sd = 1)   # true data
bins <- seq(min(x), max(x), length.out = 50)
p_hist <- hist(x, breaks = bins, plot = FALSE)
p <- p_hist$counts / sum(p_hist$counts)   # empirical probabilities
x_mid <- p_hist$mids                      # bin midpoints

# Model q(x | theta) = Normal(mu, sigma)
q_fun <- function(x, theta) {
  mu <- theta[1]
  sigma <- theta[2]
  dnorm(x, mean = mu, sd = sigma)
}

# KL divergence function
KL <- function(theta) {
  q <- q_fun(x_mid, theta)
  
  # Normalise q to a discrete distribution
  q <- q / sum(q)
  
  # Numerical stabilisation
  eps <- 1e-12
  p_safe <- pmax(p, eps)
  q_safe <- pmax(q, eps)
  
  sum(p_safe * log(p_safe / q_safe))
}


# Optimise KL divergence
result <- optim(
  par = c(mu = 0, sigma = 1),
  fn  = KL,
  method = "L-BFGS-B",
  lower = c(-Inf, 1e-6)
)

result$par
