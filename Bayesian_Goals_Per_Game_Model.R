#######Bayesian Goals Per Game Model#######

#Update gamma function
update_gamma <- function(prior_alpha,prior_beta,observed_sum,n){
  posterior_alpha <- prior_alpha + observed_sum
  posterior_beta <- prior_beta  + n
  return(list(alpha=posterior_alpha, beta=posterior_beta))
}

#Raphinha Prior Parameters based on 24/25 and 25/28 seasons
shape_prior <-31
rate_prior <- 58

#Observed data for 26/27
goals <- 12
n <- 7

#Update the distribution
posterior_gc <- update_gamma(shape_prior,rate_prior,goals,n)

cat("Posterior Distribution: Shape=",posterior_gc$alpha,
    "Rate=",posterior_gc$beta,"\n")

#Calculate Posterior Intervals for Uninformed Prior
shape <- posterior_gc$alpha
rate <- posterior_gc$beta
lambda_sim <- rgamma(1000,shape,rate)
credible_interval <- quantile(lambda_sim,c(0.025,0.975))

#Create a goal scored interval
goal_scored_credible_interval <- 12 + floor(lambda_sim*31)
quantile(goal_scored_credible_interval,c(0.025,0.975))

#Plottinng goals
hist(goal_scored_credible_interval,xlab="Goal Tally Estimate",
     main="Raphinha Goals Scored 2026/2027 Season")

12/7
