## Monte Carlo Simulation
## Compare sampling designs using repeated sampling


# Setup ----
source("02_SamplingDesignFunctions.R")

set.seed(410)

B <- 10000
n_values <- c(200, 500)


# Monte Carlo Functions ----
## SRSWOR ----
mc_srswor <- function(pop, n, B){
  ### repeat sampling
  samples <- replicate(B, {
    s <- srswor(pop, n)
    c(ybar = s$ybar, vhat_ybar = s$vhat_ybar)
  })
  
  ## store sample means & estimated sampling variances
  ybars <- samples["ybar", ]
  vhat_ybars <- samples["vhat_ybar", ]
  
  return(data.frame(ybar = ybars, vhat_ybar = vhat_ybars))
}


## Stratified Sampling ----
## income stratified
mc_income_stratified <- function(pop, n, B, allocation = "proportional"){
  
  ## calculate stratum parameters
  params <- stratum_parameters(pop, "stratum")
  N_h <- params$N_h
  W_h <- params$W_h
  S_h <- params$S_h
  groups <- params$groups
  
  ## proportional / Neyman allocation
  n_h <- allocate_nh(N_h, n, S_h, allocation)
  
  ## repeat sampling
  samples <- replicate(B, {
    s <- stratified_sampling(pop, groups, N_h, W_h, n_h)
    c(ybar_st = s$ybar_st, vhat_st = s$vhat_st)
  })
  
  ## store sample means & estimated variances
  ybars_st <- samples["ybar_st", ]
  vhat_st <- samples["vhat_st", ]
  
  return(data.frame(ybar = ybars_st, vhat_ybar = vhat_st))
}


## neighborhood stratified sampling
mc_neighborhood_stratified <- function(pop, n, B, allocation = "proportional"){
  
  ## calculate stratum parameters 
  params <- stratum_parameters(pop, "neighborhood")
  N_h <- params$N_h
  W_h <- params$W_h
  S_h <- params$S_h
  groups <- params$groups
  
  ## proportional / Neyman allocation
  n_h <- allocate_nh(N_h, n, S_h, allocation)
  
  ## repeat sampling 
  samples <- replicate(B, {
    s <- stratified_sampling(pop, groups, N_h, W_h, n_h)
    c(ybar_st = s$ybar_st, vhat_st = s$vhat_st)
  })
  
  ## store sample means & estimated variances
  ybars_st <- samples["ybar_st", ]
  vhat_st <- samples["vhat_st", ]
  
  return(data.frame(ybar = ybars_st, vhat_ybar = vhat_st))
}


## Systematic Sampling ----
## repeat systematic sampling for a specified frame
mc_systematic <- function(pop, n, B, frame = "random"){
  
  ## repeat sampling
  samples <- replicate(B, {
    s <- systematic_sampling(pop, n, frame)
    s$ybar_sys
  })
  
  ## store sample means
  ybars_sys <- samples
  
  ## no sample-based variance estimator used 
  return(data.frame(ybar = ybars_sys, vhat_ybar = NA_real_))
}


# Run Monte Carlo Simulation ----
## n = 200 ----
n <- 200

### SRSWOR ----
mc_srswor200 <- mc_srswor(pop, n, B)

### Stratified Sampling ----
## income proportional
mc_str_incomeprop200 <- mc_income_stratified(pop, n, B, "proportional")
## income Neyman
mc_str_incomeney200 <- mc_income_stratified(pop, n, B, "neyman")
## neighborhood proportional
mc_str_neighprop200 <- mc_neighborhood_stratified(pop, n, B, "proportional")
## neighborhood Neyman
mc_str_neighney200 <- mc_neighborhood_stratified(pop, n, B, "neyman")

### Systematic Sampling ----
## random-ordered frame
mc_sys_random200 <- mc_systematic(pop, n, B, "random")
## income-ordered frame
mc_sys_income200 <- mc_systematic(pop, n, B, "income")
## neighborhood-mean-ordered frame
mc_sys_neigh200 <- mc_systematic(pop, n, B, "neighborhood")


## n = 500 ----
n <- 500

### SRSWOR ----
mc_srswor500 <- mc_srswor(pop, n, B)

### Stratified Sampling ----
## income proportional
mc_str_incomeprop500 <- mc_income_stratified(pop, n, B, "proportional")
## income Neyman
mc_str_incomeney500 <- mc_income_stratified(pop, n, B, "neyman")
## neighborhood proportional
mc_str_neighprop500 <- mc_neighborhood_stratified(pop, n, B, "proportional")
## neighborhood Neyman
mc_str_neighney500 <- mc_neighborhood_stratified(pop, n, B, "neyman")

### Systematic Sampling ----
## random-ordered frame
mc_sys_random500 <- mc_systematic(pop, n, B, "random")
## income-ordered frame
mc_sys_income500 <- mc_systematic(pop, n, B, "income")
## neighborhood-mean-ordered frame
mc_sys_neigh500 <- mc_systematic(pop, n, B, "neighborhood")


# Save Simulation Results ----
## combine simulation results
designs <- c("SRSWOR",
             "Stratified Income Proportional",
             "Stratified Income Neyman",
             "Stratified Neighborhood Proportional",
             "Stratified Neighborhood Neyman",
             "Systematic Random Ordered",
             "Systematic Income Ordered",
             "Systematic Neighborhood Ordered")

mc_results <- list(
  ## n=200
  mc_srswor200,
  mc_str_incomeprop200,
  mc_str_incomeney200,
  mc_str_neighprop200,
  mc_str_neighney200,
  mc_sys_random200,
  mc_sys_income200,
  mc_sys_neigh200,
  
  ## n=500
  mc_srswor500,
  mc_str_incomeprop500,
  mc_str_incomeney500,
  mc_str_neighprop500,
  mc_str_neighney500,
  mc_sys_random500,
  mc_sys_income500,
  mc_sys_neigh500
)

mc_combined <- data.frame(
  n = rep(n_values, each = 8 * B),
  Design = rep(rep(designs, each = B), times = 2),
  b = rep(1:B, times = 16),
  do.call(rbind, mc_results)
)


# Theoretical Variances ----
## calculate theoretical variances for all sampling designs 
theoretical_variances <- function(pop, n){
  c(theory_srswor(pop, n),
    theory_stratified(pop, n, "stratum", "proportional"),
    theory_stratified(pop, n, "stratum", "neyman"),
    theory_stratified(pop, n, "neighborhood", "proportional"),
    theory_stratified(pop, n, "neighborhood", "neyman"),
    theory_systematic(pop, n, "random"),
    theory_systematic(pop, n, "income"),
    theory_systematic(pop, n, "neighborhood"))
}

## calculate theoretical variances for both sample sizes 
v_theory200 <- theoretical_variances(pop, 200)
v_theory500 <- theoretical_variances(pop, 500)

## combine theoretical variances 
theory_results <- data.frame(
  n = rep(n_values, each = 8),
  Design = rep(designs, times = 2),
  v_theory = c(v_theory200, v_theory500)
)


# Combine Simulation Settings ----
simulation_settings <- data.frame(N = N,
                                  n = n_values,
                                  B = B,
                                  f = n_values / N,
                                  Ybar = Ybar,
                                  S2 = S2,
                                  seed = 410)

# Export Results ----
## save sample means & estimated variances
write.csv(mc_combined, "data/csv03_monte_carlo.csv", row.names = FALSE)
## save theoretical variances
write.csv(theory_results, "data/csv03_theoretical_variances.csv", 
          row.names = FALSE)
## save simulation settings 
write.csv(simulation_settings,"data/csv03_simulation_settings.csv",
          row.names = FALSE)