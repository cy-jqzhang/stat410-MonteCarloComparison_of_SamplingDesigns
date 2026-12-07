# Define sampling designs, estimators, and their theoretical variances


# Load Population ----
set.seed(410)
pop <- read.csv("data/csv01_synthetic_population.csv")
N <- nrow(pop)
Ybar <- mean(pop$income)
S2 <- var(pop$income)
pop$stratum <- factor(pop$stratum, levels = c("low", "mid", "midhigh", "high"))


# Sampling Design Functions ----
## SRSWOR ----
srswor <- function(pop, n){
  N <- nrow(pop)
  
  ### draw sample
  idx <- sample.int(N, size = n, replace = FALSE)
  y <- pop$income[idx]
  
  ### estimate population mean & sampling variance
  ybar <- mean(y)
  vhat_ybar <- (1 - n / N) * var(y) / n
  
  return(list(ybar = ybar, vhat_ybar = vhat_ybar))
}


## Stratified Sampling ----
## calculate stratum parameters 
stratum_parameters <- function(pop, group){
  N <- nrow(pop)
  
  ## population stratum sizes, weights, sd
  groups <- split(1:N, pop[[group]], drop = TRUE)
  N_h <- table(pop[[group]])
  W_h <- N_h / N
  S_h <- tapply(pop$income, pop[[group]], sd)
  return(list(groups = groups, N_h = N_h, W_h = W_h, S_h = S_h))
}

## sample size allocation
allocate_nh <- function(N_h, n, S_h = NULL, allocation = "proportional"){
  allocation <- match.arg(allocation, c("proportional", "neyman"))
  
  ## proportional allocation
  if (allocation == "proportional"){
    n_h_raw <- n * N_h / sum(N_h)
  }
  ## Neyman allocation
  if (allocation == "neyman"){
    n_h_raw <- n * N_h * S_h / sum(N_h * S_h)
  }
  
  ## round sample sizes & ensure at least 2 units per stratum 
  n_h <- floor(n_h_raw)
  n_h <- pmax(n_h, 2)
  
  ## adjust allocated sample sizes to sum to n
  ## add units to the most under allocated stratum
  while (sum(n_h) < n){
    h <- which.max(ifelse(n_h < N_h, n_h_raw - n_h, -Inf))
    n_h[h] <- n_h[h] + 1
  }
  ## remove units to the most over allocated stratum 
  while (sum(n_h) > n){
    h <- which.max(ifelse(n_h > 2, n_h - n_h_raw, -Inf))
    n_h[h] <- n_h[h] - 1
  }
  
  return(n_h)
}

## draw stratified sample
stratified_sampling <- function(pop, groups, N_h, W_h, n_h){
  
  ## select households within each stratum
  idx <- mapply(function(group, nh){sample(group, size = nh, replace = FALSE)},
                groups, n_h, SIMPLIFY = FALSE)
  
  ## calculate sample mean & variance w/in each stratum
  ybar_h <- sapply(idx, function(i) mean(pop$income[i]))
  s_h2 <- sapply(idx, function(i) var(pop$income[i]))
  
  ## estimate population mean & sampling variance
  ybar_st <- sum(W_h * ybar_h)
  vhat_st <- sum(W_h^2 * (1 - n_h / N_h) * s_h2 / n_h)
  
  return(list(ybar_st = ybar_st, vhat_st = vhat_st))
}


## income stratified sampling
income_stratified <- function(pop, n, allocation = "proportional"){
  
  ## stratum parameters
  params <- stratum_parameters(pop, "stratum")
  N_h <- params$N_h
  W_h <- params$W_h
  S_h <- params$S_h
  groups <- params$groups
  
  ## proportional / Neyman allocation
  n_h <- allocate_nh(N_h, n, S_h, allocation)
  result <- stratified_sampling(pop, groups, N_h, W_h, n_h)
  
  return(result)
}

## neighborhood stratified sampling
neighborhood_stratified <- function(pop, n, allocation = "proportional"){
  
  ## stratum parameters
  params <- stratum_parameters(pop, "neighborhood")
  N_h <- params$N_h
  W_h <- params$W_h
  S_h <- params$S_h
  groups <- params$groups
  
  ##  proportional / Neyman allocation
  n_h <- allocate_nh(N_h, n, S_h, allocation)
  result <- stratified_sampling(pop, groups, N_h, W_h, n_h)
  
  return(result)
}


## Systematic Sampling ----
## construct sampling frames
sampling_frame <- function(pop, frame="random"){
  N <- nrow(pop)
  
  ## ordered frames
  ## randomly reshuffled frame
  if (frame == "random"){
    idx <- sample(1:N, size = N, replace = FALSE)
  }
  
  ## income-ordered frame
  if (frame == "income"){
    idx <- order(pop$order)
  }
  
  ## neighborhood-ordered frame 
  if (frame == "neighborhood"){
    idx <- order(pop$neighborhood_order)
  }
  
  return(idx)
}

## draw systematic sample
systematic_sampling <- function(pop, n, frame = "random"){
  N <- nrow(pop)
  
  ## calculate sampling interval and select random start
  k <- N / n
  idx <- sampling_frame(pop, frame)
  r <- sample(1:k, size = 1)
  
  ## select every k-th household 
  positions <- seq(r, N, by = k)
  systematic_sample <- pop[idx[positions], ]
  
  ## estimate population mean
  ybar_sys <- mean(systematic_sample$income)
  
  return(list(ybar_sys = ybar_sys))
}



# Theoretical Variances ----
## SRSWOR ----
theory_srswor <- function(pop, n){
  N <- nrow(pop)
  S2 <- var(pop$income)
  
  v_ybar <- (1 - n / N) * S2 / n

  return(v_ybar)
}


## Stratified Sampling ----
theory_stratified <- function(pop, n, group, allocation = "proportional"){
  
  ## stratum parameters
  params <- stratum_parameters(pop, group)
  N_h <- params$N_h
  W_h <- params$W_h
  S_h <- params$S_h
  
  ## proportional / Neyman allocation
  n_h <- allocate_nh(N_h, n, S_h, allocation)
  
  ## theoretical sampling variance
  v_st <- sum(W_h^2 * (1 - n_h / N_h) * S_h^2 / n_h)
  
  return(v_st)
}


## Systematic Sampling ----
theory_systematic <- function(pop, n, frame = "random"){
  N <- nrow(pop)
  k <- N / n
  
  ## randomly reshuffled frame
  if (frame == "random"){
    v_sys <- theory_srswor(pop, n)
  }
  
  ## income / neighborhood ordered frames
  if (frame == "income" || frame == "neighborhood"){
    idx <- sampling_frame(pop, frame)
    y <- pop$income[idx]
    
    ## sample mean for each start 
    ybar_sys <- sapply(1:k, function(r){
      mean(y[seq(r, N, by = k)])
    })
    
    ## exact theoretical variance
    Ybar <- mean(pop$income)
    v_sys <- mean((ybar_sys - Ybar)^2)
  }
  
  return(v_sys)
}