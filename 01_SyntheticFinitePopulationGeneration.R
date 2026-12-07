# Generate the synthetic finite population, calculate population parameters,
# construct sampling frames, and create figures


# Setup ----
set.seed(410)
library(ggplot2)

# project path
dir.create("data", showWarnings = F, recursive = T)
dir.create("tables", showWarnings = F, recursive = T)
dir.create("figures", showWarnings = F, recursive = T)


# Synthetic Finite Population ----
## population parameters 
N <- 10000
n_neighborhood <- 30
target_mean <- 105100
target_median <- 83000
target_min <- 25000
sigma_u <- 0.25

## generate unequal neighborhood sizes
weights <- rgamma(n_neighborhood, shape = 5, rate = 1)
prob <- weights / sum(weights)
neighborhood_size <- as.vector(rmultinom(1, size = N, prob))

## create household ID & assign neighborhoods 
pop <- data.frame(
  house_id = paste0("H", 1:N),
  neighborhood = rep(paste0("N", sprintf("%02d", 1:n_neighborhood)), 
                     times = neighborhood_size))

## generate neighborhood and household effects
## neighborhood effects: shared by households within each neighborhood
neighborhood_effect <- rnorm(n_neighborhood, 0, sigma_u)
pop$neighborhood_effect <- rep(neighborhood_effect, neighborhood_size)

## household effects: individual differences in household income
sigma <- sqrt(2 * log(target_mean / target_median))
sigma_e <- sqrt(sigma^2 - sigma_u^2)

household_effect <- rnorm(N, 0, sigma_e)
pop$household_effect <- household_effect

## generate household income
mu <- log(target_median)
pop$income <- exp(mu + pop$neighborhood_effect + pop$household_effect)

## min income restriction: re-sample household effect for income below threshold 
while(any(pop$income < target_min)){
  idx <- which(pop$income < target_min)
  pop$household_effect[idx] <- rnorm(length(idx), mean = 0, sd = sigma_e)
  
  pop$income[idx] <- exp(mu + pop$neighborhood_effect[idx] + 
                           pop$household_effect[idx])
}


# Realized Population Statistics ----
pop_summ <- data.frame(statistics = c("N", "mean", "median", 
                                      "minimum", "maximum",
                                      "SD", "variance", "total income",
                                      "95th percentile", "99th percentile"),
                       realized = c(N, mean(pop$income), median(pop$income),
                                    min(pop$income), max(pop$income),
                                    sd(pop$income), var(pop$income), sum(pop$income),
                                    unname(quantile(pop$income, 0.95)), 
                                    unname(quantile(pop$income, 0.99))))
print(pop_summ)


# Population Stratification ----
## define income strata 
stratum_breaks <- c(0, 50000, 115000, 200000, Inf)
stratum_labels <- c("low", "mid", "midhigh", "high")
pop$stratum <- cut(pop$income,
                   breaks = stratum_breaks, labels = stratum_labels, 
                   right = FALSE)

## calculate stratum parameters
summ_groups <- function(group, income, N) {
  groups <- split(income, group, drop = T)
  N_h <- lengths(groups)
  
  Ybar_h <- vapply(groups, mean, numeric(1))
  S_h <- vapply(groups, sd, numeric(1))
  
  data.frame(group = names(groups),
             N_h = as.integer(N_h),
             W_h = as.numeric(N_h)/N,
             Ybar_h = Ybar_h,
             S_h = S_h,
             S_h2 = S_h^2,
             row.names = NULL)
}

stratum_summ_income <- summ_groups(pop$stratum, pop$income, N)
stratum_summ_neighborhood <- summ_groups(pop$neighborhood, pop$income, N)


# Extreme Income Diagnostics ----
Ybar <- mean(pop$income)
sqrd_dev<- (pop$income - Ybar)^2

## identify households in the top 5% & top 1% of income 
top5pct <- pop$income >= quantile(pop$income, 0.95)
top1pct <- pop$income >= quantile(pop$income, 0.99)

## contribution to total squared deviations from population mean 
top5pct_contribution  <- sum(sqrd_dev[top5pct])/sum(sqrd_dev)
top1pct_contribution  <- sum(sqrd_dev[top1pct])/sum(sqrd_dev)

extreme_income_summ <- data.frame(group = c("Top 5%", "Top 1%"),
                                  households = c(sum(top5pct), sum(top1pct)),
                                  income_threshold = c(
                                    unname(quantile(pop$income, 0.95)),
                                    unname(quantile(pop$income, 0.99))),
                                  variance_contribution = c(
                                    top5pct_contribution, 
                                    top1pct_contribution))

print(extreme_income_summ)


# Population Figures ----
## figure 01: income distribution 
p1 <- ggplot(pop, aes(x = income/1000)) +
  geom_histogram(aes(y = after_stat(density)), bins = 100,
                 fill = "#A7C7E7", color = "white", linewidth = 0.2) +
  geom_density(color = "#16476E", linewidth = 0.6) +
  geom_vline(aes(color = "Mean", xintercept = mean(income)/1000),
             linewidth = 0.6, linetype = "dashed") +
  geom_vline(aes(color = "Median", xintercept = median(income)/1000),
             linewidth = 0.6, linetype = "dashed") +
  scale_color_manual(values = c("Median" = "darkblue", "Mean" = "darkred"),
                     breaks = c("Median", "Mean"),
                     labels = c(paste0("Median: $", round(median(pop$income))),
                                paste0("Mean: $", round(mean(pop$income))))) +
  scale_x_continuous(breaks = seq(0, 1400, by = 100)) +
  labs( title = "Distribution of Annual Household Income",
        subtitle = "synthetic finite population (N = 10,000)",
        x = "Annual Household Income ($1000s)",
        y = "Density",
        color = NULL) +
  theme_minimal(base_size = 13) +
  theme(plot.title = element_text(face = "bold"),
        legend.position = "top",
        panel.grid.minor = element_blank())
print(p1)

ggsave("figures/plot01_income_distribution.png", plot = p1, 
       width = 3000, height = 2000, units = "px", dpi = 300)


## figure 02: income by stratum 
png("figures/plot02_income_by_stratum.png", 
    width = 3000, height = 2000, res = 300)

boxplot(income / 1000 ~ stratum, data = pop,
        main = "Household Income by Income Stratum",
        xlab = "Income Stratum",
        ylab = "Annual Household Income ($1000s)",
        col = "lightgray")
dev.off()


## figure 03: mean income by neighborhood
neighborhood_mean <- aggregate(income ~ neighborhood, data = pop, FUN = mean)

png("figures/plot03_neighborhood_mean.png",
    width = 3000, height = 2000, res = 300)

barplot(neighborhood_mean$income / 1000,
        names.arg = neighborhood_mean$neighborhood,
        main = "Mean Household Income by Neighborhood",
        xlab = "Neighborhood",
        ylab = "Mean Annual Household Income ($1000s)",
        las = 2, cex.names = 0.8, col = "lightgray")

abline(h = Ybar / 1000, col = "darkred", lwd = 2, lty = 2)

legend("topright", legend = "Population Mean", col = "darkred",
       lty = 2, lwd = 2, bty = "n")

dev.off()


# Systematic Sampling Frames ----
## income-ordered frame: ascending order of income
pop$order <- rank(pop$income, ties.method = "first")

## neighborhood-ordered frame: ascending order of mean neighborhood income
neighborhood_id_order <- neighborhood_mean$neighborhood[order(neighborhood_mean$income)]
order_indices <- unlist(lapply(neighborhood_id_order, 
                               function(h) {which(pop$neighborhood == h)}),
                        use.names = FALSE)
pop$neighborhood_order <- integer(N)
pop$neighborhood_order[order_indices] <- seq_len(N)


# Export Data & Results ----
## export synthetic finite population
write.csv(pop, "data/csv01_synthetic_population.csv", row.names = F)

## export realized population statistics
write.csv(pop_summ, "tables/table01_population_summary.csv", row.names = F)

## export stratum parameters
write.csv(stratum_summ_income, "tables/table02_income_stratum_summary.csv",
          row.names = F)
write.csv(stratum_summ_neighborhood, "tables/table03_neighborhood_summary.csv",
          row.names = F)

## export extreme income diagnostics
write.csv(extreme_income_summ, "tables/table04_extreme_income_summary.csv",
          row.names = F)
