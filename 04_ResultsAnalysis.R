## Results Analysis
## Evaluate and compare the performance of sampling designs


# Setup ----
## load simulation results
mc_results <- read.csv("data/csv03_monte_carlo.csv")
theory_results <- read.csv("data/csv03_theoretical_variances.csv")
simulation_settings <- read.csv("data/csv03_simulation_settings.csv")

## sampling designs
designs <- unique(mc_results$Design)

## population & simulation parameters
N <- simulation_settings$N[1]
Ybar <- simulation_settings$Ybar[1]
S2 <- simulation_settings$S2[1]
B <- simulation_settings$B[1]
n_values <- simulation_settings$n



# Sampling Design Evaluation ----
## calculate bias, variance, MSE, DEFF and MCSE
evaluate_design <- function(ybars, Ybar, v_srs){
  
  B <- length(ybars)
  
  bias <- mean(ybars) - Ybar
  variance <- var(ybars)
  mse <- mean((ybars - Ybar)^2)
  deff <- variance / v_srs
  mcse <- sqrt(variance / B)
  
  return(data.frame(Bias = bias,
                    Variance = variance,
                    MSE = mse,
                    DEFF = deff,
                    MCSE = mcse))
}

## evaluate each sampling design 
evaluation_results <- data.frame()
for(n in n_values){
  ## empirical variance of SRSWOR
  ybars_srs <- mc_results$ybar[mc_results$n == n &
                                 mc_results$Design == "SRSWOR"]
  
  v_srs <- var(ybars_srs)
  
  ## evaluate each design
  for(d in designs){
    ybars <- mc_results$ybar[mc_results$n == n &
                               mc_results$Design == d]
    
    evaluation <- evaluate_design(ybars, Ybar, v_srs)
    
    evaluation_results <- rbind(evaluation_results,
                                data.frame(n = n, Design = d, evaluation))
  }
}
evaluation_results


# Variance Comparison ----
## compare theoretical, empirical and estimated sampling variances
variance_results <- data.frame()
for(n in n_values){
  for(d in designs){
    
    v_theory <- theory_results$v_theory[theory_results$n == n &
                                          theory_results$Design == d]
    
    v_emp <- evaluation_results$Variance[evaluation_results$n == n &
                                           evaluation_results$Design == d]
    
    vhat_ybars <- mc_results$vhat_ybar[mc_results$n == n &
                                         mc_results$Design == d]
    
    vhat_avg <- mean(vhat_ybars)
    
    variance_results <- rbind(variance_results,
                              data.frame(n = n, Design = d,
                                         Theoretical = v_theory,
                                         Empirical = v_emp,
                                         Estimated = vhat_avg))
  }
}
variance_results


# Confidence Interval Coverage ----
## calculate coverage of 95% CI 
ci_coverage <- function(ybars, vhat_ybars, Ybar){
  lower <- ybars - 1.96 * sqrt(vhat_ybars)
  upper <- ybars + 1.96 * sqrt(vhat_ybars)
  
  return(mean(lower <= Ybar & upper >= Ybar))
}

## coverage for each sampling design
coverage_results <- data.frame()
for(n in n_values){
  for(d in designs){
    rows <- mc_results$n == n & mc_results$Design == d
    ybars <- mc_results$ybar[rows]
    vhat_ybars <- mc_results$vhat_ybar[rows]
    
    v_theory <- theory_results$v_theory[theory_results$n == n &
                                          theory_results$Design == d]
    
    coverage <- ci_coverage(ybars, vhat_ybars, Ybar)
    
    ## benchmark using known theoretical variance, not sample-based variance
    coverage_theory <- ci_coverage(ybars, rep(v_theory, length(ybars)), Ybar)
    
    coverage_results <- rbind(coverage_results,
                              data.frame(n = n, Design = d,
                                         Coverage_95 = coverage,
                                         Coverage_Theory_95 = coverage_theory))
  }
}
coverage_results


# Summary Tables ----
## combine results by sample size and design
summary_table <- cbind(evaluation_results,
                       variance_results[, c("Theoretical", "Estimated")],
                       coverage_results[, c("Coverage_95", "Coverage_Theory_95")])

print(summary_table, digits = 5)


# Results Figures ----
## short design names for figures
short_names <- c("SRSWOR" = "SRS",
                 "Stratified Income Proportional" = "Income Prop",
                 "Stratified Income Neyman" = "Income Neyman",
                 "Stratified Neighborhood Proportional" = "Neigh Prop",
                 "Stratified Neighborhood Neyman" = "Neigh Neyman",
                 "Systematic Random Ordered" = "Sys Random",
                 "Systematic Income Ordered" = "Sys Income",
                 "Systematic Neighborhood Ordered" = "Sys Neigh")
plot_names <- unname(short_names[designs])

## sampling distributions ----
png("figures/plot04_sampling_distributions.png", 
    width = 8000, height = 4000, res = 300)

par(mfrow = c(1, length(n_values)), mar = c(10, 5, 4, 1))
ylim <- range(mc_results$ybar, Ybar)

for(n in n_values){
  ybars_list <- lapply(designs, function(d){
    mc_results$ybar[mc_results$n == n & mc_results$Design == d]
  })
  boxplot(ybars_list, names = plot_names, las = 2, outline = FALSE,
          ylim = ylim, ylab = "Estimated mean income ($)",
          main = paste("n =", n), col = "#A7C7E7")
  abline(h = Ybar, col = "red", lty = 2, lwd = 2)
}
dev.off()

## design effect ----
design_labels <- c("SRSWOR",
                   "Income Proportional", "Income Neyman",
                   "Neighborhood Proportional", "Neighborhood Neyman",
                   "Systematic Random", 
                   "Systematic Income",
                   "Systematic Neighborhood")

deff200 <- evaluation_results$DEFF[evaluation_results$n == 200]
deff500 <- evaluation_results$DEFF[evaluation_results$n == 500]

deff_comparison <- rbind(rev(deff500), rev(deff200))

png("figures/plot05_design_effect.png", 
    width = 4000, height = 2500, res = 300)

par(mfrow = c(1, 1), mar = c(5, 13, 4, 2))

bp <- barplot(deff_comparison,
              beside = TRUE, horiz = TRUE,
              names.arg = rev(design_labels),
              las = 1, col = c("#16476E", "#A7C7E7"), border = NA,
              xlim = c(0, 1.15),
              xlab = "Design Effect",
              main = "Design Effect Comparison")

abline(v = 1, col = "red", lty = 2, lwd = 2)

legend("bottomright", legend = c("n = 200", "n = 500"),
       fill = c("#A7C7E7", "#16476E"), border = NA, bty = "n")
dev.off()


## variance comparison relative to theoretical variance ----
d200 <- with(variance_results[variance_results$n == 200, ], 
             (Empirical / Theoretical - 1)*100)

d500 <- with(variance_results[variance_results$n == 500, ],
             (Empirical / Theoretical - 1)*100)

discrepancies <- rbind(rev(d500), rev(d200))

png("figures/plot06_variance_comparison.png",
    width = 4000, height = 2500, res = 300)

par(mfrow = c(1, 1), mar = c(7, 13, 4, 2))

bp <- barplot(discrepancies,
              beside = TRUE, horiz = TRUE,
              names.arg = rev(design_labels),
              las = 1, col = c("#16476E", "#A7C7E7"), border = NA,
              xlim = c(-4.5, 4.5), xaxt = "n",
              xlab = "Relative discrepancy (%)",
              main = "Empirical Variance vs. Theoretical Variance")

axis(1, at = -4:4, labels = paste0(-4:4, "%"))

abline(v = 0, col = "red", lty = 2, lwd = 2)

text(x = discrepancies, y = bp,
     labels = sprintf("%.2f%%", discrepancies),
     pos = ifelse(discrepancies >= 0, 4, 2), cex = 0.8)

legend("bottom", inset = c(0, -0.22), legend = c("n = 200", "n = 500"),
       fill = c("#A7C7E7", "#16476E"),
       border = NA, horiz = TRUE, xpd = NA, bty = "n")

dev.off()

## 95% confidence interval coverage ----
png("figures/plot07_ci_coverage.png", 
    width = 4000, height = 2500, res = 300)

par(mfrow = c(1, length(n_values)),mar = c(5, 9, 5, 2))

for(n in n_values){
  
  cvr <- coverage_results[coverage_results$n == n, ]
  
  sample_cov <- cvr$Coverage_95 * 100
  theory_cov <- cvr$Coverage_Theory_95 * 100
  
  y <- 8:1
  
  plot(theory_cov, y, type = "n",
       xlim = c(90, 100), ylim = c(0.5, 8.5),
       yaxt = "n", xaxt = "n",
       xlab = "Coverage probability (%)", ylab = "", main = paste("n =", n),
       bty = "n")
  
  axis(1, at = seq(90, 100, 2),
       labels = paste0(seq(90, 100, 2), "%"))
  
  axis(2, at = y, labels = plot_names,
       las = 1, tick = FALSE)
  
  abline(v = seq(90, 100, 2), col = "gray90")
  abline(v = 95, col = "red", lty = 2, lwd = 2)
  
  segments(sample_cov, y,
           theory_cov, y,
           col = "gray70", lwd = 1.5)
  
  points(sample_cov, y, pch = 19, col = "steelblue", cex = 1.3)
  
  points(theory_cov, y, pch = 19, col = "tan3", cex = 1.3)
  
  text(sample_cov, y,
       labels = sprintf("%.2f%%", sample_cov),
       pos = 2, cex = 0.8, col = "steelblue")
  
  text(theory_cov, y,
       labels = sprintf("%.2f%%", theory_cov),
       pos = 4, cex = 0.8, col = "tan3")
  
  legend("top", inset = c(0, -0.13),
         legend = c("Coverage using Estimated Variance", 
                    "Coverage using Theoretical Variance"),
         col = c("steelblue", "tan3"), pch = 19, bty = "n",
         horiz = TRUE, xpd = TRUE, cex = 0.8)
}
dev.off()


# Export Results ----
write.csv(evaluation_results, "tables/table05_sampling_evaluation.csv", 
          row.names = FALSE)
write.csv(variance_results, "tables/table06_variance_comparison.csv", 
          row.names = FALSE)
write.csv(coverage_results, "tables/table07_ci_coverage.csv", 
          row.names = FALSE)
write.csv(summary_table, "tables/table08_monte_carlo_summary.csv", 
          row.names = FALSE)