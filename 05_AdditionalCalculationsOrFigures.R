# Additional Analysis
# Supplementary calculations and figures


# Extreme Income Variance Contribution ----
extreme_summary <- read.csv("tables/table04_extreme_income_summary.csv")

## variance contribution from the top 1% and top 5%
top1 <- extreme_summary$variance_contribution[extreme_summary$group == "Top 1%"]
top5 <- extreme_summary$variance_contribution[extreme_summary$group == "Top 5%"]

## variance contribution from non-overlapping groups
contribution <- c(top1, top5 - top1, 1 - top5)
contribution * 100

## contribution to population variance ----
png("figures/plot08_variance_contribution.png",
    width = 3000, height = 2000, res = 300)
par(mar = c(5, 2, 4, 2))

plot(0, 0, type = "n",
     xlim = c(0, 100), ylim = c(0, 2.5),
     axes = FALSE,
     xlab = "Percentage of population variance",
     ylab = "",
     main = "Contribution to Population Variance")

## segment boundaries and midpoints
ends <- cumsum(contribution * 100)
starts <- c(0, ends[1:2])
positions <- (starts + ends) / 2

## stacked bar
rect(starts, 0.3, ends, 1.4,
     col = c("#16476E", "#6195BD", "#D5E5F1"),
     border = NA)

## group labels
text(positions[1], 1.05, labels = "Top 1%", col = "white")
text(positions[3], 1.05, labels = "Remaining 95%", col = "#173D59")

## percentage labels
text(positions[1], 0.65, labels = sprintf("%.2f%%", top1 * 100),
     col = "white", font = 2, cex = 1.4)
text(positions[3], 0.65, labels = sprintf("%.2f%%", (1 - top5) * 100),
     col = "#173D59", font = 2, cex = 1.4)

## bracket for top 5%
segments(0, 1.65, top5 * 100, 1.65, lwd = 2)
segments(0, 1.5, 0, 1.65, lwd = 2)
segments(top5 * 100, 1.5, top5 * 100, 1.65, lwd = 2)

## cumulative contribution of top 5%
text(top5 * 100 / 2, 2.15, labels = "Top 5% of households", font = 2, cex = 1.2)
text(top5 * 100 / 2, 1.9, labels = sprintf("%.2f%%", top5 * 100), 
     font = 2, cex = 1.4)

axis(1, at = seq(0, 100, 20), labels = paste0(seq(0, 100, 20), "%"))

dev.off()


# Stratification Analysis ----
## income stratum ----
source("02_SamplingDesignFunctions.R")
income_summary <- read.csv("tables/table02_income_stratum_summary.csv")

## stratum parameters 
N_h <- income_summary$N_h
W_h <- income_summary$W_h
Ybar_h <- income_summary$Ybar_h
S_h <- income_summary$S_h
S_h2 <- income_summary$S_h2

## variance decomposition 
SST <- (N-1)*S2 ## total sum of squares
SSW_income <- sum((N_h - 1)*S_h2) ## w/in - stratum sum of squares 
SSB_income <- sum(N_h * (Ybar_h - Ybar)^2) ##b/w - stratum sum of squares

proportion_SSW_income <- SSW_income/SST
proportion_SSB_income <- SSB_income/SST

income_variability <- data.frame(
  component = c("Within Strata", "Between Strata"),
  SS = c(SSW_income, SSB_income),
  proportion = c(proportion_SSW_income, proportion_SSB_income)
)
income_variability

write.csv(income_variability, "tables/table09_income_variability.csv",
          row.names = FALSE)

## sample allocation
n_h_prop200 <- allocate_nh(N_h, 200, S_h, "proportional")
n_h_ney200 <- allocate_nh(N_h, 200, S_h, "neyman")

n_h_prop500 <- allocate_nh(N_h, 500, S_h, "proportional")
n_h_ney500 <- allocate_nh(N_h, 500, S_h, "neyman")

## compare sample allocations
income_allocation <- data.frame(stratum = income_summary$group,
                                N_h = N_h,
                                S_h = S_h,
                                Prop200 = n_h_prop200,
                                Neyman200 = n_h_ney200,
                                Prop500 = n_h_prop500,
                                Neyman500 = n_h_ney500)
  

print(income_allocation)
write.csv(income_allocation, "tables/table10_income_allocation.csv",
          row.names = FALSE)

## sample allocation comparison figure 
allocation_pct <- rbind(n_h_prop200/200*100, n_h_ney200/200*100)

png("figures/plot09_income_allocation.png", 
    width = 3000, height = 2000, res = 300)
par(mar = c(5, 5, 4, 2))

bp <- barplot(allocation_pct,
              beside = TRUE,
              names.arg = c("Low", "Mid", "Mid-high", "High"),
              col = c("#A7C7E7", "#16476E"),
              border = NA,
              ylim = c(0, 60),
              ylab = "Percentage of sample (%)",
              main = "Income Stratum Sample Allocation (n = 200)")

## percentage labels
text(bp, allocation_pct,
     labels = paste0(round(allocation_pct, 1), "%"),
     pos = 3, cex = 0.9)

legend("topright", legend = c("Proportional", "Neyman"),
       fill = c("#A7C7E7", "#16476E"), border = NA, bty = "n")
dev.off()


## neighborhood strata ----
neighborhood_summary <- read.csv("tables/table03_neighborhood_summary.csv")

### stratum parameters
N_h <- neighborhood_summary$N_h
W_h <- neighborhood_summary$W_h
Ybar_h <- neighborhood_summary$Ybar_h
S_h <- neighborhood_summary$S_h
S_h2 <- neighborhood_summary$S_h2

## variance decomposition
SST <- (N-1)*S2
SSW_neighborhood <- sum((N_h - 1)*S_h2)
SSB_neighborhood <- sum(N_h * (Ybar_h - Ybar)^2)

proportion_SSW_neighborhood <- SSW_neighborhood/SST
proportion_SSB_neighborhood <- SSB_neighborhood/SST

neighborhood_variability <- data.frame(
  component = c("Within Strata", "Between Strata"),
  SS = c(SSW_neighborhood, SSB_neighborhood),
  proportion = c(proportion_SSW_neighborhood,
                 proportion_SSB_neighborhood))

neighborhood_variability

write.csv(neighborhood_variability,
          "tables/table11_neighborhood_variability.csv",
          row.names = FALSE)

### sample allocation
n_h_prop200 <- allocate_nh(N_h, 200, S_h, "proportional")
n_h_ney200 <- allocate_nh(N_h, 200, S_h, "neyman")

n_h_prop500 <- allocate_nh(N_h, 500, S_h, "proportional")
n_h_ney500 <- allocate_nh(N_h, 500, S_h, "neyman")

### compare sample allocations
neighborhood_allocation <- data.frame(stratum = neighborhood_summary$group,
                                      N_h = N_h,
                                      S_h = S_h,
                                      Prop200 = n_h_prop200,
                                      Neyman200 = n_h_ney200,
                                      Prop500 = n_h_prop500,
                                      Neyman500 = n_h_ney500)
print(neighborhood_allocation)


## comparison of income and neighborhood strata ----
## comparison of within-stratum standard deviations
income_SD <- income_summary$S_h
neighborhood_SD <- neighborhood_summary$S_h

SD_comparison <- data.frame(
  stratification = c("Income", "Neighborhood"),
  min_SD = c(min(income_SD), min(neighborhood_SD)),
  max_SD = c(max(income_SD), max(neighborhood_SD)),
  ratio = c(max(income_SD)/min(income_SD),
            max(neighborhood_SD)/min(neighborhood_SD)))
SD_comparison

## comparison of variance decomposition 
income_variability <- read.csv("tables/table09_income_variability.csv")
neighborhood_variability <- read.csv("tables/table11_neighborhood_variability.csv")

variance_pct <- cbind(neighborhood_variability$proportion,
                      income_variability$proportion)*100

## variance decomposition comparison figure
png("figures/plot10_variance_decomposition.png",
    width = 3000, height = 2000, res = 300)
par(mar = c(5, 10, 4, 2))

bp <- barplot(variance_pct, horiz = TRUE,
              names.arg = c("Neighborhood Strata", "Income Strata"),
              col = c("#A7C7E7", "#16476E"), border = NA,
              xlim = c(0, 100), ylim = c(0, 3.5),
              xlab = "Percentage of total population variability",
              main = "Population Variance Decomposition",
              las = 1, axes = FALSE)

## percentage labels
text(variance_pct[1,]/2, bp,
     labels = sprintf("%.2f%%", variance_pct[1,]),
     col = "#173D59", font = 2)

text(variance_pct[1,] + variance_pct[2,]/2, bp,
     labels = sprintf("%.2f%%", variance_pct[2,]),
     col = "white", font = 2)

axis(1, at = seq(0, 100, 20),
     labels = paste0(seq(0, 100, 20), "%"))

legend("top", legend = c("Within Strata", "Between Strata"),
       fill = c("#A7C7E7", "#16476E"),
       border = NA, bty = "n", horiz = TRUE)
dev.off()


# Systematic Sampling Analysis ----
source("02_SamplingDesignFunctions.R")

## possible sample means ----
## sampling intervals
k200 <- N/200
k500 <- N/500

## sampling frames
y_income <- pop$income[sampling_frame(pop, "income")]
y_neighborhood <- pop$income[sampling_frame(pop, "neighborhood")]

## all possible sample means 
## n = 200 
ybar_sys_income200 <- sapply(1:k200, function(r){
  mean(y_income[seq(r, N, by = k200)])
})

ybar_sys_neigh200 <- sapply(1:k200, function(r){
  mean(y_neighborhood[seq(r, N, by = k200)])
})

## n = 500 
ybar_sys_income500 <- sapply(1:k500, function(r){
  mean(y_income[seq(r, N, by = k500)])
})

ybar_sys_neigh500 <- sapply(1:k500, function(r){
  mean(y_neighborhood[seq(r, N, by = k500)])
})

## possible sample means
Ybar                          ## 108399.2

summary(ybar_sys_income200)   ## Median: 108034  ; Mean: 108399
summary(ybar_sys_neigh200)    ## Median: 107645  ; Mean: 108399

summary(ybar_sys_income500)   ## Median: 108235  ; Mean: 108399
summary(ybar_sys_neigh500)    ## Median: 107916  ; Mean: 108399

## exact bias, variance, and design effects ----
## exact bias
bias_sys_income200 <- mean(ybar_sys_income200) - Ybar
bias_sys_neigh200 <- mean(ybar_sys_neigh200) - Ybar

bias_sys_income500 <- mean(ybar_sys_income500) - Ybar
bias_sys_neigh500 <- mean(ybar_sys_neigh500) - Ybar

## exact variance
v_sys_income200 <- mean((ybar_sys_income200 - Ybar)^2)
v_sys_neigh200 <- mean((ybar_sys_neigh200 - Ybar)^2)

v_sys_income500 <- mean((ybar_sys_income500 - Ybar)^2)
v_sys_neigh500 <- mean((ybar_sys_neigh500 - Ybar)^2)

## theoretical SRSWOR variance
v_srs200 <- theory_srswor(pop, 200)
v_srs500 <- theory_srswor(pop, 500)

## exact systematic sampling results
systematic_exact <- data.frame(n = c(200, 200, 500, 500),
                              frame = c("Income", "Neighborhood",
                                          "Income", "Neighborhood"),
                              k = c(k200, k200, k500, k500),
                              Bias = c(bias_sys_income200, bias_sys_neigh200,
                                       bias_sys_income500, bias_sys_neigh500),
                              Variance = c(v_sys_income200, v_sys_neigh200,
                                           v_sys_income500, v_sys_neigh500),
                              DEFF = c(v_sys_income200/v_srs200,
                                       v_sys_neigh200/v_srs200,
                                       v_sys_income500/v_srs500,
                                       v_sys_neigh500/v_srs500))
print(systematic_exact)

write.csv(systematic_exact, "tables/table12_systematic_exact.csv",
          row.names = FALSE)

# Effect of Random Start ----
# common y axis 
ylim_sys <- range(ybar_sys_income200, ybar_sys_neigh200,
                  ybar_sys_income500, ybar_sys_neigh500,
                  Ybar)

png("figures/plot11_systematic_random_start.png",
    width = 3000, height = 2000, res = 300)

par(mfrow = c(1, 2), mar = c(5, 5, 4, 2), oma = c(0, 0, 3, 0))

### n = 200
plot(1:k200, ybar_sys_income200,
     type = "o", pch = 16, cex = 0.6,
     col = "#16476E", lwd = 2,
     ylim = ylim_sys,
     xlab = "Random starting position",
     ylab = "Estimated mean household income ($)",
     main = "n = 200, k = 50")

lines(1:k200, ybar_sys_neigh200,
      type = "o", pch = 16, cex = 0.6,
      col = "#6195BD", lwd = 1.5)

abline(h = Ybar, col = "red", lty = 2, lwd = 2)

### n = 500
plot(1:k500, ybar_sys_income500,
     type = "o", pch = 16, cex = 0.6,
     col = "#16476E", lwd = 2,
     ylim = ylim_sys,
     xlab = "Random starting position",
     ylab = "Estimated mean household income ($)",
     main = "n = 500, k = 20")

lines(1:k500, ybar_sys_neigh500,
      type = "o", pch = 16, cex = 0.6,
      col = "#6195BD", lwd = 1.5)

abline(h = Ybar, col = "red", lty = 2, lwd = 2)

legend("topright",legend = c("Income ordered",
                             "Neighborhood ordered",
                             "True population mean"),
       col = c("#16476E", "#6195BD", "red"),
       lty = c(1, 1, 2), lwd = 2, bty = "n", cex = 0.85)

mtext("Effect of Random Start on Systematic Sampling",
      outer = TRUE, font = 2, cex = 1.4)

dev.off()


# Sampling Efficiency Analysis ----
sampling_evaluation <- read.csv("tables/table05_sampling_evaluation.csv")

## variance reduction relative to SRSWOR
sampling_evaluation$variance_reduction <- (1 - sampling_evaluation$DEFF)*100

sampling_evaluation[, c("n", "Design", "DEFF", "variance_reduction")]

## improvement from neyman allocation ----
v_income_prop <- sampling_evaluation$Variance[
  sampling_evaluation$Design == "Stratified Income Proportional"]

v_income_ney <- sampling_evaluation$Variance[
  sampling_evaluation$Design == "Stratified Income Neyman"]

v_neigh_prop <- sampling_evaluation$Variance[
  sampling_evaluation$Design == "Stratified Neighborhood Proportional"]

v_neigh_ney <- sampling_evaluation$Variance[
  sampling_evaluation$Design == "Stratified Neighborhood Neyman"]

neyman_improvement <- data.frame(n = c(200, 500),
                                 Income = (1-v_income_ney/v_income_prop)*100,
                                 Neighborhood = (1-v_neigh_ney/v_neigh_prop)*100)
neyman_improvement

## effect of increasing sample size ----
v200 <- sampling_evaluation$Variance[sampling_evaluation$n == 200]

v500 <- sampling_evaluation$Variance[sampling_evaluation$n == 500]

sample_size_effect <- data.frame(
  Design = sampling_evaluation$Design[sampling_evaluation$n == 200],
  Variance200 = v200,
  Variance500 = v500,
  Variance_reduction = (1 - v500/v200)*100)

sample_size_effect

## theoretical SRSWOR variance reduction increasing sample size
srs_reduction <- (1 - (1 - 500/N)/500 / ((1 - 200/N)/200))*100
srs_reduction

## sampling variance comparison ----
v_srs_emp200 <- sampling_evaluation$Variance[
  sampling_evaluation$n == 200 & sampling_evaluation$Design == "SRSWOR"]

v_srs_emp500 <- sampling_evaluation$Variance[
  sampling_evaluation$n == 500 & sampling_evaluation$Design == "SRSWOR"]

variance_comparison <- rbind(rev(v500), rev(v200))/10^6

design_labels <- c("SRSWOR",
                   "Income Proportional", "Income Neyman",
                   "Neighborhood Proportional", "Neighborhood Neyman",
                   "Systematic Random",
                   "Systematic Income",
                   "Systematic Neighborhood")

png("figures/plot12_sampling_variance.png", 
    width = 3000, height = 2000, res = 300)
par(mfrow = c(1, 1), mar = c(7, 13, 4, 2))

bp <- barplot(variance_comparison,
              beside = TRUE, horiz = TRUE,
              names.arg = rev(design_labels), 
              las = 1, col = c("#A65D21", "#DFB58D"),
              border = NA, xlim = c(0, 36),
              xlab = "Sampling variance",
              main = "Sampling Variance Comparison")

## SRSWOR reference lines
abline(v = v_srs_emp200/10^6, col = "#D28B43", lty = 2, lwd = 2)
abline(v = v_srs_emp500/10^6, col = "#78350F", lty = 2, lwd = 2)

legend("bottom", inset = c(0, -0.23),
       legend = c("n = 200", "n = 500", "SRSWOR (n = 200)", "SRSWOR (n = 500)"),
       col = c("#DFB58D", "#A65D21", "#D28B43", "#78350F"),
       pch = c(15, 15, NA, NA), lty = c(NA, NA, 2, 2),
       lwd = 2, ncol = 2, xpd = NA, bty = "n")

dev.off()


# Variance Validation ----
# empirical and estimated variance discrepancies 
variance_comparison <- read.csv("tables/table06_variance_comparison.csv")

## empirical variance discrepancy
variance_comparison$Empirical_discrepancy <-
  (variance_comparison$Empirical / variance_comparison$Theoretical - 1)*100

## average estimated variance discrepancy
variance_comparison$Estimated_discrepancy <-
  (variance_comparison$Estimated / variance_comparison$Theoretical - 1)*100

variance_comparison[, c("n", "Design", "Empirical_discrepancy", 
                        "Estimated_discrepancy")]

## maximum absolute discrepancies
max(abs(variance_comparison$Empirical_discrepancy))
max(abs(variance_comparison$Estimated_discrepancy), na.rm = TRUE)


# Bias, MSE and MCSE Analysis ----
sampling_evaluation <- read.csv("tables/table05_sampling_evaluation.csv")

## standardized bias
sampling_evaluation$Standardized_bias <-
  sampling_evaluation$Bias / sampling_evaluation$MCSE

sampling_evaluation[, c("n", "Design", "Bias", "MCSE", "Standardized_bias")]

## standardized bias outside reference range
sampling_evaluation[abs(sampling_evaluation$Standardized_bias) > 1.96,
                    c("n", "Design", "Bias", "MCSE", "Standardized_bias")]

## MSE relative to empirical variance
sampling_evaluation$MSE_discrepancy <- (sampling_evaluation$MSE /
                                          sampling_evaluation$Variance - 1)*100

sampling_evaluation[, c("n", "Design", "Variance", "MSE", "MSE_discrepancy")]

## maximum absolute relative discrepancy
max(abs(sampling_evaluation$MSE_discrepancy))

## standardized bias comparison ----
z200 <- sampling_evaluation$Standardized_bias[sampling_evaluation$n == 200]
z500 <- sampling_evaluation$Standardized_bias[sampling_evaluation$n == 500]

bias_comparison <- rbind(rev(z500), rev(z200))

png("figures/plot13_standardized_bias.png",
    width = 3000, height = 2000, res = 300)
par(mfrow = c(1, 1), mar = c(7, 13, 4, 2))

bp <- barplot(bias_comparison,
              beside = TRUE, horiz = TRUE,
              names.arg = rev(design_labels),
              las = 1, col = c("#16476E", "#A7C7E7"),
              border = NA, xlim = c(-3, 3),
              xlab = "Standardized bias (Bias / MCSE)",
              main = "Standardized Bias Comparison")

abline(v = 0, col = "gray40", lwd = 1.5)
abline(v = c(-1.96, 1.96), col = "red", lty = 2, lwd = 2)

text(x = bias_comparison, y = bp,
     labels = sprintf("%.2f", bias_comparison),
     pos = ifelse(bias_comparison >= 0, 4, 2), cex = 0.8)

legend("bottom", inset = c(0, -0.22), 
       legend = c("n = 200", "n = 500", "95% reference limits"),
       col = c("#A7C7E7", "#16476E", "red"), pch = c(15, 15, NA),
       lty = c(NA, NA, 2), lwd = 2, horiz = TRUE, xpd = NA, bty = "n")
dev.off()


## MSE relative to empirical variance ----
mse_d200 <- sampling_evaluation$MSE_discrepancy[sampling_evaluation$n == 200]
mse_d500 <- sampling_evaluation$MSE_discrepancy[sampling_evaluation$n == 500]

mse_comparison <- rbind(rev(mse_d500), rev(mse_d200))

png("figures/plot14_mse_discrepancy.png",
    width = 3000, height = 2000, res = 300)
par(mfrow = c(1, 1), mar = c(7, 13, 4, 2))

bp <- barplot(mse_comparison, beside = TRUE, horiz = TRUE,
              names.arg = rev(design_labels),
              las = 1, col = c("#16476E", "#A7C7E7"), border = NA,
              xlim = c(-0.025, 0.05), xaxt = "n",
              xlab = "Relative discrepancy (%)",
              main = "MSE Relative to Empirical Variance")
ticks <- seq(-0.02, 0.06, by = 0.01)

axis(1, at = ticks, labels = sprintf("%.2f%%", ticks))

abline(v = 0, col = "red", lty = 2, lwd = 2)

text(x = mse_comparison, y = bp,
     labels = sprintf("%.4f%%", mse_comparison),
     pos = ifelse(mse_comparison >= 0, 4, 2), cex = 0.8)

legend("bottom", inset = c(0, -0.22), legend = c("n = 200", "n = 500"),
       fill = c("#A7C7E7", "#16476E"), border = NA, 
       horiz = TRUE, xpd = NA, bty = "n")
dev.off()