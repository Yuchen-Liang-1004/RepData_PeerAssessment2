# Reproducible analysis for the simulation and ToothGrowth project
dir.create("figures", showWarnings = FALSE)
dir.create("data", showWarnings = FALSE)

set.seed(20261208)
lambda <- 0.2
n <- 40
nsim <- 1000
exp_means <- replicate(nsim, mean(rexp(n, rate = lambda)))
exp_raw <- rexp(nsim, rate = lambda)

exp_summary <- data.frame(
  metric = c("sample_mean", "theoretical_mean", "sample_variance", "theoretical_variance", "sample_sd", "theoretical_sd"),
  value = c(mean(exp_means), 1 / lambda, var(exp_means), 1 / (lambda^2 * n), sd(exp_means), 1 / (lambda * sqrt(n)))
)
write.csv(exp_summary, "data/exponential_summary.csv", row.names = FALSE)

png("figures/exponential_distributions.png", width = 1600, height = 900, res = 150)
par(mfrow = c(1, 2), mar = c(4, 4, 3, 1))
hist(exp_raw, breaks = 30, col = "#9ecae1", border = "white", main = "1,000 individual exponentials", xlab = "Value", xlim = c(0, 40))
abline(v = 1 / lambda, col = "#d7301f", lwd = 2)
legend("topright", legend = "theoretical mean = 5", col = "#d7301f", lwd = 2, bty = "n")
hist(exp_means, breaks = 30, col = "#3182bd", border = "white", main = "1,000 means of 40 exponentials", xlab = "Sample mean")
curve(dnorm(x, mean = 1 / lambda, sd = 1 / (lambda * sqrt(n))), add = TRUE, col = "#d7301f", lwd = 2)
abline(v = mean(exp_means), col = "#238b45", lwd = 2, lty = 2)
legend("topright", legend = c("Normal approximation", "sample mean"), col = c("#d7301f", "#238b45"), lwd = 2, lty = c(1, 2), bty = "n", cex = .8)
dev.off()

set.seed(20261208)
u_raw <- runif(nsim)
u_means <- replicate(nsim, mean(runif(n)))
png("figures/uniform_clt.png", width = 1600, height = 900, res = 150)
par(mfrow = c(1, 2), mar = c(4, 4, 3, 1))
hist(u_raw, breaks = 20, col = "#fdae6b", border = "white", main = "1,000 individual Uniform(0,1)", xlab = "Value")
hist(u_means, breaks = 20, col = "#e6550d", border = "white", main = "1,000 means of 40 Uniform(0,1)", xlab = "Sample mean")
curve(dnorm(x, mean = .5, sd = sqrt(1 / 12 / n)), add = TRUE, col = "#54278f", lwd = 2)
dev.off()

data(ToothGrowth)
tg <- ToothGrowth
tg$dose <- factor(tg$dose)
summary_table <- aggregate(len ~ supp + dose, data = tg, FUN = function(x) c(n = length(x), mean = mean(x), sd = sd(x)))
summary_table <- data.frame(supp = summary_table$supp, dose = summary_table$dose, summary_table$len)
names(summary_table)[3:5] <- c("n", "mean", "sd")
write.csv(summary_table, "data/toothgrowth_summary.csv", row.names = FALSE)

tests <- list(
  dose_0.5_vs_1 = t.test(len ~ dose, data = subset(tg, dose %in% c("0.5", "1"))),
  dose_1_vs_2 = t.test(len ~ dose, data = subset(tg, dose %in% c("1", "2"))),
  supplement_overall = t.test(len ~ supp, data = tg),
  supplement_OJ_at_dose_0.5 = t.test(len ~ supp, data = subset(tg, dose == "0.5")),
  supplement_OJ_at_dose_1 = t.test(len ~ supp, data = subset(tg, dose == "1")),
  supplement_OJ_at_dose_2 = t.test(len ~ supp, data = subset(tg, dose == "2"))
)
test_table <- do.call(rbind, lapply(names(tests), function(nm) {
  z <- tests[[nm]]
  data.frame(comparison = nm, estimate_1 = unname(z$estimate[1]), estimate_2 = if(length(z$estimate) > 1) unname(z$estimate[2]) else NA, difference = diff(unname(z$estimate)), conf_low = z$conf.int[1], conf_high = z$conf.int[2], p_value = z$p.value)
}))
write.csv(test_table, "data/toothgrowth_tests.csv", row.names = FALSE)

png("figures/toothgrowth_eda.png", width = 1800, height = 1000, res = 150)
par(mfrow = c(1, 2), mar = c(5, 4, 3, 1))
boxplot(len ~ dose * supp, data = tg, col = c("#9ecae1", "#3182bd", "#deebf7", "#6baed6", "#c6dbef", "#2171b5"), main = "Tooth length by dose and supplement", xlab = "Dose and supplement", ylab = "Tooth length")
interaction.plot(tg$dose, tg$supp, tg$len, type = "b", pch = c(16, 17), col = c("#d7301f", "#238b45"), xlab = "Dose", ylab = "Mean tooth length", trace.label = "Supplement")
dev.off()

writeLines(capture.output(summary(tg)), "data/toothgrowth_overall_summary.txt")
writeLines(capture.output(lapply(tests, function(x) x[c("estimate", "conf.int", "p.value")])), "data/toothgrowth_test_details.txt")
message("Analysis complete: figures/ and data/ updated.")
