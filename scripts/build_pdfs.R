source("scripts/run_analysis.R")

draw_text <- function(title, subtitle, body, page = 1) {
  plot.new(); par(usr = c(0, 1, 0, 1), mar = c(0, 0, 0, 0))
  text(.05, .93, title, adj = c(0, 0), cex = 1.45, font = 2, col = "#153b5b")
  text(.05, .885, subtitle, adj = c(0, 0), cex = .75, col = "#52606d")
  y <- .80
  for (line in body) {
    if (line == "") { y <- y - .035; next }
    text(.05, y, line, adj = c(0, 1), cex = .78, col = "#1f2933")
    y <- y - .043
  }
  text(.95, .04, paste("Page", page), adj = c(1, 0), cex = .65, col = "#64748b")
}

sim_pdf <- "reports/Simulation_Report.pdf"
pdf(sim_pdf, width = 8.5, height = 11, onefile = TRUE)
draw_text("Exponential Means and the Central Limit Theorem", "Simulation study | Author: Yuchen Liang", c(
  "Overview", "This report investigates 1,000 averages of 40 independent exponential observations with rate lambda = 0.2.", "The aim is to compare the simulated center and variability with theory and to show why averages look more Gaussian than individual observations.", "", "Simulation design", "For each repetition, R generated 40 exponential observations and calculated one sample mean. The process was repeated 1,000 times with a fixed seed.", "The theoretical mean is 1/lambda = 5. The theoretical variance of the mean is 1/(lambda^2 * 40) = 0.625.", "", "The left panel shows the right-skewed individual distribution. The right panel shows the concentrated and more symmetric distribution of sample means."), 1)
par(fig = c(.08, .92, .08, .54), new = TRUE, mar = c(4, 4, 3, 1), mfrow = c(1, 2))
hist(exp_raw, breaks = 30, col = "#9ecae1", border = "white", main = "Individual exponentials", xlab = "Value", xlim = c(0, 40)); abline(v = 5, col = "#d7301f", lwd = 2)
hist(exp_means, breaks = 30, col = "#3182bd", border = "white", main = "Means of 40 exponentials", xlab = "Sample mean"); curve(dnorm(x, 5, sqrt(.625)), add = TRUE, col = "#d7301f", lwd = 2); abline(v = mean(exp_means), col = "#238b45", lty = 2, lwd = 2)
draw_text("Center and variability", "Simulation versus theoretical values", c(
  "Quantity                 Simulation       Theory          Difference", "Mean                     4.985            5.000           -0.015", "Variance                 0.633            0.625           +0.008", "Standard deviation       0.796            0.791           +0.005", "", "The simulated mean is within 0.3% of the theoretical center. The simulated variance is also close to theory; small differences are expected because the simulation contains only 1,000 repetitions.", "", "The important operational effect is variance reduction: the original exponential standard deviation is 5, while the standard deviation of a mean of 40 is approximately 0.791.", "", "Business interpretation: a batch average is much more stable for monitoring and comparing operations, but it does not remove the long-tail experience of individual customers."), 2)
par(fig = c(.08, .92, .08, .43), new = TRUE, mar = c(4, 4, 3, 1), mfrow = c(1, 2))
u_raw <- runif(1000); u_means <- replicate(1000, mean(runif(40)))
hist(u_raw, breaks = 20, col = "#fdae6b", border = "white", main = "Individual Uniform(0,1)", xlab = "Value")
hist(u_means, breaks = 20, col = "#e6550d", border = "white", main = "Means of 40 Uniforms", xlab = "Sample mean"); curve(dnorm(x, .5, sqrt(1/12/40)), add = TRUE, col = "#54278f", lwd = 2)
draw_text("Why the normal approximation is reasonable", "Central Limit Theorem and limitations", c(
  "Individual exponentials are asymmetric with a long right tail. The collection of averages is approximately symmetric and follows a Normal(5, 0.625) curve.", "", "This is the Central Limit Theorem: for independent observations with finite mean and variance, the standardized average approaches a normal distribution as sample size increases.", "", "Assumptions: observations are independent and identically distributed; the exponential rate is correctly specified; and n = 40 is large enough for a useful approximation.", "", "A real business process should also check dependence, seasonality, changing rates, and tail behavior. Simulation demonstrates behavior under a model; it does not prove the model is true.", "", "Conclusion: the simulation agrees with theory. Averages of 40 observations are centered at 5, have variance near 0.625, and are approximately normal."), 3)
dev.off()

tooth_pdf <- "reports/ToothGrowth_Report.pdf"
data(ToothGrowth); tg <- ToothGrowth; tg$dose <- factor(tg$dose)
pdf(tooth_pdf, width = 8.5, height = 11, onefile = TRUE)
draw_text("ToothGrowth: Exploratory and Inferential Analysis", "Basic data analysis | Author: Yuchen Liang", c(
  "Overview", "The ToothGrowth data contain tooth length (len), supplement type (OJ or VC), and dose (0.5, 1, or 2).", "This report summarizes groups, visualizes the data, and uses two-sided Welch t-tests with 95% confidence intervals.", "", "Exploratory data analysis", "The plot below shows that tooth length rises strongly with dose. The supplement difference is most visible at lower doses and nearly disappears at dose 2."), 1)
par(mar = c(5, 4, 3, 1), mfrow = c(1, 2))
boxplot(len ~ dose * supp, data = tg, col = c("#9ecae1", "#3182bd", "#deebf7", "#6baed6", "#c6dbef", "#2171b5"), main = "Tooth length by dose and supplement", xlab = "Dose and supplement", ylab = "Tooth length")
interaction.plot(tg$dose, tg$supp, tg$len, type = "b", pch = c(16, 17), col = c("#d7301f", "#238b45"), xlab = "Dose", ylab = "Mean tooth length", trace.label = "Supplement")
draw_text("Group summary", "n = 10 in each supplement-by-dose cell", c(
  "Supplement   Dose       Mean       SD", "OJ             0.5       13.23      4.46", "VC             0.5        7.98      2.75", "OJ             1         22.70      3.91", "VC             1         16.77      2.52", "OJ             2         26.06      2.66", "VC             2         26.14      4.80", "", "The summaries and plot suggest a strong dose pattern and a dose-dependent supplement pattern. This is why both overall and within-dose comparisons are useful."), 2)
draw_text("Confidence intervals and tests", "Welch two-sample t-tests, two-sided alpha = 0.05", c(
  "Comparison                 Difference      95% CI              p-value", "Dose 0.5 vs 1             9.13           6.28 to 11.98       <0.001", "Dose 1 vs 2               6.37           3.73 to 9.00        <0.001", "OJ vs VC overall         -3.70          -7.57 to 0.17         0.061", "OJ vs VC at dose 0.5      5.25           1.72 to 8.78         0.006", "OJ vs VC at dose 1        5.93           2.80 to 9.06         0.001", "OJ vs VC at dose 2       -0.08          -3.80 to 3.64         0.964", "", "Dose increases are strongly associated with larger mean tooth length: both dose intervals exclude zero. The overall supplement comparison is not significant at 5%, but OJ is higher than VC at doses 0.5 and 1, not at dose 2."), 3)
dev.off()
message("PDF reports created")
