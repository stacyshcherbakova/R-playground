# ============================================================
# iris_plots.R
# Visualisations for the Iris dataset:
#   1. Histogram + Q-Q plot (normality check)
#   2. Scatter plot with regression line
#   3. Dot plot — every replicate + mean + error bars (Prism style)
# ============================================================

# install.packages("ggplot2")  # run once in the console
# install.packages("ggpubr")   # run once in the console
library(ggplot2)
library(ggpubr)

data(iris)


# ============================================================
# 1. HISTOGRAM + Q-Q PLOT
#    Visual check for normality — use alongside Shapiro-Wilk
#    test in iris_statistics.R
# ============================================================

x <- iris$Sepal.Length

# Histogram: a roughly bell-shaped curve suggests normality
hist(x, main = "Histogram: Sepal Length", xlab = "cm", col = "steelblue")

# Q-Q plot: points should follow the red line if data is normal
qqnorm(x, main = "Q-Q Plot: Sepal Length")
qqline(x, col = "red")


# ============================================================
# 2. REGRESSION SCATTER PLOT
#    Plots Sepal.Length vs Petal.Length with a fitted line.
#    The model is re-fitted here so this script runs independently.
# ============================================================

lm_model <- lm(Sepal.Length ~ Petal.Length, data = iris)
coefs    <- coef(lm_model)

plot(iris$Petal.Length, iris$Sepal.Length,
     xlab = "Petal Length (cm)", ylab = "Sepal Length (cm)",
     main = "Linear Regression: Sepal ~ Petal Length",
     col  = as.integer(iris$Species), pch = 16)
abline(lm_model, col = "black", lwd = 2)
legend("topleft", legend = levels(iris$Species), col = 1:3, pch = 16)

# Regression equation displayed just below the title
eq_label <- sprintf("y = %.3f + %.3f * x", coefs["(Intercept)"], coefs["Petal.Length"])
mtext(eq_label, side = 3, line = 0.3, cex = 0.9, col = "black")


# ============================================================
# 3. DOT PLOT — every replicate + mean + error bars (Prism style)
#    Shows each individual data point so the reader sees the full
#    distribution, not just a summary. This is what Prism calls
#    "scatter plot of each replicate".
# ============================================================

# Custom function: returns mean, mean-SD, mean+SD for error bars
# (fun.data needs three values: y, ymin, ymax)
mean_sd_fun <- function(x) {
  data.frame(y = mean(x), ymin = mean(x) - sd(x), ymax = mean(x) + sd(x))
}

# List every pair of groups to compare — each draws one p-value bracket
comparisons <- list(c("setosa", "versicolor"),
                    c("setosa", "virginica"),
                    c("versicolor", "virginica"))

ggplot(iris, aes(x = Species, y = Sepal.Length, color = Species)) +

  # Layer 1: raw data — one dot per flower, jittered sideways so
  # overlapping points don't stack on top of each other.
  # width = how far left/right dots can scatter (keep small)
  # alpha = transparency (0 = invisible, 1 = solid)
  geom_jitter(width = 0.15, size = 2, alpha = 0.7) +

  # Layer 2: mean — drawn as a short horizontal black line (crossbar).
  # fatten controls the thickness of the centre line.
  # fill = NA makes the box transparent so only the line shows.
  stat_summary(fun = mean, geom = "crossbar",
               width = 0.4, fatten = 2,
               color = "black", fill = NA) +

  # Layer 3: error bars — ± 1 SD computed by mean_sd_fun above.
  # linewidth controls how thick the error bar lines are.
  stat_summary(fun.data = mean_sd_fun, geom = "errorbar",
               width = 0.2, color = "black", linewidth = 0.8) +

  # Layer 4: p-value brackets — runs a t-test for each pair in
  # 'comparisons' and draws a bracket with the p-value above it.
  # label = "p.format"  → exact number e.g. "p = 0.031" or "p < 0.0001"
  # label = "p.signif"  → stars: ns, *, **, *** (cleaner for publication)
  stat_compare_means(comparisons = comparisons,
                     method = "t.test", label = "p.format") +

  # Manually set the dot colours for each species
  scale_color_manual(values = c("#2166ac", "#d73027", "#1a9850")) +

  # expand = c(bottom, top) padding as a fraction of the axis range.
  # 0.05 at the bottom gives a small gap above the x-axis.
  # 0.25 at the top leaves room for the p-value brackets.
  scale_y_continuous(expand = expansion(mult = c(0.05, 0.25))) +

  theme_classic() +   # clean white background, no gridlines

  labs(title = "Sepal Length by Species",
       y = "Sepal Length (cm)", x = "Species") +

  theme(plot.title      = element_text(hjust = 0.5, face = "bold"),
        legend.position = "none")   # colour already shown on x-axis labels
