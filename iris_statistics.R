# ============================================================
# iris_statistics.R
# Statistical tests on the Iris dataset:
#   1. Descriptive statistics
#   2. Normality test (Shapiro-Wilk)
#   3. Unpaired t-test
#   4. Paired t-test
#   5. ANOVA
#   6. Linear regression
# ============================================================

data(iris)         # loading the iris dataset
head(iris)         # displaying the first 6 rows of the iris dataset
str(iris)          # displaying column types
summary(iris)      # quick overview of every column


# ============================================================
# 1. DESCRIPTIVE STATISTICS
#    mean, median, min, max, standard deviation
# ============================================================

x <- iris$Sepal.Length   # picking Sepal.Length column from iris dataset

mean(x)     # average
median(x)   # middle value
min(x)      # smallest
max(x)      # largest
sd(x)       # standard deviation
range(x)    # c(min, max) in one call

# sapply applies one function to multiple columns at once
# [, 1:4] means: all rows, columns 1 to 4 (the four numeric measurements)
sapply(iris[, 1:4], mean)
sapply(iris[, 1:4], sd)

# more examples:
# iris[1, ]        # row 1, all columns
# iris[1:10, ]     # rows 1 to 10, all columns
# iris[, 2]        # all rows, just column 2 (Sepal.Width)
# iris[1, 3]       # row 1, column 3 — a single cell


# ============================================================
# 2. NORMALITY TEST — Shapiro-Wilk
#    H0: data IS normally distributed
#    p > 0.05 → we don't reject H0 → consistent with normal
#    (visual checks — histogram and Q-Q plot — are in iris_plots.R)
# ============================================================

shapiro.test(x)

# Check each species separately (often more meaningful)
shapiro.test(iris$Sepal.Length[iris$Species == "setosa"])
shapiro.test(iris$Sepal.Length[iris$Species == "versicolor"])
shapiro.test(iris$Sepal.Length[iris$Species == "virginica"])


# ============================================================
# 3. UNPAIRED (INDEPENDENT) T-TEST
#    Question: do two *different* groups have the same mean?
#    Here: is Sepal.Length different between setosa & versicolor?
# ============================================================

setosa     <- iris$Sepal.Length[iris$Species == "setosa"]
versicolor <- iris$Sepal.Length[iris$Species == "versicolor"]

result_unpaired <- t.test(setosa, versicolor)
result_unpaired

# Key output to read:
#   t        – the test statistic
#   df       – degrees of freedom
#   p-value  – if < 0.05, the difference is statistically significant
#   95% CI   – confidence interval for the difference in means

cat("p-value:", result_unpaired$p.value, "\n")


# ============================================================
# 4. PAIRED T-TEST
#    Question: did the *same* subjects change between two conditions?
#    Iris doesn't have before/after data, so we use a small example:
#    10 patients' blood pressure BEFORE and AFTER a drug.
# ============================================================

before <- c(140, 138, 150, 148, 135, 142, 155, 160, 130, 145)
after  <- c(132, 130, 140, 142, 128, 135, 148, 150, 125, 138)

result_paired <- t.test(before, after, paired = TRUE)
result_paired

# paired = TRUE tells R to compute the difference per subject,
# then test whether the average difference is zero.

cat("p-value:", result_paired$p.value, "\n")


# ============================================================
# 5. ANOVA (Analysis of Variance)
#    Question: are the means equal across 3+ groups?
#    Here: does Sepal.Length differ across all 3 iris species?
#    Sepal.Length ~ Species means: "length explained by species"
# ============================================================

anova_model <- aov(Sepal.Length ~ Species, data = iris)
summary(anova_model)

# Key output:
#   F value  – ratio of between-group to within-group variance
#   Pr(>F)   – p-value; < 0.05 → at least one group mean differs

# Post-hoc test: WHICH pairs are different?
# (Only meaningful when ANOVA p-value is significant)
TukeyHSD(anova_model)


# ============================================================
# 6. LINEAR REGRESSION
#    Question: can we predict one variable from another?
#    Here: predict Sepal.Length from Petal.Length
#    (scatter plot with regression line is in iris_plots.R)
# ============================================================

lm_model <- lm(Sepal.Length ~ Petal.Length, data = iris)
summary(lm_model)

# Key output:
#   Estimate (Intercept)  – value of y when x = 0
#   Estimate Petal.Length – slope: how much Sepal.Length changes
#                           for each 1 cm increase in Petal.Length
#   Pr(>|t|)              – p-value for each coefficient
#   R-squared             – proportion of variance explained (0–1)

coefs <- coef(lm_model)
cat(sprintf("Regression equation: Sepal.Length = %.3f + %.3f * Petal.Length\n",
            coefs["(Intercept)"], coefs["Petal.Length"]))

# Multiple regression: add more predictors
lm_multi <- lm(Sepal.Length ~ Petal.Length + Petal.Width + Species, data = iris)
summary(lm_multi)


# ============================================================
# FINAL P-VALUE SUMMARY
# ============================================================
cat("\n--- p-value summary ---\n")
cat("Unpaired t-test (setosa vs versicolor):", result_unpaired$p.value, "\n")
cat("Paired t-test (BP before vs after):    ", result_paired$p.value,   "\n")
cat("ANOVA (Sepal.Length ~ Species):        ",
    summary(anova_model)[[1]][["Pr(>F)"]][1], "\n")
