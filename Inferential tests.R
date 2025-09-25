# Inferential tests

# Helper: sample for normality tests (Shapiro is sensitive to large n)
sample_for_normality <- function(x, n = 500) {
  x2 <- na.omit(x)
  if (length(x2) > n) x2 <- sample(x2, n)
  return(x2)
}

## Test 1: ANOVA - Profit ~ Region
# Assumptions: independence (design), homogeneity of variances

# Levene's test for homogeneity
leveneTest(profit ~ region, data = train)

# Fit ANOVA
anova_region <- aov(profit ~ region, data = train)
summary(anova_region)

# Check residual normality (sampled)
shapiro.test(sample_for_normality(residuals(anova_region)))

# Post-hoc Tukey
TukeyHSD(anova_region)

# If assumptions fail, run Kruskal-Wallis
kruskal.test(profit ~ region, data = train)


## Test 2: Correlation / Regression - Profit vs Discount
# Scatter + correlation
cor_test <- cor.test(train$discount, train$profit, method = "pearson")
cor_test

# Simple linear regression
lm_disc_profit <- lm(profit ~ discount, data = train)
summary(lm_disc_profit)
broom::tidy(lm_disc_profit) %>% kable()

# Check linearity & homoscedasticity
plot(lm_disc_profit, which = 1:2)  # Residuals vs Fitted, Normal Q-Q

# If heteroskedasticity present
bptest(lm_disc_profit)  # Breusch-Pagan test


## Test 3: ANOVA - Sales ~ Category
leveneTest(sales ~ category, data = train)
anova_cat <- aov(sales ~ category, data = train)
summary(anova_cat)
TukeyHSD(anova_cat)
kruskal.test(sales ~ category, data = train)


## Test 4: Chi-square - profit_loss_flag vs segment
tbl <- table(train$segment, train$profit_loss_flag)
tbl
chisq.test(tbl)

# If expected < 5, use fisher.test or simulate.p.value = TRUE
chisq.test(tbl, simulate.p.value = TRUE)
