#Regression modelling

# Prepare model dataset: convert categorical to factors and create dummies inside model
train_mod <- train %>%
  mutate(
    category = droplevels(category),
    sub_category = droplevels(sub_category),
    ship_mode = droplevels(ship_mode),
    segment = droplevels(segment),
    region = droplevels(region),
    order_month = droplevels(order_month)
  )

# Model A: Predict Sales
# Start with an interpretable formula
formula_sales <- sales ~ quantity + discount + category + sub_category + ship_mode + segment + region + order_month

lm_sales <- lm(formula_sales, data = train_mod)
summary(lm_sales)

# Check multicollinearity
car::vif(lm_sales) %>% as.data.frame() %>% rownames_to_column("var") %>% kable()

# Stepwise selection (AIC)
lm_sales_step <- stepAIC(lm_sales, direction = "both", trace = FALSE)
summary(lm_sales_step)
stargazer(lm_sales_step, type = "text", title = "Selected Sales Model")

# Diagnostics plots
png("outputs/lm_sales_diagnostic.png", width = 900, height = 800)
par(mfrow = c(2,2))
plot(lm_sales_step)
dev.off()

# Statistical tests
bptest(lm_sales_step)         # heteroskedasticity
ncvTest(lm_sales_step)        # another heteroskedasticity check
shapiro.test(sample_for_normality(residuals(lm_sales_step)))
durbinWatsonTest(lm_sales_step) 

# Confidence intervals for coefficients
confint(lm_sales_step)


# Model performance on test set
pred_sales <- predict(lm_sales_step, newdata = test)
results_sales <- data.frame(actual = test$sales, predicted = pred_sales)
postResample(pred = results_sales$predicted, obs = results_sales$actual) # RMSE, R-squared, MAE

# Model B: Predict Profit (similar approach)
formula_profit <- profit ~ sales + quantity + discount + category + sub_category + ship_mode + segment + region + order_month

lm_profit <- lm(formula_profit, data = train_mod)
lm_profit_step <- stepAIC(lm_profit, direction = "both", trace = FALSE)
summary(lm_profit_step)
vif(lm_profit_step) %>% as.data.frame() %>% rownames_to_column("var") %>% kable()

# Diagnostics and tests
png("outputs/lm_profit_diagnostic.png", width = 900, height = 800)
par(mfrow = c(2,2))
plot(lm_profit_step)
dev.off()

bptest(lm_profit_step)
shapiro.test(sample_for_normality(residuals(lm_profit_step)))
confint(lm_profit_step)

# Evaluate on test set
pred_profit <- predict(lm_profit_step, newdata = test)
postResample(pred_profit, test$profit)
