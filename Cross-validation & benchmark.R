# Cross-validation & benchmark

train_ctrl <- trainControl(method = "repeatedcv", number = 5, repeats = 3, verboseIter = TRUE)

# Linear model via caret
set.seed(123)
caret_lm_sales <- train(sales ~ quantity + discount + category + sub_category + ship_mode + segment + region,
                        data = train_mod,
                        method = "lm",
                        trControl = train_ctrl)
caret_lm_sales$results

# Random forest benchmark 
set.seed(123)
caret_rf_sales <- train(sales ~ quantity + discount + category + sub_category + ship_mode + segment + region,
                        data = train_mod,
                        method = "rf",
                        trControl = train_ctrl,
                        importance = TRUE,
                        tuneLength = 3)
caret_rf_sales$results

# Compare performance
resamps <- resamples(list(LM = caret_lm_sales, RF = caret_rf_sales))
summary(resamps)
bwplot(resamps)
