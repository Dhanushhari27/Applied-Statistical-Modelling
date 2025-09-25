# transform and refit
train_mod <- train_mod %>% mutate(log_sales = log1p(sales), log_profit = log1p(pmax(profit, 0))) 
lm_log_sales <- lm(log_sales ~ quantity + discount + category + sub_category + ship_mode + segment + region, data = train_mod)
summary(lm_log_sales)
