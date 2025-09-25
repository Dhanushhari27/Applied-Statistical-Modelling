# Data cleaning & feature engineering 

df <- df_raw %>%
  # fix and convert types
  mutate(
    order_date = mdy(order_date),
    ship_date  = mdy(ship_date),
    order_year = year(order_date),
    order_month = month(order_date, label = TRUE, abbr = TRUE),
    order_wday = wday(order_date, label = TRUE, abbr = TRUE),
    order_delay_days = as.numeric(difftime(ship_date, order_date, units = "days")),
    category = as.factor(category),
    sub_category = as.factor(sub_category),
    ship_mode = as.factor(ship_mode),
    segment = as.factor(segment),
    region = as.factor(region),
    postal_code = as.character(postal_code),
    profit_loss_flag = if_else(profit < 0, "loss", "profit"),
    profit_loss_flag = as.factor(profit_loss_flag)
  ) %>%
  # remove rows with missing critical values
  filter(!is.na(order_date), !is.na(sales), !is.na(profit)) %>%
  # filter suspicious zero-quantity rows (if any)
  filter(!(quantity <= 0 & sales == 0))

# Check missing values by column
missing_summary <- df %>% summarise_all(~sum(is.na(.))) %>% gather(variable, missing)
missing_summary %>% arrange(desc(missing)) %>% kable()

# Basic stats after cleaning
dim(df)
summary(df$sales)
summary(df$profit)
