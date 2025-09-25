#Sampling & train-test split
# Show total rows
n_total <- nrow(df); n_total

# Create a reproducible sample for EDA/inference 
max_sample <- 8000
if (n_total > max_sample) {
  df_sample <- df %>% sample_n(max_sample)
} else {
  df_sample <- df
}
nrow(df_sample)

# Create train/test split for modelling (80/20)
set.seed(123)
train_index <- createDataPartition(df_sample$sales, p = 0.8, list = FALSE)
train <- df_sample[train_index, ]
test  <- df_sample[-train_index, ]

nrow(train); nrow(test)
