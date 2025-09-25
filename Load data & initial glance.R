library(readr)
library(dplyr)
library(janitor)
library(skimr)

# Load data & initial glance 
data_path <- "C:/Users/ADMIN/Downloads/Super Store/Sample - Superstore.csv"  
df_raw <- read_csv(data_path, guess_max = 10000) %>% clean_names()

# Quick head / dimensions
glimpse(df_raw)
dim(df_raw)
head(df_raw)

# Basic summary
skim(df_raw)
