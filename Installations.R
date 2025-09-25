# Setup ----
# Install packages once
install.packages(c("tidyverse","lubridate","janitor","skimr","psych","ggpubr",
                    "car","lmtest","broom","MASS","caret","randomForest","e1071",
                    "nortest","knitr","kableExtra","patchwork","ggcorrplot","stargazer"))

library(tidyverse)
library(lubridate)
library(janitor)
library(skimr)
library(psych)
library(ggpubr)
library(car)
library(lmtest)
library(broom)
library(MASS)
library(caret)
library(randomForest)
library(e1071)
library(nortest)
library(knitr)
library(kableExtra)
library(patchwork)
library(ggcorrplot)
library(stargazer)

# Global options
options(scipen = 10)     # avoid scientific notation
set.seed(123)
