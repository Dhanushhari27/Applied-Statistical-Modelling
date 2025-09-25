# EDA block 
library(dplyr); library(ggplot2); library(psych); library(ggcorrplot); library(patchwork); library(knitr)

# Ensure train exists
if (!exists("train")) stop("train not found - create train first from df")

# Numeric summary
num_summary <- dplyr::select(train, sales, quantity, discount, profit, order_delay_days)
psych::describe(num_summary) %>% knitr::kable()

# Top products
top_products <- train %>%
  dplyr::group_by(product_name) %>%
  dplyr::summarise(total_sales = sum(sales, na.rm = TRUE),
                   total_profit = sum(profit, na.rm = TRUE),
                   freq = dplyr::n(), .groups = "drop") %>%
  dplyr::arrange(desc(total_sales)) %>%
  slice(1:10)
top_products %>% knitr::kable()

# Plots
p1 <- train %>%
  group_by(region) %>%
  summarise(total_sales = sum(sales, na.rm = TRUE), .groups = "drop") %>%
  ggplot(aes(x = reorder(region, total_sales), y = total_sales)) +
  geom_col() + coord_flip() + labs(title = "Total Sales by Region", x = NULL, y = "Sales") + theme_minimal()

p2 <- train %>%
  group_by(category) %>%
  summarise(total_sales = sum(sales, na.rm = TRUE), .groups = "drop") %>%
  ggplot(aes(x = category, y = total_sales)) +
  geom_col() + labs(title = "Total Sales by Category", x = "Category", y = "Sales") +
  theme_minimal() + theme(axis.text.x = element_text(angle = 30, hjust = 1))

# Use linear smoothing to avoid LOESS instability warnings (discount has few unique values)
p3 <- ggplot(train, aes(x = discount, y = profit)) +
  geom_point(alpha = 0.35, size = 0.8) +
  geom_smooth(method = "lm", se = TRUE) +
  labs(title = "Discount vs Profit (linear fit)", x = "Discount", y = "Profit") +
  theme_minimal()

# Correlation matrix (numeric)
cor_mat <- train %>% dplyr::select(sales, quantity, discount, profit, order_delay_days) %>%
  cor(use = "pairwise.complete.obs")
p4 <- ggcorrplot(cor_mat, lab = TRUE, title = "Numeric Correlation Matrix") + theme_minimal()

# Prepare save folders
save_local <- "outputs"
save_user  <- "C:/Users/ADMIN/Documents/Super Store"
if (!dir.exists(save_local)) dir.create(save_local, recursive = TRUE)
if (!dir.exists(save_user)) dir.create(save_user, recursive = TRUE)

# Save plots (high resolution for report)
ggsave(filename = file.path(save_local, "sales_by_region.png"), plot = p1, width = 8, height = 5, dpi = 300)
ggsave(filename = file.path(save_user,  "sales_by_region.png"), plot = p1, width = 8, height = 5, dpi = 300)

ggsave(filename = file.path(save_local, "sales_by_category.png"), plot = p2, width = 7, height = 5, dpi = 300)
ggsave(filename = file.path(save_user,  "sales_by_category.png"), plot = p2, width = 7, height = 5, dpi = 300)

ggsave(filename = file.path(save_local, "discount_vs_profit.png"), plot = p3, width = 7, height = 5, dpi = 300)
ggsave(filename = file.path(save_user,  "discount_vs_profit.png"), plot = p3, width = 7, height = 5, dpi = 300)

ggsave(filename = file.path(save_local, "correlation_matrix.png"), plot = p4, width = 6, height = 6, dpi = 300)
ggsave(filename = file.path(save_user,  "correlation_matrix.png"), plot = p4, width = 6, height = 6, dpi = 300)

message("Saved PNGs to:\n - ", normalizePath(save_local), "\n - ", normalizePath(save_user))

# Combine and display nicely
combined <- (p1 | p2) / (p3 | p4) + plot_annotation(title = "Superstore EDA Summary")
print(combined)
