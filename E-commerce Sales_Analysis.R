library(dplyr)
library(ggplot2)
library(patchwork)

setwd("~/EA (Stat)")
data <- read.csv("Ecommerce_sales.csv", header = TRUE)

df <- data.frame(data)
View(df)

missing_per_column <- colSums(is.na(df))

missing_summary <- data.frame(
  column = names(df),
  missing_count = missing_per_column,
  missing_percent = paste0(round(missing_per_column / nrow(df) * 100, 2), "%"),
  row.names = NULL
)

total_missing <- sum(is.na(df))
total_cells <- nrow(df) * ncol(df)
total_percent <- paste0(round(total_missing / total_cells * 100, 2), "%")

total_row <- data.frame(
  column = "Total",
  missing_count = total_missing,
  missing_percent = total_percent
)

missing_table <- rbind(missing_summary, total_row)
cat("\n===== Missing Values Summary Table =====\n")
print(missing_table, row.names = FALSE)

desc_table <- df %>%
  group_by(Category) %>%
  summarise(
    n      = n(),
    Mean   = round(mean(Profit_Margin), 2),
    SD     = round(sd(Profit_Margin), 2),
    SE     = round(sd(Profit_Margin) / sqrt(n()), 2),
    Median = round(median(Profit_Margin), 2),
    Min    = round(min(Profit_Margin), 2),
    Max    = round(max(Profit_Margin), 2),
    .groups = "drop"
  )

cat("\n===== Descriptive Statistics: Profit by Category =====\n")
print(as.data.frame(desc_table), row.names = FALSE)

anova_model <- aov(Profit_Margin ~ Category, data = df)
anova_raw   <- summary(anova_model)[[1]]

SS_between <- anova_raw[1, "Sum Sq"]
SS_total   <- sum(anova_raw[, "Sum Sq"])
eta_sq     <- SS_between / SS_total          # effect size

p_val <- anova_raw[1, "Pr(>F)"]

anova_table <- data.frame(
  Source = c("Between Groups (Category)", "Within Groups (Residuals)", "Total"),
  SS     = round(c(anova_raw[1, "Sum Sq"], anova_raw[2, "Sum Sq"], SS_total), 2),
  df     = c(anova_raw[1, "Df"], anova_raw[2, "Df"], sum(anova_raw[, "Df"])),
  MS     = c(round(anova_raw[1, "Mean Sq"], 2), round(anova_raw[2, "Mean Sq"], 2), NA),
  F      = c(round(anova_raw[1, "F value"], 3), NA, NA),
  p      = c(ifelse(p_val < 0.001, "<0.001", round(p_val, 4)), NA, NA),
  Eta_sq = c(round(eta_sq, 4), NA, NA)
)

cat("\n===== One-Way ANOVA Table =====\n")
print(anova_table, row.names = FALSE, na.print = "")

set.seed(123)
res_sample <- sample(residuals(anova_model), min(5000, nrow(df)))
shapiro    <- shapiro.test(res_sample)

bartlett <- bartlett.test(Profit_Margin ~ Category, data = df)
fligner  <- fligner.test(Profit_Margin ~ Category, data = df)

fmt_p <- function(p) ifelse(p < 0.001, "<0.001", as.character(round(p, 4)))

assumption_table <- data.frame(
  Assumption = c("Normality of residuals", "Equal variances", "Equal variances (robust)"),
  Test       = c("Shapiro-Wilk (n = 5000 sample)", "Bartlett", "Fligner-Killeen"),
  Statistic  = round(c(shapiro$statistic, bartlett$statistic, fligner$statistic), 3),
  p_value    = c(fmt_p(shapiro$p.value), fmt_p(bartlett$p.value), fmt_p(fligner$p.value)),
  Decision   = c(ifelse(shapiro$p.value  < 0.05, "Violated", "Met"),
                 ifelse(bartlett$p.value < 0.05, "Violated", "Met"),
                 ifelse(fligner$p.value  < 0.05, "Violated", "Met"))
)

cat("\n===== Assumption Checks =====\n")
print(assumption_table, row.names = FALSE)

welch <- oneway.test(Profit_Margin ~ Category, data = df, var.equal = FALSE)
kw    <- kruskal.test(Profit_Margin ~ Category, data = df)

robust_table <- data.frame(
  Test      = c("One-Way ANOVA (classic)", "Welch's ANOVA", "Kruskal-Wallis"),
  Statistic = round(c(anova_raw[1, "F value"], welch$statistic, kw$statistic), 3),
  df        = c(paste0(anova_raw[1, "Df"], ", ", anova_raw[2, "Df"]),
                paste0(welch$parameter[1], ", ", round(welch$parameter[2], 1)),
                kw$parameter),
  p_value   = c(fmt_p(p_val), fmt_p(welch$p.value), fmt_p(kw$p.value))
)

cat("\n===== Comparison of ANOVA Variants =====\n")
print(robust_table, row.names = FALSE)

tukey <- TukeyHSD(anova_model)
tukey_table <- as.data.frame(tukey$Category)
tukey_table$Comparison <- rownames(tukey_table)
tukey_table <- tukey_table %>%
  transmute(
    Comparison,
    Mean_Diff = round(diff, 2),
    Lower     = round(lwr, 2),
    Upper     = round(upr, 2),
    p_adj     = fmt_p(`p adj`),
    Significant = ifelse(`p adj` < 0.05, "Yes", "No")
  )

cat("\n===== Tukey HSD Post-hoc Test =====\n")
print(tukey_table, row.names = FALSE)

cat("\n===== Conclusion =====\n")
if (p_val < 0.05) {
  cat("p", ifelse(p_val < 0.001, "< 0.001", paste("=", round(p_val, 4))),
      "< 0.05: reject H0. Mean profit differs significantly across categories.\n")
} else {
  cat("p =", round(p_val, 4), ">= 0.05: fail to reject H0. No significant difference in mean profit.\n")
}
cat("Effect size (eta squared) =", round(eta_sq, 4), "\n")

prod <- df %>%
  group_by(Product_ID) %>%
  summarise(Sales = sum(Total_Amount), Profit = sum(Profit_Margin), .groups = "drop")

top_sales  <- prod %>% slice_max(Sales,  n = 10)
top_profit <- prod %>% slice_max(Profit, n = 10)

p1a <- ggplot(top_sales, aes(x = reorder(Product_ID, Sales), y = Sales)) +
  geom_col(fill = "steelblue") + coord_flip() +
  labs(title = "Top 10 Products by Sales", x = "Product ID", y = "Total sales")

p1b <- ggplot(top_profit, aes(x = reorder(Product_ID, Profit), y = Profit)) +
  geom_col(fill = "darkgreen") + coord_flip() +
  labs(title = "Top 10 Products by Profit", x = "Product ID", y = "Total profit")

chart1 <- p1a + p1b
print(chart1)
ggsave("chart1_top10_sales_vs_profit.png", chart1, width = 11, height = 5, dpi = 300)

cat("Products in BOTH top-10 lists:",
    length(intersect(top_sales$Product_ID, top_profit$Product_ID)), "of 10\n")

df$Discount_Group <- ifelse(df$Discount > 0, "With discount", "No discount")

disc_summary <- df %>%
  group_by(Discount_Group) %>%
  summarise(n = n(), Mean = mean(Profit_Margin),
            SE = sd(Profit_Margin) / sqrt(n()), .groups = "drop")

chart2a <- ggplot(disc_summary, aes(x = Discount_Group, y = Mean)) +
  geom_col(fill = "steelblue", width = 0.6) +
  geom_errorbar(aes(ymin = Mean - 1.96 * SE, ymax = Mean + 1.96 * SE), width = 0.15) +
  labs(title = "Discount vs No Discount",
       x = NULL, y = "Mean profit per order (95% CI)")

level_summary <- df %>%
  group_by(Discount) %>%
  summarise(Mean = mean(Profit_Margin),
            SE = sd(Profit_Margin) / sqrt(n()), .groups = "drop") %>%
  mutate(Level = factor(paste0(Discount * 100, "%"),
                        levels = paste0(sort(unique(Discount)) * 100, "%")))

chart2b <- ggplot(level_summary, aes(x = Level, y = Mean)) +
  geom_col(fill = "darkorange", width = 0.6) +
  geom_errorbar(aes(ymin = Mean - 1.96 * SE, ymax = Mean + 1.96 * SE), width = 0.15) +
  labs(title = "By Discount Level",
       x = "Discount", y = "Mean profit per order (95% CI)")

chart2 <- chart2a + chart2b
print(chart2)
ggsave("chart2_discount_vs_profit.png", chart2, width = 11, height = 5, dpi = 300)

return_rate <- df %>%
  group_by(Category) %>%
  summarise(Orders = n(), Returns = sum(Returned == "Yes"),
            Rate = Returns / Orders * 100, .groups = "drop")

chart3 <- ggplot(return_rate, aes(x = reorder(Category, Rate), y = Rate)) +
  geom_col(fill = "firebrick") + coord_flip() +
  geom_text(aes(label = paste0(round(Rate, 1), "%")), hjust = -0.1) +
  expand_limits(y = max(return_rate$Rate) * 1.15) +
  labs(title = "Return Rate by Category", x = NULL, y = "Return rate (%)")

print(chart3)
ggsave("chart3_return_rate_by_category.png", chart3, width = 7, height = 5, dpi = 300)