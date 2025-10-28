## 0. 载入包 ----------------------------------------------------------
library(ggplot2)
library(dplyr)
library(tidyr)

## 1. 造一个演示数据 --------------------------------------------------
set.seed(123)
df <- data.frame(
  group = rep(c("A","B"), each = 200),
  value = c(rnorm(200, mean = 10, sd = 2),
            rnorm(200, mean = 13, sd = 2.5))
)

## 2. 计算分位数 -------------------------------------------------------
quantiles <- df %>%
  group_by(group) %>%
  summarise(
    Q1 = quantile(value, 0.25),
    median = quantile(value, 0.5),
    Q3 = quantile(value, 0.75)
  ) %>%
  pivot_longer(
    cols = c(Q1, median, Q3),
    names_to = "quartile",
    values_to = "y"
  )

## 3. 提取小提琴密度数据 ----------------------------------------------
p <- ggplot(df, aes(x = group, y = value)) +
  geom_violin(
    fill = NA, colour = "#1f77b4", linewidth = 0.8,
    scale = "area", trim = TRUE
  )
gb <- ggplot_build(p)
violin_data <- gb$data[[1]]

## 4. 计算每个分位数线的宽度 ------------------------------------------
scale_factor <- 0.9  # 缩放因子，调小一点让线段略小于小提琴宽度
quantiles <- quantiles %>%
  mutate(
    x_num = as.numeric(factor(group))
  )

# 对每个分位数，找到y最近的密度点，取其violinwidth
quantiles <- quantiles %>%
  rowwise() %>%
  mutate(
    width = {
      vd <- violin_data[violin_data$group == x_num, ]
      vd <- vd[which.min(abs(vd$y - y)), ]
      vd$violinwidth
    },
    x = x_num - width/2 * scale_factor,
    xend = x_num + width/2 * scale_factor
  ) %>%
  ungroup()

## 5. 真正画图 --------------------------------------------------------
ggplot(df, aes(x = group, y = value)) +
  geom_violin(
    fill = NA, colour = "#1f77b4", linewidth = 0.8,
    scale = "area", trim = TRUE
  ) +
  geom_segment(
    data = quantiles,
    aes(x = x, xend = xend, y = y, yend = y, linetype = quartile),
    linewidth = 1.1, colour = "#d62728"
  ) +
  scale_linetype_manual(
    name = NULL,
    values = c("Q1" = "dashed", "median" = "solid", "Q3" = "dashed"),
    labels = c("Q1" = "Q1 (25%)", "median" = "Median (50%)", "Q3" = "Q3 (75%)"),
    guide  = guide_legend(reverse = TRUE, override.aes = list(size = 1))
  ) +
  theme_minimal(base_size = 14) +
  labs(y = "value", x = "group")