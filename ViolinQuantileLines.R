#' Add quantile lines to violin plot, with width matching violin at each quantile
#'
#' @param p ggplot object with geom_violin
#' @param data Data frame used for plotting
#' @param x Name of x variable (grouping)
#' @param y Name of y variable (numeric)
#' @param quantiles Numeric vector of quantiles (default: c(0.25, 0.5, 0.75))
#' @param scale_factor Numeric, shrink the quantile line width (default: 0.9)
#' @param colour Line color
#' @param linewidth Line width
#' @param linetypes Named vector for linetype mapping (e.g. c(Q1 = "dashed", median = "solid", Q3 = "dashed"))
#' @return ggplot object with quantile lines added
#' @export
add_violin_quantile_lines <- function(
  p, data, x, y,
  quantiles = c(0.25, 0.5, 0.75),
  scale_factor = 0.85,
  colour = "#d62728",
  linewidth = 1.1,
  linetypes = c(Q1 = "dashed", median = "solid", Q3 = "dashed")
) {
  requireNamespace("dplyr"); requireNamespace("tidyr")
  # 1. 计算分位数
  quantile_df <- data %>%
    dplyr::group_by(.data[[x]]) %>%
    dplyr::summarise(
      Q1 = stats::quantile(.data[[y]], 0.25),
      median = stats::quantile(.data[[y]], 0.5),
      Q3 = stats::quantile(.data[[y]], 0.75)
    ) %>%
    tidyr::pivot_longer(
      cols = c(Q1, median, Q3),
      names_to = "quartile",
      values_to = "y"
    )

  # 2. 提取小提琴密度数据
  gb <- ggplot2::ggplot_build(p)
  violin_data <- gb$data[[which(sapply(gb$plot$layers, function(l) inherits(l$geom, "GeomViolin")))[1]]]

  # 3. 计算每个分位数线的宽度
  # 保证x_num和violin_data$group编码一致
  quantile_df <- quantile_df %>%
    mutate(x_num = as.numeric(factor(.data[[x]], levels = unique(df[[x]])))) %>%
    rowwise() %>%
    mutate(
      width = {
        vd <- violin_data[violin_data$group == x_num, ]
        # 用插值法获得分位数y处的宽度
        if (nrow(vd) == 0) NA_real_ else {
          width <- approx(vd$y, vd$violinwidth, xout = y, rule = 2)$y
          if (is.na(width)) NA_real_ else width
        }
      },
      x = x_num - width/2 * scale_factor,
      xend = x_num + width/2 * scale_factor
    ) %>%
    ungroup()

  # 4. 添加分位线
  p +
    ggplot2::geom_segment(
      data = quantile_df,
      ggplot2::aes(x = x, xend = xend, y = y, yend = y, linetype = quartile),
      linewidth = linewidth, colour = colour
    ) +
    ggplot2::scale_linetype_manual(
      name = NULL,
      values = linetypes,
      labels = c(Q1 = "Q1 (25%)", median = "Median (50%)", Q3 = "Q3 (75%)"),
      guide  = ggplot2::guide_legend(reverse = TRUE, override.aes = list(size = 1))
    )
}

# 用法示例：
# p <- ggplot(df, aes(x = group, y = value)) + geom_violin()
# add_violin_quantile_lines(p, df, x = "group", y = "value")
