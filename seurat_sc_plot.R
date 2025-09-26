#!/bin/R
#-*-coding:UTF-8-*-
#Author: LeafLight
#Date: 2025-09-26 17:35:54
#---
scSankeyBar <- function(sobj,
                      group,
                      celltype,
                      celltype_order = NULL,
                      bar_width      = 0.5,
                      ribbon_gap     = 0,
                      ribbon_alpha   = 0.35,
                      palette        = NULL) {

  # ---- 0. 依赖检查 ----
  if (!requireNamespace("ggplot2", quietly = TRUE))
    stop("ggplot2 required.")
  if (!requireNamespace("dplyr", quietly = TRUE))
    stop("dplyr required.")
  if (!requireNamespace("tidyr", quietly = TRUE))
    stop("tidyr required.")
  if (!requireNamespace("reshape2", quietly = TRUE))
    stop("reshape2 required.")

  # ---- 1. 计算百分比 ----
  meta <- sobj@meta.data |>
    as.data.frame() |>
    dplyr::select(all_of(c(group, celltype))) |>
    dplyr::group_by(!!sym(group), !!sym(celltype)) |>
    dplyr::summarise(count = n(), .groups = "drop") |>
    dplyr::group_by(!!sym(group)) |>
    dplyr::mutate(relative_freq = count / sum(count)) |>
    dplyr::ungroup()

  gr_lev <- unique(meta[[group]])   # 保持原始顺序
  n_grp  <- length(gr_lev)
  if (n_grp < 2) stop("至少需要 2 个分组才能画流带。")

  # ---- 2. 细胞类型排序：外部给就按外部，不给保持原序 ----
  if (is.null(celltype_order)) {
    lvls <- unique(meta[[celltype]])
  } else {
    lvls <- intersect(celltype_order, unique(meta[[celltype]]))
    if (length(lvls) == 0)
      stop("celltype_order 里没有有效细胞类型。")
  }
  meta[[celltype]] <- factor(meta[[celltype]], levels = lvls)

  # ---- 3. 宽表 + 累积百分比 ----
  wide <- meta |>
    dplyr::arrange(!!sym(celltype)) |>
    tidyr::pivot_wider(names_from = !!sym(group),
                       values_from = relative_freq,
                       names_prefix = "rf_")

  # ---- 4. 流带节点 x 坐标 ----
  node <- function(i, side)
    i + switch(side,
               left  = -bar_width/2 - ribbon_gap/2,
               right =  bar_width/2 + ribbon_gap/2)

  ribbon_nodes <- data.frame(
    idx = seq_len(2 * n_grp),
    x   = c(rbind(node(seq_len(n_grp), "right"),
            node(seq_len(n_grp), "left")))
  )

  # ---- 5. 拼矩阵：每对相邻组 2 行（左右边界） ----
  mat <- matrix(0, nrow = 2 * n_grp, ncol = nrow(wide))
  for (i in seq_len(n_grp)) {
    mat[2*i - 1, ] <- mat[2*i, ] <- wide[[paste0("rf_", gr_lev[i])]]
  }

  ribbon_df <- reshape2::melt(mat) |>
    setNames(c("idx", "var", "value")) |>
    dplyr::mutate(x = ribbon_nodes$x[idx],
                  celltype = factor(wide[[celltype]][var], levels = lvls))

  # ---- 6. 配色 ----
  if (is.null(palette)) {
    n <- length(unique(meta[[celltype]]))
    palette <- grDevices::colorRampPalette(c("#b3d4e9", "#1f77b4"))(n) |>
      setNames(sort(unique(meta[[celltype]])))
  }

  # ---- 7. 画图 ----
  ggplot(meta,
         aes_string(x = group, y = "relative_freq", fill = celltype)) +
    geom_bar(stat = "identity", width = bar_width, color = NA) +
    geom_area(data = ribbon_df,
              aes(x = x, y = value, fill = celltype),
              alpha = ribbon_alpha, color = NA, show.legend = FALSE) +
    scale_fill_manual(values = palette) +
    labs(x = NULL, y = NULL) +
    theme_minimal(base_size = 14)
}
