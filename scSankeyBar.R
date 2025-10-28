# scSankeyBar.R
# scSankeyBar: draw stacked bars + ribbon "sankey" between adjacent groups
#
# Single-file, self-contained version suitable for publishing as a gist.
# Usage:
#   source("scSankeyBar.R")
#   p <- scSankeyBar(sobj, group = "group", celltype = "celltype")
#   print(p)
#
# Dependencies: ggplot2, dplyr, tidyr, reshape2

# Suppress R CMD check / lintr NOTES about non-standard-evaluation variables
if (getRversion() >= "2.15.1") utils::globalVariables(c("count", "relative_freq", "idx", "x", "value"))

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
    dplyr::select(dplyr::all_of(c(group, celltype))) |>
    dplyr::group_by(!!rlang::sym(group), !!rlang::sym(celltype)) |>
    dplyr::summarise(count = n(), .groups = "drop") |>
    dplyr::group_by(!!rlang::sym(group)) |>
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
    dplyr::arrange(!!rlang::sym(celltype)) |>
    tidyr::pivot_wider(names_from = !!rlang::sym(group),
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
  ggplot2::ggplot(meta,
         ggplot2::aes_string(x = group, y = "relative_freq", fill = celltype)) +
    ggplot2::geom_bar(stat = "identity", width = bar_width, color = NA) +
    ggplot2::geom_area(data = ribbon_df,
              ggplot2::aes(x = x, y = value, fill = celltype),
              alpha = ribbon_alpha, color = NA, show.legend = FALSE) +
    ggplot2::scale_fill_manual(values = palette) +
    ggplot2::labs(x = NULL, y = NULL) +
    ggplot2::theme_minimal(base_size = 14)
}


# ------------------ Example / test (runs when file is sourced interactively) ------------------
if (identical(environment(), globalenv()) && sys.nframe() == 0) {
  # only run when sourced at top-level interactive-like session
  try({
    if (requireNamespace("ggplot2", quietly = TRUE)) {
      # create example data and a minimal S4 object that has a slot meta.data
      df <- data.frame(
        group = rep(c("A","B","C"), each = 100),
        celltype = sample(c("T","B","Myeloid","NK"), 300, replace = TRUE),
        stringsAsFactors = FALSE
      )

      # minimal S4 class to mimic Seurat-like object
      if (!methods::isClass("FakeSeurat")) {
        methods::setClass("FakeSeurat", slots = c(meta.data = "data.frame"))
      }
      sobj <- methods::new("FakeSeurat", meta.data = df)

      p <- scSankeyBar(sobj, group = "group", celltype = "celltype")
      # save example plot to file
      ggplot2::ggsave(filename = "scSankeyBar_example_raw.png", plot = p, width = 5, height = 4)
      message("Example plot saved to scSankeyBar_example_raw.png")
      # with palette and ggprism theme
      p <- p + ggprism::theme_prism() + scale_fill_brewer(palette = "Set1")
      ggplot2::ggsave(filename = "scSankeyBar_example_prism.png", plot = p, width = 5, height = 4)
      message("Example plot saved to scSankeyBar_example_prism.png")
    }
  }, silent = TRUE)
}
