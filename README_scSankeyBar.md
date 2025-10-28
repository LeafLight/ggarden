scSankeyBar
===========

Single-file helper to draw stacked bar charts with "sankey"-style ribbons between adjacent groups.

Files
- `scSankeyBar.R` - the single-file script containing `scSankeyBar()` and a small example that saves `scSankeyBar_example.png` when sourced.

Quick usage
1. Source the file (local or raw gist URL):

```r
source("/path/to/scSankeyBar.R")
# or from raw gist URL:
# source("https://gist.githubusercontent.com/USER/GIST_ID/raw/scSankeyBar.R")

# if you have a Seurat-like object with @meta.data
p <- scSankeyBar(sobj, group = "group", celltype = "celltype")
print(p)
```

Notes
- The function accepts either a Seurat-like S4 object with a `meta.data` slot or a plain `data.frame` with columns named as `group` and `celltype`.
- Dependencies: `ggplot2`, `tidyr`, `reshape2` (these are checked at runtime and an informative error is raised if missing).

Example output

Below are example renders produced by the script when sourced locally. The images are included in this folder and referenced by relative path so they appear on the README page.

![scSankeyBar example (raw)](scSankeyBar_example_raw.png)

![scSankeyBar example (ggprism + Set1)](scSankeyBar_example_prism.png)

Troubleshooting / Debugging
- If you source the file and don't get the example PNG, check for error messages; run `Rscript scSankeyBar.R` in the same directory to execute the example and produce `scSankeyBar_example_raw.png` and `scSankeyBar_example_prism.png`.
- If some groups have zero cells, the function handles missing columns by treating them as zeros.

License
- Add a LICENSE file (e.g. MIT) when publishing if you want to specify reuse terms.
