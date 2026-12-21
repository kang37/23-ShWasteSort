# Re-export manuscript figures from the existing plotting scripts as
# print-quality TIFF files (ragg, LZW-compressed, Unicode-safe). No plotting
# code is duplicated: ggsave() is masked while the given scripts are sourced,
# so every PDF/PNG ggsave() call inside them also writes a TIFF into
# data_proc/figures_highres/. Resolution is chosen so the image is about
# 7480 px wide (Elsevier's minimum for a full-page line drawing), capped at
# 600 dpi.
#
# Usage (from the project root):
#   FIG_PATTERN="adjusted_bi_pbc_forest" Rscript export_figures_highres.R habitual_behavior_correlation.R
#   Rscript export_figures_highres.R pls_model_path_columns_plot.R
# FIG_PATTERN (optional regex) restricts which figure basenames are exported.
# FIG_FONT (optional) sets the font family, default "Arial".
# Requires the 'ragg' package.

library(ggplot2)

scripts <- commandArgs(trailingOnly = TRUE)
stopifnot(length(scripts) > 0, all(file.exists(scripts)))
fig_dir <- file.path("data_proc", "figures_highres")
dir.create(fig_dir, showWarnings = FALSE, recursive = TRUE)
fig_pattern <- Sys.getenv("FIG_PATTERN", unset = ".")
# Font with the arrow glyph used in path labels; ragg does not fall back to
# another font for missing glyphs.
fig_font <- Sys.getenv("FIG_FONT", unset = "Arial")

ggsave <- function(filename, plot = ggplot2::last_plot(), ...) {
  base <- tools::file_path_sans_ext(basename(filename))
  if (grepl("\\.(pdf|png)$", filename) && grepl(fig_pattern, base)) {
    dots <- list(...)
    width <- if (is.null(dots$width)) 7 else dots$width
    dpi <- min(600, ceiling(7480 / width))
    dots$dpi <- NULL
    dots$device <- NULL
    tiff_plot <- plot + theme(text = element_text(family = fig_font))
    do.call(ggplot2::ggsave, c(list(
      filename = file.path(fig_dir, paste0(base, ".tiff")),
      plot = tiff_plot, device = ragg::agg_tiff, dpi = dpi,
      compression = "lzw"
    ), dots))
    message("Exported: ", base, " (", dpi, " dpi)")
  }
  ggplot2::ggsave(filename = filename, plot = plot, ...)
}

for (s in scripts) source(s, echo = FALSE, encoding = "UTF-8")
