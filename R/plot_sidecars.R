# The image files of a figure. The love plot and the forest plot write them.

#' Save a ggplot to a PNG (300 dpi) and a vector PDF, returning both paths.
#' @noRd
.save_plot_sidecars <- function(p, width, height, img_dir, basename) {
  dir.create(img_dir, showWarnings = FALSE, recursive = TRUE)
  png_path <- file.path(img_dir, paste0(basename, ".png"))
  pdf_path <- file.path(img_dir, paste0(basename, ".pdf"))
  ggplot2::ggsave(
    png_path,
    p,
    width = width,
    height = height,
    dpi = 300,
    bg = "white",
    limitsize = FALSE
  )
  pdf_device <- if (capabilities("cairo")) grDevices::cairo_pdf else "pdf"
  ggplot2::ggsave(
    pdf_path,
    p,
    width = width,
    height = height,
    device = pdf_device,
    limitsize = FALSE
  )
  return(list(png = png_path, pdf = pdf_path))
}
