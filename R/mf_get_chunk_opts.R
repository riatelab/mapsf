#' @title Get map chunk options for reports
#' @description
#' Based on [mf_get_ratio], this function outputs code chunks for reports
#' (*.Rmd, *.qmd) with appropriate dimension settings.
#'
#' @param x object of class `sf`, `sfc` or `SpatRaster`
#' @param width width of the figure (inches), use only one of width or height
#' @param height height of the figure (inches), use only one of width or height
#' @param expandBB 	expansion of the map area in each direction
#' (bottom, left, top, right). The expansion is expressed as a share of x
#' width (for left and right values) or a share of x height
#' (for bottom and top values).
#' @param theme theme used for the map
#' @param include_lib whether to add a `library("mapsf")` statement or not
#' @param include_theme whether to add a `mf_theme()` call or not
#' (1st value) and theme setting (second value)
#'
#' @returns Nothing is returned. A code chunk with options is displayed in the
#' console.
#' @export
#'
#' @examples
#' mtq <- mf_get_mtq()
#' mf_get_chunk_opts(
#'   x = mtq,
#'   width = 6,
#'   expandBB = c(0, 0.5, 0, 0),
#'   theme = "base",
#'   include_theme = TRUE,
#'   include_lib = TRUE
#' )
mf_get_chunk_opts <- function(x,
                              width = 7,
                              height,
                              expandBB = rep(0, 4),
                              theme = "base",
                              include_theme = FALSE,
                              include_lib = FALSE) {
  v <- mf_get_ratio(
    x = x,
    width = width,
    height = height,
    expandBB = expandBB,
    theme = theme
  )

  # messages
  if (isTRUE(include_theme)) {
    theme <- deparse(substitute(theme))
    th <- paste0("mf_theme(", theme, ")\n")
    th_msg <- ""
  } else {
    th <- ""
    th_msg <- "Do not forget to set the map theme in this chunk or before.\n"
  }
  if (isTRUE(include_lib)) {
    lib <- paste0("library(mapsf)\n")
    lib_msg <- ""
  } else {
    lib_msg <- "Do not forget to load mapsf with `library(mapsf)`.\n"
    lib <- ""
  }
  data_msg <- paste0(
    "Do not forget to compute or import '",
    x,
    "' before using it in this chunk.\n"
  )
  copy_msg <- "You can copy and paste the following code chunk:"
  msg <- paste0(lib_msg, th_msg, data_msg, copy_msg)

  # code chunk
  if (identical(expandBB, rep(0, 4))) {
    expandBB <- ""
  } else {
    expandBB <- paste0(", expandBB = ", deparse(substitute(expandBB)))
  }
  x <- deparse(substitute(x))

  # output
  message(msg)
  cat(
    paste0(
      "```{r}\n",
      "#| fig-width: " , v[1], "\n",
      "#| fig-height: ", v[2], "\n",
      lib,
      th,
      "mf_map(..., extent = ", x, expandBB, ")\n",
      "```"
    )
  )
  return(invisible(NULL))
}
