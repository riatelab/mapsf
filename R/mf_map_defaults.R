#' @title Get mf_map default values
#' @description The list of relevant arguments and their default values for
#' each map type and geometry type is displayed by this function.
#' @param type map type (see [mf_map])
#' @param geom_type geometry type. One of "POINT", "LINE" or "POLYGON"
#' @returns A named list of the relevant arguments and their default values is
#' returned.
#' @export
#' @examples
#' mf_get_defaults("base", "POINT")
mf_get_defaults <- function(type, geom_type) {
  if (type == "base") {
    if (geom_type == "POINT") {
      dv <- list(
        col = getOption("mapsf.highlight"),
        border = getOption("mapsf.foreground"),
        alpha = NULL,
        cex = 1,
        pch = 20,
        lwd = .7,
        add = NULL,
        extent = NULL,
        bg = getOption("mapsf.background"),
        expandBB = rep(0, 4)
      )
    }
    if (geom_type == "LINE") {
      dv <- list(
        col = getOption("mapsf.highlight"),
        alpha = NULL,
        lwd = .7,
        lty = 1,
        add = NULL,
        extent = NULL,
        bg = getOption("mapsf.background"),
        expandBB = rep(0, 4)
      )
    }
    if (geom_type == "POLYGON") {
      dv <- list(
        col = getOption("mapsf.foreground"),
        border = getOption("mapsf.highlight"),
        alpha = NULL,
        lwd = .7,
        lty = 1,
        add = NULL,
        extent = NULL,
        bg = getOption("mapsf.background"),
        expandBB = rep(0, 4)
      )
    }
  }
  if (type == "prop") {
    if (geom_type %in% c("POINT", "POLYGON")) {
      dv <- list(
        inches = 0.3,
        val_max = NULL,
        symbol = "circle",
        col = getOption("mapsf.highlight"),
        alpha = NULL,
        border = getOption("mapsf.background"),
        lwd = .7,
        extent = NULL,
        bg = getOption("mapsf.background"),
        expandBB = rep(0, 4),
        leg_pos = "auto",
        leg_title = "auto",
        leg_title_cex = .8,
        leg_val_cex = .6,
        leg_val_rnd = 0,
        leg_val_dec = ".",
        leg_val_big = "",
        leg_frame = FALSE,
        leg_frame_border = getOption("mapsf.foreground"),
        leg_horiz = FALSE,
        leg_adj = c(0, 0),
        leg_fg = getOption("mapsf.highlight"),
        leg_bg = getOption("mapsf.foreground"),
        leg_size = 1,
        add = NULL
      )
    }
    if (geom_type == "LINE") {
      dv <- list(
        val_max = NULL,
        lwd_max = 20,
        col = getOption("mapsf.highlight"),
        alpha = NULL,
        extent = NULL,
        bg = getOption("mapsf.background"),
        expandBB = rep(0, 4),
        leg_pos = "auto",
        leg_title = "auto",
        leg_title_cex = .8,
        leg_val_cex = .6,
        leg_val_rnd = 0,
        leg_val_dec = ".",
        leg_val_big = "",
        leg_frame = FALSE,
        leg_frame_border = getOption("mapsf.foreground"),
        leg_adj = c(0, 0),
        leg_fg = getOption("mapsf.highlight"),
        leg_bg = getOption("mapsf.foreground"),
        leg_size = 1,
        add = NULL
      )
    }
  }
  if (type == "choro") {
    if (geom_type == "POINT") {
      dv <- list(
        pal = getOption("mapsf.pal_seq"),
        alpha = NULL,
        rev = FALSE,
        breaks = "quantile",
        nbreaks = "auto",
        border = getOption("mapsf.highlight"),
        pch = 21,
        cex = 2,
        lwd = .7,
        col_na = "white",
        extent = NULL,
        bg = getOption("mapsf.background"),
        expandBB = rep(0, 4),
        leg_pos = "auto",
        leg_title = "auto",
        leg_title_cex = .8,
        leg_val_cex = .6,
        leg_val_rnd = 0,
        leg_val_dec = ".",
        leg_val_big = "",
        leg_no_data = "No data",
        leg_frame = FALSE,
        leg_horiz = FALSE,
        leg_adj = c(0, 0),
        leg_size = 1,
        leg_box_cex = c(1, 1),
        leg_fg = getOption("mapsf.highlight"),
        leg_bg = getOption("mapsf.foreground"),
        leg_frame_border = getOption("mapsf.foreground"),
        add = NULL
      )
    }
    if (geom_type == "LINE") {
      dv <- list(
        pal = getOption("mapsf.pal_seq"),
        alpha = NULL,
        rev = FALSE,
        breaks = "quantile",
        nbreaks = "auto",
        lwd = .7,
        col_na = "white",
        extent = NULL,
        bg = getOption("mapsf.background"),
        expandBB = rep(0, 4),
        leg_pos = "auto",
        leg_title = "auto",
        leg_title_cex = .8,
        leg_val_cex = .6,
        leg_val_rnd = 0,
        leg_val_dec = ".",
        leg_val_big = "",
        leg_no_data = "No data",
        leg_frame = FALSE,
        leg_horiz = FALSE,
        leg_adj = c(0, 0),
        leg_size = 1,
        leg_box_cex = c(1, 1),
        leg_fg = getOption("mapsf.highlight"),
        leg_bg = getOption("mapsf.foreground"),
        leg_frame_border = getOption("mapsf.foreground"),
        add = NULL
      )
    }
    if (geom_type == "POLYGON") {
      dv <- list(
        pal = getOption("mapsf.pal_seq"),
        alpha = NULL,
        rev = FALSE,
        breaks = "quantile",
        nbreaks = "auto",
        border = getOption("mapsf.highlight"),
        lwd = .7,
        col_na = "white",
        extent = NULL,
        bg = getOption("mapsf.background"),
        expandBB = rep(0, 4),
        leg_pos = "auto",
        leg_title = "auto",
        leg_title_cex = .8,
        leg_val_cex = .6,
        leg_val_rnd = 0,
        leg_val_dec = ".",
        leg_val_big = "",
        leg_no_data = "No data",
        leg_frame = FALSE,
        leg_horiz = FALSE,
        leg_adj = c(0, 0),
        leg_size = 1,
        leg_box_cex = c(1, 1),
        leg_box_border = getOption("mapsf.highlight"),
        leg_fg = getOption("mapsf.highlight"),
        leg_bg = getOption("mapsf.foreground"),
        leg_frame_border = getOption("mapsf.foreground"),
        add = NULL
      )
    }
  }
  if (type == "typo") {
    if (geom_type == "POINT") {
      dv <- list(
        pal = getOption("mapsf.pal_quali"),
        alpha = NULL,
        rev = FALSE,
        val_order = NULL,
        border = getOption("mapsf.background"),
        pch = 21,
        cex = 2,
        lwd = .7,
        col_na = "white",
        extent = NULL,
        bg = getOption("mapsf.background"),
        expandBB = rep(0, 4),
        leg_pos = "auto",
        leg_title = "auto",
        leg_title_cex = .8,
        leg_val_cex = .6,
        leg_no_data = "No data",
        leg_frame = FALSE,
        leg_frame_border = getOption("mapsf.foreground"),
        leg_adj = c(0, 0),
        leg_size = 1,
        leg_fg = getOption("mapsf.highlight"),
        leg_bg = getOption("mapsf.foreground"),
        add = NULL
      )
    }
    if (geom_type == "LINE") {
      dv <- list(
        pal = getOption("mapsf.pal_quali"),
        alpha = NULL,
        rev = FALSE,
        val_order = NULL,
        lwd = .7,
        col_na = "white",
        extent = NULL,
        bg = getOption("mapsf.background"),
        expandBB = rep(0, 4),
        leg_pos = "auto",
        leg_title = "auto",
        leg_title_cex = .8,
        leg_val_cex = .6,
        leg_no_data = "No data",
        leg_frame = FALSE,
        leg_frame_border = getOption("mapsf.foreground"),
        leg_adj = c(0, 0),
        leg_size = 1,
        leg_fg = getOption("mapsf.highlight"),
        leg_bg = getOption("mapsf.foreground"),
        add = NULL
      )
    }
    if (geom_type == "POLYGON") {
      dv <- list(
        pal = getOption("mapsf.pal_quali"),
        alpha = NULL,
        rev = FALSE,
        val_order = NULL,
        border = getOption("mapsf.highlight"),
        lwd = .7,
        col_na = "white",
        extent = NULL,
        bg = getOption("mapsf.background"),
        expandBB = rep(0, 4),
        leg_pos = "auto",
        leg_title = "auto",
        leg_title_cex = .8,
        leg_val_cex = .6,
        leg_no_data = "No data",
        leg_frame = FALSE,
        leg_frame_border = getOption("mapsf.foreground"),
        leg_adj = c(0, 0),
        leg_size = 1,
        leg_box_cex = c(1, 1),
        leg_box_border = getOption("mapsf.highlight"),
        leg_fg = getOption("mapsf.highlight"),
        leg_bg = getOption("mapsf.foreground"),
        add = NULL
      )
    }
  }
  if (type == "prop_choro") {
    if (geom_type %in% c("POINT", "POLYGON")) {
      dv <- list(
        inches = 0.3,
        val_max = NULL,
        symbol = "circle",
        pal = getOption("mapsf.pal_seq"),
        alpha = NULL,
        rev = FALSE,
        breaks = "quantile",
        nbreaks = "auto",
        border = getOption("mapsf.background"),
        lwd = .7,
        col_na = "white",
        extent = NULL,
        bg = getOption("mapsf.background"),
        expandBB = rep(0, 4),
        leg_pos = "auto",
        leg_title = "auto",
        leg_title_cex = .8,
        leg_val_cex = .6,
        leg_val_rnd = c(0, 2),
        leg_val_dec = ".",
        leg_val_big = "",
        leg_no_data = "No data",
        leg_frame = FALSE,
        leg_frame_border = getOption("mapsf.foreground"),
        leg_horiz = c(FALSE, FALSE),
        leg_adj = c(0, 0),
        leg_fg = getOption("mapsf.highlight"),
        leg_bg = getOption("mapsf.foreground"),
        leg_size = 1,
        add = NULL
      )
    }
    if (geom_type == "LINE") {
      stop("This map type is not available for lines.", call. = FALSE)
    }
  }
  if (type == "prop_typo") {
    if (geom_type == "LINE") {
      dv <- list(
        val_max = NULL,
        pal = getOption("mapsf.pal_quali"),
        alpha = NULL,
        rev = FALSE,
        val_order = NULL,
        lwd_max = 15,
        col_na = "white",
        extent = NULL,
        bg = getOption("mapsf.background"),
        expandBB = rep(0, 4),
        leg_pos = "auto",
        leg_title = "auto",
        leg_title_cex = .8,
        leg_val_cex = .6,
        leg_val_rnd = 0,
        leg_val_dec = ".",
        leg_val_big = "",
        leg_no_data = "No data",
        leg_frame = FALSE,
        leg_frame_border = getOption("mapsf.foreground"),
        leg_horiz = FALSE,
        leg_adj = c(0, 0),
        leg_fg = getOption("mapsf.highlight"),
        leg_bg = getOption("mapsf.foreground"),
        leg_size = 1,
        leg_box_cex = c(1, 1),
        add = NULL
      )
    }
    if (geom_type %in% c("POINT", "POLYGON")) {
      dv <- list(
        inches = 0.3,
        val_max = NULL,
        symbol = "circle",
        pal = getOption("mapsf.pal_quali"),
        alpha = NULL,
        rev = FALSE,
        val_order = NULL,
        border = getOption("mapsf.background"),
        lwd = .7,
        col_na = "white",
        extent = NULL,
        bg = getOption("mapsf.background"),
        expandBB = rep(0, 4),
        leg_pos = "auto",
        leg_title = "auto",
        leg_title_cex = .8,
        leg_val_cex = .6,
        leg_val_rnd = 0,
        leg_val_dec = ".",
        leg_val_big = "",
        leg_no_data = "No data",
        leg_frame = FALSE,
        leg_frame_border = getOption("mapsf.foreground"),
        leg_horiz = FALSE,
        leg_adj = c(0, 0),
        leg_fg = getOption("mapsf.highlight"),
        leg_bg = getOption("mapsf.foreground"),
        leg_size = 1,
        leg_box_cex = c(1, 1),
        add = NULL
      )
    }
  }
  if (type == "grad") {
    if (geom_type == "LINE") {
      dv <- list(
        breaks = "quantile",
        nbreaks = 3,
        col = getOption("mapsf.highlight"),
        alpha = NULL,
        lwd = NULL,
        extent = NULL,
        bg = getOption("mapsf.background"),
        expandBB = rep(0, 4),
        leg_pos = "auto",
        leg_title = "auto",
        leg_title_cex = .8,
        leg_val_cex = .6,
        leg_val_rnd = 0,
        leg_val_dec = ".",
        leg_val_big = "",
        leg_frame = FALSE,
        leg_frame_border = getOption("mapsf.foreground"),
        leg_adj = c(0, 0),
        leg_size = 1,
        leg_box_cex = c(1, 1),
        leg_fg = getOption("mapsf.highlight"),
        leg_bg = getOption("mapsf.foreground"),
        add = NULL
      )
    }
    if (geom_type %in% c("POINT", "POLYGON")) {
      dv <- list(
        breaks = "quantile",
        nbreaks = 3,
        col = getOption("mapsf.highlight"),
        alpha = NULL,
        border = getOption("mapsf.background"),
        pch = 21,
        cex = NULL,
        lwd = .7,
        extent = NULL,
        bg = getOption("mapsf.background"),
        expandBB = rep(0, 4),
        leg_pos = "auto",
        leg_title = "auto",
        leg_title_cex = .8,
        leg_val_cex = .6,
        leg_val_rnd = 0,
        leg_val_dec = ".",
        leg_val_big = "",
        leg_frame = FALSE,
        leg_frame_border = getOption("mapsf.foreground"),
        leg_adj = c(0, 0),
        leg_size = 1,
        leg_box_cex = c(1, 1),
        leg_fg = getOption("mapsf.highlight"),
        leg_bg = getOption("mapsf.foreground"),
        add = NULL
      )
    }
  }
  if (type == "symb") {
    if (geom_type %in% c("POINT", "POLYGON")) {
      dv <- list(
        pal = getOption("mapsf.pal_quali"),
        alpha = NULL,
        rev = FALSE,
        border = getOption("mapsf.background"),
        pch = c(21:25, 0:20, 32:127),
        cex = 2,
        lwd = .7,
        col_na = "grey",
        pch_na = 4,
        cex_na = 1,
        val_order = NULL,
        extent = NULL,
        bg = getOption("mapsf.background"),
        expandBB = rep(0, 4),
        leg_pos = "auto",
        leg_title = "auto",
        leg_title_cex = .8,
        leg_val_cex = .6,
        leg_no_data = "No data",
        leg_frame = FALSE,
        leg_frame_border = getOption("mapsf.foreground"),
        leg_adj = c(0, 0),
        leg_fg = getOption("mapsf.highlight"),
        leg_bg = getOption("mapsf.foreground"),
        leg_size = 1,
        add = NULL
      )
    }
    if (geom_type == "LINE") {
      stop("This map type is not available for lines.", call. = FALSE)
    }
  }
  if (type == "symb_choro") {
    if (geom_type %in% c("POINT", "POLYGON")) {
      dv <- list(
        pal = getOption("mapsf.pal_seq"),
        alpha = NULL,
        rev = FALSE,
        breaks = "quantile",
        nbreaks = "auto",
        border = getOption("mapsf.background"),
        pch = c(21:25, 0:20, 32:127),
        cex = 2,
        lwd = .7,
        pch_na = 4,
        cex_na = 1,
        col_na = "white",
        val_order = NULL,
        extent = NULL,
        bg = getOption("mapsf.background"),
        expandBB = rep(0, 4),
        leg_pos = "auto",
        leg_title = "auto",
        leg_title_cex = .8,
        leg_val_cex = .6,
        leg_val_rnd = 2,
        leg_val_dec = ".",
        leg_val_big = "",
        leg_no_data = c("No data", "No data"),
        leg_frame = FALSE,
        leg_frame_border = getOption("mapsf.foreground"),
        leg_horiz = FALSE,
        leg_adj = c(0, 0),
        leg_fg = getOption("mapsf.highlight"),
        leg_bg = getOption("mapsf.foreground"),
        leg_size = 1,
        leg_box_border = getOption("mapsf.highlight"),
        leg_box_cex = c(1, 1),
        add = NULL
      )
    }
    if (geom_type == "LINE") {
      stop("This map type is not available for lines.", call. = FALSE)
    }
  }
  return(dv)
}
