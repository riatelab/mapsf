typo <- function(x,
                 var,
                 pal,
                 alpha,
                 rev,
                 val_order,
                 border,
                 pch,
                 cex,
                 lwd,
                 col_na,
                 extent,
                 bg,
                 expandBB,
                 leg_pos,
                 leg_title,
                 leg_title_cex,
                 leg_val_cex,
                 leg_no_data,
                 leg_frame,
                 leg_frame_border,
                 leg_adj,
                 leg_size,
                 leg_box_border,
                 leg_box_cex,
                 leg_fg,
                 leg_bg,
                 add,
                 geom_type) {
  # default
  op <- par(mar = getOption("mapsf.mar"), no.readonly = TRUE)
  on.exit(par(op), add = TRUE)

  lwd <- length_arg(lwd)
  cex <- length_arg(cex)
  pch <- length_arg(pch)
  border <- length_arg(border)

  # get modalities
  val_order <- get_modalities(x = x[[var]], val_order = val_order  )
  # get the color palette
  pal <- get_the_pal(
    pal = pal, nbreaks = length(val_order), alpha = alpha, rev = !rev)
  # get the color vector
  cols <- get_col_typo(
    x = x[[var]], pal = pal, val_order = val_order)
  ## NA mgmt
  no_data <- ifelse(any(is.na(cols)), TRUE, FALSE)
  cols[is.na(cols)] <- col_na

  if (add == FALSE) {
    mf_ini(x, expandBB = expandBB, extent = extent, bgc = bg)
  }

  if (geom_type == "LINE") {
    plot(st_geometry(x), col = cols, lwd = lwd, add = TRUE)
    leg(
      type = "typo",
      pos = leg_pos,
      val = val_order,
      title = leg_title,
      title_cex = leg_title_cex,
      val_cex = leg_val_cex,
      col_na = col_na,
      no_data = no_data,
      no_data_txt = leg_no_data,
      box_border = NA,
      frame = leg_frame,
      frame_border = leg_frame_border,
      pal = pal,
      bg = leg_bg,
      fg = leg_fg,
      box_cex = c(1.2, .1),
      adj = leg_adj,
      size = leg_size
    )
  }
  if (geom_type == "POLYGON") {
    plot(st_geometry(x), col = cols, border = border, lwd = lwd, add = TRUE)
    leg(
      type = "typo",
      pos = leg_pos,
      val = val_order,
      title = leg_title,
      title_cex = leg_title_cex,
      val_cex = leg_val_cex,
      col_na = col_na,
      no_data = no_data,
      no_data_txt = leg_no_data,
      size = leg_size,
      box_border = leg_box_border,
      box_cex = leg_box_cex,
      frame_border = leg_frame_border,
      frame = leg_frame,
      pal = pal,
      bg = leg_bg,
      fg = leg_fg,
      adj = leg_adj
    )
  }
  if (geom_type == "POINT") {
    cols <- get_point_cols(pch, cols, border)
    plot(st_geometry(x), col = cols$col, bg = cols$bg, cex = cex, pch = pch, lwd = lwd, add = TRUE)
    n <- length(val_order)
    leg(
      type = "symb",
      pos = leg_pos,
      val = val_order,
      title = leg_title,
      title_cex = leg_title_cex,
      val_cex = leg_val_cex,
      col_na = col_na,
      no_data = no_data,
      no_data_txt = leg_no_data,
      frame = leg_frame,
      border = rep(border, n),
      pal = pal,
      lwd = lwd,
      cex = rep(cex, n),
      pch = rep(pch, n),
      cex_na = cex,
      pch_na = pch,
      bg = leg_bg,
      fg = leg_fg,
      adj = leg_adj,
      size = leg_size,
      frame_border = leg_frame_border
    )
  }

  return(invisible(NULL))
}


length_arg <- function(x){
  if(missing(x)){
    return(NULL)
  } else {
    return(x[[1]])
  }
}
