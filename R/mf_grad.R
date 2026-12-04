grad <- function(x,
                 var,
                 breaks,
                 nbreaks,
                 col,
                 alpha,
                 border,
                 pch,
                 cex,
                 lwd,
                 extent,
                 bg,
                 expandBB,
                 leg_pos,
                 leg_title,
                 leg_title_cex,
                 leg_val_cex,
                 leg_val_rnd,
                 leg_val_dec,
                 leg_val_big,
                 leg_frame,
                 leg_adj,
                 leg_size,
                 leg_box_cex,
                 leg_fg,
                 leg_bg,
                 leg_frame_border,
                 add,
                 geom_type) {
  col <- get_hex_pal(col, alpha)
  col <- length_arg(col)
  x <- prop_data_cleaning(x, var)
  breaks <- mf_get_breaks(x = x[[var]], nbreaks = nbreaks, breaks = breaks)
  nbreaks <- length(breaks) - 1

  if (add == FALSE) {
    mf_ini(x, expandBB = expandBB, extent = extent, bg = bg)
  }

  if (geom_type == "LINE") {
    lwd <- check_length(
      x = lwd, y = nbreaks, min = 1, max = 4,
      rep = FALSE, varname = c("lwd", "breaks")
    )
    lwds <- get_col_vec(x = x[[var]], breaks = breaks, pal = lwd)
    plot(st_geometry(x), col = col, lwd = lwds, add = TRUE)
    leg(
      type = "grad_line",
      pos = leg_pos,
      val = breaks,
      title = leg_title,
      title_cex = leg_title_cex,
      val_cex = leg_val_cex,
      val_rnd = leg_val_rnd,
      val_dec = leg_val_dec,
      val_big = leg_val_big,
      lwd = lwd,
      col = col,
      bg = leg_bg,
      fg = leg_fg,
      size = leg_size,
      frame = leg_frame,
      box_cex = leg_box_cex,
      frame_border = leg_frame_border,
      adj = leg_adj
    )
  }

  if (geom_type == "POINT") {
    cex <- check_length(
      x = cex, y = nbreaks, min = 1, max = 4,
      rep = FALSE, varname = c("cex", "breaks")
    )
    cexs <- get_col_vec(x = x[[var]], breaks = breaks, pal = cex)

    # color mgmt
    pch <- length_arg(pch)
    cols <- get_point_cols(pch, col, border)

    if (add == FALSE) {
      mf_ini(x, expandBB = expandBB, extent = extent, bg = bg)
    }
    # display
    plot(
      st_geometry(x),
      col = cols$col, bg = cols$bg, cex = cexs, pch = pch,
      lwd = lwd, add = TRUE
    )
    # legend
    bks <- get_val_rnd(breaks, leg_val_rnd, leg_val_dec, leg_val_big)
    lb <- length(bks)
    lab <- paste0(bks[1:(lb - 1)], rep(" - ", lb - 1), bks[2:lb])
    leg(
      type = "symb",
      pos = leg_pos,
      val = rev(lab),
      title = leg_title,
      title_cex = leg_title_cex,
      val_cex = leg_val_cex,
      frame = leg_frame,
      border = rep(border, length(lab)),
      pal = col,
      lwd = lwd,
      cex = rev(cex),
      pch = rep(pch, lb - 1),
      bg = leg_bg,
      fg = leg_fg,
      size = leg_size,
      frame_border = leg_frame_border,
      adj = leg_adj
    )
    return(invisible(NULL))
  }
}
