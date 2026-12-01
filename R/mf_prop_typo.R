prop_typo <- function(x, var,
                      inches,
                      val_max,
                      symbol,
                      pal,
                      alpha,
                      rev,
                      val_order,
                      border,
                      lwd,
                      lwd_max,
                      col_na,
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
                      leg_no_data,
                      leg_frame,
                      leg_frame_border,
                      leg_horiz,
                      leg_adj,
                      leg_fg,
                      leg_bg,
                      leg_size,
                      leg_box_cex = c(1, 1),
                      add,
                      geom_type) {
  # default
  op <- par(mar = getOption("mapsf.mar"), no.readonly = TRUE)
  on.exit(par(op), add = TRUE)

  border <- length_arg(border)
  leg_pos <- defunct_leg(leg_pos)
  leg_title <- test2args(leg_title)

  var1 <- var[1]
  var2 <- var[2]

  # prop data cleaning
  x <- prop_data_cleaning(x, var1)
  val_max <- get_val_max(x, var1, val_max)

  # get modalities
  val_order <- get_modalities(x = x[[var2]], val_order = val_order  )
  # get the color palette
  pal <- get_the_pal(pal = pal, nbreaks = length(val_order), alpha = alpha, rev = !rev)
  # get the color vector
  cols <- get_col_typo(x = x[[var2]], pal = pal, val_order = val_order)
  ## NA mgmt
  no_data <- ifelse(any(is.na(cols)), TRUE, FALSE)
  cols[is.na(cols)] <- col_na

  if (add == FALSE) {
    mf_ini(x, expandBB = expandBB, extent = extent, bgc = bg)
  }

  # linestring special case
  if (geom_type == "LINE") {
    op_line <- par(lend = 1)
    on.exit(par(op_line), add = TRUE)

    # compute line widths
    x$lwd <- x[[var1]] * lwd_max / val_max
    leg_values <- seq(min(x[[var1]]), max(x[[var1]]), length.out = 4)

    # plot lines
    mf_map(x, lwd = x$lwd, add = TRUE, col = cols)

    # legend
    la1 <- list(
      type = "prop_line",
      val = leg_values,
      title = leg_title[1],
      lwd = max(x$lwd),
      col = getOption("mapsf.highlight"),
      val_rnd = leg_val_rnd[1],
      val_dec = leg_val_dec,
      val_big = leg_val_big
    )
    lg <- do.call(leg_comp, la1)
    la2 <- list(
      leg = lg,
      type = "typo",
      val = val_order,
      title = leg_title[2],
      col_na = col_na,
      no_data = no_data,
      no_data_txt = leg_no_data,
      pal = pal,
      box_cex = leg_box_cex * c(1, .5),
      box_border = pal
    )
    lg <- do.call(leg_comp, la2)
    leg_draw(
      lg,
      pos = leg_pos,
      bg = leg_bg,
      fg = leg_fg,
      size = leg_size,
      frame = leg_frame,
      title_cex = leg_title_cex,
      val_cex = leg_val_cex,
      mar = getOption("mapsf.mar"),
      adj = leg_adj,
      frame_border = leg_frame_border
    )
  }

  if (geom_type == "POINT"){
    # sf to df
    x <- sf_to_coords(x)
    # get sizes in inches
    sizes <- get_size(
      var = x[[var1]],
      inches = inches,
      val_max = val_max,
      symbol = symbol
    )

    # values for legend
    leg_values <- prop_leg_values(x[[var1]])
    leg_size_max <- max(sizes)

    # adjust sizes for val_max & size_max use
    # by creating a larger transparent circle if needed
    pts <- adjust_size(
      x = x,
      var = var1,
      sizes = sizes,
      border = border,
      col = cols,
      inches = inches,
      val_max = val_max
    )

    # Plot the symbols
    plot_prop_symb(
      symbol = symbol,
      x = pts$x,
      lwd = lwd,
      inches = pts$inches
    )

    # legend
    la1 <- list(
      type = "prop",
      val = leg_values,
      title = leg_title[1],
      symbol = symbol,
      inches = leg_size_max,
      col = getOption("mapsf.foreground"),
      val_rnd = leg_val_rnd[1],
      val_dec = leg_val_dec,
      val_big = leg_val_big,
      border = border,
      lwd = lwd,
      horiz = leg_horiz,
      self_adjust = TRUE
    )
    lg <- do.call(leg_comp, la1)
    pch <- ifelse(symbol == "circle", 21, 22)
    la2 <- list(
      leg = lg,
      type = "symb",
      val = val_order,
      title = leg_title[2],
      col_na = col_na,
      no_data = no_data,
      no_data_txt = leg_no_data,
      pal = pal,
      lwd = lwd,
      border = border,
      cex = 2,
      pch = pch,
      cex_na = 2,
      pch_na = pch,
      box_cex = c(.75, .75) * leg_box_cex
    )
    lg <- do.call(leg_comp, la2)
    leg_draw(
      lg,
      pos = leg_pos,
      bg = leg_bg,
      fg = leg_fg,
      size = leg_size,
      frame = leg_frame,
      title_cex = leg_title_cex,
      val_cex = leg_val_cex,
      mar = getOption("mapsf.mar"),
      adj = leg_adj,
      frame_border = leg_frame_border
    )
  }
  return(invisible(NULL))
}
