prop_choro <- function(x,
                       var,
                       inches,
                       val_max,
                       symbol,
                       pal,
                       alpha,
                       rev,
                       breaks,
                       nbreaks,
                       border,
                       lwd,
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
                       add,
                       geom_type) {
  # default
  op <- par(mar = getOption("mapsf.mar"), no.readonly = TRUE)
  on.exit(par(op), add = TRUE)


  leg_pos <- defunct_leg(leg_pos)
  leg_title <- test2args(leg_title)
  leg_val_rnd <- test2args(leg_val_rnd)
  leg_horiz <- test2args(leg_horiz)
  border <- length_arg(border)

  var1 <- var[1]
  var2 <- var[2]

  # data cleaning
  x <- prop_data_cleaning(x, var1)
  val_max <- get_val_max(x, var1, val_max)

  # get the breaks
  breaks <- mf_get_breaks(x = x[[var2]], nbreaks = nbreaks, breaks = breaks)
  nbreaks <- length(breaks) - 1
  # get the color palette
  pal <- get_the_pal(pal = pal, nbreaks = nbreaks, alpha = alpha, rev = !rev)
  # get the color vector
  cols <- get_col_vec(x = x[[var2]], breaks = breaks, pal = pal)
  ## NA mgmt
  no_data <- ifelse(any(is.na(cols)), TRUE, FALSE)
  cols[is.na(cols)] <- col_na


  if (add == FALSE) {
    mf_ini(x, expandBB = expandBB, extent = extent, bgc = bg)
  }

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
    horiz = leg_horiz[1],
    self_adjust = TRUE
  )
  lg <- do.call(leg_comp, la1)
  la2 <- list(
    leg = lg,
    type = "choro_point",
    symbol = symbol,
    val = breaks,
    title = leg_title[2],
    val_rnd = leg_val_rnd[2],
    val_dec = leg_val_dec,
    val_big = leg_val_big,
    col_na = col_na,
    no_data = no_data,
    no_data_txt = leg_no_data,
    horiz = leg_horiz[2],
    pal = pal,
    border = border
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
  return(invisible(x))
}
