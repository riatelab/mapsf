symb_choro <- function(x, var,
                       pal,
                       alpha,
                       rev,
                       breaks,
                       nbreaks,
                       border,
                       pch,
                       cex,
                       lwd,
                       pch_na,
                       cex_na,
                       col_na,
                       val_order,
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
                       leg_box_border,
                       leg_box_cex,
                       add,
                       geom_type) {
  leg_pos <- defunct_leg(leg_pos)
  leg_title <- test2args(leg_title)
  leg_no_data <- test2args(leg_no_data)
  no_data <- c(FALSE, FALSE)
  lwd <- length_arg(lwd)
  border <- length_arg(border)

  var1 <- var[1]
  var2 <- var[2]

  breaks <- mf_get_breaks(x = x[[var2]], nbreaks = nbreaks, breaks = breaks)
  nbreaks <- length(breaks) - 1
  # get the color palette
  pal <- get_the_pal(pal = pal, nbreaks = nbreaks, alpha = alpha, rev = !rev)
  # get the color vector
  cols <- get_col_vec(x = x[[var2]], breaks = breaks, pal = pal)
  ## NA mgmt
  no_data[2] <- anyNA(cols)
  cols[is.na(cols)] <- col_na

  # get modalities
  modalities <- get_modalities(x = x[[var1]], val_order = val_order)

  # symbols type
  pch <- check_length(
    x = pch,
    y = length(modalities),
    rep = TRUE,
    varname = c("pch", "modalities")
  )
  pchs <- get_vect_mod(x = x[[var1]], val = pch, mod = modalities)
  no_data[1] <- anyNA(pchs)
  pchs[is.na(pchs)] <- pch_na

  # symbols size
  cex <- check_length(
    x = cex,
    y = length(modalities),
    rep = TRUE,
    varname = c("cex", "modalities")
  )
  cexs <- get_vect_mod(x = x[[var1]], val = cex, mod = modalities)
  cexs[is.na(cexs)] <- cex_na

  cols <- get_point_cols(
    pch = pchs, col = cols,
    border = rep(border, length(pchs))
  )

  if (add == FALSE) {
    mf_ini(x, expandBB = expandBB, extent = extent, bg = bg)
  }

  plot(
    st_geometry(x),
    col = cols$col,
    bg = cols$bg,
    cex = cexs,
    pch = pchs,
    lwd = lwd,
    add = TRUE
  )

  leg_border <- rep(border, length(pch))
  leg_lwd <- rep(lwd, length(pch))
  leg_pal1 <- getOption("mapsf.foreground")
  la1 <- list(
    type = "symb",
    val = modalities,
    title = leg_title[1],
    col_na = leg_pal1,
    no_data = no_data[1],
    no_data_txt = leg_no_data[1],
    pal = rep(leg_pal1, length(modalities)),
    border = leg_border,
    cex = cex,
    pch = pch,
    lwd = leg_lwd,
    cex_na = cex_na,
    pch_na = pch_na
  )
  lg <- do.call(leg_comp, la1)
  la2 <- list(
    leg = lg,
    type = "choro",
    val = breaks,
    title = leg_title[2],
    val_rnd = leg_val_rnd,
    val_dec = leg_val_dec,
    val_big = leg_val_big,
    col_na = col_na,
    no_data = no_data[2],
    no_data_txt = leg_no_data[2],
    pal = pal,
    horiz = leg_horiz,
    box_border = leg_box_border,
    box_cex = leg_box_cex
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
  return(invisible(NULL))
}
