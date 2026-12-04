symb <- function(x,
                 var,
                 pal,
                 alpha,
                 rev,
                 border,
                 pch,
                 cex,
                 lwd,
                 col_na,
                 pch_na,
                 cex_na,
                 val_order,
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
                 leg_fg,
                 leg_bg,
                 leg_size,
                 add,
                 geom_type) {
  lwd <- length_arg(lwd)
  border <- length_arg(border)

  # get modalities
  modalities <- get_modalities(x = x[[var]], val_order = val_order)

  # symbols color
  pal <- get_the_pal(
    pal = pal,
    nbreaks = length(modalities),
    alpha = alpha,
    rev = !rev
  )
  cols <- get_vect_mod(x = x[[var]], val = pal, mod = modalities)
  no_data <- anyNA(cols)
  cols[is.na(cols)] <- col_na

  # symbols type
  pch <- check_length(
    x = pch,
    y = length(modalities),
    rep = TRUE,
    varname = c("pch", "modalities")
  )
  pchs <- get_vect_mod(x = x[[var]], val = pch, mod = modalities)
  pchs[is.na(pchs)] <- pch_na

  # symbols size
  cex <- check_length(
    x = cex,
    y = length(modalities),
    rep = TRUE,
    varname = c("cex", "modalities")
  )
  cexs <- get_vect_mod(x = x[[var]], val = cex, mod = modalities)
  cexs[is.na(cexs)] <- cex_na

  cols <- get_point_cols(
    pch = pchs, col = cols,
    border = rep(border, length(pchs))
  )

  if (add == FALSE) {
    mf_ini(x,
      expandBB = expandBB,
      extent = extent,
      bg = bg
    )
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
  leg(
    type = "symb",
    pos = leg_pos,
    val = modalities,
    title = leg_title,
    title_cex = leg_title_cex,
    val_cex = leg_val_cex,
    col_na = col_na,
    no_data = no_data,
    no_data_txt = leg_no_data,
    frame = leg_frame,
    border = leg_border,
    pal = pal,
    lwd = leg_lwd,
    cex = cex,
    pch = pch,
    cex_na = cex_na,
    pch_na = pch_na,
    bg = leg_bg,
    fg = leg_fg,
    adj = leg_adj,
    size = leg_size,
    frame_border = leg_frame_border
  )
  return(invisible(NULL))
}
