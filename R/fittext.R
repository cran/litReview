#' Fit-to-bar text geom (internal ggfittext replacement)
#'
#' A dependency-free reimplementation of the single behaviour this package
#' uses from `ggfittext::geom_bar_text()`: drawing study-ID labels inside
#' horizontal bars, wrapping (\dQuote{reflow}) the text to the bar width and
#' shrinking the font until it fits the bar rectangle.
#'
#' It reproduces the subset of options `reviewBar()` relies on — horizontal
#' bars (discrete y, continuous x), `place = "left"`, `grow = FALSE`,
#' `reflow = TRUE`, `min.size = 0` and `contrast = TRUE`. The `outside`
#' fallback and the drop-below-`min.size` behaviour are intentionally omitted
#' because they are unreachable with `min.size = 0`.
#'
#' The layout maths mirror `ggfittext`'s `reflow_and_resize()` /
#' `makeContent.fittexttree()` for that case.
#'
#' @keywords internal
#' @noRd

# ---- Colour contrast -------------------------------------------------------

# CIELab L* (0-100) of an sRGB colour, matching shades::lightness().
col_lightness <- function(col) {
  rgb <- grDevices::col2rgb(col)[, 1] / 255
  lin <- ifelse(rgb <= 0.04045, rgb / 12.92, ((rgb + 0.055) / 1.055)^2.4)
  y <- 0.2126 * lin[1] + 0.7152 * lin[2] + 0.0722 * lin[3]
  f <- ifelse(y > 0.008856, y^(1 / 3), 7.787 * y + 16 / 116)
  116 * f - 16
}

# Hue complement; for achromatic colours invert lightness (black <-> white),
# matching shades::complement() for the greyscale inputs this package uses.
complement_col <- function(col) {
  rgb <- grDevices::col2rgb(col)[, 1] / 255
  hsv <- grDevices::rgb2hsv(rgb[1], rgb[2], rgb[3])
  h <- hsv[1]; s <- hsv[2]; v <- hsv[3]
  if (s < 1e-6) {
    grDevices::hsv(0, 0, 1 - v)
  } else {
    grDevices::hsv((h + 0.5) %% 1, s, v)
  }
}

# Reproduce ggfittext's contrast rule: nudge the text colour away from the
# background so it stays legible.
contrast_colour <- function(colour, fill) {
  l_fill <- col_lightness(fill)
  if (l_fill < 50) colour <- complement_col(colour)
  if (abs(l_fill - col_lightness(colour)) < 50) colour <- complement_col(colour)
  colour
}

# ---- Reflow + resize -------------------------------------------------------

# Candidate line-wrappings of a label, one per possible break column, mirroring
# ggfittext's wraplabel(): break points are the whitespace positions plus the
# full line length.
wrap_candidates <- function(label) {
  lines <- strsplit(label, "\n", fixed = TRUE)[[1]]
  if (length(lines) == 0L) lines <- ""
  breaks <- lapply(lines, function(line) {
    sp <- gregexpr("[[:space:]]", line)[[1]]
    sp[sp > 0]
  })
  breaks <- c(breaks, list(nchar(lines)))
  widths <- sort(unique(unlist(breaks)))
  widths <- widths[widths >= 1]
  wraps <- vapply(widths, function(w) {
    paste(vapply(lines, function(line) {
      paste(strwrap(line, width = w), collapse = "\n")
    }, character(1)), collapse = "\n")
  }, character(1))
  data.frame(wrapwidth = widths, wrap = wraps, stringsAsFactors = FALSE)
}

# Build a measuring text grob (position/justification set later).
fit_text_grob <- function(label, fontsize, colour, alpha, family,
                          fontface, lineheight) {
  grid::textGrob(
    label = label, x = 0.5, y = 0.5, hjust = 0.5, vjust = 0.5,
    gp = grid::gpar(
      col = ggplot2::alpha(colour, alpha), fontsize = fontsize,
      fontfamily = family, fontface = fontface, lineheight = lineheight
    )
  )
}

# Reflow (wrap) then, if needed, shrink a label to fit an xdim x ydim (mm) box.
# Equivalent to ggfittext::reflow_and_resize() for grow = FALSE, angle = 0.
reflow_and_resize <- function(label, fontsize, colour, alpha, family,
                              fontface, lineheight, xdim, ydim) {
  mk <- function(lab, fs) {
    fit_text_grob(lab, fs, colour, alpha, family, fontface, lineheight)
  }
  dims <- function(lab, fs) {
    g <- mk(lab, fs)
    c(
      w = grid::convertWidth(grid::grobWidth(g), "mm", valueOnly = TRUE),
      h = grid::convertHeight(grid::grobHeight(g), "mm", valueOnly = TRUE)
    )
  }

  cur <- label
  d <- dims(cur, fontsize)
  w <- d[["w"]]; h <- d[["h"]]

  if ((w > xdim || h > ydim) && grepl("[[:space:]]", label)) {
    wc <- wrap_candidates(cur)
    wd <- vapply(wc$wrap, function(l) dims(l, fontsize), numeric(2))
    cand_w <- wd[1, ]; cand_h <- wd[2, ]

    fits <- which(cand_w < xdim & cand_h < ydim)
    if (length(fits) > 0) {
      # widest wrapping that still fits => fewest lines
      best <- fits[which.max(wc$wrapwidth[fits])]
      return(mk(wc$wrap[best], fontsize))
    }
    # nothing fits: pick the wrapping whose aspect ratio best matches the box
    ar_diff <- abs((cand_w / cand_h) - (xdim / ydim))
    best <- which.min(ar_diff)
    cur <- wc$wrap[best]; w <- cand_w[best]; h <- cand_h[best]
    if (w < xdim && h < ydim) return(mk(cur, fontsize))
  }

  if (w > xdim || h > ydim) {
    new_fs <- min(xdim * (fontsize / w), ydim * (fontsize / h))
    return(mk(cur, new_fs))
  }
  mk(cur, fontsize)
}

# ---- Grob ------------------------------------------------------------------

#' @importFrom grid makeContent
#' @export
makeContent.fitbartext <- function(x) {
  ftt <- x
  data <- ftt$data

  pad_x <- grid::convertWidth(ftt$padding.x, "npc", valueOnly = TRUE)
  pad_y <- grid::convertHeight(ftt$padding.y, "npc", valueOnly = TRUE)

  if (is.null(data$fill)) data$fill <- NA_character_
  data$fill[is.na(data$fill)] <- "grey35"
  if (isTRUE(ftt$contrast)) {
    data$colour <- vapply(
      seq_len(nrow(data)),
      function(i) contrast_colour(data$colour[i], data$fill[i]),
      character(1)
    )
  }

  keep <- !is.na(data$label) & data$label != ""
  data <- data[keep, , drop = FALSE]
  if (nrow(data) == 0L) return(grid::setChildren(ftt, grid::gList()))

  grobs <- lapply(seq_len(nrow(data)), function(i) {
    row <- data[i, ]
    xdim <- grid::convertWidth(
      grid::unit(abs(row$xmin - row$xmax) - 2 * pad_x, "npc"),
      "mm", valueOnly = TRUE
    )
    ydim <- grid::convertHeight(
      grid::unit(abs(row$ymin - row$ymax) - 2 * pad_y, "npc"),
      "mm", valueOnly = TRUE
    )
    if (xdim <= 0 || ydim <= 0) return(grid::nullGrob())

    tg <- reflow_and_resize(
      as.character(row$label), row$size, row$colour, row$alpha,
      row$family, row$fontface, row$lineheight, xdim, ydim
    )
    if (tg$gp$fontsize < ftt$min.size) return(grid::nullGrob())

    # place = "left", hjust = 0, vjust = 0.5
    tg$x <- grid::unit(row$xmin + pad_x, "npc")
    tg$y <- grid::unit((row$ymin + row$ymax) / 2, "npc")
    tg$hjust <- 0
    tg$vjust <- 0.5
    tg
  })

  grid::setChildren(ftt, do.call(grid::gList, grobs))
}

# ---- ggplot2 Geom ----------------------------------------------------------

GeomFitBarText <- ggplot2::ggproto("GeomFitBarText", ggplot2::Geom,
  required_aes = c("x", "y", "label"),
  default_aes = ggplot2::aes(
    colour = "black", alpha = 1, family = "", fontface = 1,
    lineheight = 0.9, size = 12, fill = NA
  ),
  setup_data = function(data, params) {
    # Horizontal bars: discrete y, value on x (as produced by reviewBar()).
    height <- ggplot2::resolution(data$y, FALSE) * 0.9
    data$ymin <- data$y - height / 2
    data$ymax <- data$y + height / 2
    data$xmin <- 0
    data$xmax <- data$x
    data
  },
  draw_panel = function(data, panel_params, coord,
                        padding.x = grid::unit(1, "mm"),
                        padding.y = grid::unit(1, "mm"),
                        min.size = 0, reflow = TRUE, contrast = TRUE,
                        na.rm = FALSE) {
    data <- coord$transform(data, panel_params)
    grid::gTree(
      data = data, padding.x = padding.x, padding.y = padding.y,
      min.size = min.size, reflow = reflow, contrast = contrast,
      cl = "fitbartext", name = "geom_fit_bar_text"
    )
  },
  draw_key = ggplot2::draw_key_text
)

#' Study-label layer for horizontal bars (internal ggfittext replacement)
#'
#' @inheritParams ggplot2::layer
#' @param padding.x,padding.y Padding around the text inside the bar.
#' @param min.size Minimum font size (points); labels smaller are dropped.
#' @param reflow Wrap the label to fit the bar width.
#' @param contrast Adjust the text colour for legibility against the bar.
#' @param ... Other arguments passed to [ggplot2::layer()], including aesthetic
#'   constants such as `colour` and `size`.
#'
#' @keywords internal
#' @noRd
geom_fit_bar_text <- function(mapping = NULL, data = NULL,
                              stat = "identity", position = "identity",
                              ..., padding.x = grid::unit(1, "mm"),
                              padding.y = grid::unit(1, "mm"),
                              min.size = 0, reflow = TRUE, contrast = TRUE,
                              na.rm = FALSE, show.legend = NA,
                              inherit.aes = TRUE) {
  ggplot2::layer(
    geom = GeomFitBarText, mapping = mapping, data = data,
    stat = stat, position = position,
    show.legend = show.legend, inherit.aes = inherit.aes,
    params = list(
      padding.x = padding.x, padding.y = padding.y, min.size = min.size,
      reflow = reflow, contrast = contrast, na.rm = na.rm, ...
    )
  )
}
