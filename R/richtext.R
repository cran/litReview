#' Minimal rich-text label geom
#'
#' A dependency-free replacement for the small subset of
#' `ggtext::geom_richtext()` used by this package. It supports the only
#' markup the package emits: bold (`<b>...</b>`), italic (`<i>...</i>`),
#' line breaks (`<br>`), and the basic HTML entities `&lt;`, `&gt;`,
#' `&amp;`, `&quot;` and `&#39;`. Labels are drawn as multi-line text with
#' inline font-face changes and an optional filled background box.
#'
#' @keywords internal
#' @noRd

# ---- Markup parsing --------------------------------------------------------

unescape_html <- function(x) {
  x <- gsub("&lt;", "<", x, fixed = TRUE)
  x <- gsub("&gt;", ">", x, fixed = TRUE)
  x <- gsub("&quot;", "\"", x, fixed = TRUE)
  x <- gsub("&#39;", "'", x, fixed = TRUE)
  # ampersand last so it does not corrupt the entities above
  gsub("&amp;", "&", x, fixed = TRUE)
}

# Parse a single line into a data frame of runs (text + font face flags).
parse_line <- function(line) {
  tag_re <- "</?[bi]>"
  m <- gregexpr(tag_re, line, ignore.case = TRUE)[[1]]

  if (length(m) == 1L && m == -1L) {
    return(data.frame(
      text = unescape_html(line), bold = FALSE, italic = FALSE,
      stringsAsFactors = FALSE
    ))
  }

  ml <- attr(m, "match.length")
  bold <- FALSE
  italic <- FALSE
  cursor <- 1L
  texts <- character(0)
  bolds <- logical(0)
  italics <- logical(0)

  for (k in seq_along(m)) {
    start <- m[k]
    if (start > cursor) {
      texts <- c(texts, substr(line, cursor, start - 1L))
      bolds <- c(bolds, bold)
      italics <- c(italics, italic)
    }
    tag <- tolower(substr(line, start, start + ml[k] - 1L))
    switch(tag,
      "<b>"  = bold <- TRUE,
      "</b>" = bold <- FALSE,
      "<i>"  = italic <- TRUE,
      "</i>" = italic <- FALSE
    )
    cursor <- start + ml[k]
  }
  if (cursor <= nchar(line)) {
    texts <- c(texts, substr(line, cursor, nchar(line)))
    bolds <- c(bolds, bold)
    italics <- c(italics, italic)
  }

  keep <- nzchar(texts)
  if (!any(keep)) {
    return(data.frame(text = "", bold = FALSE, italic = FALSE,
                      stringsAsFactors = FALSE))
  }
  data.frame(
    text = unescape_html(texts[keep]),
    bold = bolds[keep], italic = italics[keep],
    stringsAsFactors = FALSE
  )
}

# Split a marked-up string on <br> into a list of per-line run tables.
parse_richtext <- function(text) {
  text <- as.character(text)
  if (length(text) == 0L || is.na(text)) text <- ""
  text <- gsub("<br\\s*/?>", "\n", text, ignore.case = TRUE)
  lines <- strsplit(text, "\n", fixed = TRUE)[[1]]
  if (length(lines) == 0L) lines <- ""
  lapply(lines, parse_line)
}

# ---- Grob construction -----------------------------------------------------

make_richtext_grob <- function(label, x, y, hjust, vjust,
                               fontsize, colour, fontfamily,
                               lineheight, fill, box_padding_pt) {
  grid::gTree(
    label = label, x = x, y = y, hjust = hjust, vjust = vjust,
    fontsize = fontsize, colour = colour, fontfamily = fontfamily,
    lineheight = lineheight, fill = fill, box_padding_pt = box_padding_pt,
    cl = "richtext_lite"
  )
}

#' @importFrom grid makeContent
#' @export
makeContent.richtext_lite <- function(x) {
  g <- x
  fs <- g$fontsize
  family <- g$fontfamily
  colour <- g$colour
  lh <- g$lineheight
  pad <- g$box_padding_pt

  run_gp <- function(bold, italic) {
    face <- if (bold && italic) "bold.italic"
      else if (bold) "bold"
      else if (italic) "italic"
      else "plain"
    grid::gpar(fontsize = fs, fontface = face, fontfamily = family,
               col = colour, lineheight = lh)
  }

  measure_run <- function(txt, bold, italic) {
    grid::convertWidth(
      grid::grobWidth(grid::textGrob(txt, gp = run_gp(bold, italic))),
      "pt", valueOnly = TRUE
    )
  }

  lines <- parse_richtext(g$label)
  line_runs <- lapply(lines, function(line) {
    Map(function(t, b, i) list(text = t, bold = b, italic = i,
                               w = measure_run(t, b, i)),
        line$text, line$bold, line$italic)
  })
  line_widths <- vapply(line_runs, function(runs) {
    sum(vapply(runs, function(r) r$w, numeric(1)))
  }, numeric(1))
  max_w <- max(line_widths, 0)

  n <- length(lines)
  line_h <- fs * lh

  box_w <- max_w + 2 * pad
  box_h <- n * line_h + 2 * pad

  x_pt <- grid::convertX(g$x, "pt", valueOnly = TRUE)
  y_pt <- grid::convertY(g$y, "pt", valueOnly = TRUE)

  box_left <- x_pt - g$hjust * box_w
  box_bottom <- y_pt - g$vjust * box_h
  content_left <- box_left + pad
  content_top <- box_bottom + box_h - pad

  halign <- min(max(g$hjust, 0), 1)

  grobs <- list()
  if (!is.na(g$fill) && !identical(g$fill, "transparent")) {
    grobs[[length(grobs) + 1L]] <- grid::rectGrob(
      x = grid::unit(box_left, "pt"), y = grid::unit(box_bottom, "pt"),
      width = grid::unit(box_w, "pt"), height = grid::unit(box_h, "pt"),
      hjust = 0, vjust = 0,
      gp = grid::gpar(fill = g$fill, col = NA)
    )
  }

  for (li in seq_len(n)) {
    runs <- line_runs[[li]]
    lw <- line_widths[li]
    cx <- content_left + halign * (max_w - lw)
    y_center <- content_top - (li - 0.5) * line_h
    for (r in runs) {
      grobs[[length(grobs) + 1L]] <- grid::textGrob(
        r$text,
        x = grid::unit(cx, "pt"), y = grid::unit(y_center, "pt"),
        hjust = 0, vjust = 0.5,
        gp = run_gp(r$bold, r$italic)
      )
      cx <- cx + r$w
    }
  }

  grid::setChildren(g, do.call(grid::gList, grobs))
}

# ---- ggplot2 Geom ----------------------------------------------------------

GeomRichLabel <- ggplot2::ggproto("GeomRichLabel", ggplot2::Geom,
  required_aes = c("x", "y", "label"),
  default_aes = ggplot2::aes(
    colour = "black", fill = NA, size = 3.88,
    hjust = 0.5, vjust = 0.5, lineheight = 1.2, alpha = NA
  ),
  draw_panel = function(self, data, panel_params, coord,
                        text.colour = "black", box_padding_pt = 1,
                        na.rm = FALSE) {
    if (isTRUE(na.rm)) {
      data <- data[!is.na(data$label), , drop = FALSE]
    }
    if (nrow(data) == 0L) return(grid::nullGrob())

    data <- coord$transform(data, panel_params)

    grobs <- lapply(seq_len(nrow(data)), function(i) {
      row <- data[i, , drop = FALSE]
      make_richtext_grob(
        label = as.character(row$label),
        x = grid::unit(row$x, "native"),
        y = grid::unit(row$y, "native"),
        hjust = row$hjust, vjust = row$vjust,
        fontsize = row$size * ggplot2::.pt,
        colour = text.colour,
        fontfamily = "",
        lineheight = row$lineheight,
        fill = row$fill,
        box_padding_pt = box_padding_pt
      )
    })
    grid::gTree(
      children = do.call(grid::gList, grobs),
      name = "geom_rich_label"
    )
  },
  draw_key = ggplot2::draw_key_label
)

#' Rich-text label layer (internal ggtext replacement)
#'
#' @inheritParams ggplot2::layer
#' @param hjust,vjust Horizontal and vertical justification of the label.
#' @param lineheight Line spacing multiplier for multi-line labels.
#' @param text.colour Colour of the text.
#' @param box_padding_pt Padding (points) around the text inside the box.
#' @param ... Other arguments passed to [ggplot2::layer()], including
#'   aesthetic constants such as `fill` and `size`.
#'
#' @keywords internal
#' @noRd
geom_rich_label <- function(mapping = NULL, data = NULL,
                            stat = "identity", position = "identity",
                            ..., hjust = 0.5, vjust = 0.5,
                            lineheight = 1.2, text.colour = "black",
                            box_padding_pt = 1, na.rm = FALSE,
                            show.legend = NA, inherit.aes = TRUE) {
  ggplot2::layer(
    geom = GeomRichLabel, mapping = mapping, data = data,
    stat = stat, position = position,
    show.legend = show.legend, inherit.aes = inherit.aes,
    params = list(
      hjust = hjust, vjust = vjust, lineheight = lineheight,
      text.colour = text.colour, box_padding_pt = box_padding_pt,
      na.rm = na.rm, ...
    )
  )
}
