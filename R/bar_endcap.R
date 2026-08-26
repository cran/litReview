#' Bar end-cap: rounded ball plus count/percentage label
#'
#' Draws, at the end of each horizontal bar, a light circular \dQuote{ball}
#' whose diameter is a fixed fraction of the bar thickness, followed by the
#' bar's count/percentage label placed just clear of the ball. Both are sized
#' at draw time so the ball tracks the bar thickness regardless of the number
#' of categories or the output size.
#'
#' The label may contain the same minimal markup as [geom_rich_label()]
#' (`<b>`, `<i>`); it is drawn on a single line.
#'
#' Placed \emph{behind} the bars: the ball's left half is covered by the bar,
#' leaving a rounded cap, while the label sits beyond the bar end where the
#' bar cannot reach it.
#'
#' @keywords internal
#' @noRd

#' @importFrom grid makeContent
#' @export
makeContent.barendcap <- function(x) {
  g <- x
  data <- g$data
  fs <- g$fontsize
  colour <- g$colour

  # Bar thickness in the transformed panel space: one data unit maps to the
  # spacing between adjacent categories; the bar spans `bar_width` of that.
  ys <- sort(unique(data$y))
  slot <- if (length(ys) >= 2) min(diff(ys)) else 1 / (nrow(data) + 0.2)
  bar_h_npc <- g$bar_width * slot
  thickness_pt <- grid::convertHeight(grid::unit(bar_h_npc, "npc"), "pt",
                                      valueOnly = TRUE)
  radius_pt <- 0.5 * g$ball_frac * thickness_pt

  run_gp <- function(bold, italic) {
    face <- if (bold && italic) "bold.italic"
      else if (bold) "bold"
      else if (italic) "italic"
      else "plain"
    grid::gpar(fontsize = fs, fontface = face, fontfamily = "", col = colour)
  }

  grobs <- list()
  for (i in seq_len(nrow(data))) {
    row <- data[i, ]
    xc <- grid::convertX(grid::unit(row$x, "npc"), "pt", valueOnly = TRUE)
    yc <- grid::convertY(grid::unit(row$y, "npc"), "pt", valueOnly = TRUE)

    grobs[[length(grobs) + 1L]] <- grid::circleGrob(
      x = grid::unit(xc, "pt"), y = grid::unit(yc, "pt"),
      r = grid::unit(radius_pt, "pt"),
      gp = grid::gpar(fill = g$ball_fill, col = NA)
    )

    if (!is.na(row$label) && nzchar(row$label)) {
      runs <- parse_richtext(as.character(row$label))[[1]]
      cx <- xc + radius_pt + g$gap_pt
      for (r in seq_len(nrow(runs))) {
        tg <- grid::textGrob(
          runs$text[r], x = grid::unit(cx, "pt"), y = grid::unit(yc, "pt"),
          hjust = 0, vjust = 0.5, gp = run_gp(runs$bold[r], runs$italic[r])
        )
        grobs[[length(grobs) + 1L]] <- tg
        cx <- cx + grid::convertWidth(grid::grobWidth(tg), "pt",
                                      valueOnly = TRUE)
      }
    }
  }

  grid::setChildren(g, do.call(grid::gList, grobs))
}

GeomBarEndcap <- ggplot2::ggproto("GeomBarEndcap", ggplot2::Geom,
  required_aes = c("x", "y", "label"),
  default_aes = ggplot2::aes(),
  draw_panel = function(data, panel_params, coord, bar_width = 0.6,
                        ball_frac = 0.8, ball_fill = "#EAEAEA", gap_pt = 4,
                        fontsize = 12, colour = "black", na.rm = FALSE) {
    data <- coord$transform(data, panel_params)
    grid::gTree(
      data = data, bar_width = bar_width, ball_frac = ball_frac,
      ball_fill = ball_fill, gap_pt = gap_pt, fontsize = fontsize,
      colour = colour, cl = "barendcap", name = "geom_bar_endcap"
    )
  },
  draw_key = ggplot2::draw_key_blank
)

#' Bar end-cap layer (ball + value label)
#'
#' @inheritParams ggplot2::layer
#' @param bar_width Bar width, matching the bars (data units).
#' @param ball_frac Ball diameter as a fraction of bar thickness.
#' @param ball_fill Fill colour of the ball.
#' @param gap_pt Gap (points) between the ball and the label.
#' @param fontsize Label font size (points).
#' @param colour Label text colour.
#' @param ... Passed to [ggplot2::layer()].
#'
#' @keywords internal
#' @noRd
geom_bar_endcap <- function(mapping = NULL, data = NULL,
                            stat = "identity", position = "identity",
                            ..., bar_width = 0.6, ball_frac = 0.8,
                            ball_fill = "#EAEAEA", gap_pt = 4,
                            fontsize = 12, colour = "black", na.rm = FALSE,
                            show.legend = NA, inherit.aes = TRUE) {
  ggplot2::layer(
    geom = GeomBarEndcap, mapping = mapping, data = data,
    stat = stat, position = position,
    show.legend = show.legend, inherit.aes = inherit.aes,
    params = list(
      bar_width = bar_width, ball_frac = ball_frac, ball_fill = ball_fill,
      gap_pt = gap_pt, fontsize = fontsize, colour = colour,
      na.rm = na.rm, ...
    )
  )
}
