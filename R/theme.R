#' The theme of a rhythm
#'
#' A complete ggplot2 theme, the one of [`plot()`][plot.rhythm]. Add it again to change
#' its `accent`, or [ggplot2::theme()] to change one element.
#'
#' @section Elements:
#' The theme has elements of its own, for what is behind the data:
#' - `rhythm.band`, for the days; `rhythm.band.alternate`, for weekends;
#'   `rhythm.band.unknown` and `rhythm.band.unknown.alternate`, for the days
#'   about which nothing is known yet. They are made with
#'   [ggplot2::element_rect()].
#'   With a dot per half hour, or per week, all bands are alternate ones.
#' - `rhythm.line.row` and `rhythm.line.week`, and the same followed by
#'   `.unknown`; `rhythm.line.slot`, between days; and `rhythm.line.limit`, after
#'   the last day known. They are made with [ggplot2::element_line()].
#'
#' What an element does not say comes from its parent: an `.unknown` one
#' inherits from the one without it.
#'
#' @param base_size The size of text, in points.
#' @param accent The colour that the bands are tints of.
#' @return A ggplot2 theme.
#' @export
#' @examples
#' activity <- data.frame(
#'   time = as.Date("2026-12-01") + c(0, 1, 3, 6, 7),
#'   activity = "ada/engine",
#'   count = c(1, 4, 12, 3, 1)
#' )
#' r <- rhythm(activity, "2026-12", known_until = as.Date("2026-12-13"))
#' plot(r) + theme_rhythm(accent = "#315CB2")
#' plot(r) +
#'   ggplot2::theme(rhythm.band = ggplot2::element_rect(fill = "grey95"))
theme_rhythm <- function(base_size = 12, accent = "#E99AB9") {
  small <- base_size * 10 / 12
  ggplot2::theme_minimal(base_size = base_size) +
    ggplot2::theme(
      panel.grid = ggplot2::element_blank(),
      axis.title = ggplot2::element_blank(),
      axis.text = ggplot2::element_text(colour = "#172A3C"),
      axis.text.x = ggplot2::element_text(
        face = "bold",
        size = base_size * 9 / 12
      ),
      axis.text.y.left = ggtext::element_markdown(
        hjust = 0,
        margin = ggplot2::margin(r = 8)
      ),
      legend.position = "bottom",
      plot.margin = ggplot2::margin(6, 8, 6, 8),
      plot.caption = ggplot2::element_text(
        hjust = 0.5,
        colour = "#727A84",
        size = small,
        margin = ggplot2::margin(t = 8)
      ),
      rhythm.band = band(accent, 0.24),
      rhythm.band.alternate = band(accent, 0.09),
      rhythm.band.unknown = band(accent, 0.07),
      rhythm.band.unknown.alternate = band(accent, 0.03)
    )
}

band <- function(accent, strength) {
  ggplot2::element_rect(fill = tint(accent, strength), colour = NA)
}

# ggplot2 has to know the elements before a theme uses them.
register_elements <- function() {
  line <- function(colour, linewidth, linetype = 1) {
    ggplot2::element_line(
      colour = colour,
      linewidth = linewidth,
      linetype = linetype
    )
  }
  rect <- function(parent) ggplot2::el_def("element_rect", parent)
  from <- function(parent) ggplot2::el_def("element_line", parent)
  ggplot2::register_theme_elements(
    rhythm.band = band("#E99AB9", 0.24),
    rhythm.band.alternate = band("#E99AB9", 0.09),
    rhythm.band.unknown = band("#E99AB9", 0.07),
    rhythm.band.unknown.alternate = band("#E99AB9", 0.03),
    rhythm.line.row = line("#A5BACB", 0.23),
    rhythm.line.row.unknown = line("#DDE5ED", 0.23),
    rhythm.line.slot = line("white", 0.28),
    rhythm.line.week = line("#8298AD", 0.45),
    rhythm.line.week.unknown = line("#C4D1DD", 0.35),
    rhythm.line.limit = line("#65788B", 0.35, "dashed"),
    element_tree = list(
      rhythm.band = rect("rect"),
      rhythm.band.alternate = rect("rhythm.band"),
      rhythm.band.unknown = rect("rhythm.band"),
      rhythm.band.unknown.alternate = rect("rhythm.band.unknown"),
      rhythm.line.row = from("line"),
      rhythm.line.row.unknown = from("rhythm.line.row"),
      rhythm.line.slot = from("line"),
      rhythm.line.week = from("line"),
      rhythm.line.week.unknown = from("rhythm.line.week"),
      rhythm.line.limit = from("line")
    )
  )
}

.onLoad <- function(libname, pkgname) {
  register_elements()
}
