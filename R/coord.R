# What is behind the data is the background of the panel, so that it is drawn
# with theme elements. A layer cannot read the theme.
CoordRhythm <- ggplot2::ggproto(
  "CoordRhythm",
  ggplot2::CoordCartesian,
  render_bg = function(self, panel_params, theme) {
    background(
      self$slots,
      self$rows,
      function(x) panel_params$x$rescale(x),
      function(y) panel_params$y$rescale(y),
      theme
    )
  }
)

# `rows` are the heights of the rows, and `size` how many they are, with the
# space between groups.
coord_rhythm <- function(slots, rows, size) {
  ggplot2::ggproto(
    NULL,
    CoordRhythm,
    limits = list(x = NULL, y = NULL),
    expand = TRUE,
    default = FALSE,
    clip = "on",
    reverse = "none",
    ratio = NULL,
    slots = slots,
    rows = rows,
    size = size
  )
}

# The bottom and top of each group of rows: there is a space between two groups,
# and the background does not go over it.
row_blocks <- function(rows) {
  first <- c(TRUE, diff(rows) < -1.001)
  last <- c(first[-1], TRUE)
  data.frame(bottom = rows[last] - 0.45, top = rows[first] + 0.45)
}

background <- function(slots, rows, x, y, theme) {
  blocks <- if (length(rows)) row_blocks(rows)
  bottom <- if (is.null(blocks)) 0 else y(blocks$bottom)
  top <- if (is.null(blocks)) 1 else y(blocks$top)
  known <- slots$status %in% c("known", "partial")
  limit <- sum(known) + 0.5
  last <- nrow(slots) + 0.5
  element <- paste0(
    "rhythm.band",
    ifelse(known, "", ".unknown"),
    ifelse(slots$alternate, ".alternate", "")
  )
  bands <- lapply(unique(element), function(name) {
    at <- slots$at[element == name]
    ggplot2::element_render(
      theme,
      name,
      x = rep(x(at), length(top)),
      y = rep((bottom + top) / 2, each = length(at)),
      width = x(1) - x(0),
      height = rep(top - bottom, each = length(at))
    )
  })
  vertical <- function(name, at) {
    if (length(at)) {
      ggplot2::element_render(
        theme,
        name,
        x = rep(rep(x(at), each = 2), length(top)),
        y = as.vector(apply(rbind(bottom, top), 2, rep, length(at))),
        id.lengths = rep(2, length(at) * length(top))
      )
    }
  }
  horizontal <- function(name, from, to) {
    if (length(rows) && to > from) {
      ggplot2::element_render(
        theme,
        name,
        x = rep(x(c(from, to)), length(rows)),
        y = rep(y(rows), each = 2),
        id.lengths = rep(2, length(rows))
      )
    }
  }
  major <- slots$at[slots$major] - 0.5
  grobs <- c(
    bands,
    list(
      horizontal("rhythm.line.row", 0.5, limit),
      horizontal("rhythm.line.row.unknown", limit, last),
      vertical("rhythm.line.slot", slots$at[slots$minor] - 0.5),
      vertical("rhythm.line.week", major[major < limit]),
      vertical("rhythm.line.week.unknown", major[major >= limit]),
      vertical("rhythm.line.limit", if (!all(known)) limit)
    )
  )
  do.call(grid::grobTree, Filter(Negate(is.null), grobs))
}
