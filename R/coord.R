# What is behind the data is the background of the panel, so that it is drawn
# with theme elements. A layer cannot read the theme.
CoordRhythm <- ggplot2::ggproto(
  "CoordRhythm",
  ggplot2::CoordCartesian,
  render_bg = function(self, panel_params, theme) {
    background(
      self$marks,
      self$rows,
      function(x) panel_params$x$rescale(x),
      function(y) panel_params$y$rescale(y),
      theme
    )
  }
)

# `marks` is made by marks_of(). `rows` are the heights of the rows, and `size` how many they are, with the
# space between groups.
coord_rhythm <- function(marks, rows, size) {
  ggplot2::ggproto(
    NULL,
    CoordRhythm,
    limits = list(x = NULL, y = NULL),
    expand = TRUE,
    default = FALSE,
    clip = "on",
    reverse = "none",
    ratio = NULL,
    marks = marks,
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

# Where the bands and lines of the background are. Between two moments, or in
# the middle of one: months do not start on Mondays, and what is known can stop
# on any day.
marks_of <- function(x) {
  slots <- x$slots
  edge <- nrow(slots) + 0.5
  known <- slots$status %in% c("known", "partial")
  limit <- sum(known) + 0.5
  bands <- data.frame(
    left = slots$at - 0.5,
    right = slots$at + 0.5,
    known = known,
    alternate = slots$alternate
  )
  major <- slots$at[slots$major] - 0.5
  if (x$view$unit == "week") {
    last_known <- local_day(x$known_until, x$tz)
    limit <- if (last_known >= x$view$last) {
      edge
    } else {
      max(0.5, day_position(last_known + 1, x$view))
    }
    bands <- data.frame(
      left = c(0.5, limit),
      right = c(limit, edge),
      known = c(TRUE, FALSE),
      alternate = TRUE
    )
    bands <- bands[bands$right > bands$left, ]
    major <- day_position(month_starts(x$view), x$view)
    major <- major[major > 0.5]
  }
  list(
    bands = bands,
    minor = slots$at[slots$minor] - 0.5,
    major = major,
    limit = limit,
    edge = edge
  )
}

background <- function(marks, rows, x, y, theme) {
  blocks <- if (length(rows)) row_blocks(rows)
  bottom <- if (is.null(blocks)) 0 else y(blocks$bottom)
  top <- if (is.null(blocks)) 1 else y(blocks$top)
  limit <- marks$limit
  element <- paste0(
    "rhythm.band",
    ifelse(marks$bands$known, "", ".unknown"),
    ifelse(marks$bands$alternate, ".alternate", "")
  )
  bands <- lapply(unique(element), function(name) {
    band <- marks$bands[element == name, ]
    ggplot2::element_render(
      theme,
      name,
      x = rep(x((band$left + band$right) / 2), length(top)),
      y = rep((bottom + top) / 2, each = nrow(band)),
      width = rep(x(band$right) - x(band$left), length(top)),
      height = rep(top - bottom, each = nrow(band))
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
  major <- marks$major
  grobs <- c(
    bands,
    list(
      horizontal("rhythm.line.row", 0.5, limit),
      horizontal("rhythm.line.row.unknown", limit, marks$edge),
      vertical("rhythm.line.slot", marks$minor),
      vertical("rhythm.line.week", major[major < limit]),
      vertical("rhythm.line.week.unknown", major[major >= limit]),
      vertical("rhythm.line.limit", if (limit < marks$edge) limit)
    )
  )
  do.call(grid::grobTree, Filter(Negate(is.null), grobs))
}
