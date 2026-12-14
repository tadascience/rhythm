#' Draw a rhythm
#'
#' `plot()` draws what [rhythm()] prepared: a row per activity, a ribbon
#' where it went on, and a small dot for each active moment. `save_rhythm()`
#' writes it to a file, with a height that suits the number of rows.
#'
#' The graph is a ggplot: change it with `+`. As any ggplot, it is drawn when it
#' is printed, so a loop or a function needs `print(plot(x))`. See [theme_rhythm()] for what is
#' behind the data.
#'
#' @section Colour:
#' When the data has counts, or types of events, a ribbon is darker where there
#' was more. The scale is logarithmic. Between two dots, the colour goes from one
#' to the other and is not data.
#'
#' Each group has a colour. Only its hue is used: all groups get the same
#' `lightness`, and are equally vivid, so that the same count looks the same in
#' each. Some hues look alike to colour-blind people, which is why groups are
#' apart.
#'
#' @param x An object made by [rhythm()].
#' @param ... For `save_rhythm()`, passed to [ggplot2::ggsave()]. For `plot()`,
#'   nothing: the other arguments need their names.
#' @param colours The colours of the groups, as a vector named after them.
#'   Without groups, a single colour.
#' @param lightness How light the colours of the groups are, from 40 to 80.
#'   `NULL` uses the colours as they are given. It is for the heat scale only:
#'   other graphs always use them as given.
#' @param volume How counts are shown: as `"heat"`, or as the `"size"` of the
#'   dots. Data without counts has dots of a single size.
#' @param extent `"period"` shows the whole period, so that one compares with
#'   another. `"activity"` goes from the first to the last active moment.
#' @param separator What separates the parts of a name. Those before the last
#'   one are in grey. `NULL` for names without parts.
#' @param caption The text under the graph. By default it says what the colours
#'   mean.
#' @return `plot()` returns a ggplot. `save_rhythm()` returns the path of
#'   the file, invisibly.
#' @export
#' @examples
#' activity <- data.frame(
#'   time = as.Date("2026-12-01") + c(0, 1, 3, 6, 7, 2, 3, 8),
#'   activity = rep(c("ada/engine", "ada/notes"), c(5, 3)),
#'   count = c(1, 4, 12, 3, 1, 1, 2, 30)
#' )
#' r <- rhythm(
#'   activity,
#'   "2026-12",
#'   known_until = as.Date("2026-12-13"),
#'   groups = list(Engines = "ada/engine", Writing = "ada/notes")
#' )
#' plot(r)
#' plot(r, colours = c(Engines = "#7A4FB5", Writing = "#B5651D"))
#' plot(r, volume = "size", extent = "activity")
plot.rhythm <- function(
  x,
  ...,
  colours = NULL,
  lightness = 62,
  volume = c("heat", "size"),
  extent = c("period", "activity"),
  separator = "/",
  caption = NULL
) {
  rlang::check_dots_empty()
  volume <- rlang::arg_match(volume)
  extent <- rlang::arg_match(extent)
  check_lightness(lightness)
  counted <- nrow(x$dots) > 0 && !anyNA(x$dots$count)
  heat <- counted && volume == "heat"
  colours <- group_colours(x$rows, colours)
  if (heat && !is.null(lightness)) {
    colours <- even_colours(colours, lightness)
  }
  if (missing(caption)) {
    caption <- if (heat) heat_caption(x)
  }

  height <- row_heights(x$rows, gap = if (heat) 0.35 else 0)
  size <- max(height, 0)
  dots <- x$dots
  dots$y <- height[dots$row]
  grouped <- !is.null(names(colours))
  dots$group <- if (grouped) {
    factor(x$rows$group[dots$row], names(colours))
  } else {
    factor(rep("all", nrow(dots)))
  }
  fill <- if (grouped) colours else c(all = colours)

  limits <- x_limits(x, extent)
  axis <- x_axis(x, limits)
  layers <- if (heat) {
    heat_layers(x, dots, fill, diff(limits))
  } else {
    dot_layers(x, dots, fill, counted)
  }
  ggplot2::ggplot() +
    layers +
    ggplot2::scale_fill_manual(
      name = NULL,
      values = fill,
      guide = if (grouped) {
        ggplot2::guide_legend(
          override.aes = list(size = if (heat) 4.5 else 3.2),
          order = 1
        )
      } else {
        "none"
      }
    ) +
    ggplot2::scale_x_continuous(
      breaks = axis$at,
      labels = axis$label,
      limits = limits,
      expand = ggplot2::expansion(0),
      position = "top",
      # Months are written from where they start.
      guide = if (x$view$unit == "week") {
        ggplot2::guide_axis(
          theme = ggplot2::theme(
            axis.text.x.top = ggplot2::element_text(hjust = 0)
          )
        )
      } else {
        ggplot2::guide_axis()
      },
      oob = function(x, ...) x
    ) +
    ggplot2::scale_y_continuous(
      breaks = rev(height),
      labels = rev(row_labels(x$rows$activity, separator)),
      limits = c(0.55, max(size, 1) + 0.45),
      expand = ggplot2::expansion(0)
    ) +
    coord_rhythm(marks_of(x), height, size) +
    ggplot2::labs(caption = caption) +
    theme_rhythm() +
    # The last hour is written across the edge.
    if (x$view$unit == "half-hour") {
      ggplot2::theme(plot.margin = ggplot2::margin(6, 24, 6, 8))
    }
}

#' @param plot A graph made by `plot()`.
#' @param path The file to write. Its extension says in which format.
#' @param width,dpi The width in inches, and the resolution.
#' @rdname plot.rhythm
#' @export
save_rhythm <- function(plot, path, width = 12.7, dpi = 170, ...) {
  size <- if (inherits(plot, "ggplot")) plot$coordinates$size
  if (is.null(size)) {
    cli::cli_abort(
      "{.arg plot} must be made by {.fn plot}, from a {.cls rhythm}."
    )
  }
  ggplot2::ggsave(
    path,
    plot,
    width = width,
    height = 1.2 + size * 0.317,
    dpi = dpi,
    bg = "white",
    ...
  )
  invisible(path)
}

check_lightness <- function(lightness, call = rlang::caller_env()) {
  valid <- is.null(lightness) ||
    (is.numeric(lightness) &&
      length(lightness) == 1L &&
      !is.na(lightness) &&
      lightness >= 40 &&
      lightness <= 80)
  if (!valid) {
    cli::cli_abort(
      "{.arg lightness} must be a number from 40 to 80, or {.code NULL}.",
      call = call
    )
  }
}

# How high each row is, from the first at the top to the last at 1.
row_heights <- function(rows, gap) {
  n <- nrow(rows)
  if (!n) {
    return(numeric())
  }
  group <- as.integer(rows$group)
  group[is.na(group)] <- 0L
  from_top <- seq_len(n) + gap * cumsum(c(FALSE, group[-1] != group[-n]))
  from_top[n] + 1 - from_top
}

x_limits <- function(x, extent) {
  n <- nrow(x$slots)
  if (extent == "period" || !nrow(x$dots)) {
    return(c(0.5, n + 0.5))
  }
  first <- max(min(x$dots$at) - 1, 1)
  last <- min(max(x$dots$at) + 1, n)
  if (x$view$unit == "half-hour") {
    # Whole hours.
    first <- first - (first + 1) %% 2
    last <- last + last %% 2
  }
  c(first - 0.5, last + 0.5)
}

x_axis <- function(x, limits) {
  if (x$view$unit == "half-hour") {
    # Every hour when there are few, and every two hours otherwise.
    hours <- seq(0, 24, by = if (diff(limits) > 24) 2 else 1)
    return(list(at = 2 * hours + 0.5, label = sprintf("%02d:00", hours)))
  }
  if (x$view$unit == "week") {
    return(month_axis(x$view, limits))
  }
  list(
    at = x$slots$at,
    label = format(
      x$slots$start,
      if (x$view$kind == "weekly") "%a %d" else "%d"
    )
  )
}

# Where a day starts, when there is a dot per week.
day_position <- function(day, view) {
  0.5 + as.numeric(day - monday_of(view$first)) / 7
}

# The first days of the months that have a line: all of them, unless there are
# too many to read their names.
month_starts <- function(view) {
  first <- as.Date(format(view$first, "%Y-%m-01"))
  starts <- seq(first, view$last, by = "month")
  every <- if (length(starts) <= 18) {
    1
  } else if (length(starts) <= 60) {
    3
  } else {
    12
  }
  keep <- (as.integer(format(starts, "%m")) - 1) %% every == 0
  starts[keep]
}

month_axis <- function(view, limits) {
  starts <- month_starts(view)
  at <- day_position(pmax(starts, view$first), view)
  label <- format(starts, "%b")
  # In a range of several years, January is the year.
  if (format(view$first, "%Y") != format(view$last, "%Y")) {
    january <- format(starts, "%m") == "01"
    label[january] <- format(starts[january], "%Y")
  }
  # A month that is cut on the left is written at the edge, if it has room.
  cut <- at < limits[1] & c(at[-1], Inf) > limits[1]
  at[cut] <- limits[1]
  shown <- which(at >= limits[1] & at <= limits[2])
  if (length(shown) > 1 && diff(at[shown[1:2]]) < 0.04 * diff(limits)) {
    shown <- shown[-1]
  }
  list(at = at[shown], label = label[shown])
}

# As in "events in a day".
in_unit <- function(unit) {
  if (unit == "half-hour") "half an hour" else paste("a", unit)
}

# Markdown, in which the names are only text.
row_labels <- function(activity, separator) {
  if (!length(activity)) {
    return(character())
  }
  before <- rep("", length(activity))
  if (!is.null(separator) && nzchar(separator)) {
    parts <- strsplit(activity, separator, fixed = TRUE)
    last <- vapply(parts, function(p) p[length(p)] %||% "", "")
    ends <- endsWith(activity, paste0(separator, last)) & nzchar(last)
    before[ends] <- substr(
      activity[ends],
      1,
      nchar(activity[ends]) - nchar(last[ends])
    )
  }
  name <- substring(activity, nchar(before) + 1)
  paste0(
    ifelse(
      nzchar(before),
      paste0('<span style="color: #727A84;">', as_text(before), "</span>"),
      ""
    ),
    "<strong>",
    as_text(name),
    "</strong>"
  )
}

# Every punctuation sign becomes a character reference. Some are markup, and
# Markdown also changes quotes and dots for nicer ones.
#
# Links are found after that, in text that nothing interrupts: `www.`, `://` and
# `@` make one, and it cannot be drawn. An empty tag before them prevents it.
as_text <- function(text) {
  link <- "(?<=www)(?=[.])|(?=://)|(?=@)"
  vapply(
    strsplit(gsub(link, "\u0001", text, perl = TRUE, ignore.case = TRUE), ""),
    function(characters) {
      markup <- grepl("[!-/:-@[-`{-~]", characters, perl = TRUE)
      code <- vapply(characters[markup], utf8ToInt, integer(1))
      characters[markup] <- sprintf("&#%d;", code)
      characters[characters == "\u0001"] <- "<span></span>"
      paste(characters, collapse = "")
    },
    ""
  )
}

heat_caption <- function(x) {
  range <- format(range(x$dots$count), trim = TRUE, big.mark = ",")
  more <- paste("The darker, the more events in", in_unit(x$view$unit))
  if (range[1] == range[2]) {
    return(paste0(more, "."))
  }
  sprintf("%s: from %s to %s.", more, range[1], range[2])
}

# From 0 to 1, on a logarithmic scale. It reaches 1 at ten events at least, so
# that a quiet period is not drawn as a busy one.
heat_of <- function(count, most) log1p(count) / log1p(max(10, most))

heat_layers <- function(x, dots, colours, width) {
  most <- max(dots$count)
  dots$heat <- heat_of(dots$count, most)
  dots$colour <- paint(dots$group, dots$heat, colours)
  ribbons <- heat_ribbons(dots, width)
  ribbons$colour <- paint(ribbons$group, ribbons$heat, colours)
  ends <- dots[
    !duplicated(dots$ribbon) | !duplicated(dots$ribbon, fromLast = TRUE),
  ]
  list(
    # Hidden by the ribbons: it is there for the legend.
    ggplot2::geom_point(
      data = dots,
      ggplot2::aes(.data$at, .data$y, fill = .data$group),
      shape = 21,
      size = 1,
      colour = "white",
      stroke = 0.45
    ),
    # Round ends first. The ribbon covers the half that is inside it.
    ggplot2::geom_segment(
      data = ends,
      ggplot2::aes(
        x = .data$at - 1e-4,
        xend = .data$at + 1e-4,
        y = .data$y,
        yend = .data$y
      ),
      colour = ends$colour,
      linewidth = 5.5,
      lineend = "round"
    ),
    if (nrow(ribbons)) {
      ggplot2::geom_segment(
        data = ribbons,
        ggplot2::aes(
          x = .data$x,
          xend = .data$xend,
          y = .data$y,
          yend = .data$y
        ),
        colour = ribbons$colour,
        linewidth = 5.5
      )
    },
    ggplot2::geom_point(
      data = dots,
      ggplot2::aes(.data$at, .data$y),
      shape = 16,
      size = 0.55,
      colour = "white"
    )
  )
}

paint <- function(group, heat, colours) {
  painted <- character(length(heat))
  for (name in names(colours)) {
    of <- which(group == name)
    painted[of] <- heat_colours(colours[[name]], heat[of])
  }
  painted
}

# Ribbons cut in short pieces, each with its heat. Moments that a ribbon
# bridges have none.
# Pieces are narrow enough for the colours to look continuous, also when the
# graph has few moments, and each is wide.
heat_ribbons <- function(dots, width = 31) {
  pieces <- max(24, ceiling(31 * 24 / width))
  cut <- lapply(split(dots, dots$ribbon), function(d) {
    if (nrow(d) < 2L) {
      return(NULL)
    }
    last <- max(d$at)
    at <- seq(d$at[1], last)
    heat <- rep(0, length(at))
    heat[match(d$at, at)] <- d$heat
    edges <- seq(at[1], last, by = 1 / pieces)
    middles <- edges[-1] - 1 / (2 * pieces)
    data.frame(
      x = edges[-length(edges)],
      # Each goes on under the next ones. A piece can be narrower than a pixel,
      # and what is behind the ribbon would show between two that only touch.
      xend = pmin(edges[-1] + 4 / pieces, last),
      y = d$y[1],
      group = d$group[1],
      heat = stats::approx(at, heat, middles)$y
    )
  })
  cut <- do.call(rbind, cut)
  cut %||%
    data.frame(
      x = numeric(),
      xend = numeric(),
      y = numeric(),
      group = character(),
      heat = numeric()
    )
}

dot_layers <- function(x, dots, colours, counted) {
  joined <- x$ribbons[x$ribbons$end > x$ribbons$start, ]
  of <- match(joined$ribbon, dots$ribbon)
  joined$y <- dots$y[of]
  joined$group <- dots$group[of]
  list(
    ggplot2::geom_segment(
      data = joined,
      ggplot2::aes(
        x = .data$start,
        xend = .data$end,
        y = .data$y,
        yend = .data$y,
        colour = .data$group
      ),
      linewidth = 5.5,
      alpha = 0.3,
      lineend = "round"
    ),
    ggplot2::scale_colour_manual(values = colours, guide = "none"),
    if (counted) {
      sized_dots(dots, x$view$unit)
    } else {
      ggplot2::geom_point(
        data = dots,
        ggplot2::aes(.data$at, .data$y, fill = .data$group),
        shape = 21,
        size = 3.2,
        colour = "white",
        stroke = 0.45
      )
    }
  )
}

sized_dots <- function(dots, unit) {
  most <- max(dots$count)
  if (unit == "half-hour") {
    # The same sizes every day, unless a day is out of the ordinary.
    breaks <- c(1, 5, 10)
    range <- c(2, 6.5)
    limits <- c(min(1, dots$count), max(10, most))
  } else {
    breaks <- c(1, 10, 50, 200)
    breaks <- breaks[seq_len(max(2L, findInterval(most - 1, breaks) + 1L))]
    breaks <- breaks[!is.na(breaks)]
    range <- c(1.8, 6)
    limits <- c(0, max(breaks, most))
  }
  list(
    ggplot2::geom_point(
      data = dots,
      ggplot2::aes(.data$at, .data$y, fill = .data$group, size = .data$count),
      shape = 21,
      colour = "white",
      stroke = 0.45
    ),
    ggplot2::scale_size(
      name = paste("Events in", in_unit(unit)),
      range = range,
      breaks = breaks,
      limits = limits,
      guide = ggplot2::guide_legend(
        override.aes = list(fill = "#727A84"),
        order = 2
      )
    )
  )
}
