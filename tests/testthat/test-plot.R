drawn <- function(plot) {
  grDevices::pdf(NULL)
  on.exit(grDevices::dev.off())
  grob <- ggplot2::ggplotGrob(plot)
  grid::grid.draw(grob)
  invisible(grob)
}

counts <- function() {
  data.frame(
    time = as.Date("2026-12-01") + c(1, 2, 3, 6, 9, 3),
    activity = c(rep("ada/engine", 5), "ada/notes"),
    count = c(1, 5, 60, 2, 1, 3)
  )
}

grouped <- function(...) {
  month(
    counts(),
    known_until = as.Date("2026-12-13"),
    groups = list(Engines = "ada/engine", Writing = "ada/notes"),
    ...
  )
}

test_that("every kind of graph is drawn, without a warning", {
  plain <- counts()[c("time", "activity")]
  for (r in list(grouped(), month(counts()), month(plain))) {
    for (volume in c("heat", "size")) {
      for (extent in c("period", "activity")) {
        plot <- plot(r, volume = volume, extent = extent)
        expect_s3_class(plot, "ggplot")
        expect_no_warning(drawn(plot))
      }
    }
  }
})

test_that("periods with little in them are drawn", {
  for (data in list(counts()[0, ], counts()[1, ], december(1))) {
    expect_no_warning(drawn(plot(month(data))))
  }
  none <- transform(counts(), type = "x")
  expect_no_warning(drawn(plot(month(none, count = c(x = "presence")))))
})

test_that("groups are apart in a heat scale only", {
  r <- grouped()
  expect_equal(plot(r)$coordinates$rows, c(2.35, 1))
  expect_equal(plot(r, volume = "size")$coordinates$rows, c(2, 1))
})

test_that("the background has a panel per group", {
  expect_equal(
    row_blocks(c(4.35, 3.35, 2, 1)),
    data.frame(bottom = c(2.9, 0.55), top = c(4.8, 2.45))
  )
  expect_equal(row_blocks(3:1), data.frame(bottom = 0.55, top = 3.45))
})

test_that("ribbons fade where they bridge a weekend", {
  dots <- data.frame(
    at = c(4, 7),
    y = 1,
    group = "all",
    heat = c(1, 0.5),
    ribbon = 1
  )
  ribbon <- heat_ribbons(dots)
  expect_equal(range(ribbon$x, ribbon$xend), c(4, 7))
  expect_true(all(ribbon$heat[ribbon$x >= 5 & ribbon$x < 6] == 0))
  expect_gt(ribbon$heat[1], 0.9)
  # Pieces overlap, or what is behind them shows as stripes.
  n <- nrow(ribbon)
  expect_true(all(ribbon$xend[-n] > ribbon$x[-1] + 1e-3))
})

test_that("a quiet period is not drawn as a busy one", {
  expect_lt(heat_of(1, 1), 0.5)
  expect_equal(heat_of(500, 500), 1)
})

test_that("the extent changes the axis only", {
  r <- grouped()
  expect_equal(x_limits(r, "period"), c(0.5, 31.5))
  expect_equal(x_limits(r, "activity"), c(0.5, 11.5))
  late <- month(december(c(30, 31)))
  expect_equal(x_limits(late, "activity"), c(28.5, 31.5))
})

test_that("names are text, not markup", {
  expect_equal(
    row_labels(c("ada/engine", "a/b/c", "plain", "end/"), "/"),
    c(
      '<span style="color: #727A84;">ada&#47;</span><strong>engine</strong>',
      '<span style="color: #727A84;">a&#47;b&#47;</span><strong>c</strong>',
      "<strong>plain</strong>",
      "<strong>end&#47;</strong>"
    )
  )
  expect_equal(row_labels("a/b", NULL), "<strong>a&#47;b</strong>")
  expect_equal(as_text("a<b>"), "a&#60;b&#62;")
})

# The text that is drawn for a label, without its spaces.
shown <- function(label) {
  grDevices::pdf(NULL)
  on.exit(grDevices::dev.off())
  texts <- function(grob) {
    children <- unlist(lapply(grob$children, texts))
    c(if (inherits(grob, "text")) as.character(grob$label), children)
  }
  paste(texts(gridtext::richtext_grob(label)), collapse = "")
}

test_that("names are drawn as they are", {
  names <- c(
    "**bold** <c> & _x_",
    "src='x' \"y\"",
    "wait... a--b 1/2 (c)",
    "www.example.org",
    "http://example.org/a",
    "ada@example.org",
    "# 1. title",
    "ada/it's",
    "caf\u00e9/na\u00efve",
    rawToChar(as.raw(33:126))
  )
  for (name in names) {
    expect_equal(shown(row_labels(name, "/")), gsub(" ", "", name))
  }
  expect_no_error(drawn(plot(month(december(seq_along(names), names)))))
})

test_that("the caption says what the colours mean", {
  expect_equal(
    plot(grouped())$labels$caption,
    "The darker, the more events in a day: from 1 to 60."
  )
  expect_null(plot(grouped(), caption = NULL)$labels$caption)
  expect_null(plot(grouped(), volume = "size")$labels$caption)
})

test_that("the theme changes what is behind the data", {
  fill <- function(plot, name) {
    ggplot2::calc_element(name, ggplot2::ggplot_build(plot)$plot$theme)$fill
  }
  p <- plot(grouped())
  expect_equal(fill(p, "rhythm.band"), "#FAE7EE")
  blue <- p + theme_rhythm(accent = "#315CB2")
  expect_equal(fill(blue, "rhythm.band"), tint("#315CB2", 0.24))
  one <- p +
    ggplot2::theme(rhythm.band = ggplot2::element_rect(fill = "grey95"))
  expect_equal(fill(one, "rhythm.band"), "grey95")
  expect_equal(fill(one, "rhythm.band.unknown"), "#FDF8FA")
  expect_no_warning(drawn(one))
  # Another complete theme has no such element, and the defaults are used.
  expect_no_warning(drawn(p + ggplot2::theme_minimal()))
})

test_that("a graph is saved with a height that suits its rows", {
  file <- withr::local_tempfile(fileext = ".png")
  expect_equal(save_rhythm(plot(grouped()), file, dpi = 20), file)
  expect_gt(file.size(file), 500)
  expect_error(save_rhythm(ggplot2::ggplot(), file), "must be made by")
})

test_that("arguments are checked", {
  expect_error(
    plot(grouped(), colour = "red"),
    class = "rlib_error_dots_nonempty"
  )
  for (lightness in list(39, 81, "62", NA_real_, c(50, 60))) {
    expect_error(plot(grouped(), lightness = lightness), "lightness")
  }
  expect_error(plot(grouped(), volume = "loud"), "heat")
})

test_that("days and weeks are drawn", {
  day <- data.frame(
    time = as.POSIXct("2026-12-11 08:10:00", tz = "UTC") + c(0, 40, 300) * 60,
    activity = c("ada/engine", "ada/engine", "ada/notes"),
    count = c(1, 20, 3)
  )
  for (data in list(day, day[c("time", "activity")])) {
    for (view in c("2026-12-11", "2026-W50")) {
      r <- month(data, view = view)
      for (volume in c("heat", "size")) {
        for (extent in c("period", "activity")) {
          plot <- plot(r, volume = volume, extent = extent)
          expect_no_warning(drawn(plot))
        }
      }
    }
  }
  r <- month(day, view = "2026-12-11")
  expect_equal(x_limits(r, "period"), c(0.5, 48.5))
  # From 07:00 to 14:00: the dots are at 08:00, 08:30 and 13:00.
  expect_equal(x_limits(r, "activity"), c(14.5, 28.5))
  expect_match(plot(r)$labels$caption, "events in half an hour")
})

long_view <- function(view, known_until = as.Date("2040-01-01"), data = NULL) {
  rhythm(data %||% counts(), view, known_until = known_until, tz = "UTC")
}

test_that("quarters and years are drawn", {
  skip_if_not_installed("lubridate")
  range <- lubridate::interval(as.Date("2026-11-20"), as.Date("2029-02-10"))
  plain <- counts()[c("time", "activity")]
  for (view in list("2026-Q4", "2026", range)) {
    for (data in list(counts(), plain, plain[0, ])) {
      r <- long_view(view, as.Date("2026-12-15"), data)
      for (volume in c("heat", "size")) {
        for (extent in c("period", "activity")) {
          plot <- plot(r, volume = volume, extent = extent)
          expect_no_warning(drawn(plot))
        }
      }
    }
  }
  expect_match(plot(long_view("2026"))$labels$caption, "events in a week")
})

test_that("months start where they do, also in the middle of a week", {
  # 1 October 2026 is a Thursday, and 1 November a Sunday.
  marks <- marks_of(long_view("2026-Q4"))
  expect_equal(marks$major, 0.5 + c(3, 34, 64) / 7)
  # No line at the edge: 1 January 2018 is a Monday.
  expect_length(marks_of(long_view("2018"))$major, 11)
})

test_that("what is known stops on the right day of a week", {
  limit <- function(...) marks_of(long_view("2026-Q4", ...))$limit
  # Monday 5 October starts the second week.
  expect_equal(limit(as.Date("2026-12-15")), 0.5 + (3 + 76) / 7)
  expect_equal(limit(as.Date("2026-12-31")), 14.5)
  marks <- marks_of(long_view("2026-Q4", as.Date("2026-12-15")))
  expect_equal(marks$bands$right, c(marks$limit, 14.5))
  none <- marks_of(long_view("2026-Q4", as.Date("2026-09-01"), counts()[0, ]))
  expect_equal(none$limit, 0.5)
  expect_false(any(none$bands$known))
})

test_that("months are named, and January is the year in a range of several", {
  view <- function(first, last) {
    new_view("range", as.Date(first), as.Date(last), "week")
  }
  labels <- function(view, limits = c(0.5, Inf)) month_axis(view, limits)$label
  withr::local_locale(LC_TIME = "C")
  expect_equal(labels(read_view("2026", "UTC"), c(0.5, 53.5)), month.abb)
  expect_equal(
    labels(view("2026-11-02", "2027-02-10"), c(0.5, 15.5)),
    c("Nov", "Dec", "2027", "Feb")
  )
  # A month with one day left has no room for its name.
  expect_equal(labels(view("2026-11-30", "2027-01-10"), c(0.5, 7.5))[1], "Dec")
  expect_length(month_starts(view("2026-01-01", "2028-12-31")), 12)
  expect_length(month_starts(view("2020-01-01", "2029-12-31")), 10)
  # Cut on the left, the month is written at the edge.
  cut <- month_axis(read_view("2026", "UTC"), c(47.5, 52.5))
  expect_equal(cut$at[1], 47.5)
  expect_equal(cut$label, c("Nov", "Dec"))
})
