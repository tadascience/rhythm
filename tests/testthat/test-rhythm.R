spans <- function(r) unname(Map(c, r$ribbons$start, r$ribbons$end))

test_that("a month has a dot per active day", {
  r <- month(december(c(2, 2, 3, 9)))
  expect_s3_class(r, "rhythm")
  expect_equal(nrow(r$slots), 31)
  expect_equal(r$dots$at, c(2, 3, 9))
  expect_equal(r$dots$ribbon, c(1, 1, 2))
  expect_equal(spans(r), list(c(2, 3), c(9, 9)))
})

test_that("ribbons go over a weekend, and over nothing else", {
  # 4 December 2026 is a Friday.
  expect_equal(spans(month(december(c(4, 7)))), list(c(4, 7)))
  expect_equal(spans(month(december(c(5, 7)))), list(c(5, 7)))
  expect_equal(spans(month(december(c(4, 6)))), list(c(4, 6)))
  expect_equal(spans(month(december(c(3, 7)))), list(c(3, 3), c(7, 7)))
  expect_equal(spans(month(december(c(4, 8)))), list(c(4, 4), c(8, 8)))
})

test_that("ribbons do not join activities", {
  r <- month(december(c(2, 3), c("a", "b")))
  expect_equal(spans(r), list(c(2, 2), c(3, 3)))
})

test_that("rows are ordered by group, first activity, and name", {
  data <- december(
    c(9, 2, 5, 5, 1),
    c("late", "early", "Same", "also", "apart")
  )
  expect_equal(
    month(data)$rows$activity,
    c("apart", "early", "also", "Same", "late")
  )
  r <- month(data, groups = list(First = "late", Second = c("S*", "early")))
  expect_equal(
    r$rows$activity,
    c("late", "early", "Same", "apart", "also")
  )
  expect_equal(
    as.character(r$rows$group),
    c("First", "Second", "Second", "Other", "Other")
  )
})

test_that("only the period is kept", {
  data <- december(c(0, 1, 31, 32), c("before", "in", "in", "after"))
  r <- month(data, known_until = as.Date("2027-01-31"))
  expect_equal(r$rows$activity, "in")
  expect_equal(r$dots$at, c(1, 31))
})

test_that("a period can be empty", {
  for (data in list(december(40), december(1)[0, ])) {
    r <- month(data, known_until = as.Date("2027-01-31"))
    expect_equal(nrow(r$dots), 0)
    expect_equal(nrow(r$ribbons), 0)
    expect_equal(nrow(r$rows), 0)
    expect_equal(nrow(r$slots), 31)
  }
})

test_that("no activity, not known yet and future are told apart", {
  local_now()
  status <- function(...) as.character(month(december(2), ...)$slots$status)
  s <- status(known_until = as.Date("2026-12-10"))
  expect_equal(
    s[c(1, 10, 11, 14, 15)],
    rep(
      c("known", "unknown", "future"),
      c(2, 2, 1)
    )
  )
  # Now, by default: the day is not over.
  s <- status(known_until = NULL)
  expect_equal(s[13:15], c("known", "partial", "future"))
})

test_that("activity after `known_until` is an error", {
  expect_snapshot(
    error = TRUE,
    month(december(c(2, 12)), known_until = as.Date("2026-12-10"))
  )
  at <- function(time) as.POSIXct(time, tz = "UTC")
  data <- data.frame(time = at("2026-12-10 12:00:00"), activity = "a")
  expect_error(
    month(data, known_until = at("2026-12-10 11:00:00")),
    class = "rhythm_error_data"
  )
  expect_no_error(month(data, known_until = at("2026-12-10 12:00:00")))
})

test_that("times are read in the time zone", {
  data <- data.frame(
    time = as.POSIXct("2026-12-10 23:30:00", tz = "UTC"),
    activity = "a"
  )
  expect_equal(month(data)$dots$at, 10)
  expect_equal(month(data, tz = "Europe/Paris")$dots$at, 11)
  expect_error(month(data, tz = "Paris"), "time zone")
})

test_that("events add up as asked", {
  data <- december(
    c(2, 2, 2, 2, 3),
    type = c("commit", "commit", "review", "note", "note"),
    count = c(5, 1, 2, 4, 1)
  )
  expect_equal(month(data)$dots$count, c(12, 1))
  r <- month(data, count = c(commit = "once", note = "presence"))
  expect_equal(r$dots$count, c(3, 0))
  expect_error(month(data, count = c(commit = "twice")), "each")
  expect_error(month(december(2), count = c(commit = "once")), "type")
})

test_that("data without counts or types has no count", {
  expect_equal(month(december(2))$dots$count, NA_real_)
  expect_equal(month(december(2, type = "x"))$dots$count, 1)
})

test_that("groups come from a column too", {
  data <- december(1:3, c("a", "b", "c"), group = c("Z", NA, "A"))
  r <- month(data)
  expect_equal(levels(r$rows$group), c("Z", "A", "Other"))
  expect_equal(r$rows$activity, c("a", "c", "b"))
  expect_true(all(is.na(month(december(1))$rows$group)))
  expect_error(
    month(december(1:2, "a", group = c("X", "Y"))),
    class = "rhythm_error_data"
  )
})

test_that("the first group that matches is used, and a dot is only a dot", {
  data <- december(1:3, c("ada/engine", "ada/notes", "adaXnotes"))
  r <- month(data, groups = list(One = "ada/engine", All = "ada/*"))
  expect_equal(as.character(r$rows$group), c("One", "All", "Other"))
  r <- month(december(1, "axb"), groups = list(G = "a.b"))
  expect_equal(as.character(r$rows$group), "Other")
  expect_error(month(data, groups = c(One = "a")), "named list")
})

test_that("data is checked", {
  expect_error(month(1), class = "rhythm_error_data")
  expect_snapshot(error = TRUE, month(data.frame(x = 1)))
  expect_error(
    month(data.frame(time = "2026-12-01", activity = "a")),
    class = "rhythm_error_data"
  )
  expect_error(month(december(1, count = -1)), class = "rhythm_error_data")
  expect_error(month(december(NA)), class = "rhythm_error_data")
})

test_that("a rhythm is printed", {
  expect_snapshot(month(december(c(2, 3), c("a", "b"))))
})

at <- function(...) {
  data.frame(
    time = as.POSIXct(paste("2026-12-11", c(...)), tz = "Europe/Paris"),
    activity = "a"
  )
}

friday <- function(data, ..., view = "2026-12-11", tz = "Europe/Paris") {
  month(data, ..., view = view, tz = tz)
}

test_that("a day has a dot per active half hour", {
  r <- friday(at("00:00", "09:29", "09:30", "09:59", "23:59"))
  expect_equal(nrow(r$slots), 48)
  expect_equal(r$dots$at, c(1, 19, 20, 48))
  expect_equal(r$slots$start[c(1, 20, 48)], c("00:00", "09:30", "23:30"))
})

test_that("in a day, ribbons go over one empty half hour", {
  expect_equal(spans(friday(at("09:00", "10:00"))), list(c(19, 21)))
  expect_equal(spans(friday(at("09:00", "10:30"))), list(c(19, 19), c(22, 22)))
})

test_that("a day is the one of the time zone", {
  late <- data.frame(
    time = as.POSIXct("2026-12-10 23:15:00", tz = "UTC"),
    activity = "a"
  )
  expect_equal(friday(late)$dots$at, 1)
  expect_equal(nrow(friday(late, tz = "UTC")$dots), 0)
})

test_that("a day has 48 half hours when clocks change", {
  day <- function(view, times) {
    data <- data.frame(time = as.POSIXct(times, tz = "UTC"), activity = "a")
    friday(data, view = view)$dots
  }
  # 02:15 happens twice in Paris on 25 October 2026.
  autumn <- day("2026-10-25", c("2026-10-25 00:15:00", "2026-10-25 01:15:00"))
  expect_equal(autumn$at, 5)
  # 03:00 follows 01:59 on 29 March 2026.
  spring <- day("2026-03-29", c("2026-03-29 00:45:00", "2026-03-29 01:00:00"))
  expect_equal(spring$at, c(4, 7))
})

test_that("a day in progress is known until now", {
  local_now()
  data <- data.frame(
    time = as.POSIXct("2026-12-14 08:10:00", tz = "UTC"),
    activity = "a"
  )
  r <- friday(data, view = "today", known_until = NULL)
  # It is 10:00 in Paris.
  expect_equal(
    as.character(r$slots$status[c(20, 21, 22)]),
    c("known", "partial", "future")
  )
  past <- friday(at("09:00"), known_until = as.Date("2026-12-11"))
  expect_true(all(past$slots$status == "known"))
  not_yet <- friday(at("09:00")[0, ], known_until = as.Date("2026-12-10"))
  expect_true(all(not_yet$slots$status == "unknown"))
})

test_that("a day needs times", {
  expect_error(
    month(december(11), view = "2026-12-11"),
    class = "rhythm_error_data"
  )
})

test_that("a week does not join its weekend to anything", {
  r <- month(december(c(7, 8, 11, 13)), view = "2026-W50")
  expect_equal(nrow(r$slots), 7)
  expect_equal(spans(r), list(c(1, 2), c(5, 5), c(7, 7)))
})

# A dot on each of these days.
on <- function(...) data.frame(time = as.Date(c(...)), activity = "a")

long <- function(data, view, known_until = as.Date("2040-01-01"), ...) {
  rhythm(data, view, known_until = known_until, tz = "UTC", ...)
}

test_that("a quarter has a dot per active week, from Monday", {
  # 2026-W50 goes from 7 to 13 December.
  r <- long(on("2026-12-07", "2026-12-13", "2026-12-14"), "2026-Q4")
  expect_equal(r$slots$start[r$dots$at], as.Date(c("2026-12-07", "2026-12-14")))
  expect_equal(nrow(r$slots), 14)
  expect_equal(spans(r), list(c(11, 12)))
  apart <- long(on("2026-12-01", "2026-12-14"), "2026-Q4")
  expect_equal(nrow(apart$ribbons), 2)
})

test_that("weeks cut by the edges only count what is in the period", {
  # Thursday 1 October 2026 and Thursday 31 December 2026.
  days <- on("2026-09-30", "2026-10-01", "2026-12-31", "2027-01-01")
  r <- long(cbind(days, count = c(100, 1, 2, 100)), "2026-Q4")
  expect_equal(r$dots$at, c(1, 14))
  expect_equal(r$dots$count, c(1, 2))
  expect_equal(r$slots$start[1:2], as.Date(c("2026-10-01", "2026-10-05")))
})

test_that("years start on any day, and have 53 or 54 weeks", {
  # 2018 starts on a Monday, and the next ones cover the other days.
  # 2012 is a leap year that starts on a Sunday.
  years <- c(2018, 2019, 2020, 2021, 2022, 2023, 2026, 2012, 2028)
  for (year in years) {
    first <- as.Date(paste0(year, "-01-01"))
    last <- as.Date(paste0(year, "-12-31"))
    days <- seq(first, last, by = "day")
    r <- long(
      data.frame(time = days, activity = "a", count = 1),
      as.character(year)
    )
    weeks <- unique(format(days - days_since_monday(days)))
    expect_equal(r$dots$at, seq_along(weeks))
    expect_equal(nrow(r$slots), length(weeks))
    expect_equal(sum(r$dots$count), length(days))
    expect_equal(r$slots$start[1], first)
  }
  expect_equal(nrow(long(on("2012-01-01"), "2012")$slots), 54)
})

test_that("a week in progress is partly known", {
  local_now()
  status <- function(known_until) {
    r <- long(on("2026-12-01"), "2026-Q4", known_until)
    as.character(r$slots$status[11:13])
  }
  expect_equal(status(NULL), c("known", "partial", "future"))
  expect_equal(status(as.Date("2026-12-13")), c("known", "unknown", "future"))
  expect_equal(status(as.Date("2026-12-12")), c("partial", "unknown", "future"))
  # A Sunday that is not over.
  sunday <- as.POSIXct("2026-12-13 20:00:00", tz = "UTC")
  expect_equal(status(sunday), c("partial", "unknown", "future"))
})

test_that("activities that start in the same week are ordered by day", {
  data <- cbind(on("2026-12-09", "2026-12-08")[1], activity = c("a", "b"))
  expect_equal(long(data, "2026")$rows$activity, c("b", "a"))
})

test_that("a long range has a dot per week", {
  skip_if_not_installed("lubridate")
  view <- lubridate::interval(as.Date("2026-11-30"), as.Date("2027-01-10"))
  r <- long(on("2026-12-31", "2027-01-01", "2027-01-04"), view)
  expect_equal(nrow(r$slots), 6)
  expect_equal(r$dots$at, c(5, 6))
})
