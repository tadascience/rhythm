period <- function(view, tz = "UTC") {
  v <- read_view(view, tz)
  c(v$kind, format(v$first), format(v$last), v$unit)
}

test_that("a view names a period", {
  expect_equal(
    period("2026-12-12"),
    c("daily", "2026-12-12", "2026-12-12", "half-hour")
  )
  expect_equal(
    period("2026-W50"),
    c("weekly", "2026-12-07", "2026-12-13", "day")
  )
  expect_equal(
    period("2026-12"),
    c("monthly", "2026-12-01", "2026-12-31", "day")
  )
  expect_equal(
    period("2026-Q4"),
    c("quarterly", "2026-10-01", "2026-12-31", "week")
  )
  expect_equal(
    period("2026"),
    c("annual", "2026-01-01", "2026-12-31", "week")
  )
})

test_that("leap years have their day", {
  expect_equal(period("2028-02")[3], "2028-02-29")
  expect_equal(period("2028-02-29")[2], "2028-02-29")
  expect_equal(period("2026-02")[3], "2026-02-28")
  expect_error(period("2026-02-29"), class = "rhythm_error_view")
})

test_that("weeks are ISO weeks around New Year", {
  expect_equal(period("2026-W01")[2:3], c("2025-12-29", "2026-01-04"))
  expect_equal(period("2026-W53")[2:3], c("2026-12-28", "2027-01-03"))
  expect_equal(period("2027-W01")[2:3], c("2027-01-04", "2027-01-10"))
  expect_error(period("2027-W53"), class = "rhythm_error_view")
  expect_error(period("2026-W00"), class = "rhythm_error_view")
})

test_that("relative views are calendar periods", {
  local_now()
  expect_equal(period("today")[2], "2026-12-14")
  expect_equal(period("yesterday")[2], "2026-12-13")
  expect_equal(period("this week")[2:3], c("2026-12-14", "2026-12-20"))
  expect_equal(period("last week")[2:3], c("2026-12-07", "2026-12-13"))
  expect_equal(period("this month")[2:3], c("2026-12-01", "2026-12-31"))
  expect_equal(period("last month")[2:3], c("2026-11-01", "2026-11-30"))
  expect_equal(period("this quarter")[2:3], c("2026-10-01", "2026-12-31"))
  expect_equal(period("last quarter")[2:3], c("2026-07-01", "2026-09-30"))
  expect_equal(period("this year")[2], "2026-01-01")
  expect_equal(period("last year")[2:3], c("2025-01-01", "2025-12-31"))
})

test_that("relative views cross New Year", {
  local_now("2027-01-02 12:00:00")
  expect_equal(period("last month")[2:3], c("2026-12-01", "2026-12-31"))
  expect_equal(period("last quarter")[2:3], c("2026-10-01", "2026-12-31"))
  expect_equal(period("this week")[2:3], c("2026-12-28", "2027-01-03"))
})

test_that("today depends on the time zone", {
  local_now("2026-12-13 23:30:00")
  expect_equal(period("today", "UTC")[2], "2026-12-13")
  expect_equal(period("today", "Europe/Paris")[2], "2026-12-14")
})

test_that("a date is that day", {
  expect_equal(period(as.Date("2026-12-12"))[1:2], c("daily", "2026-12-12"))
})

test_that("an interval is any range, with both ends", {
  skip_if_not_installed("lubridate")
  range <- function(from, to, ...) {
    lubridate::interval(as.Date(from), as.Date(to), ...)
  }
  expect_equal(
    period(range("2026-12-04", "2026-12-13")),
    c("range", "2026-12-04", "2026-12-13", "day")
  )
  expect_equal(period(range("2026-12-04", "2026-12-04"))[4], "half-hour")
  expect_equal(period(range("2026-12-01", "2026-12-31"))[4], "day")
  expect_equal(period(range("2026-12-01", "2027-01-01"))[4], "week")
  # Dates stay what they are in a time zone where midnight UTC is the day before.
  expect_equal(
    period(range("2026-12-04", "2026-12-13"), "America/New_York")[2:3],
    c("2026-12-04", "2026-12-13")
  )
  expect_error(
    period(range("2026-12-13", "2026-12-04")),
    class = "rhythm_error_view"
  )
  expect_error(period(lubridate::weeks(1)), class = "rhythm_error_view")
})

test_that("anything else is an error that says what is accepted", {
  local_now()
  expect_snapshot(error = TRUE, month(december(1), view = "2026-13"))
  for (view in list(
    "last 10 days",
    "2026-Q5",
    "",
    2026,
    NA,
    NULL,
    c("a", "b")
  )) {
    expect_error(period(view), class = "rhythm_error_view")
  }
})
