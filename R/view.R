# The current time, in one place so that tests can choose it.
current_time <- function() Sys.time()

# Reads `view`: which days it covers, what a dot stands for, and which empty
# moments a ribbon bridges.
read_view <- function(view, tz, call = rlang::caller_env()) {
  if (inherits(view, "Interval")) {
    return(read_interval(view, call))
  }
  if (inherits(view, "Date") && length(view) == 1L && !is.na(view)) {
    return(day_view(view))
  }
  if (!rlang::is_string(view)) {
    abort_view(view, call)
  }
  relative <- read_relative(view, as.Date(current_time(), tz = tz))
  relative %||% read_named(view) %||% abort_view(view, call)
}

abort_view <- function(view, call) {
  shown <- if (rlang::is_string(view)) {
    "{.arg view} cannot be {.val {view}}."
  } else {
    "{.arg view} cannot be {.obj_type_friendly {view}}."
  }
  cli::cli_abort(
    c(
      shown,
      i = paste(
        "A period: {.val 2026-12-12}, {.val 2026-W50}, {.val 2026-12},",
        "{.val 2026-Q4} or {.val 2026}."
      ),
      i = paste(
        "Relative to today: {.val today}, {.val yesterday}, or {.val this}",
        "or {.val last} and a {.val week}, {.val month}, {.val quarter} or",
        "{.val year}, as in {.val last week}."
      ),
      i = "A date, or a lubridate interval for any other range."
    ),
    class = "rhythm_error_view",
    call = call
  )
}

new_view <- function(kind, first, last, unit, bridge = "none") {
  list(kind = kind, first = first, last = last, unit = unit, bridge = bridge)
}

day_view <- function(day) new_view("daily", day, day, "half-hour", "half-hour")

# `monday` is the first day of the week.
week_view <- function(monday) new_view("weekly", monday, monday + 6, "day")

# `first` is the first day of the period in the next three.
month_view <- function(first) {
  new_view("monthly", first, add_months(first, 1) - 1, "day", "weekend")
}

quarter_view <- function(first) {
  new_view("quarterly", first, add_months(first, 3) - 1, "week")
}

year_view <- function(first) {
  new_view("annual", first, add_months(first, 12) - 1, "week")
}

# `first` is the first day of a month.
add_months <- function(first, n) {
  month <- as.integer(format(first, "%Y")) *
    12L +
    as.integer(format(first, "%m")) -
    1L +
    n
  month_start(month %/% 12L, month %% 12L + 1L)
}

month_start <- function(year, month) {
  as.Date(sprintf("%04d-%02d-01", as.integer(year), as.integer(month)))
}

# 0 on Monday, 6 on Sunday.
days_since_monday <- function(date) (as.POSIXlt(date)$wday + 6L) %% 7L

is_weekend <- function(date) days_since_monday(date) >= 5L

read_named <- function(view) {
  year <- suppressWarnings(as.integer(substr(view, 1, 4)))
  number <- function(from) as.integer(substring(view, from))
  if (grepl("^[0-9]{4}$", view)) {
    return(year_view(month_start(year, 1)))
  }
  if (grepl("^[0-9]{4}-Q[1-4]$", view)) {
    return(quarter_view(month_start(year, 3L * number(7) - 2L)))
  }
  if (grepl("^[0-9]{4}-(0[1-9]|1[0-2])$", view)) {
    return(month_view(month_start(year, number(6))))
  }
  if (grepl("^[0-9]{4}-W[0-9]{2}$", view)) {
    return(read_week(year, number(7)))
  }
  if (grepl("^[0-9]{4}-[0-9]{2}-[0-9]{2}$", view)) {
    day <- as.Date(view, format = "%Y-%m-%d")
    if (!is.na(day)) {
      return(day_view(day))
    }
  }
  NULL
}

# ISO weeks: 4 January is always in the first one, and a week belongs to the
# year of its Thursday. NULL when the year has no such week.
read_week <- function(year, week) {
  january <- as.Date(sprintf("%04d-01-04", year))
  monday <- january - days_since_monday(january) + 7L * (week - 1L)
  if (week < 1L || as.integer(format(monday + 3L, "%Y")) != year) {
    return(NULL)
  }
  week_view(monday)
}

read_relative <- function(view, today) {
  if (view == "today") {
    return(day_view(today))
  }
  if (view == "yesterday") {
    return(day_view(today - 1L))
  }
  if (!grepl("^(this|last) (week|month|quarter|year)$", view)) {
    return(NULL)
  }
  back <- if (startsWith(view, "last")) 1L else 0L
  year <- as.integer(format(today, "%Y"))
  month <- as.integer(format(today, "%m"))
  quarter <- 3L * ((month - 1L) %/% 3L) + 1L
  switch(
    sub("^(this|last) ", "", view),
    week = week_view(today - days_since_monday(today) - 7L * back),
    month = month_view(add_months(month_start(year, month), -back)),
    quarter = quarter_view(add_months(month_start(year, quarter), -3L * back)),
    year = year_view(month_start(year - back, 1))
  )
}

# The dates are those of the interval's own time zone: an interval between two
# dates is in UTC, and is on another day elsewhere.
read_interval <- function(view, call) {
  rlang::check_installed("lubridate", "to read an interval.", call = call)
  from <- lubridate::int_start(view)
  to <- lubridate::int_end(view)
  if (length(view) != 1L || is.na(from) || is.na(to) || to < from) {
    cli::cli_abort(
      "An interval in {.arg view} must be a single one, from a start to a later end.",
      class = "rhythm_error_view",
      call = call
    )
  }
  first <- as.Date(format(from, "%Y-%m-%d"))
  last <- as.Date(format(to, "%Y-%m-%d"))
  days <- as.integer(last - first) + 1L
  if (days == 1L) {
    new_view("range", first, last, "half-hour", "half-hour")
  } else if (days <= 31L) {
    new_view("range", first, last, "day", "weekend")
  } else {
    new_view("range", first, last, "week")
  }
}
