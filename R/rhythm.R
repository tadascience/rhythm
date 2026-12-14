#' Prepare activity for a graph
#'
#' `rhythm()` takes a data frame that says when activities happened, and finds
#' what a graph of a period needs: a row per activity, a dot for each moment it
#' was active, and the ribbons that join them. It draws nothing.
#'
#' @section Views:
#' `view` names a period, and the period decides what a dot stands for.
#'
#' | `view` | Period | A dot is |
#' | --- | --- | --- |
#' | `"2026-12-12"` | a day | half an hour |
#' | `"2026-W50"` | an ISO week, Monday to Sunday | a day |
#' | `"2026-12"` | a month | a day |
#' | `"2026-Q4"` | a quarter | a week |
#' | `"2026"` | a year | a week |
#'
#' It can also be `"today"`, `"yesterday"`, or `"this"` or `"last"` followed by
#' `week`, `month`, `quarter` or `year`. These are calendar periods: `"last
#' week"` is the previous Monday to Sunday, not the last seven days.
#'
#' A `Date` is that day. An interval made with lubridate is any other range,
#' with both ends included. A dot is then half an hour for a single day, a day
#' up to 31 days, and a week beyond.
#'
#' Weeks start on Monday. The first and last weeks of a quarter or a year are
#' often cut by its edges: their dots only count the days that are in the period.
#'
#' @section Ribbons:
#' A ribbon joins the dots of consecutive days, or weeks. In a month, or a range
#' of up to 31 days, it also goes over a weekend without activity. In a day, it joins consecutive half
#' hours, and goes over an empty one.
#'
#' @section Known and unknown:
#' A day without activity is not a day about which nothing is known yet. Days
#' after `known_until` are `"unknown"`, or `"future"` when they have not
#' started. The day that `known_until` falls in is `"partial"`, unless
#' `known_until` is a date, which includes the whole day. In a daily view, the
#' same is said of half hours. With a dot per week, the week that `known_until`
#' falls in is `"partial"`, unless its last day is known.
#'
#' @param data A data frame with a row per event, and the columns:
#'   - `time`: a date, or a date and time (`POSIXct`);
#'   - `activity`: what was done. There is a row in the graph for each;
#'   - `group`, optional: what the activity belongs to;
#'   - `type`, optional: the kind of event, for `count`;
#'   - `count`, optional: how much the event counts for, 1 by default.
#' @param view The period. See the section on views.
#' @param known_until Until when the activity is known: a date, or a date and
#'   time. Now, by default.
#' @param groups A named list of activities that belong together, such as
#'   `list(Engines = c("ada/engine", "ada/gears"), Docs = "docs/*")`. `*` stands
#'   for anything, and the first group that matches is used. Activities in none
#'   of them are in `"Other"`, which comes last. It replaces the `group` column.
#' @param count How the events of each type add up in a dot, as a named vector
#'   such as `c(commit = "once")`:
#'   - `"each"`: every event counts. It is the default;
#'   - `"once"`: the type adds 1, however many events there are;
#'   - `"presence"`: the type makes a dot, and adds nothing.
#' @param tz The time zone in which times are read, as a name of
#'   [OlsonNames()].
#' @return An object of class `rhythm`, a list with:
#'   - `view`: the period, as `kind`, `first`, `last`, `unit` and `bridge`;
#'   - `slots`: a row per moment of the period, with its position `at`, when it
#'     `start`s (a date, or a time such as `"09:30"`), if it is in a `weekend`,
#'     its `status`, and how its background is drawn;
#'   - `rows`: the activities, from top to bottom, with their `group`;
#'   - `dots`: the active moments, with their `row`, their position `at`, their
#'     `count`, and the `ribbon` they are in. `count` is `NA` when the data has
#'     neither counts nor types;
#'   - `ribbons`: from which position to which each one goes. A dot on its own is
#'     a ribbon that starts and ends at the same position;
#'   - `known_until` and `tz`.
#' @export
#' @examples
#' activity <- data.frame(
#'   time = as.Date("2026-12-01") + c(0, 1, 3, 6, 7, 2, 3),
#'   activity = c(rep("ada/engine", 5), "ada/notes", "ada/notes"),
#'   count = c(1, 4, 12, 3, 1, 1, 2)
#' )
#' rhythm(activity, "2026-12", known_until = as.Date("2026-12-13"))
rhythm <- function(
  data,
  view,
  known_until = NULL,
  groups = NULL,
  count = NULL,
  tz = Sys.timezone()
) {
  check_tz(tz)
  view <- read_view(view, tz)
  check_count(count, data)
  known_until <- check_known_until(known_until)
  counted <- !is.null(count) || any(c("count", "type") %in% names(data))
  data <- check_data(data)
  if (view$unit == "half-hour" && inherits(data$time, "Date")) {
    abort_data(
      "A daily view needs the time of day, and {.field time} has dates only.",
      rlang::current_env()
    )
  }
  data$group <- find_groups(data, groups)

  data$day <- local_day(data$time, tz)
  data <- data[data$day >= view$first & data$day <= view$last, ]
  check_known(data, known_until, tz)

  slots <- make_slots(view, known_until, tz)
  data$at <- switch(
    view$unit,
    "half-hour" = half_hour(data$time, tz),
    day = as.integer(data$day - view$first) + 1L,
    week = week_of(data$day, view$first)
  )
  rows <- order_rows(data)
  dots <- make_dots(data, rows, count)
  joined <- join_dots(dots, slots, view$bridge)
  if (!counted) {
    joined$dots$count <- rep(NA_real_, nrow(joined$dots))
  }
  structure(
    list(
      view = view,
      slots = slots,
      rows = rows,
      dots = joined$dots,
      ribbons = joined$ribbons,
      known_until = known_until,
      tz = tz
    ),
    class = "rhythm"
  )
}

#' @export
print.rhythm <- function(x, ...) {
  period <- paste(
    unique(format(c(x$view$first, x$view$last))),
    collapse = " to "
  )
  cli::cli_text("{.cls rhythm} {x$view$kind}, {period}")
  cli::cli_text("{nrow(x$rows)} activit{?y/ies}, {nrow(x$dots)} dot{?s}")
  invisible(x)
}

# The calendar day of a date, or of a time in the time zone.
local_day <- function(time, tz) {
  if (inherits(time, "Date")) {
    # A date can hold a fraction of a day.
    return(as.Date(floor(as.numeric(time)), origin = "1970-01-01"))
  }
  as.Date(time, tz = tz)
}

# The moments of the period. `alternate`, `major` and `minor` are for the
# background: a paler band, and the lines before a moment.
make_slots <- function(view, known_until, tz) {
  slots <- switch(
    view$unit,
    "half-hour" = half_hour_slots(view, known_until, tz),
    day = day_slots(view, known_until, tz),
    week = week_slots(view, known_until, tz)
  )
  slots$status <- factor(
    slots$status,
    c("known", "partial", "unknown", "future")
  )
  slots
}

day_slots <- function(view, known_until, tz) {
  start <- seq(view$first, view$last, by = "day")
  last_known <- local_day(known_until, tz)
  status <- ifelse(start <= last_known, "known", "unknown")
  if (!inherits(known_until, "Date")) {
    status[start == last_known] <- "partial"
  }
  today <- as.Date(current_time(), tz = tz)
  status[status == "unknown" & start > today] <- "future"
  at <- seq_along(start)
  data.frame(
    at = at,
    start = start,
    weekend = is_weekend(start),
    status = status,
    alternate = is_weekend(start),
    major = days_since_monday(start) == 0L,
    minor = at > 1L
  )
}

# Which week a day is in, from 1 for the one of the first day.
week_of <- function(day, first) {
  as.integer(day - monday_of(first)) %/% 7L + 1L
}

monday_of <- function(day) day - days_since_monday(day)

# A week starts on Monday, or with the period when that is later.
week_slots <- function(view, known_until, tz) {
  mondays <- seq(monday_of(view$first), view$last, by = "week")
  start <- pmax(mondays, view$first)
  end <- pmin(mondays + 6, view$last)
  last_known <- local_day(known_until, tz)
  over <- if (inherits(known_until, "Date")) {
    end <= last_known
  } else {
    end < last_known
  }
  status <- ifelse(
    over,
    "known",
    ifelse(start <= last_known, "partial", "unknown")
  )
  today <- as.Date(current_time(), tz = tz)
  status[status == "unknown" & start > today] <- "future"
  at <- seq_along(start)
  data.frame(
    at = at,
    start = start,
    weekend = FALSE,
    status = status,
    alternate = TRUE,
    # Months start within weeks: their lines are placed when it is drawn.
    major = FALSE,
    minor = at > 1L
  )
}

# A day has 48 half hours on the clock, also when clocks change: then, one of
# them happens twice, or never.
half_hour_slots <- function(view, known_until, tz) {
  at <- seq_len(48)
  # The half hour that a moment is in, before 1 or after 48 on another day.
  position <- function(time) {
    day <- as.integer(local_day(time, tz) - view$first)
    half_hour(time, tz) + 48L * day
  }
  status <- if (inherits(known_until, "Date")) {
    rep(if (known_until >= view$first) "known" else "unknown", 48)
  } else {
    now_known <- position(known_until)
    ifelse(
      at < now_known,
      "known",
      ifelse(at > now_known, "unknown", "partial")
    )
  }
  status[status == "unknown" & at > position(current_time())] <- "future"
  minutes <- (at - 1L) * 30L
  data.frame(
    at = at,
    start = sprintf("%02d:%02d", minutes %/% 60L, minutes %% 60L),
    weekend = is_weekend(view$first),
    status = status,
    alternate = TRUE,
    major = at == 25L,
    minor = at > 1L & at %% 2L == 1L
  )
}

# From 1 at midnight to 48, as a clock in the time zone says.
half_hour <- function(time, tz) {
  clock <- as.POSIXlt(time, tz = tz)
  clock$hour * 2L + clock$min %/% 30L + 1L
}

# From top to bottom: by group, then by first activity, then by name. Names are
# ordered in the same way in every locale.
order_rows <- function(data) {
  activity <- unique(data$activity)
  group <- data$group[match(activity, data$activity)]
  first <- function(when) {
    vapply(
      activity,
      function(name) min(as.numeric(when[data$activity == name])),
      numeric(1)
    )
  }
  by <- order(
    as.integer(group),
    first(data$at),
    # Activities that start in the same week.
    first(data$day),
    tolower(activity),
    activity,
    method = "radix"
  )
  data.frame(
    row = seq_along(activity),
    activity = activity[by],
    group = group[by]
  )
}

# A dot per activity and moment, from top to bottom and left to right.
make_dots <- function(data, rows, count) {
  data$row <- match(data$activity, rows$activity)
  dots <- unique(data[c("row", "at")])
  dots <- dots[order(dots$row, dots$at), ]
  in_dot <- match(
    paste(data$row, data$at),
    paste(dots$row, dots$at)
  )
  total <- vapply(
    split(data[c("type", "count")], factor(in_dot, seq_len(nrow(dots)))),
    function(events) count_events(events, count),
    numeric(1)
  )
  data.frame(
    row = dots$row,
    at = dots$at,
    count = as.numeric(unname(total))
  )
}

count_events <- function(events, count) {
  how <- unname(count[events$type])
  how <- if (is.null(how)) rep("each", nrow(events)) else how
  how[is.na(how)] <- "each"
  sum(events$count[how == "each"]) +
    length(unique(events$type[how == "once"]))
}

# Two dots of a row are in the same ribbon when nothing is between them, or only
# moments that the view bridges.
join_dots <- function(dots, slots, bridge) {
  n <- nrow(dots)
  bridged <- if (bridge == "weekend") slots$weekend else rep(FALSE, nrow(slots))
  furthest <- if (bridge == "half-hour") 2L else 1L
  # How many moments that end a ribbon there are, up to each one.
  solid <- cumsum(!bridged)
  starts <- rep(TRUE, n)
  if (n > 1L) {
    from <- dots$at[-n]
    to <- dots$at[-1]
    nothing_between <- to - from <= furthest |
      solid[pmax(to - 1L, 1L)] == solid[from]
    starts[-1] <- dots$row[-1] != dots$row[-n] | !nothing_between
  }
  dots$ribbon <- cumsum(starts)
  ends <- c(starts[-1], TRUE)[seq_len(n)]
  ribbons <- data.frame(
    ribbon = dots$ribbon[starts],
    row = dots$row[starts],
    start = dots$at[starts],
    end = dots$at[ends]
  )
  list(dots = dots, ribbons = ribbons)
}
