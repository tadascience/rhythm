# It is Monday 14 December 2026, 10:00 in Paris.
local_now <- function(
  now = "2026-12-14 09:00:00",
  env = parent.frame()
) {
  local_mocked_bindings(
    current_time = function() as.POSIXct(now, tz = "UTC"),
    .env = env
  )
}

# Days of December 2026.
december <- function(days, activity = "a", ...) {
  data.frame(
    time = as.Date("2026-12-01") + days - 1,
    activity = activity,
    ...
  )
}

month <- function(
  data,
  ...,
  view = "2026-12",
  known_until = as.Date("2026-12-31"),
  tz = "UTC"
) {
  rhythm(data, view, known_until = known_until, tz = tz, ...)
}
