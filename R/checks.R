check_data <- function(data, call = rlang::caller_env()) {
  if (!is.data.frame(data)) {
    abort_data(
      "{.arg data} must be a data frame, not {.obj_type_friendly {data}}.",
      call
    )
  }
  missing <- setdiff(c("time", "activity"), names(data))
  if (length(missing)) {
    abort_data("{.arg data} needs the column{?s} {.field {missing}}.", call)
  }
  time <- data$time
  if (inherits(time, "POSIXlt")) {
    time <- as.POSIXct(time)
  }
  if (!inherits(time, c("Date", "POSIXct"))) {
    abort_data(
      "{.field time} must be dates, or dates and times, not {.obj_type_friendly {time}}.",
      call
    )
  }
  count <- if ("count" %in% names(data)) data$count else rep(1, nrow(data))
  if (!is.numeric(count) || any(!is.finite(count)) || any(count < 0)) {
    abort_data("{.field count} must be numbers, zero or more.", call)
  }
  type <- if ("type" %in% names(data)) data$type else rep("", nrow(data))
  activity <- as.character(data$activity)
  if (anyNA(time) || anyNA(activity) || anyNA(type)) {
    abort_data(
      "{.field time}, {.field activity} and {.field type} must not be missing.",
      call
    )
  }
  checked <- data.frame(
    time = time,
    activity = activity,
    type = as.character(type),
    count = as.numeric(count)
  )
  checked$group <- data[["group"]]
  checked
}

abort_data <- function(message, call, env = rlang::caller_env()) {
  cli::cli_abort(
    message,
    class = "rhythm_error_data",
    call = call,
    .envir = env
  )
}

check_tz <- function(tz, call = rlang::caller_env()) {
  if (!rlang::is_string(tz) || !tz %in% c("UTC", "GMT", OlsonNames())) {
    cli::cli_abort(
      c(
        "{.arg tz} must be the name of a time zone, such as {.val Europe/Paris}.",
        i = "{.run OlsonNames()} lists them."
      ),
      call = call
    )
  }
}

check_known_until <- function(known_until, call = rlang::caller_env()) {
  known_until <- known_until %||% current_time()
  if (
    !inherits(known_until, c("Date", "POSIXct")) ||
      length(known_until) != 1L ||
      is.na(known_until)
  ) {
    cli::cli_abort(
      "{.arg known_until} must be a date, or a date and time.",
      call = call
    )
  }
  known_until
}

check_count <- function(count, data, call = rlang::caller_env()) {
  if (is.null(count)) {
    return(invisible())
  }
  how <- c("each", "once", "presence")
  if (!is.character(count) || !rlang::is_named(count) || !all(count %in% how)) {
    cli::cli_abort(
      c(
        "{.arg count} must say {.or {.val {how}}} for types of events.",
        i = "For example, {.code c(commit = \"once\")}."
      ),
      call = call
    )
  }
  if (!"type" %in% names(data)) {
    cli::cli_abort(
      "{.arg count} needs a column {.field type} in {.arg data}.",
      call = call
    )
  }
}

# Activity after `known_until` means that one of the two is wrong.
check_known <- function(data, known_until, tz, call = rlang::caller_env()) {
  late <- if (inherits(data$time, "Date") || inherits(known_until, "Date")) {
    data$day > local_day(known_until, tz)
  } else {
    data$time > known_until
  }
  if (any(late)) {
    cli::cli_abort(
      c(
        "{.arg data} has activity after {.arg known_until}, {format(known_until)}.",
        x = "The last is on {format(max(data$day))}."
      ),
      class = "rhythm_error_data",
      call = call
    )
  }
}
