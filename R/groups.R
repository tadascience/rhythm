other <- "Other"

# The group of each event, as a factor whose levels are in the order of the
# graph. Without groups, it is missing.
find_groups <- function(data, groups, call = rlang::caller_env()) {
  if (!is.null(groups)) {
    return(match_groups(data$activity, groups, call))
  }
  if (is.null(data[["group"]])) {
    return(factor(rep(NA_character_, nrow(data))))
  }
  group <- data$group
  names <- if (is.factor(group)) levels(group) else unique(group)
  names <- as.character(names[!is.na(names)])
  group <- as.character(group)
  group[is.na(group)] <- other
  pairs <- unique(data.frame(activity = data$activity, group = group))
  several <- unique(pairs$activity[duplicated(pairs$activity)])
  if (length(several)) {
    abort_data(
      "Each activity must be in one group. {.val {several}} {?is/are} in several.",
      call
    )
  }
  factor(group, group_levels(names))
}

match_groups <- function(activity, groups, call) {
  if (
    !is.list(groups) ||
      !rlang::is_named(groups) ||
      anyDuplicated(names(groups)) ||
      !all(vapply(groups, is.character, logical(1)))
  ) {
    cli::cli_abort(
      c(
        "{.arg groups} must be a named list of activities.",
        i = "For example, {.code list(Engines = c(\"ada/engine\", \"ada/gears\"))}."
      ),
      call = call
    )
  }
  group <- rep(other, length(activity))
  # The last first, so that the first group that matches is the one that stays.
  for (name in rev(names(groups))) {
    for (pattern in groups[[name]]) {
      group[grepl(utils::glob2rx(pattern), activity)] <- name
    }
  }
  factor(group, group_levels(names(groups)))
}

group_levels <- function(names) c(setdiff(names, other), other)
