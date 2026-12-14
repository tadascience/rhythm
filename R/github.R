# Reading GitHub. Nothing here writes to it.

github_types <- c(
  "pr_opened",
  "pr_merged",
  "pr_closed",
  "issue_opened",
  "issue_closed",
  "commit",
  "review"
)

#' Collect activity from GitHub
#'
#' `github_activity()` lists what people did on GitHub during a period, as a
#' data frame for [rhythm()]. It needs the gh package, and uses the credentials
#' that gh finds. It works without any, more slowly.
#'
#' @section What is collected:
#' `what` chooses the types of events:
#'
#' | `what` | Event | Cost |
#' | --- | --- | --- |
#' | `"pr_opened"` | a pull request they opened | searches only |
#' | `"pr_merged"` | one of their pull requests was merged, by anybody | searches only |
#' | `"pr_closed"` | one of their pull requests was closed without being merged | searches only |
#' | `"issue_opened"` | an issue they opened | searches only |
#' | `"issue_closed"` | an issue they closed, if they opened it, commented on it, or were assigned to it or mentioned in it | a request per issue |
#' | `"commit"` | a commit they wrote, at the date it was written | searches only |
#' | `"review"` | a review of somebody else's pull request | a request per pull request |
#'
#' Merge commits are left out, and GitHub only finds commits that are on the
#' default branch of a repository.
#'
#' How events add up in a dot is chosen later, with `count` in [rhythm()].
#'
#' @section Long periods:
#' GitHub's search gives 1000 results at most, so a busy period is collected in
#' several pieces. It also limits the number of requests per minute:
#' `github_activity()` then waits, and goes on. A progress bar says where it is.
#' It is an error when something could not be collected: the result is never
#' incomplete without saying so.
#'
#' @section Cache:
#' Days that are over are kept on disk, so that they are downloaded once. An
#' interrupted download goes on where it stopped. The current day is always
#' downloaded again.
#'
#' A commit can be pushed days after it was written, and then appears in a day
#' that was already kept. `refresh = TRUE` downloads everything again.
#'
#' Only times, types and names of repositories are kept. See [github_cache()].
#'
#' @section Privacy:
#' Only public repositories are read, unless `private = TRUE`. Then the result
#' names the private repositories that your credentials can see: look at a graph
#' before sharing it.
#'
#' @param who User names, or a GitHub team as `"organisation/team"`. The members
#'   of a team are only shown to people who can see it.
#' @param view The period, as in [rhythm()].
#' @param what The types of events. See the section on what is collected.
#' @param rows What `activity` is, and so what the rows of the graph are: a
#'   `"repo"` or a `"user"`.
#' @param private Are private repositories read too?
#' @param refresh Is everything downloaded again, including what is in the cache?
#' @param tz The time zone in which days start and end, and of `time`.
#' @return A data frame with a row per event, in the order of time, and the
#'   columns `time`, `activity`, `type`, `repo` and `user`. Something that
#'   several people did is there once for each of them.
#' @export
#' @examples
#' \dontrun{
#' activity <- github_activity("octocat", "this month")
#' plot_rhythm(rhythm(activity, "this month"))
#'
#' # Several people, with a row for each.
#' github_activity(c("octocat", "hubot"), "last week", rows = "user")
#'
#' # Reviews only.
#' github_activity("octocat", "2026-12", what = "review")
#' }
github_activity <- function(
  who,
  view,
  what = c("pr_opened", "pr_merged", "issue_opened", "commit"),
  rows = c("repo", "user"),
  private = FALSE,
  refresh = FALSE,
  tz = Sys.timezone()
) {
  check_tz(tz)
  view <- read_view(view, tz)
  what <- rlang::arg_match(what, github_types, multiple = TRUE)
  rows <- rlang::arg_match(rows)
  check_flag(private)
  check_flag(refresh)
  check_who(who)
  rlang::check_installed("gh", "to read GitHub.", version = "1.5.0")

  now <- current_time()
  users <- find_users(who)
  # Days are downloaded and kept in UTC, whatever `tz` is.
  from <- as.POSIXct(paste(view$first, "00:00:00"), tz = tz)
  to <- as.POSIXct(paste(view$last + 1L, "00:00:00"), tz = tz)
  attr(to, "tzone") <- attr(now, "tzone")
  first <- as.Date(from, tz = "UTC")
  last <- as.Date(min(to - 1, now), tz = "UTC")
  days <- if (first <= last) first + seq_len(as.integer(last - first) + 1L) - 1L

  events <- collect_events(users, what, days, private, refresh, now)
  local <- local_day(events$time, tz)
  kept <- local >= view$first & local <= view$last & events$time <= now
  events <- events[kept, ]
  events <- events[
    order(
      events$time,
      match(events$user, users),
      match(events$type, github_types),
      events$repo
    ),
  ]
  # Before R 4.3, as.POSIXct() ignores `tz` for what is already a time.
  attr(events$time, "tzone") <- tz
  data.frame(
    time = events$time,
    activity = events[[rows]],
    type = events$type,
    repo = events$repo,
    user = events$user
  )
}

check_flag <- function(
  x,
  arg = rlang::caller_arg(x),
  call = rlang::caller_env()
) {
  if (!rlang::is_bool(x)) {
    cli::cli_abort("{.arg {arg}} must be TRUE or FALSE.", call = call)
  }
}

# They end up in a search and in the names of files.
check_who <- function(who, call = rlang::caller_env()) {
  name <- "[A-Za-z0-9][A-Za-z0-9_-]*"
  valid <- paste0("^", name, "(/[A-Za-z0-9_][A-Za-z0-9._-]*)?$")
  if (!is.character(who) || !length(who) || !all(grepl(valid, who))) {
    cli::cli_abort(
      "{.arg who} must be user names, or teams such as {.val organisation/team}.",
      call = call
    )
  }
}

find_users <- function(who, call = rlang::caller_env()) {
  users <- lapply(who, function(name) {
    if (grepl("/", name)) team_members(name, call) else name
  })
  users <- unlist(users)
  users[!duplicated(tolower(users))]
}

team_members <- function(team, call) {
  names <- strsplit(team, "/")[[1]]
  members <- tryCatch(
    all_pages(sprintf("GET /orgs/%s/teams/%s/members", names[1], names[2])),
    http_error_404 = function(e) NULL,
    http_error_401 = function(e) NULL,
    http_error_403 = function(e) NULL
  )
  if (!length(members)) {
    cli::cli_abort(
      c(
        "Cannot read the members of {.val {team}}.",
        i = "It may not exist, be empty, or not be shown to you.",
        i = "Give user names instead, as in {.code c(\"octocat\", \"hubot\")}."
      ),
      class = "rhythm_error_github",
      call = call
    )
  }
  logins <- vapply(members, function(m) m$login, "")
  logins[order(tolower(logins))]
}

# Events of each user and type, from the cache when it has the day.
collect_events <- function(users, what, days, private, refresh, now) {
  wanted <- expand.grid(
    type = what,
    user = users,
    stringsAsFactors = FALSE
  )
  if (!length(days)) {
    return(new_events(user = character()))
  }
  prune_cache(now)
  cached <- lapply(seq_len(nrow(wanted)), function(i) {
    if (refresh) {
      return(vector("list", length(days)))
    }
    lapply(days, function(day) {
      read_cached(wanted$user[i], wanted$type[i], day, private)
    })
  })
  missing <- sum(lengths(lapply(cached, function(x) which(lengths(x) == 0L))))
  if (missing) {
    doing <- ""
    bar <- cli::cli_progress_bar(
      total = missing,
      format = paste(
        "Reading GitHub {cli::pb_bar} {cli::pb_percent}",
        "{.emph {doing}} {cli::pb_eta_str}"
      )
    )
  }
  collected <- lapply(seq_len(nrow(wanted)), function(i) {
    user <- wanted$user[i]
    type <- wanted$type[i]
    for (run in runs(which(lengths(cached[[i]]) == 0L))) {
      doing <- paste0(user, ", ", describe_type(type))
      cli::cli_progress_update(0, id = bar)
      download_days(user, type, days[run], private, function(day, events) {
        cached[[i]][[match(day, days)]] <<- events
        if (is_over(day, now)) {
          write_cached(events, user, type, day, private)
        }
        cli::cli_progress_update(1, id = bar)
      })
    }
    events <- do.call(rbind, cached[[i]])
    events$user <- rep(user, nrow(events))
    events
  })
  do.call(rbind, collected)
}

describe_type <- function(type) {
  switch(
    type,
    pr_opened = "pull requests opened",
    pr_merged = "pull requests merged",
    pr_closed = "pull requests closed",
    issue_opened = "issues opened",
    issue_closed = "issues closed",
    commit = "commits",
    review = "reviews"
  )
}

new_events <- function(
  time = numeric(),
  repo = character(),
  type = character(),
  ...
) {
  time <- as.POSIXct(time, origin = "1970-01-01", tz = "UTC")
  data.frame(time = time, repo = repo, type = type, ...)
}

# c(1, 2, 3, 6) are the runs 1:3 and 6.
runs <- function(x) unname(split(x, cumsum(c(1L, diff(x) != 1L))[seq_along(x)]))

# Downloads consecutive days, and calls `keep` with each day and its events.
# A period with too much for one search is cut in two.
download_days <- function(user, type, days, private, keep) {
  from <- as.POSIXct(paste(days[1], "00:00:00"), tz = "UTC")
  to <- as.POSIXct(paste(days[length(days)], "23:59:59"), tz = "UTC")
  events <- download(user, type, from, to, private, split = length(days) == 1L)
  if (is.null(events)) {
    half <- seq_len(length(days) %/% 2L)
    download_days(user, type, days[half], private, keep)
    download_days(user, type, days[-half], private, keep)
    return(invisible())
  }
  of <- as.Date(events$time, tz = "UTC")
  for (i in seq_along(days)) {
    keep(days[i], events[of == days[i], ])
  }
}

# Events between two times. NULL when there are too many, unless `split`.
download <- function(user, type, from, to, private, split) {
  scope <- if (private) "" else " is:public"
  query <- function(q) paste0(q, scope, " ", date_field(type), ":")
  by <- paste0("author:", user, " ")
  found <- switch(
    type,
    pr_opened = search_issues(query(paste0(by, "is:pr")), from, to, split),
    pr_merged = search_issues(
      query(paste0(by, "is:pr is:merged")),
      from,
      to,
      split
    ),
    pr_closed = search_issues(
      query(paste0(by, "is:pr is:unmerged is:closed")),
      from,
      to,
      split
    ),
    issue_opened = search_issues(
      query(paste0(by, "is:issue")),
      from,
      to,
      split
    ),
    issue_closed = search_issues(
      query(paste0("involves:", user, " is:issue is:closed")),
      from,
      to,
      split
    ),
    commit = search_github("commits", trimws(query(by)), from, to, split),
    # Reviews have no date in a search. They come after the pull request was
    # opened, and before its last update.
    review = search_issues(
      query(paste0(
        sprintf("reviewed-by:%s -author:%s is:pr", user, user),
        " updated:>=",
        search_time(from)
      )),
      as.POSIXct("2008-01-01", tz = "UTC"),
      to,
      split = TRUE
    )
  )
  if (is.null(found)) {
    return(NULL)
  }
  events <- switch(
    type,
    commit = read_commits(found),
    review = read_reviews(found, user),
    issue_closed = read_closed(found, user),
    read_items(found, type)
  )
  events[events$time >= from & events$time < to + 1, ]
}

date_field <- function(type) {
  switch(
    type,
    pr_merged = "merged",
    pr_closed = ,
    issue_closed = "closed",
    commit = "author-date",
    "created"
  )
}

search_issues <- function(query, from, to, split) {
  search_github("issues", query, from, to, split)
}

search_time <- function(time) format(time, "%Y-%m-%dT%H:%M:%SZ", tz = "UTC")

# Everything that a search finds between two times, both included. `query` ends
# with the field of the date. GitHub gives 1000 results at most: when there are
# more, the period is cut in two if `split`, and the result is NULL otherwise.
search_github <- function(where, query, from, to, split) {
  period <- paste0(search_time(from), "..", search_time(to))
  found <- search_pages(where, paste0(query, period))
  if (!is.null(found) || !split) {
    return(found)
  }
  seconds <- as.numeric(difftime(to, from, units = "secs"))
  if (seconds < 1) {
    abort_github("GitHub has more than 1000 results at {search_time(from)}.")
  }
  middle <- from + seconds %/% 2
  c(
    search_github(where, query, from, middle, split),
    search_github(where, query, middle + 1, to, split)
  )
}

# NULL when there are more than 1000 results. GitHub says when it ran out of
# time and left some out: it usually has them a moment later.
search_pages <- function(where, query, tries = 4L) {
  for (try in seq_len(tries)) {
    if (try > 1L) {
      pause(5 * try)
    }
    found <- list()
    page <- 1L
    repeat {
      reply <- github_api(
        paste0("GET /search/", where),
        q = query,
        sort = if (where == "commits") "author-date" else "created",
        order = "asc",
        per_page = 100L,
        page = page
      )
      if (reply$total_count > 1000L) {
        return(NULL)
      }
      found <- c(found, reply$items)
      complete <- length(found) >= reply$total_count
      if (isTRUE(reply$incomplete_results) || complete) {
        break
      }
      if (!length(reply$items)) {
        break
      }
      page <- page + 1L
    }
    if (complete && !isTRUE(reply$incomplete_results)) {
      return(found)
    }
  }
  abort_github(
    "GitHub gives incomplete results for {.val {query}}. Try again later."
  )
}

all_pages <- function(endpoint) {
  found <- list()
  page <- 1L
  repeat {
    reply <- github_api(endpoint, per_page = 100L, page = page)
    found <- c(found, reply)
    if (length(reply) < 100L) {
      return(unclass_all(found))
    }
    page <- page + 1L
  }
}

unclass_all <- function(x) {
  attributes(x) <- NULL
  x
}

repo_of <- function(item) {
  sub("^https://api[.]github[.]com/repos/", "", item$repository_url)
}

texts <- function(x, f) vapply(x, f, "")

# As 2026-12-11T09:30:00Z, or for commits 2026-12-11T10:30:00.000+01:00.
parse_time <- function(text) {
  text <- sub("[.][0-9]+", "", sub("Z$", "+00:00", text))
  text <- sub(":([0-9]{2})$", "\\1", text)
  as.POSIXct(text, format = "%Y-%m-%dT%H:%M:%S%z", tz = "UTC")
}

read_items <- function(items, type) {
  when <- switch(
    type,
    pr_merged = function(x) x$pull_request$merged_at,
    pr_closed = function(x) x$closed_at,
    function(x) x$created_at
  )
  new_events(
    parse_time(texts(items, when)),
    texts(items, repo_of),
    rep(type, length(items))
  )
}

read_commits <- function(items) {
  items <- Filter(function(x) length(x$parents) <= 1L, items)
  new_events(
    parse_time(texts(items, function(x) x$commit$author$date)),
    texts(items, function(x) x$repository$full_name),
    rep("commit", length(items))
  )
}

same_user <- function(login, user) {
  identical(tolower(login %||% ""), tolower(user))
}

# A search does not say who closed an issue.
read_closed <- function(items, user) {
  items <- Filter(
    function(item) {
      issue <- github_api(sprintf(
        "GET /repos/%s/issues/%d",
        repo_of(item),
        as.integer(item$number)
      ))
      same_user(issue$closed_by$login, user)
    },
    items
  )
  new_events(
    parse_time(texts(items, function(x) x$closed_at)),
    texts(items, repo_of),
    rep("issue_closed", length(items))
  )
}

read_reviews <- function(items, user) {
  reviews <- lapply(items, function(item) {
    repo <- repo_of(item)
    found <- all_pages(sprintf(
      "GET /repos/%s/pulls/%d/reviews",
      repo,
      as.integer(item$number)
    ))
    # One that is not submitted yet has no date.
    found <- Filter(
      function(x) same_user(x$user$login, user) && !is.null(x$submitted_at),
      found
    )
    new_events(
      parse_time(texts(found, function(x) x$submitted_at)),
      rep(repo, length(found)),
      rep("review", length(found))
    )
  })
  do.call(rbind, c(list(new_events()), reviews))
}

# Every request goes through here.
#
# Names are those of github.com, also when GITHUB_API_URL is another server. gh
# would keep its answers on disk, with titles and private repositories: not here.
github_api <- function(endpoint, ..., tries = 5L) {
  old <- options(gh_cache = FALSE)
  on.exit(options(old))
  for (try in seq_len(tries)) {
    reply <- tryCatch(
      call_gh(endpoint, ..., .api_url = "https://api.github.com"),
      github_error = function(e) e
    )
    if (!inherits(reply, "github_error")) {
      return(reply)
    }
    wait <- waiting_time(reply, try)
    if (is.null(wait) || try == tries) {
      break
    }
    if (wait >= 10) {
      cli::cli_inform(
        "GitHub limits requests: going on in {ceiling(wait)} seconds."
      )
    }
    pause(wait)
  }
  if (inherits(reply, "http_error_422")) {
    abort_github(
      c(
        "GitHub refuses a search.",
        i = "A user may not exist, or not be shown to you."
      ),
      parent = reply
    )
  }
  rlang::cnd_signal(reply)
}

call_gh <- function(...) gh::gh(...)

pause <- function(seconds) Sys.sleep(seconds)

# How many seconds to wait before asking again, or NULL when it is of no use.
waiting_time <- function(error, try) {
  if (inherits(error, c("http_error_502", "http_error_503"))) {
    return(5 * try)
  }
  if (!inherits(error, c("http_error_403", "http_error_429"))) {
    return(NULL)
  }
  headers <- error$response_headers
  after <- suppressWarnings(as.numeric(headers[["retry-after"]] %||% NA))
  if (is.na(after) && identical(headers[["x-ratelimit-remaining"]], "0")) {
    reset <- as.numeric(headers[["x-ratelimit-reset"]] %||% NA)
    after <- reset - as.numeric(current_time()) + 1
  }
  if (is.na(after)) {
    limited <- grepl("rate limit", conditionMessage(error), ignore.case = TRUE)
    return(if (limited) 60)
  }
  # The limit of an hour may be far from its end.
  if (after <= 900) max(after, 1)
}

abort_github <- function(message, parent = NULL, env = rlang::caller_env()) {
  cli::cli_abort(
    message,
    class = "rhythm_error_github",
    parent = parent,
    call = NULL,
    .envir = env
  )
}
