# A GitHub with the given search results. It remembers what it was asked.
local_github <- function(
  issues = list(),
  commits = list(),
  other = function(endpoint) stop("Not expected: ", endpoint),
  most = 1000L,
  env = parent.frame()
) {
  withr::local_envvar(
    R_USER_CACHE_DIR = withr::local_tempdir(.local_envir = env),
    .local_envir = env
  )
  asked <- new.env()
  asked$queries <- character()
  asked$endpoints <- character()
  asked$waits <- numeric()
  local_mocked_bindings(
    pause = function(seconds) asked$waits <- c(asked$waits, seconds),
    call_gh = function(endpoint, ..., .api_url) {
      stopifnot(.api_url == "https://api.github.com", !getOption("gh_cache"))
      asked$endpoints <- c(asked$endpoints, endpoint)
      if (!startsWith(endpoint, "GET /search/")) {
        return(other(endpoint))
      }
      args <- list(...)
      asked$queries <- c(asked$queries, args$q)
      pool <- if (endpoint == "GET /search/commits") commits else issues
      found <- Filter(function(x) matches_query(x, args$q), pool)
      page <- (args$page - 1L) * args$per_page + seq_len(args$per_page)
      list(
        # As if there were 1000 of them.
        total_count = if (length(found) > most) 1001L else length(found),
        incomplete_results = FALSE,
        items = found[page[page <= length(found)]]
      )
    },
    .env = env
  )
  asked
}

# Only what the tests need: the kind of item, its author, and its date.
matches_query <- function(item, q) {
  has <- function(text) grepl(text, q, fixed = TRUE)
  date <- regmatches(
    q,
    regexec("([a-z-]+):([0-9TZ:-]+)[.][.]([0-9TZ:-]+)$", q)
  )[[1]]
  value <- switch(
    date[2],
    created = item$created_at,
    merged = item$pull_request$merged_at,
    closed = item$closed_at,
    "author-date" = format(
      parse_time(item$commit$author$date),
      "%Y-%m-%dT%H:%M:%SZ"
    )
  )
  !is.null(value) &&
    value >= date[3] &&
    value <= date[4] &&
    (!has("is:pr") || !is.null(item$pull_request)) &&
    (!has("is:issue") || is.null(item$pull_request)) &&
    (!has("is:public") || !isTRUE(item$private)) &&
    (!has("is:unmerged") || is.null(item$pull_request$merged_at)) &&
    (!grepl("(^| )author:", q) ||
      item$by == sub("(^|.* )author:([^ ]+) .*", "\\2", q))
}

gh_item <- function(
  created,
  number = 1L,
  repo = "ada/engine",
  by = "ada",
  closed = NULL,
  merged = NULL,
  pr = FALSE,
  ...
) {
  item <- list(
    number = number,
    created_at = created,
    repository_url = paste0("https://api.github.com/repos/", repo),
    by = by,
    ...
  )
  item$closed_at <- closed
  if (pr) {
    item$pull_request <- list(url = "x", merged_at = merged)
  }
  item
}

gh_commit <- function(date, repo = "ada/engine", by = "ada", parents = 1L) {
  list(
    commit = list(author = list(date = date)),
    repository = list(full_name = repo),
    parents = vector("list", parents),
    by = by
  )
}

gh_failure <- function(status, headers = list(), message = "No.") {
  rlang::error_cnd(
    c("github_error", paste0("http_error_", status)),
    message = message,
    response_headers = headers
  )
}
