skip_if_not_installed("gh", "1.5.0")

ada <- function(view = "2026-12", ..., who = "ada", tz = "UTC") {
  github_activity(who, view, ..., tz = tz)
}

test_that("events become a data frame for rhythm()", {
  local_now()
  local_github(
    issues = list(
      gh_item(
        "2026-12-02T10:00:00Z",
        merged = "2026-12-03T08:00:00Z",
        closed = "2026-12-03T08:00:00Z",
        pr = TRUE
      ),
      gh_item("2026-12-01T09:00:00Z", repo = "ada/notes")
    ),
    commits = list(
      gh_commit("2026-12-02T10:30:00.000+02:00"),
      gh_commit("2026-12-02T12:00:00.000Z", parents = 2L)
    )
  )
  activity <- ada()
  expect_named(activity, c("time", "activity", "type", "repo", "user"))
  expect_equal(
    activity$type,
    c("issue_opened", "commit", "pr_opened", "pr_merged")
  )
  expect_equal(format(activity$time[2], "%H:%M"), "08:30")
  expect_equal(activity$activity, activity$repo)
  expect_equal(ada(rows = "user")$activity, rep("ada", 4))
  expect_equal(nrow(rhythm(activity, "2026-12", tz = "UTC")$rows), 2)
})

test_that("nothing found is an empty data frame", {
  local_now()
  asked <- local_github()
  activity <- ada()
  expect_equal(nrow(activity), 0)
  expect_s3_class(activity$time, "POSIXct")
  expect_equal(nrow(rhythm(activity, "2026-12", tz = "UTC")$dots), 0)
  # A period that has not started is not asked for.
  before <- length(asked$queries)
  expect_equal(nrow(ada("2027-03")), 0)
  expect_length(asked$queries, before)
})

test_that("days are those of the time zone", {
  local_now()
  local_github(
    commits = list(
      gh_commit("2026-12-10T23:15:00Z"),
      gh_commit("2026-12-11T23:15:00Z")
    )
  )
  paris <- ada("2026-12-11", what = "commit", tz = "Europe/Paris")
  expect_equal(format(paris$time), "2026-12-11 00:15:00")
  expect_equal(attr(paris$time, "tzone"), "Europe/Paris")
  utc <- ada("2026-12-11", what = "commit")
  expect_equal(format(utc$time), "2026-12-11 23:15:00")
})

test_that("finished days are downloaded once, and today every time", {
  local_now()
  asked <- local_github(
    commits = list(
      gh_commit("2026-12-02T10:00:00Z"),
      gh_commit("2026-12-14T08:00:00Z")
    )
  )
  first <- ada(what = "commit")
  expect_match(asked$queries, "2026-12-01T00:00:00Z..2026-12-14T23:59:59Z")
  asked$queries <- character()
  expect_equal(ada(what = "commit"), first)
  expect_match(asked$queries, "2026-12-14T00:00:00Z..2026-12-14T23:59:59Z")

  asked$queries <- character()
  ada(what = "commit", refresh = TRUE)
  expect_match(asked$queries, "2026-12-01T00:00:00Z")

  # Another type only downloads that type.
  asked$queries <- character()
  ada("2026-12-02", what = c("commit", "issue_opened"))
  expect_length(asked$queries, 1)
  expect_match(asked$queries, "is:issue")
})

test_that("an interrupted download goes on where it stopped", {
  local_now()
  commits <- lapply(
    sprintf("2026-12-%02dT10:00:00Z", c(1, 2, 8, 9)),
    gh_commit
  )
  asked <- local_github(commits = commits, most = 2L)
  working <- call_gh
  local_mocked_bindings(call_gh = function(endpoint, ...) {
    if (grepl("2026-12-08T", list(...)$q)) {
      stop("The network is down")
    }
    working(endpoint, ...)
  })
  expect_error(ada("2026-12", what = "commit"), "network")
  expect_equal(github_cache()$files, 7)
  local_mocked_bindings(call_gh = working)
  asked$queries <- character()
  expect_equal(nrow(ada("2026-12", what = "commit")), 4)
  expect_no_match(asked$queries, "2026-12-0[1-7]T")
})

test_that("a busy period is collected in pieces", {
  local_now()
  times <- sprintf("2026-12-%02dT%02d:00:00Z", rep(2:5, each = 6), 1:6)
  asked <- local_github(commits = lapply(times, gh_commit), most = 4L)
  activity <- ada(what = "commit")
  expect_equal(format(activity$time, "%Y-%m-%dT%H:%M:%SZ"), times)
  expect_gt(length(asked$queries), 4)

  same <- rep(list(gh_commit("2026-12-02T10:00:00Z")), 5)
  local_github(commits = same, most = 4L)
  expect_error(
    ada("2026-12-02", what = "commit"),
    class = "rhythm_error_github"
  )
})

test_that("results come in pages", {
  local_now()
  times <- sprintf("2026-12-02T%02d:%02d:00Z", rep(0:4, each = 50), 0:49)
  asked <- local_github(commits = lapply(times, gh_commit))
  expect_equal(nrow(ada(what = "commit")), 250)
  expect_length(asked$queries, 3)
})

test_that("only public repositories are read, unless asked", {
  local_now()
  asked <- local_github(
    issues = list(
      gh_item("2026-12-02T10:00:00Z"),
      gh_item("2026-12-02T11:00:00Z", repo = "ada/secret", private = TRUE)
    )
  )
  for (type in github_types) {
    ada("2026-12-02", what = type)
  }
  expect_match(asked$queries, "is:public", all = TRUE)
  all <- ada("2026-12-02", what = "issue_opened", private = TRUE)
  expect_equal(all$repo, c("ada/engine", "ada/secret"))
  # What is in the cache for one is not used for the other.
  public <- ada("2026-12-02", what = "issue_opened")
  expect_equal(public$repo, "ada/engine")
})

test_that("an issue is closed by who closed it", {
  local_now()
  closed <- "2026-12-04T10:00:00Z"
  local_github(
    issues = list(
      gh_item("2026-11-02T10:00:00Z", 1L, closed = closed),
      gh_item("2026-11-02T10:00:00Z", 2L, closed = closed, by = "bob"),
      gh_item("2026-11-02T10:00:00Z", 3L, closed = closed)
    ),
    other = function(endpoint) {
      number <- as.integer(basename(endpoint))
      list(
        closed_by = list(
          list(login = "bob"),
          list(login = "Ada"),
          NULL
        )[[number]]
      )
    }
  )
  activity <- ada(what = "issue_closed")
  expect_equal(nrow(activity), 1)
  expect_equal(format(activity$time), "2026-12-04 10:00:00")
})

test_that("every review of the period counts", {
  local_now()
  review <- function(login, at) {
    list(user = list(login = login), submitted_at = at)
  }
  asked <- local_github(
    issues = list(gh_item(
      "2026-11-20T10:00:00Z",
      7L,
      by = "bob",
      pr = TRUE
    )),
    other = function(endpoint) {
      expect_equal(endpoint, "GET /repos/ada/engine/pulls/7/reviews")
      list(
        review("ada", "2026-11-30T10:00:00Z"),
        review("ada", "2026-12-02T10:00:00Z"),
        review("ada", "2026-12-03T10:00:00Z"),
        review("bob", "2026-12-03T11:00:00Z"),
        review("ada", NULL)
      )
    }
  )
  activity <- ada(what = "review")
  expect_equal(format(activity$time, "%m-%d"), c("12-02", "12-03"))
  expect_match(asked$queries[1], "reviewed-by:ada -author:ada is:pr updated:>=")
})

test_that("a team is its members, each once", {
  local_now()
  asked <- local_github(
    commits = list(
      gh_commit("2026-12-02T10:00:00Z", by = "bob"),
      gh_commit("2026-12-02T10:00:00Z", by = "ada")
    ),
    other = function(endpoint) {
      expect_equal(endpoint, "GET /orgs/engines/teams/core/members")
      list(list(login = "bob"), list(login = "ada"))
    }
  )
  activity <- ada(
    what = "commit",
    who = c("engines/core", "Ada"),
    rows = "user"
  )
  expect_equal(activity$activity, c("ada", "bob"))

  local_github(other = function(endpoint) rlang::cnd_signal(gh_failure(404)))
  expect_error(ada(who = "engines/core"), "members")
})

test_that("it waits when GitHub asks for it", {
  local_now()
  asked <- local_github()
  working <- call_gh
  failures <- list(
    gh_failure(403, list(`retry-after` = "7")),
    gh_failure(429, message = "You have exceeded a secondary rate limit"),
    gh_failure(502)
  )
  local_mocked_bindings(call_gh = function(...) {
    if (length(failures)) {
      failure <- failures[[1]]
      failures <<- failures[-1]
      rlang::cnd_signal(failure)
    }
    working(...)
  })
  expect_message(activity <- ada(what = "commit"), "60 seconds") |>
    suppressMessages()
  expect_equal(nrow(activity), 0)
  expect_equal(asked$waits, c(7, 60, 15))

  # Not for an hour, nor for what will not change.
  failures <- list(gh_failure(403, list(`retry-after` = "3000")))
  expect_error(ada(what = "commit"), class = "http_error_403")
  failures <- list(gh_failure(422))
  expect_error(ada(what = "commit"), class = "rhythm_error_github")
  expect_length(asked$waits, 3)
})

test_that("incomplete results are never returned", {
  local_now()
  asked <- local_github()
  working <- call_gh
  local_mocked_bindings(call_gh = function(...) {
    reply <- working(...)
    reply$incomplete_results <- TRUE
    reply
  })
  expect_error(ada(what = "commit"), "incomplete")
  expect_gt(length(asked$waits), 1)
  expect_equal(nrow(github_cache()), 0)
})

test_that("the cache can be seen and deleted", {
  local_now()
  local_github()
  expect_equal(nrow(github_cache()), 0)
  ada("2026-12-02", what = "commit", who = c("ada", "Bob"))
  ada("2026-12-03", what = "commit", private = TRUE)
  kept <- github_cache()
  expect_equal(kept$user, c("ada", "ada", "bob"))
  expect_equal(kept$private, c(FALSE, TRUE, FALSE))
  expect_equal(kept$files, c(1, 1, 1))

  # A damaged file is downloaded again.
  path <- cache_file("ada", "commit", as.Date("2026-12-02"), FALSE)
  writeLines("damaged", path)
  expect_null(read_cached("ada", "commit", as.Date("2026-12-02"), FALSE))
  expect_equal(nrow(ada("2026-12-02", what = "commit")), 0)

  expect_equal(clear_github_cache("ADA"), 2)
  expect_equal(github_cache()$user, "bob")
  Sys.setFileTime(
    cache_file("bob", "commit", as.Date("2026-12-02"), FALSE),
    as.POSIXct("2025-12-01", tz = "UTC")
  )
  prune_cache(current_time())
  expect_equal(nrow(github_cache()), 0)
})

test_that("a day is finished an hour after its end", {
  at <- function(x) as.POSIXct(x, tz = "UTC")
  expect_false(is_over(as.Date("2026-12-13"), at("2026-12-14 00:59:00")))
  expect_true(is_over(as.Date("2026-12-13"), at("2026-12-14 01:00:00")))
})

test_that("arguments are checked", {
  local_now()
  asked <- local_github()
  for (who in list(
    "a b",
    "x is:private",
    "",
    "../x",
    NA,
    1,
    character(),
    "a/b/c"
  )) {
    expect_error(ada(who = who), "who")
  }
  expect_error(ada(what = "stars"), "what")
  expect_error(ada(private = NA), "private")
  expect_error(ada("2026-13"), class = "rhythm_error_view")
  expect_length(asked$endpoints, 0)
})
