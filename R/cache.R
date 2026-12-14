#' What is kept of GitHub activity
#'
#' [github_activity()] keeps the days that it downloaded, in
#' `tools::R_user_dir("rhythm", "cache")`. `github_cache()` says what is there,
#' and `clear_github_cache()` deletes it.
#'
#' There is a small file per user, type of event and day, with the times and the
#' names of repositories. What was downloaded with `private = TRUE` is kept
#' apart, and is not used without it. Files are deleted after a year.
#'
#' Set the environment variable `R_USER_CACHE_DIR` to keep them elsewhere.
#'
#' @param who User names, or everybody when it is `NULL`.
#' @return `github_cache()` returns a data frame with a row per user, and for
#'   private and public activity: `user`, `private`, the number of `files`, and
#'   their size in `bytes`. `clear_github_cache()` returns the number of files
#'   that it deleted, invisibly.
#' @export
#' @examples
#' github_cache()
github_cache <- function() {
  files <- cache_files()
  size <- file.size(file.path(cache_dir(), files))
  parts <- strsplit(files, "/")
  scope <- vapply(parts, `[`, "", 1)
  user <- vapply(parts, `[`, "", 2)
  key <- paste(user, scope)
  first <- !duplicated(key)
  kept <- data.frame(
    user = user[first],
    private = scope[first] == "private",
    files = as.integer(table(key)[key[first]]),
    bytes = as.numeric(tapply(size, key, sum)[key[first]])
  )
  kept <- kept[order(kept$user, kept$private), ]
  rownames(kept) <- NULL
  kept
}

#' @rdname github_cache
#' @export
clear_github_cache <- function(who = NULL) {
  files <- cache_files()
  if (!is.null(who)) {
    check_who(who)
    files <- files[basename(dirname(dirname(files))) %in% tolower(who)]
  }
  unlink(file.path(cache_dir(), files))
  invisible(length(files))
}

cache_dir <- function() {
  file.path(tools::R_user_dir("rhythm", "cache"), "github")
}

# As public/octocat/commit/2026-12-11.rds
cache_files <- function() {
  list.files(cache_dir(), "[.]rds$", recursive = TRUE)
}

cache_file <- function(user, type, day, private) {
  scope <- if (private) "private" else "public"
  file.path(cache_dir(), scope, tolower(user), type, paste0(day, ".rds"))
}

# GitHub needs a moment to find what just happened.
is_over <- function(day, now) {
  now >= as.POSIXct(paste(day + 1L, "01:00:00"), tz = "UTC")
}

# NULL when the day is not there, or when its file cannot be read.
read_cached <- function(user, type, day, private) {
  path <- cache_file(user, type, day, private)
  if (!file.exists(path)) {
    return(NULL)
  }
  events <- tryCatch(
    suppressWarnings(readRDS(path)),
    error = function(e) NULL
  )
  if (is.data.frame(events) && identical(names(events), names(new_events()))) {
    events
  }
}

# Under another name first, so that an interruption does not leave half a file.
write_cached <- function(events, user, type, day, private) {
  path <- cache_file(user, type, day, private)
  dir.create(dirname(path), showWarnings = FALSE, recursive = TRUE)
  partial <- tempfile("partial-", dirname(path))
  on.exit(unlink(partial))
  saveRDS(events, partial)
  file.rename(partial, path)
}

prune_cache <- function(now) {
  files <- file.path(cache_dir(), cache_files())
  old <- difftime(now, file.mtime(files), units = "days") > 365
  unlink(files[old])
}
