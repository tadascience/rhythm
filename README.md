
<!-- README.md is generated from README.Rmd. Please edit that file. -->

# rhythm <img src="man/figures/logo.svg" align="right" height="139" alt="" />

rhythm is an R package that draws when things happened: a row per
activity, a dot for each moment it was active, and a ribbon where it
went on. The darker the ribbon, the more happened.

It is descriptive, not prescriptive. It shows how activity is spread
over a day, a week, a month, a quarter or a year. It has no scores, no
goals and no opinion on what a good rhythm is.

## Installation

rhythm is not on CRAN yet. Install it from GitHub with
[pak](https://pak.r-lib.org):

``` r
# install.packages("pak")
pak::pak("tadascience/rhythm")
```

## Data

All it needs is a data frame with a `time` and an `activity`.
`github_activity()` makes one from what somebody did on GitHub, or
several people, or a team:

``` r
library(rhythm)

activity <- github_activity("octocat", "this month")
plot(rhythm(activity, "this month"))
```

The first time can take a few minutes for a busy month. Finished days
are then kept on your computer.

The examples below use some of the public activity of
[romainfrancois](https://github.com/romainfrancois) in December 2026,
until the 14th at 11:48: commits, issues opened, and pull requests
opened and merged.

``` r
library(lubridate)

activity <- read.csv(
  "https://raw.githubusercontent.com/tadascience/rhythm/main/data-raw/romainfrancois.csv"
)
activity$time <- ymd_hm(activity$time, tz = "Europe/Paris")
```

``` r
head(activity, 3)
#>                  time            activity      type
#> 1 2026-12-02 17:52:00 jupyter-xeus/xeus-r    commit
#> 2 2026-12-02 17:53:00 jupyter-xeus/xeus-r    commit
#> 3 2026-12-02 17:54:00 jupyter-xeus/xeus-r pr_opened
```

Activities can be in groups, and each group has its colour. `*` stands
for anything.

``` r
groups <- list(
  "R kernel" = c("*/xeus-r", "tadascience/hera"),
  "shi" = c("tadascience/shi", "tadascience/tada.shi"),
  "Widgets" = c("jupyter-xeus/xeus", "tadascience/*widget*"),
  "AI team" = paste0("tadascience/", c("colette", "rene", "team", "skills"))
)
```

## A day

Friday 11 December 2026, with a dot per active half hour.

``` r
friday <- rhythm(activity, "2026-12-11", groups = groups, tz = "Europe/Paris")
plot(friday)
```

<img src="man/figures/README-day-1.png" alt="Activity on 11 December 2026, from 00:00 to 24:00, with a row per repository." width="100%" />

## A month

December 2026 so far, with a dot per active day. `known_until` says when
the data stops: what comes after is paler, as nothing is known about it.

``` r
december <- rhythm(
  activity,
  "2026-12",
  groups = groups,
  known_until = ymd_hm("2026-12-14 11:48", tz = "Europe/Paris"),
  tz = "Europe/Paris"
)
plot(december)
```

<img src="man/figures/README-month-1.png" alt="Activity from 1 to 14 December 2026, with a row per repository. The rest of the month is paler." width="100%" />

## Views and themes

The view can also be a week (`"2026-W50"`), a quarter (`"2026-Q4"`) or a
year (`"2026"`), or relative to now: `"today"`, `"yesterday"`,
`"this week"`, `"last month"`. In a quarter or a year, a dot is a week.

Graphs are ggplot2 graphs, and the theme works as any other:

``` r
plot(december, extent = "activity") +
  theme_rhythm(accent = "#315CB2")
```

## Guides

- [From a day to a
  year](https://tada.science/rhythm/articles/rhythm.html): the five
  views, time zones, and what is not known yet.
- [The rhythm of GitHub
  activity](https://tada.science/rhythm/articles/github.html): what is
  collected, and what counts.
- [Show a rhythm, not what it is
  about](https://tada.science/rhythm/articles/private.html): for work
  that cannot be named in public.
