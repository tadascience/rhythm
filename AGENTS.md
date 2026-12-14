# Agent instructions for rhythm

`rhythm` is an R package that draws when activities happened: a row per
activity, a dot per active moment, a ribbon where it went on. Development
practices are in [CONTRIBUTING.md](CONTRIBUTING.md).

## Build and test

```sh
LANGUAGE=en Rscript -e 'devtools::document(); devtools::test()'
LANGUAGE=en Rscript -e 'devtools::check()'
air format . --check
```

## Structure

- **Preparing** the data (periods, dots, ribbons, order of the rows) is
  separate from **drawing** it, and is tested without drawing.
- **Collecting** activity from GitHub is optional. Preparing and drawing take
  any data frame and never call the collector.

## Invariants

- Descriptive, not prescriptive: no scores, goals, rankings or advice.
- No activity, not known yet, and in the future are three different things.
  They are never confused.
- Times are read in one explicit time zone.
- Labels are text, never markup.
- Colours and lines around the data are theme elements, changed with
  `+ theme()`.
- Tests use neither the network nor anybody's GitHub login or cache.
- Private repositories are left out unless the user asks for them.
- Nothing specific to one organisation or to one downstream package.

## Scope

One kind of graph, at five scales: day, week, month, quarter and year. Other
graphs, calendar heatmaps and analytics are out of scope.
