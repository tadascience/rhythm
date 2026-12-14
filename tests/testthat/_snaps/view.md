# anything else is an error that says what is accepted

    Code
      month(december(1), view = "2026-13")
    Condition
      Error in `rhythm()`:
      ! `view` cannot be "2026-13".
      i A period: "2026-12-12", "2026-W50", "2026-12", "2026-Q4" or "2026".
      i Relative to today: "today", "yesterday", or "this" or "last" and a "week", "month", "quarter" or "year", as in "last week".
      i A date, or a lubridate interval for any other range.

