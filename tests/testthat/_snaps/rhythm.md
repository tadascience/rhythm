# activity after `known_until` is an error

    Code
      month(december(c(2, 12)), known_until = as.Date("2026-12-10"))
    Condition
      Error in `rhythm()`:
      ! `data` has activity after `known_until`, 2026-12-10.
      x The last is on 2026-12-12.

# data is checked

    Code
      month(data.frame(x = 1))
    Condition
      Error in `rhythm()`:
      ! `data` needs the columns time and activity.

# a rhythm is printed

    Code
      month(december(c(2, 3), c("a", "b")))
    Message
      <rhythm> monthly, 2026-12-01 to 2026-12-31
      2 activities, 2 dots

