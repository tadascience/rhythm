# Colours are computed in OKLCH: lightness (0 to 1), chroma, and hue (degrees).
# At the same lightness and chroma, colours look equally light and vivid.

to_oklch <- function(colour) {
  rgb <- t(grDevices::col2rgb(colour)) / 255
  rgb <- ifelse(rgb <= 0.04045, rgb / 12.92, ((rgb + 0.055) / 1.055)^2.4)
  lms <- rgb %*%
    rbind(
      c(0.4122214708, 0.2119034982, 0.0883024619),
      c(0.5363325363, 0.6806995451, 0.2817188376),
      c(0.0514459929, 0.1073969566, 0.6299787005)
    )
  lab <- lms^(1 / 3) %*%
    rbind(
      c(0.2104542553, 1.9779984951, 0.0259040371),
      c(0.7936177850, -2.4285922050, 0.7827717662),
      c(-0.0040720468, 0.4505937099, -0.8086757660)
    )
  data.frame(
    l = lab[, 1],
    c = sqrt(lab[, 2]^2 + lab[, 3]^2),
    h = (atan2(lab[, 3], lab[, 2]) * 180 / pi) %% 360
  )
}

# Linear RGB, outside of 0 to 1 when a screen cannot show the colour.
oklch_to_linear <- function(l, c, h) {
  a <- c * cos(h * pi / 180)
  b <- c * sin(h * pi / 180)
  lms <- cbind(
    l + 0.3963377774 * a + 0.2158037573 * b,
    l - 0.1055613458 * a - 0.0638541728 * b,
    l - 0.0894841775 * a - 1.2914855480 * b
  )^3
  lms %*%
    rbind(
      c(4.0767416621, -1.2684380046, -0.0041960863),
      c(-3.3077115913, 2.6097574011, -0.7034186147),
      c(0.2309699292, -0.3413193965, 1.7076147010)
    )
}

from_oklch <- function(l, c, h) {
  rgb <- pmin(pmax(oklch_to_linear(l, c, h), 0), 1)
  rgb <- ifelse(rgb <= 0.0031308, rgb * 12.92, 1.055 * rgb^(1 / 2.4) - 0.055)
  rgb <- matrix(pmin(pmax(rgb, 0), 1), ncol = 3)
  grDevices::rgb(rgb[, 1], rgb[, 2], rgb[, 3])
}

# The most chroma that a screen can show.
most_chroma <- function(l, h) {
  chroma <- seq(0, 0.4, by = 0.001)
  rgb <- oklch_to_linear(l, chroma, h)
  shown <- rowSums(rgb < -1e-4 | rgb > 1 + 1e-4) == 0
  # Up to the first one that cannot be shown.
  chroma[sum(cumprod(shown))]
}

is_grey <- function(lch) lch$c < 0.03

# Colours with the same lightness and the same chroma: the most that all their
# hues can have, and no more than they were given. Greys stay grey.
even_colours <- function(colours, lightness) {
  lch <- to_oklch(colours)
  grey <- is_grey(lch)
  l <- lightness / 100
  if (!all(grey)) {
    possible <- vapply(lch$h[!grey], most_chroma, numeric(1), l = l)
    lch$c[!grey] <- min(possible, max(lch$c[!grey]))
  }
  stats::setNames(from_oklch(l, lch$c, lch$h), names(colours))
}

# From very light to very dark, for `heat` between 0 and 1, with the colour in
# the middle.
heat_colours <- function(colour, heat) {
  lch <- to_oklch(colour)
  ends <- c(0.92, 0.2)
  chroma <- pmin(
    lch$c * c(0.4, 0.5),
    vapply(ends, most_chroma, numeric(1), h = lch$h)
  )
  along <- function(light, middle, dark) {
    stats::approx(c(0, 0.5, 1), c(light, middle, dark), heat)$y
  }
  from_oklch(
    along(ends[1], lch$l, ends[2]),
    along(chroma[1], lch$c, chroma[2]),
    rep(lch$h, length(heat))
  )
}

# The colour mixed with white.
tint <- function(colour, strength) {
  rgb <- 255 - (255 - grDevices::col2rgb(colour)) * strength
  grDevices::rgb(t(round(rgb)), maxColorValue = 255)
}

other_colour <- "#98A2AD"
default_colour <- "#B03468"
default_colours <- c(
  "#036853",
  "#315CB2",
  "#B5651D",
  "#B03468",
  "#7A4FB5",
  "#7C7A12"
)

# A colour for each group of the rows, named. Without groups, a single one that
# has no name.
group_colours <- function(rows, colours, call = rlang::caller_env()) {
  if (!is.null(colours)) {
    check_colours(colours, call)
  }
  groups <- levels(droplevels(rows$group))
  if (!length(groups)) {
    return(unname(colours[1]) %||% default_colour)
  }
  named <- setdiff(levels(rows$group), other)
  if (is.null(colours)) {
    if (length(named) > length(default_colours)) {
      cli::cli_abort(
        "There are {length(named)} groups: choose their {.arg colours}.",
        call = call
      )
    }
    colours <- stats::setNames(default_colours[seq_along(named)], named)
  }
  if (!other %in% names(colours)) {
    colours[[other]] <- other_colour
  }
  missing <- setdiff(groups, names(colours))
  if (length(missing)) {
    cli::cli_abort(
      "{.arg colours} needs a colour for the group{?s} {.val {missing}}.",
      call = call
    )
  }
  unlist(colours)[c(intersect(c(named, other), groups))]
}

check_colours <- function(colours, call) {
  valid <- is.character(colours) &&
    length(colours) > 0 &&
    !anyNA(colours) &&
    !inherits(try(grDevices::col2rgb(colours), silent = TRUE), "try-error")
  if (!valid) {
    cli::cli_abort(
      c(
        "{.arg colours} must be colours, named after the groups.",
        i = "For example, {.code c(Engines = \"#036853\")}."
      ),
      call = call
    )
  }
}
