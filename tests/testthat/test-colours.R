test_that("colours survive the conversion", {
  colours <- c("#036853", "#FFFFFF", "#000000", "#B03468", "#727A84")
  lch <- to_oklch(colours)
  expect_equal(from_oklch(lch$l, lch$c, lch$h), colours)
})

test_that("groups are equally light and vivid, and greys stay grey", {
  given <- c(a = "#036853", b = "#315CB2", c = "#B5651D", d = "#98A2AD")
  for (lightness in c(40, 62, 80)) {
    even <- even_colours(given, lightness)
    expect_named(even, names(given))
    lch <- to_oklch(even)
    expect_equal(lch$l, rep(lightness / 100, 4), tolerance = 0.01)
    expect_equal(lch$c[2:3], rep(lch$c[1], 2), tolerance = 0.03)
    expect_lt(lch$c[4], 0.03)
    # Hues are kept.
    expect_equal(lch$h[1:3], to_oklch(given)$h[1:3], tolerance = 0.02)
  }
})

test_that("a heat scale has the colour in its middle", {
  heat <- heat_colours("#059D7E", c(0, 0.25, 0.5, 0.75, 1))
  expect_equal(heat[3], "#059D7E")
  expect_true(all(diff(to_oklch(heat)$l) < 0))
})

test_that("the default bands are the existing ones", {
  tints <- vapply(c(0.24, 0.09, 0.07, 0.03), tint, "", colour = "#E99AB9")
  expect_equal(tints, c("#FAE7EE", "#FDF6F9", "#FDF8FA", "#FEFCFD"))
})

test_that("each group needs a colour", {
  r <- month(december(1:3, c("a", "b", "c")), groups = list(A = "a", B = "b"))
  expect_equal(
    group_colours(r$rows, c(B = "red", A = "blue")),
    c(A = "blue", B = "red", Other = other_colour)
  )
  expect_error(plot_rhythm(r, colours = c(A = "blue")), "B")
  expect_error(plot_rhythm(r, colours = c(A = "blurple", B = "red")), "colours")
  expect_length(group_colours(month(december(1))$rows, NULL), 1)
})
