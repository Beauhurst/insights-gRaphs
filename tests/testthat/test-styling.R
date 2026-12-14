test_that("palette ramps are darkest first and the right length", {
  expect_length(bh_palettes$purple, 10)
  expect_length(bh_palettes$teal, 11)
  expect_equal(bh_pal("purple")[5], bh_purple)
  expect_length(bh_pal("teal", 4), 4)
  expect_null(names(bh_pal("pink", 3)))
  expect_error(bh_pal("blue", 99))
})

test_that("text_contrast picks legible text", {
  expect_equal(
    text_contrast(c(bh_purple_0, bh_purple_9, NA)),
    c("white", bh_black_purple, bh_black_purple)
  )
})

test_that("number formats follow house rules", {
  expect_equal(fmt_gbp(c(412, 85300, 1.234e6, 999.6e6)), c("£412", "£85.3k", "£1.23m", "£1.00bn"))
  expect_equal(fmt_pct(c(0.412, 1)), c("41.2%", "100%"))
  expect_equal(fmt_num(85), "85")
})

test_that("theme builds", {
  expect_s3_class(theme_beauhurst(set_geom_defaults = FALSE), "theme")
})
