test_that("scale_y_cfu builds valid ggplot layers and renders cleanly", {
  df <- data.frame(
    conc = factor(c(0, 16, 32)),
    cfu = c(1e7, 1e4, 0)
  )

  p <- ggplot2::ggplot(df, ggplot2::aes(conc, cfu)) +
    ggplot2::geom_point() +
    scale_y_cfu(min_log = 3, max_log = 8, lod = 100) +
    ggplot2::theme_classic()

  expect_s3_class(p, "ggplot")
  expect_no_error(ggplot2::ggplotGrob(p))
})
