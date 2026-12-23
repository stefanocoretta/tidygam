get_rd_text <- function(rd_name) {
  pkg_root <- testthat::test_path("../..")
  db <- if (dir.exists(file.path(pkg_root, "man"))) {
    tools::Rd_db(dir = pkg_root)
  } else {
    tools::Rd_db(package = "tidygam")
  }
  paste(
    capture.output(tools::Rd2txt(db[[rd_name]], options = list(underline_titles = FALSE))),
    collapse = "\n"
  )
}

test_that("documentation states that two-variable series works for bivariate smooths s(x, y)", {
  for (rd_file in c("predict_gam.Rd", "plot.tidygam.Rd", "get_difference.Rd")) {
    txt <- get_rd_text(rd_file)
    expect_true(grepl("bivariate smooth", txt, ignore.case = TRUE), info = rd_file)
    expect_true(grepl("s\\(x, y\\)", txt), info = rd_file)
  }

  plot_txt <- get_rd_text("plot.tidygam.Rd")
  expect_true(grepl("bivariate smooth or tensor product smooth", plot_txt, ignore.case = TRUE))
})

test_that("predict_gam and plot work with two-variable series on bivariate smooths s(x, y)", {
  set.seed(10)
  sim_data <- mgcv::gamSim(4, n = 100, verbose = FALSE)

  m_s <- mgcv::gam(y ~ s(x0, x2, by = fac) + s(x1), data = sim_data)
  preds_s <- suppressWarnings(
    predict_gam(m_s, length_out = 5, series = c("x0", "x2"))
  )

  expect_s3_class(preds_s, "tidygam")
  expect_equal(attr(preds_s, "series"), c("x0", "x2"))
  expect_length(unique(preds_s$x1), 1)

  p_s <- plot(preds_s, comparison = "fac", raster_interp = TRUE)
  expect_s3_class(p_s, "ggplot")
})
