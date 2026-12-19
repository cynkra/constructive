test_that("GuideAxisTheta", {
  skip_on_cran()
  skip_if_not_installed("ggplot2")
  skip_if(with_versions(ggplot2 <= "3.5.2"))
  expect_construct(
    ggplot2::guide_axis_theta(angle = 0)
  )
})
