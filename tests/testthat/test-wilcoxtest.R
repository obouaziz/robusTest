test_that("wilcoxtest formula interface works", {

  data <- data.frame(
    x = rnorm(100),
    group = rep(c("A", "B"), each=50)
  )

  expect_equal(
    wilcoxtest(x ~ group, data)$p.value,
    wilcoxtest(x ~ group, data=data)$p.value
  )
})
