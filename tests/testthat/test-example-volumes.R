test_that("exampleVolumes() gives four aligned 2 mm volumes, identical each time", {
  seed <- if (exists(".Random.seed", globalenv())) get(".Random.seed", globalenv())
  v <- exampleVolumes()
  expect_named(v, c("anatomy", "stats", "effect", "labels"))
  for (a in v) expect_equal(dim(a), c(98, 117, 80))
  expect_equal(range(v$anatomy), c(0, 100))
  expect_true(max(v$stats) > 20 && min(v$stats) < -20)
  expect_true(max(v$effect) > 1 && min(v$effect) < -1)
  expect_setequal(unique(as.vector(v$labels)), 0:2)
  # stats and effect are zero outside the brain mask and genuinely decoupled inside
  outside <- v$labels == 0L
  inside <- !outside
  expect_true(all(v$stats[outside] == 0))
  expect_true(all(v$effect[outside] == 0))
  r <- cor(v$effect[inside], v$stats[inside])
  expect_true(r > 0.7 && r < 0.95)
  expect_identical(exampleVolumes(), v)
  # it does not use the random number generator
  expect_identical(if (exists(".Random.seed", globalenv())) get(".Random.seed", globalenv()), seed)
})

test_that("the example volumes draw", {
  v <- exampleVolumes()
  pdf(NULL); on.exit(dev.off())
  expect_no_error(sliceSeries(nrow = 1, ncol = 3, begin = 34, end = 88) %>%
                    anatomy(v$anatomy, 30, 95) %>%
                    overlay(v$stats, 3, 8, symmetric = TRUE) %>%
                    contours(v$labels, labels = 2, col = "white") %>%
                    draw())
})
