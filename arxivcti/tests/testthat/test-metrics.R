test_that("точность, полнота и F1 (2.1–2.3)", {
  r <- prf(tp = 8, fp = 2, fn = 4)
  expect_equal(r$P, 0.8)
  expect_equal(r$R, 8 / 12)
  expect_equal(r$F1, 2 * 0.8 * (8 / 12) / (0.8 + 8 / 12))
  expect_true(is.na(prf(0, 0, 0)$P))
})

test_that("сравнение множеств идентификаторов и бутстреп по публикациям", {
  sys <- data.frame(arxiv_id = c("a", "a", "b"), id = c("T1190", "T1059", "T1566"))
  ref <- data.frame(arxiv_id = c("a", "b", "b"), id = c("T1190", "T1566", "T1611"))
  cnt <- set_counts(sys, ref)
  expect_equal(sum(cnt$tp), 2); expect_equal(sum(cnt$fp), 1); expect_equal(sum(cnt$fn), 1)
  b1 <- prf_bootstrap(cnt, n_boot = 200, seed = 1)
  b2 <- prf_bootstrap(cnt, n_boot = 200, seed = 1)
  expect_identical(b1, b2)  # воспроизводимость при фиксированном seed
  expect_equal(b1$value[b1$metric == "F1"], prf(2, 1, 1)$F1)
})

test_that("каппа Коэна совпадает с расчётом вручную", {
  a <- c(rep("yes", 20), rep("no", 30)); b <- c(rep("yes", 15), rep("no", 5), rep("yes", 10), rep("no", 20))
  k <- cohen_kappa(a, b)
  po <- (15 + 20) / 50; pe <- (20 * 25 + 30 * 25) / 50^2
  expect_equal(k$kappa, (po - pe) / (1 - pe))
  expect_equal(cohen_kappa(a, a)$kappa, 1)
  expect_equal(cohen_kappa(a, a)$interpretation, "almost perfect")
})

test_that("доли K, S, сокращение времени E и стабильность U", {
  expect_equal(context_share(c(TRUE, TRUE, FALSE), c(TRUE, FALSE, TRUE), c(TRUE, TRUE, TRUE)), 0.5)
  expect_equal(time_reduction(60, 15), 75)
  expect_equal(stability(TRUE, TRUE)$U, 1)
  expect_equal(stability(TRUE, FALSE)$U, 0)
  expect_equal(screening_metrics(c(TRUE, TRUE, FALSE, FALSE), c(TRUE, FALSE, TRUE, FALSE))$P, 0.5)
})
