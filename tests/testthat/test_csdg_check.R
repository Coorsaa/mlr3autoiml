test_that("improvement, minimum importance, and fold criterion follow the article", {
  imp = make_importance_fixture()
  expect_equal(imp$improvement$improvement, 0.4)
  chk = check_fixture(claim_relies_mainly(imp, k = 2, factor = 2), imp)
  expect_equal(chk$criteria$tau[["m1"]], 0.004)
  expect_equal(chk$criteria$min_difference[["m1"]], 0.004)
  expect_identical(chk$criteria$need, 4L)
  expect_identical(check_fixture(claim_relies_mainly(imp), imp, stability = 0.75)$criteria$need, 3L)
  expect_identical(chk$criteria$sources$min_importance, "article convention")
  expect_identical(chk$criteria$sources$stability, "article convention")
  expect_identical(chk$criteria$sources$factor, "article convention")
  expect_identical(chk$criteria$sources$interval_rule, "article recommendation")
  expect_identical(chk$criteria$fixed, format(Sys.Date()))
  expect_identical(check_fixture(claim_relies_mainly(imp), imp, stability = 0.75)$criteria$sources$stability,
    "set by the analyst")
  expect_match(chk$records[[which(chk$table$check == "minimum_importance")]]$criterion_source,
    "minimum importance 1%: article convention")
})

test_that("relies_mainly content: averages, ratios, margins, and corrected interval", {
  imp = make_importance_fixture()
  chk = check_fixture(claim_relies_mainly(imp, k = 2, factor = 2), imp)
  content = chk$details$content$m1
  expect_identical(content$largest_other, "c")
  expect_equal(unname(content$averages), c(0.30, 0.20, 0.05))
  expect_equal(unname(content$ratios), c(6, 4))
  m = content$margins
  expect_equal(m$estimate, c(0.20, 0.10))
  expect_equal(m$se[[1L]], 0)
  expect_equal(m$se[[2L]], sqrt((1 / 4 + 1 / 3) * 0.0008 / 3), tolerance = 1e-10)
  expect_equal(m$se[[2L]], 0.012472, tolerance = 1e-4)
  # The interval doubles the corrected standard error (se_factor = 2, the default).
  expect_identical(m$se_factor, c(2, 2))
  expect_identical(chk$criteria$se_factor, 2)
  expect_identical(chk$criteria$sources$se_factor, "article recommendation")
  expect_equal(m$lower[[2L]], 0.10 - stats::qt(0.975, 3) * 2 * m$se[[2L]])
  expect_equal(c(m$lower[[2L]], m$upper[[2L]]), c(0.0206, 0.1794), tolerance = 1e-3)
  expect_equal(m$mc_threshold[[1L]], stats::qt(0.975, 2) * sqrt(4 * (0.01^2 / 3 + 4 * 0.01^2 / 3)) / 4)
  expect_equal(m$mc_ratio[[2L]], m$mc_se[[2L]] / (2 * m$se[[2L]]))
  expect_true(all(m$beyond_mc))
  expect_identical(chk$table[check == "content", status], "supported")
  expect_match(chk$table[check == "content", observation], paste("Corrected 95% intervals, with the standard errors",
    "doubled; weakest comparison: standard error doubled to 0.025, Monte Carlo standard error 0.0065\\."))
  expect_match(gsub("\\s+", " ", format(chk)[[2L]]),
    "corrected 95% interval with doubled (tripled for dependent pairs) standard error must clear", fixed = TRUE)
  expect_match(chk$records[[which(chk$table$check == "content")]]$criterion_source,
    "standard error factor 2: article recommendation")
  expect_pass_through(chk)
  # se_factor = 1 gives the corrected interval itself.
  plain = check_fixture(claim_relies_mainly(imp, k = 2, factor = 2), imp, se_factor = 1)
  m1 = plain$details$content$m1$margins
  expect_equal(m1$lower[[2L]], 0.10 - stats::qt(0.975, 3) * m1$se[[2L]])
  expect_equal(c(m1$lower[[2L]], m1$upper[[2L]]), c(0.0603, 0.1397), tolerance = 1e-3)
  expect_identical(plain$criteria$sources$se_factor, "set by the analyst")
  expect_match(plain$table[check == "content", observation], "Corrected 95% intervals; weakest comparison: standard",
    fixed = TRUE)
  expect_error(check_fixture(claim_relies_mainly(imp, k = 2), imp, se_factor = 0.5), "se_factor")
})

# Ten folds with n_test / n_train = 1/9 and permutation values within 1e-5 of the fold values in `centers`.
ten_fold_fixture = function(centers) {
  fits = make_importance_fixture()$fits
  fits$K = 10L
  fits$n = 1000L
  fits$n_train = rep(900L, 10L)
  fits$n_test = rep(100L, 10L)
  fits$resampling_label = "10-fold cross-validation"
  spread = matrix(1e-5, 10L, ncol(centers), dimnames = dimnames(centers))
  losses = data.table::data.table(learner = "m1", iteration = 1:10, loss = 0.6, loss_baseline = 1)
  .csdg_new_importance(fits, loss = "mse", repetitions = 3L, batch_size = 1L, seed = 2L, groups = NULL,
    strata_features = NULL, strata_definition = NULL, pfi = list(m1 = fixture_pfi(centers, spread)),
    conditional = NULL, losses = losses)
}

test_that("a ranking claim needs every comparison with an unnamed predictor, not only the largest other", {
  # d has a smaller average than c, the largest other predictor, but varies across folds.
  centers = cbind(a = rep(1.1, 10L), b = rep(1, 10L), c = rep(0.445, 10L), d = c(rep(0.49, 9L), 0))
  imp = ten_fold_fixture(centers)
  chk = check_fixture(claim_relies_mainly(imp, k = 2, factor = 2, marginal_only = TRUE), imp, judgments = g0b_judged())
  content = chk$details$content$m1
  expect_identical(content$largest_other, "c")
  expect_identical(content$comparisons[versus == "c", status], c("supported", "supported"))
  expect_identical(content$comparisons[versus == "d", status], c("open", "open"))
  bd = content$comparisons[predictor == "b" & versus == "d"]
  values = centers[, "b"] - 2 * centers[, "d"]
  expect_equal(bd$lower, mean(values) - stats::qt(0.975, 9) * 2 * sqrt((1 / 10 + 1 / 9) * stats::var(values)))
  expect_equal(c(bd$estimate, bd$lower, bd$upper), c(0.118, -0.526, 0.762), tolerance = 1e-3)
  expect_identical(content$margins$versus, c("d", "d"))
  expect_identical(chk$details$stability$m1$n_holds, 10L)
  row = chk$table[check == "content"]
  expect_identical(row$status, "open")
  expect_match(row$observation,
    "weakest of the 4 comparisons with other predictors \\(2 open\\): b minus 2 x d, 0.118 \\[-0.526, 0.762\\]")
  expect_match(row$observation, "The margin of b over d is inconclusive: the lower bound -0.526")
  res = csdg_assess(chk)
  expect_identical(res$assessment, "unresolved")
  expect_identical(res$decisive$check, "content")
  expect_match(res$report, "Content \\(G2\\) is open: .*the margin of b over d is inconclusive \\(lower bound -0.526")
  expect_pass_through(chk)
  new_imp = ten_fold_fixture(centers)
  new_imp$fits$data_hash = "new_data"
  expect_identical(csdg_confirm(chk, new_imp)$assessment, "unresolved")

  centers[, "c"] = 0.9
  centers[, "d"] = c(rep(0.95, 9L), 0)
  imp = ten_fold_fixture(centers)
  chk = check_fixture(claim_top_k(imp, k = 2, marginal_only = TRUE), imp, judgments = g0b_judged())
  content = chk$details$content$m1
  expect_identical(content$largest_other, "c")
  expect_identical(content$comparisons[versus == "c", status], c("supported", "supported"))
  expect_identical(content$comparisons[versus == "d", status], c("open", "open"))
  expect_identical(chk$table[check == "stability", status], "supported")
  expect_identical(csdg_assess(chk)$assessment, "unresolved")
})

test_that("a ranking claim is met if every comparison with an unnamed predictor is supported", {
  centers = cbind(a = rep(1.1, 10L), b = rep(1, 10L), c = rep(0.445, 10L), d = rep(c(0.40, 0.44), 5L))
  imp = ten_fold_fixture(centers)
  chk = check_fixture(claim_relies_mainly(imp, k = 2, factor = 2), imp, judgments = g0b_judged())
  content = chk$details$content$m1
  expect_identical(nrow(content$comparisons), 4L)
  expect_true(all(content$comparisons$status == "supported"))
  expect_identical(content$largest_other, "c")
  expect_identical(content$margins$versus, c("d", "d"))
  bd = content$comparisons[predictor == "b" & versus == "d"]
  values = centers[, "b"] - 2 * centers[, "d"]
  expect_equal(bd$lower, mean(values) - stats::qt(0.975, 9) * 2 * sqrt((1 / 10 + 1 / 9) * stats::var(values)))
  expect_match(chk$table[check == "content", observation],
    "weakest of the 4 comparisons with other predictors: b minus 2 x d, 0.160 \\[0.0724, 0.248\\]")
  expect_identical(chk$table[check == "content", status], "supported")
  expect_identical(csdg_assess(chk)$assessment, "met")
  # With twice the spread of d, the comparison is supported only without doubling the standard error.
  centers[, "d"] = rep(c(0.36, 0.46), 5L)
  imp = ten_fold_fixture(centers)
  chk = check_fixture(claim_relies_mainly(imp, k = 2, factor = 2), imp, judgments = g0b_judged())
  expect_identical(chk$details$content$m1$comparisons[predictor == "b" & versus == "d", status], "open")
  expect_identical(csdg_assess(chk)$assessment, "unresolved")
  plain = check_fixture(claim_relies_mainly(imp, k = 2, factor = 2), imp, judgments = g0b_judged(), se_factor = 1)
  expect_match(plain$table[check == "content", observation],
    "weakest of the 4 comparisons with other predictors: b minus 2 x d, 0.180 \\[0.0704, 0.290\\]")
  expect_identical(csdg_assess(plain)$assessment, "met")
})

test_that("another learner as context names a weakest comparison that is not with the largest other predictor", {
  m2 = fixture_centers()
  m2[, "b"] = 0.20
  m2[, "d"] = c(0.09, 0, 0.09, 0)
  imp = make_importance_fixture(centers = list(m1 = fixture_centers(), m2 = m2))
  chk = check_fixture(claim_relies_mainly(imp, k = 2, factor = 2), imp, judgments = g0b_judged())
  row = chk$table[check == "models"]
  expect_identical(row$learner, "m2")
  expect_identical(chk$details$models$m2$content$status, "open")
  expect_identical(row$observation, paste("learner m2: the result is inconclusive (a 0.300 and b 0.200 versus 0.0500",
    "for c; weakest comparison: b minus 2 x d, 0.110 [-0.395, 0.615])."))
  expect_identical(csdg_assess(chk)$assessment, "met")
})

test_that("Monte Carlo rule of a fold difference reuses csdg_pfi_mc_difference()", {
  imp = make_importance_fixture()
  raw = .csdg_raw(imp, "m1", "a")
  raw_c = .csdg_raw(imp, "m1", "c")
  mc = csdg_pfi_mc_difference(raw[1L, ], 2 * raw_c[1L, ])
  expect_equal(mc$se, sqrt(0.01^2 / 3 + 4 * 0.01^2 / 3))
  expect_equal(mc$se, 0.012910, tolerance = 1e-5)
  expect_equal(mc$threshold, 4.302653 * 0.012910, tolerance = 1e-4)
  chk = check_fixture(claim_relies_mainly(imp, k = 2, factor = 2), imp)
  expect_equal(chk$details$stability$m1$folds$se[[1L]], mc$se)
})

test_that("minimum importance is open within and contradicted beyond Monte Carlo error", {
  centers = fixture_centers()
  centers[, "b"] = 0.002
  imp = make_importance_fixture(centers = list(m1 = centers))
  chk = suppressWarnings(check_fixture(claim_relies_mainly(imp, k = 2, predictors = c("a", "b")), imp))
  tab = chk$details$minimum_importance$m1$table
  expect_equal(tab[predictor == "b", mc_se], sqrt(4 * 0.01^2 / 3) / 4)
  expect_equal(tab[predictor == "b", mc_threshold], 0.01242, tolerance = 1e-3)
  expect_identical(chk$table[check == "minimum_importance", status], "open")
  spread = fixture_spread()
  spread[, "b"] = 0.0001
  imp = make_importance_fixture(centers = list(m1 = centers), spread = list(m1 = spread))
  chk = suppressWarnings(check_fixture(claim_relies_mainly(imp, k = 2, predictors = c("a", "b")), imp))
  expect_identical(chk$table[check == "minimum_importance", status], "contradicted")
  expect_pass_through(chk)
})

test_that("a learner without improvement leaves the minimum importance open", {
  imp = make_importance_fixture(loss = 1.1)
  claim = claim_relies_mainly(imp, k = 2)
  expect_warning(check_fixture(claim, imp), "does not improve")
  chk = suppressWarnings(check_fixture(claim, imp))
  expect_identical(chk$table[check == "minimum_importance", status], "open")
  expect_identical(csdg_assess(chk)$assessment, "unresolved")
})

test_that("order claims: fold counts, undecided folds, and Holm reversal", {
  imp = make_importance_fixture()
  chk = check_fixture(claim_order(imp, "a", "b"), imp)
  expect_identical(chk$details$stability$m1$n_holds, 4L)
  expect_identical(chk$table[check == "stability", status], "supported")

  imp = make_importance_fixture(centers = list(m1 = with_fold3(c(a = 0.20, b = 0.21))))
  chk = check_fixture(claim_order(imp, "a", "b"), imp, stability = 0.75)
  folds = chk$details$stability$m1$folds
  expect_equal(folds$d[[3L]], -0.01)
  expect_equal(folds$se[[3L]], 0.008165, tolerance = 1e-4)
  expect_equal(folds$threshold[[3L]], 4.302653 * 0.008165, tolerance = 1e-4)
  expect_identical(folds$class[[3L]], "undecided")
  expect_identical(chk$table[check == "stability", status], "supported")
  chk = check_fixture(claim_order(imp, "a", "b"), imp, stability = 1)
  expect_identical(chk$table[check == "stability", status], "open")

  spread = fixture_spread()
  spread[3L, c("a", "b")] = 0.001
  imp = make_importance_fixture(centers = list(m1 = with_fold3(c(a = 0.10, b = 0.30))), spread = list(m1 = spread))
  chk = suppressWarnings(check_fixture(claim_order(imp, "a", "b"), imp, stability = 1))
  folds = chk$details$stability$m1$folds
  expect_equal(folds$threshold[[3L]], stats::qt(1 - 0.05 / (2 * 4), 2) * sqrt(2 * 0.001^2 / 3))
  expect_equal(folds$threshold[[3L]], 8.860200 * 0.000816, tolerance = 1e-3)
  expect_identical(folds$class[[3L]], "fails")
  # A fold that fails beyond Monte Carlo error is reported, but the shortfall leaves stability open.
  expect_identical(chk$table[check == "stability", status], "open")
  expect_pass_through(chk)

  centers = fixture_centers()
  centers[, "a"] = c(0.90, 0.10, 0.10, 0.10)
  centers[, "b"] = c(0.10, 0.14, 0.13, 0.12)
  imp = make_importance_fixture(centers = list(m1 = centers), spread = list(m1 = fixture_spread(0.001)))
  folds = check_fixture(claim_order(imp, "a", "b"), imp, stability = 1)$details$stability$m1$folds
  expect_equal(folds$threshold[2:4], stats::qt(1 - 0.05 / (2 * 4:2), 2) * sqrt(2 * 0.001^2 / 3))
  expect_identical(folds$class, c("holds", "fails", "fails", "fails"))
})

test_that("a failing fold below the smallest relevant difference is undecided", {
  spread = fixture_spread()
  spread[3L, c("a", "b")] = 0.0001
  imp = make_importance_fixture(centers = list(m1 = with_fold3(c(a = 0.199, b = 0.2005))),
    spread = list(m1 = spread))
  chk = check_fixture(claim_order(imp, "a", "b"), imp)
  folds = chk$details$stability$m1$folds
  expect_true(folds$beyond[[3L]])
  expect_identical(folds$class[[3L]], "undecided")
})

test_that("selection stability reports neighboring cutoffs", {
  imp = make_importance_fixture()
  chk = check_fixture(claim_relies_mainly(imp, k = 2, factor = 2), imp)
  st = chk$details$stability$m1
  expect_identical(st$n_holds, 4L)
  expect_identical(st$neighbors$cutoff, c(1L, 3L))
  expect_identical(st$neighbors$folds, c(0L, 4L))
  chk = check_fixture(claim_top_k(imp, k = 2), imp)
  expect_identical(chk$details$stability$m1$n_holds, 4L)
  expect_equal(chk$details$content$m1$margins[predictor == "b", estimate], 0.15)
})

test_that("the corrected interval leaves a property open but never supports it", {
  imp = make_importance_fixture()
  claim = claim_order(imp, "b", "c")
  chk = check_fixture(claim, imp, min_difference = 0.2, judgments = g0b_judged())
  m = chk$details$content$m1$margins
  expect_equal(m$lower, 0.15 - stats::qt(0.975, 3) * 2 * sqrt(7 / 12 * stats::var(c(0.15, 0.13, 0.17, 0.15))))
  expect_identical(chk$table[check == "content", status], "open")
  expect_identical(csdg_assess(chk)$assessment, "unresolved")
  chk = check_fixture(claim, imp, min_difference = 0.2, interval_rule = "report_only", judgments = g0b_judged())
  expect_identical(chk$table[check == "content", status], "supported")
  expect_identical(csdg_assess(chk)$assessment, "met")
})

test_that("conditional PFI that reverses the result contradicts the procedure", {
  imp = make_importance_fixture(conditional = list(b = list(centers = rep(0.001, 4L), spread = 0.0001)))
  chk = check_fixture(claim_relies_mainly(imp, k = 2, factor = 2), imp)
  comparisons = chk$details$procedure$m1$comparisons
  expect_identical(comparisons[comparison == "minimum_importance", outcome], "reversed")
  expect_identical(chk$table[check == "procedure", status], "contradicted")
  expect_identical(csdg_assess(chk)$assessment, "not_met")
  expect_pass_through(chk)
  chk = check_fixture(claim_relies_mainly(imp, k = 2, factor = 2, marginal_only = TRUE), imp)
  expect_identical(chk$table[check == "procedure", status], "supported")

  imp = make_importance_fixture(conditional = list(b = list(centers = rep(0.095, 4L), spread = 0.01)))
  chk = check_fixture(claim_relies_mainly(imp, k = 2, factor = 2), imp)
  comparisons = chk$details$procedure$m1$comparisons
  expect_identical(comparisons[comparison == "minimum_importance", outcome], "holds")
  rows = comparisons[comparison == "content" & predictor == "b"]
  expect_identical(rows$versus, c("c", "d"))
  # b - 2 d has the fold values 0.075, 0.095, 0.055, 0.075: its lower bound is 0.0353 with the corrected standard
  # error and -0.0044 with the standard error doubled.
  expect_identical(rows[versus == "d", outcome], "inconclusive")
  expect_identical(rows[versus == "d", reason], "interval")
  expect_equal(rows[versus == "d", lower], 0.075 - stats::qt(0.975, 3) * 2 * sqrt(7 / 12 * 0.0008 / 3))
  plain = check_fixture(claim_relies_mainly(imp, k = 2, factor = 2), imp, se_factor = 1)
  expect_identical(plain$details$procedure$m1$comparisons[comparison == "content" & versus == "d", outcome], "holds")
  row = rows[versus == "c"]
  expect_equal(row$estimate, -0.005)
  expect_equal(row$threshold, stats::qt(0.975, 2) * 0.006455, tolerance = 1e-3)
  expect_identical(row$outcome, "inconclusive")
  expect_identical(chk$table[check == "procedure", status], "open")
  observation = chk$table[check == "procedure", observation]
  expect_match(observation,
    "b 0.0950 versus 0.0500 for c, the weakest of 2 comparisons \\(the result is inconclusive, within Monte Carlo")
  expect_match(observation, "Whether the result holds under the other perturbation is open")
})

test_that("grouped PFI that reverses the result contradicts the procedure", {
  groups = list(
    cd = list(members = c("c", "d"), centers = rep(0.16, 4L)),
    ac = list(members = c("a", "c"), centers = rep(0.40, 4L))
  )
  imp = make_importance_fixture(groups = groups)
  chk = check_fixture(claim_relies_mainly(imp, k = 2, factor = 2), imp)
  comparisons = chk$details$procedure$m1$comparisons
  expect_identical(unique(comparisons$versus), "cd")
  expect_identical(comparisons[predictor == "b", outcome], "reversed")
  expect_identical(chk$table[check == "procedure", status], "contradicted")
  expect_pass_through(chk)
})

test_that("grouped PFI is compared with every group without named predictors", {
  centers = fixture_centers()
  centers[, "b"] = 0.10
  groups = list(
    bc = list(members = c("b", "c"), centers = rep(0.12, 4L)),
    cd = list(members = c("c", "d"), centers = c(0.02, 0.18, 0.02, 0.18))
  )
  imp = make_importance_fixture(centers = list(m1 = centers), groups = groups)
  chk = check_fixture(claim_relies_mainly(imp, k = 1, factor = 2), imp, judgments = g0b_judged())
  expect_identical(chk$table[check == "content", status], "supported")
  comparisons = chk$details$procedure$m1$comparisons
  expect_identical(comparisons$versus, c("bc", "cd"))
  expect_identical(comparisons$outcome, c("holds", "inconclusive"))
  expect_identical(chk$table[check == "procedure", status], "open")
  expect_match(chk$table[check == "procedure", observation],
    "a 0.300 versus 0.100 for cd \\(c, d\\), the weakest of 2 groups without named predictors \\(the result is")
  expect_identical(csdg_assess(chk)$assessment, "unresolved")
})

# Hand-computed values for the symmetric rule. With K = 4, n_test / n_train = 1/3, and fold values with deviations
# (+0.08, -0.08, +0.06, -0.06), the corrected se is sqrt((1/4 + 1/3) * 0.02 / 3) = 0.062361 and the half-width with
# the standard error doubled qt(.975, 3) * 2 * se = 0.39692; with deviations (+0.09, -0.09, +0.07, -0.07),
# se = 0.071102 and half-width 0.45256.
# With spread 0.01 and R = 3, the Monte Carlo threshold of a difference a - b is qt(.975, 2) * sqrt(2e-4 / 3) / 2 =
# 0.017566, and of a - 2b it is qt(.975, 2) * sqrt(5e-4 / 3) / 2 = 0.027774.
open_pair_centers = function() {
  m = fixture_centers()
  m[, "b"] = c(0.24, 0.40, 0.26, 0.38)
  m
}

test_that("a negative margin whose interval includes zero is open, in both orders", {
  imp = make_importance_fixture(centers = list(m1 = open_pair_centers()))
  chk = suppressWarnings(check_fixture(claim_order(imp, "b", "a"), imp))
  m = chk$details$content$m1$margins
  expect_equal(m$estimate, 0.02)
  expect_equal(m$se, sqrt((1 / 4 + 1 / 3) * 0.02 / 3))
  expect_equal(c(m$lower, m$upper), 0.02 + c(-1, 1) * stats::qt(0.975, 3) * 2 * 0.062361, tolerance = 1e-4)
  expect_equal(m$mc_threshold, stats::qt(0.975, 2) * sqrt(2e-4 / 3) / 2)
  expect_equal(m$mc_threshold, 0.017566, tolerance = 1e-4)
  expect_identical(m$status, "open")
  expect_identical(m$reason, "interval")
  chk_ab = suppressWarnings(check_fixture(claim_order(imp, "a", "b"), imp, judgments = g0b_judged()))
  m_ab = chk_ab$details$content$m1$margins
  expect_equal(m_ab$estimate, -0.02)
  expect_equal(c(m_ab$lower, m_ab$upper), c(-0.41692, 0.37692), tolerance = 1e-4)
  expect_true(m_ab$beyond_mc)
  expect_identical(chk_ab$table[check == "content", status], "open")
  expect_identical(chk_ab$table[check == "stability", status], "open")
  res_ab = csdg_assess(chk_ab)
  expect_identical(res_ab$assessment, "unresolved")
  expect_identical(res_ab$decisive$check, c("content", "stability"))
  expect_match(res_ab$report, "also, stability \\(G5\\) is open: a exceeds b in 2 of 4 folds, fewer than the 4 required")
  expect_match(chk_ab$table[check == "content", observation], "negative but inconclusive: the upper bound 0.377")
  expect_match(chk_ab$table[check == "content", summary],
    "the reversal is inconclusive \\(upper bound 0.377, above -0.0040\\)")
  expect_match(chk_ab$table[check == "content", observation],
    "Corrected 95% interval, with the standard error doubled to 0.12; Monte Carlo standard error 0.0041.", fixed = TRUE)
  expect_pass_through(chk_ab)
})

test_that("a relies-mainly margin beyond Monte Carlo error but with an inconclusive interval is open", {
  m = fixture_centers()
  m[, "b"] = c(0.125, 0.215, 0.135, 0.205)
  imp = make_importance_fixture(centers = list(m1 = m))
  chk = check_fixture(claim_relies_mainly(imp, k = 1, factor = 2), imp)
  margin = chk$details$content$m1$margins
  expect_equal(margin$estimate, -0.04)
  expect_equal(margin$mc_threshold, 0.027774, tolerance = 1e-4)
  expect_equal(c(margin$lower, margin$upper), -0.04 + c(-1, 1) * 0.45256, tolerance = 1e-4)
  expect_identical(margin$status, "open")
  expect_identical(chk$table[check == "content", status], "open")
  expect_identical(.csdg_ratio(chk$details$content$m1$ratios), "1.76")
})

test_that("a reversal beyond Monte Carlo error and the interval is contradicted", {
  imp = make_importance_fixture()
  chk = suppressWarnings(check_fixture(claim_order(imp, "b", "a"), imp))
  m = chk$details$content$m1$margins
  expect_equal(c(m$lower, m$upper), -0.10 + c(-1, 1) * stats::qt(0.975, 3) * 2 * 0.012472, tolerance = 1e-4)
  expect_identical(m$status, "contradicted")
  chk = suppressWarnings(check_fixture(claim_order(imp, "b", "a"), imp, min_difference = 0.07))
  expect_identical(chk$details$content$m1$margins$status, "open")
  chk = suppressWarnings(check_fixture(claim_order(imp, "b", "a"), imp, min_difference = 0.07,
    interval_rule = "report_only"))
  expect_identical(chk$details$content$m1$margins$status, "contradicted")
})

test_that("G6a uses the same symmetric rule for each covered learner", {
  imp = make_importance_fixture(centers = list(m1 = fixture_centers(), m2 = open_pair_centers()))
  chk = check_fixture(claim_order(imp, "a", "b", learners = c("m1", "m2")), imp, judgments = g0b_judged())
  content = chk$table[gate == "G6a" & check == "content"]
  expect_identical(content$learner, c("m1", "m2"))
  expect_identical(content$status, c("supported", "open"))
  expect_false(any(chk$table$gate == "G2" & chk$table$check == "content"))
  res = csdg_assess(chk)
  expect_identical(res$assessment, "unresolved")
  expect_match(res$report, "Content \\(G6a\\) for learner m2 is open")
  expect_identical(chk$table[gate == "G2" & check == "procedure" & learner == "m2", role], "context")
  expect_pass_through(chk)
})

test_that("the minimum importance is open within Monte Carlo error on either side", {
  centers = fixture_centers()
  centers[, "b"] = 0.010
  imp = make_importance_fixture(centers = list(m1 = centers))
  chk = suppressWarnings(check_fixture(claim_relies_mainly(imp, k = 2, predictors = c("a", "b")), imp))
  tab = chk$details$minimum_importance$m1$table
  expect_equal(tab[predictor == "b", mc_threshold], stats::qt(0.975, 2) * sqrt(4 * 0.01^2 / 3) / 4)
  expect_true(tab[predictor == "b", holds])
  expect_false(tab[predictor == "b", beyond_mc])
  expect_identical(chk$table[check == "minimum_importance", status], "open")
})

test_that("a shortfall of the minimum importance counts only beyond the corrected interval", {
  centers = fixture_centers()
  centers[, "b"] = c(0.0005, 0.0035, 0.0005, 0.0035)
  spread = fixture_spread()
  spread[, "b"] = 0.0001
  imp = make_importance_fixture(centers = list(m1 = centers), spread = list(m1 = spread))
  chk = suppressWarnings(check_fixture(claim_relies_mainly(imp, k = 2, predictors = c("a", "b")), imp))
  tab = chk$details$minimum_importance$m1$table
  expect_true(tab[predictor == "b", beyond_mc])
  expect_equal(tab[predictor == "b", upper], 0.002 + stats::qt(0.975, 3) * 2 * sqrt((1 / 4 + 1 / 3) * 3e-6))
  expect_equal(tab[predictor == "b", upper], 0.010420, tolerance = 1e-4)
  expect_identical(tab[predictor == "b", status], "open")
  expect_match(chk$table[check == "minimum_importance", observation],
    "the upper bound of the corrected interval with doubled standard error \\(0.0104\\) reaches it, so the shortfall")
  expect_match(chk$table[check == "minimum_importance", criterion],
    "a shortfall counts only if the upper bound of the corrected interval with doubled standard error is below it")
  chk = suppressWarnings(check_fixture(claim_relies_mainly(imp, k = 2, predictors = c("a", "b")), imp,
    interval_rule = "report_only"))
  expect_identical(chk$table[check == "minimum_importance", status], "contradicted")
})

test_that("a conditional shortfall within the corrected interval leaves the procedure open", {
  imp = make_importance_fixture(conditional = list(b = list(centers = c(0.0005, 0.0035, 0.0005, 0.0035),
    spread = 0.0001)))
  chk = check_fixture(claim_order(imp, "b", "c"), imp)
  row = chk$details$procedure$m1$comparisons[comparison == "minimum_importance"]
  expect_identical(row$status, "open")
  expect_identical(row$outcome, "inconclusive")
  expect_identical(chk$table[check == "procedure", status], "open")
  expect_match(chk$table[check == "procedure", observation],
    "ithin the supplied strata, b adds 0.0020 \\(below the minimum importance 0.0040, inconclusive given its corrected")
})

test_that("a perturbation counts only if the marginal result holds", {
  conditional = list(a = list(centers = rep(0.30, 4L)), b = list(centers = rep(0.10, 4L)))
  imp = make_importance_fixture(conditional = conditional)
  chk = suppressWarnings(check_fixture(claim_order(imp, "b", "a"), imp))
  comparisons = chk$details$procedure$m1$comparisons
  expect_identical(comparisons[comparison == "content", outcome], "unchanged")
  expect_identical(chk$table[check == "procedure", status], "supported")
  expect_identical(chk$table[check == "content", status], "contradicted")
  expect_match(chk$table[check == "procedure", observation], "as under marginal permutation")
})

test_that("ties at the cutoff do not reproduce a selection", {
  P = c(a = 0.3, b = 0, c = 0, d = 0)
  expect_false(.csdg_fold_ranking(P, c("a", "b"), 1, "top_k")$holds)
  expect_true(.csdg_fold_ranking(P, "a", 1, "top_k")$holds)
  expect_false(.csdg_fold_ranking(P, c("a", "b"), 2, "relies_mainly")$holds)
  m = fixture_centers()
  m[, c("c", "d")] = 0.05
  imp = make_importance_fixture(centers = list(m1 = m))
  expect_warning(claim_top_k(imp, k = 3), "ties at the cutoff")
})

test_that("the extrapolation screen flags a high R^2 on the other predictors as an unresolved threat to G2", {
  set.seed(4)
  z = stats::rnorm(50)
  dat = data.frame(a = z, b = z + stats::rnorm(50, sd = 0.1), c = stats::rnorm(50), d = stats::rnorm(50), y = z)
  imp = make_importance_fixture()
  imp$fits$task = mlr3::as_task_regr(dat, target = "y")
  r2 = summary(stats::lm(a ~ b + c + d, data = dat))$r.squared
  chk = check_fixture(claim_relies_mainly(imp, k = 2), imp, judgments = g0b_judged())
  screen = chk$details$dependence
  expect_equal(screen[predictor == "a", r2], r2, tolerance = 1e-10)
  expect_identical(screen[predictor == "a", partner], "b")
  expect_equal(screen[predictor == "a", partner_r2], stats::cor(dat$a, dat$b)^2, tolerance = 1e-10)
  row = chk$table[check == "dependence"]
  expect_identical(row$role, "unresolved_threat")
  expect_identical(row$status, "open")
  expect_match(row$observation, sprintf("a: R\\^2 = %s on the other 3 predictors \\(b alone: %s\\)", .csdg_r(r2),
    .csdg_r(stats::cor(dat$a, dat$b)^2)))
  res = csdg_assess(chk)
  expect_identical(res$assessment, "unresolved")
  expect_identical(res$decisive$check, "dependence")
  expect_match(res$report, "Extrapolation screen \\(G2\\) is open")
  expect_match(paste(format(chk), collapse = "\n"), "G2    extrapolation screen  open", fixed = TRUE)
  expect_match(paste(res$hints, collapse = " "), "conditional = list\\(a = \"b\", b = \"a\"\\)")
  expect_pass_through(chk)
  qualified = check_fixture(claim_relies_mainly(imp, k = 2, marginal_only = TRUE), imp, judgments = g0b_judged())
  expect_identical(qualified$table[check == "dependence", role], "context")
  expect_identical(csdg_assess(qualified)$assessment, "met")
  clear = check_fixture(claim_relies_mainly(imp, k = 2), imp, max_r2 = 0.999)
  expect_identical(clear$table[check == "dependence", role], "context")
  expect_match(clear$table[check == "dependence", observation], "no named predictor reaches \\.999")
  expect_identical(clear$criteria$sources$max_r2, "set by the analyst")
})

test_that("the extrapolation screen detects joint dependence that no pairwise correlation shows", {
  set.seed(7)
  n = 400L
  dat = data.frame(b = stats::rnorm(n), c = stats::rnorm(n), d = stats::rnorm(n))
  dat$a = (dat$b + dat$c) / sqrt(2) + stats::rnorm(n, sd = 0.3)
  dat$y = dat$a + stats::rnorm(n)
  imp = make_importance_fixture()
  imp$fits$task = mlr3::as_task_regr(dat[, c("a", "b", "c", "d", "y")], target = "y")
  expect_lt(max(abs(stats::cor(dat)["a", c("b", "c", "d")])), 0.7)
  chk = check_fixture(claim_relies_mainly(imp, k = 2), imp)
  expect_gt(chk$details$dependence[predictor == "a", r2], 0.85)
  expect_true(chk$details$dependence[predictor == "a", flagged])
  expect_identical(chk$table[check == "dependence", role], "unresolved_threat")
})

test_that("the extrapolation screen encodes factors, honors declared groups, and skips covered predictors", {
  set.seed(8)
  n = 300L
  g = factor(sample(c("x", "y", "z"), n, TRUE))
  dat = data.frame(a = as.numeric(g == "x") + stats::rnorm(n, sd = 0.1), b = g, c = stats::rnorm(n),
    d = stats::rnorm(n))
  dat$y = dat$a + stats::rnorm(n)
  imp = make_importance_fixture()
  imp$fits$task = mlr3::as_task_regr(dat, target = "y")
  chk = check_fixture(claim_relies_mainly(imp, k = 2), imp)
  screen = chk$details$dependence
  expect_gt(screen[predictor == "a", r2], 0.9)
  expect_identical(screen[predictor == "a", partner], "b")
  expect_true(screen[predictor == "b", factor])
  expect_gt(screen[predictor == "b", r2], 0.9)
  declared = make_importance_fixture()
  declared$fits$task = mlr3::as_task_regr(data.frame(a = stats::rnorm(n), b = stats::rnorm(n), c = stats::rnorm(n),
    d = stats::rnorm(n), y = stats::rnorm(n)), target = "y")
  chk = check_fixture(claim_relies_mainly(declared, k = 2), declared, dependent_groups = list(scale = c("a", "c")))
  expect_true(chk$details$dependence[predictor == "a", flagged])
  expect_false(chk$details$dependence[predictor == "b", flagged])
  expect_match(chk$table[check == "dependence", observation], "group of dependent predictors scale")
  expect_error(check_fixture(claim_relies_mainly(declared, k = 2), declared, dependent_groups = list(s = "a")),
    "at least two")
  expect_error(check_fixture(claim_relies_mainly(declared, k = 2), declared, dependent_groups = list(s = c("a", "q"))),
    "Unknown predictors")
  covered = make_importance_fixture(conditional = list(a = list(centers = rep(0.3, 4L)),
    b = list(centers = rep(0.2, 4L))))
  covered$fits$task = imp$fits$task
  chk = check_fixture(claim_relies_mainly(covered, k = 2), covered)
  expect_false(any(chk$details$dependence$flagged))
  expect_identical(chk$table[check == "dependence", role], "context")
  expect_match(chk$table[check == "dependence", observation], "conditional PFI covers a and b")
})

test_that("grouped PFI covers a named predictor only if its group contains the predictors on which it depends", {
  set.seed(9)
  n = 400L
  dat = data.frame(b = stats::rnorm(n), c = stats::rnorm(n), d = stats::rnorm(n))
  dat$a = 0.4 * dat$b + 0.9 * dat$c + stats::rnorm(n, sd = 0.2)
  dat$y = dat$a + stats::rnorm(n)
  task = mlr3::as_task_regr(dat[, c("a", "b", "c", "d", "y")], target = "y")
  incomplete = make_importance_fixture(groups = list(ab = list(members = c("a", "b"), centers = rep(0.45, 4L))))
  incomplete$fits$task = task
  chk = check_fixture(claim_relies_mainly(incomplete, k = 2), incomplete, judgments = g0b_judged())
  screen = chk$details$dependence
  r2_out = summary(stats::lm(a ~ c + d, data = dat))$r.squared
  expect_equal(screen[predictor == "a", r2_outside], r2_out, tolerance = 1e-10)
  expect_gt(r2_out, 0.5)
  expect_identical(screen[predictor == "a", partner_outside], "c")
  expect_identical(screen$group, c("ab", "ab"))
  expect_identical(screen$covered, c(FALSE, TRUE))
  expect_identical(screen$flagged, c(TRUE, FALSE))
  row = chk$table[check == "dependence"]
  expect_identical(row$role, "unresolved_threat")
  expect_match(row$observation, sprintf("and %s on the 2 predictors outside its group ab \\(c alone: %s\\)",
    .csdg_r(r2_out), .csdg_r(screen[predictor == "a", partner_outside_r2])))
  expect_match(row$observation, "no group of grouped PFI contains it together with the predictors on which it depends")
  expect_match(chk$table[check == "procedure", observation], "Grouped PFI of ab \\(a, b\\) 0.450 measures reliance")
  res = csdg_assess(chk)
  expect_identical(res$assessment, "unresolved")
  expect_match(res$hints, "conditional = list\\(a = \"c\", c = \"a\"\\)\\)\\), add the predictors on which a depends")
  expect_pass_through(chk)
  qualified = check_fixture(claim_relies_mainly(incomplete, k = 2, marginal_only = TRUE), incomplete)
  expect_identical(qualified$table[check == "dependence", role], "context")
  complete = make_importance_fixture(groups = list(abc = list(members = c("a", "b", "c"), centers = rep(0.5, 4L))))
  complete$fits$task = task
  chk = check_fixture(claim_relies_mainly(complete, k = 2), complete, judgments = g0b_judged())
  expect_true(all(chk$details$dependence$covered))
  expect_identical(chk$table[check == "dependence", role], "context")
  expect_match(chk$table[check == "dependence", observation],
    "grouped PFI of abc covers a and b \\(R\\^2 = \\.00 and \\.00 on the predictor outside the group\\)")
  expect_identical(csdg_assess(chk)$assessment, "met")
  declared = make_importance_fixture(groups = list(ab = list(members = c("a", "b"), centers = rep(0.45, 4L))))
  declared$fits$task = mlr3::as_task_regr(data.frame(a = stats::rnorm(n), b = stats::rnorm(n), c = stats::rnorm(n),
    d = stats::rnorm(n), y = stats::rnorm(n)), target = "y")
  chk = check_fixture(claim_relies_mainly(declared, k = 2), declared, dependent_groups = list(scale = c("a", "c")))
  expect_identical(chk$details$dependence$flagged, c(TRUE, FALSE))
  expect_match(chk$table[check == "dependence", observation], "declared by the researcher \\(c outside its group ab\\)")
  chk = check_fixture(claim_relies_mainly(declared, k = 2), declared, dependent_groups = list(scale = c("a", "b")))
  expect_false(any(chk$details$dependence$flagged))
})

test_that("a negligible difference stays open and suggests the equivalence claim", {
  # a - b has the fold values 0.0002, -0.0002, 0.0004, 0: with the standard error doubled, the interval
  # [-0.0012, 0.0014] lies within the smallest relevant difference 0.0040 of zero.
  centers = fixture_centers()
  centers[, "b"] = c(0.2998, 0.3002, 0.2996, 0.3000)
  imp = make_importance_fixture(centers = list(m1 = centers), spread = list(m1 = fixture_spread(0.0001)))
  chk = check_fixture(claim_order(imp, "a", "b"), imp, judgments = g0b_judged())
  m = chk$details$content$m1$margins
  values = centers[, "a"] - centers[, "b"]
  expect_equal(c(m$lower, m$upper), mean(values) + c(-1, 1) * stats::qt(0.975, 3) * 2 *
    sqrt(7 / 12 * stats::var(values)))
  expect_true(m$lower > -0.004 && m$upper < 0.004)
  expect_identical(m$status, "open")
  expect_identical(m$reason, "negligible")
  row = chk$table[check == "content"]
  expect_identical(row$status, "open")
  expect_match(row$observation, paste("Negligible difference: the interval of the difference, [-0.0012, 0.0014], lies",
    "within the smallest relevant difference of zero (0.0040), so it neither supports nor contradicts the claim."),
    fixed = TRUE)
  expect_match(row$observation, paste("The claim can be revised to the equivalence claim \"Learner m1 relies about",
    "equally on a and b; the difference of their PFI lies within the smallest relevant difference\", a new claim",
    "whose criterion is that the interval lies within 0.0040 of zero."), fixed = TRUE)
  expect_match(row$summary, "negligible difference (interval within 0.0040 of zero)", fixed = TRUE)
  res = csdg_assess(chk)
  expect_identical(res$assessment, "unresolved")
  expect_true("content" %in% res$decisive$check)
  expect_match(res$hints, paste("the difference is negligible, so \"Learner m1 relies about equally on a and b;",
    "the difference of their PFI lies within the smallest relevant difference\" is a new claim"), fixed = TRUE)
  expect_pass_through(chk)
  # Without the interval rule, no difference is negligible; here the difference is within Monte Carlo error.
  reported = check_fixture(claim_order(imp, "a", "b"), imp, judgments = g0b_judged(), interval_rule = "report_only")
  expect_identical(reported$details$content$m1$margins$reason, "within_mc")
  # With a smallest relevant difference of 0, nothing is negligible.
  zero = check_fixture(claim_order(imp, "a", "b"), imp, judgments = g0b_judged(), min_difference = 0)
  expect_false(identical(zero$details$content$m1$margins$reason, "negligible"))
})

test_that("a negligible margin of a ranking claim names the comparison and keeps the factor", {
  centers = fixture_centers()
  centers[, "c"] = c(0.2002, 0.1798, 0.2196, 0.2001)
  imp = make_importance_fixture(centers = list(m1 = centers), spread = list(m1 = fixture_spread(0.0001)))
  chk = suppressWarnings(check_fixture(claim_top_k(imp, k = 2, predictors = c("a", "b")), imp,
    judgments = g0b_judged()))
  comparisons = chk$details$content$m1$comparisons
  expect_identical(comparisons[predictor == "b" & versus == "c", reason], "negligible")
  row = chk$table[check == "content"]
  expect_identical(row$status, "open")
  expect_match(row$observation, "Negligible difference: the interval of the margin of b over c, [-0.0013, 0.0014]",
    fixed = TRUE)
  expect_match(row$observation, "\"Learner m1 relies about equally on b and c; the difference of their PFI", fixed = TRUE)
  expect_match(row$summary, "the margin of b over c is a negligible difference (interval [-0.0013, 0.0014], within",
    fixed = TRUE)
  m = fixture_centers()
  m[, "b"] = c(0.0999, 0.1001, 0.0998, 0.1002)
  m[, "c"] = 0.05
  imp = make_importance_fixture(centers = list(m1 = m), spread = list(m1 = fixture_spread(0.0001)))
  chk = suppressWarnings(check_fixture(claim_relies_mainly(imp, k = 2, factor = 2), imp, judgments = g0b_judged()))
  expect_identical(chk$details$content$m1$margins[predictor == "b", reason], "negligible")
  expect_match(chk$table[check == "content", observation],
    "\"For learner m1, b has about 2 times the PFI of c; the margin lies within the smallest relevant difference\"",
    fixed = TRUE)
})

test_that("the Monte Carlo rule is a default of csdg_check()", {
  imp = make_importance_fixture()
  claim = claim_relies_mainly(imp, k = 2, factor = 2)
  # With the rule switched off, the ratios are reported.
  off = csdg_check(claim, imp, judgments = g0b_judged(), mc_precision = NULL)
  comparisons = off$details$content$m1$comparisons
  expect_true(all(c("se", "se_factor", "mc_se", "mc_ratio") %in% names(comparisons)))
  bc = comparisons[predictor == "b" & versus == "c"]
  expect_equal(bc$mc_ratio, bc$mc_se / (2 * bc$se))
  expect_gt(bc$mc_ratio, 0.1)
  expect_null(off$criteria$mc_precision)
  expect_identical(off$table[check == "content", status], "supported")
  expect_match(gsub("\\s+", " ", format(off)[[2L]]),
    "at least 4 of 4 folds; differences beyond Monte Carlo error; corrected", fixed = TRUE)
  # By default, with three permutations per fold, the Monte Carlo standard error exceeds one tenth of the doubled
  # standard error, so every comparison is open until PFI with 500 permutations per fold is computed.
  strict = csdg_check(claim, imp, judgments = g0b_judged())
  expect_identical(strict$criteria$mc_precision, 0.1)
  expect_identical(strict$criteria$mc_repetitions, 500L)
  expect_identical(strict$criteria$sources$mc_precision, "article recommendation")
  comparisons = strict$details$content$m1$comparisons
  expect_true(all(comparisons$status == "open"))
  expect_true(all(comparisons$reason == "mc_precision"))
  row = strict$table[check == "content"]
  expect_identical(row$status, "open")
  expect_match(row$observation, paste("The margin of b over c is open under the Monte Carlo rule: its Monte",
    "Carlo standard error 0.0065 exceeds 0.1 times its doubled standard error, 0.025; it stays open until PFI with",
    "500 permutations per fold is computed."), fixed = TRUE)
  expect_match(row$observation, "Monte Carlo standard error 0.0065", fixed = TRUE)
  expect_match(row$criterion, paste("With fewer than 500 permutations per fold, the Monte Carlo standard error of",
    "each comparison is at most 0.1 times its standard error after the factor 2 (Monte Carlo rule)."), fixed = TRUE)
  expect_match(gsub("\\s+", " ", format(strict)[[2L]]), "differences beyond Monte Carlo error; Monte Carlo rule;",
    fixed = TRUE)
  expect_false(any(grepl("precision rule", c(format(strict, details = TRUE), strict$table$observation,
    strict$table$criterion))))
  expect_match(strict$records[[which(strict$table$check == "content")]]$criterion_source,
    "Monte Carlo rule 0.1 up to 500 permutations per fold: article recommendation", fixed = TRUE)
  res = csdg_assess(strict)
  expect_identical(res$assessment, "unresolved")
  expect_match(res$report, "compute PFI with 500 permutations per fold", fixed = TRUE)
  expect_pass_through(strict)
  # The test on new data reuses the rule.
  conf = csdg_confirm(strict, make_importance_fixture(data_hash = "new_data"))
  expect_identical(conf$check$criteria$mc_precision, 0.1)
  expect_identical(conf$assessment, "unresolved")
  expect_null(csdg_confirm(off, make_importance_fixture(data_hash = "new_data"))$check$criteria$mc_precision)
  # With at least `mc_repetitions` permutations per fold, the rule is fulfilled.
  fulfilled = csdg_check(claim, imp, judgments = g0b_judged(), mc_repetitions = 3L)
  expect_identical(fulfilled$table[check == "content", status], "supported")
  expect_identical(fulfilled$criteria$sources$mc_precision, "set by the analyst")
  # A precise comparison is decided as before: tiny permutation noise.
  precise = make_importance_fixture(centers = list(m1 = fixture_centers()), spread = list(m1 = fixture_spread(1e-6)))
  m = csdg_check(claim_relies_mainly(precise, k = 2, factor = 2), precise,
    judgments = g0b_judged())$details$content$m1$comparisons
  expect_identical(m[predictor == "b" & versus == "c", status], "supported")
  expect_lt(m[predictor == "b" & versus == "c", mc_ratio], 0.1)
  expect_error(csdg_check(claim, imp, mc_precision = 0), "mc_precision")
})

test_that("repeated cross-validation: the check averages all fits and uses K - 1 degrees of freedom", {
  skip_if_not_installed("rpart")
  set.seed(3)
  n = 240L
  dat = data.frame(a = stats::rnorm(n), b = stats::rnorm(n), c = stats::rnorm(n))
  dat$y = 2 * dat$a + dat$b + stats::rnorm(n)
  task = mlr3::as_task_regr(dat, target = "y", id = "repeated")
  fits = csdg_fit(task, list(tree = mlr3::lrn("regr.rpart")),
    resampling = mlr3::rsmp("repeated_cv", folds = 3L, repeats = 2L), seed = 1L)
  expect_identical(fits$K, 6L)
  expect_identical(.csdg_resampling_shape(fits), list(repetitions = 2L, folds = 3L))
  imp = csdg_importance(fits, repetitions = 3L, seed = 2L)
  chk = check_fixture(claim_order(imp, "a", "b"), imp, judgments = g0b_judged())
  P = chk$details$fold_pfi$tree
  values = P[, "a"] - P[, "b"]
  ratio = mean(fits$n_test) / mean(fits$n_train)
  # The default variance keeps the factor 1/K of the 3 folds of one repetition, with K - 1 = 2 degrees of freedom and
  # the standard error doubled.
  expect_identical(chk$criteria$cv_variance, "k")
  m = chk$details$content$tree$margins
  expect_equal(m$se, sqrt((1 / 3 + ratio) * stats::var(values)))
  expect_equal(m$lower, mean(values) - stats::qt(0.975, 2) * 2 * sqrt((1 / 3 + ratio) * stats::var(values)))
  # Both variances of the learner average (see ?csdg_learner_pfi_interval): the 3 folds of one repetition ("k") or all
  # 6 fits ("bouckaert_frank"), each with K - 1 = 2 degrees of freedom.
  for (variance in c("k", "bouckaert_frank")) {
    checked = testthat::with_mocked_bindings(check_fixture(claim_order(imp, "a", "b"), imp, judgments = g0b_judged()),
      .csdg_repeated_cv_variance = function() variance)
    expect_identical(checked$criteria$cv_variance, variance)
    m = checked$details$content$tree$margins
    credited = if (identical(variance, "bouckaert_frank")) 6 else 3
    se = sqrt((1 / credited + ratio) * stats::var(values))
    expect_equal(m$estimate, mean(values))
    expect_equal(m$se, se)
    expect_equal(m$lower, mean(values) - stats::qt(0.975, 2) * 2 * se)
    # The test on new data reuses the variance of the check.
    renamed = imp
    renamed$fits$data_hash = "new_data"
    renamed$fits$row_hashes = paste0("new_", seq_along(imp$fits$row_hashes))
    expect_identical(suppressWarnings(csdg_confirm(checked, renamed))$check$criteria$cv_variance, variance)
  }
  expect_identical(chk$criteria$need, 6L)
  expect_identical(nrow(chk$details$stability$tree$folds), 6L)
  expect_match(chk$table[check == "content", criterion],
    "Average over 6 folds (2 repetitions of 3-fold cross-validation)", fixed = TRUE)
  single = csdg_fit(task, list(tree = mlr3::lrn("regr.rpart")), folds = 3L, seed = 1L)
  expect_identical(.csdg_resampling_shape(single), list(repetitions = 1L, folds = 3L))
})

test_that("confirmation carries the specified interval criteria to the new data", {
  imp = make_importance_fixture()
  chk = csdg_check(claim_relies_mainly(imp), imp, judgments = g0b_judged())
  new_imp = make_importance_fixture(data_hash = "new_data")
  conf = csdg_confirm(chk, new_imp)
  expect_identical(conf$check$criteria$se_factor, 2)
  expect_identical(conf$check$criteria$se_factor_dependent, 3)
  expect_identical(conf$check$criteria$se_factor_r2, 0.16)
  expect_identical(conf$check$criteria$mc_precision, 0.1)
  expect_identical(conf$check$criteria$sources$se_factor, "article recommendation")
  expect_identical(conf$check$criteria$sources$se_factor_dependent, "article recommendation")
  wide = check_fixture(claim_relies_mainly(imp), imp, judgments = g0b_judged(), se_factor = 3)
  expect_identical(csdg_confirm(wide, new_imp)$check$criteria$se_factor, 3)
})

test_that("print, details, summary, and plot of a check", {
  imp = make_importance_fixture(labels = c(m1 = "XGBoost"))
  chk = check_fixture(claim_relies_mainly(imp, k = 2), imp)
  out = format(chk)
  expect_true(any(grepl("^gate  check", out)))
  expect_true(any(grepl("^G0a   specification", out)))
  expect_true(any(grepl("^G0b   measurement         open", out)))
  expect_true(any(grepl("^G2    minimum importance", out)))
  expect_false(any(grepl("Next:", out)))
  expect_true(any(grepl("Criterion:", format(chk, details = TRUE))))
  expect_named(summary(chk), c("gate", "check", "learner", "role", "status"))
  expect_s3_class(plot(chk), "ggplot")
})

test_that("a comparison between dependent predictors is open, with the scope of dependence_scope", {
  set.seed(11)
  n = 200L
  z = stats::rnorm(n)
  dependent = data.frame(a = z, b = z + stats::rnorm(n, sd = 0.3), c = stats::rnorm(n), d = stats::rnorm(n))
  dependent$y = dependent$a + stats::rnorm(n)
  independent = data.frame(a = stats::rnorm(n), b = stats::rnorm(n), c = stats::rnorm(n), d = stats::rnorm(n))
  independent$y = independent$a + stats::rnorm(n)
  imp = make_importance_fixture()
  imp$fits$task = mlr3::as_task_regr(dependent, target = "y")
  r2 = max(summary(stats::lm(a ~ b, data = dependent))$r.squared, summary(stats::lm(b ~ a, data = dependent))$r.squared)
  expect_gt(r2, 0.5)
  # Worded for marginal permutation, so that the dependence screen of the procedure is context.
  claim = claim_order(imp, "a", "b", marginal_only = TRUE)
  # An order claim between an exchangeable pair: a has 1.5 times the PFI of b, so neither has twice the PFI of the
  # other, and the comparison is open with the scopes "no_ratio" (default) and "order", which decide it by the ratio
  # criterion, and with "all", which leaves it open whatever its interval shows; it is decided with "none".
  for (scope in c("no_ratio", "order", "all")) {
    chk = if (identical(scope, "no_ratio")) {
      check_fixture(claim, imp, judgments = g0b_judged())
    } else {
      check_fixture(claim, imp, judgments = g0b_judged(), dependence_scope = scope)
    }
    m = chk$details$content$m1$margins
    expect_identical(m$status, "open")
    expect_identical(m$reason, "dependent_pair")
    expect_identical(m$tie_rule, "open")
    expect_equal(m$pair_r2, r2, tolerance = 1e-10)
    row = chk$table[check == "content"]
    expect_identical(row$status, "open")
    res = csdg_assess(chk)
    expect_identical(res$assessment, "unresolved")
    if (identical(scope, "all")) {
      expect_true(is.na(m$ratio_status))
      expect_match(row$observation, paste0("The difference is open under the tie rule: a and b predict each other ",
        "with R^2 = ", .csdg_r(r2), ", at least .16, and under the default for a sparse learner (dependence_scope = ",
        "\"all\"), which can keep one of two correlated predictors and drop the other, every comparison between them ",
        "is open whatever its interval shows, so new data do not settle it."), fixed = TRUE)
      expect_match(row$criterion, paste("The comparison is open if its two predictors predict each other with R^2 of",
        "at least .16 (tie rule)."), fixed = TRUE)
      expect_match(res$hints, paste("the comparison of a and b is open under the tie rule: it is open whatever its",
        "interval shows, also with new data; a claim about the pair, with grouped PFI"), fixed = TRUE)
      expect_match(res$report, "a comparison open under the tie rule stays open with any new data", fixed = TRUE)
    } else {
      expect_identical(m$ratio_status, "open")
      expect_false(identical(m$mirror_status, "supported"))
      expect_match(row$observation, paste0("The difference is open under the tie rule: a and b predict each other ",
        "with R^2 = ", .csdg_r(r2), ", at least .16, so their order is decided only by a twofold margin (the ratio ",
        "criterion, with the standard error tripled), and neither ratio comparison is supported here (a minus 2 x b ",
        .csdg_ci(m$ratio_estimate, m$ratio_lower, m$ratio_upper), "; b minus 2 x a ",
        .csdg_ci(m$mirror_estimate, m$mirror_lower, m$mirror_upper), "). New data settle the comparison only if one ",
        "of the two has at least twice the other's PFI. A claim about the pair (grouped PFI) or about a fitted model ",
        "does not need that margin."), fixed = TRUE)
      expect_match(row$criterion, paste("The comparison is decided by the ratio criterion if its two predictors",
        "predict each other with R^2 of at least .16 (tie rule). Compare each predictor's PFI with twice the other's",
        "as in a relies-mainly comparison, with the standard error tripled. Exactly one contrast must pass, and the",
        "predictor it favors must have positive mean PFI exceeding the other's."), fixed = TRUE)
      expect_match(res$hints, paste("the comparison of a and b is open under the tie rule: their order is decided",
        "only by a twofold margin (ratio criterion, standard error tripled), so new data settle it only if one has at",
        "least twice the other's PFI; a claim about the pair, with grouped PFI"), fixed = TRUE)
      expect_match(res$report, paste("new data settle a comparison open under the tie rule only if one of its two",
        "predictors has at least twice the other's importance"), fixed = TRUE)
    }
    # New data are not advised unconditionally for a comparison open under the tie rule.
    expect_false(grepl("for example new data", res$report, fixed = TRUE))
    expect_false(grepl("rather than|instead of", paste(row$observation, row$criterion, res$report, res$hints)))
    expect_match(chk$records[[which(chk$table$check == "content")]]$criterion_source,
      sprintf("tie rule (R^2 .16, scope %s): %s", scope, switch(scope, no_ratio = "article recommendation",
        order = "set by the analyst", all = "set by the analyst (the article recommendation for a sparse learner)")),
      fixed = TRUE)
    expect_identical(chk$criteria$dependence_scope, scope)
    expect_pass_through(chk)
  }
  # With the scope "none", the pairwise R^2 still sets the factor of the interval: with the standard error tripled,
  # the lower bound of a - b no longer clears the smallest relevant difference; with the factor 2 for every interval
  # (se_factor_dependent = 2), the comparison is supported.
  none = check_fixture(claim, imp, judgments = g0b_judged(), dependence_scope = "none")
  expect_identical(none$details$content$m1$margins$status, "open")
  expect_identical(none$details$content$m1$margins$reason, "interval")
  expect_equal(none$details$content$m1$margins$pair_r2, r2, tolerance = 1e-10)
  expect_identical(none$details$content$m1$margins$se_factor, 3)
  none = check_fixture(claim, imp, judgments = g0b_judged(), dependence_scope = "none", se_factor_dependent = 2)
  expect_identical(none$details$content$m1$margins$status, "supported")
  expect_identical(csdg_assess(none)$assessment, "met")
  # A higher threshold, or independent predictors, leave the comparison to the interval (the tests below use the
  # factor 2 for every interval, so that only the rule for dependent predictors differs).
  strict = check_fixture(claim, imp, judgments = g0b_judged(), dependence_scope = "order", dependence_r2 = 0.99,
    se_factor_dependent = 2)
  expect_identical(strict$details$content$m1$margins$status, "supported")
  expect_identical(strict$criteria$sources$dependence_scope, "set by the analyst")
  free = make_importance_fixture()
  free$fits$task = mlr3::as_task_regr(independent, target = "y")
  free_chk = check_fixture(claim_order(free, "a", "b", marginal_only = TRUE), free, judgments = g0b_judged(),
    dependence_scope = "all")
  expect_identical(free_chk$details$content$m1$margins$status, "supported")
  expect_lt(free_chk$details$content$m1$margins$pair_r2, 0.5)
  # A reversal by the interval of the comparison is open as well: the tie rule bears on that interval, so evidence on
  # which it bears cannot contradict the property (the precedence of the article); only the mirrored ratio comparison
  # could, and b does not have twice the PFI of a. Without the tie rule, the reversal is contradicted.
  for (scope in c("no_ratio", "order")) {
    reversed = suppressWarnings(check_fixture(claim_order(imp, "b", "a", marginal_only = TRUE), imp,
      judgments = g0b_judged(), dependence_scope = scope, se_factor_dependent = 2))
    m = reversed$details$content$m1$margins
    expect_lt(m$upper, -reversed$criteria$min_difference[["m1"]])
    expect_identical(m$status, "open")
    expect_identical(m$reason, "dependent_pair")
    expect_identical(m$mirror_status, "open")
    expect_identical(reversed$table[check == "content", status], "open")
    expect_identical(csdg_assess(reversed)$assessment, "unresolved")
  }
  reversed_none = suppressWarnings(check_fixture(claim_order(imp, "b", "a", marginal_only = TRUE), imp,
    judgments = g0b_judged(), dependence_scope = "none", se_factor_dependent = 2))
  expect_identical(reversed_none$details$content$m1$margins$status, "contradicted")
  expect_identical(csdg_assess(reversed_none)$assessment, "not_met")
  # A top-1 claim has no ratio margin: its comparison with the dependent b is open with the scopes "no_ratio"
  # (default) and "all", and decided by its interval with the scope "order".
  top = claim_top_k(imp, k = 1, marginal_only = TRUE)
  expect_identical(top$predictors, "a")
  ordered = check_fixture(top, imp, judgments = g0b_judged(), dependence_scope = "order", se_factor_dependent = 2)
  expect_true(all(ordered$details$content$m1$comparisons$status == "supported"))
  expect_false(grepl("tie rule", ordered$table[check == "content", criterion], fixed = TRUE))
  for (scope in c("no_ratio", "all")) {
    everything = check_fixture(top, imp, judgments = g0b_judged(), dependence_scope = scope, se_factor_dependent = 2)
    comparisons = everything$details$content$m1$comparisons
    expect_identical(comparisons[versus == "b", reason], "dependent_pair")
    expect_identical(comparisons[versus != "b", status], c("supported", "supported"))
    expect_identical(comparisons[versus != "b", tie_rule], c("", ""))
    expect_identical(everything$table[check == "content", status], "open")
    expect_match(everything$table[check == "content", criterion], if (identical(scope, "all")) {
      "A comparison is open if its two predictors predict"
    } else {
      "A comparison is decided by the ratio criterion if its two predictors predict"
    }, fixed = TRUE)
  }
  # The test on new data reuses the scope.
  renamed = imp
  renamed$fits$data_hash = "new_data"
  expect_identical(csdg_confirm(everything, renamed)$check$criteria$dependence_scope, "all")
  # Without task data, the rule has nothing to compute.
  expect_identical(check_fixture(claim_order(make_importance_fixture(), "a", "b"), make_importance_fixture(),
    dependence_scope = "all")$details$content$m1$margins$status, "supported")
  expect_identical(.csdg_default_dependence_scope(), "no_ratio")
  expect_error(check_fixture(claim, imp, dependence_scope = "pairs"), "dependence_scope|arg")
})

test_that("a shortfall of the share of folds leaves stability open, never contradicted", {
  # Every fold reverses the order a > b beyond Monte Carlo error and by more than the smallest relevant difference.
  centers = fixture_centers()
  centers[, "a"] = c(0.22, 0.10, 0.12, 0.11)
  centers[, "b"] = c(0.20, 0.30, 0.31, 0.29)
  imp = make_importance_fixture(centers = list(m1 = centers), spread = list(m1 = fixture_spread(0.001)))
  claim = suppressWarnings(claim_order(imp, "a", "b"))
  chk = check_fixture(claim, imp, judgments = g0b_judged())
  st = chk$details$stability$m1
  expect_identical(st$folds$class, c("holds", "fails", "fails", "fails"))
  expect_identical(st$n_fails, 3L)
  expect_identical(st$status, "open")
  row = chk$table[check == "stability"]
  expect_identical(row$status, "open")
  expect_match(row$criterion, paste("Fewer folds leave the property open, because the fold results also carry the",
    "sampling error of the held-out folds."), fixed = TRUE)
  expect_match(row$observation, paste("With fewer than 4 of 4 folds, stability is open: the fold results also carry",
    "the sampling error of the held-out folds, so the shortfall does not contradict the claim."), fixed = TRUE)
  expect_match(row$summary, "a exceeds b in 1 of 4 folds, fewer than the 4 required; 3 fail beyond Monte Carlo error",
    fixed = TRUE)
  expect_identical(chk$records[[which(chk$table$check == "stability")]]$status, "open")
  # The interval leaves the content of the claim unresolved.
  expect_identical(chk$table[check == "content", status], "open")
  res = csdg_assess(chk)
  expect_identical(res$assessment, "unresolved")
  expect_identical(res$decisive$check, c("content", "stability"))
  expect_match(res$report, "also, stability \\(G5\\) is open: a exceeds b in 1 of 4 folds")
  # With the interval only reported, the content is contradicted, and stability is still only open.
  reported = check_fixture(claim, imp, judgments = g0b_judged(), interval_rule = "report_only")
  expect_identical(reported$table[check == "stability", status], "open")
  res = csdg_assess(reported)
  expect_identical(res$assessment, "not_met")
  expect_identical(res$decisive$check, "content")
  expect_match(res$report, "Also open: stability \\(G5\\)")
  # With enough holding folds, stability is supported.
  expect_identical(check_fixture(claim, imp, stability = 0.25)$table[check == "stability", status], "supported")
})

test_that("stability is supported or open for every claim type and fold pattern", {
  set.seed(11)
  statuses = character()
  for (i in seq_len(40L)) {
    centers = fixture_centers()
    centers[] = abs(centers + matrix(stats::rnorm(16L, sd = 0.08), 4L))
    imp = make_importance_fixture(centers = list(m1 = centers),
      spread = list(m1 = fixture_spread(sample(c(0.0001, 0.001, 0.01), 1L))))
    avg = colMeans(centers)
    ranking = names(avg)[order(-avg)]
    claims = suppressWarnings(list(claim_order(imp, ranking[[1L]], ranking[[2L]]),
      claim_order(imp, ranking[[2L]], ranking[[1L]]), claim_relies_mainly(imp, k = 1), claim_top_k(imp, k = 2)))
    for (claim in claims) {
      for (stability in c(0.75, 1)) {
        chk = suppressWarnings(check_fixture(claim, imp, stability = stability))
        statuses = c(statuses, chk$details$stability$m1$status)
        expect_identical(chk$details$stability$m1$status,
          if (chk$details$stability$m1$n_holds >= chk$criteria$need) "supported" else "open")
      }
    }
  }
  expect_true(all(statuses %in% c("supported", "open")))
  expect_true(all(c("supported", "open") %in% statuses))
})

test_that("the interval rule triples the standard error of a comparison of two predictors with R^2 of at least .16", {
  imp = make_importance_fixture()
  imp$fits$task = factor_task()
  r2_ab = pair_r2_of(imp$fits$task, "a", "b")
  expect_gt(r2_ab, 0.16)
  expect_lt(r2_ab, 0.5)
  expect_lt(pair_r2_of(imp$fits$task, "a", "c"), 0.16)
  expect_lt(pair_r2_of(imp$fits$task, "a", "d"), 0.16)
  claim = claim_top_k(imp, k = 1)
  chk = check_fixture(claim, imp, judgments = g0b_judged())
  expect_identical(chk$criteria$se_factor, 2)
  expect_identical(chk$criteria$se_factor_dependent, 3)
  expect_identical(chk$criteria$se_factor_r2, 0.16)
  expect_identical(chk$criteria$sources$se_factor_dependent, "article recommendation")
  expect_null(chk$criteria$default_se_factor)
  comparisons = chk$details$content$m1$comparisons
  # Above the cutoff (a and b), the factor is 3; below it (a and c, a and d), 2.
  expect_identical(comparisons$versus, c("b", "c", "d"))
  expect_identical(comparisons$se_factor, c(3, 2, 2))
  expect_equal(comparisons$pair_r2[[1L]], r2_ab, tolerance = 1e-10)
  expect_true(all(comparisons$pair_r2[2:3] < 0.16))
  ab = comparisons[versus == "b"]
  expect_equal(ab$lower, ab$estimate - stats::qt(0.975, 3) * 3 * ab$se)
  expect_equal(ab$upper, ab$estimate + stats::qt(0.975, 3) * 3 * ab$se)
  ac = comparisons[versus == "c"]
  expect_equal(ac$lower, ac$estimate - stats::qt(0.975, 3) * 2 * ac$se)
  # The Monte Carlo rule keeps one tenth of the doubled standard error, whatever the factor of the interval.
  expect_equal(comparisons$mc_ratio, comparisons$mc_se / (2 * comparisons$se))
  # The tie rule (default scope "no_ratio") leaves the top-1 comparison of a and b open; the factor 3 still sets its
  # interval, and a single predictor keeps the factor 2.
  expect_identical(comparisons$reason[comparisons$versus == "b"], "dependent_pair")
  expect_false(any(comparisons$reason[comparisons$versus != "b"] == "dependent_pair"))
  expect_identical(chk$details$minimum_importance$m1$table$se_factor, 2)
  # The margin against the largest other predictor of each fold (b in every fold) takes the factor of a and b.
  expect_identical(chk$details$content$m1$margins_per_fold_max$se_factor, 3)
  row = chk$table[check == "content"]
  expect_match(row$observation, paste("Corrected 95% intervals, with the standard errors doubled (tripled for 1",
    "comparison of predictors with R^2 of at least .16 on each other); weakest comparison: standard error tripled to"),
    fixed = TRUE)
  expect_match(row$observation, sprintf("(R^2 = %s of one predictor on the other)", .csdg_r(r2_ab)), fixed = TRUE)
  expect_match(row$criterion, "For two predictors that predict each other with R^2 of at least .16, the standard error",
    fixed = TRUE)
  expect_match(chk$records[[which(chk$table$check == "content")]]$criterion_source,
    "standard error factor 3 from R^2 .16 between two predictors: article recommendation", fixed = TRUE)
  line = sprintf("Standard error tripled (R^2 of at least .16): a versus b (R^2 = %s).", .csdg_r(r2_ab))
  out = format(chk)
  expect_identical(out[[3L]], line)
  expect_identical(sum(grepl("Standard error tripled", out, fixed = TRUE)), 1L)
  expect_match(paste(gsub("\\s+", " ", format(csdg_assess(chk))), collapse = " "), line, fixed = TRUE)
  expect_pass_through(chk)
  # A higher cutoff leaves the factor 2 for every comparison.
  high = check_fixture(claim, imp, judgments = g0b_judged(), se_factor_r2 = 0.3)
  expect_identical(high$details$content$m1$comparisons$se_factor, c(2, 2, 2))
  expect_identical(high$criteria$sources$se_factor_dependent, "set by the analyst")
  expect_false(any(grepl("Standard error tripled", format(high), fixed = TRUE)))
  # A factor for dependent predictors below se_factor does not narrow an interval.
  low = check_fixture(claim, imp, judgments = g0b_judged(), se_factor = 2.5, se_factor_dependent = 2)
  expect_identical(low$details$content$m1$comparisons$se_factor, c(2.5, 2.5, 2.5))
  expect_error(check_fixture(claim, imp, se_factor_dependent = 0.5), "se_factor_dependent")
  expect_error(check_fixture(claim, imp, se_factor_r2 = 1.5), "se_factor_r2")
})

test_that("se_factor_dependent = se_factor reproduces the intervals of a single factor", {
  task = factor_task()
  imp = make_importance_fixture()
  imp$fits$task = task
  # The same fixture without task data has no pairwise R^2, so every interval uses se_factor.
  no_task = make_importance_fixture()
  columns = c("predictor", "versus", "estimate", "lower", "upper", "se", "se_factor", "mc_ratio", "status",
    "reason")
  for (claim in list(claim_top_k(imp, k = 1), claim_relies_mainly(imp, k = 2), claim_order(imp, "a", "b",
    marginal_only = TRUE))) {
    for (mc_precision in list(NULL, 0.1)) {
      # The tie rule is switched off, so that only the factor differs (with the defaults, the order claim on a and b,
      # R^2 about .25, is open under the tie rule).
      same = csdg_check(claim, imp, se_factor_dependent = 2, mc_precision = mc_precision, dependence_scope = "none")
      reference = csdg_check(claim, no_task, mc_precision = mc_precision, dependence_scope = "none")
      expect_equal(same$details$content$m1$comparisons[, columns, with = FALSE],
        reference$details$content$m1$comparisons[, columns, with = FALSE])
      expect_identical(same$table[check == "content", status], reference$table[check == "content", status])
      expect_false(any(grepl("Standard error tripled", format(same), fixed = TRUE)))
      # With the default factor 3, only the comparison of a and b changes; its Monte Carlo ratio does not.
      tripled = csdg_check(claim, imp, mc_precision = mc_precision, dependence_scope = "none")
      new = tripled$details$content$m1$comparisons
      old = same$details$content$m1$comparisons
      changed = new$se_factor != old$se_factor
      expect_identical(paste(new$predictor[changed], new$versus[changed]),
        intersect(c("a b", "b a"), paste(new$predictor, new$versus)))
      expect_equal(new$mc_ratio, old$mc_ratio)
      expect_identical(new$mc_threshold, old$mc_threshold)
      expect_equal(new$lower[changed], new$estimate[changed] - stats::qt(0.975, 3) * 3 * new$se[changed])
    }
  }
  # Both rules switched off: the pairwise R^2 is not computed.
  off = csdg_check(claim_top_k(imp, k = 1), imp, se_factor_dependent = 2, dependence_scope = "none")
  expect_true(all(is.na(off$details$content$m1$comparisons$pair_r2)))
})

test_that("the tie rule leaves an order comparison with R^2 of at least .16 open without a twofold lead", {
  imp = make_importance_fixture()
  imp$fits$task = factor_task()
  r2_ab = pair_r2_of(imp$fits$task, "a", "b")
  expect_gt(r2_ab, 0.16)
  expect_lt(r2_ab, 0.5)
  claim = claim_order(imp, "a", "b", marginal_only = TRUE)
  # With the defaults (tie rule from R^2 .16, scope "order"), the order comparison of a and b is open whatever its
  # interval, also with the doubled one.
  chk = check_fixture(claim, imp, judgments = g0b_judged())
  m = chk$details$content$m1$margins
  expect_identical(chk$criteria$dependence_r2, 0.16)
  expect_identical(chk$criteria$sources$dependence_scope, "article recommendation")
  expect_identical(m$se_factor, 3)
  expect_identical(m$status, "open")
  expect_identical(m$reason, "dependent_pair")
  expect_match(chk$table[check == "content", criterion], "R^2 of at least .16 (tie rule)", fixed = TRUE)
  expect_identical(csdg_assess(chk)$assessment, "unresolved")
  doubled = check_fixture(claim, imp, judgments = g0b_judged(), se_factor_dependent = 2)
  expect_identical(doubled$details$content$m1$margins$reason, "dependent_pair")
  # With the cutoff .50, or without the tie rule, the interval decides: a - b has the fold values 0.10, 0.12, 0.08,
  # 0.10; with the doubled standard error its lower bound clears the smallest relevant difference, with the tripled
  # one it does not.
  for (args in list(list(dependence_r2 = 0.5), list(dependence_scope = "none"))) {
    tripled = do.call(check_fixture, c(list(claim, imp, judgments = g0b_judged()), args))
    m = tripled$details$content$m1$margins
    expect_identical(m$se_factor, 3)
    expect_identical(m$status, "open")
    expect_identical(m$reason, "interval")
    expect_equal(m$lower, 0.10 - stats::qt(0.975, 3) * 3 * sqrt((1 / 4 + 1 / 3) * 0.0008 / 3), tolerance = 1e-10)
    expect_match(tripled$table[check == "content", observation], paste("Corrected 95% interval, with the standard",
      "error tripled to"), fixed = TRUE)
    expect_identical(tripled$criteria$sources$dependence_scope, "set by the analyst")
    expect_identical(csdg_assess(tripled)$assessment, "unresolved")
    doubled = do.call(check_fixture, c(list(claim, imp, judgments = g0b_judged(), se_factor_dependent = 2), args))
    expect_identical(doubled$details$content$m1$margins$status, "supported")
    expect_identical(csdg_assess(doubled)$assessment, "met")
  }
  # Below the cutoff, the factor stays 2 and the tie rule does not apply.
  below = check_fixture(claim_order(imp, "a", "c", marginal_only = TRUE), imp, judgments = g0b_judged())
  expect_identical(below$details$content$m1$margins$se_factor, 2)
  expect_identical(below$details$content$m1$margins$status, "supported")
  expect_false(any(grepl("Standard error tripled", format(below), fixed = TRUE)))
  # A relies-mainly claim is exempt: its comparison of a with b (R^2 about .25) is decided with the tripled interval
  # and supported, as without the tie rule.
  centers = fixture_centers()
  centers[, "a"] = 0.60
  centers[, "b"] = c(0.20, 0.19, 0.21, 0.20)
  strong = make_importance_fixture(centers = list(m1 = centers))
  strong$fits$task = factor_task()
  mainly = claim_relies_mainly(strong, k = 1, factor = 2)
  expect_identical(mainly$predictors, "a")
  rm_chk = check_fixture(mainly, strong, judgments = g0b_judged())
  comparisons = rm_chk$details$content$m1$comparisons
  expect_identical(comparisons[versus == "b", se_factor], 3)
  expect_identical(comparisons[versus == "b", status], "supported")
  expect_identical(comparisons$status, rep("supported", 3L))
  expect_false(grepl("tie rule", rm_chk$table[check == "content", criterion], fixed = TRUE))
  expect_identical(csdg_assess(rm_chk)$assessment, "met")
  expect_equal(comparisons, check_fixture(mainly, strong, judgments = g0b_judged(),
    dependence_scope = "none")$details$content$m1$comparisons)
  # The default for a sparse learner (scope "all", R^2 .16): the same comparison is open under the tie rule, and the
  # criteria record the source.
  sparse = check_fixture(mainly, strong, judgments = g0b_judged(), dependence_scope = "all")
  comparisons = sparse$details$content$m1$comparisons
  expect_identical(comparisons[versus == "b", status], "open")
  expect_identical(comparisons[versus == "b", reason], "dependent_pair")
  expect_identical(comparisons[versus != "b", status], c("supported", "supported"))
  expect_identical(sparse$table[check == "content", status], "open")
  expect_match(sparse$table[check == "content", criterion], paste("A comparison is open if its two predictors",
    "predict each other with R^2 of at least .16 (tie rule)."), fixed = TRUE)
  expect_identical(sparse$criteria$sources$dependence_scope,
    "set by the analyst (the article recommendation for a sparse learner)")
  expect_match(sparse$records[[which(sparse$table$check == "content")]]$criterion_source,
    "tie rule (R^2 .16, scope all): set by the analyst (the article recommendation for a sparse learner)",
    fixed = TRUE)
  expect_false(grepl("ratio criterion", sparse$records[[which(sparse$table$check == "content")]]$criterion_source,
    fixed = TRUE))
  expect_match(gsub("\\s+", " ", format(sparse)[[2L]]), "^Criteria \\(partly set by the analyst\\)")
  expect_identical(csdg_assess(sparse)$assessment, "unresolved")
  # Under the sparse setting, a pair below .16 (a and c) is still decided by its interval.
  expect_identical(check_fixture(claim_order(strong, "a", "c", marginal_only = TRUE), strong,
    judgments = g0b_judged(), dependence_scope = "all")$details$content$m1$margins$status, "supported")
  # The factor rule does not depend on the scope of the tie rule.
  expect_identical(check_fixture(claim, imp, dependence_scope = "none")$details$content$m1$margins$se_factor, 3)
  # Without task data, no pairwise R^2 is computed.
  expect_identical(check_fixture(claim_order(make_importance_fixture(), "a", "b"),
    make_importance_fixture())$details$content$m1$margins$se_factor, 2)
})

test_that("the tie rule covers every comparison without a ratio margin: top-k, factor 1, and equivalence", {
  imp = make_importance_fixture()
  imp$fits$task = factor_task()
  r2_ab = pair_r2_of(imp$fits$task, "a", "b")
  # A relies-mainly claim with factor 1 has no ratio margin: its comparison of a with b is open under the default
  # scope, and decided by its tripled interval with the scope "order".
  plain = claim_relies_mainly(imp, k = 1, factor = 1, marginal_only = TRUE)
  chk = check_fixture(plain, imp, judgments = g0b_judged())
  comparisons = chk$details$content$m1$comparisons
  expect_identical(comparisons[versus == "b", reason], "dependent_pair")
  expect_identical(comparisons[versus == "b", se_factor], 3)
  expect_identical(comparisons[versus != "b", status], c("supported", "supported"))
  expect_match(chk$table[check == "content", criterion], paste("A comparison is decided by the ratio criterion if",
    "its two predictors predict each"), fixed = TRUE)
  expect_identical(check_fixture(plain, imp, judgments = g0b_judged(), dependence_scope = "order")$details$content$m1$
    comparisons[versus == "b", reason], "interval")
  # The equivalence revision: a and b differ by a negligible amount (the interval lies within the smallest relevant
  # difference, 0.004, of zero). With the default scope, the comparison is open under the tie rule, the observation
  # says that the equivalence claim is open as well, and no equivalence claim is suggested; with the scope "order",
  # the revision is suggested.
  centers = fixture_centers()
  centers[, "a"] = c(0.3003, 0.2999, 0.3002, 0.3000)
  centers[, "b"] = 0.30
  near = make_importance_fixture(centers = list(m1 = centers))
  near$fits$task = factor_task()
  top = claim_top_k(near, k = 1, marginal_only = TRUE)
  expect_identical(top$predictors, "a")
  tied = check_fixture(top, near, judgments = g0b_judged())
  ab = tied$details$content$m1$comparisons[versus == "b"]
  expect_identical(ab$reason, "dependent_pair")
  expect_true(ab$lower > -0.004 && ab$upper < 0.004)
  observation = gsub("\\s+", " ", tied$table[check == "content", observation])
  expect_match(observation, sprintf(paste("The margin of a over b is open under the tie rule: a and b predict each",
    "other with R^2 = %s, at least .16, so their order is decided only by a twofold margin"), .csdg_r(r2_ab)),
    fixed = TRUE)
  expect_match(observation, paste("Its interval lies within the smallest relevant difference of zero (0.0040), but an",
    "equivalence claim about the two predictors is open under the tie rule as well."), fixed = TRUE)
  res = csdg_assess(tied)
  expect_identical(res$assessment, "unresolved")
  expect_false(grepl("equivalence", paste(res$hints, collapse = " "), fixed = TRUE))
  expect_match(paste(res$hints, collapse = " "), "the comparison of a and b is open under the tie rule", fixed = TRUE)
  order_scope = check_fixture(top, near, judgments = g0b_judged(), dependence_scope = "order")
  expect_identical(order_scope$details$content$m1$comparisons[versus == "b", reason], "negligible")
  expect_match(paste(csdg_assess(order_scope)$hints, collapse = " "),
    "relies about equally on a and b", fixed = TRUE)
  # A pair below the cutoff keeps the equivalence revision under the default scope.
  free = make_importance_fixture(centers = list(m1 = centers))
  set.seed(5)
  independent = data.frame(a = stats::rnorm(400), b = stats::rnorm(400), c = stats::rnorm(400), d = stats::rnorm(400))
  independent$y = independent$a + stats::rnorm(400)
  free$fits$task = mlr3::as_task_regr(independent, target = "y")
  expect_lt(pair_r2_of(free$fits$task, "a", "b"), 0.16)
  free_chk = check_fixture(claim_top_k(free, k = 1, marginal_only = TRUE), free, judgments = g0b_judged())
  expect_identical(free_chk$details$content$m1$comparisons[versus == "b", reason], "negligible")
  expect_match(paste(csdg_assess(free_chk)$hints, collapse = " "), "relies about equally on a and b", fixed = TRUE)
})

test_that("the tie rule applies to conditional comparisons of two predictors, not to comparisons with a group", {
  groups = list(bc = list(members = c("b", "c"), centers = c(0.20, 0.22, 0.19, 0.23)))
  # The conditional PFI of b, 0.095, is less than half the PFI of a, 0.30: the ratio criterion supports the
  # conditional comparison of a and b (scope "no_ratio"); under the scope "all", it is open.
  imp = make_importance_fixture(groups = groups, conditional = list(b = list(centers = rep(0.095, 4L),
    spread = 0.01)))
  imp$fits$task = factor_task()
  top = claim_top_k(imp, k = 1)
  for (scope in c("no_ratio", "all")) {
    proc = check_fixture(top, imp, judgments = g0b_judged(), dependence_scope = scope)$details$procedure$m1
    conditional = proc$comparisons[perturbation == "conditional" & versus == "b"]
    if (identical(scope, "all")) {
      expect_identical(conditional$reason, "dependent_pair")
      expect_identical(conditional$outcome, "inconclusive")
      expect_identical(conditional$tie_rule, "open")
    } else {
      expect_identical(conditional$status, "supported")
      expect_identical(conditional$outcome, "holds")
      expect_identical(conditional$tie_rule, "ratio")
      expect_equal(conditional$ratio_estimate, 0.30 - 2 * 0.095)
    }
    grouped = proc$comparisons[perturbation == "grouped" & versus == "bc"]
    # The group bc contains b, which predicts a with R^2 of at least .16: factor 3, but not the tie rule.
    expect_identical(grouped$se_factor, 3)
    expect_false(identical(grouped$reason, "dependent_pair"))
    expect_identical(grouped$tie_rule, "")
  }
  chk = check_fixture(top, imp, judgments = g0b_judged())
  row = chk$table[check == "procedure"]
  expect_match(gsub("\\s+", " ", row$observation),
    "(the result holds, decided by the ratio criterion of the tie rule)", fixed = TRUE)
  expect_match(gsub("\\s+", " ", row$criterion), paste("A conditional comparison is decided by the ratio criterion if",
    "its two predictors predict each other with R^2 of at least .16 (tie rule)"), fixed = TRUE)
  expect_match(gsub("\\s+", " ", row$criterion), "The tie rule does not apply to a comparison with a group.",
    fixed = TRUE)
  expect_pass_through(chk)
  # With conditional PFI of b of 0.20, neither ratio comparison is supported: the conditional comparison is open.
  close = make_importance_fixture(groups = groups, conditional = list(b = list(centers = rep(0.20, 4L),
    spread = 0.01)))
  close$fits$task = factor_task()
  open_chk = check_fixture(claim_top_k(close, k = 1), close, judgments = g0b_judged())
  conditional = open_chk$details$procedure$m1$comparisons[perturbation == "conditional" & versus == "b"]
  expect_identical(conditional$reason, "dependent_pair")
  expect_identical(conditional$outcome, "inconclusive")
  expect_match(gsub("\\s+", " ", open_chk$table[check == "procedure", observation]), sprintf(paste("(the result is",
    "inconclusive, open under the tie rule: R^2 = %s, and neither ratio comparison is supported)"),
    .csdg_r(conditional$pair_r2)), fixed = TRUE)
  all_chk = check_fixture(claim_top_k(close, k = 1), close, judgments = g0b_judged(), dependence_scope = "all")
  expect_match(gsub("\\s+", " ", all_chk$table[check == "procedure", observation]),
    "open under the tie rule (R^2 = ", fixed = TRUE)
  expect_match(gsub("\\s+", " ", all_chk$table[check == "procedure", observation]),
    ") whatever its interval shows)", fixed = TRUE)
  expect_identical(open_chk$table[check == "procedure", status], "open")
  # Under the scope "order", the conditional comparisons of a top-1 claim are not under the tie rule.
  ordered = check_fixture(top, imp, judgments = g0b_judged(), dependence_scope = "order")
  conditional = ordered$details$procedure$m1$comparisons[perturbation == "conditional" & versus == "b"]
  expect_false(identical(conditional$reason, "dependent_pair"))
  expect_identical(conditional$tie_rule, "")
})

# Task data in which b predicts a, and d predicts c, with R^2 of about .8, so that the extrapolation screen flags
# every predictor (R^2 of at least .50 on the others).
screen_task = function(seed = 31L, n = 400L) {
  set.seed(seed)
  z1 = stats::rnorm(n)
  z2 = stats::rnorm(n)
  dat = data.frame(a = z1, b = z1 + stats::rnorm(n, sd = 0.5), c = z2, d = z2 + stats::rnorm(n, sd = 0.5))
  dat$y = dat$a + stats::rnorm(n)
  mlr3::as_task_regr(dat, target = "y", id = "screen")
}

test_that("the extrapolation screen bears on the marginal PFI of the flagged predictors, which cannot contradict", {
  centers = cbind(a = c(0.305, 0.295, 0.300, 0.300), b = rep(0.20, 4L), c = rep(0.01, 4L),
    d = c(0.255, 0.245, 0.250, 0.250))
  imp = make_importance_fixture(centers = list(m1 = centers))
  imp$fits$task = screen_task()
  claim = suppressWarnings(claim_relies_mainly(imp, k = 2, factor = 2))
  expect_setequal(claim$predictors, c("a", "d"))
  chk = check_fixture(claim, imp, judgments = g0b_judged())
  expect_true(all(chk$details$dependence[predictor %in% c("a", "d"), flagged]))
  comparisons = chk$details$content$m1$comparisons
  # a - 2 b and d - 2 b are negative beyond their (tripled) intervals, but the screen flags a and d: open.
  reversed = comparisons[versus == "b"]
  expect_true(all(reversed$upper < -chk$criteria$min_difference[["m1"]]))
  expect_identical(reversed$status, c("open", "open"))
  expect_identical(reversed$reason, c("extrapolation", "extrapolation"))
  # a and b predict each other (factor 3), d and b do not (factor 2); neither ratio margin is under the tie rule.
  expect_identical(reversed$se_factor, c(3, 2))
  expect_identical(chk$table[check == "content", status], "open")
  observation = gsub("\\s+", " ", chk$table[check == "content", observation])
  expect_match(observation, paste("is negative beyond its corrected interval, but the extrapolation screen (G2) flags",
    "a, whose marginal PFI rests on unrealistic inputs"), fixed = TRUE)
  expect_match(chk$table[check == "content", criterion], "If the extrapolation screen (G2) flags a named predictor",
    fixed = TRUE)
  res = csdg_assess(chk)
  expect_identical(res$assessment, "unresolved")
  expect_true(all(c("content", "dependence") %in% res$decisive$check))
  threat = chk$records[[which(chk$table$check == "dependence")]]
  expect_identical(threat$role, "unresolved_threat")
  expect_false(threat$bears_on_contrary_evidence)
  expect_pass_through(chk)
  # Worded for marginal permutation, the screen is context, and the reversals contradict the claim.
  qualified = check_fixture(suppressWarnings(claim_relies_mainly(imp, k = 2, factor = 2, marginal_only = TRUE)), imp,
    judgments = g0b_judged())
  expect_identical(qualified$details$content$m1$comparisons[versus == "b", status], c("contradicted", "contradicted"))
  expect_identical(csdg_assess(qualified)$assessment, "not_met")
  # Evidence on which the screen does not bear still contradicts G2, such as a judgment.
  judged = check_fixture(claim, imp, judgments = list(g0b_judged(), csdg_judge("G2", contradicted(),
    note = "A coding error in a.")))
  expect_identical(csdg_assess(judged)$assessment, "not_met")
  expect_pass_through(judged)
  # Minimum importance: c has PFI 0.002, below the minimum 0.004 beyond Monte Carlo error and its interval, and the
  # screen flags c; its shortfall is open. The order comparison of c and d (R^2 about .8) is open under the tie rule.
  low = cbind(a = c(0.305, 0.295, 0.300, 0.300), b = c(0.20, 0.21, 0.19, 0.20), c = rep(0.002, 4L),
    d = rep(0.001, 4L))
  spread = fixture_spread()
  spread[, c("c", "d")] = 1e-4
  small = make_importance_fixture(centers = list(m1 = low), spread = list(m1 = spread))
  small$fits$task = screen_task()
  order_claim = claim_order(small, "c", "d")
  low_chk = check_fixture(order_claim, small, judgments = g0b_judged())
  mi = low_chk$details$minimum_importance$m1$table
  expect_identical(mi$status, "open")
  expect_identical(mi$reason, "extrapolation")
  expect_lt(mi$upper, mi$tau)
  expect_identical(low_chk$details$content$m1$margins$reason, "dependent_pair")
  mi_row = low_chk$table[check == "minimum_importance"]
  expect_identical(mi_row$status, "open")
  expect_match(gsub("\\s+", " ", mi_row$observation), paste("but the extrapolation screen (G2) flags c, whose marginal",
    "PFI rests on unrealistic inputs; the shortfall does not contradict"), fixed = TRUE)
  expect_identical(csdg_assess(low_chk)$assessment, "unresolved")
  qualified_low = check_fixture(claim_order(small, "c", "d", marginal_only = TRUE), small, judgments = g0b_judged())
  expect_identical(qualified_low$details$minimum_importance$m1$table$status, "contradicted")
  expect_identical(csdg_assess(qualified_low)$assessment, "not_met")
})

test_that("a learner with an L1 or elastic-net penalty gets the default for a sparse learner; a scope overrides it", {
  skip_if_not_installed("mlr3learners")
  skip_if_not_installed("glmnet")
  imp = make_importance_fixture(centers = list(m1 = fixture_centers(), m2 = fixture_centers()))
  imp$fits$task = factor_task()
  imp$fits$learners = list(m1 = mlr3::lrn("regr.glmnet"), m2 = mlr3::lrn("regr.cv_glmnet", alpha = 0.5))
  claim = claim_top_k(imp, k = 1, learners = c("m1", "m2"))
  # Without a scope in the call: the scope "all", one message, no warning, and the source of the default.
  messages = testthat::capture_messages(expect_no_warning(chk <- check_fixture(claim, imp)))
  expect_length(messages, 1L)
  expect_match(messages, "regr.glmnet with glmnet's default alpha = 1", fixed = TRUE)
  expect_match(messages, "regr.cv_glmnet with alpha = 0.5", fixed = TRUE)
  expect_match(messages, paste("can keep one of two correlated predictors and drop the other, so the check uses the",
    "default for a sparse learner, dependence_scope = \"all\": every comparison of two predictors with R^2 of at",
    "least .16 is open. A dependence_scope set in the call overrides it"), fixed = TRUE)
  expect_identical(chk$criteria$dependence_scope, "all")
  expect_identical(chk$criteria$sources$dependence_scope, "default for a sparse learner")
  expect_match(chk$records[[which(chk$table$check == "content")[[1L]]]]$criterion_source,
    "tie rule (R^2 .16, scope all): default for a sparse learner", fixed = TRUE)
  expect_match(gsub("\\s+", " ", format(chk)[[2L]]), "^Criteria \\(defaults, see \\?csdg_check\\)")
  expect_identical(chk$details$content$m1$comparisons[versus == "b", reason], "dependent_pair")
  expect_identical(chk$details$content$m1$comparisons[versus == "b", tie_rule], "open")
  # A scope in the call overrides the default, is set by the analyst, and gives one warning for such a learner.
  warnings = testthat::capture_warnings(expect_no_message(set <- check_fixture(claim, imp,
    dependence_scope = "no_ratio")))
  sparse = grep("can keep one of two correlated predictors", warnings, value = TRUE, fixed = TRUE)
  expect_length(sparse, 1L)
  expect_match(sparse, paste("the article recommends dependence_scope = \"all\" with dependence_r2 = 0.16"),
    fixed = TRUE)
  expect_match(sparse, "This check uses dependence_scope = \"no_ratio\" for these learners, set in the call.",
    fixed = TRUE)
  expect_identical(set$criteria$dependence_scope, "no_ratio")
  expect_identical(set$criteria$sources$dependence_scope, "set by the analyst")
  expect_no_warning(expect_no_message(check_fixture(claim, imp, dependence_scope = "all")))
  # The test on new data reuses the default for a sparse learner (with its message) and the analyst's scope.
  renamed = imp
  renamed$fits$data_hash = "new_data"
  conf = suppressMessages(csdg_confirm(chk, renamed))
  expect_identical(conf$check$criteria$dependence_scope, "all")
  expect_identical(conf$check$criteria$sources$dependence_scope, "default for a sparse learner")
  expect_message(csdg_confirm(chk, renamed), "default for a sparse learner")
  expect_warning(conf_set <- csdg_confirm(set, renamed), "set in the call")
  expect_identical(conf_set$check$criteria$dependence_scope, "no_ratio")
  # A check whose default scope "no_ratio" is recorded as the article recommendation, as before the default for a
  # sparse learner depended on the learner, gets the default for a sparse learner on the new data.
  earlier = set
  earlier$criteria$sources$dependence_scope = "article recommendation"
  expect_message(conf_earlier <- csdg_confirm(earlier, renamed), "default for a sparse learner")
  expect_identical(conf_earlier$check$criteria$dependence_scope, "all")
  # Ridge regression (alpha = 0) is not sparse, whatever its name; a learner named lasso without glmnet is.
  ridge = make_importance_fixture(centers = list(elastic_ridge = fixture_centers()))
  ridge$fits$learners = list(elastic_ridge = mlr3::lrn("regr.glmnet", alpha = 0))
  expect_no_message(expect_no_warning(ridge_chk <- check_fixture(claim_top_k(ridge, k = 1), ridge)))
  expect_identical(ridge_chk$criteria$dependence_scope, "no_ratio")
  expect_identical(ridge_chk$criteria$sources$dependence_scope, "article recommendation")
  named = make_importance_fixture(centers = list(lasso = fixture_centers()))
  named$fits$learners = list(lasso = mlr3::lrn("regr.rpart"))
  expect_message(named_chk <- check_fixture(claim_top_k(named, k = 1), named), "its name or id lasso")
  expect_identical(named_chk$criteria$dependence_scope, "all")
  expect_warning(check_fixture(claim_top_k(named, k = 1), named, dependence_scope = "order"),
    "its name or id lasso")
  # A direction claim and LOCO are not under the tie rule: no default for a sparse learner.
  expect_identical(.csdg_sparse_covered(list(kind = "direction", covered = c("m1", "m2")), imp)$label, character())
  # Learners inside a pipeline are found.
  skip_if_not_installed("mlr3pipelines")
  graph = mlr3::as_learner(mlr3pipelines::`%>>%`(mlr3pipelines::po("scale"), mlr3::lrn("regr.glmnet", alpha = 1)))
  expect_identical(.csdg_sparse_learner(graph, "pipeline"), list(reason = "regr.glmnet with alpha = 1",
    kind = "penalty"))
  wrapped = mlr3::as_learner(mlr3pipelines::`%>>%`(mlr3pipelines::po("scale"), mlr3::lrn("regr.glmnet", alpha = 0)))
  expect_null(.csdg_sparse_learner(wrapped, "pipeline"))
  expect_null(.csdg_sparse_learner(mlr3::lrn("regr.rpart"), "tree"))
  # A pipeline with a filter step is a predictor selection estimated on the training data: the scope is the analyst's
  # setting, and the package warns. The graph learner is a stand-in whose graph holds a PipeOpFilter.
  filtered = structure(list(id = "filtered", graph = list(pipeops = list(structure(list(),
    class = c("PipeOpFilter", "PipeOp"))))), class = c("GraphLearner", "Learner"))
  expect_identical(.csdg_sparse_learner(filtered, "filtered")$kind, "selection")
  selection = make_importance_fixture()
  selection$fits$learners = list(m1 = filtered)
  expect_no_message(expect_warning(sel_chk <- check_fixture(claim_top_k(selection, k = 1), selection),
    "the package applies the default for a sparse learner only to an L1 or elastic-net penalty"))
  expect_identical(sel_chk$criteria$dependence_scope, "no_ratio")
  expect_no_warning(check_fixture(claim_top_k(selection, k = 1), selection, dependence_scope = "all"))
})

test_that("conditional and grouped comparisons use the factor 3 by the largest pairwise R^2", {
  groups = list(cd = list(members = c("c", "d"), centers = rep(0.02, 4L)),
    bc = list(members = c("b", "c"), centers = c(0.20, 0.22, 0.19, 0.23)))
  imp = make_importance_fixture(groups = groups, conditional = list(b = list(centers = rep(0.095, 4L),
    spread = 0.01)))
  imp$fits$task = factor_task()
  task = imp$fits$task
  # A relies-mainly claim on a and b: the groups without named predictors (cd) have members that predict neither
  # a nor b, and b is conditioned, so its comparisons with c and d keep the factor 2.
  chk = check_fixture(claim_relies_mainly(imp, k = 2, factor = 2), imp, judgments = g0b_judged())
  comparisons = chk$details$procedure$m1$comparisons
  grouped = comparisons[perturbation == "grouped"]
  expect_identical(grouped$versus, c("cd", "cd"))
  expect_identical(grouped$se_factor, c(2, 2))
  expect_equal(grouped[predictor == "a", pair_r2], max(pair_r2_of(task, "a", "c"), pair_r2_of(task, "a", "d")),
    tolerance = 1e-10)
  conditional = comparisons[perturbation == "conditional" & comparison == "content"]
  expect_identical(conditional$versus, c("c", "d"))
  expect_identical(conditional$se_factor, c(2, 2))
  expect_identical(comparisons[comparison == "minimum_importance", se_factor], 2)
  expect_match(chk$table[check == "procedure", criterion], paste("In these comparisons, for two predictors that",
    "predict each other with R^2 of at least .16, the standard error is tripled (for a group, the largest R^2 between",
    "the predictor and a member of the group)."), fixed = TRUE)
  # A top-1 claim on a: the conditional comparison with b and the grouped comparison with bc, whose member b predicts
  # a, use the factor 3; the group cd keeps 2.
  top = check_fixture(claim_top_k(imp, k = 1), imp, judgments = g0b_judged())
  proc = top$details$procedure$m1$comparisons
  ab = proc[perturbation == "conditional" & versus == "b"]
  expect_identical(ab$se_factor, 3)
  expect_equal(ab$pair_r2, pair_r2_of(task, "a", "b"), tolerance = 1e-10)
  expect_identical(proc[perturbation == "grouped", versus], c("cd", "bc"))
  expect_identical(proc[perturbation == "grouped", se_factor], c(2, 3))
  expect_equal(proc[perturbation == "grouped" & versus == "bc", pair_r2], pair_r2_of(task, "a", "b"),
    tolerance = 1e-10)
  bc = proc[perturbation == "grouped" & versus == "bc"]
  expect_equal(bc$lower, 0.30 - mean(c(0.20, 0.22, 0.19, 0.23)) - stats::qt(0.975, 3) * 3 *
    sqrt((1 / 4 + 1 / 3) * stats::var(c(0.20, 0.22, 0.19, 0.23))), tolerance = 1e-10)
  line = gsub("\\s+", " ", format(top)[[3L]])
  expect_match(line, "^Standard error tripled \\(R\\^2 of at least .16\\): a versus b \\(R\\^2 = .+\\) and a versus bc")
  # The groups of the fixture without task data have no pairwise R^2.
  plain = make_importance_fixture(groups = groups)
  expect_true(all(check_fixture(claim_top_k(plain, k = 1), plain)$details$procedure$m1$comparisons$se_factor == 2))
})

test_that("the test on new data reuses the factors of the check", {
  imp = make_importance_fixture()
  imp$fits$task = factor_task()
  claim = claim_top_k(imp, k = 1)
  chk = check_fixture(claim, imp, judgments = g0b_judged(), se_factor_dependent = 4, se_factor_r2 = 0.2)
  new_imp = make_importance_fixture(data_hash = "new_data")
  new_imp$fits$task = factor_task(seed = 22L)
  conf = csdg_confirm(chk, new_imp)
  expect_identical(conf$check$criteria$se_factor_dependent, 4)
  expect_identical(conf$check$criteria$se_factor_r2, 0.2)
  expect_identical(conf$check$details$content$m1$comparisons[versus == "b", se_factor], 4)
  expect_match(paste(gsub("\\s+", " ", format(conf)), collapse = " "),
    "Standard error multiplied by 4 (R^2 of at least .20): a versus b", fixed = TRUE)
  # A uniform multiplier stays fixed on the new data.
  single = check_fixture(claim, imp, judgments = g0b_judged(), se_factor_dependent = 2)
  reused = csdg_confirm(single, new_imp)
  expect_identical(reused$check$criteria$se_factor_dependent, 2)
  expect_true(all(reused$check$details$content$m1$comparisons$se_factor == 2))
  # The default scope and cutoff carry over to the new data.
  standard = check_fixture(claim, imp, judgments = g0b_judged())
  defaults = csdg_confirm(standard, new_imp)$check$criteria
  expect_identical(defaults$dependence_scope, "no_ratio")
  expect_identical(defaults$dependence_r2, 0.16)
  # Both the ratio criterion and an explicit open decision carry over.
  ratio = check_fixture(claim, imp, judgments = g0b_judged())
  reused = csdg_confirm(ratio, new_imp)$check$criteria
  expect_identical(reused$tie_decision, "ratio")
  expect_identical(reused$tie_ratio, 2)
  expect_identical(reused$sources$tie_decision, "article recommendation")
  open_chk = check_fixture(claim, imp, judgments = g0b_judged(), tie_decision = "open")
  expect_identical(open_chk$criteria$sources$tie_decision, "set by the analyst")
  expect_identical(csdg_confirm(open_chk, new_imp)$check$criteria$tie_decision, "open")
  # The second confirmation route of the article: the defaults without doubling or tripling, with the Monte Carlo
  # bound of the defaults (one tenth of the doubled standard error), reused on the new data.
  route2 = csdg_check(claim, imp, judgments = g0b_judged(), se_factor = 1, se_factor_dependent = 1,
    mc_precision = 0.2)
  expect_true(all(route2$details$content$m1$comparisons$se_factor == 1))
  expect_false(grepl("doubled", format(route2)[[2L]], fixed = TRUE))
  confirmed = csdg_confirm(route2, new_imp)$check
  expect_identical(confirmed$criteria[c("se_factor", "se_factor_dependent", "mc_precision", "dependence_r2")],
    list(se_factor = 1, se_factor_dependent = 1, mc_precision = 0.2, dependence_r2 = 0.16))
  comparisons = confirmed$details$content$m1$comparisons
  expect_equal(comparisons$mc_ratio, comparisons$mc_se / comparisons$se)
})

# Fixture in which a has three times the PFI of b (R^2 of a and b about .25, factor_task()).
ratio_fixture = function() {
  centers = fixture_centers()
  centers[, "a"] = 0.60
  centers[, "b"] = c(0.20, 0.19, 0.21, 0.20)
  imp = make_importance_fixture(centers = list(m1 = centers))
  imp$fits$task = factor_task()
  imp
}

test_that("the tie rule decides a comparison by the ratio criterion, computed as a relies-mainly comparison", {
  imp = ratio_fixture()
  r2_ab = pair_r2_of(imp$fits$task, "a", "b")
  # The relies-mainly comparison of a with b (factor 2), whose interval triples the standard error.
  mainly = check_fixture(claim_relies_mainly(imp, k = 1, factor = 2), imp, judgments = g0b_judged())
  reference = mainly$details$content$m1$comparisons[versus == "b"]
  expect_identical(reference$se_factor, 3)
  expect_identical(reference$status, "supported")
  # Supported: the order claim a > b, whose ratio comparison is the relies-mainly comparison.
  chk = check_fixture(claim_order(imp, "a", "b"), imp, judgments = g0b_judged())
  m = chk$details$content$m1$margins
  expect_identical(m$status, "supported")
  expect_identical(m$reason, "")
  expect_identical(m$tie_rule, "ratio")
  expect_identical(m$ratio, 2)
  expect_equal(c(m$ratio_estimate, m$ratio_lower, m$ratio_upper), c(reference$estimate, reference$lower,
    reference$upper))
  expect_identical(m$ratio_status, reference$status)
  expect_identical(m$mirror_status, "contradicted")
  expect_identical(csdg_assess(chk)$assessment, "met")
  row = chk$table[check == "content"]
  expect_match(gsub("\\s+", " ", row$observation), sprintf(paste("Decided by the ratio criterion of the tie rule (R^2",
    "of at least .16; the PFI of one predictor against twice that of the other, as in a relies-mainly comparison with",
    "the standard error tripled): a versus b is supported (R^2 = %s; a minus 2 x b %s)."), .csdg_r(r2_ab),
    .csdg_ci(reference$estimate, reference$lower, reference$upper)), fixed = TRUE)
  expect_match(row$summary, "a versus b decided by the ratio criterion of the tie rule (a minus 2 x b", fixed = TRUE)
  record = chk$records[[which(chk$table$check == "content")]]
  expect_match(record$criterion_source, paste("tie rule (R^2 .16, scope no_ratio): article recommendation; tie rule",
    "decided by the ratio criterion (ratio 2, as a relies-mainly comparison): article recommendation"), fixed = TRUE)
  expect_match(record$observation, "Decided by the ratio criterion of the tie rule", fixed = TRUE)
  expect_identical(chk$criteria$tie_decision, "ratio")
  expect_identical(chk$criteria$tie_ratio, 2)
  expect_identical(chk$criteria$sources$tie_decision, "article recommendation")
  expect_pass_through(chk)
  # Supported: the top-1 claim on a, whose comparison with b is the same ratio comparison.
  top = check_fixture(claim_top_k(imp, k = 1), imp, judgments = g0b_judged())
  ab = top$details$content$m1$comparisons[versus == "b"]
  expect_identical(ab$tie_rule, "ratio")
  expect_equal(c(ab$ratio_estimate, ab$ratio_lower, ab$ratio_upper), c(reference$estimate, reference$lower,
    reference$upper))
  expect_identical(top$details$content$m1$comparisons[versus != "b", tie_rule], c("", ""))
  expect_identical(csdg_assess(top)$assessment, "met")
  # Contradicted: the order claim b > a, whose mirrored ratio comparison (a minus twice b) is supported.
  reversed = suppressWarnings(check_fixture(claim_order(imp, "b", "a"), imp, judgments = g0b_judged()))
  m = reversed$details$content$m1$margins
  expect_identical(m$status, "contradicted")
  expect_identical(m$tie_rule, "ratio")
  expect_identical(m$mirror_status, "supported")
  expect_equal(c(m$mirror_estimate, m$mirror_lower, m$mirror_upper), c(reference$estimate, reference$lower,
    reference$upper))
  expect_match(gsub("\\s+", " ", reversed$table[check == "content", observation]),
    "b versus a is contradicted (R^2 = ", fixed = TRUE)
  expect_identical(csdg_assess(reversed)$assessment, "not_met")
  # The smallest relevant difference enters as in a relies-mainly comparison: with a margin of 0.25, a minus twice
  # b (0.20) does not clear it, and the comparison is open.
  wide = check_fixture(claim_order(imp, "a", "b"), imp, judgments = g0b_judged(), min_difference = 0.25)
  wide_mainly = check_fixture(claim_relies_mainly(imp, k = 1, factor = 2), imp, judgments = g0b_judged(),
    min_difference = 0.25)
  expect_identical(wide$details$content$m1$margins$ratio_status,
    wide_mainly$details$content$m1$comparisons[versus == "b", status])
  expect_identical(wide$details$content$m1$margins$reason, "dependent_pair")
  # With tie_decision = "open", the comparisons are open whatever their intervals show.
  for (claim in list(claim_order(imp, "a", "b"), claim_top_k(imp, k = 1))) {
    old = check_fixture(claim, imp, judgments = g0b_judged(), tie_decision = "open")
    cmp = old$details$content$m1$comparisons
    expect_identical(cmp[versus == "b", reason], "dependent_pair")
    expect_identical(cmp[versus == "b", tie_rule], "open")
    expect_true(is.na(cmp[versus == "b", ratio_status]))
    expect_identical(csdg_assess(old)$assessment, "unresolved")
    expect_match(old$records[[which(old$table$check == "content")]]$criterion_source,
      "tie rule open whatever the interval (tie_decision \"open\"): set by the analyst", fixed = TRUE)
    expect_match(old$table[check == "content", criterion], "is open if its two predictors predict each other",
      fixed = TRUE)
  }
  expect_error(check_fixture(claim_order(imp, "a", "b"), imp, tie_decision = "exact"), "tie_decision|arg")
})

signed_ratio_fixture = function(a, b, spread = 0) {
  centers = fixture_centers()
  centers[, "a"] = a
  centers[, "b"] = b
  imp = make_importance_fixture(centers = list(m1 = centers), spread = list(m1 = fixture_spread(spread)))
  imp$fits$task = factor_task()
  imp
}

test_that("two passing contrasts with negative PFI leave both orders and top-set comparisons open", {
  imp = signed_ratio_fixture(-0.10, -0.12)
  claims = suppressWarnings(list(claim_order(imp, "a", "b"), claim_order(imp, "b", "a"),
    claim_top_k(imp, predictors = "a"), claim_relies_mainly(imp, factor = 1.5, predictors = "a")))
  for (claim in claims) {
    chk = check_fixture(claim, imp, judgments = g0b_judged())
    m = chk$details$content$m1$comparisons[versus %in% c("a", "b")]
    expect_identical(c(m$ratio_status, m$mirror_status), c("supported", "supported"))
    expect_identical(c(m$status, m$reason, m$tie_rule), c("open", "dependent_pair", "open"))
    expect_true(is.na(m$holding_factor))
    if (claim$kind == "order") {
      expect_match(chk$table[check == "content", observation], "both ratio comparisons pass", fixed = TRUE)
    }
  }
  for (factor in c(2, 3)) {
    claim = suppressWarnings(claim_relies_mainly(imp, factor = factor, predictors = "a"))
    m = check_fixture(claim, imp)$details$content$m1$comparisons[versus == "b"]
    expect_identical(c(m$status, m$tie_rule), c("supported", ""))
  }
})

test_that("a single passing contrast requires a positive leader, even against a negative PFI", {
  for (a in c(-0.02, 0, 0.02)) {
    imp = signed_ratio_fixture(a, -0.12)
    forward = check_fixture(claim_order(imp, "a", "b"), imp)$details$content$m1$margins
    reverse = suppressWarnings(check_fixture(claim_order(imp, "b", "a"), imp))$details$content$m1$margins
    expect_identical(c(forward$ratio_status, reverse$mirror_status), c("supported", "supported"))
    expect_identical(c(forward$status, reverse$status),
      if (a > 0) c("supported", "contradicted") else c("open", "open"))
  }
  imp = signed_ratio_fixture(-0.02, -0.12, spread = 0.001)
  m = csdg_check(claim_order(imp, "a", "b"), imp)$details$content$m1$margins
  expect_identical(m$ratio_reason, "mc_precision")
  expect_false(m$ratio_mc)
})

test_that("the ratio criterion applies the Monte Carlo rule of a relies-mainly comparison", {
  imp = ratio_fixture()
  # With three permutations per fold, the Monte Carlo rule (default mc_precision = 0.1) leaves the ratio comparison
  # open, as it leaves the relies-mainly comparison open; the observation says that PFI with 500 permutations can
  # decide the comparison.
  mainly = csdg_check(claim_relies_mainly(imp, k = 1, factor = 2), imp, judgments = g0b_judged())
  reference = mainly$details$content$m1$comparisons[versus == "b"]
  expect_identical(reference$reason, "mc_precision")
  chk = csdg_check(claim_order(imp, "a", "b"), imp, judgments = g0b_judged())
  m = chk$details$content$m1$margins
  expect_identical(m$status, "open")
  expect_identical(m$reason, "dependent_pair")
  expect_identical(m$ratio_reason, "mc_precision")
  expect_true(m$ratio_mc)
  observation = gsub("\\s+", " ", chk$table[check == "content", observation])
  expect_match(observation, "and only the Monte Carlo rule keeps a ratio comparison open here (a minus 2 x b",
    fixed = TRUE)
  expect_match(observation, "so PFI with 500 permutations per fold can decide the comparison.", fixed = TRUE)
  res = csdg_assess(chk)
  expect_match(res$report, paste("PFI with 500 permutations per fold can decide the ratio comparison of the tie rule",
    "that the Monte Carlo rule keeps open"), fixed = TRUE)
  expect_match(chk$table[check == "content", summary], "the Monte Carlo rule keeps their ratio comparison open",
    fixed = TRUE)
  # Once the Monte Carlo rule is fulfilled (here, from 3 permutations per fold), the ratio criterion decides.
  fulfilled = csdg_check(claim_order(imp, "a", "b"), imp, judgments = g0b_judged(), mc_repetitions = 3L)
  expect_identical(fulfilled$details$content$m1$margins$status, "supported")
  expect_identical(fulfilled$details$content$m1$margins$tie_rule, "ratio")
  # A ratio comparison that the interval would leave open is not attributed to the Monte Carlo rule.
  close = check_fixture(claim_order(make_importance_fixture(), "a", "b"), {
    x = make_importance_fixture()
    x$fits$task = factor_task()
    x
  }, judgments = g0b_judged())
  expect_false(isTRUE(close$details$content$m1$margins$ratio_mc))
})

test_that("a met relies-mainly claim entails the top-k claim on the same predictors (ratio criterion)", {
  skip_if_not_installed("mlr3learners")
  requireNamespace("mlr3learners", quietly = TRUE)
  # Least squares with cor(a, b) of about .62: the coefficient of a is five times that of b.
  set.seed(11)
  n = 2000L
  a = stats::rnorm(n)
  b = 0.6 * a + 0.8 * stats::rnorm(n)
  c = stats::rnorm(n)
  d = stats::rnorm(n)
  x = data.frame(a = a, b = b, c = c, d = d)
  x$y = 2 * a + 0.4 * b + 0.6 * c + stats::rnorm(n)
  task = mlr3::as_task_regr(x, target = "y", id = "entail")
  fits = csdg_fit(task, list(lm = mlr3::lrn("regr.lm")), folds = 10L, seed = 1L)
  imp = csdg_importance(fits, repetitions = 20L, seed = 2L)
  g0b = csdg_judge("G0b", supported(), note = "Simulated variables.")
  mainly = csdg_check(claim_relies_mainly(imp, k = 1), imp, judgments = g0b)
  top = csdg_check(claim_top_k(imp, k = 1), imp, judgments = g0b)
  expect_identical(mainly$claim$predictors, top$claim$predictors)
  expect_identical(csdg_assess(mainly)$label, "met (exploratory)")
  expect_identical(csdg_assess(top)$label, "met (exploratory)")
  # Within the correlated pair, the top-1 comparison is decided by the ratio comparison of the relies-mainly claim.
  ab_mainly = mainly$details$content$lm$comparisons[versus == "b"]
  ab_top = top$details$content$lm$comparisons[versus == "b"]
  expect_gte(ab_top$pair_r2, 0.16)
  expect_identical(ab_top$tie_rule, "ratio")
  expect_equal(c(ab_top$ratio_estimate, ab_top$ratio_lower, ab_top$ratio_upper),
    c(ab_mainly$estimate, ab_mainly$lower, ab_mainly$upper))
  expect_identical(ab_top$ratio_status, ab_mainly$status)
  # The order claim on the pair is met as well, and the reversed one is not met.
  expect_identical(csdg_assess(csdg_check(claim_order(imp, "a", "b"), imp, judgments = g0b))$assessment, "met")
  expect_identical(csdg_assess(suppressWarnings(csdg_check(claim_order(imp, "b", "a"), imp,
    judgments = g0b)))$assessment, "not_met")
  # Before the ratio criterion (tie_decision = "open"), the top-1 claim was unresolved.
  expect_identical(csdg_assess(csdg_check(claim_top_k(imp, k = 1), imp, judgments = g0b,
    tie_decision = "open"))$assessment, "unresolved")
  # Scope "order": the top-1 comparisons are decided by their own intervals, the order comparison by the ratio
  # criterion.
  ordered = csdg_check(claim_top_k(imp, k = 1), imp, judgments = g0b, dependence_scope = "order")
  expect_identical(ordered$details$content$lm$comparisons$tie_rule, c("", "", ""))
  expect_identical(csdg_assess(ordered)$assessment, "met")
  order_scope = csdg_check(claim_order(imp, "a", "b"), imp, judgments = g0b, dependence_scope = "order")
  expect_identical(order_scope$details$content$lm$margins$tie_rule, "ratio")
  # Under the scope "all" (sparse learners), the relies-mainly comparison and the top-1 comparison are open.
  all_scope = csdg_check(claim_relies_mainly(imp, k = 1), imp, judgments = g0b, dependence_scope = "all")
  expect_identical(all_scope$details$content$lm$comparisons[versus == "b", reason], "dependent_pair")
  expect_identical(csdg_assess(all_scope)$assessment, "unresolved")
})

test_that("tie_decision = 'open' reproduces the statuses before the ratio criterion", {
  imp = ratio_fixture()
  near = make_importance_fixture()
  near$fits$task = factor_task()
  claims = list(list(claim_order(imp, "a", "b"), imp), list(claim_top_k(imp, k = 1), imp),
    list(claim_relies_mainly(imp, k = 1, factor = 1), imp), list(claim_relies_mainly(imp, k = 1), imp),
    list(claim_order(near, "a", "b"), near), list(claim_top_k(near, k = 2), near))
  for (scope in c("no_ratio", "order")) {
    for (pair in claims) {
      ratio = check_fixture(pair[[1L]], pair[[2L]], judgments = g0b_judged(), dependence_scope = scope)
      old = check_fixture(pair[[1L]], pair[[2L]], judgments = g0b_judged(), dependence_scope = scope,
        tie_decision = "open")
      new = ratio$details$content$m1$comparisons
      before = old$details$content$m1$comparisons
      # The rule before the ratio criterion: every comparison under the tie rule is open, the others unchanged.
      under = new$tie_rule != ""
      expected = new$status
      expected[under] = "open"
      expect_identical(before$status, expected)
      expect_identical(before$reason[under], rep("dependent_pair", sum(under)))
      expect_identical(before$reason[!under], new$reason[!under])
      expect_equal(before[, .(estimate, lower, upper, se_factor)], new[, .(estimate, lower, upper, se_factor)])
    }
  }
})

test_that("the tie rule covers every margin factor below 2, with a tolerance", {
  expect_identical(.csdg_tie_rule_scope("no_ratio", c(1, 1.5, 1.999, 2 - 1e-13, 2, 2.5, 3, NA)),
    c(TRUE, TRUE, TRUE, FALSE, FALSE, FALSE, FALSE, FALSE))
  expect_identical(.csdg_tie_rule_scope("order", c(1, 1.5)), c(FALSE, FALSE))
  expect_identical(.csdg_tie_rule_scope("order", 1, order_claim = TRUE), TRUE)
  expect_identical(.csdg_tie_rule_scope("all", c(1, 3)), c(TRUE, TRUE))
  expect_identical(.csdg_tie_rule_scope("none", c(1, 3)), c(FALSE, FALSE))
})

test_that("a relies-mainly comparison with a factor below 2 within a correlated pair is decided by the ratio criterion", {
  imp = ratio_fixture()
  # The comparison of a with b with factor 2 (R^2 about .25) is decided by its own interval with the standard error
  # tripled; it is also the ratio comparison of the ratio criterion.
  reference = check_fixture(claim_relies_mainly(imp, k = 1, factor = 2), imp,
    judgments = g0b_judged())$details$content$m1$comparisons[versus == "b"]
  expect_identical(reference$tie_rule, "")
  expect_identical(reference$se_factor, 3)
  expect_identical(reference$status, "supported")
  # Factor 1.5: the comparison of a with b is decided by the ratio criterion, as a comparison without a ratio margin.
  claim = claim_relies_mainly(imp, k = 1, factor = 1.5)
  chk = check_fixture(claim, imp, judgments = g0b_judged())
  cmp = chk$details$content$m1$comparisons
  ab = cmp[versus == "b"]
  expect_identical(ab$factor, 1.5)
  expect_identical(ab$tie_rule, "ratio")
  expect_identical(ab$status, "supported")
  expect_identical(ab$ratio, 2)
  expect_equal(c(ab$ratio_estimate, ab$ratio_lower, ab$ratio_upper),
    c(reference$estimate, reference$lower, reference$upper))
  expect_identical(ab$ratio_status, reference$status)
  expect_equal(ab$holding_factor, reference$holding_factor)
  expect_identical(csdg_assess(chk)$assessment, "met")
  expect_match(gsub("\\s+", " ", chk$table[check == "content", criterion]), paste("With the factor 1.5, below 2, a",
    "comparison is decided by the ratio criterion if its two predictors predict each other with R^2 of at least .16",
    "(tie rule)"), fixed = TRUE)
  expect_match(gsub("\\s+", " ", chk$table[check == "content", observation]),
    "Decided by the ratio criterion of the tie rule", fixed = TRUE)
  # Its own interval (a minus 1.5 x b) is still reported, and outside the pair (c and d, R^2 below .16) nothing
  # changes: those comparisons are decided by their own intervals, as without the tie rule.
  own = check_fixture(claim, imp, judgments = g0b_judged(), dependence_scope = "none")$details$content$m1$comparisons
  expect_equal(ab[, .(estimate, lower, upper, se, se_factor)], own[versus == "b", .(estimate, lower, upper, se,
    se_factor)])
  expect_equal(cmp[versus != "b"], own[versus != "b"])
  expect_identical(cmp[versus != "b", tie_rule], c("", ""))
  # Within the pair, the top-1 comparison rests on the same ratio comparison.
  top = check_fixture(claim_top_k(imp, k = 1), imp, judgments = g0b_judged())$details$content$m1$comparisons
  expect_equal(top[versus == "b", .(ratio_estimate, ratio_lower, ratio_upper, holding_factor)],
    ab[, .(ratio_estimate, ratio_lower, ratio_upper, holding_factor)])
  # Contradicted: a claim that relies mainly on b (factor 1.5), whose mirrored ratio comparison, a minus twice b, is
  # supported.
  on_b = suppressWarnings(claim_relies_mainly(imp, k = 1, factor = 1.5, predictors = "b"))
  ba = check_fixture(on_b, imp, judgments = g0b_judged())$details$content$m1$comparisons[versus == "a"]
  expect_identical(ba$status, "contradicted")
  expect_identical(ba$tie_rule, "ratio")
  expect_identical(ba$mirror_status, "supported")
  expect_equal(ba$holding_factor, reference$holding_factor)
  # With tie_decision = "open", the comparison is open whatever its interval shows; under the scope "order", its own
  # interval decides it; under "all", it is open.
  expect_identical(check_fixture(claim, imp, judgments = g0b_judged(),
    tie_decision = "open")$details$content$m1$comparisons[versus == "b", c(reason, tie_rule)], c("dependent_pair",
    "open"))
  ordered = check_fixture(claim, imp, judgments = g0b_judged(), dependence_scope = "order")$details$content$m1$
    comparisons
  expect_equal(ordered, own)
  expect_identical(check_fixture(claim, imp, judgments = g0b_judged(),
    dependence_scope = "all")$details$content$m1$comparisons[versus == "b", reason], "dependent_pair")
  # a has 1.8 times the PFI of b: the comparison with factor 1.5 clears its own tripled interval, but neither ratio
  # comparison is supported, so the tie rule leaves it open.
  centers = fixture_centers()
  centers[, "a"] = c(0.36, 0.365, 0.355, 0.36)
  centers[, "b"] = 0.20
  close = make_importance_fixture(centers = list(m1 = centers))
  close$fits$task = factor_task()
  claim_close = claim_relies_mainly(close, k = 1, factor = 1.5)
  free = check_fixture(claim_close, close, judgments = g0b_judged(), dependence_scope = "none")
  expect_identical(free$details$content$m1$comparisons[versus == "b", status], "supported")
  tied = check_fixture(claim_close, close, judgments = g0b_judged())
  cb = tied$details$content$m1$comparisons[versus == "b"]
  expect_identical(cb$status, "open")
  expect_identical(cb$reason, "dependent_pair")
  # a minus twice b (-0.04) is below 0 by its interval, but only a supported mirrored comparison would contradict.
  expect_identical(c(cb$ratio_status, cb$mirror_status), c("contradicted", "contradicted"))
  expect_true(is.na(cb$holding_factor))
  observation = gsub("\\s+", " ", tied$table[check == "content", observation])
  expect_match(observation, paste("so their comparison, whose factor 1.5 is below 2, is decided only by a twofold",
    "margin (the ratio criterion, with the standard error tripled)"), fixed = TRUE)
  res = csdg_assess(tied)
  expect_identical(res$assessment, "unresolved")
  expect_match(paste(res$hints, collapse = " "), "their comparison is decided only by a twofold margin", fixed = TRUE)
  # Factors 2 and 3 keep their own interval with the standard error tripled: as without the tie rule.
  for (f in c(2, 3)) {
    for (fixture in list(imp, close)) {
      kept = check_fixture(claim_relies_mainly(fixture, k = 1, factor = f), fixture, judgments = g0b_judged())
      none = check_fixture(claim_relies_mainly(fixture, k = 1, factor = f), fixture, judgments = g0b_judged(),
        dependence_scope = "none")
      expect_equal(kept$details$content$m1$comparisons, none$details$content$m1$comparisons)
      expect_identical(kept$details$content$m1$comparisons[versus == "b", c(tie_rule, as.character(se_factor))],
        c("", "3"))
      expect_false(grepl("tie rule", kept$table[check == "content", criterion], fixed = TRUE))
    }
  }
  # The equivalence revision of a comparison with factor 1.5 within the pair stays open, and none is suggested.
  centers[, "a"] = c(0.3001, 0.2999, 0.3002, 0.2998)
  equal = make_importance_fixture(centers = list(m1 = centers))
  equal$fits$task = factor_task()
  claim_equal = claim_relies_mainly(equal, k = 1, factor = 1.5)
  negligible = check_fixture(claim_equal, equal, judgments = g0b_judged(), dependence_scope = "none")
  expect_identical(negligible$details$content$m1$comparisons[versus == "b", reason], "negligible")
  expect_match(paste(csdg_assess(negligible)$hints, collapse = " "), "a has about 1.5 times the PFI of b", fixed = TRUE)
  open_eq = check_fixture(claim_equal, equal, judgments = g0b_judged())
  expect_identical(open_eq$details$content$m1$comparisons[versus == "b", reason], "dependent_pair")
  expect_match(gsub("\\s+", " ", open_eq$table[check == "content", observation]), paste("but an equivalence claim",
    "about the two predictors is open under the tie rule as well"), fixed = TRUE)
  expect_false(grepl("about 1.5 times", paste(csdg_assess(open_eq)$hints, collapse = " "), fixed = TRUE))
})

test_that("the holding factor is the largest factor at which a status holds", {
  centers = fixture_centers()
  centers[, "a"] = c(0.30, 0.32, 0.28, 0.30)
  centers[, "c"] = 0.05
  imp = make_importance_fixture(centers = list(m1 = centers))
  imp$fits$task = factor_task()
  # a minus c has the fold values 0.25, 0.27, 0.23, 0.25: corrected standard error with 4 folds of 100 test and 300
  # training rows, t quantile with 3 degrees of freedom, smallest relevant difference 1% of the improvement 0.4.
  q = stats::qt(0.975, 3)
  se = sqrt((1 / 4 + 1 / 3) * 0.0008 / 3)
  delta = 0.004
  # Supported (R^2 of a and c below .16, standard error doubled): the lower bound reaches the smallest relevant
  # difference at the holding factor.
  m = check_fixture(claim_order(imp, "a", "c"), imp, judgments = g0b_judged())$details$content$m1$margins
  expect_identical(m$status, "supported")
  expect_equal(m$se, se)
  expect_equal(m$holding_factor, (0.25 - delta) / (q * se))
  expect_gte(m$holding_factor, m$se_factor)
  expect_equal(m$estimate - q * m$holding_factor * m$se, delta)
  # Contradicted (c before a): the upper bound reaches minus the smallest relevant difference.
  r = suppressWarnings(check_fixture(claim_order(imp, "c", "a"), imp,
    judgments = g0b_judged()))$details$content$m1$margins
  expect_identical(r$status, "contradicted")
  expect_equal(r$holding_factor, (0.25 - delta) / (q * se))
  expect_equal(r$estimate + q * r$holding_factor * r$se, -delta)
  # Against 0: with a smallest relevant difference of 0, the bound reaches 0.
  zero = check_fixture(claim_order(imp, "a", "c"), imp, judgments = g0b_judged(), min_difference = 0)
  expect_equal(zero$details$content$m1$margins$holding_factor, 0.25 / (q * se))
  # Open (a and b, R^2 about .25: neither ratio comparison is supported) and without an interval rule: NA.
  open = check_fixture(claim_order(imp, "a", "b"), imp, judgments = g0b_judged())$details$content$m1$margins
  expect_identical(open$status, "open")
  expect_true(is.na(open$holding_factor))
  reported = check_fixture(claim_order(imp, "a", "c"), imp, judgments = g0b_judged(), interval_rule = "report_only")
  expect_identical(reported$details$content$m1$margins$status, "supported")
  expect_true(is.na(reported$details$content$m1$margins$holding_factor))
  # A ranking claim: every comparison has its holding factor (a minus d: 0.29, 0.32, 0.26, 0.29).
  top = check_fixture(claim_top_k(imp, k = 1), imp, judgments = g0b_judged())$details$content$m1$comparisons
  values = centers[, "a"] - centers[, "d"]
  expect_equal(top[versus == "d", holding_factor], (mean(values) - delta) /
    (q * sqrt((1 / 4 + 1 / 3) * stats::var(values))))
  expect_true(is.na(top[versus == "b", holding_factor]))
  # Decided by the ratio criterion: the holding factor of the deciding ratio comparison (a minus twice b: 0.20, 0.22,
  # 0.18, 0.20, the forward comparison of a > b and the mirrored comparison of b > a).
  ratio = ratio_fixture()
  forward = check_fixture(claim_order(ratio, "a", "b"), ratio, judgments = g0b_judged())$details$content$m1$margins
  expect_identical(forward$tie_rule, "ratio")
  expect_equal(forward$holding_factor, (0.20 - delta) / (q * se))
  backward = suppressWarnings(check_fixture(claim_order(ratio, "b", "a"), ratio,
    judgments = g0b_judged()))$details$content$m1$margins
  expect_identical(backward$status, "contradicted")
  expect_equal(backward$holding_factor, (0.20 - delta) / (q * se))
  # The minimum importance: a shortfall is decided by the interval (upper bound below the minimum 0.004); a supported
  # minimum importance needs only a mean beyond Monte Carlo error and has no holding factor.
  centers[, "d"] = c(0.0005, 0.0010, 0.0005, 0.0010)
  spread = fixture_spread()
  spread[, "d"] = 1e-5
  short = make_importance_fixture(centers = list(m1 = centers), spread = list(m1 = spread))
  short$fits$task = factor_task()
  low = suppressWarnings(check_fixture(claim_order(short, "d", "c"), short, judgments = g0b_judged()))
  mi = low$details$minimum_importance$m1$table
  expect_identical(mi$status, "contradicted")
  expect_equal(mi$holding_factor, (delta - 0.00075) / (q * sqrt((1 / 4 + 1 / 3) * stats::var(centers[, "d"]))))
  expect_equal(mi$upper + q * (mi$holding_factor - mi$se_factor) * mi$se, delta)
  expect_true(is.na(check_fixture(claim_order(imp, "a", "c"), imp,
    judgments = g0b_judged())$details$minimum_importance$m1$table$holding_factor))
  # The procedure: a conditional comparison decided by the ratio criterion and a grouped comparison.
  groups = list(bc = list(members = c("b", "c"), centers = c(0.20, 0.22, 0.19, 0.23)))
  conditional = make_importance_fixture(groups = groups, conditional = list(b = list(centers = c(0.095, 0.090, 0.100,
    0.095), spread = 0.01)))
  conditional$fits$task = factor_task()
  proc = check_fixture(claim_top_k(conditional, k = 1), conditional,
    judgments = g0b_judged())$details$procedure$m1$comparisons
  ab = proc[perturbation == "conditional" & versus == "b"]
  expect_identical(ab$tie_rule, "ratio")
  values = 0.30 - 2 * c(0.095, 0.090, 0.100, 0.095)
  expect_equal(ab$holding_factor, (mean(values) - delta) / (q * sqrt((1 / 4 + 1 / 3) * stats::var(values))))
  expect_true("holding_factor" %in% names(proc[perturbation == "grouped"]))
  # A direction claim: the lower bound reaches the minimum change.
  skip_if_not_installed("mlr3learners")
  requireNamespace("mlr3learners", quietly = TRUE)
  set.seed(5)
  dat = data.frame(x = stats::rnorm(400L), w = stats::rnorm(400L))
  dat$y = 2 * dat$x + stats::rnorm(400L)
  fits = csdg_fit(mlr3::as_task_regr(dat, target = "y", id = "slope"), list(lm = mlr3::lrn("regr.lm")), folds = 4L,
    seed = 1L)
  rise = csdg_check(claim_direction(fits, "x"), fits, min_change = 0.3, judgments = g0b_judged())
  d = rise$details$content$lm$margins
  expect_identical(d$status, "supported")
  expect_equal(d$holding_factor, (d$estimate - 0.3) / (q * d$se))
  expect_equal(d$estimate - q * d$holding_factor * d$se, 0.3)
})

test_that("a decisive comparison within a correlated pair in more than 1,000 rows prints the range note", {
  large = function(centers = NULL, n = 1200L) {
    imp = if (is.null(centers)) ratio_fixture() else make_importance_fixture(centers = list(m1 = centers))
    imp$fits$task = factor_task(n = n)
    imp$fits$n = n
    imp
  }
  imp = large()
  # The order a > b, decided by the ratio criterion (R^2 about .25), with n = 1,200: the note gives the holding factor
  # of the deciding ratio comparison, a minus twice b, with two decimals.
  messages = testthat::capture_messages(chk <- check_fixture(claim_order(imp, "a", "b"), imp,
    judgments = g0b_judged()))
  holding = chk$details$content$m1$margins$holding_factor
  q = stats::qt(0.975, 3)
  expect_equal(holding, (0.20 - 0.004) / (q * sqrt((1 / 4 + 1 / 3) * 0.0008 / 3)))
  expect_length(messages, 1L)
  expect_identical(messages, paste0(sprintf(paste("A comparison of two predictors with pairwise R^2 of at least .16",
    "(a versus b) decides this claim with n = 1,200 (holding factor %.2f). The defaults are calibrated for such",
    "comparisons up to about 1,000 cases. If the holding factor falls below the factor needed in a comparable",
    "simulation, treat the comparison as open. If no simulation is comparable, report that the comparison",
    "falls outside the calibrated range (Supplement C of the article)."), holding), "\n"))
  expect_match(messages, "n = 1,200 (holding factor 4.94).", fixed = TRUE)
  expect_identical(chk$details$range_note, sub("\n$", "", messages))
  expect_length(chk$details$range_note, 1L)
  expect_false(grepl("\n", chk$details$range_note, fixed = TRUE))
  # The assessment ends its report with the note, so that the printed and the exported assessment carry it.
  res = csdg_assess(chk)
  expect_identical(res$assessment, "met")
  expect_identical(res$range_note, chk$details$range_note)
  expect_true(endsWith(res$report, paste0(". ", chk$details$range_note)))
  expect_true(endsWith(res$report_body, chk$details$range_note))
  expect_identical(as.data.table(res)$report, res$report)
  printed = paste(utils::capture.output(print(res, width = 1000L)), collapse = "\n")
  expect_match(printed, chk$details$range_note, fixed = TRUE)
  dir = csdg_export_assessment(res, tempfile("range_note"), claim_log = FALSE)
  expect_match(paste(readLines(file.path(dir, "assessment.json"), warn = FALSE), collapse = "\n"),
    "(Supplement C of the article)", fixed = TRUE)
  # A relies-mainly comparison with factor 2 decided by its own tripled interval, and a contradiction.
  expect_message(check_fixture(claim_relies_mainly(imp, k = 1), imp, judgments = g0b_judged()), "\\(a versus b\\)")
  expect_message(suppressWarnings(check_fixture(claim_order(imp, "b", "a"), imp, judgments = g0b_judged())),
    "\\(b versus a\\) decides this claim")
  # Not with 1,000 rows, not for a comparison below .16 (a and c), not for an open comparison, not for a supported
  # comparison in an open content, and not when the pair is open under the default for a sparse learner.
  thousand = large(n = 1000L)
  expect_no_message(none <- check_fixture(claim_order(thousand, "a", "b"), thousand, judgments = g0b_judged()))
  expect_null(none$details$range_note)
  # Without a note, the report is unchanged and the assessment has no range note; without factors, it has no note on
  # predictors entered as categories either.
  plain = csdg_assess(none)
  expect_null(plain$range_note)
  expect_null(plain$category_note)
  expect_true(endsWith(plain$report, "it is established only after a test on new data (csdg_confirm())."))
  expect_no_message(check_fixture(claim_order(imp, "a", "c"), imp, judgments = g0b_judged()))
  near = large(fixture_centers())
  expect_no_message(check_fixture(claim_order(near, "a", "b"), near, judgments = g0b_judged()))
  centers = fixture_centers()
  centers[, "a"] = 0.60
  centers[, "b"] = c(0.20, 0.19, 0.21, 0.20)
  centers[, "c"] = c(0.30, 0.01, 0.59, 0.30)
  mixed = large(centers)
  expect_no_message(open_content <- check_fixture(claim_relies_mainly(mixed, k = 1), mixed, judgments = g0b_judged()))
  expect_identical(open_content$details$content$m1$comparisons[versus == "b", status], "supported")
  expect_identical(open_content$details$content$m1$status, "open")
  expect_no_message(check_fixture(claim_order(imp, "a", "b"), imp, judgments = g0b_judged(), dependence_scope = "all"))
  # Several decisive comparisons: one note with all of them.
  two = imp
  task = factor_task(n = 1200L)
  data = task$data()
  data$d = 0.6 * data$a + 0.8 * stats::rnorm(1200L)
  two$fits$task = mlr3::as_task_regr(data, target = "y", id = "factor_two")
  messages = testthat::capture_messages(two_chk <- check_fixture(claim_relies_mainly(two, k = 1), two,
    judgments = g0b_judged()))
  expect_length(messages, 1L)
  holding = two_chk$details$content$m1$comparisons[versus %in% c("b", "d"), holding_factor]
  expect_length(holding, 2L)
  expect_match(messages, sprintf(paste("Comparisons of two predictors with pairwise R^2 of at least .16 (a versus b and",
    "a versus d) decide this claim with n = 1,200 (holding factors %.2f and %.2f). The defaults"), holding[[1L]],
    holding[[2L]]), fixed = TRUE)
  expect_match(messages, paste("If a holding factor falls below the factor needed in a comparable simulation,",
    "treat that comparison as open. If no simulation is comparable, report that the comparison falls outside",
    "the calibrated range (Supplement C of the article)."), fixed = TRUE)
  # A claim about two learners: each comparison names its learner.
  centers = fixture_centers()
  centers[, "a"] = 0.60
  centers[, "b"] = c(0.20, 0.19, 0.21, 0.20)
  other = centers
  other[, "b"] = c(0.20, 0.185, 0.215, 0.20)
  pair = make_importance_fixture(centers = list(m1 = centers, m2 = other))
  pair$fits$task = factor_task(n = 1200L)
  pair$fits$n = 1200L
  both = suppressMessages(check_fixture(claim_order(pair, "a", "b", learners = c("m1", "m2")), pair,
    judgments = g0b_judged()))
  holding = c(both$details$content$m1$margins$holding_factor, both$details$content$m2$margins$holding_factor)
  expect_true(holding[[1L]] > holding[[2L]])
  expect_match(both$details$range_note, sprintf(paste("Comparisons of two predictors with pairwise R^2 of at least .16",
    "(a versus b for learner m1 and a versus b for learner m2) decide this claim with n = 1,200 (holding factors %.2f",
    "and %.2f)."), holding[[1L]], holding[[2L]]), fixed = TRUE)
  # A conditional comparison of the procedure that holds is named with the conditional PFI; with marginal_only = TRUE,
  # the procedure does not decide the claim.
  cond = make_importance_fixture(centers = list(m1 = centers), conditional = list(
    a = list(centers = c(0.50, 0.52, 0.48, 0.50)), b = list(centers = c(0.10, 0.12, 0.09, 0.10))))
  cond$fits$task = factor_task(n = 1200L)
  cond$fits$n = 1200L
  conditional = suppressMessages(check_fixture(claim_order(cond, "a", "b"), cond, judgments = g0b_judged()))
  ab = conditional$details$procedure$m1$comparisons[perturbation == "conditional" & comparison == "content"]
  expect_identical(ab$outcome, "holds")
  expect_identical(ab$tie_rule, "ratio")
  holding = c(conditional$details$content$m1$margins$holding_factor, ab$holding_factor)
  expect_match(conditional$details$range_note, sprintf(paste("(a versus b and a versus b with conditional PFI) decide",
    "this claim with n = 1,200 (holding factors %.2f and %.2f)."), holding[[1L]], holding[[2L]]), fixed = TRUE)
  marginal = suppressMessages(check_fixture(claim_order(cond, "a", "b", marginal_only = TRUE), cond,
    judgments = g0b_judged()))
  expect_match(marginal$details$range_note, "A comparison of two predictors with pairwise R^2 of at least .16 (a versus b)",
    fixed = TRUE)
  # More than three: the three with the smallest holding factors, in the order of the table; a minus twice c has the
  # standard error 0 and the holding factor Inf (all pairs with R^2 of about .25).
  set.seed(5)
  z = stats::rnorm(1200L)
  common = function() sqrt(0.5) * z + sqrt(0.5) * stats::rnorm(1200L)
  data = data.frame(a = common(), b = common(), c = common(), d = common())
  data$y = data$a + stats::rnorm(1200L)
  four = make_importance_fixture(centers = list(m1 = cbind(a = rep(0.60, 4L), b = c(0.50, 0.51, 0.49, 0.50),
    c = rep(0.05, 4L), d = c(0.02, 0.01, 0.03, 0.02))))
  four$fits$task = mlr3::as_task_regr(data, target = "y", id = "four")
  four$fits$n = 1200L
  many = suppressMessages(check_fixture(claim_relies_mainly(four, k = 2), four, judgments = g0b_judged()))
  tab = many$details$content$m1$comparisons
  expect_identical(paste(tab$predictor, tab$versus), c("a c", "a d", "b c", "b d"))
  expect_identical(tab$status, rep("supported", 4L))
  expect_true(all(tab$pair_r2 >= 0.16))
  expect_identical(tab$holding_factor[[1L]], Inf)
  expect_match(many$details$range_note, sprintf(paste("Comparisons of two predictors with pairwise R^2 of at least .16",
    "(a versus d, b versus c, b versus d, and 1 more) decide this claim with n = 1,200 (holding factors %.2f, %.2f,",
    "and %.2f, the three smallest). The defaults"), tab$holding_factor[[2L]], tab$holding_factor[[3L]],
    tab$holding_factor[[4L]]), fixed = TRUE)
  expect_identical(.csdg_holding_num(c(22.987, 1234.5, Inf, NA)), c("22.99", "1,234.50", "Inf", "NA"))
  # The test on new data reads the rows of the new task, and its report ends with the note.
  renamed = imp
  renamed$fits$data_hash = "new_data"
  expect_message(conf <- csdg_confirm(chk, renamed), "decides this claim with n = 1,200")
  expect_true(endsWith(conf$report, conf$check$details$range_note))
  expect_identical(conf$range_note, conf$check$details$range_note)
})

test_that("the pairwise R^2 is the larger R^2 of the two regressions on the complete cases of the pair", {
  set.seed(41)
  n = 300L
  x = stats::rnorm(n)
  g = factor(sample(c("p", "q", "r"), n, replace = TRUE))
  dat = data.frame(x = x, z = 0.5 * x + stats::rnorm(n), g = g, h = factor(ifelse(stats::runif(n) < 0.7, as.character(g),
    "s")), w = stats::rnorm(n), flag = x + stats::rnorm(n) > 0, constant = factor("only"))
  dat$x[1:20] = NA
  dat$g[15:30] = NA
  dat$w[100:150] = NA
  dat$y = stats::rnorm(n)
  task = mlr3::as_task_regr(dat, target = "y")
  pair_r2 = .csdg_pair_r2_function(list(fits = list(task = task)))
  r2 = function(y, x) summary(stats::lm(y ~ x))$r.squared
  indicators = function(f) lapply(levels(droplevels(f)), function(level) as.numeric(f == level))
  # Two numeric predictors: the rows in which both are observed (the missing values of w drop no rows).
  ok = stats::complete.cases(dat$x, dat$z)
  expect_equal(pair_r2("x", "z"), max(r2(dat$z[ok], dat$x[ok]), r2(dat$x[ok], dat$z[ok])))
  expect_identical(pair_r2("z", "x"), pair_r2("x", "z"))
  # A numeric predictor and a factor: the numeric on the indicator columns of the factor, and each indicator column
  # on the numeric; the largest of these R^2.
  ok = stats::complete.cases(dat$x, dat$g)
  expect_equal(pair_r2("x", "g"), max(r2(dat$x[ok], dat$g[ok]), vapply(indicators(dat$g[ok]),
    function(v) r2(v, dat$x[ok]), numeric(1L))))
  # Two factors: each indicator column of one on all indicator columns of the other.
  ok = stats::complete.cases(dat$g, dat$h)
  expect_equal(pair_r2("g", "h"), max(vapply(indicators(dat$g[ok]), function(v) r2(v, dat$h[ok]), numeric(1L)),
    vapply(indicators(dat$h[ok]), function(v) r2(v, dat$g[ok]), numeric(1L))))
  # A logical predictor is a factor with two levels; a factor with one level has no R^2.
  ok = stats::complete.cases(dat$x, dat$flag)
  expect_equal(pair_r2("x", "flag"), r2(dat$x[ok], dat$flag[ok]))
  expect_true(is.na(pair_r2("x", "constant")))
  # The test on new data computes the pairwise R^2 on the new task.
  imp = make_importance_fixture()
  imp$fits$task = factor_task()
  chk = check_fixture(claim_top_k(imp, k = 1), imp, judgments = g0b_judged())
  new_imp = make_importance_fixture(data_hash = "new_data")
  new_imp$fits$task = factor_task(seed = 22L)
  conf = csdg_confirm(chk, new_imp)
  expect_equal(chk$details$content$m1$comparisons[versus == "b", pair_r2], pair_r2_of(imp$fits$task, "a", "b"))
  expect_equal(conf$check$details$content$m1$comparisons[versus == "b", pair_r2],
    pair_r2_of(new_imp$fits$task, "a", "b"))
  expect_false(isTRUE(all.equal(pair_r2_of(imp$fits$task, "a", "b"), pair_r2_of(new_imp$fits$task, "a", "b"))))
})

# Two ordered items entered as categories (factors with five levels from a latent correlation of .55): their codes
# correlate .47, but the pairwise R^2 of the indicator columns is .12, below the cutoff .16. `categorical` names the
# predictors entered as factors; c and d are numeric unless named, and `items` makes them independent items as well.
ordered_items_task = function(n = 400L, seed = 1L, categorical = c("a", "b"), cuts = c(-1.5, -0.5, 0.5, 1.5),
                              items = FALSE) {
  set.seed(seed)
  z = stats::rnorm(n)
  code = function(v) cut(v, c(-Inf, cuts, Inf), labels = FALSE)
  dat = data.frame(a = code(z), b = code(0.55 * z + sqrt(1 - 0.55^2) * stats::rnorm(n)), c = stats::rnorm(n),
    d = stats::rnorm(n))
  if (items) {
    dat$c = code(dat$c)
    dat$d = code(0.3 * z + sqrt(1 - 0.09) * dat$d)
  }
  dat$y = stats::rnorm(n)
  for (j in categorical) dat[[j]] = factor(dat[[j]])
  mlr3::as_task_regr(dat, target = "y", id = "ordered_items")
}

test_that("a deciding comparison of two predictors entered as categories below the cutoff prints a note", {
  imp = make_importance_fixture()
  imp$fits$task = ordered_items_task()
  task_data = imp$fits$task$data()
  r2 = .csdg_pair_r2_function(imp)("a", "b")
  expect_lt(r2, 0.16)
  expect_gt(abs(stats::cor(as.integer(task_data$a), as.integer(task_data$b))), 0.40)
  # The order a > b is supported by its own doubled interval (400 rows, so no range note).
  messages = testthat::capture_messages(chk <- check_fixture(claim_order(imp, "a", "b"), imp,
    judgments = g0b_judged()))
  tab = chk$details$content$m1$comparisons
  expect_identical(tab$status, "supported")
  expect_identical(tab$se_factor, 2)
  expect_identical(tab$tie_rule, "")
  expect_length(messages, 1L)
  expect_identical(messages, paste0(paste("A comparison of two predictors entered as categories (a versus b;",
    "pairwise R^2 .12, below .16) decides this claim; for ordered items, this R^2 can run well below the squared",
    "correlation of their codes, and the cutoff was calibrated with continuous predictors. Entered as numeric scores,",
    "items correlated .40 or more fall under the tie rule and the factor 3."), "\n"))
  expect_identical(chk$details$category_note, sub("\n$", "", messages))
  expect_null(chk$details$range_note)
  # The note changes no status; the assessment stores it and ends its report with it, so that the printed and the
  # exported assessment carry it.
  res = csdg_assess(chk)
  expect_identical(res$assessment, "met")
  expect_identical(res$category_note, chk$details$category_note)
  expect_null(res$range_note)
  expect_true(endsWith(res$report, paste0(". ", chk$details$category_note)))
  expect_true(endsWith(res$report_body, chk$details$category_note))
  expect_identical(as.data.table(res)$report, res$report)
  printed = paste(utils::capture.output(print(res, width = 1000L)), collapse = "\n")
  expect_match(printed, chk$details$category_note, fixed = TRUE)
  dir = csdg_export_assessment(res, tempfile("category_note"), claim_log = FALSE)
  expect_identical(jsonlite::read_json(file.path(dir, "assessment.json"))$report, res$report)
  # Entered as numeric scores, the pair has R^2 = r^2 of at least .16: the tie rule decides the comparison (here open),
  # and no note is printed.
  numeric = make_importance_fixture()
  numeric$fits$task = ordered_items_task(categorical = character())
  expect_no_message(scores <- check_fixture(claim_order(numeric, "a", "b"), numeric, judgments = g0b_judged()))
  expect_identical(scores$details$content$m1$comparisons$tie_rule, "open")
  expect_null(scores$details$category_note)
  scores_res = csdg_assess(scores)
  expect_null(scores_res$category_note)
  expect_false(grepl("entered as categories", scores_res$report, fixed = TRUE))
  # A contradicted comparison decides as well.
  contradicted = suppressMessages(suppressWarnings(check_fixture(claim_order(imp, "b", "a"), imp,
    judgments = g0b_judged())))
  expect_identical(contradicted$details$content$m1$status, "contradicted")
  expect_match(contradicted$details$category_note, "(b versus a; pairwise R^2 .12, below .16) decides this claim",
    fixed = TRUE)
  # No note for an open content, for binary factors (exact R^2), or when one predictor is numeric.
  centers = fixture_centers()
  centers[, "b"] = c(0.27, 0.20, 0.34, 0.27)
  open_content = make_importance_fixture(centers = list(m1 = centers))
  open_content$fits$task = ordered_items_task()
  expect_no_message(open_chk <- check_fixture(claim_order(open_content, "a", "b"), open_content,
    judgments = g0b_judged()))
  expect_identical(open_chk$details$content$m1$status, "open")
  binary = make_importance_fixture()
  binary$fits$task = ordered_items_task(cuts = 0)
  expect_lt(.csdg_pair_r2_function(binary)("a", "b"), 0.16)
  expect_no_message(check_fixture(claim_order(binary, "a", "b"), binary, judgments = g0b_judged()))
  mixed = make_importance_fixture()
  mixed$fits$task = ordered_items_task(categorical = "a")
  expect_no_message(check_fixture(claim_order(mixed, "a", "c"), mixed, judgments = g0b_judged()))
  # A character predictor with three levels counts as categorical.
  chars = ordered_items_task(categorical = character(), cuts = c(-0.5, 0.5))$data()
  chars$a = c("low", "mid", "high")[chars$a]
  chars$b = c("low", "mid", "high")[chars$b]
  character_imp = make_importance_fixture()
  character_imp$fits$task = mlr3::as_task_regr(chars, target = "y", id = "character_items")
  expect_message(check_fixture(claim_order(character_imp, "a", "b"), character_imp, judgments = g0b_judged()),
    "entered as categories (a versus b; pairwise R^2", fixed = TRUE)
  # A relies-mainly claim names only its comparison with the other categorical predictor.
  centers = fixture_centers()
  centers[, "a"] = 0.60
  centers[, "b"] = c(0.20, 0.19, 0.21, 0.20)
  mainly = make_importance_fixture(centers = list(m1 = centers))
  mainly$fits$task = ordered_items_task()
  mainly_chk = suppressMessages(check_fixture(claim_relies_mainly(mainly, k = 1), mainly, judgments = g0b_judged()))
  expect_identical(mainly_chk$details$content$m1$status, "supported")
  expect_match(mainly_chk$details$category_note, "^A comparison of two predictors entered as categories \\(a versus b;")
  # Each pair is named once: for two learners and for the conditional comparison of the procedure.
  other = centers
  other[, "b"] = c(0.20, 0.185, 0.215, 0.20)
  two = make_importance_fixture(centers = list(m1 = centers, m2 = other))
  two$fits$task = ordered_items_task()
  two_chk = suppressMessages(check_fixture(claim_order(two, "a", "b", learners = c("m1", "m2")), two,
    judgments = g0b_judged()))
  expect_match(two_chk$details$category_note, "^A comparison of two predictors entered as categories \\(a versus b;")
  cond = make_importance_fixture(centers = list(m1 = centers), conditional = list(
    a = list(centers = c(0.50, 0.52, 0.48, 0.50)), b = list(centers = c(0.10, 0.12, 0.09, 0.10))))
  cond$fits$task = ordered_items_task()
  cond_chk = suppressMessages(check_fixture(claim_order(cond, "a", "b"), cond, judgments = g0b_judged()))
  expect_identical(cond_chk$details$procedure$m1$status, "supported")
  expect_match(cond_chk$details$category_note, "^A comparison of two predictors entered as categories \\(a versus b;")
  # More than three pairs: the three with the largest pairwise R^2, in the order of the table.
  four = make_importance_fixture()
  four$fits$task = ordered_items_task(categorical = c("a", "b", "c", "d"), items = TRUE)
  four_chk = suppressMessages(check_fixture(claim_top_k(four, k = 2), four, judgments = g0b_judged()))
  tab = four_chk$details$content$m1$comparisons
  expect_identical(paste(tab$predictor, tab$versus), c("a c", "a d", "b c", "b d"))
  expect_identical(tab$status, rep("supported", 4L))
  expect_identical(which.min(tab$pair_r2), 1L)
  expect_match(four_chk$details$category_note, sprintf(paste("Comparisons of two predictors entered as categories",
    "(a versus d, b versus c, b versus d, and 1 more; pairwise R^2 %s, the three largest, below .16) decide this",
    "claim; for ordered items, the pairwise R^2 can run well below the squared correlation of their codes"),
    .csdg_and(.csdg_r2_below(tab$pair_r2[2:4], 0.16))), fixed = TRUE)
  # Without the tie rule (scope "none"), the note names the factor 3; without a larger factor either, no rule reads the
  # pairwise R^2, and there is no note.
  expect_message(check_fixture(claim_order(imp, "a", "b"), imp, judgments = g0b_judged(), dependence_scope = "none"),
    "items correlated .40 or more fall under the factor 3.", fixed = TRUE)
  expect_no_message(check_fixture(claim_order(imp, "a", "b"), imp, judgments = g0b_judged(), dependence_scope = "none",
    se_factor_dependent = 2))
  # A cutoff set by the analyst sets the R^2 and the correlation of the note.
  expect_message(check_fixture(claim_order(imp, "a", "b"), imp, judgments = g0b_judged(), dependence_r2 = 0.25,
    se_factor_r2 = 0.25), "(a versus b; pairwise R^2 .12, below .25) decides this claim", fixed = TRUE)
  expect_message(check_fixture(claim_order(imp, "a", "b"), imp, judgments = g0b_judged(), dependence_r2 = 0.25,
    se_factor_r2 = 0.25), "items correlated .50 or more fall under the tie rule and the factor 3.", fixed = TRUE)
  # Values that would round up to the cutoff keep more decimals.
  expect_identical(.csdg_r2_below(c(0.157, 0.1599, 0.12, 0.004), 0.16), c(".157", ".1599", ".12", ".00"))
  # The test on new data computes the note on the new task.
  renamed = make_importance_fixture(data_hash = "new_data")
  renamed$fits$task = ordered_items_task(seed = 2L)
  conf = suppressMessages(csdg_confirm(chk, renamed))
  expect_match(conf$check$details$category_note, "(a versus b; pairwise R^2 ", fixed = TRUE)
  expect_identical(conf$category_note, conf$check$details$category_note)
  expect_true(endsWith(conf$report, conf$check$details$category_note))
  new_scores = make_importance_fixture(data_hash = "new_data")
  new_scores$fits$task = ordered_items_task(seed = 2L, categorical = character())
  expect_null(suppressMessages(csdg_confirm(scores, new_scores))$check$details$category_note)
})

test_that("with both notes, the report ends with the note on the calibrated range and then the category note", {
  # a and b entered as categories (pairwise R^2 below .16), c numeric with pairwise R^2 above .16 with a, 1,200 rows.
  centers = fixture_centers()
  centers[, "a"] = 0.60
  centers[, "b"] = c(0.20, 0.19, 0.21, 0.20)
  imp = make_importance_fixture(centers = list(m1 = centers))
  dat = ordered_items_task(n = 1200L)$data()
  set.seed(5)
  dat$c = as.integer(dat$a) + stats::rnorm(1200L)
  imp$fits$task = mlr3::as_task_regr(dat, target = "y", id = "both_notes")
  imp$fits$n = 1200L
  messages = testthat::capture_messages(chk <- check_fixture(claim_relies_mainly(imp, k = 1), imp,
    judgments = g0b_judged()))
  expect_identical(messages, paste0(c(chk$details$range_note, chk$details$category_note), "\n"))
  expect_match(chk$details$range_note, "(a versus c) decides this claim with n = 1,200", fixed = TRUE)
  expect_match(chk$details$category_note, "^A comparison of two predictors entered as categories \\(a versus b;")
  res = csdg_assess(chk)
  expect_identical(res$assessment, "met")
  notes = paste(chk$details$range_note, chk$details$category_note)
  expect_true(endsWith(res$report, paste0(". ", notes)))
  expect_true(endsWith(res$report_body, notes))
  printed = paste(utils::capture.output(print(res, width = 5000L)), collapse = "\n")
  expect_match(printed, notes, fixed = TRUE)
})

test_that("for LOCO, the note on predictors entered as categories names the factor 3", {
  skip_if_not_installed("mlr3learners")
  requireNamespace("mlr3learners", quietly = TRUE)
  set.seed(3)
  n = 600L
  z = stats::rnorm(n)
  code = function(v) cut(v, c(-Inf, -1.5, -0.5, 0.5, 1.5, Inf), labels = FALSE)
  dat = data.frame(a = code(z), b = code(0.55 * z + sqrt(1 - 0.55^2) * stats::rnorm(n)), c = stats::rnorm(n))
  dat$y = 1.5 * dat$a + 0.5 * dat$c + stats::rnorm(n)
  dat$a = factor(dat$a)
  dat$b = factor(dat$b)
  fits = csdg_fit(mlr3::as_task_regr(dat, target = "y", id = "loco_items"), list(lm = mlr3::lrn("regr.lm")),
    folds = 5L, measure = "regr.mse", seed = 1L)
  loco = csdg_loco(fits)
  messages = testthat::capture_messages(chk <- csdg_check(claim_order(loco, "a", "b"), loco,
    judgments = g0b_judged()))
  tab = chk$details$content$lm$comparisons
  expect_identical(tab$status, "supported")
  expect_lt(tab$pair_r2, 0.16)
  expect_length(messages, 1L)
  expect_match(messages, paste("Entered as numeric scores, items correlated .40 or more fall under the factor 3.",
    "\n", sep = ""), fixed = TRUE)
  expect_false(grepl("tie rule", messages, fixed = TRUE))
})

test_that("the measurement criterion of a construct claim states the article's defaults and the coverage rule", {
  imp = make_importance_fixture()
  claim = claim_relies_mainly(imp, k = 1, refers_to = "constructs")
  chk = check_fixture(claim, imp)
  criterion = chk$table[check == "measurement", criterion]
  for (text in c("one-factor model, WLSMV for ordinal items, with CFI of at least .95",
    "reliability of at least .70 for the form in which the items enter",
    "coefficient H for items entered separately and permuted jointly; a single item leaves G0b open",
    "measurement invariance with respect to the outcome (the items relate to it only through the construct)",
    "beyond 0.20 standard deviations of the item's latent response with its whole interval, Holm-adjusted across the",
    paste("A ranking of constructs also holds with factor-score predictors, which removes the learner's separate use",
      "of the items but not the scores' reliabilities or any noninvariance they inherit, so this criterion supports G0b",
      "only together with invariance with respect to the outcome."),
    "the claim is then not met without being shown false",
    # The construct row of the article's table of default criteria: the fallback baseline of the structure, the level
    # of invariance across groups, and the criterion for a continuous outcome.
    paste("and no residual correlation above .10; if it fails, a model with residual covariances that the item content",
      "documents (e.g., between reverse-keyed items) is the baseline, and if none fits, G0b is contradicted);"),
    paste("Invariance across groups: scalar (thresholds and intercepts) if the learner uses item levels (as with item",
      "responses as inputs) or if levels are compared; metric otherwise."),
    paste("Invariance with respect to the outcome is decided, for an outcome that forms groups, by the intercept and",
      "loading shifts of a multiple-group model; for a continuous outcome, the record states the criterion, such as",
      "the direct effects of the outcome on the items in a multiple-indicators, multiple-causes (MIMIC) model and, for",
      "loadings, its interaction with the factor (moderated nonlinear factor analysis; Bauer, 2017), per stated change",
      "of the outcome, against the same margin."))) {
    expect_match(criterion, text, fixed = TRUE)
  }
  # A contradicted judgment of G0b is the coverage rule: not met without being shown false.
  judged = check_fixture(claim, imp, judgments = csdg_judge("G0b", contradicted(),
    note = "An item shifts between the outcome classes by 0.51 SD beyond its factor level."))
  row = judged$table[check == "judgment" & gate == "G0b"]
  expect_match(row$criterion, "Defaults of the article for a construct", fixed = TRUE)
  expect_match(row$criterion, "A ranking of constructs also holds with factor-score predictors", fixed = TRUE)
  expect_match(row$observation, paste("Coverage rule for constructs (a conservative rule): the claim is not met",
    "without being shown false."), fixed = TRUE)
  res = csdg_assess(judged)
  expect_identical(res$assessment, "not_met")
  expect_match(res$report, "the claim is not met without being shown false", fixed = TRUE)
  expect_false(grepl("The evidence contradicts the claim", res$report, fixed = TRUE))
  # A claim about the variables keeps the plain criterion and report.
  plain = check_fixture(claim_relies_mainly(imp, k = 1), imp, judgments = csdg_judge("G0b", contradicted(),
    note = "The outcome was miscoded."))
  expect_false(grepl("construct", plain$table[check == "judgment", criterion], fixed = TRUE))
  expect_match(csdg_assess(plain)$report, "The evidence contradicts the claim", fixed = TRUE)
})
