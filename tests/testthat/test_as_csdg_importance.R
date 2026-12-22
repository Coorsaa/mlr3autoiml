skip_if_not_installed("xplainfi", "1.2.0")
skip_if_not_installed("rpart")

make_xplainfi_pfi = function(seed = 1L, resampling = mlr3::rsmp("cv", folds = 3L), ...) {
  set.seed(seed)
  x = data.frame(a = rnorm(90L), b = rnorm(90L), c = rnorm(90L))
  x$y = 2 * x$a + x$b + rnorm(90L)
  task = mlr3::as_task_regr(x, target = "y")
  pfi = xplainfi::PFI$new(task, mlr3::lrn("regr.rpart"), measure = mlr3::msr("regr.mse"),
    resampling = resampling, ...)
  pfi$compute(n_repeats = 3L)
  pfi
}

test_that("xplainfi scores retain every permutation and the repeated cross-validation design", {
  pfi = make_xplainfi_pfi(resampling = mlr3::rsmp("repeated_cv", folds = 3L, repeats = 2L))
  scores = pfi$scores()
  seed = .Random.seed
  imp = as_csdg_importance(pfi)
  expect_identical(.Random.seed, seed)
  expect_s3_class(imp, "CSDGImportance")
  expect_identical(imp$imported_from, "xplainfi::PFI")
  expect_identical(imp$repetitions, 3L)
  expect_identical(imp$seed, NA_integer_)
  expect_identical(imp$batch_size, NA_integer_)
  expect_identical(.csdg_resampling_shape(imp$fits), list(repetitions = 2L, folds = 3L))
  raw = imp$pfi[[1L]]$raw
  expect_equal(raw$importance, scores$regr.mse_post - scores$regr.mse_baseline)
  expect_equal(imp$performance$loss[raw$iteration], scores$regr.mse_baseline)
  expect_equal(imp$pfi[[1L]]$per_iteration$monte_carlo_se,
    scores[, .(se = stats::sd(importance) / sqrt(.N)), by = .(iter_rsmp, feature)]$se)
  means = pfi$importance()
  expect_equal(imp$summary$mean_importance, means$importance[match(imp$summary$features, means$feature)])
  expect_error(csdg_importance(imp, groups = list(ab = c("a", "b"))), "cannot be extended")
})

test_that("supplied fits must have the original data, loss, splits, and fold models", {
  pfi = make_xplainfi_pfi()
  fits = csdg_fit(mlr3::as_benchmark_result(pfi$resample_result), measure = pfi$measure)
  expect_identical(as_csdg_importance(pfi, fits)$fits, fits)
  wrong = fits
  wrong$loss = "rmse"
  expect_error(as_csdg_importance(pfi, wrong), "same loss")
  wrong = fits
  wrong$resamples[[1L]]$test_sets = rev(wrong$resamples[[1L]]$test_sets)
  expect_error(as_csdg_importance(pfi, wrong), "splits")
  wrong = fits
  wrong$resamples[[1L]]$models = rev(wrong$resamples[[1L]]$models)
  expect_error(as_csdg_importance(pfi, wrong), "fold models")
  expect_error(as_csdg_importance(make_xplainfi_pfi(2L), fits), "same data")
})

test_that("custom partitions work with binary log loss and require complementary splits", {
  task = mlr3::as_task_classif(droplevels(iris[1:100, ]), target = "Species")
  rows = task$row_ids
  tests = unname(split(rows, rows %% 3L))
  trains = lapply(tests, function(test) setdiff(rows, test))
  custom = function(train, test) mlr3::rsmp("custom")$instantiate(task, train_sets = train, test_sets = test)
  pfi = xplainfi::PFI$new(task, mlr3::lrn("classif.rpart", predict_type = "prob"),
    measure = mlr3::msr("classif.logloss"), resampling = custom(trains, tests), n_repeats = 2L)
  pfi$compute()
  imp = as_csdg_importance(pfi)
  expect_identical(imp$fits$resamples[[1L]]$test_sets, tests)
  expect_equal(imp$pfi[[1L]]$raw$permuted_loss, pfi$scores()$classif.logloss_post)
  expect_error(.csdg_check_import_splits(custom(trains[-1L], tests[-1L]), rows), "partition")
  expect_error(.csdg_check_import_splits(custom(c(trains, trains), c(tests, tests)), rows), "partition")
  trains[[1L]] = trains[[1L]][-1L]
  expect_error(.csdg_check_import_splits(custom(trains, tests), rows), "complement")
})

test_that("summaries, incompatible estimands, and incomplete or altered predictions are rejected", {
  pfi = make_xplainfi_pfi()
  expect_error(as_csdg_importance(pfi$importance()), "PFI")
  expect_error(as_csdg_importance(make_xplainfi_pfi(relation = "ratio")), "difference")
  expect_error(as_csdg_importance(make_xplainfi_pfi(features = "a")), "individual predictors")
  fits = as_csdg_importance(pfi)$fits
  preds = data.table::copy(pfi$predictions)
  pfi$predictions = preds[-1L]
  expect_error(as_csdg_importance(pfi, fits), "complete grid")
  pfi$predictions = data.table::copy(preds)
  pfi$predictions$prediction[[1L]] = preds$prediction[[which(preds$iter_rsmp == 2L)[1L]]]
  expect_error(as_csdg_importance(pfi, fits), "held-out rows")
  pfi$predictions$prediction[[1L]] = preds$prediction[[2L]]
  expect_error(as_csdg_importance(pfi, fits), "Permuted losses")
  pfi$predictions = NULL
  expect_error(as_csdg_importance(pfi), "compute")
})

test_that("an imported check is tested on a second import without assuming a permutation seed", {
  imp = as_csdg_importance(make_xplainfi_pfi())
  chk = csdg_check(claim_top_k(imp, k = 1L), imp)
  expect_identical(chk$source$imported_from, "xplainfi::PFI")
  new = as_csdg_importance(make_xplainfi_pfi(2L))
  expect_error(csdg_confirm(chk, imp), "same data")
  expect_error(csdg_confirm(chk, new$fits$task), "as_csdg_importance")
  expect_error(csdg_confirm(chk, csdg_importance(new$fits, repetitions = 3L)), "same PFI implementation")
  confirmed = csdg_confirm(chk, new)
  expect_s3_class(confirmed, "CSDGAssessment")
  expect_identical(confirmed$check$origin, "independently_confirmed")
})
