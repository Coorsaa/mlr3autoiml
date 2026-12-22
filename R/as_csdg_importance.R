#' Use held-out permutation importance computed by xplainfi
#'
#' @description
#' Import the loss increase for each predictor, fold, and permutation from a completed [xplainfi::PFI] analysis.
#' The stored fold models and test predictions are reused.
#' Only the model without predictors needs fitting when `fits` is omitted.
#'
#' @param pfi An [xplainfi::PFI] object after `$compute()` with stored models, predictions, and task data.
#'   Use marginal permutations of all individual predictors, `relation = "difference"`, and at least two
#'   permutations per predictor and fold.
#'   Use cross-validation, repeated cross-validation, or a custom partition into complementary training and
#'   test sets, and an unweighted loss supported by [csdg_fit()].
#' @param fits Optional [csdg_fit()] result for the same single learner, models, data, splits, and measure.
#'   For example, use `csdg_fit(mlr3::as_benchmark_result(pfi$resample_result), measure = pfi$measure)`.
#'
#' @details
#' Load xplainfi before creating the mlr3 task so that all column roles used by pipeline operators are registered.
#' Pass the original object unchanged.
#' A ranking or a table of fold means omits the individual permutations needed to assess Monte Carlo error.
#' The importer checks the scores against the stored predictions and aligns them with the test rows of each fold.
#' It cannot reconstruct the random draws or detect every change to a saved object.
#' Grouped and conditional results require separate analyses with [csdg_importance()].
#'
#' The imported object records `imported_from = "xplainfi::PFI"`.
#' The permutation seed and the native prediction batch size are unknown.
#' To change the number of permutations, rerun xplainfi and import the new result.
#' For a fresh native analysis use `csdg_importance(imp$fits, ...)`.
#' For [csdg_confirm()], import the same type of PFI computed on the new sample.
#'
#' @return A single-learner `CSDGImportance` object for the claim constructors and [csdg_check()].
#' @seealso [csdg_importance()], [claim_order()], [csdg_assess()]
#' @examples
#' if (requireNamespace("xplainfi", quietly = TRUE) && requireNamespace("rpart", quietly = TRUE)) {
#'   library(xplainfi)
#'   set.seed(1)
#'   task = mlr3::as_task_regr(mtcars[, c("mpg", "wt", "hp", "qsec")], target = "mpg")
#'   pfi = xplainfi::PFI$new(task, mlr3::lrn("regr.rpart"), measure = mlr3::msr("regr.mse"),
#'     resampling = mlr3::rsmp("cv", folds = 3L), n_repeats = 5L)
#'   pfi$compute()
#'   imp = as_csdg_importance(pfi)
#'   csdg_assess(csdg_check(claim_top_k(imp, k = 1L), imp))
#' }
#' @export
as_csdg_importance = function(pfi, fits = NULL) {
  assert_class(pfi, "PFI")
  if (!is.null(fits)) assert_class(fits, "CSDGFits")
  if (!requireNamespace("xplainfi", quietly = TRUE)) .csdg_stop("Install xplainfi to import its PFI results.")
  rr = pfi$resample_result
  if (!inherits(rr, "ResampleResult") || is.null(rr$task$backend) || is.null(pfi$predictions)) {
    .csdg_stop("Run pfi$compute() with stored models and task data before importing.")
  }
  .csdg_check_import_splits(rr$resampling, rr$task$row_ids)
  if (!identical(pfi$param_set$values$relation, "difference") ||
      !inherits(pfi$sampler, "MarginalPermutationSampler") || !is.null(pfi$groups) ||
      !setequal(pfi$features, rr$task$feature_names)) {
    .csdg_stop("Use marginal PFI with relation = 'difference' for all individual predictors, without groups.")
  }
  if (!identical(pfi$task$hash, rr$task$hash) || !identical(pfi$sampler$task$hash, rr$task$hash) ||
      !identical(pfi$resampling$hash, rr$resampling$hash) ||
      !identical(.csdg_learner_spec(pfi$learner), .csdg_learner_spec(rr$learner))) {
    .csdg_stop("The PFI task, sampler, splits, or learner differ from the stored resampling result.")
  }
  measure = .csdg_resolve_measure(pfi$measure, rr$task$task_type)
  if (length(rr$task$col_roles$weights_measure) ||
      !identical(pfi$measure$hash, mlr3::msr(pfi$measure$id)$hash)) {
    .csdg_stop("Use an unweighted standard mlr3 loss for imported PFI.")
  }
  if (is.null(fits)) {
    seed = .csdg_diagnostic_random_seed()
    on.exit(.csdg_diagnostic_restore_random_seed(seed), add = TRUE)
    fits = csdg_fit(mlr3::as_benchmark_result(rr), measure = pfi$measure)
  } else {
    .csdg_check_import_fits(fits, rr, measure)
  }
  # Keep mlr3's scoring convention, including log loss at probabilities of zero or one.
  id = fits$measure$id
  scores = fits$resamples[[1L]]$fold_scores
  losses = data.table(learner = names(fits$resamples), iteration = scores$iteration, loss = scores[[id]],
    loss_baseline = fits$baseline$fold_scores[[id]])
  raw = .csdg_import_scores(pfi, fits, losses)
  repetitions = max(raw$permutation_repetition)
  result = .csdg_summarize_fold_pfi(raw, list(type = "marginal permutation", within_strata = FALSE,
    cluster_aware = FALSE, repetitions = repetitions, loss = fits$loss))
  imp = .csdg_new_importance(fits, loss = fits$loss, repetitions = repetitions, batch_size = NA_integer_,
    seed = NA_integer_, groups = NULL, strata_features = NULL, strata_definition = NULL,
    pfi = stats::setNames(list(result), names(fits$resamples)), conditional = NULL, losses = losses)
  imp$imported_from = "xplainfi::PFI"
  imp
}

.csdg_check_import_splits = function(rs, rows) {
  if (!inherits(rs, c("ResamplingCV", "ResamplingRepeatedCV", "ResamplingCustom")) || rs$iters < 2L) {
    .csdg_stop("Use cross-validation, repeated cross-validation, or a custom partition for learner PFI.")
  }
  tests = lapply(seq_len(rs$iters), rs$test_set)
  if (any(lengths(tests) < 2L)) .csdg_stop("Each test fold must have at least two rows to permute.")
  if (!inherits(rs, "ResamplingCustom")) return(invisible(TRUE))
  held_out = unlist(tests, use.names = FALSE)
  if (anyDuplicated(held_out) || !setequal(held_out, rows)) {
    .csdg_stop("Custom test folds must partition all rows exactly once.")
  }
  for (i in seq_along(tests)) {
    train = rs$train_set(i)
    if (anyDuplicated(train) || !setequal(train, setdiff(rows, tests[[i]]))) {
      .csdg_stop("Each custom training set must be the complement of its test fold.")
    }
  }
}

.csdg_check_import_fits = function(fits, rr, measure) {
  .csdg_check_fits(fits)
  if (length(fits$resamples) != 1L || !identical(fits$task$hash, rr$task$hash) ||
      !identical(fits$data_hash, .hash_object(rr$task$data())) ||
      !identical(fits$loss, measure$loss) || !identical(fits$measure$hash, measure$measure$hash)) {
    .csdg_stop("Supply fits for one learner on the same data with the same loss.")
  }
  res = fits$resamples[[1L]]
  rs = rr$resampling
  if (!identical(fits$resampling$hash, rs$hash) || !identical(res$train_sets, fits$baseline$train_sets) ||
      !identical(res$test_sets, fits$baseline$test_sets) ||
      !identical(res$train_sets, lapply(seq_len(rs$iters), rs$train_set)) ||
      !identical(res$test_sets, lapply(seq_len(rs$iters), rs$test_set))) {
    .csdg_stop("The training and test splits must match the PFI resampling result.")
  }
  models = function(learners) lapply(learners, function(l) l$model)
  if (!identical(fits$learner_specs[[1L]], .csdg_learner_spec(rr$learner)) ||
      !identical(models(res$models), models(rr$learners))) {
    .csdg_stop("The learner specification and stored fold models must match the PFI resampling result.")
  }
}

.csdg_import_scores = function(pfi, fits, losses) {
  s = pfi$scores()
  pred = pfi$predictions
  keys = c("feature", "iter_rsmp", "iter_repeat")
  cols = paste0(fits$measure$id, c("_baseline", "_post"))
  if (!all(c(keys, cols, "importance") %in% names(s)) || !all(c(keys, "prediction") %in% names(pred))) {
    .csdg_stop("The PFI object lacks per-permutation scores or predictions.")
  }
  # compute() can override n_repeats without changing the PFI constructor settings.
  n = nrow(s) / (fits$K * length(fits$features))
  if (n < 2L || n != as.integer(n) || !is.numeric(s$iter_rsmp) || !is.numeric(s$iter_repeat) ||
      !setequal(s$feature, fits$features) ||
      !setequal(s$iter_rsmp, seq_len(fits$K)) || !setequal(s$iter_repeat, seq_len(n)) ||
      anyDuplicated(s, by = keys) || nrow(pred) != nrow(s) || anyDuplicated(pred, by = keys)) {
    .csdg_stop("Expected a complete grid of scores and predictions with at least two permutations per fold and item.")
  }
  ix = pred[s, on = keys, which = TRUE]
  if (anyNA(ix)) .csdg_stop("The PFI predictions do not match the score rows.")
  k = s$iter_rsmp
  baseline = s[[cols[1L]]]
  post = s[[cols[2L]]]
  same = function(x, y) length(x) == length(y) && all(is.finite(y)) && all(abs(x - y) <= 1e-10 * pmax(1, abs(y)))
  if (!all(is.finite(c(baseline, post, s$importance, losses$loss_baseline))) ||
      !same(baseline, losses$loss[match(k, losses$iteration)]) || !same(post - baseline, s$importance)) {
    .csdg_stop("The PFI scores must be finite loss differences with the original held-out losses as baseline.")
  }
  res = fits$resamples[[1L]]
  truth = lapply(res$test_sets, function(rows) fits$task$truth(rows = rows))
  checked = vapply(seq_along(ix), function(i) {
    p = pred$prediction[[ix[i]]]
    fold = k[i]
    if (!identical(p$row_ids, res$test_sets[[fold]]) || !identical(p$truth, truth[[fold]])) {
      .csdg_stop("The PFI predictions must use the original held-out rows and outcomes.")
    }
    p$score(measures = fits$measure)[[fits$measure$id]]
  }, numeric(1L))
  if (!same(post, checked)) .csdg_stop("Permuted losses disagree with the stored PFI predictions.")
  data.table(iteration = k, repetition = res$fold_scores$repetition[k], fold = res$fold_scores$fold[k],
    feature_group = s$feature, features = s$feature, permutation_repetition = s$iter_repeat,
    n_assessment = fits$n_test[k], loss = fits$loss, baseline_loss = baseline, permuted_loss = post,
    importance = s$importance)
}
