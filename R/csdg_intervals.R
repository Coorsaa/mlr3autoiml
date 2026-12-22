#' Corrected resampled t interval for a learner-level mean
#'
#' @description
#' Computes the corrected resampled t interval of Nadeau and Bengio (2003) for the mean of a learner-level quantity
#' over K cross-validation folds, such as the per-fold PFI of an item or the per-fold difference between the PFI of
#' two items. Molnar et al. (2023) recommend this correction for learner PFI.
#' The spread across folds understates the uncertainty of a learner average, because the fits share training data;
#' the correction inflates the variance of the mean:
#' \deqn{\hat\sigma^2_{corr} = (1/K + n_{test}/n_{train})\, s^2,}
#' where \eqn{s^2} is the sample variance of the K per-fold values (denominator K - 1).
#' The interval uses the t distribution with K - 1 degrees of freedom.
#'
#' With r repetitions of K-fold cross-validation (`folds = K`; Bouckaert and Frank, 2004), the estimate is the mean of
#' all r K values, \eqn{s^2} is their sample variance, and the t quantile keeps K - 1 degrees of freedom.
#' Repetitions reduce the noise of the split but reuse the same observations, so the variance keeps the factor 1/K of
#' a single cross-validation: \eqn{(1/K + n_{test}/n_{train})\, s^2} (`variance = "k"`, the default).
#' `variance = "bouckaert_frank"` gives the variance \eqn{(1/(r K) + n_{test}/n_{train})\, s^2} of Bouckaert and
#' Frank (2004), which credits the repetitions and is more lenient; with one repetition the two agree.
#'
#' `se_factor` (f) multiplies the corrected standard error before the interval is formed:
#' \eqn{\bar v \pm t f \hat\sigma_{corr}}, with \eqn{\bar v} the mean of the values and t the t quantile.
#' With K-fold cross-validation the corrected interval is still too lenient, so [csdg_check()] doubles its standard
#' error (`se_factor = 2`) for every property that hinges on such an interval and triples it (`se_factor_dependent =
#' 3`) for a difference between two predictors that predict each other with \eqn{R^2} of at least .16
#' (`se_factor_r2`), the interval rule of the article (Step 4).
#' In the article's simulations (Supplement C), the doubled interval held for uncorrelated predictors (XGBoost, the
#' random forest, and the lasso) and was at the nominal rate within Monte Carlo error at a correlation of .3 (least
#' squares); the factor 3 and the cutoff .16 were set in designs with correlation .5 at n = 1,000.
#' Within correlated pairs, the factor needed grew with n, so the tie rule of [csdg_check()] decides the comparisons of
#' such pairs without a ratio margin of at least 2 (order, top-k, and a relies-mainly claim with a factor below 2) by
#' two mirrored contrasts with factor 2 and the standard error tripled.
#' Exactly one contrast must pass, and its favored predictor must have higher, positive mean PFI.
#' A revised claim of equivalence remains open.
#' The default here, `se_factor = 1`, gives the corrected interval itself, reported descriptively.
#' When error control matters, the claim needs new data.
#'
#' @param values Numeric vector of per-fold values (length K >= 2, finite), or a result of [csdg_fold_pfi()]. For a
#'   PFI result, supply `feature_group`; the per-fold values are then the fold importance of that group, minus
#'   `factor` times the fold importance of the group `minus` if given.
#' @param n_train,n_test Numbers of training and test observations per fold: scalars or vectors of the length of
#'   `values`. Vectors are summarized by the ratio of their means. For a PFI result, `n_test` defaults to the fold
#'   sizes stored in it (`n_assessment`); `n_train` must be supplied.
#' @param level Confidence level.
#' @param alternative `"two.sided"`, `"greater"` (lower limit only), or `"less"` (upper limit only).
#' @param feature_group,minus,factor Used only when `values` is a [csdg_fold_pfi()] result.
#' @param se_factor Factor (at least 1) by which the corrected standard error is multiplied for the interval;
#'   [csdg_check()] uses 2, and 3 for a difference between two predictors that predict each other with \eqn{R^2} of
#'   at least .16.
#' @param folds For repeated cross-validation: the number of folds K per repetition, when `values` holds the r K
#'   values of r repetitions (the length of `values` must be a multiple of `folds`); the t quantile then has K - 1
#'   degrees of freedom. `NULL` (default) treats the values as one repetition, with as many folds as values; for a
#'   [csdg_fold_pfi()] result with several repetitions, it defaults to the number of folds stored in it.
#' @param variance For repeated cross-validation: `"k"` or `"bouckaert_frank"` (see Description); `NULL` (default)
#'   uses `"k"`, the variance of [csdg_check()].
#'
#' @return A one-row `data.table` with `estimate` (mean of the values), `se` (corrected standard error, before
#'   `se_factor` is applied), `lower`, `upper` (`estimate` minus and plus the t quantile times `se_factor` times
#'   `se`), `df`, `K` (the number of values), `level`, `alternative`, `se_factor`, `folds` (per repetition),
#'   `repetitions`, `variance` (the variance used for repeated cross-validation), `se_uncorrected`
#'   (\eqn{s/\sqrt{K}}), `correction_factor` (the ratio of the corrected to the uncorrected variance,
#'   \eqn{1 + K n_{test}/n_{train}} for one repetition), `n_train`, and `n_test`; the attribute `note` states how to
#'   report the interval. If all values are equal, `se` is 0 and the interval is degenerate.
#' @references
#' Bouckaert, R. R., and Frank, E. (2004). Evaluating the replicability of significance tests for comparing learning
#' algorithms. In Advances in Knowledge Discovery and Data Mining (PAKDD 2004), Lecture Notes in Computer Science,
#' vol. 3056 (pp. 3-12). Springer.
#'
#' Nadeau, C., and Bengio, Y. (2003). Inference for the generalization error. Machine Learning, 52, 239-281.
#'
#' Molnar, C., Freiesleben, T., König, G., Herbinger, J., Reisinger, T., Casalicchio, G., Wright, M. N., and
#' Bischl, B. (2023). Relating the partial dependence plot and permutation feature importance to the data generating
#' process. In World Conference on Explainable Artificial Intelligence (pp. 456-479). Springer.
#' @examples
#' csdg_learner_pfi_interval(c(0.030, 0.034, 0.028, 0.036, 0.032), n_train = 800, n_test = 200)
#' # The interval that csdg_check() uses, with the standard error doubled
#' csdg_learner_pfi_interval(c(0.030, 0.034, 0.028, 0.036, 0.032), n_train = 800, n_test = 200,
#'   se_factor = 2)
#' # For a difference between two predictors with R^2 of at least .16 on each other, tripled
#' csdg_learner_pfi_interval(c(0.010, 0.014, 0.008, 0.016, 0.012), n_train = 800, n_test = 200,
#'   se_factor = 3)
#' # Two repetitions of 5-fold cross-validation: mean of the 10 values, t with 4 degrees of freedom
#' csdg_learner_pfi_interval(c(0.030, 0.034, 0.028, 0.036, 0.032, 0.031, 0.035, 0.029, 0.033, 0.030),
#'   n_train = 800, n_test = 200, folds = 5)
#' @export
csdg_learner_pfi_interval = function(values, n_train = NULL, n_test = NULL, level = 0.95,
                                     alternative = c("two.sided", "greater", "less"),
                                     feature_group = NULL, minus = NULL, factor = 1, se_factor = 1, folds = NULL,
                                     variance = NULL) {
  alternative = match.arg(alternative)
  variance = variance %||% .csdg_repeated_cv_variance()
  assert_choice(variance, .csdg_repeated_cv_variances, .var.name = "variance")
  if (is.list(values) && !is.null(values$per_iteration)) {
    extracted = .csdg_pfi_fold_values(values, feature_group, minus, factor)
    values = extracted$values
    n_train = n_train %||% extracted$n_train
    n_test = n_test %||% extracted$n_test
    folds = folds %||% extracted$folds
  }
  assert_numeric(values, finite = TRUE, any.missing = FALSE, min.len = 2L, .var.name = "values")
  if (is.null(n_train) || is.null(n_test)) {
    .csdg_stop("Supply `n_train` and `n_test`, the training and test sizes of the folds.")
  }
  k = length(values)
  assert_numeric(n_train, lower = 0, finite = TRUE, any.missing = FALSE, min.len = 1L, .var.name = "n_train")
  assert_numeric(n_test, lower = 0, finite = TRUE, any.missing = FALSE, min.len = 1L, .var.name = "n_test")
  for (name in c("n_train", "n_test")) {
    value = get(name)
    if (!length(value) %in% c(1L, k) || any(value <= 0)) {
      .csdg_stop("`%s` must be positive, with length 1 or %d.", name, k)
    }
  }
  assert_number(level, lower = 0, upper = 1, .var.name = "level")
  if (level <= 0 || level >= 1) .csdg_stop("`level` must lie strictly between 0 and 1.")
  assert_number(se_factor, lower = 1, finite = TRUE, .var.name = "se_factor")
  assert_int(folds, lower = 2L, null.ok = TRUE, .var.name = "folds")
  folds = as.integer(folds %||% k)
  if (k %% folds != 0L) {
    .csdg_stop("The %d values are not r repetitions of %d folds; `folds` must divide their number.", k, folds)
  }
  ratio = mean(n_test) / mean(n_train)
  estimate = mean(values)
  s2 = stats::var(values)
  if (!is.finite(s2)) .csdg_stop("The variance of `values` is not finite.")
  se = sqrt(.csdg_corrected_variance(s2, n_values = k, folds = folds, ratio = ratio, variance = variance))
  df = folds - 1L
  q = switch(alternative,
    two.sided = stats::qt(1 - (1 - level) / 2, df),
    stats::qt(level, df)
  )
  lower = if (identical(alternative, "less")) -Inf else estimate - q * se_factor * se
  upper = if (identical(alternative, "greater")) Inf else estimate + q * se_factor * se
  out = data.table(
    estimate = estimate,
    se = se,
    lower = lower,
    upper = upper,
    df = df,
    K = k,
    level = level,
    alternative = alternative,
    se_factor = se_factor,
    folds = folds,
    repetitions = k %/% folds,
    variance = variance,
    se_uncorrected = sqrt(s2 / k),
    correction_factor = k * .csdg_corrected_variance(1, n_values = k, folds = folds, ratio = ratio,
      variance = variance),
    n_train = mean(n_train),
    n_test = mean(n_test)
  )
  data.table::setattr(out, "note", if (se_factor == 1) {
    paste("Reported descriptively; with K-fold cross-validation the corrected interval is still too lenient, so",
      "csdg_check() doubles its standard error (se_factor = 2) for a property that hinges on it, and triples it for a",
      "difference between two predictors that predict each other with R^2 of at least .16 (se_factor_dependent = 3).")
  } else {
    sprintf(paste("Corrected interval with the standard error multiplied by %s; a property that hinges on it is",
      "open unless the interval lies beyond the smallest relevant difference."), format(se_factor))
  })
  out[]
}

# Variance of the mean in the corrected interval with repeated cross-validation; the default is set here. "k" (the
# default) keeps the factor 1/K of a single cross-validation, (1/K + n_test/n_train) s^2, because the repetitions
# reuse the same observations; "bouckaert_frank" credits the r repetitions, (1/(r K) + n_test/n_train) s^2, which is
# more lenient. With one repetition (r K = K values), both are the variance of Nadeau and Bengio (2003).
.csdg_repeated_cv_variances = c("k", "bouckaert_frank")
.csdg_repeated_cv_variance = function() "k"

# The corrected variance of the mean of `n_values` fold values from r = n_values / folds repetitions of `folds`-fold
# cross-validation; `s2` is the sample variance of all values and `ratio` is n_test / n_train.
.csdg_corrected_variance = function(s2, n_values, folds, ratio, variance = .csdg_repeated_cv_variance()) {
  credited = switch(variance, bouckaert_frank = n_values, k = folds,
    .csdg_stop("Unknown variance `%s` for repeated cross-validation.", variance))
  (1 / credited + ratio) * s2
}

.csdg_pfi_fold_values = function(pfi, feature_group, minus = NULL, factor = 1) {
  assert_string(feature_group, min.chars = 1L, .var.name = "feature_group")
  assert_string(minus, min.chars = 1L, null.ok = TRUE, .var.name = "minus")
  assert_number(factor, finite = TRUE, .var.name = "factor")
  tab = data.table::as.data.table(pfi$per_iteration)
  groups = unique(tab$feature_group)
  for (group in c(feature_group, minus)) {
    if (!group %in% groups) .csdg_stop("Feature group `%s` is not in the PFI result.", group)
  }
  first_rows = which(tab$feature_group == feature_group)
  first = tab[first_rows]
  first = first[order(first$iteration)]
  values = first$importance
  if (!is.null(minus)) {
    second_rows = which(tab$feature_group == minus)
    second = tab[second_rows]
    second = second[order(second$iteration)]
    if (!identical(first$iteration, second$iteration)) {
      .csdg_stop("The two feature groups do not cover the same folds.")
    }
    values = values - factor * second$importance
  }
  # Repeated cross-validation: the number of folds per repetition sets the degrees of freedom.
  repeated = all(c("repetition", "fold") %in% names(first)) && data.table::uniqueN(first$repetition) > 1L
  list(values = values, n_train = NULL, n_test = first$n_assessment,
    folds = if (repeated) data.table::uniqueN(first$fold))
}

#' Monte Carlo error of a difference between two PFI means
#'
#' @description
#' Applies the requirement of Step 4 of the article that a difference between importance values exceed the Monte
#' Carlo error of the permutation draws: an absolute difference between two permutation means is beyond the error due
#' to random permutation if it exceeds the .975 quantile (for `level = 0.95`) of the t distribution with R - 1 degrees
#' of freedom times its Monte Carlo standard error, where R is the number of permutations. This requirement screens
#' out permutation noise, not sampling uncertainty. The article's Monte Carlo rule, which sets the number of
#' permutations, is the argument `mc_precision` of [csdg_check()].
#'
#' By default the repetitions of the two feature groups are treated as independent, as in [csdg_fold_pfi()], which
#' draws the permutations of each feature group with its own seed:
#' \eqn{se = \sqrt{var(x)/R_x + var(y)/R_y}} with \eqn{\min(R_x, R_y) - 1} degrees of freedom.
#' With `paired = TRUE` (or `y = NULL`, when `x` holds the per-repetition differences), \eqn{se = sd(d)/\sqrt{R}}
#' with R - 1 degrees of freedom.
#'
#' @param x Per-repetition importance values of the first feature group in one fold, or the per-repetition
#'   differences if `y` is `NULL`. Alternatively, a [csdg_fold_pfi()] result; then `y` and `z` name the two feature
#'   groups (see Examples), and one row per fold is returned.
#' @param y Per-repetition importance values of the second feature group (same fold), or `NULL`. When `x` is a
#'   [csdg_fold_pfi()] result, the name of the first feature group.
#' @param z Only when `x` is a [csdg_fold_pfi()] result: the name of the second feature group.
#' @param level Level of the quantile (0.95 uses the .975 quantile).
#' @param paired Whether `x` and `y` come from the same permutations.
#' @param iteration Optional folds (resampling iterations) to keep when `x` is a [csdg_fold_pfi()] result.
#'
#' @return A `data.table` with `estimate`, `se`, `df`, `threshold` (quantile times `se`),
#'   `beyond_monte_carlo_error` (`abs(estimate) > threshold`), `level`, `paired`, `n_x`, and `n_y`; for a PFI result
#'   also `iteration`, `first`, and `second`.
#' @examples
#' csdg_pfi_mc_difference(c(2.00, 2.02, 1.98, 2.01, 1.99), c(0, 0.01, -0.01, 0.005, -0.005))
#' csdg_pfi_mc_difference(c(0.003, 0.001, 0.002, 0.004, 0.000))
#' @export
csdg_pfi_mc_difference = function(x, y = NULL, z = NULL, level = 0.95, paired = FALSE, iteration = NULL) {
  if (is.list(x) && !is.null(x$raw)) {
    return(.csdg_pfi_mc_difference_pfi(x, first = y, second = z, level = level, iteration = iteration))
  }
  assert_numeric(x, finite = TRUE, any.missing = FALSE, min.len = 2L, .var.name = "x")
  assert_numeric(y, finite = TRUE, any.missing = FALSE, min.len = 2L, null.ok = TRUE, .var.name = "y")
  assert_flag(paired, .var.name = "paired")
  assert_number(level, lower = 0, upper = 1, .var.name = "level")
  if (level <= 0 || level >= 1) .csdg_stop("`level` must lie strictly between 0 and 1.")
  if (is.null(y) || paired) {
    d = if (is.null(y)) x else {
      if (length(x) != length(y)) .csdg_stop("Paired repetitions require `x` and `y` of equal length.")
      x - y
    }
    estimate = mean(d)
    se = stats::sd(d) / sqrt(length(d))
    df = length(d) - 1L
    paired = TRUE
    n_y = if (is.null(y)) NA_integer_ else length(y)
  } else {
    estimate = mean(x) - mean(y)
    se = sqrt(stats::var(x) / length(x) + stats::var(y) / length(y))
    df = min(length(x), length(y)) - 1L
    n_y = length(y)
  }
  threshold = stats::qt(1 - (1 - level) / 2, df) * se
  data.table(
    estimate = estimate,
    se = se,
    df = as.integer(df),
    threshold = threshold,
    beyond_monte_carlo_error = abs(estimate) > threshold,
    level = level,
    paired = paired,
    n_x = length(x),
    n_y = as.integer(n_y)
  )
}

.csdg_pfi_mc_difference_pfi = function(pfi, first, second, level, iteration = NULL) {
  assert_string(first, min.chars = 1L, .var.name = "y (first feature group)")
  assert_string(second, min.chars = 1L, .var.name = "z (second feature group)")
  raw = data.table::as.data.table(pfi$raw)
  for (group in c(first, second)) {
    if (!group %in% raw$feature_group) .csdg_stop("Feature group `%s` is not in the PFI result.", group)
  }
  iterations = sort(unique(raw$iteration))
  if (!is.null(iteration)) iterations = intersect(iterations, iteration)
  rows = lapply(iterations, function(i) {
    a = raw$importance[raw$iteration == i & raw$feature_group == first]
    b = raw$importance[raw$iteration == i & raw$feature_group == second]
    out = csdg_pfi_mc_difference(a, b, level = level)
    out[, `:=`(iteration = as.integer(i), first = first, second = second)]
    data.table::setcolorder(out, c("iteration", "first", "second"))
    out
  })
  data.table::rbindlist(rows)
}
