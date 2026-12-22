swapped_centers = function() {
  m = fixture_centers()
  m[, c("b", "c")] = m[, c("c", "b")]
  m
}

test_that("a claim over all learners requires the result for each (G6a)", {
  imp = make_importance_fixture(centers = list(m1 = fixture_centers(), m2 = swapped_centers()))
  chk = check_fixture(claim_relies_mainly(imp, k = 2, factor = 2, learners = c("m1", "m2")), imp)
  expect_identical(chk$table[gate == "G6a" & learner == "m2" & check == "content", status], "contradicted")
  expect_identical(chk$table[gate == "G6a" & learner == "m1" & check == "content", status], "supported")
  expect_identical(chk$table[gate == "G6a" & learner == "m1" & check == "minimum_importance", status], "supported")
  expect_identical(chk$table[gate == "G5" & learner == "m2", role], "context")
  expect_identical(chk$table[gate == "G2" & learner == "m2", role], "context")
  expect_false(any(chk$table$gate == "G2" & chk$table$check == "content"))
  res = csdg_assess(chk)
  expect_identical(res$assessment, "not_met")
  expect_identical(unique(res$decisive$gate), "G6a")
  expect_match(res$report, "Content \\(G6a\\) for learner m2 is contradicted")
  expect_identical(claim_relies_mainly(imp, learners = names(imp$pfi))$id, "relies_mainly_a_b_all")
  expect_pass_through(chk)

  chk = check_fixture(claim_relies_mainly(imp, k = 2, factor = 2), imp, judgments = g0b_judged())
  expect_identical(chk$table[gate == "G6a", role], "context")
  expect_match(chk$table[gate == "G6a", observation], "does not hold")
  expect_identical(csdg_assess(chk)$assessment, "met")
})

test_that("G0b is open until the researcher judges it", {
  imp = make_importance_fixture()
  claim = claim_relies_mainly(imp)
  chk = check_fixture(claim, imp)
  row = chk$table[gate == "G0b"]
  expect_identical(row$check, "measurement")
  expect_identical(row$status, "open")
  expect_identical(row$observation, "Measurement and data not yet judged; use csdg_judge(\"G0b\", ...).")
  expect_true(any(grepl("^G0b   measurement         open          Measurement and data not yet judged;", format(chk))))
  res = csdg_assess(chk)
  expect_identical(res$assessment, "unresolved")
  expect_identical(res$decisive$gate, "G0b")
  expect_match(res$report, "The computed properties are supported")
  expect_length(res$hints, 0L)
  judged = csdg_assess(check_fixture(claim, imp, judgments = g0b_judged()))
  expect_identical(judged$assessment, "met")
  expect_match(paste(format(judged), collapse = " "), "Measurement and data \\(G0b\\) supported")
  open_judgment = check_fixture(claim, imp, judgments = csdg_judge("G0b", open_status(), note = "codebook missing"))
  expect_identical(csdg_assess(open_judgment)$assessment, "unresolved")
  expect_match(csdg_assess(open_judgment)$report, "Judged by the researcher: codebook missing|codebook missing")
  expect_match(csdg_assess(open_judgment)$report, "where the claim matters, report it as unresolved\\.$")
})

test_that("the gate plan follows the claim's model scope", {
  imp = make_importance_fixture(centers = list(m1 = fixture_centers(), m2 = fixture_centers()))
  chk = check_fixture(claim_relies_mainly(imp), imp)
  expect_identical(chk$plan[required == TRUE, gate_id], c("G0a", "G0b", "G2", "G5"))
  expect_identical(chk$plan[gate_id == "G1", plan_role], "context")
  chk = check_fixture(claim_relies_mainly(imp, learners = c("m1", "m2")), imp)
  expect_identical(chk$plan[required == TRUE, gate_id], c("G0a", "G0b", "G2", "G5", "G6a"))
})

test_that("constructs need a judgment, and judgments never offset a contradiction", {
  imp = make_importance_fixture()
  claim = claim_relies_mainly(imp, refers_to = "constructs")
  chk = check_fixture(claim, imp)
  expect_identical(chk$table[gate == "G0b", status], "open")
  expect_identical(csdg_assess(chk)$assessment, "unresolved")
  judged = check_fixture(claim, imp, judgments = csdg_judge("G0b", supported(), note = "Reliability .86."))
  expect_identical(judged$table[gate == "G0b", check], "judgment")
  expect_identical(csdg_assess(judged)$assessment, "met")
  expect_pass_through(judged)
  coding = check_fixture(claim, imp, judgments = list(csdg_judge("G0b", supported(), note = "Reliability .86."),
    csdg_judge("G2", contradicted(), note = "coding error")))
  expect_identical(csdg_assess(coding)$assessment, "not_met")
  groups = list(cd = list(members = c("c", "d"), centers = rep(0.16, 4L)))
  imp = make_importance_fixture(groups = groups)
  chk = check_fixture(claim_relies_mainly(imp), imp, judgments = csdg_judge("G2", supported(), note = "reviewed"))
  expect_identical(csdg_assess(chk)$assessment, "not_met")
  expect_warning(check_fixture(claim_relies_mainly(imp), imp, judgments = csdg_judge("G3a", open_status(), "n/a")),
    "context")
  expect_output(print(csdg_judge("G0b", supported(), note = "ok")), "<CSDG judgment> G0b supported: ok")
})

test_that("labels and provenance distinguish exploration from a test on new data", {
  imp = make_importance_fixture()
  claim = claim_relies_mainly(imp)
  expect_identical(claim$record$provenance$origin, "retrospective_exploratory")
  chk = check_fixture(claim, imp, judgments = g0b_judged())
  res = csdg_assess(chk)
  expect_identical(res$label, "met (exploratory)")
  expect_match(res$report, "established only after a test on new data")
  expect_error(csdg_confirm(chk, imp), "same data")
  new_imp = make_importance_fixture(data_hash = "new_data")
  conf = csdg_confirm(chk, new_imp)
  expect_s3_class(conf, "CSDGConfirmation")
  expect_identical(conf$label, "met (tested on new data)")
  expect_identical(conf$check$claim$record$provenance$origin, "independently_confirmed")
  expect_identical(conf$check$claim$record$provenance$evidence_ids, "fixture:new_data")
  expect_identical(conf$exploratory$label, "met (exploratory)")
  expect_identical(conf$check$criteria$fixed, chk$criteria$fixed)
  other = claim_order(imp, "a", "b")
  expect_error(csdg_confirm(chk, new_imp, claim = other), "claim of `chk`")
  expect_error(csdg_confirm(claim, chk), "csdg_confirm\\(chk, new\\)")
  expect_identical(csdg_confirm(chk, new_imp, claim = claim)$label, "met (tested on new data)")
  expect_output(print(conf), "Exploratory result: met \\(exploratory\\)")
  expect_error(check_fixture(claim, new_imp), "csdg_confirm")
})

test_that("reports name the decisive gate", {
  imp = make_importance_fixture(conditional = list(b = list(centers = rep(0.001, 4L), spread = 0.0001)))
  res = csdg_assess(check_fixture(claim_order(imp, "b", "c"), imp))
  expect_identical(res$assessment, "not_met")
  expect_match(res$report, "Not met \\(exploratory\\): Procedure \\(G2\\) is contradicted: within the supplied strata, b")
  expect_match(res$report, "supported only under marginal permutation")
  row = as.data.table(res)
  expect_named(row, c("claim_id", "statement", "assessment", "label", "origin", "decisive_gates",
    "decisive_checks", "decisive_property", "decision_options", "supported_gates", "contradicted_gates", "open_gates", "report"))
  expect_identical(row$decisive_gates, "G2")
})

test_that("print, format, and as.data.table methods", {
  imp = make_importance_fixture(centers = list(m1 = fixture_centers(), m2 = swapped_centers()),
    labels = c(m1 = "XGBoost", m2 = "ridge logistic regression"))
  claim = claim_relies_mainly(imp, k = 2, factor = 2)
  chk = check_fixture(claim, imp)
  res = csdg_assess(chk)
  expect_snapshot(print(imp))
  expect_snapshot(print(claim))
  expect_snapshot(print(chk))
  expect_snapshot(print(res))
  expect_snapshot(print(csdg_assess(check_fixture(claim, imp, judgments = g0b_judged()))))
  expect_named(as.data.table(chk), c("gate", "gate_name", "check", "learner", "role", "property", "criterion",
    "observation", "relevance", "status", "summary"))
  expect_named(as.data.table(claim), c("id", "kind", "statement", "origin", "quantity", "model", "procedure",
    "data", "meaning", "use"))
  expect_identical(nrow(as.data.table(imp, level = "fold")), 32L)
  expect_identical(format(chk)[[1L]], "<CSDG check> XGBoost relies mainly on a and b.")
})

test_that("plot() draws the leading predictors per learner", {
  imp = make_importance_fixture(centers = list(m1 = fixture_centers(), m2 = swapped_centers()))
  p = plot(imp)
  expect_s3_class(p, "ggplot")
  built = ggplot2::ggplot_build(p)
  expect_identical(length(unique(built$data[[1L]]$PANEL)), 2L)
  expect_s3_class(plot(imp, scale = "relative", n = 2L), "ggplot")
  expect_s3_class(plot(imp, features = c("c", "d"), min_importance = 0.05), "ggplot")
  layers = vapply(p$layers, function(l) class(l$geom)[[1L]], character(1L))
  expect_true("GeomText" %in% layers)
})

test_that("csdg_export_assessment() writes the records and the claim log without row-level data", {
  csdg_claim_log_reset()
  imp = make_importance_fixture()
  res = csdg_assess(check_fixture(claim_relies_mainly(imp), imp, judgments = g0b_judged()))
  dir = csdg_export_assessment(res, withr::local_tempdir())
  expect_true(all(c("claim.json", "criteria.json", "check.csv", "records.json", "gate_plan.csv",
    "assessment.json", "claim_log.csv") %in% list.files(dir)))
  assessment = jsonlite::read_json(file.path(dir, "assessment.json"))
  expect_identical(assessment$assessment, "met")
  log = data.table::fread(file.path(dir, "claim_log.csv"))
  expect_identical(log$function_name, c("claim_relies_mainly", "csdg_check", "csdg_assess"))
  expect_false("claim_log.csv" %in% list.files(csdg_export_assessment(res, withr::local_tempdir(), claim_log = FALSE)))
  conf = csdg_confirm(res$check, make_importance_fixture(data_hash = "new_data"))
  expect_true("exploratory.csv" %in% list.files(csdg_export_assessment(conf, withr::local_tempdir())))
})

test_that("a confirmation checks settings, overlap, and labels", {
  imp = make_importance_fixture(conditional = list(b = list(centers = rep(0.15, 4L))),
    labels = c(m1 = "XGBoost"))
  chk = check_fixture(claim_relies_mainly(imp, k = 2), imp)
  plain = make_importance_fixture(data_hash = "new_data")
  expect_error(csdg_confirm(chk, plain), "conditional PFI of b")
  new_imp = make_importance_fixture(conditional = list(b = list(centers = rep(0.15, 4L))), data_hash = "new_data",
    labels = c(m1 = "xgb"))
  conf = csdg_confirm(chk, new_imp)
  expect_match(conf$check$table[check == "content", property], "XGBoost relies mainly")
  expect_identical(conf$check$claim$selection, "Claim and criteria fixed in the exploratory check.")
  other_reps = new_imp
  other_reps$repetitions = 5L
  expect_warning(csdg_confirm(chk, other_reps), "5 permutations per fold; the check used 3")
  chk$source$row_hashes = c("r1", "r2")
  overlapping = new_imp
  overlapping$fits$row_hashes = c("r9", "r2")
  expect_warning(conf <- csdg_confirm(chk, overlapping),
    "1 of the 2 new rows duplicates rows of the data of the check.*discrete data can share rows legitimately")
  expect_identical(conf$duplicated_rows, 1L)
  expect_output(print(conf), "New data: 1 of the rows duplicate rows of the data of the check")
  expect_error(csdg_confirm(chk, overlapping, duplicates = "error"), "1 of the 2 new rows duplicates rows")
  expect_identical(suppressWarnings(csdg_confirm(chk, new_imp))$duplicated_rows, 0L)
})

test_that("a confirmation carries judgments over unless new judgments replace them", {
  imp = make_importance_fixture()
  chk = check_fixture(claim_relies_mainly(imp), imp, judgments = g0b_judged())
  new_imp = make_importance_fixture(data_hash = "new_data")
  expect_identical(csdg_confirm(chk, new_imp)$assessment, "met")
  conf = csdg_confirm(chk, new_imp, judgments = csdg_judge("G0b", contradicted(), note = "outcome recoded"))
  expect_identical(conf$assessment, "not_met")
  expect_match(conf$report, "outcome recoded")
  unjudged = check_fixture(claim_relies_mainly(imp), imp)
  expect_identical(csdg_confirm(unjudged, new_imp)$assessment, "unresolved")
})

test_that("reports suggest the closest claims and list other open properties", {
  imp = make_importance_fixture()
  res = csdg_assess(check_fixture(claim_relies_mainly(imp, k = 1), imp, judgments = g0b_judged()))
  # With the standard error doubled, the margin a - 2 b (-0.10) is open, and no fold reproduces the claim; a shortfall
  # of the share of folds leaves stability (G5) open, so the claim is unresolved.
  expect_identical(res$assessment, "unresolved")
  expect_identical(res$decisive$check, c("content", "stability"))
  expect_match(res$report, "where the claim matters, report it as unresolved\\.$")
  expect_match(res$report, "stability \\(G5\\) is open: the result recurs in 0 of 4 folds, fewer than the 4 required")
  expect_match(res$hints, "claim_top_k\\(k = 1\\)\\) holds on average and reproduces in 4 of 4 folds")
  expect_match(res$hints, "with k = 2 \\(a, b\\), the selection reproduces in 4 of 4 folds")
  expect_match(res$hints, "on average, a has 1.50 times the PFI of the largest other predictor \\(claimed: 2\\)")
  # With the corrected interval itself, the content is contradicted, and stability is listed as also open.
  plain = csdg_assess(check_fixture(claim_relies_mainly(imp, k = 1), imp, judgments = g0b_judged(), se_factor = 1))
  expect_identical(plain$assessment, "not_met")
  expect_identical(plain$decisive$check, "content")
  expect_match(plain$report, "a has 1.50 times the PFI")
  expect_match(plain$report, "Also open: stability \\(G5\\)")
  expect_match(plain$report, "The evidence contradicts the claim: revise it to what the evidence supports, or withhold it;",
    fixed = TRUE)
  expect_match(plain$report, "where the claim matters, report it as not met\\.$")
  centers = fixture_centers()
  centers[, "b"] = c(0.125, 0.215, 0.135, 0.205)
  imp = make_importance_fixture(centers = list(m1 = centers))
  res = csdg_assess(check_fixture(claim_relies_mainly(imp, k = 1), imp, judgments = g0b_judged()))
  expect_identical(res$assessment, "unresolved")
  expect_match(res$report, "stability \\(G5\\) is open: the result recurs in 2 of 4 folds, fewer than the 4 required")
  unjudged = csdg_assess(check_fixture(claim_relies_mainly(imp, k = 1), imp))
  expect_match(unjudged$report, "Measurement and data \\(G0b\\) is open")
  expect_match(unjudged$report, "also, content \\(G2\\) is open")
})

test_that("the top-k claim is not suggested when the failing comparison lies within a correlated pair", {
  top_hint = "claim_top_k\\(k = 1\\)\\) holds on average and reproduces in 4 of 4 folds"
  correlated = make_importance_fixture()
  correlated$fits$task = factor_task()
  # a minus twice b (-0.10) is open, and a and b predict each other with R^2 of about .25: the tie rule decides the
  # top-1 comparison of a with b by the same ratio comparison, so the top-1 claim is open on it as well and is not
  # suggested; the other options remain.
  res = csdg_assess(check_fixture(claim_relies_mainly(correlated, k = 1), correlated, judgments = g0b_judged()))
  expect_identical(res$assessment, "unresolved")
  failing = res$check$details$content$m1$comparisons[versus == "b"]
  expect_identical(failing$status, "open")
  expect_gte(failing$pair_r2, 0.16)
  expect_false(grepl("claim_top_k", res$hints, fixed = TRUE))
  expect_match(res$hints, "on average, a has 1.50 times the PFI of the largest other predictor (claimed: 2)",
    fixed = TRUE)
  expect_match(res$hints, "with k = 2 (a, b), the selection reproduces in 4 of 4 folds", fixed = TRUE)
  top = check_fixture(claim_top_k(correlated, k = 1), correlated, judgments = g0b_judged())
  expect_identical(top$details$content$m1$comparisons[versus == "b", reason], "dependent_pair")
  expect_identical(csdg_assess(top)$assessment, "unresolved")
  # Also for a claimed factor below 2 (decided by the ratio criterion), under the scope "all", and with
  # tie_decision = "open", under which the top-1 comparison of the pair is open.
  below = csdg_assess(check_fixture(claim_relies_mainly(correlated, k = 1, factor = 1.5), correlated,
    judgments = g0b_judged()))
  expect_false(grepl("claim_top_k", below$hints, fixed = TRUE))
  for (args in list(list(dependence_scope = "all"), list(tie_decision = "open"))) {
    out = csdg_assess(do.call(check_fixture, c(list(claim_relies_mainly(correlated, k = 1), correlated,
      judgments = g0b_judged()), args)))
    expect_identical(out$assessment, "unresolved")
    expect_false(grepl("claim_top_k", out$hints, fixed = TRUE))
  }
  # Kept where the top-1 comparison is decided by its own interval: outside a correlated pair, under the scopes "none"
  # and "order", and for a claimed factor above 2, whose failing comparison is not the ratio comparison.
  independent = make_importance_fixture()
  set.seed(22)
  dat = data.frame(a = stats::rnorm(400L), b = stats::rnorm(400L), c = stats::rnorm(400L), d = stats::rnorm(400L))
  dat$y = dat$a + stats::rnorm(400L)
  independent$fits$task = mlr3::as_task_regr(dat, target = "y", id = "independent")
  kept = csdg_assess(check_fixture(claim_relies_mainly(independent, k = 1), independent, judgments = g0b_judged()))
  expect_lt(kept$check$details$content$m1$comparisons[versus == "b", pair_r2], 0.16)
  expect_match(kept$hints, top_hint)
  for (scope in c("none", "order")) {
    out = csdg_assess(check_fixture(claim_relies_mainly(correlated, k = 1), correlated, judgments = g0b_judged(),
      dependence_scope = scope))
    expect_match(out$hints, top_hint)
  }
  above = csdg_assess(check_fixture(claim_relies_mainly(correlated, k = 1, factor = 3), correlated,
    judgments = g0b_judged()))
  expect_identical(above$check$details$content$m1$comparisons[versus == "b", status], "open")
  expect_match(above$hints, top_hint)
})

test_that("confirmation preserves all competitors on raw tasks and prepared results", {
  make_task = function(seed, features) {
    set.seed(seed)
    x = as.data.frame(matrix(rnorm(320), ncol = 4L))
    names(x) = c("a", "b", "c", "extra")
    x$y = x$a + x$c + rnorm(nrow(x))
    mlr3::as_task_regr(x[, c(features, "y")], target = "y", id = paste0("sample", seed))
  }
  fit = function(task, depth = 2L) {
    csdg_fit(task, list(tree = mlr3::lrn("regr.rpart", maxdepth = depth)), folds = 3L, seed = 12L)
  }
  imp = function(fits) csdg_importance(fits, repetitions = 3L, seed = 13L)
  features = c("a", "b", "c")
  selection = imp(fit(make_task(1L, features)))
  new = make_task(2L, rev(features))
  prepared = imp(fit(new))
  claims = list(claim_top_k(selection, k = 1L), claim_relies_mainly(selection, k = 1L))
  omitted = setdiff(features, claims[[1L]]$predictors)[1L]
  reduced = make_task(2L, setdiff(features, omitted))
  expanded = make_task(2L, c(features, "extra"))
  variants = list(reduced, expanded, imp(fit(reduced)), imp(fit(expanded)))
  for (claim in claims) {
    chk = csdg_check(claim, selection)
    for (variant in variants) expect_error(csdg_confirm(chk, variant), "same predictor set")
  }
  chk = csdg_check(claims[[1L]], selection)
  expect_identical(csdg_confirm(chk, new)$assessment, csdg_confirm(chk, prepared)$assessment)
  changed = imp(fit(new, depth = 5L))
  expect_error(csdg_confirm(chk, changed), "learner specification")
  old = chk
  old$source$features = old$source$learner_specs = old$claim$source$learner_specs = NULL
  expect_s3_class(csdg_confirm(old, prepared), "CSDGConfirmation")
  expect_error(csdg_confirm(old, changed), "learner specification")
  old$claim$source$features = old$measurement$predictors = NULL
  expect_error(csdg_confirm(old, new), "does not identify its original predictor set")
  old = chk
  old$source$learner_specs = old$refit$learners = old$claim$source$learner_specs = NULL
  expect_error(csdg_confirm(old, prepared), "must both be available")
})

test_that("graph and tuning specifications survive cloning and distinguish changed protocols", {
  skip_if_not_installed("mlr3pipelines")
  skip_if_not_installed("mlr3tuning")
  tune = function(budget = 2L, upper = 0.1, folds = 2L, method = "random_search") {
    mlr3tuning::auto_tuner(mlr3tuning::tnr(method), mlr3::lrn("regr.rpart"),
      mlr3::rsmp("cv", folds = folds), mlr3::msr("regr.mse"), term_evals = budget,
      search_space = paradox::ps(cp = paradox::p_dbl(0.01, upper)))
  }
  graph = function(learner, center) {
    op = mlr3pipelines::po("scale", center = center)
    mlr3::as_learner(mlr3pipelines::`%>>%`(op, learner))
  }
  original = tune()
  signature = .csdg_learner_spec(original)
  expect_identical(signature, .csdg_learner_spec(original$clone(deep = TRUE)))
  for (other in list(tune(3L), tune(upper = 0.2), tune(folds = 3L), tune(method = "grid_search"))) {
    expect_false(identical(signature, .csdg_learner_spec(other)))
  }
  a = graph(tune(), TRUE)
  expect_identical(.csdg_learner_spec(a), .csdg_learner_spec(graph(tune(), TRUE)))
  expect_false(identical(.csdg_learner_spec(a), .csdg_learner_spec(graph(tune(), FALSE))))
  expect_false(identical(.csdg_learner_spec(a), .csdg_learner_spec(graph(tune(3L), TRUE))))
})
