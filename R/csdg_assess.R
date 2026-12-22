#' Assess a checked claim
#'
#' @description
#' Fifth step of the analysis-first interface: applies the decision rule of the article to the records of a
#' [csdg_check()] result with [csdg_adjudicate_claim()].
#' A claim is not met if a required property is contradicted, unresolved if one is open, and met otherwise;
#' favorable results never offset a contradicted property.
#' A claim derived from the results is labeled "(exploratory)": it was formulated after the explanation was
#' inspected and is established only after a test on new data with [csdg_confirm()].
#' The report names each decisive property by its check and gate, for example "Content (G2)" or "Procedure (G2)";
#' for a claim that is not met or unresolved, it adds the other open properties and, where the results suggest one,
#' the closest claim that the averages satisfy (exploratory, to be checked before it is reported).
#' The top-k claim on the predictors of a relies-mainly claim is not suggested if a comparison that keeps the content
#' from being supported lies within a pair of predictors with pairwise \eqn{R^2} of at least `dependence_r2` and the
#' tie rule decides that comparison the same way for the top-k claim (by the same ratio comparison for a claimed factor
#' of at most 2, or as open under the scope `"all"` or with `tie_decision = "open"`; see [csdg_check()]).
#' If the content is open because a difference is negligible (its whole interval lies within the smallest relevant
#' difference of zero), the options include the equivalence claim, a new claim whose criterion is that the interval
#' lies within that margin.
#'
#' G0b (measurement and data) is open until the researcher judges it with [csdg_judge()]; if it is the only open
#' property, the report says that the computed properties are supported.
#'
#' If the check holds a note on the calibrated range (`details$range_note`) or a note on predictors entered as
#' categories (`details$category_note`; see [csdg_check()] for both), the report ends with it, so that the printed
#' assessment and the exported one ([csdg_export_assessment()]) carry it; with both, the note on the calibrated range
#' comes first.
#' The range note refers the analyst to the simulations in Supplement C of the article.
#' The note on predictors entered as categories flags a deciding comparison of two such predictors
#' whose pairwise \eqn{R^2} lies below the cutoff.
#' Neither note changes a status.
#'
#' @param x A [csdg_check()] result.
#' @param note Optional note stored with the assessment.
#'
#' @return A `CSDGAssessment` list with `claim`, `check`, `assessment` (`"met"`, `"not_met"`, or `"unresolved"`),
#'   `label` (for example `"met (exploratory)"`), `decisive` (the contradicted required rows if any, otherwise the
#'   open ones), `also_open`, `hints`, `decision_options`, `report` (a few sentences, ending with the notes of the
#'   check if it has them), `range_note` (the note on the calibrated range, or `NULL`), `category_note` (the note on
#'   predictors entered as categories, or `NULL`), `adjudication` (the [csdg_adjudicate_claim()] result), and `note`.
#'   `as.data.table()` returns one row for reports.
#'   Each call is added to the claim log ([csdg_claim_log()]).
#' @seealso [csdg_check()], [csdg_confirm()], [csdg_export_assessment()]
#' @examples
#' set.seed(1)
#' n = 200
#' x = data.frame(a = rnorm(n), b = rnorm(n), c = rnorm(n))
#' x$y = 2 * x$a + x$b + rnorm(n)
#' task = mlr3::as_task_regr(x, target = "y", id = "toy")
#' fits = csdg_fit(task, list(tree = mlr3::lrn("regr.rpart")), folds = 3, seed = 1)
#' imp = csdg_importance(fits, repetitions = 5, seed = 2)
#' g0b = csdg_judge("G0b", supported(), note = "Simulated variables, measured without error.")
#' res = csdg_assess(csdg_check(claim_order(imp, c("a", "b")), imp, judgments = g0b))
#' res
#' @export
csdg_assess = function(x, note = NULL) {
  assert_class(x, "CSDGCheck", .var.name = "x")
  assert_string(note, min.chars = 1L, null.ok = TRUE, .var.name = "note")
  out = .csdg_assess(x, note)
  .csdg_log_claim("csdg_assess", x$claim, x, result = out$label)
  out
}

.csdg_assess = function(x, note = NULL) {
  adjudication = csdg_adjudicate_claim(x$records, claim_applicable = TRUE, plan = x$plan)
  assessment = adjudication$assessment
  suffix = if (identical(x$origin, "independently_confirmed")) "(tested on new data)" else "(exploratory)"
  label = paste(gsub("_", " ", assessment, fixed = TRUE), suffix)
  bearing = x$table[x$table$role %in% c("required_property", "unresolved_threat")]
  decisive = if (identical(assessment, "not_met")) {
    bearing[bearing$status == "contradicted"]
  } else if (identical(assessment, "unresolved")) {
    bearing[bearing$status == "open"]
  } else {
    bearing[0L]
  }
  also_open = if (identical(assessment, "not_met")) bearing[bearing$status == "open"] else bearing[0L]
  hints = if (identical(assessment, "met") || .csdg_g0b_only(assessment, decisive)) character() else
    .csdg_hints(x, decisive)
  report = .csdg_report(x, assessment, label, decisive, also_open)
  structure(
    list(
      claim = x$claim,
      check = x,
      assessment = assessment,
      label = label,
      decisive = decisive,
      also_open = also_open,
      hints = hints,
      decision_options = adjudication$decision_options,
      report = report$report,
      report_body = report$body,
      range_note = x$details$range_note,
      category_note = x$details$category_note,
      adjudication = adjudication,
      note = note
    ),
    class = c("CSDGAssessment", "list")
  )
}

# "Content (G2)", or "Content (G6a) for ridge regression" for a learner-specific row of a several-learner claim.
.csdg_row_label = function(x, row) {
  label = .csdg_sentence(.csdg_check_label(row$check, row$gate))
  if (length(x$claim$covered) > 1L && !is.na(row$learner)) {
    label = sprintf("%s for %s", label, unname(x$claim$labels_learner[row$learner]) %||% row$learner)
  }
  label
}

# The summary without the learner prefix that several-learner rows carry.
.csdg_row_summary = function(x, row) {
  if (is.na(row$learner)) return(row$summary)
  prefix = paste0(unname(x$claim$labels_learner[row$learner]) %||% row$learner, ": ")
  if (startsWith(row$summary, prefix)) substring(row$summary, nchar(prefix) + 1L) else row$summary
}

.csdg_report_reason = function(x, assessment, decisive) {
  if (identical(assessment, "met")) {
    required = x$table[x$table$role == "required_property"]
    parts = vapply(x$claim$covered, function(l) {
      rows = rbind(required[required$learner %in% l & required$check == "content"],
        required[required$learner %in% l & required$check == "stability"])
      text = paste(vapply(seq_len(nrow(rows)), function(i) .csdg_row_summary(x, rows[i]), character(1L)),
        collapse = "; ")
      # Each part starts a sentence, also when the learner label is lowercase (for example "decision tree").
      if (length(x$claim$covered) > 1L) .csdg_sentence(sprintf("%s: %s", unname(x$claim$labels_learner[l]), text)) else
        text
    }, character(1L))
    return(paste(parts, collapse = ". "))
  }
  word = if (identical(assessment, "not_met")) "contradicted" else "open"
  shown = utils::head(seq_len(nrow(decisive)), 3L)
  parts = vapply(shown, function(i) {
    row = decisive[i]
    label = .csdg_row_label(x, row)
    sprintf("%s%s is %s: %s", if (i > 1L) "also, " else "", if (i > 1L) .csdg_lower_first(label) else label, word,
      .csdg_row_summary(x, row))
  }, character(1L))
  if (nrow(decisive) > 3L) parts = c(parts, sprintf("and %d more", nrow(decisive) - 3L))
  paste(parts, collapse = "; ")
}

# TRUE if the only open required property is the unjudged G0b entry.
.csdg_g0b_only = function(assessment, decisive) {
  identical(assessment, "unresolved") && nrow(decisive) > 0L &&
    all(decisive$gate == "G0b" & decisive$check == "measurement")
}

.csdg_report = function(x, assessment, label, decisive, also_open) {
  confirmed = identical(x$origin, "independently_confirmed")
  next_text = if (.csdg_g0b_only(assessment, decisive)) {
    "The computed properties are supported; pass a judgment of G0b with `judgments =` to complete the assessment."
  } else switch(assessment,
    met = if (confirmed) {
      "The claim and its criteria were fixed before these data were analyzed."
    } else {
      paste("The claim was formulated after the explanation was inspected; it is established only after a test on",
        "new data (csdg_confirm()).")
    },
    not_met = if (.csdg_coverage_only(x, decisive)) {
      paste("Measurement and data (G0b) are contradicted by the coverage rule for constructs, a conservative rule:",
        "the claim is not met without being shown false. Withhold it or revise it to the measured variables; where",
        "the claim matters, report it as not met.")
    } else {
      paste("The evidence contradicts the claim: revise it to what the evidence supports, or withhold it;",
        "where the claim matters, report it as not met.")
    },
    unresolved = .csdg_unresolved_text(x, decisive)
  )
  open_text = if (nrow(also_open)) {
    sprintf(" Also open: %s.", .csdg_and(unique(vapply(seq_len(nrow(also_open)), function(i) {
      .csdg_lower_first(.csdg_row_label(x, also_open[i]))
    }, character(1L)))))
  } else {
    ""
  }
  reason = .csdg_report_reason(x, assessment, decisive)
  # The notes of the check (see ?csdg_check) close the report, the note on the calibrated range first and then the note
  # on predictors entered as categories, so that a printed or exported assessment carries them.
  notes_text = paste(c("", x$details$range_note, x$details$category_note), collapse = " ")
  body = sprintf("%s.%s %s%s", .csdg_sentence(reason), open_text, next_text, notes_text)
  list(report = sprintf("%s %s: %s.%s %s%s", x$claim$statement, .csdg_sentence(label), reason, open_text, next_text,
    notes_text), body = body)
}

# The comparisons of the decisive content and procedure rows that the tie rule leaves open (reason "dependent_pair").
.csdg_tie_open_rows = function(x, decisive) {
  rows = list()
  for (i in seq_len(nrow(decisive))) {
    row = decisive[i]
    learner = if (is.na(row$learner)) x$claim$covered else row$learner
    for (l in learner) {
      tab = switch(row$check,
        content = x$details$content[[l]]$comparisons %||% x$details$content[[l]]$margins,
        procedure = x$details$procedure[[l]]$comparisons,
        NULL)
      if (!is.null(tab) && nrow(tab) && "reason" %in% names(tab)) {
        hit = tab[tab$reason %in% "dependent_pair"]
        rows[[length(rows) + 1L]] = data.table(predictor = hit$predictor, versus = hit$versus,
          ratio_mc = if (is.null(hit$ratio_mc)) rep(FALSE, nrow(hit)) else hit$ratio_mc %in% TRUE)
      }
    }
  }
  unique(rbindlist(rows))
}

# The next step for an unresolved claim. New data are suggested unconditionally only if no decisive comparison is
# open under the tie rule: with the ratio criterion, new data settle such a comparison only if one predictor has at
# least twice the other's importance; under the scope "all" or with tie_decision = "open", they do not settle it.
.csdg_unresolved_text = function(x, decisive) {
  tie = .csdg_tie_open_rows(x, decisive)
  if (!nrow(tie)) {
    return(paste("Withhold the claim or supply the missing evidence, for example new data; where the claim matters,",
      "report it as unresolved."))
  }
  # Comparisons that only the Monte Carlo rule keeps open under the ratio criterion: more permutations can decide them.
  if (all(tie$ratio_mc)) {
    return(sprintf(paste("Withhold the claim or supply the missing evidence: PFI with %d permutations per fold can",
      "decide the ratio comparison of the tie rule that the Monte Carlo rule keeps open. Where the claim matters,",
      "report it as unresolved."), x$criteria$mc_repetitions %||% 500L))
  }
  data_text = if (.csdg_tie_ratio_applies(x$criteria)) {
    sprintf(paste("new data settle a comparison open under the tie rule only if one of its two predictors has at least",
      "%s the other's importance"), if (isTRUE(all.equal(x$criteria$tie_ratio %||% .csdg_tie_ratio, 2))) "twice" else
      sprintf("%s times", format(x$criteria$tie_ratio)))
  } else {
    "a comparison open under the tie rule stays open with any new data"
  }
  sprintf(paste("Withhold the claim or supply the missing evidence: %s, and a claim about the pair (grouped PFI) or",
    "about a fitted model does not need the comparison. Where the claim matters, report it as unresolved."), data_text)
}

# TRUE if the claim names constructs and is not met only because measurement and data (G0b) are contradicted, which
# for a construct is the coverage rule (a conservative rule).
.csdg_coverage_only = function(x, decisive) {
  identical(x$claim$refers_to, "constructs") && nrow(decisive) > 0L && all(decisive$gate == "G0b")
}

# TRUE if a comparison that keeps the content of a relies-mainly claim from being supported lies within a correlated
# pair (pairwise R^2 of at least `dependence_r2`) and the tie rule decides the comparison of the top-k claim on that
# pair the same way (PFI; scopes "no_ratio" and "all"): by the same ratio comparison, for a claimed factor of at most 2
# under the ratio criterion, or as open, under the scope "all" or with tie_decision = "open". The top-k claim on the
# same predictors would then fail on that comparison as well.
.csdg_top_k_tied = function(x, content) {
  tab = content$comparisons
  criteria = x$criteria
  if (is.null(tab) || !nrow(tab) || is.null(tab$pair_r2) || .csdg_is_loco(x$source)) return(FALSE)
  if (!.csdg_tie_rule_scope(criteria$dependence_scope %||% "none", 1)) return(FALSE)
  if (.csdg_tie_ratio_applies(criteria) && x$claim$factor > (criteria$tie_ratio %||% .csdg_tie_ratio) + 1e-12) {
    return(FALSE)
  }
  cutoff = criteria$dependence_r2 %||% 0.16
  any(tab$status != "supported" & !is.na(tab$pair_r2) & tab$pair_r2 >= cutoff - 1e-12)
}

# Constructive options for a claim that is not met or unresolved, built from the computed results.
.csdg_hints = function(x, decisive) {
  claim = x$claim
  checks = decisive$check
  l = claim$learner
  lab = function(v) .csdg_feature_label(claim, v)
  hints = character()
  if (claim$kind %in% c("relies_mainly", "top_k") && any(checks %in% c("content", "stability"))) {
    content = x$details$content[[l]]
    P = x$details$fold_pfi[[l]]
    S = claim$predictors
    k = length(S)
    need = x$criteria$need
    if (identical(claim$kind, "relies_mainly") && all(is.finite(content$ratios))) {
      hints = c(hints, sprintf("on average, %s %s %s times the %s of the largest other predictor (claimed: %s)",
        .csdg_and(lab(S)), if (k == 1L) "has" else "have at least", .csdg_ratio(min(content$ratios)),
        toupper(x$source$quantity %||% "pfi"), format(claim$factor)))
      # The top k hold on average if each named predictor exceeds the other predictor with the largest average. The
      # top-k claim is not suggested if it would fail on the same comparison of a correlated pair (.csdg_top_k_tied()).
      if (!is.null(P) && all(content$averages[S] > content$averages[[content$largest_other]]) &&
        !.csdg_top_k_tied(x, content)) {
        folds = sum(vapply(seq_len(nrow(P)), function(i) .csdg_fold_ranking(P[i, ], S, 1, "top_k")$holds,
          logical(1L)))
        wording = if (k == 1L) sprintf("relies most on %s", lab(S)) else sprintf("the %s predictors it relies on most",
          .csdg_number_word(k))
        hints = c(hints, sprintf("'%s' (claim_top_k(k = %d)) holds on average and reproduces in %d of %d folds",
          wording, k, folds, nrow(P)))
      }
    }
    st = x$details$stability[[l]]
    if (!is.null(st) && nrow(st$neighbors)) {
      ok = st$neighbors[st$neighbors$folds >= need]
      for (i in seq_len(nrow(ok))) {
        hints = c(hints, sprintf("with k = %d (%s), the selection reproduces in %d of %d folds", ok$cutoff[[i]],
          ok$predictors[[i]], ok$folds[[i]], ok$K[[i]]))
      }
    }
  }
  if (identical(claim$kind, "direction") && .csdg_is_monotone(claim) && any(checks == "stability")) {
    st = x$details$stability[[l]]
    n_change = if (is.null(st$folds$change_holds)) NA_integer_ else sum(st$folds$change_holds)
    if (!is.na(n_change) && n_change > st$n_holds) {
      hints = c(hints, sprintf(paste("'%s at the %s than at the %s percentile' (claim_direction(monotone = FALSE))",
        "holds in %d of %d folds"), if (identical(claim$direction, "rise")) "higher" else "lower",
        .csdg_ordinal(claim$probs[[2L]]), .csdg_ordinal(claim$probs[[1L]]), n_change, st$K))
    }
  }
  if (any(checks == "content")) {
    # A negligible difference (the interval lies within the smallest relevant difference of zero) suggests the
    # equivalence claim, a new claim whose criterion is that the interval lies within that margin.
    for (learner in intersect(claim$covered, decisive$learner[decisive$check == "content"])) {
      m = x$details$content[[learner]]$margins
      if (is.null(m) || !"reason" %in% names(m) || !any(m$reason == "negligible")) next
      view = list(label = unname(claim$labels_learner[learner]) %||% learner,
        q = toupper(x$source$quantity %||% "pfi"))
      claims = .csdg_equivalence_claims(claim, view, m)
      margin = if (identical(claim$kind, "direction")) "the minimum change" else "the smallest relevant difference"
      for (text in unique(claims[!is.na(claims)])) {
        hints = c(hints, sprintf(paste("the difference is negligible, so \"%s\" is a new claim whose criterion is",
          "that the interval lies within %s of zero (equivalence)"), text, margin))
      }
    }
  }
  if (any(checks == "content")) {
    # Tie rule (D1b): a claim about the pair, with grouped PFI, or about a fitted model.
    for (learner in intersect(claim$covered, decisive$learner[decisive$check == "content"])) {
      cmp = x$details$content[[learner]]$comparisons
      if (is.null(cmp) || !"reason" %in% names(cmp)) next
      pairs = unique(cmp[cmp$reason == "dependent_pair", c("predictor", "versus"), with = FALSE])
      ratio = .csdg_tie_ratio_applies(x$criteria)
      factor = max(x$criteria[["se_factor"]] %||% 1, x$criteria[["se_factor_dependent"]] %||% 1)
      # A relies-mainly claim with a factor below 2 is decided like a comparison without a ratio margin.
      subject = if (identical(claim$kind, "relies_mainly") && !isTRUE(all.equal(claim$factor, 1))) {
        "their comparison"
      } else {
        "their order"
      }
      for (i in seq_len(nrow(pairs))) {
        members = c(pairs$predictor[[i]], pairs$versus[[i]])
        hints = c(hints, sprintf(paste("the comparison of %s and %s is open under the tie rule: %s; a claim about the",
          "pair, with grouped PFI (csdg_importance(imp, groups = list(%s = c(\"%s\", \"%s\")))), or about a fitted",
          "model does not need the comparison"), lab(members[[1L]]), lab(members[[2L]]), if (ratio) {
            sprintf(paste("%s is decided only by a twofold margin (ratio criterion, standard error %s), so new data",
              "settle it only if one has at least twice the other's PFI"), subject, .csdg_factor_phrase(factor))
          } else {
            "it is open whatever its interval shows, also with new data"
          }, paste(members, collapse = "_"), members[[1L]], members[[2L]]))
      }
    }
  }
  if (any(checks == "procedure") && !isTRUE(claim$marginal_only)) {
    hints = c(hints, "marginal_only = TRUE limits the wording to marginal permutation")
  }
  if (any(checks == "dependence")) {
    screen = x$details$dependence
    flagged = if (is.null(screen)) NULL else screen[screen$flagged]
    row = if (!is.null(flagged) && nrow(flagged)) flagged[1L]
    group = if (is.null(row)) "" else row$group %||% ""
    # For a predictor in a group of grouped PFI, the predictor outside the group on which it depends most.
    partner = if (is.null(row)) NA_character_ else if (nzchar(group)) row$partner_outside else row$partner
    example = if (!is.na(partner)) {
      sprintf("csdg_importance(imp, conditional = list(%s = \"%s\", %s = \"%s\"))", row$predictor, partner, partner,
        row$predictor)
    } else {
      "csdg_importance(imp, conditional = list(...))"
    }
    hints = c(hints, if (nzchar(group)) {
      sprintf(paste("compute conditional PFI (%s), add the predictors on which %s depends to the group %s, or reword",
        "with marginal_only = TRUE"), example, row$predictor, group)
    } else {
      sprintf("compute conditional PFI (%s) or reword with marginal_only = TRUE", example)
    })
  }
  if (any(checks %in% c("measurement", "judgment") & decisive$gate == "G0b")) {
    hints = c(hints, if (identical(claim$refers_to, "constructs")) {
      "enter validity evidence for the named constructs with csdg_judge(\"G0b\", ...)"
    } else {
      "judge the measurement and data with csdg_judge(\"G0b\", supported(), note = \"...\") in csdg_check(judgments = )"
    })
  }
  if (!length(hints)) return(character())
  if (!is.null(x$source$imported_from)) {
    hints = gsub("csdg_importance(imp,", "csdg_importance(imp$fits,", hints, fixed = TRUE)
  }
  sprintf("Options on these results (exploratory; check before reporting): %s.", paste(hints, collapse = "; "))
}

#' @export
format.CSDGAssessment = function(x, width = getOption("width", 80L), ...) {
  table = x$check$table
  required = table[table$role %in% c("required_property", "unresolved_threat")]
  statuses = paste(vapply(seq_len(nrow(required)), function(i) {
    sprintf("%s %s", .csdg_row_label(x, required[i]), required$status[[i]])
  }, character(1L)), collapse = " | ")
  factor_line = .csdg_dependent_factor_line(x$check)
  c(
    .csdg_wrap(sprintf("<CSDG assessment> %s", x$claim$statement), width = width),
    paste0("  ", .csdg_sentence(x$label)),
    if (inherits(x, "CSDGConfirmation")) paste0("  Exploratory result: ", x$exploratory$label, "."),
    if (inherits(x, "CSDGConfirmation") && isTRUE(x$duplicated_rows > 0L)) {
      .csdg_wrap(sprintf("New data: %s of the rows duplicate rows of the data of the check.",
        .csdg_count(x$duplicated_rows)), indent = 2L, width = width)
    },
    .csdg_wrap(statuses, indent = 2L, width = width),
    .csdg_wrap(x$report_body, indent = 2L, width = width),
    if (!is.null(factor_line)) .csdg_wrap(factor_line, indent = 2L, width = width),
    if (length(x$hints)) .csdg_wrap(x$hints, indent = 2L, width = width),
    if (!is.null(x$note)) .csdg_wrap(sprintf("Note: %s", x$note), indent = 2L, width = width),
    sprintf("  Decision options: %s", paste(x$decision_options, collapse = " or "))
  )
}

#' @export
print.CSDGAssessment = function(x, width = getOption("width", 80L), ...) {
  cat(format(x, width = width, ...), sep = "\n")
  invisible(x)
}

#' @export
as.data.table.CSDGAssessment = function(x, keep.rownames = FALSE, ...) {
  properties = x$adjudication$properties
  gates = function(status) paste(properties$gate_id[properties$status == status], collapse = ", ")
  data.table(
    claim_id = x$claim$id,
    statement = x$claim$statement,
    assessment = x$assessment,
    label = x$label,
    origin = x$check$origin,
    decisive_gates = paste(unique(x$decisive$gate), collapse = ", "),
    decisive_checks = paste(unique(.csdg_check_label(x$decisive$check, x$decisive$gate)), collapse = ", "),
    decisive_property = if (nrow(x$decisive)) x$decisive$property[[1L]] else NA_character_,
    decision_options = paste(x$decision_options, collapse = ", "),
    supported_gates = gates("supported"),
    contradicted_gates = gates("contradicted"),
    open_gates = gates("open"),
    report = x$report
  )
}

#' Test a claim on new data
#'
#' @description
#' Applies a checked claim, with its criteria fixed, to new data: the named predictors, the order, or the direction
#' are not selected again, the criteria of `chk` are reused (relative criteria such as the minimum importance are
#' recomputed on the new improvement; an absolute smallest relevant difference or minimum change is reused), and
#' the selection rule is still applied in each new fold for the stability property.
#' The reused criteria include the interval rule, the factor by which the standard error of each corrected interval
#' is multiplied (`se_factor`, 2 by default, and `se_factor_dependent`, 3 by default, for two predictors that predict
#' each other with \eqn{R^2} of at least `se_factor_r2`, .16 by default), the variance for repeated
#' cross-validation, the Monte Carlo rule (`mc_precision`, 0.1 by default), and the tie rule with its scope, cutoff,
#' and decision (`tie_decision`, by default the ratio criterion).
#' The pairwise \eqn{R^2}, which sets the factor of an interval and the tie rule, is computed on the new data, as in
#' [csdg_check()]: the larger \eqn{R^2} of the two least-squares regressions (with intercept) of one predictor on the
#' other, on the rows of the new task in which both predictors are observed, with a factor, character, or logical
#' predictor coded as one indicator column per level (as the outcome, the largest \eqn{R^2} over its indicator
#' columns); a pair can therefore fall under the tie rule on the new data and not in the check, or the reverse.
#' Within such a pair, the note on the calibrated range of the defaults (see [csdg_check()]) reads the number of rows
#' of the new task and closes the report of the assessment, as in [csdg_assess()]; the note on predictors entered as
#' categories also reads the new task and closes the report as well (after the note on the calibrated range if both
#' are present).
#' A scope set by the analyst in the check is reused; a scope that the check took from the default is derived again
#' as in [csdg_check()]: `"all"`, the default for a sparse learner, if a covered learner has an L1 or elastic-net
#' penalty (with a message), and `"no_ratio"` otherwise.
#' The outcome, complete set of model inputs, and learning procedure of each covered learner are fixed.
#' For a ranking this preserves every original competitor.
#' The procedure includes fixed settings, preprocessing, and any tuning method, search space, and budget.
#' Fits and tuning outcomes can change with the new training data.
#' A new task name or column order is allowed.
#' Older checks can use their saved inputs and learner templates when these identify the original procedure.
#' Judgments entered in `chk`, such as the judgment of G0b, are carried over unless `judgments` replaces them, and the
#' learner labels are those of the claim.
#' The claim record is rebuilt with `provenance$origin = "independently_confirmed"`, and the assessment is labeled
#' "(tested on new data)".
#' The origin `"independently_confirmed"` marks a test on new data with criteria fixed before the test, whatever its
#' outcome: the assessment on the new data can be met, not met, or unresolved, so the value does not mean that the
#' claim was confirmed.
#'
#' Confirmation route: `csdg_confirm(chk, new)` with a check under the defaults of [csdg_check()] is select-then-test,
#' the route that the article recommends: the claim that the first sample suggested is tested on the new data under
#' the interval rule, and the assessment on the new data decides; the exploratory assessment is reported as well.
#' The article also evaluated, as a comparator, the defaults without doubling or tripling with the claim required in
#' both samples; with correlated pairs of predictors, it passed up to 7.8% of the claims at the boundary of their
#' criterion, so it is not recommended.
#'
#' `new` is either a new [mlr3::Task], which is fitted with the learners, resampling, measure, and seeds of the
#' check and analyzed with the same settings (PFI with the same repetitions, groups, and conditional PFI, or LOCO for
#' the same predictors and groups), or a [csdg_importance()] or [csdg_loco()] result on new data computed by the
#' analyst (for direction claims, also a [csdg_effect()] or [csdg_fit()] result).
#' For a claim checked with imported PFI, compute xplainfi PFI on the new data and pass the result of
#' [as_csdg_importance()].
#' A result with another loss, other groups, or without the conditional PFI used in the check is an error; other
#' numbers of folds or permutations give a warning.
#'
#' Every row of predictors and outcome is hashed, and rows of the new data that duplicate rows of the data of the
#' check are counted.
#' Duplicates give a warning with their number, because independent samples of discrete data (for example items with
#' few categories) can share rows legitimately; if the duplicates are the same records, the test is not on new data.
#' With `duplicates = "error"`, any duplicate is an error.
#' New data identical to the data of the check are always an error.
#' Whether the new data were sampled independently cannot be checked by the package.
#'
#' @param chk The [csdg_check()] result on the data that suggested the claim.
#' @param new A new [mlr3::Task] or a [csdg_importance()] or [csdg_loco()] result on new data; see Description.
#' @param claim Optional; the claim of `chk`, checked for identity if given.
#' @param note Optional note stored with the assessment.
#' @param judgments Optional [csdg_judge()] result or list of them for the new data; a judgment replaces the judgment
#'   of `chk` on the same gate, and the other judgments of `chk` are carried over.
#' @param duplicates `"warn"` (default) or `"error"`: what happens if rows of the new data duplicate rows of the data
#'   of the check.
#'
#' @return A `CSDGConfirmation` (a `CSDGAssessment`) with the additional elements `exploratory`, the one-row summary
#'   of the exploratory assessment, and `duplicated_rows`, the number of new rows that duplicate rows of the data of
#'   the check.
#'   Each call is added to the claim log ([csdg_claim_log()]).
#' @seealso [csdg_check()], [csdg_assess()]
#' @examples
#' simulate = function(seed) {
#'   set.seed(seed)
#'   n = 200
#'   x = data.frame(a = rnorm(n), b = rnorm(n), c = rnorm(n))
#'   x$y = 2 * x$a + x$b + rnorm(n)
#'   mlr3::as_task_regr(x, target = "y", id = paste0("toy_", seed))
#' }
#' learners = list(tree = mlr3::lrn("regr.rpart"))
#' fits = csdg_fit(simulate(1), learners, folds = 3, seed = 1)
#' imp = csdg_importance(fits, repetitions = 5, seed = 2)
#' g0b = csdg_judge("G0b", supported(), note = "Simulated variables, measured without error.")
#' chk = csdg_check(claim_order(imp, c("a", "b")), imp, judgments = g0b)
#' # Select-then-test: the assessment on the new data decides
#' csdg_confirm(chk, simulate(2))
#' @export
csdg_confirm = function(chk, new, claim = NULL, note = NULL, judgments = NULL, duplicates = c("warn", "error")) {
  if (inherits(chk, "CSDGDerivedClaim") && inherits(new, "CSDGCheck")) {
    .csdg_stop("The arguments are csdg_confirm(chk, new); the claim is taken from `chk`.")
  }
  assert_class(chk, "CSDGCheck", .var.name = "chk")
  assert_string(note, min.chars = 1L, null.ok = TRUE, .var.name = "note")
  judgments = .csdg_normalize_judgments(judgments)
  duplicates = match.arg(duplicates)
  if (!is.null(claim)) {
    assert_class(claim, "CSDGDerivedClaim", .var.name = "claim")
    fixed_fields = c("id", "kind", "covered", "predictors", "k", "factor", "first", "second", "feature",
      "direction", "monotone", "probs", "intervals", "marginal_only", "refers_to")
    if (!identical(unclass(claim)[fixed_fields], unclass(chk$claim)[fixed_fields])) {
      .csdg_stop("`claim` must be the claim of `chk`.")
    }
  }
  claim = chk$claim
  if (inherits(new, "Task")) {
    .csdg_confirm_inputs(chk, new$feature_names, new$target_names, .task_positive(new))
    .csdg_confirm_learners(chk, chk$refit$learners)
    new = .csdg_refit_for_confirmation(chk, new)
  }
  new_imp = .csdg_check_input(new, claim)
  if (identical(new_imp$fits$data_hash, chk$source$data_hash)) {
    .csdg_stop("`new` was computed on the same data as the check; this is not a test on new data.")
  }
  overlap = sum(new_imp$fits$row_hashes %in% chk$source$row_hashes)
  if (overlap > 0L) {
    text = sprintf(paste("%s of the %s new rows %s rows of the data of the check (identical predictors and outcome).",
      "Independent samples of discrete data can share rows legitimately; if these are the same records, this is",
      "not a test on new data."), .csdg_count(overlap), .csdg_count(length(new_imp$fits$row_hashes)),
      if (overlap == 1L) "duplicates" else "duplicate")
    if (identical(duplicates, "error")) .csdg_stop("%s", text)
    .csdg_warn("%s Use duplicates = \"error\" to stop instead.", text)
  }
  .csdg_confirm_inputs(chk, new_imp$fits$features, new_imp$fits$target, new_imp$fits$positive)
  .csdg_confirm_learners(chk, new_imp$fits$learners, new_imp$fits$learner_specs)
  .csdg_confirm_settings(chk, new_imp)
  .csdg_check_compatible(claim, new_imp, new_data = TRUE)
  new_imp$fits$labels[claim$covered] = claim$labels_learner[claim$covered]
  new_claim = .csdg_confirmation_claim(claim, chk, new_imp)
  criteria = chk$criteria
  # Reuse a prespecified scope and resolve defaults for the learner trained on the new sample.
  scope_source = criteria$sources$dependence_scope %||% "article recommendation"
  from_default = (scope_source %in% c("article recommendation",
    "default for a sparse learner") && criteria$dependence_scope %in% c(.csdg_default_dependence_scope(), "all"))
  scope = .csdg_resolve_dependence_scope(claim, new_imp, if (!from_default) criteria$dependence_scope,
    criteria$dependence_r2)
  if (from_default) {
    criteria$dependence_scope = scope$scope
    criteria$sources$dependence_scope = .csdg_dependence_scope_source(scope$source, scope$scope,
      criteria$dependence_r2)
  }
  keep = c("min_importance", "stability", "min_difference_supplied", "min_difference_value", "min_change", "max_r2",
    "dependent_groups", "factor", "level", "se_factor", "se_factor_dependent", "se_factor_r2", "cv_variance",
    "interval_rule", "mc_precision", "mc_repetitions", "dependence_scope", "dependence_r2", "tie_decision",
    "tie_ratio", "fixed", "sources")
  criteria = stats::setNames(lapply(keep, function(field) criteria[[field]]), keep)
  replaced = vapply(judgments, `[[`, character(1L), "gate")
  carried = Filter(function(j) !j$gate %in% replaced, chk$judgments %||% list())
  new_chk = .csdg_check_impl(new_claim, new_imp, criteria, c(carried, judgments), chk$note,
    origin = "independently_confirmed")
  out = .csdg_assess(new_chk, note = note)
  out$exploratory = as.data.table(.csdg_assess(chk))
  out$duplicated_rows = as.integer(overlap)
  class(out) = c("CSDGConfirmation", class(out))
  .csdg_log_claim("csdg_confirm", new_claim, new_chk, result = out$label)
  out
}

.csdg_refit_for_confirmation = function(chk, task) {
  if (!is.null(chk$source$imported_from) && !identical(chk$claim$kind, "direction")) {
    .csdg_stop("Compute xplainfi PFI on the new data and pass the result of as_csdg_importance().")
  }
  refit = chk$refit
  if (is.null(refit$resampling)) {
    .csdg_stop(paste("The check used an instantiated or grouped resampling, which cannot be applied to a new task;",
      "fit the new data with csdg_fit() and csdg_importance() and pass the result."))
  }
  supplied = setdiff(chk$source$strata_features, names(chk$source$conditional_on))
  if (length(supplied)) {
    .csdg_stop(paste("The check used supplied strata for %s, which cannot be carried to new data; compute",
      "csdg_importance() on the new data and pass the result."), .csdg_and(supplied))
  }
  fits = csdg_fit(task, refit$learners, resampling = refit$resampling, measure = refit$measure,
    labels = refit$labels, seed = if (is.na(refit$seed)) NULL else refit$seed)
  if (identical(chk$claim$kind, "direction")) return(fits)
  src = chk$source
  if (identical(src$quantity, "loco")) {
    return(csdg_loco(fits, predictors = src$loco_predictors, groups = src$groups))
  }
  csdg_importance(fits, repetitions = src$R, groups = src$groups,
    conditional = if (length(src$conditional_on)) src$conditional_on, batch_size = src$batch_size,
    seed = src$seed)
}

# The original measurement card and untrained templates are also available in historical checks.
.csdg_confirm_inputs = function(chk, features, target, positive) {
  original = chk$source$features %||% chk$claim$source$features %||% chk$measurement$predictors
  if (!length(original)) .csdg_stop("The check does not identify its original predictor set; repeat the original check.")
  if (!setequal(original, features)) {
    .csdg_stop("Confirmation requires the same predictor set. Original: %s. New: %s.",
      toString(sort(original)), toString(sort(features)))
  }
  outcome = chk$source$outcome
  old_target = outcome$target %||% chk$measurement$outcome
  if ((!is.null(old_target) && !identical(old_target, target)) ||
      (!is.null(outcome) && !identical(outcome$positive, positive))) {
    .csdg_stop("Confirmation requires the original outcome and positive class.")
  }
}

.csdg_confirm_learners = function(chk, learners, fitted_specs = NULL) {
  covered = chk$claim$covered
  original = chk$source$learner_specs %||% .csdg_learner_specs(chk$refit$learners, covered)
  current = fitted_specs[covered] %||% .csdg_learner_specs(learners, covered)
  for (id in covered) {
    if (is.null(original[[id]]) || is.null(current[[id]])) {
      .csdg_stop("The original and new learner specifications must both be available for `%s`.", id)
    }
    if (!identical(original[[id]], current[[id]])) {
      .csdg_stop("The learner specification for `%s` changed. Use the original settings, pipeline, and tuning protocol.",
        id)
    }
  }
}

.csdg_confirm_settings = function(chk, new_imp) {
  src = chk$source
  if (!identical(new_imp$loss, src$loss)) {
    .csdg_stop("`new` uses the loss %s; the check used %s.", new_imp$loss, src$loss)
  }
  if (!identical(chk$claim$kind, "direction")) {
    if (!identical(src$imported_from, new_imp$imported_from)) {
      .csdg_stop("Use the same PFI implementation for the original check and the new data.")
    }
    same_groups = setequal(names(new_imp$groups), names(src$groups)) &&
      all(vapply(names(src$groups), function(g) setequal(new_imp$groups[[g]], src$groups[[g]]), logical(1L)))
    if (!same_groups) .csdg_stop("`new` has other groups than the check; use the same `groups`.")
    missing_conditional = setdiff(src$strata_features, new_imp$strata_features)
    if (length(missing_conditional)) {
      .csdg_stop(paste("The check compared conditional PFI of %s; `new` has none. Compute it with",
        "csdg_importance(new_imp, conditional = ...) or pass a new task."), .csdg_and(missing_conditional))
    }
    for (feature in intersect(names(src$conditional_on), new_imp$strata_features)) {
      if (!setequal(src$conditional_on[[feature]], new_imp$conditional_on[[feature]] %||% character())) {
        .csdg_stop("Conditional PFI of %s is conditioned on other predictors than in the check.", feature)
      }
    }
    if (!is.na(src$R) && !identical(as.integer(new_imp$repetitions), as.integer(src$R))) {
      .csdg_warn("`new` uses %d permutations per fold; the check used %d.", new_imp$repetitions, src$R)
    }
  }
  if (!identical(as.integer(new_imp$fits$K), as.integer(src$K))) {
    .csdg_warn("`new` uses %d folds; the check used %d, so the stability criterion counts other folds.",
      new_imp$fits$K, src$K)
  }
  invisible(TRUE)
}

.csdg_confirmation_claim = function(claim, chk, new_imp) {
  fits = new_imp$fits
  out = claim
  if (identical(claim$kind, "direction")) {
    out$effect = .csdg_direction_effects(fits, claim$feature, claim$probs, claim$intervals)$changes
  }
  out$scope = .csdg_derived_scope(out, fits, new_imp)
  out$source = list(task_id = fits$task_id, features = fits$features,
    learner_specs = fits$learner_specs[claim$covered] %||% .csdg_learner_specs(fits$learners, claim$covered),
    loss = claim$source$loss, K = fits$K,
    R = new_imp$repetitions, data_hash = fits$data_hash, quantity = claim$source$quantity)
  out$origin = "independently_confirmed"
  out$selection = "Claim and criteria fixed in the exploratory check."
  out$record = .csdg_derived_record(out, origin = "independently_confirmed", date = format(Sys.Date()),
    time_basis = "date of the test on new data",
    selection_basis = "claim and criteria fixed in the exploratory check",
    evidence_ids = paste0(fits$task_id, ":", substr(fits$data_hash, 1L, 12L)))
  out
}

#' Export a claim assessment
#'
#' @description
#' Writes the records of a [csdg_assess()] or [csdg_confirm()] result to a directory
#' `<path>/<prefix>_csdg_assessment`: the claim card (`claim.json`), the criteria (`criteria.json`), the check table
#' (`check.csv`), the evidence records (`records.json`), the gate plan (`gate_plan.csv`), the assessment
#' (`assessment.json`), for a confirmation the exploratory assessment (`exploratory.csv`), and the claim log of the
#' session (`claim_log.csv`, see [csdg_claim_log()]).
#' The article asks researchers to report every claim they checked, not only the claims that were met; the claim log
#' lists every claim derived and every check, assessment, and test on new data of the session, so that it can be
#' reported with the assessment.
#' No models, predictions, or row-level data are written.
#' The directory is replaced atomically.
#'
#' @param x A [csdg_assess()] or [csdg_confirm()] result.
#' @param path Directory in which the export directory is created.
#' @param prefix Name prefix of the export directory; defaults to the claim id.
#' @param claim_log If `TRUE` (default), the claim log of the session is written as `claim_log.csv`.
#'
#' @return The path of the export directory, invisibly.
#' @examples
#' set.seed(1)
#' n = 200
#' x = data.frame(a = rnorm(n), b = rnorm(n), c = rnorm(n))
#' x$y = 2 * x$a + x$b + rnorm(n)
#' task = mlr3::as_task_regr(x, target = "y", id = "toy")
#' fits = csdg_fit(task, list(tree = mlr3::lrn("regr.rpart")), folds = 3)
#' imp = csdg_importance(fits, repetitions = 5)
#' res = csdg_assess(csdg_check(claim_order(imp, "a", "b"), imp))
#' dir = csdg_export_assessment(res, tempdir())
#' list.files(dir)
#' @export
csdg_export_assessment = function(x, path, prefix = NULL, claim_log = TRUE) {
  assert_class(x, "CSDGAssessment", .var.name = "x")
  assert_string(path, min.chars = 1L, .var.name = "path")
  assert_string(prefix, min.chars = 1L, null.ok = TRUE, .var.name = "prefix")
  assert_flag(claim_log, .var.name = "claim_log")
  prefix = .safe_name(prefix %||% x$claim$id)
  target = file.path(path, paste0(prefix, "_csdg_assessment"))
  chk = x$check
  criteria = chk$criteria
  criteria$min_difference = as.list(criteria$min_difference)
  criteria$tau = as.list(criteria$tau)
  plan = as.data.table(chk$plan)
  plan[, required_components := as.character(required_components)]
  log = if (claim_log) csdg_claim_log()
  .atomic_dir(target, function(dir) {
    .write_json(.card_to_list(x$claim$record), file.path(dir, "claim.json"))
    .write_json(criteria, file.path(dir, "criteria.json"))
    .write_csv(chk$table, file.path(dir, "check.csv"))
    .write_json(lapply(chk$records, .card_to_list), file.path(dir, "records.json"))
    .write_csv(plan, file.path(dir, "gate_plan.csv"))
    .write_json(as.list(as.data.table(x)), file.path(dir, "assessment.json"))
    if (inherits(x, "CSDGConfirmation")) .write_csv(x$exploratory, file.path(dir, "exploratory.csv"))
    if (claim_log) .write_csv(log, file.path(dir, "claim_log.csv"))
  })
  invisible(target)
}
