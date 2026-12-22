.autoiml_feature_type = function(task, feature) {
  ft = tryCatch(task$feature_types, error = function(e) NULL)
  if (is.null(ft) || !all(c("id", "type") %in% names(ft))) {
    return(NA_character_)
  }
  out = ft[id == feature, type]
  if (length(out) == 0L) {
    return(NA_character_)
  }
  out[[1L]]
}

.autoiml_pred_prob_for_class = function(pred, class_label) {
  stopifnot(inherits(pred, "PredictionClassif"))
  prob = pred$prob
  if (!class_label %in% colnames(prob)) stop("Class not found in prob: ", class_label)
  as.numeric(prob[, class_label])
}

.autoiml_pred_numeric = function(pred, task) {
  if (inherits(pred, "PredictionClassif")) {
    prob = pred$prob
    if (ncol(prob) == 1L) {
      return(as.numeric(prob[[1L]]))
    }
    if (ncol(prob) == 2L) {
      pos = task$positive %??% colnames(prob)[2L]
      return(as.numeric(prob[, pos]))
    }
    return(as.numeric(apply(as.matrix(prob), 1, max)))
  }
  if (inherits(pred, "PredictionRegr")) {
    return(as.numeric(pred$response))
  }
  stop("Unsupported prediction type: ", class(pred)[1])
}

.autoiml_predict_score = function(model, newdata, task, class_of_interest = NULL) {
  pr = model$predict_newdata(newdata)
  if (inherits(task, "TaskClassif")) {
    if (!is.null(class_of_interest)) {
      return(.autoiml_pred_prob_for_class(pr, class_of_interest))
    }
    return(.autoiml_pred_numeric(pr, task))
  }
  .autoiml_pred_numeric(pr, task)
}
