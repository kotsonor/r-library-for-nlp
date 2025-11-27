#' Classifier accuracy
#'
#' Function compute accuracy of a classifier.
#'
#' @param y_pred predicited values
#' @param y_true true values
#'
#' @return accuracy score
#'
#' @examples
#' y_pred <- c(0, 1, 1, 0, 1, 1)
#' y_true <- c(1, 1, 0, 0, 1, 1)
#'
#' compute_accuracy(y_pred, y_true)
#'
#' @export
compute_accuracy <- function(y_pred, y_true) {
  
  if (!(all(y_pred %in% y_true))) {
    stop("All predictions must be in true values.")
  }
  sum((y_pred == y_true)) / length(y_pred)
}


#' Confusion matrix
#'
#' Function creates a confusion matrix.
#'
#' @param y_pred predicited values
#' @param y_true true values
#'
#' @return confusion matrix
#'
#' @examples
#' y_pred <- c(0, 1, 1, 0, 1, 1)
#' y_true <- c(1, 1, 0, 0, 1, 1)
#'
#' get_confusion_matrix(y_pred, y_true)
#'
#' @export
get_confusion_matrix <- function(y_pred, y_true){
  table(Predicted = y_pred, Actual = y_true)
}


#' Classifier recall
#'
#' Compute classifier recall (sensitivity) score
#'
#' @param y_pred numeric. Predicited values
#' @param y_true numeric. True values
#'
#' @return Recall score
#'
#' @examples
#' y_pred <- c(0, 1, 1, 0, 1, 1)
#' y_true <- c(1, 1, 0, 0, 1, 1)
#'
#' compute_recall(y_pred, y_true)
#'
#' @export
compute_recall <- function(y_pred, y_true) {
  if (!is.numeric(y_true) || !is.numeric(y_pred) || length(y_true) != length(y_pred)) {
    stop("Both y_true and y_pred must be numeric vectors of the same length.")
  }
  
  tp = sum(y_pred == 1 & y_true == 1)
  fn = sum(y_pred == 0 & y_true == 1)
  ifelse(tp+fn == 0, 0, tp/(tp+fn))
}


#' Classifier precision
#'
#' Compute classifier precision score
#'
#' @param y_pred numeric. Predicited values
#' @param y_true numeric. True values
#'
#' @return Precision score
#'
#' @examples
#' y_pred <- c(0, 1, 1, 0, 1, 1)
#' y_true <- c(1, 1, 0, 0, 1, 1)
#'
#' compute_precision(y_pred, y_true)
#'
#' @export
compute_precision <- function(y_pred, y_true) {
  if (!is.numeric(y_true) || !is.numeric(y_pred) || length(y_true) != length(y_pred)) {
    stop("Both y_true and y_pred must be numeric vectors of the same length.")
  }
  
  tp = sum(y_pred == 1 & y_true == 1)
  fp = sum(y_pred == 1 & y_true == 0)
  ifelse(tp+fp == 0, 0, tp/(tp+fp))
}


#' F1 Score
#'
#' Function calculates the F1 Score, which is the harmonic mean of precision and recall.
#'
#' @param y_pred numeric. Predicited values
#' @param y_true numeric. True values
#'
#' @return The F1 score
#'
#' @examples
#' y_pred <- c(0, 1, 1, 0, 1, 1)
#' y_true <- c(1, 1, 0, 0, 1, 1)
#'
#' compute_f1_score(y_pred, y_true)
#'
#' @export
compute_f1_score <- function(y_pred, y_true) {
  precision = compute_precision(y_pred, y_true)
  recall = compute_recall(y_pred, y_true)

  ifelse(precision+recall == 0, 0, 
         2 * (precision * recall) / (precision + recall))
}




#' Convert Probabilities to Binary Predictions
#'
#' This function converts a vector of predicted probabilities into binary predictions.
#' Each probability is compared to a specified threshold; if it is greater than or equal to
#' the threshold, the prediction is 1, otherwise it is 0.
#'
#' @param y_pred numeric. A vector of predicted probabilities.
#' @param threshold numeric. A threshold value to convert probabilities to binary predictions.
#'   Must be between 0 and 1 (inclusive). Default is 0.5.
#'
#' @return A numeric vector containing binary predictions (0 or 1).
#'
#' @examples
#' y_pred <- c(0.2, 0.8, 0.4, 0.6)
#' convert_probabilities(y_pred, threshold = 0.5)
#'
#' @export
convert_probabilities <- function(y_pred, threshold = 0.5) {
  if (!is.numeric(y_pred)) {
    stop("y_pred must be a numeric vector of probabilities.")
  }
  
  if (!is.numeric(threshold) || length(threshold) != 1 || threshold < 0 || threshold > 1) {
    stop("threshold must be a single numeric value between 0 and 1 (inclusive).")
  }
  
  as.numeric(y_pred >= threshold)
}


