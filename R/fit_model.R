prepare_data <- function(article_data, y, train_indices, test_indices, 
                         min_freq = 10, pattern_words = character(0), 
                         representation = "dtm") {
  n <- nrow(article_data)
  if (!all(train_indices %in% seq_len(n)) || !all(test_indices %in% seq_len(n))) {
    stop("The given indexes are beyond the scope of article_data.")
  }
  
  train_data <- article_data[train_indices, , drop = FALSE]
  test_data  <- article_data[test_indices, , drop = FALSE]
  
  crp_train <- create_corpus(train_data[['AbstractText']])
  words_train <- find_words(crp_train, min_freq)
  
  if (representation == "dtm") {
    x_train <- create_document_term_matrix(crp_train, words_train, pattern_words)
  } else if (representation == "tfidf") {
    x_train <- create_tfidf_matrix(crp_train, words_train)
  } else {
    stop("Invalid representation. Use 'dtm' or 'tfidf'.")
  }
  
  crp_test <- create_corpus(test_data[['AbstractText']])
  if (representation == "dtm") {
    x_test <- create_document_term_matrix(crp_test, words_train, pattern_words)
  } else if (representation == "tfidf") {
    x_test <- create_tfidf_matrix(crp_test, words_train)
  }
  
  y_train <- y[train_indices]
  y_test  <- y[test_indices]
  
  list(
    x_train = x_train,
    x_test  = x_test,
    y_train = y_train,
    y_test  = y_test
  )
}



#' Calculate Weights for Oversampling Based on Target Proportion
#'
#' This function computes a weight vector for a binary response variable such that,
#' when used in weighted bootstrapping (e.g., in Random Forest), the effective proportion
#' of observations with y == 1 in the sample approximates the specified target.
#'
#' @param y A numeric vector of binary class labels (0 and 1).
#' @param y_target A numeric value (between 0 and 1, exclusive) representing the desired
#'   proportion of observations with y == 1 in the bootstrap sample.
#'
#' @return A numeric vector of weights of the same length as y. Observations with y == 1
#'   are assigned a weight calculated to achieve the target proportion, and observations
#'   with y == 0 are assigned a weight of 1.
#'
#' @examples
#' set.seed(123)
#' y <- sample(c(0, 1), size = 1000, replace = TRUE, prob = c(0.9, 0.1))
#' weights <- calculate_weights(y, 0.3)
#' table(y)
#' table(y, weights)
#'
#' @export
calculate_weights <- function(y, y_target) {
  x <- mean(y == 1)
  if (x == 0 || x == 1) {
    stop("The vector y must contain both 0 and 1 values.")
  }
  if (y_target <= 0 || y_target >= 1) {
    stop("y_target must be a value between 0 and 1 (exclusive).")
  }
  w1 <- (y_target * (1 - x)) / ((1 - y_target) * x)
  weights <- ifelse(y == 1, w1, 1)
  return(weights/sum(weights))
}




#' Fit a Model Using randomForest or xgboost
#'
#' This function fits a classification model using either `randomForest` or `xgboost`, depending on the specified model type.
#'
#' @param x A data frame or matrix containing the predictor variables.
#' @param y A vector containing the response variable. For `randomForest`, this should be a factor; for `xgboost`, it will be converted to numeric.
#' @param model_type A character string specifying the model type. Supported values are `"rf"` for `randomForest` and `"xgb"` for `xgboost`.
#' @param params A list of additional parameters to pass to the underlying model function. For `randomForest`, these are parameters specific to the `randomForest` function.
#' @param random_state Random seed for model initialization 
#'
#' @return A fitted model object. The class of the object depends on the chosen model type: `"randomForest"` for `randomForest` or `"xgb.Booster"` for `xgboost`.
#'
#' @details
#' - For `"rf"`, the function calls `randomForest` with the provided data and parameters.
#' - For `"xgb"`, the function converts `x` to a matrix and `y` to a numeric vector, then fits an `xgboost` model with a fixed number of rounds and objective.
#'
#' @importFrom randomForest randomForest
#' @importFrom xgboost xgboost
#' @export
fit <- function(x, y, model_type, params, random_state = 1) {
  if (!is.null(random_state)) {
    set.seed(random_state)
  }
  if (model_type == "rf") {
    all_params <- append(list(x = x, y = as.factor(y)), params)
    model <- do.call(randomForest, all_params)
  } else if (model_type == "xgb") {
    x_mat <- as.matrix(x)
    y_vec <- as.numeric(y) 
    # Ensure params contains valid keys for xgboost
    default_params <- list(
      data = x_mat,
      label = y_vec,
      nrounds = 10,
      objective = "multi:softmax",
      num_class = 2 # Dynamically infer number of classes
    )
    all_params <- modifyList(default_params, params)
    model <- do.call(xgboost, all_params)
  } else {
    stop("Unknown model type. Supported types are 'randomForest' and 'xgboost'.")
  }
  return(model)
}


#' Adjust the mtry Parameter for Random Forest Models
#'
#' This function adjusts the \code{mtry} parameter based on the total number of predictors.
#' If \code{mtry_value} is numeric, it is interpreted as a fraction of predictors (and must lie in (0, 1))
#' and is multiplied by \code{n_features} to obtain the actual number of features. If \code{mtry_value}
#' is a character, it must be either \code{"sqrt"} or \code{"log2"}, and the function computes the value
#' using \code{sqrt(n_features)} or \code{log2(n_features)} respectively.
#'
#' @param mtry_value A numeric value in the interval (0, 1) representing the fraction of predictors to be used,
#' or a character string \code{"sqrt"} or \code{"log2"}.
#' @param n_features An integer representing the total number of predictors. Must be a positive value.
#'
#' @return An integer representing the adjusted \code{mtry} value.
#'
#' @examples
#' # Example with a numeric mtry_value:
#' # For 100 predictors and mtry_value of 0.1, the adjusted mtry is round(0.1 * 100) = 10.
#' adjust_mtry(0.1, 100)
#'
#' # Example with character mtry_value "sqrt":
#' # For 100 predictors, the adjusted mtry is round(sqrt(100)) = 10.
#' adjust_mtry("sqrt", 100)
#'
#' # Example with character mtry_value "log2":
#' # For 100 predictors, the adjusted mtry is round(log2(100)).
#' adjust_mtry("log2", 100)
#'
#' @export
adjust_mtry <- function(mtry_value, n_features) {
  # Validate n_features
  if (!is.numeric(n_features) || length(n_features) != 1 || n_features < 1) {
    stop("n_features must be a positive integer")
  }
  
  if (is.numeric(mtry_value)) {
    # Ensure numeric mtry_value is a fraction in (0,1)
    if (mtry_value <= 0 || mtry_value >= 1) {
      stop("When numeric, mtry_value must be in the interval (0, 1)")
    }
    return(round(mtry_value * n_features))
  } else if (is.character(mtry_value)) {
    if (length(mtry_value) != 1) {
      stop("mtry_value must be a single character string")
    }
    if (mtry_value == "sqrt") {
      return(round(sqrt(n_features)))
    } else if (mtry_value == "log2") {
      return(round(log2(n_features)))
    } else {
      stop("Invalid mtry string: ", mtry_value)
    }
  } else {
    stop("mtry must be either numeric or character")
  }
}


#' Perform Cross-Validation Scoring for a Model
#'
#' @description
#' This function performs cross-validation by splitting the data, fitting a specified model on each training set, and computing evaluation metrics on both the training and test sets for each specified threshold. It returns both detailed fold-level scores and aggregated scores across folds.
#'
#' @param x A data frame or matrix containing the predictor variables.
#' @param y A vector of response variable values.
#' @param model_type A character string specifying the type of model to fit.
#' @param params A list of parameters for model fitting. For example, it may include \code{mtry} which will be adjusted based on the number of predictors.
#' @param cv A list of cross-validation splits. Each element of the list should be a list with components \code{train} and \code{test} indicating the indices for training and testing, respectively.
#' @param metric A function to evaluate model predictions. It should accept two arguments (predicted and true values) and return a numeric score.
#' @param min_freq An integer specifying the minimum frequency threshold for including features. Default is \code{20}.
#' @param pattern_words A character vector of words used for pattern matching during data preparation. Default is an empty vector.
#' @param threshold A numeric value or vector of threshold values to convert predicted probabilities into class predictions. Default is \code{0.5}.
#' @param representation A character string specifying the representation to use ("dtm" or "tfidf"). Default is \code{"dtm"}.
#'
#' @details
#' The function iterates over each cross-validation split provided in \code{cv}. For each fold, it:
#' \enumerate{
#'   \item Prepares the data using the \code{prepare_data} function with the provided \code{min_freq}, \code{pattern_words}, and \code{representation}.
#'   \item Adjusts model parameters (e.g., \code{mtry}) based on the dimensions of the training data.
#'   \item Fits the model using the \code{fit} function on the training data.
#'   \item Predicts probabilities for both training and test sets.
#'   \item For each threshold provided, converts the probabilities to class predictions using \code{convert_probabilities} and computes the evaluation metrics on both the training and test sets.
#' }
#' The function aggregates the scores across folds for each threshold and returns a list containing both the aggregated and detailed fold results.
#'
#' @return A list with two components:
#' \describe{
#'   \item{aggregated}{A data frame containing the mean training and test scores (\code{train_score} and \code{test_score}) for each threshold across all folds.}
#'   \item{scores}{A data frame with detailed scores for each fold and threshold, including the fold number, threshold value, training score, test score, and the name of the metric function used.}
#' }
#' 
#' @importFrom stats aggregate predict
#' @importFrom utils modifyList
#'
#' @export
cross_val_score <- function(x, y, model_type, params, cv, metric, 
                            min_freq = 20, pattern_words = character(0), 
                            threshold = 0.5, representation = "dtm") {
  # Ensure threshold is a numeric vector
  thresholds <- threshold
  if (!is.numeric(thresholds)) {
    stop("threshold must be numeric")
  }
  
  # Loop over cross-validation splits
  scores_list <- lapply(seq_along(cv), function(i) {
    split <- cv[[i]]
    data <- prepare_data(x, y, split$train, split$test, 
                         min_freq = min_freq, 
                         pattern_words = pattern_words, 
                         representation = representation)
    
    # Adjust parameters (e.g., mtry) using training data dimensions
    local_params <- params
    if (!is.null(local_params$mtry)) {
      local_params$mtry <- adjust_mtry(local_params$mtry, ncol(data$x_train))
    }
    
    # Train the model only once for this fold
    model <- fit(data$x_train, data$y_train, model_type, local_params)
    
    # Get predicted probabilities once for both training and test sets
    y_test_prob  <- predict(model, newdata = as.matrix(data$x_test), type = "prob")[, 2]
    y_train_prob <- predict(model, newdata = as.matrix(data$x_train), type = "prob")[, 2]
    
    # For each threshold, compute the metrics without retraining the model
    fold_results <- lapply(thresholds, function(t) {
      y_test_pred  <- convert_probabilities(y_test_prob, threshold = t)
      y_train_pred <- convert_probabilities(y_train_prob, threshold = t)
      
      train_score <- metric(y_train_pred, as.numeric(data$y_train))
      test_score  <- metric(y_test_pred, as.numeric(data$y_test))
      
      data.frame(
        fold        = i,
        threshold   = t,
        train_score = train_score,
        test_score  = test_score
      )
    })
    
    do.call(rbind, fold_results)
  })
  
  # Combine all fold results into one data frame
  results_df <- do.call(rbind, scores_list)
  results_df$metric <- deparse(substitute(metric))
  
  # Aggregate scores by threshold across folds
  aggregated <- aggregate(cbind(train_score, test_score) ~ threshold, 
                          data = results_df, FUN = mean)
  
  list(aggregated = aggregated, scores = results_df)
}




