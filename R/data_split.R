#' Validate the inputs for train_test_split
#'
#' This is an internal helper function used to validate the inputs for the
#' `train_test_split` function. It checks the types and sizes of `x`, `y`, 
#' and `stratify` (if provided), ensuring that they are compatible for splitting.
#' It also validates the `train_size` and `test_size` parameters to ensure they 
#' are numeric and within the range of (0, 1), and that their sum equals 1 if 
#' both are provided.
#'
#' @param x A vector, matrix, or data frame representing the features.
#' @param y A vector, matrix, or data frame representing the labels.
#' @param train_size A numeric value between 0 and 1 representing the proportion
#'        of data to be used for training.
#' @param test_size A numeric value between 0 and 1 representing the proportion
#'        of data to be used for testing. The sum of `train_size` and `test_size`
#'        must equal 1 if both are provided.
#' @param stratify A vector (typically of labels) to stratify the split by.
#'        It must have the same length as `x` and `y`.
#' @param random_state An integer seed for the random number generator. Setting this ensures reproducibility of the splits. 
#'        If `NULL`, the seed is not set, and results may vary between runs.
#'
#' @return This function does not return any value. If any of the checks fail,
#'         an error is thrown. If all checks pass, the function proceeds with 
#'         the `train_test_split` function.
#' @keywords internal
validate_train_test_split <- function(x, y, train_size, test_size, stratify, random_state) {
  if (!is.vector(x) && !is.matrix(x) && !is.data.frame(x)) {
    stop("`x` must be a vector, matrix, or data frame.")
  }
  if (!is.vector(y) && !is.matrix(y) && !is.data.frame(y)) {
    stop("`y` must be a vector, matrix, or data frame.")
  }
  
  if (!is.null(stratify)) {
    if (!is.vector(stratify)) {
      stop("`stratify` must be a vector.")
    }
  }
  
  if (!is.null(random_state) && (!is.numeric(random_state) || length(random_state) != 1 || random_state != as.integer(random_state))) {
    stop("random_state must be a single integer.")
  }
  
  if (is.null(train_size) && is.null(test_size)) {
    stop("Either `train_size` or `test_size` must be provided.")
  }
  if (!is.null(train_size) && (!is.numeric(train_size) || train_size <= 0 || train_size >= 1)) {
    stop("`train_size` must be numeric and between 0 and 1.")
  }
  if (!is.null(test_size) && (!is.numeric(test_size) || test_size <= 0 || test_size >= 1)) {
    stop("`test_size` must be numeric and between 0 and 1.")
  }
  if (!is.null(train_size) && !is.null(test_size) && (train_size + test_size != 1)) {
    stop("The sum of `train_size` and `test_size` must equal 1.")
  }
  
  x_size <- ifelse(is.vector(x), length(x), nrow(x))
  y_size <- ifelse(is.vector(y), length(y), nrow(y))
  stratify_size <- if (is.null(stratify)) NULL else length(stratify)
  
  if (x_size == 1) {
    stop("`x` must have a length greater than 1 to perform splitting.")
  }
  if (x_size != y_size) {
    stop("`x` and `y` must have the same length.")
  }
  if (!is.null(stratify) && x_size != stratify_size) {
    stop("`x`, `y`, and `stratify` must have the same length.")
  }
}


#' Split Data into Training and Testing Sets
#'
#' This function splits input features and target labels into training and testing sets. 
#' The split is done randomly according to specified sizes for the training and testing sets.
#'
#' @param x A data frame, matrix, or vector representing the input features. Must not be NULL.
#' @param y A data frame, matrix, or vector representing the target labels. Must not be NULL.
#' @param train_size A numeric value between 0 and 1 indicating the proportion of the data to be used for the training set. 
#' @param test_size A numeric value between 0 and 1 indicating the proportion of the data to be used for the testing set. 
#' @param stratify (Optional) A vector indicating the class labels for stratified splitting. 
#'        If provided, the data is split in a way that preserves the proportion of the classes.
#' @param random_state An integer seed for the random number generator. Setting this ensures reproducibility of the splits. 
#'        If `NULL`, the seed is not set, and results may vary between runs.
#'
#' @return A list containing the following components:
#' \itemize{
#'   \item \code{x_train}: A data frame, matrix, or vector representing the training set input features.
#'   \item \code{x_test}: A data frame, matrix, or vector representing the testing set input features.
#'   \item \code{y_train}: A vector, data frame, or matrix representing the training set target labels.
#'   \item \code{y_test}: A vector, data frame, or matrix representing the testing set target labels.
#' }
#'
#' @examples
#' data <- data.frame(Feature1 = c(1, 2, 3, 4, 5), Feature2 = c(5, 4, 3, 2, 1))
#' labels <- c(1, 0, 1, 0, 1)
#' split_data <- train_test_split(data, labels, train_size = 0.7)
#'
#' @export
train_test_split <- function(x, y, train_size = NULL, test_size = NULL, stratify = NULL, random_state = NULL) {
  validate_train_test_split(x, y, train_size, test_size, stratify, random_state)
  
  if (!is.null(random_state)) { set.seed(random_state) }
  
  if (is.null(train_size)) {
    train_size <- 1 - test_size
  }
  
  x_size <- ifelse(is.vector(x), length(x), nrow(x))
  
  if (!is.null(stratify)) {
    unique_classes <- unique(stratify)
    train_indices <- unlist(lapply(unique_classes, function(class) {
      class_indices <- which(stratify == class)
      sample(class_indices, length(class_indices) * train_size)
    }))
    train_indices <- sample(train_indices)
  } else {
    train_indices <- sample(x_size, x_size * train_size)
  }
  
  x_train <- if (is.vector(x)) x[train_indices] else x[train_indices, ]
  x_test <- if (is.vector(x)) x[-train_indices] else x[-train_indices, ]
  
  y_train <- if (is.vector(y)) y[train_indices] else y[train_indices, ]
  y_test <- if (is.vector(y)) y[-train_indices] else y[-train_indices, ]
  
  list(
    x_train = x_train,
    x_test = x_test,
    y_train = y_train,
    y_test = y_test
  )
}


#' Validate inputs for k-fold cross-validation
#'
#' Validates the input data and parameters for k-fold cross-validation. 
#' Throws an error if the inputs are invalid and issues a warning if `n_samples < n_splits`.
#'
#' @param x A vector, matrix, or data frame representing the data to split.
#' @param n_splits Integer. Number of folds for cross-validation.
#' @return No return value; called for its side effects (errors or warnings).
#' @keywords internal
validate_kfold <- function(x, n_splits) {
  if (!(is.vector(x) || is.matrix(x) || is.data.frame(x))) {
    stop("x must be a vector, matrix, or data frame.")
  }
  if (!is.numeric(n_splits) || length(n_splits) != 1 || n_splits != as.integer(n_splits)) {
    stop("n_splits must be a single integer.")
  }
  n_samples <- ifelse(is.vector(x), length(x), nrow(x))
  if (n_samples == 0) {
    stop("x must contain at least one sample.")
  }
  if (n_splits <= 1) {
    stop("n_splits must be greater than 1.")
  }
  if (n_samples < n_splits) {
    warning("n_splits is greater than the number of samples. Some folds will be empty.")
  }
}


#' Generate k-fold cross-validation splits
#'
#' Splits data into k folds for cross-validation. Each fold contains a test set
#' and a complementary training set. Handles cases where the number of samples
#' is not evenly divisible by `n_splits`.
#'
#' @param x A vector, matrix, or data frame representing the data to split.
#' @param n_splits Integer. Number of folds for cross-validation. Default is 5.
#' @return A list of length `n_splits`, where each element is a list with:
#'   - `test`: Indices for the test set.
#'   - `train`: Indices for the training set.
#' @examples
#' # Example usage with a vector:
#' x <- 1:10
#' kfold(x, n_splits = 3)
#' 
#' # Example usage with a matrix:
#' x <- matrix(1:12, nrow = 4, ncol = 3)
#' kfold(x, n_splits = 3)
#' 
#' @export
kfold <- function(x, n_splits = 5) {
  validate_kfold(x, n_splits)
  n_samples <- ifelse(is.vector(x), length(x), nrow(x))
  if (n_samples %% n_splits == 0) {
    indices <- sample(rep(seq_len(n_splits), n_samples %/% n_splits))
  } else {
    indices <- sample(c(rep(seq_len(n_splits), n_samples %/% n_splits),
                        seq_len(n_samples %% n_splits)))
  }
  folds <- lapply(seq_len(n_splits), function(i) {
    test_indices <- which(indices == i)
    test_indices <- if (length(test_indices) == 1) test_indices else sample(test_indices)
    list(
      test = test_indices,
      train = sample(setdiff(seq_len(n_samples), test_indices))
    )
  })
  names(folds) <- paste0("fold", seq_len(n_splits))
  folds
}


#' Validate inputs for stratified k-fold cross-validation
#'
#' This internal function validates the inputs for a stratified k-fold cross-validation function. 
#' It ensures that the data `x`, the target variable `y`, and the number of splits `n_splits` meet 
#' the necessary criteria for correct functionality.
#'
#' @param x A vector, matrix, or data frame containing the data to be split.
#' @param y A vector representing the target variable. Must be a factor, character, or numeric vector.
#'          If numeric, it should represent categorical data (e.g., binary 0/1).
#' @param n_splits An integer specifying the number of folds for cross-validation. 
#'                 Must be greater than 1 and less than or equal to the number of samples in `x`.
#'
#' @details
#' - Ensures that `x` is one of the supported data structures: vector, matrix, or data frame.
#' - Validates that `n_splits` is within the permissible range.
#' - Confirms that the length of `y` matches the number of samples in `x`.
#' - Verifies that `y` is of a compatible type: factor, character, or numeric. If numeric and binary, it is converted to a factor.
#' - Checks that `y` has at least two unique classes and no class with zero samples.
#' - Issues a warning if `y` contains more than 500 unique classes, as this may affect performance.
#'
#' @return None. The function raises errors for invalid inputs and warnings for potential issues.
#'
#' @keywords internal
validate_stratified_kfold <- function(x, y, n_splits) {
  if (!(is.vector(x) || is.matrix(x) || is.data.frame(x))) {
    stop("x must be a vector, matrix, or data frame.")
  }
  
  n_samples <- ifelse(is.vector(x), length(x), nrow(x))
  if (n_samples == 0) {
    stop("x must contain at least one sample.")
  }
  
  if (!is.numeric(n_splits) || length(n_splits) != 1 || n_splits != as.integer(n_splits)) {
    stop("n_splits must be a single integer.")
  }
  
  if (n_splits <= 1 || n_splits > n_samples) {
    stop("n_splits must be greater than 1 and less than or equal to the number of samples.")
  }
  
  if (!(is.factor(y) || is.character(y) || is.numeric(y))) {
    stop("y must be a factor, character, or numeric vector.")
  }
  
  if (length(y) != n_samples) {
    stop("The length of y must be equal to the number of samples in x.")
  }
  
  
  if (length(unique(y)) < 2) {
    stop("y must contain at least two unique classes.")
  }
  
  if (length(unique(y)) > 20) {
    warning("y contains more than 20 unique classes. This may affect performance.")
  }
  
  class_counts <- table(y)
  if (any(class_counts < n_splits)) {
    classes_with_few_samples <- names(class_counts[class_counts < n_splits])
    warning("The following classes have fewer samples than the number of folds: ", paste(classes_with_few_samples, collapse = ", "))
  }
}


#' Generate stratified k-fold cross-validation splits
#'
#' Creates stratified k-fold splits for cross-validation, ensuring that each fold
#' maintains the same class distribution as the original dataset.
#'
#' @param x A vector, matrix, or data frame representing the data to split.
#' @param stratify A vector of class labels corresponding to the rows or elements of `x`.
#' @param n_splits Integer. Number of folds for cross-validation. Default is 5.
#' @return A list of length `n_splits`, where each element is a list with:
#'   - `test`: Indices for the test set.
#'   - `train`: Indices for the training set.
#'   
#' @examples
#' x <- 1:10
#' stratify <- rep(c(0, 1), each = 5)
#' stratified_kfold(x, stratify, n_splits = 5)
#'
#' @export
stratified_kfold <- function(x, stratify, n_splits = 5) {
  validate_stratified_kfold(x, stratify, n_splits)
  n_samples <- ifelse(is.vector(x), length(x), nrow(x))
  unique_classes <- unique(stratify)
  
  test_folds_by_class <- lapply(unique_classes, function(class) {
    class_indices <- which(stratify == class)
    class_kfold <- suppressWarnings(kfold(class_indices, n_splits))
    # class_kfold gives us indices from 1:length(class_indices), 
    # we have to extract the real test indices
    lapply(class_kfold, function(fold) class_indices[fold$test]) 
  })
  
  folds <- lapply(seq_len(n_splits), function(i) {
    test_indices <- unlist(lapply(test_folds_by_class, "[[", i))
    list(
      test = sample(test_indices),
      train = sample(setdiff(seq_len(n_samples), test_indices))
    )
  })
  
  names(folds) <- paste0("fold", seq_len(n_splits))
  folds
}


#' cross_validation_split
#'
#' This function splits the data into `n_splits` parts using cross-validation. Depending on the presence of 
#' the `stratify` argument, either classical K-fold cross-validation or stratified K-fold cross-validation is performed.
#'
#' If `stratify` is provided, the function performs **stratified K-fold**, ensuring that each fold contains 
#' proportionally the same class distribution as the entire dataset. 
#'
#' @param x A dataset (vector, matrix, or data frame) to be split into training and testing sets.
#' @param stratify A vector of class labels (e.g., values in a classification problem) used for stratification.
#'        If `NULL`, classic K-fold cross-validation is performed.
#' @param n_splits The number of splits (folds) to divide the data into.
#' @param random_state An integer seed for the random number generator. Setting this ensures reproducibility of the splits. 
#'        If `NULL`, the seed is not set, and results may vary between runs.
#' 
#' @return A list of `n_splits` partitions. Each element of the list contains two vectors:
#'         - `train`: indices of the data used for training,
#'         - `test`: indices of the data used for testing.
#'         
#' @examples
#' # Classic K-fold cross-validation
#' x <- 1:10
#' cross_validation_split(x, n_splits = 3)
#'
#' # Stratified K-fold cross-validation
#' x <- 1:10
#' stratify <- rep(c(0, 1), each = 5)
#' cross_validation_split(x, stratify, n_splits = 5)
#'
#' @export
cross_validation_split <- function(x, stratify = NULL, n_splits = 5, random_state = NULL) {
  if (!is.null(random_state) && (!is.numeric(random_state) || length(random_state) != 1 || random_state != as.integer(random_state))) {
    stop("random_state must be a single integer.")
  }
  if (!is.null(random_state)) { set.seed(random_state) }
  
  if (!is.null(stratify)) {
    stratified_kfold(x, stratify, n_splits = n_splits)
  } else {
    kfold(x, n_splits = n_splits)
  }
}


#' Validate Shuffle Split Parameters
#'
#' This helper function validates the input parameters for the `shuffle_split` function.
#'
#' @param x A vector, data frame or matrix containing the dataset to be split.
#' @param test_size A numeric value between 0 and 1 indicating the proportion of the dataset to include in the test split.
#' @param n_splits An integer specifying the number of splits to perform.
#' @param random_state An optional integer seed for reproducibility of the splits.
#'
#' @return None. The function raises errors for invalid inputs and warnings for potential issues.
#' @keywords internal
validate_shuffle_split <- function(x, test_size, n_splits, random_state) {
  if (!is.vector(x) && !is.matrix(x) && !is.data.frame(x)) {
    stop("`x` must be a vector, matrix, or data frame.")
  }
  if (!is.numeric(test_size) || length(test_size) != 1 || test_size <= 0 || test_size >= 1) {
    stop("`test_size` must be a single numeric value between 0 and 1.")
  }
  if (!is.numeric(n_splits) || length(n_splits) != 1 || n_splits <= 0 || n_splits != as.integer(n_splits)) {
    stop("`n_splits` must be a single positive integer.")
  }
  if (!is.null(random_state) && (!is.numeric(random_state) || length(random_state) != 1 || random_state != as.integer(random_state))) {
    stop("`random_state` must be NULL or a single integer.")
  }
}


#' Perform Shuffle Split
#'
#' This function repeatedly splits the dataset into training and testing subsets by randomly sampling indices.
#'
#' @param x A vector, data frame or matrix containing the dataset to be split.
#' @param test_size A numeric value between 0 and 1 indicating the proportion of the dataset to include in the test split.
#' @param n_splits An integer specifying the number of splits to perform.
#' @param random_state An optional integer seed for reproducibility of the splits.
#'
#' @return A list of length `n_splits`, where each element is a list containing two components:
#' - `train`: Indices of the training set.
#' - `test`: Indices of the testing set.
#'
#' @examples
#' shuffle_split(x = seq_len(10), test_size = 0.2, n_splits = 5)
#' 
#' @export
shuffle_split <- function(x, test_size = 0.3, n_splits = 10, random_state = NULL) {
  validate_shuffle_split(x, test_size, n_splits, random_state)
  if (!is.null(random_state)) {
    set.seed(random_state)
  }
  
  n_samples <- ifelse(is.vector(x), length(x), nrow(x))
  n_test <- ceiling(test_size * n_samples)
  
  folds = lapply(seq_len(n_splits), function(i) {
    test_indices <- sample(seq_len(n_samples), size = n_test)
    train_indices <- sample(setdiff(seq_len(n_samples), test_indices))
    
    list(
      train = train_indices,
      test = test_indices
    )
  })
  names(folds) <- paste0("fold", seq_len(n_splits))
  folds
}





