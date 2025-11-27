library(peptideAssessment)
library(randomForest)
library(dplyr)
library(readxl)
devtools::load_all()



###########
# DATA READ

#############################################################################
article_data = read_xlsx("./inst/extdata/potential_tools.xlsx")
head(article_data)

data = article_data |>   
  mutate(y = ifelse(Tool == TRUE, 1, 0)) |>
  select(c(ArticleTitle, AbstractText, y))




rm(article_data)
#############################################################################



split = train_test_split(data, data$y, train_size = 0.7, stratify = data$y, random_state = 1)
x_train = split$x_train; x_test = split$x_test
y_train = split$y_train; y_test = split$y_test

# min_frequency = 30
# 
# corpus_train <- create_corpus(x_train[['AbstractText']])
# corpus_test <- create_corpus(x_test[['AbstractText']])
# 
# 
# words_train  <- find_words(corpus_train, min_frequency)


# dtm_train <- create_document_term_matrix(corpus_train, words_train, pattern_words = character(0))
# dtm_test  <- create_document_term_matrix(corpus_test, words_train, pattern_words = character(0))
cv = cross_validation_split(x = x_train, stratify = y_train, n_splits = 10, random_state = 1)


#############################################################################

#############################################################################
#############################################################################
# Define grid search parameters

# For mtry, we allow both numeric fractions and character strings ("sqrt", "log2")

mtry_values    <- list("sqrt", "log2", 0.1, 0.3, 0.5)
nodesize_values <- c(1, 2, 3, 5, 10)
ntree_values    <- c(100, 200, 500)
threshold_seq <- seq(0.06, 0.5, 0.02)
class_values <- seq(0.1, 0.6, 0.1)
min_freq_values <- c(3, 7, 10, 20, 30)



# Define file names for caching and final CSV output.
cache_file  <- "./inst/peptide/peptide_grid_search_cache.rds"
results_csv <- "./inst/peptide/peptide_grid_search_results.csv"

# Load previously computed results if the cache file exists.
if (file.exists(cache_file)) {
  grid_results <- readRDS(cache_file)
} else {
  grid_results <- list()
}

#############################################################################
# Grid search loop with added class_values and min_freq_values
# Loop over hyperparameter combinations
for (nt in ntree_values) {
  for (m in mtry_values) {
    for (ns in nodesize_values) {
      for (class_val in class_values) {
        for (mf in min_freq_values) {
          # Convert m to string for consistent naming
          m_str <- if (is.numeric(m)) as.character(m) else m
          
          # Create a key prefix without the threshold since threshold_seq is static
          key_prefix <- paste0("mtry_", m_str, "_nodesize_", ns, "_ntree_", nt,
                               "_class_", class_val, "_minfreq_", mf, "_")
          
          # Check if any result with this prefix already exists
          if (any(grepl(paste0("^", key_prefix), names(grid_results)))) {
            message("Skipping parameter combination: ", key_prefix)
            next
          }
          
          # Set up model parameters
          params <- list(
            ntree    = nt,
            nodesize = ns,
            mtry     = m,  # numeric or character ("sqrt", "log2")
            classwt  = c(1/class_val, 1/(1 - class_val))
          )
          
          # Compute cross-validation scores (returns results for each threshold)
          cv_scores <- cross_val_score(
            x = x_train,
            y = y_train,
            model_type = "rf",
            params = params,
            cv = cv,
            metric = compute_f1_score,
            threshold = threshold_seq,
            min_freq = mf
          )
          
          aggregated <- cv_scores$aggregated
          
          # Store each threshold result under a unique key
          for (row_idx in seq_len(nrow(aggregated))) {
            t_val <- aggregated$threshold[row_idx]
            key <- paste0(key_prefix, "threshold_", t_val)
            
            grid_results[[key]] <- list(
              key              = key,
              mtry             = m_str,
              nodesize         = ns,
              ntree            = nt,
              class_val        = class_val,
              min_freq         = mf,
              threshold        = t_val,
              mean_train_score = aggregated$train_score[row_idx],
              mean_test_score  = aggregated$test_score[row_idx]
            )
            
            message("Completed key: ", key)
          }
          
          # Save intermediate results after each full parameter combination
          saveRDS(grid_results, file = cache_file)
        }
      }
    }
  }
}

#############################################################################


results_df <- do.call(rbind, lapply(grid_results, as.data.frame))
results_df <- as.data.frame(results_df, stringsAsFactors = FALSE, row.names = 1:nrow(results_df))

# Write the final results to a CSV file.
write.csv(results_df, file = results_csv, row.names = FALSE)

message("Grid search complete. Results saved to: ", results_csv)
