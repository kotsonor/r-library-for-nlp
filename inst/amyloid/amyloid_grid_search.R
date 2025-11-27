library(peptideAssessment)
library(randomForest)
library(dplyr)
devtools::load_all()


###########
# DATA READ

#############################################################################

abstract_data <- read.csv(
  file(system.file("extdata", "pubmed_04_02_2025.csv", package = "peptideAssessment"), encoding = "UTF-8")
)


df <- read.csv(
  file(system.file("extdata", "amyloid_04_02_2025.csv", package = "peptideAssessment"))
)

df_filtered <- df %>% 
  select(1:3) |>
  rename(Reason = 3) |>
  filter(Rejection. %in% c("Useful", "Rejected"))

df_filtered_no_reviews <- df %>% 
  select(1:3) |>
  rename(Reason = 3) |>
  filter(Rejection. %in% c("Useful", "Rejected"), 
         Reason != "Review article")


convert_html <- function(x)
  sapply(x, function(text) {
    xml2::xml_text(xml2::read_html(paste0("<x>", text, "</x>")))
  }, USE.NAMES = FALSE)

greek_letters <- c("^α", "^β", "^γ", "^δ", "^κ",
                   "α", "β", "γ", "δ", "κ")
greek_letter_names <- c("Alpha", "Beta", "Gamma", "Delta", "Kappa",
                        "alpha", "beta", "gamma", "delta", "kappa")

degreekize <- function(names)
  stringi::stri_replace_all_regex(names, greek_letters, greek_letter_names, vectorize_all = FALSE)


dat <- abstract_data |>
  left_join(df_filtered |> select(PMID, Rejection.), by = "PMID") |>
  mutate(y = ifelse(Rejection. == "Useful", 1, 0)) |>
  filter(!is.na(y), 
         AbstractText != "") |>
  select(-Rejection.) %>%
  mutate(AbstractText = degreekize(convert_html(AbstractText)),
         ArticleTitle = degreekize(convert_html(ArticleTitle)))

dat2 <- abstract_data |>
  left_join(df_filtered_no_reviews |> select(PMID, Rejection.), by = "PMID") |>
  mutate(y = ifelse(Rejection. == "Useful", 1, 0)) |>
  filter(!is.na(y), 
         AbstractText != "") |>
  select(-Rejection.) %>%
  mutate(AbstractText = degreekize(convert_html(AbstractText)),
         ArticleTitle = degreekize(convert_html(ArticleTitle)))

data = dat2


#############################################################################



split = train_test_split(data, data$y, train_size = 0.7, stratify = data$y, random_state = 1)
x_train = split$x_train; x_test = split$x_test
y_train = split$y_train; y_test = split$y_test

y_pred <- x_test %>%
  mutate(
    contains_amyloid   = ifelse(grepl("\\bamyloid\\b", AbstractText, ignore.case = TRUE), 1, 0),
    contains_antibody  = ifelse(grepl("\\bantibody\\b", AbstractText, ignore.case = TRUE), 1, 0),
    contains_antibodies= ifelse(grepl("\\bantibodies\\b", AbstractText, ignore.case = TRUE), 1, 0),
    contains_aggregates= ifelse(grepl("\\baggregates\\b", AbstractText, ignore.case = TRUE), 1, 0),
    
    sum_keywords = contains_amyloid + contains_antibody + contains_antibodies + contains_aggregates,
    
    y = ifelse(sum_keywords >= 3, 1, 0)
  )

y_pred_agg <- y_pred$y

test_score = compute_f1_score(y_pred_agg, as.numeric(y_test)) |> round(digits = 2)

print(get_confusion_matrix(y_pred_agg, y_test))
print(paste0("F1 Score ", "test: ", test_score))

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

mtry_values    <- list("sqrt", 0.01, 0.03, 0.05, 0.07, 0.1, "log2")
nodesize_values <- c(1, 3, 5, 10)
ntree_values    <- c(100, 200, 300, 400, 500)
# ntree_values <- c(500)
threshold_seq <- seq(0.06, 0.5, 0.02)
class_values <- seq(0.1, 0.5, 0.1)
min_freq_values <- c(5, 7, 10, 20)



# Define file names for caching and final CSV output.
cache_file  <- "./inst/amyloid/amyloid_gs_cache.rds"
results_csv <- "./inst/amyloid/amyloid_gs_results.csv"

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





cache_file_test <- "./inst/amyloid/amyloid_gs_cache_test.rds"
if (file.exists(cache_file_test)) {
  test_results <- readRDS(cache_file_test)
} else {
  test_results <- list()
}

for (nt in ntree_values) {
  for (m in mtry_values) {
    for (ns in nodesize_values) {
      for (class_val in class_values) {
        for (mf in min_freq_values) {
          
          m_str <- if (is.numeric(m)) as.character(m) else m
          
          # Create a key prefix without the threshold since threshold_seq is static
          key_prefix <- paste0("mtry_", m_str, "_nodesize_", ns, "_ntree_", nt,
                               "_class_", class_val, "_minfreq_", mf, "_")

          
          # Check if any result with this prefix already exists
          if (any(grepl(paste0("^", key_prefix), names(test_results)))) {
            message("Skipping parameter combination: ", key_prefix)
            next
          }
          
          corpus_train <- create_corpus(x_train[['AbstractText']])
          corpus_test  <- create_corpus(x_test[['AbstractText']])
          words_train <- find_words(corpus_train, mf)
          dtm_train   <- create_document_term_matrix(corpus_train, words_train, pattern_words = character(0))
          dtm_test    <- create_document_term_matrix(corpus_test, words_train, pattern_words = character(0))
          params <- list(
            ntree    = nt,
            nodesize = ns,
            mtry     = m,
            classwt  = c(1/class_val, 1/(1 - class_val))
          )
          local_params <- params
          if (!is.null(local_params$mtry)) {
            local_params$mtry <- adjust_mtry(local_params$mtry, ncol(dtm_train))
          }
          model <- fit(dtm_train, y_train, "rf", local_params)
          y_test_prob <- predict(model, newdata = as.matrix(dtm_test), type = "prob")[,2]
          y_train_prob <- predict(model, newdata = as.matrix(dtm_train), type = "prob")[,2]
          t_results <- lapply(threshold_seq, function(t) {
            y_test_pred <- convert_probabilities(y_test_prob, threshold = t)
            test_score <- compute_f1_score(y_test_pred, as.numeric(y_test))
            data.frame(threshold = t, test_score = test_score)
          })
          t_df <- do.call(rbind, t_results)
          
          
          for (i in seq_len(nrow(t_df))) {
            t_val <- t_df$threshold[i]
            key <- paste0(key_prefix, "threshold_", t_val)
            test_results[[key]] <- list(
              key = key,
              mtry = m_str,
              nodesize = ns,
              ntree = nt,
              class_val = class_val,
              min_freq = mf,
              threshold = t_val,
              test_score = t_df$test_score[i]
            )
            message("Completed test evaluation for key: ", key)
          }
          saveRDS(test_results, file = cache_file_test)
        }
      }
    }
  }
}

test_results_df <- do.call(rbind, lapply(test_results, as.data.frame))
test_results_df <- as.data.frame(test_results_df, stringsAsFactors = FALSE, row.names = 1:nrow(test_results_df))
results_csv <- "./inst/amyloid/amyloid_gs_results_test.csv"
write.csv(test_results_df, file = results_csv, row.names = FALSE)
message("Test evaluation complete. Results saved to: ", results_csv)




test_results_df_filtered = test_results_df[, c('key', 'test_score')]
final_results_df <- left_join(results_df, test_results_df_filtered, by = "key") 
filtered <- final_results_df |> 
  select(2:10) |>
  rename(cv_score = mean_test_score)


# df = test_results_df |> filter(ntree == 500) |> arrange(desc(test_score))
# cor(final_results_df$test_score, final_results_df$mean_test_score, use = "complete.obs")
