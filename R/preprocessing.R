#' Create a Text Corpus from a Character Vector
#'
#' This function takes a character vector and creates a text corpus using the tm package.
#' It removes common English stopwords, punctuation, numbers and converts the text to lowercase.
#'
#' @param text_data A character vector containing the text data to be processed into a text corpus.
#'
#' @return A text corpus object created from the input character vector after removing stopwords,
#' punctuation, numbers and converting to lowercase.
#'
#' @examples
#' text_data <- c("This is an example sentence.", "Another sentence with some words.")
#' create_corpus(text_data)
#'
#' @import tm
#' @importFrom stringr str_replace_all
#'
#' @export
create_corpus <- function(text_data) {
  if (!is.character(text_data)) {
    stop("Input must be a character vector.")
  }

  text_data |>
    str_replace_all("</?.*?>", "") |>
    tolower() |>
    gsub("-", " ", x = _) |>
    removePunctuation() |>
    removeNumbers() |>
    removeWords(stopwords("en")) |>
    stripWhitespace() |>
    VectorSource() |>
    VCorpus() #|>
    #tm_map(stemDocument)
}


#' Create a Document Term Matrix from Text Corpus
#'
#' This function takes text corpus and a list of words to create a data matrix.
#' The data matrix consists of word counts for each document in the text corpus.
#'
#' @param data_corpus A list of character vectors, where each vector represents a document in the text corpus.
#' @param words A character vector containing the words for which the function will calculate counts in the text corpus.
#' @param pattern_words A character vector containing the pattern words for which the function will calculate counts
#' based on how many times the pattern occured in the text corpus.
#'
#' @return A data frame representing the Document Term Matrix with word counts for each document.
#'
#' @importFrom stringr str_count
#' @importFrom tm DocumentTermMatrix
#'
#' @examples
#' corpus <- list(c("apple orange apple orange banana"),
#' c("apple apple banana banana"), c("apple orange"))
#' words <- c("apple", "orange", "banana")
#' pattern_words <- c("an")
#' create_document_term_matrix(corpus, words, pattern_words)
#'
#' @export
create_document_term_matrix <- function(data_corpus, words, pattern_words = character(0)) {
  if (!is.character(data_corpus) && !inherits(data_corpus, "Corpus") &&!is.list(data_corpus)) {
    stop("'data_corpus' must be of type character, list, or a 'Corpus' object.")
  }

  if (!is.character(words) || !is.character(pattern_words)) {
    stop("'words' and 'pattern_words' must both be character vectors.")
  }

  dtm_pattern_words <- data.frame(matrix(ncol = 0, nrow = length(data_corpus)))
  if (length(pattern_words) > 0) {
    dtm_pattern_list <- lapply(data_corpus, function(ith_crp) {
      if (!is.character(ith_crp)) {
        stop("'data_corpus' must have character elements.")
      }
      word_counts_list <- lapply(pattern_words, function(ith_word) {
        str_count(ith_crp, pattern = ith_word)
      })
      as.data.frame(do.call(cbind, word_counts_list))
    })

    dtm_pattern_words <- do.call(rbind, dtm_pattern_list)
    colnames(dtm_pattern_words) <- pattern_words
  }
  dtm_words <- as.matrix(DocumentTermMatrix(data_corpus, control = list(dictionary = words)))
  dtm_words <- dtm_words[, words, drop = FALSE]
  data.frame(dtm_words, dtm_pattern_words)

}


#' Create a TF-IDF Matrix Using the tm Package
#'
#' @description
#' This function creates a TF-IDF weighted matrix from a given text corpus and a specified set of words.
#' The corpus can be provided as a character vector, a list of character vectors (each representing a document),
#' or an already constructed 'Corpus' object from the tm package.
#'
#' @param data_corpus A character vector, list of character vectors, or a 'Corpus' object where each element represents a document.
#' @param words A character vector containing the words for which the function will calculate counts in the text corpus.
#'
#' @return A matrix of TF-IDF weights, with documents as rows and the specified words as columns.
#'
#' @examples
#' \dontrun{
#'   data <- c("This is a document.", "This document is another example.")
#'   words <- c("document", "example")
#'   tfidf_matrix <- create_tfidf_matrix(data, words)
#' }
#'
#' @import tm
#'
create_tfidf_matrix <- function(data_corpus, words) {
  if (!is.character(data_corpus) && !inherits(data_corpus, "Corpus") && !is.list(data_corpus)) {
    stop("'data_corpus' must be of type character, list, or a 'Corpus' object.")
  }

  if (!is.character(words)) {
    stop("'words' must be a character vector.")
  }

  if (!inherits(data_corpus, "Corpus")) {
    if (is.list(data_corpus)) {
      data_corpus <- unlist(data_corpus)
    }
    corpus <- Corpus(VectorSource(data_corpus))
  } else {
    corpus <- data_corpus
  }

  dtm <- DocumentTermMatrix(corpus, control = list(dictionary = words))
  tfidf <- weightTfIdf(dtm)

  return(as.data.frame(as.matrix(tfidf)))
}



#' Find Words with Frequency Above a Threshold in a Text Corpus
#'
#' This function takes a text corpus and calculates the frequency of words using the
#' DocumentTermMatrix function from the tm package.
#' It then identifies and returns words with frequencies above a specified threshold.
#'
#' @param data_corpus A text corpus object containing the text data for which word frequencies will be calculated.
#' @param frequency An integer specifying the frequency threshold.
#' Words with frequencies equal to or above this threshold will be returned.
#'
#' @return A character vector containing words from the text corpus that have frequencies above the specified threshold.
#'
#' @examples
#' library(tm)
#' corpus <- Corpus(VectorSource(c("This is a sample document.", "Another document with some words.")))
#' find_words(corpus, frequency = 2)
#'
#' @importFrom tm DocumentTermMatrix
#' @importFrom tm findFreqTerms
#'
#' @export
find_words <- function(data_corpus, frequency) {
  if (!is.numeric(frequency) || length(frequency) != 1 || frequency <= 0) {
    stop("'frequency' must be a single positive numeric value.")
  }

  if (!is.character(data_corpus) && !inherits(data_corpus, "Corpus")) {
    stop("'data_corpus' must be of type character or a 'Corpus' object.")
  }

  findFreqTerms(DocumentTermMatrix(data_corpus), lowfreq = frequency)
}


#' Add Words to the List
#'
#' This function adds words to the provided list of words, ensuring that
#' no duplicates are introduced (i.e., only words not already in the list are added).
#'
#' @param words A character vector of words to be modified.
#' @param add A character vector of words to add.
#'
#' @return A character vector with the added words.
#'
#' @examples
#' words <- c("apple", "banana", "cherry")
#' add <- c("date", "elderberry")
#' add_words(words, add)
#'
#' @export
add_words <- function(words, add = character(0)) {
  if (!is.character(words) || !is.character(add)) {
    stop("Both 'words' and 'add' must be character vectors.")
  }

  c(words, setdiff(add, words))
}

#' Delete Words from the List
#'
#' This function deletes words from the provided list of words.
#'
#' @param words A character vector of words to be modified.
#' @param delete A character vector of words to delete.
#'
#' @return A character vector with the deleted words removed.
#'
#' @examples
#' words <- c("apple", "banana", "cherry")
#' delete <- c("banana")
#' delete_words(words, delete)
#'
#' @export
delete_words <- function(words, delete = character(0)) {
  if (!is.character(words) || !is.character(delete)) {
    stop("Both 'words' and 'delete' must be character vectors.")
  }

  words[!(words %in% delete)]
}

#' @export
create_document_tm_mat <- function(text_vector, labels) {
  crp = create_corpus(text_vector)
  dtm = as.matrix(TermDocumentMatrix(crp))
  
  unique_labels = unique(labels)
  tm_mat <- sapply(unique_labels, function(label) {
    rowSums(dtm[, labels == label, drop = FALSE])
  })
  colnames(tm_mat) <- paste0("class_", unique_labels)
  tm_mat
}


plot_barplot_from_tdm <- function(document_tm_mat, num_words = 10) {

  freq_dfs <- lapply(colnames(document_tm_mat), function(label) {
    freqs <- document_tm_mat[, label]
    freqs <- sort(freqs, decreasing = TRUE)
    freq_df <- data.frame(word = names(freqs), freq = freqs, label = label)
    head(freq_df, num_words)
  })

  freq_df <- do.call(rbind, freq_dfs)

  ggplot(freq_df, aes(x = reorder_within(word, freq, label), y = freq, fill = factor(label))) +
    geom_bar(stat = "identity") +
    coord_flip() +
    facet_wrap(~ label, scales = "free") +
    scale_x_reordered() +
    labs(title = paste("Top", num_words, "Popular Words in Each Label"),
         x = "Word",
         y = "Frequency",
         fill = "Label") +
    theme_minimal()
}

#' @export
plot_comparison_wordcloud <- function(document_tm_mat, max_words = 500) {

  comparison.cloud(document_tm_mat,
                   max.words = max_words,
                   random.order = FALSE,
                   scale = c(4, 0.4),
                   title.size = 1.4)
}



