#' Function to sum up the results of the positive and negative words
#'
#' @description
#' Returns a list containing positive and negative matches, counts of positive and negative
#' words, ratio and overall sentiment.
#'
#'@param text_words A vector of preprocessed words returned by the function [preprocess_text()]
#'@param positive_words A vector of positive words. If not specified, the built-in positive words are used as default.
#'@param negative_words A vector of negative words. If not specified, the built-in negative words are used as default.
#'
#'@examples
#'\dontrun{
#'sum_words(text_words, positive_words, negative_words)
#'}
#'
#'@export
sum_words <- function(text_words,
                      positive_words = SemanticAlgorithm::positive_words,
                      negative_words = SemanticAlgorithm::negative_words) {
  positive_matches <- compare_text(text_words, positive_words)
  negative_matches <- compare_text(text_words, negative_words)
  positive_count <- length(positive_matches)
  negative_count <- length(negative_matches)

  ratio <- positive_count / negative_count
  sentiment <- if (ratio > 1) {
    "Positive"
  } else if (ratio < 1) {
    "Negative"
  } else {
    "Neutral"
  }

  return(list(
    positive_matches = positive_matches,
    negative_matches = negative_matches,
    positive_count = positive_count,
    negative_count = negative_count,
    ratio = ratio,
    sentiment = sentiment
  ))
}
