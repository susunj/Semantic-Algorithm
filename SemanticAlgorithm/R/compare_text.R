#' Function to compare parts of text to semantically labelled positive and negative words
#'
#' @description
#' A function to compare the text to semantically labelled positive and negative words.
#'
#' @param text_words A vector containing words from the .txt document following preprocessing with [preprocess_text()]
#' @param sentiment_words A vector containing sentiment words
#'
#' @examples
#' text <- c("today", "i", "am", "happy")
#' positive <- c("happy", "joy", "great")
#' compare_text(text, positive)
#'
#' @export
compare_text <- function(text_words, sentiment_words){
  matching_words <- c()
  for (positive_negative_words in sentiment_words){
    if (endsWith(positive_negative_words, "*")){
      stem <- sub("\\*$", "", positive_negative_words)
      matches <- text_words[startsWith(text_words, stem)]
    } else {
      matches <- text_words[text_words==positive_negative_words]
    }
  matching_words <- c(matching_words, matches)
  }
  return(matching_words)
}

