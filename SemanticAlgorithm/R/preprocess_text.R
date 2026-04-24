#' Function to preprocess the text
#'
#' @description
#' This function processes the text. It loads a .txt file, transforms all
#' uppercase letters to lowercase letters and creates a vector with all the
#' words in the text as separate elements.

#' @param file_path File path for the .txt file
#'
#' @examples
#' \dontrun{
#' data <- preprocess_text("mydiary.txt")
#' }
#'
#' @export
preprocess_text <- function(file_path){
  data <- read.delim(file_path, stringsAsFactors = FALSE, header = FALSE, sep = "\n", quote = "")
  text <- data[[1]]
  text <- paste(text, collapse = " ")
  text <- tolower(text)
  words <- unlist(strsplit(text, split = "[[:punct:]]|\\s+"))
  return(words)
}
