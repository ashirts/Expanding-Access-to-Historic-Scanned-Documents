# english word list taken from https://github.com/dwyl/english-words/blob/master/words.txt


load_wordlist <- function(path) {
  vocab <- scan(path, what = character(), quiet = TRUE)
  vocab <- tolower(vocab)
  unique(vocab)
}

english_vocab <- load_wordlist("C:\\University\\Stat 6050\\words.txt")

tokenize_english <- function(text) {
  cleaned <- gsub("[^A-Za-z]+", " ", text)
  tokens  <- tolower(unlist(strsplit(cleaned, "\\s+")))
  tokens[nzchar(tokens)]
}

evaluate_ocr_dictionary <- function(ocr_text, vocab) {
  tokens <- tokenize_english(ocr_text)
  n_tokens <- length(tokens)
  
  if (n_tokens == 0L) {
    return(list(
      num_tokens       = 0L,
      unique_tokens    = 0L,
      num_in_vocab     = 0L,
      pct_in_vocab     = NA_real_,
      example_nonwords = character()
    ))
  }
  
  in_vocab <- tokens %in% vocab
  nonwords <- tokens[!in_vocab]
  
  list(
    num_tokens       = n_tokens,
    unique_tokens    = length(unique(tokens)),
    num_in_vocab     = sum(in_vocab),
    pct_in_vocab     = mean(in_vocab),
    example_nonwords = unique(nonwords)[1:min(20L, length(unique(nonwords)))]
  )
}


metrics <- evaluate_ocr_dictionary(page_text[[10]], english_vocab)
metrics
