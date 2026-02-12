# Get comparison results with files with embedded text
library(boxr)
library(pdftools)
set.seed(1234)

# Get File names with embeded text from Box Folder
box_auth()
no_text_dir <- 352168410232
dir_id <- 349648641360
no_text_files <- as.data.frame(box_ls(no_text_dir))$name
all_files <- as.data.frame(box_ls(dir_id))$name 
text_files <- all_files[-which(all_files %in% no_text_files)]

# Randomly Sample 56 Files with Embeded Text
sample_files <- sample(text_files, 56)

# Move Randomly Selected Files to Folder
existing_dir <- "C:\\Users\\watri\\Documents\\Stat 5080\\Final Project\\etd_pdfs\\"
sample_dir <- "C:\\Users\\watri\\Documents\\Stat 5080\\Final Project\\sample_pdfs"
for (i in 1:length(sample_files)){
  file.copy(from = paste(existing_dir, sample_files[i], sep = ""), to = sample_dir)
}

# Run same metrics on embedded text to see results

english_vocab <- load_wordlist("C:\\Users\\watri\\Documents\\Stat 5080\\Final Project\\words.txt")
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

txt_pct_in_vocab <- rep(NA, length(sample_files))
for (i in 1:length(sample_files)){
  pdf_file <- paste(sample_dir, sample_files[i], sep = "//")
  text <- pdf_text(pdf_file)
  metrics <- evaluate_ocr_dictionary(text, english_vocab)
  txt_pct_in_vocab[i] <- metrics$pct_in_vocab
}
sample_files[which(txt_pct_in_vocab == min(txt_pct_in_vocab))]

# Compare to OCR results of Percent in Vocab
#Load in OCR results
ocr_results <- read.csv("C:\\Users\\watri\\Documents\\Stat 5080\\Final Project\\all_ocr_results_summary.csv")

ocr_pct_in_vocab <- ocr_results$heavy_pct_in_vocab

pct_in_vocab <- c(ocr_pct_in_vocab, txt_pct_in_vocab)
source <- c(rep('OCR', length(ocr_pct_in_vocab)), rep("Embedded Text", length(txt_pct_in_vocab)))

boxplot(pct_in_vocab ~ source, main = "Comparison of Dictionary Coverage Between Source of Text",
        ylab = "Percentage in Vocabulary List", xlab = "Text Source")

