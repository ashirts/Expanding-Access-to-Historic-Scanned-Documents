library(tesseract)
library(magick)
library(magrittr)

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

preprocess_file_light <- function(pdf_file){
  processed_img <- image_read_pdf(pdf_file) %>%
    image_deskew()
  return(processed_img)
}

preprocess_file_heavy <- function(pdf_file){
  processed_img <- image_read_pdf(pdf_file, density = 400) %>%
    image_deskew() %>%
    image_trim() %>%
    image_convert(type = "Grayscale") %>%
    image_reducenoise()
  return(processed_img)
}

run_ocr <- function(pdf_file, lang = "eng", preprocess_pow = "light") {
  eng  <- tesseract::tesseract(language = lang)
  if (preprocess_pow == "light") {
    imgs <- preprocess_file_light(pdf_file)
  } else if (preprocess_pow == "heavy") {
    imgs <- preprocess_file_heavy(pdf_file)
  }
  
  n <- length(imgs)
  if (n == 0) stop("No pages found in PDF (or rasterization failed).")
  
  vapply(
    seq_len(n),
    function(i) tesseract::ocr(imgs[i], engine = eng),
    character(1)
  )
}

complete_run <- function(file_name){
  
  file_path <- file.path(folder_path, file_name)
  
  start_time_light <- Sys.time()
  light_results <- run_ocr(file_path, lang = "eng", preprocess_pow = "light")
  end_time_light <- Sys.time()
  light_time <- difftime(end_time_light, start_time_light)

  start_time_heavy <- Sys.time()
  heavy_results <- run_ocr(file_path, lang = "eng", preprocess_pow = "heavy")
  end_time_heavy <- Sys.time()
  heavy_time <- difftime(end_time_heavy, start_time_heavy)
  
  heavy_metrics <- evaluate_ocr_dictionary(heavy_results, english_vocab)
  light_metrics <- evaluate_ocr_dictionary(light_results, english_vocab)
  
  return(c(
    as.numeric(light_time),
    as.numeric(heavy_time),
    light_metrics$pct_in_vocab,
    heavy_metrics$pct_in_vocab
  ))
}

folder_path <- "C:\\University\\Stat 6050\\addie"

files <- list.files(folder_path, pattern = "\\.pdf$", ignore.case = TRUE)

n_files <- length(files)
results_list <- vector("list", n_files)

pb <- txtProgressBar(min = 0, max = n_files, style = 3)

for (i in seq_along(files)) {
  file_name <- files[i]
  cat("\nProcessing", i, "of", n_files, ":", file_name, "...\n")
  results_list[[i]] <- complete_run(file_name)
  setTxtProgressBar(pb, i)
}

close(pb)

results_mat <- do.call(rbind, results_list)

results_df <- data.frame(
  file               = files,
  light_time         = results_mat[, 1],
  heavy_time         = results_mat[, 2],
  light_pct_in_vocab = results_mat[, 3],
  heavy_pct_in_vocab = results_mat[, 4]
)

output_path <- file.path(folder_path, "ocr_results_summary.csv")
write.csv(results_df, output_path, row.names = FALSE)
