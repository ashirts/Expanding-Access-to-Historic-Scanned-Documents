library(tesseract)
library(magick)
library(magrittr)
library(pdftools)

preprocess_file <- function(pdf_file, dpi = 300){
  processed_img <- image_read_pdf(pdf_file, density = dpi) %>%
    image_deskew() %>%                     # straighten an image
    image_trim() %>%                       # remove noisy whitespace
    image_convert(type = "Grayscale") %>%  # change to grayscale
    image_reducenoise()
  processed_img
}

# Run OCR on the preprocessed image sequence


run_ocr_on_preprocessed <- function(pdf_file, lang = "eng", dpi = 300) {
  eng  <- tesseract::tesseract(language = lang)
  imgs <- preprocess_file(pdf_file, dpi = dpi)
  
  n <- length(imgs)
  if (n == 0) stop("No pages found in PDF (or rasterization failed).")
  
  vapply(seq_len(n),
         function(i) tesseract::ocr(imgs[i], engine = eng),
         character(1))
}


pdf_path  <- "C:\\University\\Stat 6050\\etd_pdfs\\4684.pdf"
page_text <- run_ocr_on_preprocessed(pdf_path, lang = "eng", dpi = 300)

page_text[[10]]
