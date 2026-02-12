library(tesseract)
library(magick)
library(magrittr)
library(pdftools)

#creating function to preprocess a single pdf
#reads in file path
preprocess_file <- function(pdf_file){
  processed_img <-image_read_pdf(pdf_file, density = 200)%>%
    image_deskew() %>% #straighten an image
    image_trim() %>% #remove noisy white space
    image_convert(type = "Grayscale") %>% #change to grayscale
    image_reducenoise()
  return(processed_img)
}
