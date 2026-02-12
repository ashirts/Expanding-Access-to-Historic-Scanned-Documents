library(pdftools)

has_text_on_page <- function(pdf_path, page = 10) {
  info <- tryCatch(pdf_info(pdf_path), error = function(e) NULL)
  if (is.null(info) || is.na(info$pages) || info$pages < page) return(FALSE)
  
  dd <- tryCatch(pdf_data(pdf_path)[[page]], error = function(e) NULL)
  if (!is.null(dd) && nrow(dd) > 0) return(TRUE)
  
  txt <- tryCatch(pdf_text(pdf_path)[page], error = function(e) "")
  nzchar(gsub("\\s+", "", txt))
}

pdf_file_path <- "C:\\University\\Stat6810\\HW4\\etd_pdfs\\"
if (has_text_on_page(pdf_path, page = 10)) cat("YES: text on page 10\n") else cat("NO: no text on page 10\n")

# Loop Through Files Detecting Text Using File names from Download Step
text <- rep(NA, length(file_names))
pdf_paths <- rep(NA, length(file_names))
for (i in 1:length(file_names)) {
  if(i%%1E2==0) cat(i, '')
  pdf_paths[i] <- paste(pdf_file_path, file_names[i], sep ="")
  if (has_text_on_page(pdf_paths[i], page = 10)) has_text = TRUE else has_text = FALSE
  text[i] <- has_text
}

no_text_pdfs <- file_names[text == FALSE]

# Copy Files With no embedded text to folder to upload to BOX
file.copy(from = pdf_paths, to = no_text_file, overwrite = TRUE)
