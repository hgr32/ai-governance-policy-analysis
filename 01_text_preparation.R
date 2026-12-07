library(readtext)
library(stringr)

china_dir <- "data/raw/China"
nordic_dir <- "data/raw/Nordic"
output_file <- "data/derived/AI_policy_texts_clean.csv"

# 1. List the source documents
china_paths <- sort(list.files(china_dir, pattern = "\\.(pdf|docx|txt)$",
                                full.names = TRUE, recursive = TRUE,
                                ignore.case = TRUE))
nordic_paths <- sort(list.files(nordic_dir, pattern = "\\.(pdf|docx|txt)$",
                                 full.names = TRUE, recursive = TRUE,
                                 ignore.case = TRUE))

if (!length(china_paths) || !length(nordic_paths)) {
  stop("Check the China and Nordic input folders.")
}

paths <- c(china_paths, nordic_paths)
region <- c(rep("China", length(china_paths)), rep("Nordic", length(nordic_paths)))

# 2. Extract the text
read_text <- function(path) {
  tryCatch(readtext(path, encoding = "UTF-8")$text[1],
           error = function(e) NA_character_)
}

files <- data.frame(doc_id = basename(paths), region = region)
files$year <- as.integer(str_extract(files$doc_id, "(?:19|20)\\d{2}"))
files$text <- vapply(paths, read_text, character(1), USE.NAMES = FALSE)
if (anyDuplicated(files$doc_id)) stop("Duplicate document filenames.")
if (anyNA(files$year)) warning("Missing years in some filenames.")

# 3. Clean whitespace and retain missing text as NA
files$text <- str_squish(str_replace_all(files$text, "[\\r\\n]+", " "))
files$text[!is.na(files$text) & files$text == ""] <- NA_character_

if (anyNA(files$text)) {
  warning("No extracted text for: ",
          paste(files$doc_id[is.na(files$text)], collapse = ", "))
}

dir.create(dirname(output_file), recursive = TRUE, showWarnings = FALSE)
write.csv(files, output_file, row.names = FALSE, fileEncoding = "UTF-8", na = "")
