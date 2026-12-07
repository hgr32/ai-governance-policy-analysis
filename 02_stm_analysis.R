library(readr)
library(dplyr)
library(stringr)
library(quanteda)
library(stm)

input_file <- "data/derived/AI_policy_texts_clean.csv"
output_dir <- "STM_outputs_full"
english_only <- FALSE   # Change to TRUE for an entirely English Nordic corpus
dir.create(output_dir, recursive = TRUE, showWarnings = FALSE)

# 1. Read the policy texts
policy <- read_csv(input_file, show_col_types = FALSE)
stopifnot(all(c("doc_id", "region", "year", "text") %in% names(policy)),
          !anyNA(policy$doc_id), !anyDuplicated(policy$doc_id),
          all(policy$region %in% c("Nordic", "China")))

nordic <- policy %>%
  filter(region == "Nordic", !is.na(text), str_squish(text) != "")
china <- policy %>%
  filter(region == "China", !is.na(text), str_squish(text) != "")
stopifnot(nrow(nordic) > 0, nrow(china) > 0)

# 2. Nordic texts: word tokens
nordic$text_clean <- str_to_lower(nordic$text)
nordic$text_clean <- str_replace_all(nordic$text_clean, "https?://\\S+|www\\.\\S+", " ")
nordic$text_clean <- str_replace_all(nordic$text_clean, "[^\\p{L}\\p{M}\\s]", " ")
nordic$text_clean <- str_squish(nordic$text_clean)

nordic_text <- setNames(nordic$text_clean, nordic$doc_id)
tok_nordic <- tokens(nordic_text, remove_punct = TRUE, remove_numbers = TRUE)

if (english_only) {
  tok_nordic <- tokens_remove(tok_nordic, stopwords::stopwords("en"))
}

dfm_nordic <- dfm(tok_nordic)
dfm_nordic <- dfm_trim(dfm_nordic, min_termfreq = 5)

# 3. Chinese texts: character bigrams and trigrams
china$text_clean <- str_replace_all(china$text, "[^\\p{Han}\\sA-Za-z0-9]", " ")
china$text_clean <- str_squish(china$text_clean)
china_text <- setNames(china$text_clean, china$doc_id)

tok_china <- tokens(china_text, what = "character")
tok_china <- tokens_keep(tok_china, pattern = "^\\p{Han}$", valuetype = "regex")
tok_china <- tokens_ngrams(tok_china, n = 2:3)

dfm_china_all <- dfm(tok_china)
dfm_china <- dfm_trim(dfm_china_all, min_termfreq = 10)
if (nfeat(dfm_china) < 200) {
  dfm_china <- dfm_trim(dfm_china_all, min_termfreq = 5)
}

# 4. Remove empty documents and align the metadata
dfm_nordic <- dfm_nordic[ntoken(dfm_nordic) > 0, ]
dfm_china <- dfm_china[ntoken(dfm_china) > 0, ]
stopifnot(ndoc(dfm_nordic) > 0, ndoc(dfm_china) > 0)

meta_nordic <- nordic[match(docnames(dfm_nordic), nordic$doc_id),
                      c("doc_id", "region", "year")]
meta_china <- china[match(docnames(dfm_china), china$doc_id),
                    c("doc_id", "region", "year")]

excluded <- setdiff(policy$doc_id, c(meta_nordic$doc_id, meta_china$doc_id))
if (length(excluded) > 0) message("Excluded: ", paste(excluded, collapse = ", "))

conv_nordic <- convert(dfm_nordic, to = "stm", docvars = meta_nordic)
conv_china <- convert(dfm_china, to = "stm", docvars = meta_china)

# 5. Fit the topic models
# Starting values for K; change these to examine other topic counts.
K_nordic <- max(3, min(5, floor(nrow(conv_nordic$meta) / 3)))
K_china <- max(3, min(8, floor(nrow(conv_china$meta) / 3)))
stopifnot(K_nordic >= 2, K_china >= 2,
          K_nordic < min(nrow(conv_nordic$meta), length(conv_nordic$vocab)),
          K_china < min(nrow(conv_china$meta), length(conv_china$vocab)))

set.seed(123)
m_nordic <- stm(documents = conv_nordic$documents,
                vocab = conv_nordic$vocab, K = K_nordic,
                init.type = "Spectral", max.em.its = 150)

set.seed(123)
m_china <- stm(documents = conv_china$documents,
               vocab = conv_china$vocab, K = K_china,
               init.type = "Spectral", max.em.its = 150)

# 6. Save topic proportions, labels and models
theta_nordic <- as.data.frame(m_nordic$theta)
names(theta_nordic) <- paste0("V", seq_len(K_nordic))
theta_nordic <- cbind(conv_nordic$meta, theta_nordic)

theta_china <- as.data.frame(m_china$theta)
names(theta_china) <- paste0("V", seq_len(K_china))
theta_china <- cbind(conv_china$meta, theta_china)

write_csv(theta_nordic, file.path(output_dir, "STM_theta_Nordic.csv"))
write_csv(theta_china, file.path(output_dir, "STM_theta_China.csv"))

capture.output(labelTopics(m_nordic, n = 12), file = file.path(output_dir, "labels_Nordic.txt"))
capture.output(labelTopics(m_china, n = 20), file = file.path(output_dir, "labels_China.txt"))

saveRDS(m_nordic, file.path(output_dir, "model_Nordic.rds"))
saveRDS(m_china, file.path(output_dir, "model_China.rds"))

# 7. Review the topics before coding Soft/Hard/Neutral in topic_map.csv
topic_map <- data.frame(
  region = c(rep("Nordic", K_nordic), rep("China", K_china)),
  topic = c(paste0("V", seq_len(K_nordic)), paste0("V", seq_len(K_china))),
  category = ""
)
write_csv(topic_map, file.path(output_dir, "topic_map_template.csv"))
if (file.exists(file.path(output_dir, "topic_map.csv"))) {
  message("Review topic_map.csv against the new topic labels.")
}
