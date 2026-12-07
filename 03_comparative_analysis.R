library(dplyr)

# 1. Read the STM results and the reviewed topic map
input_dir <- "STM_outputs_full"
output_dir <- "analysis_outputs"

nordic <- read.csv(file.path(input_dir, "STM_theta_Nordic.csv"))
china <- read.csv(file.path(input_dir, "STM_theta_China.csv"))
topic_map <- read.csv(file.path(input_dir, "topic_map.csv"))

stopifnot(all(c("region", "topic", "category") %in% names(topic_map)))
topic_map$category <- trimws(topic_map$category)
stopifnot(all(topic_map$region %in% c("Nordic", "China")),
          all(topic_map$category %in% c("Soft", "Hard", "Neutral")))

# 2. Calculate governance topic shares for each document
score_documents <- function(theta, region_name) {
  topics <- grep("^V[0-9]+$", names(theta), value = TRUE)
  map <- filter(topic_map, region == region_name)

  stopifnot(nrow(theta) > 0, length(topics) > 0,
            all(c("doc_id", "region", "year") %in% names(theta)),
            all(theta$region %in% region_name),
            setequal(topics, map$topic), !anyDuplicated(map$topic))

  values <- as.matrix(theta[, topics, drop = FALSE])
  stopifnot(is.numeric(values), all(is.finite(values)), all(values >= 0),
            all(abs(rowSums(values) - 1) < 1e-6))

  theta$Soft <- rowSums(values[, map$topic[map$category == "Soft"], drop = FALSE])
  theta$Hard <- rowSums(values[, map$topic[map$category == "Hard"], drop = FALSE])
  theta$Neutral <- rowSums(values[, map$topic[map$category == "Neutral"], drop = FALSE])

  theta %>% mutate(total = Soft + Hard + Neutral,
                   Soft_share = Soft / total,
                   Hard_share = Hard / total,
                   Neutral_share = Neutral / total) %>%
    select(-total)
}

nordic <- score_documents(nordic, "Nordic")
china <- score_documents(china, "China")

# 3. Compare Nordic and Chinese governance topic shares
soft_test <- tryCatch(
  t.test(nordic$Soft_share, china$Soft_share), error = function(e) NULL)
hard_test <- tryCatch(
  t.test(nordic$Hard_share, china$Hard_share), error = function(e) NULL)

print(soft_test)
print(hard_test)

# Summarise the Welch tests and Hedges' g (Nordic minus China).
comparison <- function(metric, test, x, y) {
  n1 <- length(x)
  n2 <- length(y)
  g <- NA_real_

  if (is.null(test) || !is.finite(test$statistic)) {
    warning(metric, ": Welch test unavailable (check sample size and variation).")
    test <- list(statistic = NA_real_, parameter = NA_real_, p.value = NA_real_,
                 conf.int = c(NA_real_, NA_real_))
  } else {
    pooled_sd <- sqrt(((n1 - 1) * var(x) + (n2 - 1) * var(y)) / (n1 + n2 - 2))
    J <- 1 - 3 / (4 * (n1 + n2) - 9)
    g <- J * (mean(x) - mean(y)) / pooled_sd
  }

  data.frame(metric = metric, n_nordic = n1, n_china = n2,
             mean_nordic = mean(x), mean_china = mean(y),
             difference = mean(x) - mean(y), t = unname(test$statistic),
             df = unname(test$parameter), p_value = test$p.value,
             ci_lower = test$conf.int[1], ci_upper = test$conf.int[2],
             hedges_g = g)
}

results <- bind_rows(
  comparison("Soft_share", soft_test, nordic$Soft_share, china$Soft_share),
  comparison("Hard_share", hard_test, nordic$Hard_share, china$Hard_share)
)
print(results)

# 4. Save the scoring table and comparison results
dir.create(output_dir, recursive = TRUE, showWarnings = FALSE)
write.csv(nordic, file.path(output_dir, "STM_theta_scored_Nordic.csv"), row.names = FALSE)
write.csv(china, file.path(output_dir, "STM_theta_scored_China.csv"), row.names = FALSE)
write.csv(topic_map, file.path(output_dir, "topic_classification.csv"), row.names = FALSE)
write.csv(results, file.path(output_dir, "comparative_stats.csv"), row.names = FALSE)

# 5. Visualise the two regional distributions
png(file.path(output_dir, "box_soft_share.png"), width = 1000, height = 800, res = 140)
boxplot(list(Nordic = nordic$Soft_share, China = china$Soft_share),
        ylab = "Soft governance topic share", ylim = c(0, 1),
        col = c("#9EC5E5", "#E6B8A2"))
dev.off()

png(file.path(output_dir, "box_hard_share.png"), width = 1000, height = 800, res = 140)
boxplot(list(Nordic = nordic$Hard_share, China = china$Hard_share),
        ylab = "Hard governance topic share", ylim = c(0, 1),
        col = c("#9EC5E5", "#E6B8A2"))
dev.off()
