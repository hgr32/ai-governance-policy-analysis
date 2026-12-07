library(QCA)

# 1. Read case data and set the analysis parameters
cases_file <- "data/derived/fsqca_cases.csv"
calibration_file <- "data/derived/fsqca_calibration.csv"
output_dir <- "fsqca_outputs"

outcome <- "trust_discourse"  # Use "trust" only with an independent trust measure.
incl_cut <- 0.85
n_cut <- 1
pri_cut <- 0

# Optional: list theoretically expected conditions; ~ means absence.
directional <- character(0)

cases <- read.csv(cases_file, colClasses = "character", check.names = FALSE)
anchors <- read.csv(calibration_file, stringsAsFactors = FALSE)

if (!"case_id" %in% names(cases) || nrow(cases) < 2 ||
    anyNA(cases$case_id) || any(!nzchar(trimws(cases$case_id))) ||
    anyDuplicated(cases$case_id) || anyDuplicated(names(cases))) {
  stop("Check case IDs and column names.")
}

required <- c("variable", "nonmembership", "crossover", "membership")
if (!all(required %in% names(anchors)) || anyNA(anchors$variable) ||
    anyDuplicated(anchors$variable) || !all(anchors$variable %in% names(cases))) {
  stop("Check calibration variables and case-data columns.")
}

conditions <- setdiff(anchors$variable, outcome)
if (!outcome %in% c("trust_discourse", "trust") ||
    !outcome %in% anchors$variable || length(conditions) == 0 ||
    any(conditions %in% c("case_id", "trust_discourse", "trust"))) {
  stop("Select the outcome and conditions in the calibration file.")
}

# 2. Fuzzy-set calibration
calibrated <- data.frame(row.names = cases$case_id)

for (i in seq_len(nrow(anchors))) {
  variable <- anchors$variable[i]
  values <- as.numeric(cases[[variable]])
  full_out <- as.numeric(anchors$nonmembership[i])
  cross <- as.numeric(anchors$crossover[i])
  full_in <- as.numeric(anchors$membership[i])

  if (any(!is.finite(values)) || any(!is.finite(c(full_out, cross, full_in)))) {
    stop("Missing or nonnumeric values/anchors for ", variable)
  }
  if (!((full_out < cross && cross < full_in) ||
        (full_in < cross && cross < full_out))) {
    stop("Check threshold order for ", variable)
  }

  calibrated[[variable]] <- calibrate(values, type = "fuzzy", method = "direct",
                                      thresholds = c(e = full_out, c = cross, i = full_in))
}

if (any(as.matrix(calibrated[, conditions, drop = FALSE]) == 0.5)) {
  warning("Some condition memberships equal 0.5; check case assignments.")
}

if (dir.exists(output_dir) && length(list.files(output_dir)) > 0) {
  stop("Choose a new output directory.")
}
dir.create(output_dir, recursive = TRUE, showWarnings = FALSE)
write.csv(data.frame(case_id = rownames(calibrated), calibrated),
          file.path(output_dir, "calibrated_cases.csv"), row.names = FALSE)

# 3. Truth table
tt <- do.call(truthTable, list(data = calibrated, outcome = outcome,
                              conditions = conditions, incl.cut = incl_cut,
                              n.cut = n_cut, pri.cut = pri_cut, complete = TRUE,
                              show.cases = TRUE, sort.by = "incl, n"))
print(tt)
capture.output(print(tt), file = file.path(output_dir, "truth_table.txt"))
write.csv(tt$tt, file.path(output_dir, "truth_table.csv"), row.names = TRUE)

# 4. Complex and parsimonious solutions
if (any(tt$tt$OUT == "1", na.rm = TRUE)) {
  complex <- minimize(tt, details = TRUE)
  parsimonious <- minimize(tt, include = "?", details = TRUE)
  print(complex)
  print(parsimonious)
  capture.output(print(complex), file = file.path(output_dir, "complex_solution.txt"))
  capture.output(print(parsimonious),
                 file = file.path(output_dir, "parsimonious_solution.txt"))

  # Intermediate solution only with explicit directional expectations.
  if (length(directional) > 0) {
    expected <- sub("^~", "", directional)
    if (!all(expected %in% conditions) || anyDuplicated(expected)) {
      stop("Check directional expectations.")
    }
    intermediate <- do.call(minimize, list(input = tt, include = "?",
                                           details = TRUE, dir.exp = directional))
    print(intermediate)
    capture.output(print(intermediate),
                   file = file.path(output_dir, "intermediate_solution.txt"))
  }
} else {
  message("No sufficient configurations at the selected cutoffs.")
}
