#Litzia I. Galvan Martinez
#target function: MCC, Package: rarefun
#Objective: To optimize and speed up MCC function 
#Fast function based on the source code (mcc)
#bootstrap parallel with this fast function
#compare the speed with benchmark
#Packages
library(profvis)
library(datasets)
#dataset to compare
#Generating the data
set.seed(500)
x = sample(c(0,1), size = 100000, replace = TRUE)
y = sample(c(0,1), size = 100000, replace = TRUE)
#Profvis to check the baseline and look for bottlenecks
profvis::profvis(fast(x, y, positive_class = 1))
#Checking for NAs
x = c(x, NA)
y = c(NA, y)
#run function with NA values.
fast(x, y)
#FIRST COMMIT- done.
#bottleneck diagnosis
fast(x, y, positive_class = 1, ts = TRUE)
#Testing bottleneck
#profvis looks for the bottleneck
#benchmark allows to compare the speed.
bench::mark(
  CPU1  = fast(x, y, positive_class = 1, ts = TRUE, bootstrap_reps = 1500),
  CPU4 = fast(x, y, positive_class = 1, ts = TRUE, bootstrap_reps = 1500,
                   parallel = "snow", ncpus = 4),
  iterations = 5, check = FALSE
)

#Equivalence & Defensive Edge-Case Testing
#Fast
set.seed(500)
fast1 = fast(x, y)
#ORIGINAL
set.seed(500)
original1 = original(x, y)

#running both functions to check output differences
all.equal(fast1, original1)
#Result was true after this test.

#running function
fast = function (x, y, positive_class = NULL, bootstrap_reps = 1500, 
          confidence = 0.95, ts = FALSE, l = 5, sim = "fixed", ...)
{
  x_name <- deparse(substitute(x))
  y_name <- deparse(substitute(y))
  calculate_mcc_from_counts <- function(counts) {
    TP <- as.numeric(counts[1])
    FN <- as.numeric(counts[2])
    FP <- as.numeric(counts[3])
    TN <- as.numeric(counts[4])
    numerator <- TP * TN - FP * FN
    denominator_parts <- c(TP + FP, TP + FN, TN + FP, TN + 
                             FN)
    if (any(denominator_parts == 0)) {
      return(0)
    }
    denominator <- sqrt(prod(denominator_parts))
    numerator/denominator
  }
  encode_pair_codes <- function(x_binary, y_binary) {
    4L - (2L * as.integer(x_binary)) - as.integer(y_binary)
  }
  build_confusion_matrix <- function(counts, ordered_levels, 
                                     xname, yname) {
    dimnames_list <- list(ordered_levels, ordered_levels)
    names(dimnames_list) <- c(xname, yname)
    matrix(counts, nrow = 2, byrow = TRUE, dimnames = dimnames_list)
  }
  calculate_bootstrap_mcc <- function(data) {
    counts <- tabulate(as.integer(data), nbins = 4L)
    calculate_mcc_from_counts(counts)
  }
  if (length(x) != length(y)) {
    stop("Input vectors 'x' and 'y' must have the same length.")
  }
  if (length(x) == 0) {
    stop("Input vectors must not be empty.")
  #New warning: If sample size is <34, then Chi-squared approximation may be incorrect.
  }
  if (length(x) <34 || length(y) <34) {
    warning("If sample size is <34, then Chi-squared approximation may be incorrect")
  }
  unique_values <- sort(unique(c(as.character(x), as.character(y))))
  if (length(unique_values) < 2) {
    warning("Only one class is present in the data. MCC and related stats cannot be calculated.")
    return(list(confusion_matrix = NA, chi_square_test = NA, 
                mcc = NA, mcc_bootstrap_pv = NA, mcc_bootstrap_ci = NA, 
                mcc_bootstrap_reps = bootstrap_reps, positive_class = if (!is.null(positive_class)) positive_class else unique_values[1], 
                confidence = confidence, ts = ts))
#NA Check was added for x and y values.
  }
  if (anyNA(x) || anyNA(y)) { stop("NA values found at positions: ", 
                                 paste(which(is.na(x) | is.na(y)), collapse = ", "))
#Redundant line of code was removed "Data contains more than two unique values..."
}
if (length(unique(x)) > 2) {
  stop("'x' vector must be binary (contain at most two unique values).")
#Check for Y was added for more than two values.  
}
  if (length(unique(y)) > 2) {
    stop("'y' vector must be binary (contain at most two unique values).")
  }
  if (!is.logical(ts) || length(ts) != 1) {
    stop("`ts` must be a single logical value (TRUE or FALSE).")
  }
  if (!is.numeric(bootstrap_reps) || length(bootstrap_reps) != 
      1 || bootstrap_reps < 0 || bootstrap_reps != round(bootstrap_reps)) {
    stop("`bootstrap_reps` must be a single non-negative integer.")
  }
  if (!is.numeric(confidence) || length(confidence) != 1 || 
      confidence <= 0 || confidence >= 1) {
    stop("`confidence` must be a single numeric value between 0 and 1 (0 < confidence < 1).")
  }
  if (bootstrap_reps > 0 && !requireNamespace("boot", quietly = TRUE)) {
    stop("Package 'boot' is required for bootstrapping. Please install it using install.packages('boot').")
  }
  if (is.null(positive_class)) {
    if (is.logical(x)) {
      positive_class <- TRUE
    }
    else if (is.numeric(x) && all(x %in% c(0, 1))) {
      positive_class <- 1
    }
    else {
      positive_class <- unique_values[2]
    }
    warning(paste("No positive_class specified. Inferred positive class:", 
                  positive_class))
  }
  positive_class <- as.character(positive_class)
  negative_class <- unique_values[unique_values != positive_class][1]
  ordered_levels <- c(positive_class, negative_class)
  x_binary <- as.character(x) == positive_class
  y_binary <- as.character(y) == positive_class
  pair_codes <- encode_pair_codes(x_binary, y_binary)
  conf_counts <- tabulate(pair_codes, nbins = 4L)
  conf_matrix <- build_confusion_matrix(conf_counts, ordered_levels, 
                                        x_name, y_name)
  if (any(rowSums(conf_matrix) == 0) || any(colSums(conf_matrix) == 
                                            0)) {
    warning("The confusion matrix has a row or column with all zeros. MCC is undefined and returned as NA.")
    return(list(confusion_matrix = conf_matrix, chi_square_test = NA, 
                mcc = NA, mcc_bootstrap_pv = NA, mcc_bootstrap_ci = NA, 
                mcc_bootstrap_reps = bootstrap_reps, positive_class = positive_class, 
                confidence = confidence, ts = ts))
  }
  observed_mcc <- calculate_mcc_from_counts(conf_counts)
  chi_test <- chisq.test(conf_matrix, correct = TRUE)
  bootstrap_p_val <- CI <- NA
  if (bootstrap_reps > 0) {
    if (ts) {
      boot_out <- boot::tsboot(pair_codes, statistic = calculate_bootstrap_mcc, 
                               R = bootstrap_reps, l = l, sim = sim, ...)
      mcc_boot_dist <- boot_out$t
    }
    else {
      boot_counts <- rmultinom(bootstrap_reps, size = length(pair_codes), 
                               prob = conf_counts/sum(conf_counts))
      TP <- as.numeric(boot_counts[1, ])
      FN <- as.numeric(boot_counts[2, ])
      FP <- as.numeric(boot_counts[3, ])
      TN <- as.numeric(boot_counts[4, ])
      denominator <- sqrt((TP + FP) * (TP + FN) * (TN + 
                                                     FP) * (TN + FN))
      mcc_boot_dist <- ifelse(denominator == 0, 0, (TP * 
                                                      TN - FP * FN)/denominator)
    }
#Lower and upper bounds were computed in a single quantile() call, with
#names = FALSE addition helped to make things faster, skipping labels not being used.
    pval_precision <- 1/bootstrap_reps
    alpha_seq <- seq(pval_precision, 1 - pval_precision, 
                     pval_precision)
    n_a <- length(alpha_seq)
    q <- quantile(mcc_boot_dist, c(alpha_seq / 2, 1 - alpha_seq / 2), names = FALSE)
    outside <- q[seq_len(n_a)] > 0 | q[n_a + seq_len(n_a)] < 0
    bootstrap_p_val <- if (any(outside)) alpha_seq[which.max(outside)] else 1
    
    CI <- quantile(mcc_boot_dist, probs = c((1 - confidence)/2, 
                                            1 - (1 - confidence)/2))
  }
  list(confusion_matrix = conf_matrix, chi_square_test = chi_test, 
       mcc = observed_mcc, mcc_bootstrap_pv = bootstrap_p_val, 
       mcc_bootstrap_ci = CI, mcc_bootstrap_reps = bootstrap_reps, 
       positive_class = positive_class, confidence = confidence, 
       ts = ts)
}
