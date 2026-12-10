#Litzia I. Galvan Martinez
#Package: rarefun
#Function: mcc (Matthews Correlation Coefficient)
#Objective: write a faster version
#Packages
library(rarefun)
library(profvis)
library(bench)
library(parallel)
#Data
x <- read.csv("x_series.csv")$x
stopifnot(is.numeric(x), length(x) == 500, !anyNA(x))
# mcc() needs two binary vectors. 
b     <- as.integer(x > 0)
x_bin <- b[-1]
y_bin <- b[-length(b)]
print(table(x_bin, y_bin))
#BASELINE PROFILING
#source code
func_mcc <- rarefun::mcc            

args_base <- list(positive_class = 1, bootstrap_reps = 2000,
                  ts = TRUE, l = 5)
call_with <- function(fun, ...) do.call(fun, c(list(x_bin, y_bin), args_base))

set.seed(123)
p <- profvis(call_with(func_mcc), interval = 0.01)
print(p)
htmlwidgets::saveWidget(p, "flame_original.html")
#DEFINITIONS START
#Faster version
# MCC from the four counts. Returns 0 when a denominator term is 0.
mcc_from_counts <- function(tp, fp, fn, tn) {
  # as.numeric avoids integer overflow when the four products are multiplied
  tp <- as.numeric(tp); fp <- as.numeric(fp)
  fn <- as.numeric(fn); tn <- as.numeric(tn)
  d   <- (tp + fp) * (tp + fn) * (tn + fp) * (tn + fn)
  out <- (tp * tn - fp * fn) / sqrt(d)
  out[d == 0] <- 0
  out
}
# Two-sided bootstrap p-value by inverting percentile intervals:
# the smallest alpha for which the (1 - alpha) interval excludes 0.
# This is MY version of this step. The equivalence check below shows
# whether it agrees with rarefun::mcc.
pval_from_boot <- function(b, B) {
  a  <- seq(1 / B, 1 - 1 / B, by = 1 / B)
  q  <- quantile(b, c(a / 2, 1 - a / 2), names = FALSE)
  lo <- q[seq_along(a)]
  hi <- q[length(a) + seq_along(a)]
  excl <- lo > 0 | hi < 0
  if (any(excl)) min(a[excl]) else 1
}

mcc_fast <- function(x, y, positive_class = NULL, bootstrap_reps = 999,
                     confidence = 0.95, ts = FALSE, l = 5, sim = "fixed",
                     ...) {
  # Anything this version does not cover goes to the original
  if (ts && (sim != "fixed" || length(list(...)) > 0)) {
    return(rarefun::mcc(x, y, positive_class = positive_class,
                        bootstrap_reps = bootstrap_reps,
                        confidence = confidence, ts = ts, l = l, sim = sim,
                        ...))
  }
  
  # Input checks (stop early with clear messages)
  if (length(x) != length(y)) stop("x and y must be the same length")
  if (anyNA(x) || anyNA(y)) stop("x and y must not contain NA")
  if (is.factor(x)) x <- as.character(x)
  if (is.factor(y)) y <- as.character(y)
  lev <- sort(unique(c(x, y)))
  if (length(lev) > 2) stop("x and y must be binary")
  if (length(lev) < 2) stop("both classes must appear in the data")
  if (!is.numeric(bootstrap_reps) || bootstrap_reps < 0)
    stop("bootstrap_reps must be 0 or a positive number")
  if (!(confidence > 0 && confidence < 1))
    stop("confidence must be between 0 and 1")
  pos <- if (is.null(positive_class)) lev[2] else positive_class
  if (!(pos %in% lev)) stop("positive_class not found in the data")
  neg <- setdiff(lev, pos)
  
  # Pair code per observation: 0 = both neg, 1 = only y pos,
  # 2 = only x pos, 3 = both pos
  code <- 2L * (x == pos) + (y == pos)
  n    <- length(code)
  cnt  <- tabulate(code + 1L, nbins = 4L)
  tn <- cnt[1]; fn <- cnt[2]; fp <- cnt[3]; tp <- cnt[4]
  
  cm <- matrix(c(tn, fp, fn, tp), 2, 2,
               dimnames = list(x = c(neg, pos), y = c(neg, pos)))
  obs <- mcc_from_counts(tp, fp, fn, tn)
  
  out <- list(confusion_matrix = cm, mcc = obs,
              chi_square_test = chisq.test(cm))
  
  if (bootstrap_reps > 0) {
    B <- as.integer(bootstrap_reps)
    if (!ts) {
      # Resample the pair counts all at once
      m <- rmultinom(B, n, prob = cnt / n)
      boot_mcc <- mcc_from_counts(m[4, ], m[3, ], m[2, ], m[1, ])
    } else {
      # Fixed-block bootstrap, same scheme as boot::tsboot(sim = "fixed"):
      # block starts anywhere in 1..n, wrapping around the end
      if (l < 1 || l > n) stop("l must be between 1 and the series length")
      nb       <- ceiling(n / l)
      starts   <- matrix(sample.int(n, nb * B, replace = TRUE), nb, B)
      block_id <- rep(seq_len(nb), each = l)[seq_len(n)]
      off      <- rep(0:(l - 1L), times = nb)[seq_len(n)]
      idx      <- 1L + (starts[block_id, , drop = FALSE] + off - 1L) %% n
      M        <- matrix(code[idx], n, B)
      tn_b <- colSums(M == 0L); fn_b <- colSums(M == 1L)
      fp_b <- colSums(M == 2L); tp_b <- colSums(M == 3L)
      boot_mcc <- mcc_from_counts(tp_b, fp_b, fn_b, tn_b)
    }
    a <- 1 - confidence
    out$mcc_bootstrap_pv   <- pval_from_boot(boot_mcc, B)
    out$mcc_bootstrap_ci   <- quantile(boot_mcc, c(a / 2, 1 - a / 2),
                                       names = FALSE)
    out$mcc_bootstrap_reps <- B
  }
  out$positive_class <- pos
  out$confidence     <- confidence
  out$ts             <- ts
  out
}

#Error catching
#Runs fun on one case. Never stops the script.
#Potential messages: OK, ERROR, WARNING.
safe_call <- function(fun, case) {
  warns <- character()
  val <- tryCatch(
    withCallingHandlers(
      do.call(fun, case),
      warning = function(w) {
        warns <<- c(warns, conditionMessage(w))
        invokeRestart("muffleWarning")
      }
    ),
    error = function(e) structure(list(msg = conditionMessage(e)),
                                  class = "mcc_failed")
  )
  if (inherits(val, "mcc_failed"))
    list(ok = FALSE, error = val$msg, warnings = warns, result = NULL)
  else
    list(ok = TRUE, error = NA_character_, warnings = warns, result = val)
}
#Parallel runner
# Runs every case on its own worker. A failing case is recorded, the
run_parallel <- function(cases, fun, n_cores = max(1, detectCores() - 1),
                         seed = 123, packages = "rarefun") {
  n_cores <- min(n_cores, length(cases))
  cl <- makeCluster(n_cores)
  on.exit(stopCluster(cl), add = TRUE)
  clusterSetRNGStream(cl, seed)
  clusterExport(cl, c("safe_call", "mcc_from_counts", "pval_from_boot",
                      "mcc_fast"), envir = globalenv())
  for (pk in packages) clusterCall(cl, library, pk, character.only = TRUE)
#Give every worker the function to run under a fixed name
  fun_to_run <- fun
  clusterExport(cl, "fun_to_run", envir = environment())
  parLapply(cl, cases, function(case) safe_call(fun_to_run, case))
}
#One row per case: easy to read and to compare
summarise_runs <- function(runs) {
  do.call(rbind, lapply(names(runs), function(nm) {
    r <- runs[[nm]]
    res <- r$result
    data.frame(
      case     = nm,
      ok       = r$ok,
      mcc      = if (r$ok) round(res$mcc, 3) else NA_real_,
      ci_low   = if (r$ok && !is.null(res$mcc_bootstrap_ci))
        round(res$mcc_bootstrap_ci[1], 3) else NA_real_,
      ci_high  = if (r$ok && !is.null(res$mcc_bootstrap_ci))
        round(res$mcc_bootstrap_ci[2], 3) else NA_real_,
      n_warn   = length(r$warnings),
      error    = substr(ifelse(is.na(r$error), "", r$error), 1, 60),
      row.names = NULL
    )
  }))
}
#DEFINITIONS END
#EQUIVALENCE CHECKS
#1.Parts with no randomness must match
set.seed(1); o <- call_with(func_mcc)
set.seed(1); f <- call_with(mcc_fast)
stopifnot(
  isTRUE(all.equal(o$mcc, f$mcc)),
  isTRUE(all.equal(sort(as.vector(o$confusion_matrix)),
                   sort(as.vector(f$confusion_matrix)))),
  isTRUE(all.equal(o$chi_square_test$p.value, f$chi_square_test$p.value))
)
cat("MCC, confusion matrix, and chi-square p-value match the original.\n")

#2.Bootstrap parts use different random draws, so compare over repeats
reps <- 30
grab <- function(fun) t(sapply(seq_len(reps), function(i) {
  r <- call_with(fun)
  c(ci_low = r$mcc_bootstrap_ci[[1]], ci_high = r$mcc_bootstrap_ci[[2]],
    p = r$mcc_bootstrap_pv)
}))
set.seed(42); g_o <- grab(func_mcc)
set.seed(42); g_f <- grab(mcc_fast)
print(rbind(original = colMeans(g_o), fast = colMeans(g_f)))
cat("Means should agree within Monte Carlo noise.\n")

#EDGE CASES, RUN IN PARALLEL
#Good cases: 10 consecutive windows of about 50 points each
win   <- split(seq_along(x_bin), ceiling(seq_along(x_bin) / 50))
good  <- lapply(win, function(i)
  list(x = x_bin[i], y = y_bin[i], positive_class = 1,
       bootstrap_reps = 500, ts = TRUE, l = 5))
names(good) <- paste0("window_", seq_along(good))

#Bad cases: the function should fail cleanly, not crash the script
bad <- list(
  NA_in_x       = list(x = replace(x_bin, 10, NA), y = y_bin,
                       positive_class = 1, bootstrap_reps = 200),
  character_in  = list(x = as.character(x_bin), y = as.character(y_bin),
                       positive_class = "1", bootstrap_reps = 200),
  unequal_len   = list(x = x_bin, y = y_bin[-1], positive_class = 1,
                       bootstrap_reps = 200),
  all_one_class = list(x = rep(1, 100), y = rep(1, 100),
                       positive_class = 1, bootstrap_reps = 200),
  not_binary    = list(x = c(x_bin[1:99], 2), y = y_bin[1:100],
                       positive_class = 1, bootstrap_reps = 200),
  negative_reps = list(x = x_bin, y = y_bin, positive_class = 1,
                       bootstrap_reps = -5)
)
cases <- c(good, bad)

runs_orig <- run_parallel(cases, func_mcc)
runs_fast <- run_parallel(cases, mcc_fast)

edge <- merge(summarise_runs(runs_orig), summarise_runs(runs_fast),
              by = "case", suffixes = c("_orig", "_fast"))
print(edge[, c("case", "ok_orig", "ok_fast", "mcc_orig", "mcc_fast",
               "error_orig", "error_fast")], right = FALSE)
#Rows where ok_orig != ok_fast are behavior differences to look at.

#BENCHMARK
bm <- bench::mark(
  original = { set.seed(1); call_with(func_mcc) },
  fast     = { set.seed(1); call_with(mcc_fast) },
  iterations = 20, check = FALSE
)
print(data.frame(
  version        = as.character(bm$expression),
  median_seconds = as.numeric(bm$median),
  itr_sec        = bm$`itr/sec`,
  mem_alloc_MB   = as.numeric(bm$mem_alloc) / 1024^2
))
cat(sprintf("Speedup: %.1fx\n",
            as.numeric(bm$median[1]) / as.numeric(bm$median[2])))
