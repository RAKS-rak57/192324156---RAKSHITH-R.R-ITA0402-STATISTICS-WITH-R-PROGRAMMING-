# ============================================================================
# student_lib.R  -  helper functions for Assignment 5 (CO5)
# Visualization, regression and decision-tree evaluation of student performance
# ============================================================================

# ---- error measures for continuous predictions ------------------------------
rmse     <- function(y, p) sqrt(mean((y - p)^2))
mae      <- function(y, p) mean(abs(y - p))
r2_score <- function(y, p) 1 - sum((y - p)^2) / sum((y - mean(y))^2)

# ---- classification measures: the positive class is "Fail" (the at-risk student)
# actual_fail and pred_fail are 0/1 vectors (1 = Fail)
confusion_stats <- function(actual_fail, pred_fail) {
  tp <- sum(actual_fail == 1 & pred_fail == 1)
  fn <- sum(actual_fail == 1 & pred_fail == 0)
  fp <- sum(actual_fail == 0 & pred_fail == 1)
  tn <- sum(actual_fail == 0 & pred_fail == 0)
  precision <- if (tp + fp > 0) tp / (tp + fp) else NA_real_
  recall    <- tp / (tp + fn)
  f1 <- if (is.na(precision) || (precision + recall) == 0) NA_real_ else 2 * precision * recall / (precision + recall)
  f2 <- if (is.na(precision) || (4 * precision + recall) == 0) NA_real_ else 5 * precision * recall / (4 * precision + recall)
  list(tp = tp, fn = fn, fp = fp, tn = tn,
       accuracy = (tp + tn) / length(actual_fail), precision = precision,
       recall = recall, specificity = tn / (tn + fp), f1 = f1, f2 = f2)
}

# ROC-AUC from the rank-sum (Mann-Whitney) identity; y = 1 for the positive class
auc_rank <- function(y, score) {
  r  <- rank(score)                       # average ranks handle ties
  n1 <- sum(y == 1); n0 <- sum(y == 0)
  (sum(r[y == 1]) - n1 * (n1 + 1) / 2) / (n1 * n0)
}
# Hanley-McNeil standard error of an AUC (deterministic, no resampling)
auc_se_hm <- function(a, n1, n0) {
  q1 <- a / (2 - a); q2 <- 2 * a^2 / (1 + a)
  sqrt((a * (1 - a) + (n1 - 1) * (q1 - a^2) + (n0 - 1) * (q2 - a^2)) / (n1 * n0))
}

# variance inflation factors computed by hand (no extra package needed)
vif_manual <- function(X) {
  X <- as.data.frame(X)
  sapply(names(X), function(v) {
    r2 <- summary(lm(reformulate(setdiff(names(X), v), response = v), data = X))$r.squared
    1 / (1 - r2)
  })
}

# Poisson deviance of predicted means mu against observed counts y
poisson_deviance <- function(y, mu) 2 * sum(ifelse(y > 0, y * log(y / mu), 0) - (y - mu))

# ---- data preparation (B1.1) -------------------------------------------------
predictor_cols <- c("Attendance_Percentage", "Study_Hours", "LMS_Visits", "Assignment_Score", "Internal_Marks")
dept_key <- c("CSE" = "CSE", "COMP SCI" = "CSE", "ECE" = "ECE", "E.C.E" = "ECE",
              "MECH" = "Mechanical", "MECHANICAL" = "Mechanical", "CIVIL" = "Civil",
              "IT" = "IT", "I.T" = "IT")

clean_students <- function(raw, split) {
  info <- list(rows_raw = nrow(raw))
  raw <- raw[!duplicated(raw), ]                                   # exact duplicate records
  info$duplicates_removed <- info$rows_raw - nrow(raw)
  raw$Department <- unname(dept_key[toupper(trimws(raw$Department))])   # 16 spellings -> 5 departments
  stopifnot(!anyNA(raw$Department))
  bad <- which(raw$Final_Marks < 0 | raw$Final_Marks > 100)       # impossible target: cannot be repaired
  info$rows_dropped_bad_final <- length(bad); if (length(bad)) raw <- raw[-bad, ]
  a <- which(raw$Attendance_Percentage > 100); info$attendance_gt100 <- length(a); raw$Attendance_Percentage[a] <- NA
  s <- which(raw$Study_Hours <= 0);            info$study_le0        <- length(s); raw$Study_Hours[s] <- NA
  raw$Pass_Status <- factor(ifelse(raw$Final_Marks >= 50, "Pass", "Fail"), levels = c("Fail", "Pass"))
  raw$Department  <- factor(raw$Department, levels = c("CSE", "ECE", "Civil", "IT", "Mechanical"))
  d <- merge(raw, split, by = "Student_ID")                        # Split (train/test) and Fold (1-10)
  info$missing_before <- colSums(is.na(d[, predictor_cols]))
  med <- sapply(d[d$Split == "train", predictor_cols], median, na.rm = TRUE)   # medians from TRAINING rows only
  for (v in predictor_cols) d[[v]][is.na(d[[v]])] <- med[[v]]
  info$train_medians <- med
  list(data = d, log = info)
}

# Stratified 70/30 split plus 10 folds. The shipped split_assignment.csv was made this way;
# this function is only used if that file is missing (a new random split gives slightly different numbers).
make_split <- function(d, seed = 2025) {
  set.seed(seed); d$Split <- "train"; d$Fold <- 0L
  for (cl in levels(d$Pass_Status)) {
    idx <- which(d$Pass_Status == cl); d$Split[sample(idx, round(0.3 * length(idx)))] <- "test"
  }
  for (cl in levels(d$Pass_Status)) {
    idx <- which(d$Split == "train" & d$Pass_Status == cl); d$Fold[idx] <- sample(rep_len(1:10, length(idx)))
  }
  d[, c("Student_ID", "Split", "Fold")]
}
