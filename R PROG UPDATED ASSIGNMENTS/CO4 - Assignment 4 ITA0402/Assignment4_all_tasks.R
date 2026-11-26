# ===================== a0_helpers =====================
# Shared helper functions used by every task (descriptive measures and effect sizes)
options(width = 90)
shape_stats <- function(x) c(skewness = psych::skew(x, type = 1), excess_kurtosis = psych::kurtosi(x, type = 1))
stat_mode <- function(x) {                          # self-defined mode that explains ties and the no-repeat case
  x <- x[!is.na(x)]; if (!length(x)) return(list(value = NA_real_, method = "no data"))
  vals <- unique(x); freq <- tabulate(match(x, vals))
  if (max(freq) > 1) { top <- vals[freq == max(freq)]
    return(list(value = min(top), method = paste0("exact (", max(freq), " repeats", if (length(top) > 1) paste0(", ", length(top), " tied values: smallest returned") else "", ")"))) }
  d <- density(x); list(value = d$x[which.max(d$y)], method = "density peak (no exact value repeats)")
}
cohen_d_two <- function(a, b) { sp <- sqrt(((length(a) - 1) * var(a) + (length(b) - 1) * var(b)) / (length(a) + length(b) - 2)); (mean(a) - mean(b)) / sp }
eta_squared <- function(fit) { ss <- summary(fit)[[1]][["Sum Sq"]]; ss[1] / sum(ss) }
cramers_v <- function(tab) { ch <- suppressWarnings(chisq.test(tab, correct = FALSE)); sqrt(unname(ch$statistic) / (sum(tab) * (min(dim(tab)) - 1))) }
interpret_r <- function(r) { a <- abs(r); ifelse(a < 0.1, "negligible", ifelse(a < 0.3, "weak", ifelse(a < 0.6, "moderate", "strong"))) }

# ===================== a1 =====================
# TASK A1: What is the "typical" value? Central tendency under skewed data
options(width = 90)
# ---- 1.1 PREDICTION (written before any calculation) ----
predictions_a1 <- data.frame(dataset = c("1 Positive skew", "2 Symmetric", "3 Edge case (bimodal + extremes)"),
  predicted = c("mean > median > mode; trimmed means between median and mean", "mean, median, mode and trimmed means all within about 1 minute",
                "no single measure is typical: mean falls between the two clusters, mode picks one cluster"))
cat("=== 1.1 Predictions recorded before calculation ===\n"); print(predictions_a1, right = FALSE, row.names = FALSE)

# ---- 1.2 DATASET DESIGN ----
set.seed(101)
d1 <- round(rlnorm(800, meanlog = log(28), sdlog = 0.45))                       # log-normal: multiplicative delays, whole minutes
d2 <- round(rnorm(600, mean = 32, sd = 5))                                      # approximately symmetric, no deliberate outliers
d3 <- round(c(rnorm(300, 18, 2), rnorm(297, 46, 3), 150, 170, 200))             # two clusters + 3 extreme delays
deliveries <- list(skewed = d1, symmetric = d2, edge = d3)
design <- data.frame(dataset = c("1 Positive skew", "2 Symmetric", "3 Edge case"), n = sapply(deliveries, length),
  method = c("rlnorm(800, meanlog = log(28), sdlog = 0.45), rounded", "rnorm(600, 32, 5), rounded", "300 x N(18,2) + 297 x N(46,3) + 150, 170, 200"),
  expected = c("right-skewed; median about 28; mean about 31; few orders above 90", "bell-shaped around 32", "bimodal at 18 and 46; mean about 32 in the empty valley; 3 extremes"))
cat("\n=== 1.2 Dataset design ===\n"); print(design, right = FALSE, row.names = FALSE)
cat("\nWhy log-normal for dataset 1: a delivery time is the product of several independent delays (kitchen, rider, distance, traffic), so its logarithm is roughly normal; it is positive and right-skewed.\n")

# ---- 1.3 IMPLEMENT AND COMPARE ----
central_summary <- function(x) c(n = length(x), mean = mean(x), median = median(x), mode = stat_mode(x)$value, trim10 = mean(x, trim = 0.10), trim20 = mean(x, trim = 0.20),
                                 sd = sd(x), shape_stats(x)[1])
tab <- t(sapply(deliveries, central_summary)); colnames(tab)[ncol(tab)] <- "skewness"
cat("\n=== 1.3 Measures of central tendency (minutes) ===\n"); print(round(tab, 2))
cat("\nMode method used:\n"); for (nm in names(deliveries)) cat(sprintf("  %-10s %s -> %s\n", nm, stat_mode(deliveries[[nm]])$value, stat_mode(deliveries[[nm]])$method))
rng2 <- max(tab[2, c("mean", "median", "mode", "trim10", "trim20")]) - min(tab[2, c("mean", "median", "mode", "trim10", "trim20")])
obs <- data.frame(dataset = predictions_a1$dataset, observed = c(
  sprintf("mean %.1f > median %.0f > mode %.0f : %s", tab[1, "mean"], tab[1, "median"], tab[1, "mode"], ifelse(tab[1, "mean"] > tab[1, "median"] && tab[1, "median"] > tab[1, "mode"], "SUPPORTED", "NOT supported")),
  sprintf("max difference between measures = %.2f min : %s", rng2, ifelse(rng2 <= 1.5, "SUPPORTED", "partly")),
  sprintf("mean %.1f, median %.1f, mode %.0f: %.0f%% of orders are within 5 min of the mean", tab[3, "mean"], tab[3, "median"], tab[3, "mode"], 100 * mean(abs(d3 - mean(d3)) <= 5))))
cat("\n=== Predicted versus observed ===\n"); print(obs, right = FALSE, row.names = FALSE)

cat("\n=== Where do orders actually fall? (dataset 1) ===\n")
qs <- quantile(d1, c(0.5, 0.75, 0.9, 0.95, 0.99)); print(qs)
cat(sprintf("Orders delivered in 25-40 min: %.1f%% | above 60 min: %.1f%% | above 90 min: %d orders (%.2f%%)\n", 100 * mean(d1 >= 25 & d1 <= 40), 100 * mean(d1 > 60), sum(d1 > 90), 100 * mean(d1 > 90)))
cat(sprintf("Advertised 'average' %.1f min is exceeded by %.1f%% of orders\n", mean(d1), 100 * mean(d1 > mean(d1))))

cat("\n=== Robustness: add ONE extreme order of 300 minutes ===\n")
sens <- function(x) c(mean = mean(x), median = median(x), trim10 = mean(x, trim = .1), trim20 = mean(x, trim = .2))
r_sens <- rbind(before = sens(d1), after = sens(c(d1, 300))); r_sens <- rbind(r_sens, change = r_sens[2, ] - r_sens[1, ]); print(round(r_sens, 3))
cat("Dataset 3: removing the 3 extreme values changes the mean from", round(mean(d3), 2), "to", round(mean(d3[d3 < 100]), 2), "and the median from", median(d3), "to", median(d3[d3 < 100]), "\n")

png("fig/fig_a1_hist.png", width = 1800, height = 650, res = 150)
par(mfrow = c(1, 3), mar = c(4.5, 4.5, 3, 1))
for (i in 1:3) { x <- deliveries[[i]]; h <- hist(x, breaks = 30, col = c("#9ecae1", "#a1d99b", "#fcbba1")[i], main = c("1 Positive skew", "2 Symmetric", "3 Edge case")[i], xlab = "Delivery time (min)")
  abline(v = c(mean(x), median(x), stat_mode(x)$value), col = c("red", "blue", "darkgreen"), lwd = 2, lty = c(1, 2, 3)); if (i == 1) legend("topright", c("mean", "median", "mode"), col = c("red", "blue", "darkgreen"), lwd = 2, lty = 1:3, bty = "n", cex = 0.8) }
dev.off()
png("fig/fig_a1_box.png", width = 1000, height = 650, res = 150)
par(mar = c(4.5, 4.5, 3, 1)); boxplot(deliveries, names = c("Skewed", "Symmetric", "Edge case"), col = c("#9ecae1", "#a1d99b", "#fcbba1"), ylab = "Delivery time (min)", main = "Delivery time by dataset")
points(1:3, sapply(deliveries, mean), pch = 18, col = "red", cex = 1.6); legend("topleft", "mean", pch = 18, col = "red", bty = "n"); dev.off()
cat("\nFigures saved: fig_a1_hist.png, fig_a1_box.png\n")

# ===================== a2 =====================
# TASK A2: Same average, different risk - dispersion and shape
options(width = 90)
cat("=== 2.1 Prediction recorded before any calculation ===\n")
cat("Hypothesis: lines with equal mean content are NOT equally good. Expected: Line A tight and symmetric; Line B wide (more tablets outside 475-525 mg);\nLine C right-skewed with a few extreme tablets, so its SD is inflated but its IQR is not.\n")
set.seed(202)
A <- rnorm(120, 500, 3); B <- rnorm(120, 500, 12)
C <- c(500 + (rgamma(117, shape = 2.5, scale = 6) - 15), 548, 562, 575)
lines_ <- list(A = A, B = B, C = C)
design <- data.frame(line = c("A", "B", "C"), n = 120, method = c("N(500, 3)", "N(500, 12)", "500 + (Gamma(2.5, scale 6) - 15) for 117 tablets + 548, 562, 575"),
  expected = c("symmetric, low spread", "symmetric, wide spread, same mean", "right-skewed, extreme high values, same mean"))
cat("\n=== 2.2 Dataset design ===\n"); print(design, right = FALSE, row.names = FALSE)

LSL <- 475; USL <- 525
disp <- function(z, lsl = LSL, usl = USL) { m <- mean(z); s <- sd(z)
  c(n = length(z), mean = m, range = diff(range(z)), variance = var(z), sd = s, IQR = IQR(z), MAD = mad(z), CV_pct = 100 * s / m, shape_stats(z), pct_outside = 100 * mean(z < lsl | z > usl),
    Cp = (usl - lsl) / (6 * s), Cpk = min(usl - m, m - lsl) / (3 * s)) }
tab <- t(sapply(lines_, disp)); colnames(tab)[9:10] <- c("skewness", "excess_kurt")
cat("\n=== 2.3 Dispersion and shape measures (specification 475-525 mg) ===\n"); print(round(tab, 2))
cat("\nMeans are close:", paste(sprintf("%s = %.2f", names(lines_), tab[, "mean"]), collapse = ", "), "| spread of the three means =", round(diff(range(tab[, "mean"])), 2), "mg\n")
cat("Tablets outside 475-525 mg (count):", paste(sprintf("%s = %d", names(lines_), sapply(lines_, function(z) sum(z < LSL | z > USL))), collapse = ", "), "\n")
cat("Skewness uses moment definitions (same as moments::skewness); excess kurtosis = Pearson kurtosis - 3 (moments::kurtosis returns Pearson).\n")
pred <- data.frame(prediction = c("equal means do not imply equal quality", "A has the smallest SD and ~0% outside", "B has the most tablets outside the limits", "C: SD inflated relative to IQR, positive skew"),
  observed = c(sprintf("means within %.1f mg but SD = %.1f / %.1f / %.1f", diff(range(tab[, "mean"])), tab[1, "sd"], tab[2, "sd"], tab[3, "sd"]),
               sprintf("A: SD %.1f, %.1f%% outside", tab[1, "sd"], tab[1, "pct_outside"]),
               sprintf("B %.1f%% vs C %.1f%% vs A %.1f%% outside", tab[2, "pct_outside"], tab[3, "pct_outside"], tab[1, "pct_outside"]),
               sprintf("C: SD/IQR = %.2f (A %.2f, B %.2f); skewness %.2f", tab[3, "sd"] / tab[3, "IQR"], tab[1, "sd"] / tab[1, "IQR"], tab[2, "sd"] / tab[2, "IQR"], tab[3, "skewness"])),
  verdict = c("SUPPORTED", ifelse(tab[1, "sd"] == min(tab[, "sd"]) && tab[1, "pct_outside"] == 0, "SUPPORTED", "NOT supported"), ifelse(tab[2, "pct_outside"] == max(tab[, "pct_outside"]), "SUPPORTED", "NOT supported: C is worse than B"),
              ifelse(tab[3, "sd"] / tab[3, "IQR"] > tab[1, "sd"] / tab[1, "IQR"] && tab[3, "skewness"] > 0.5, "SUPPORTED", "NOT supported")))
cat("\n=== Predictions versus observations ===\n"); print(pred, right = FALSE, row.names = FALSE)

cat("\n=== 2.4 SD versus IQR: which spread measure tells the truth about C? ===\n")
cat(sprintf("Line C: SD = %.2f mg but IQR = %.2f mg. Removing the 3 extreme tablets changes the SD to %.2f mg and leaves the IQR at %.2f mg.\n", sd(C), IQR(C), sd(C[1:117]), IQR(C[1:117])))
cat(sprintf("Line B: SD = %.2f, IQR = %.2f (SD/IQR = %.2f, close to the 0.74 of a normal distribution). Ranking by SD: %s | by IQR: %s | by %% outside limits: %s\n",
            sd(B), IQR(B), sd(B) / IQR(B), paste(names(sort(tab[, "sd"])), collapse = " < "), paste(names(sort(tab[, "IQR"])), collapse = " < "), paste(names(sort(tab[, "pct_outside"])), collapse = " <= ")))
cat(sprintf("Process capability: Cp = %.2f / %.2f / %.2f; Cpk = %.2f / %.2f / %.2f for A / B / C (below 1.0 means the process cannot reliably meet the specification)\n", tab[1, "Cp"], tab[2, "Cp"], tab[3, "Cp"], tab[1, "Cpk"], tab[2, "Cpk"], tab[3, "Cpk"]))

png("fig/fig_a2_box_density.png", width = 1800, height = 700, res = 150)
par(mfrow = c(1, 2), mar = c(4.5, 4.5, 3, 1))
boxplot(lines_, names = c("Line A", "Line B", "Line C"), col = c("#a1d99b", "#fdd0a2", "#fcbba1"), ylab = "Active ingredient (mg)", main = "Tablet content by line"); abline(h = c(LSL, USL), lty = 2, col = "red"); text(0.75, USL + 3, "USL 525", col = "red", cex = 0.7); text(0.75, LSL - 3, "LSL 475", col = "red", cex = 0.7)
plot(density(B), col = "#e6550d", lwd = 2, xlim = c(450, 600), ylim = c(0, max(density(A)$y) * 1.05), main = "Density by line", xlab = "Active ingredient (mg)")
lines(density(A), col = "#31a354", lwd = 2); lines(density(C), col = "#756bb1", lwd = 2); abline(v = c(LSL, USL), lty = 2, col = "red")
legend("topright", c("A", "B", "C", "limits"), col = c("#31a354", "#e6550d", "#756bb1", "red"), lwd = 2, lty = c(1, 1, 1, 2), bty = "n"); dev.off()

cat("\n=== 2.5 Changed condition: Line C now makes 50 mg paediatric tablets ===\n")
set.seed(2502)
C50 <- 50 + (rgamma(120, shape = 4, scale = 1.25) - 5)
fair <- data.frame(line = c("A", "B", "C (50 mg)"), target = c(500, 500, 50), mean = c(mean(A), mean(B), mean(C50)), SD = c(sd(A), sd(B), sd(C50)),
  CV_pct = c(100 * sd(A) / mean(A), 100 * sd(B) / mean(B), 100 * sd(C50) / mean(C50)), lower = c(475, 475, 47.5), upper = c(525, 525, 52.5),
  pct_outside_own_limits = c(100 * mean(A < 475 | A > 525), 100 * mean(B < 475 | B > 525), 100 * mean(C50 < 47.5 | C50 > 52.5)))
print(format(fair, digits = 3), row.names = FALSE)
cat(sprintf("\nBy SD alone Line C looks best (%.2f mg vs %.2f and %.2f). By CV it is the LEAST consistent (%.2f%% vs %.2f%% and %.2f%%).\n", sd(C50), sd(A), sd(B), fair$CV_pct[3], fair$CV_pct[1], fair$CV_pct[2]))
cat(sprintf("CV ranking (most to least consistent): %s\n", paste(c("A", "B", "C")[order(fair$CV_pct)], collapse = " > ")))
cat(sprintf("If the paediatric tolerance were also +/-5%% (47.5-52.5 mg, an ASSUMPTION to be confirmed against the specification), %.1f%% of C tablets would fail, although its SD is only %.2f mg.\n", fair$pct_outside_own_limits[3], sd(C50)))
png("fig/fig_a2_cv.png", width = 1400, height = 650, res = 150)
par(mfrow = c(1, 2), mar = c(4.5, 4.5, 3, 1))
barplot(fair$SD, names.arg = c("A", "B", "C 50mg"), col = c("#a1d99b", "#fdd0a2", "#bcbddc"), ylab = "SD (mg)", main = "Absolute spread (SD)")
barplot(fair$CV_pct, names.arg = c("A", "B", "C 50mg"), col = c("#a1d99b", "#fdd0a2", "#bcbddc"), ylab = "CV (%)", main = "Relative spread (CV)"); dev.off()

# ===================== a3 =====================
# TASK A3: Does one variable really explain another? Bivariate analysis
options(width = 90)
cat("=== 3.1 Predictions recorded BEFORE any analysis ===\n")
pred <- data.frame(variable = c("study_hours", "attendance", "screen_time", "internal"),
  direction = c("positive", "positive", "negative", "positive"), strength = c("moderate", "moderate", "weak", "strong"),
  reasoning = c("more practice raises scores, with diminishing returns", "students who attend learn more but attendance is only one part of study",
                "heavy screen time displaces study and sleep, but most use is harmless", "internal marks measure the same course knowledge as the final exam"))
print(pred, right = FALSE, row.names = FALSE)

set.seed(303); n <- 240
study_hours <- pmin(30, pmax(0, round(rgamma(n, shape = 6, scale = 2), 1)))
attendance  <- pmin(100, pmax(40, round(rnorm(n, 78 + 0.25 * (study_hours - 12), 9), 1)))
screen_time <- pmin(12, pmax(0.5, round(rnorm(n, 5 - 0.03 * (attendance - 78), 1.4), 1)))
internal    <- pmin(100, pmax(0, round(25 + 0.40 * attendance + 0.9 * study_hours + rnorm(n, 0, 6), 1)))
gender      <- factor(sample(c("Female", "Male"), n, TRUE))
hostel      <- factor(sample(c("Hostel", "Day Scholar"), n, TRUE, prob = c(0.45, 0.55)))
final       <- 42 + 30 * (1 - exp(-study_hours / 9)) + 0.30 * (internal - 60) - 1.0 * screen_time + ifelse(hostel == "Hostel", 2, 0) + rnorm(n, 0, 5)
final       <- pmin(100, pmax(0, round(final, 1)))
students <- data.frame(study_hours, attendance, screen_time, internal, final, gender, hostel)
out_idx <- 236:240                                           # five disengaged students with extreme screen time
students[out_idx, c("screen_time", "study_hours", "attendance", "internal", "final")] <- data.frame(screen_time = c(14.2, 15, 13.5, 15.5, 14), study_hours = c(0.5, 1, 0, 1.5, 0.8),
  attendance = c(45, 48, 42, 50, 46), internal = c(28, 33, 30, 35, 31), final = c(18, 22, 25, 20, 24))
cat("\nSimulated data (n =", nrow(students), ") - first rows:\n"); print(head(students, 4), row.names = FALSE)
numv <- c("study_hours", "attendance", "screen_time", "internal")

cat("\n=== 3.2 Covariance, Pearson and Spearman against final exam score ===\n")
res <- data.frame(variable = numv, covariance = sapply(numv, function(v) cov(students[[v]], students$final)),
  pearson = sapply(numv, function(v) cor(students[[v]], students$final)), spearman = sapply(numv, function(v) cor(students[[v]], students$final, method = "spearman")),
  p_value = sapply(numv, function(v) cor.test(students[[v]], students$final)$p.value), row.names = NULL)
res$strength <- interpret_r(res$pearson); print(format(res, digits = 3), row.names = FALSE)
cat("\n=== Predictions versus observed ===\n")
cmp <- data.frame(variable = numv, predicted = paste(pred$direction, pred$strength), observed = paste(ifelse(res$pearson > 0, "positive", "negative"), res$strength),
                  match = ifelse((pred$direction == ifelse(res$pearson > 0, "positive", "negative")) & (pred$strength == res$strength), "SUPPORTED", ifelse(pred$direction == ifelse(res$pearson > 0, "positive", "negative"), "direction yes, strength differs", "NOT supported")))
print(cmp, right = FALSE, row.names = FALSE)

cat("\nCorrelation matrix (Pearson):\n"); cm <- cor(students[c("final", numv)]); print(round(cm, 2))
cat("\nCovariance depends on units: study hours expressed in MINUTES\n")
cat(sprintf("  cov(hours, final) = %.2f | cov(minutes, final) = %.2f (x60) | cor(hours, final) = %.3f | cor(minutes, final) = %.3f (unchanged)\n",
            cov(students$study_hours, students$final), cov(students$study_hours * 60, students$final), cor(students$study_hours, students$final), cor(students$study_hours * 60, students$final)))

cat("\n=== 3.5 Pearson versus Spearman and outlier sensitivity ===\n")
keep <- setdiff(seq_len(n), out_idx)
sens <- data.frame(variable = numv, pearson_all = sapply(numv, function(v) cor(students[[v]], students$final)), pearson_without_5 = sapply(numv, function(v) cor(students[[v]][keep], students$final[keep])),
  spearman_all = sapply(numv, function(v) cor(students[[v]], students$final, method = "spearman")), spearman_without_5 = sapply(numv, function(v) cor(students[[v]][keep], students$final[keep], method = "spearman")), row.names = NULL)
sens$pearson_shift <- sens$pearson_all - sens$pearson_without_5; sens$spearman_shift <- sens$spearman_all - sens$spearman_without_5
sens$gap_spearman_minus_pearson <- abs(sens$spearman_all) - abs(sens$pearson_all)
print(format(sens, digits = 3), row.names = FALSE)
cat("Pairs where |Spearman| and |Pearson| differ by more than 0.05:", paste(numv[abs(sens$gap_spearman_minus_pearson) > 0.05], collapse = ", "), "\n")
lin <- lm(final ~ study_hours, students); lin2 <- lm(final ~ log(study_hours + 1), students)
cat(sprintf("Study hours: R-squared of a straight line = %.3f; with log(hours + 1) = %.3f (curved, diminishing returns)\n", summary(lin)$r.squared, summary(lin2)$r.squared))

cat("\n=== 3.3 Categorical against numeric: final score by group ===\n")
grp <- function(f) { a <- aggregate(final ~ f, students, function(z) c(n = length(z), mean = mean(z), median = median(z), sd = sd(z), outliers = sum(z < quantile(z, .25) - 1.5 * IQR(z) | z > quantile(z, .75) + 1.5 * IQR(z)))); data.frame(group = a[[1]], round(a$final, 2)) }
cat("By gender:\n"); print(grp(students$gender), row.names = FALSE); cat("By accommodation:\n"); print(grp(students$hostel), row.names = FALSE)
cat(sprintf("Difference in means: Male minus Female = %.2f marks (Welch p = %.3f); Hostel minus Day Scholar = %.2f marks (Welch p = %.3f)\n",
            mean(students$final[students$gender == "Male"]) - mean(students$final[students$gender == "Female"]), t.test(final ~ gender, students)$p.value,
            mean(students$final[students$hostel == "Hostel"]) - mean(students$final[students$hostel == "Day Scholar"]), t.test(final ~ hostel, students)$p.value))

cat("\n=== 3.4 Categorical against categorical: pass mark 50 ===\n")
students$result <- factor(ifelse(students$final >= 50, "Pass", "Fail"), levels = c("Fail", "Pass"))
tb <- table(students$hostel, students$result); print(addmargins(tb)); cat("\nRow proportions:\n"); print(round(prop.table(tb, 1), 3)); cat("Column proportions:\n"); print(round(prop.table(tb, 2), 3))
ch <- suppressWarnings(chisq.test(tb)); cat(sprintf("Chi-square (Yates) = %.2f, df = %d, p = %.3f; Cramer's V = %.3f; overall pass rate = %.1f%%\n", ch$statistic, ch$parameter, ch$p.value, cramers_v(tb), 100 * mean(students$result == "Pass")))

png("fig/fig_a3_scatter.png", width = 1600, height = 1200, res = 150)
par(mfrow = c(2, 2), mar = c(4.5, 4.5, 3, 1))
for (v in numv) { plot(students[[v]], students$final, pch = 16, col = rgb(0.2, 0.4, 0.7, 0.55), xlab = v, ylab = "Final exam score", main = sprintf("%s: r = %.2f, rho = %.2f", v, cor(students[[v]], students$final), cor(students[[v]], students$final, method = "spearman")))
  points(students[[v]][out_idx], students$final[out_idx], pch = 17, col = "red"); abline(lm(final ~ students[[v]], students), col = "red", lwd = 2); lines(lowess(students[[v]], students$final), col = "darkgreen", lwd = 2, lty = 2) }
legend("topright", c("linear fit", "lowess curve", "5 outliers"), col = c("red", "darkgreen", "red"), lty = c(1, 2, NA), pch = c(NA, NA, 17), bty = "n", cex = 0.8); dev.off()
png("fig/fig_a3_heatmap.png", width = 1100, height = 900, res = 150)
par(mar = c(6, 6, 3, 1)); labs <- colnames(cm); image(1:ncol(cm), 1:nrow(cm), t(cm)[, nrow(cm):1], col = hcl.colors(21, "Blue-Red 3"), zlim = c(-1, 1), axes = FALSE, xlab = "", ylab = "", main = "Correlation matrix (Pearson)")
axis(1, 1:ncol(cm), labs, las = 2); axis(2, 1:nrow(cm), rev(labs), las = 1); for (i in 1:nrow(cm)) for (j in 1:ncol(cm)) text(j, nrow(cm) + 1 - i, sprintf("%.2f", cm[i, j]), cex = 0.9); dev.off()
png("fig/fig_a3_groups.png", width = 1800, height = 700, res = 150)
par(mfrow = c(1, 3), mar = c(4.5, 4.5, 3, 1))
boxplot(final ~ gender, students, col = c("#fbb4ae", "#b3cde3"), ylab = "Final exam score", main = "By gender"); boxplot(final ~ hostel, students, col = c("#ccebc5", "#decbe4"), ylab = "Final exam score", main = "By accommodation")
barplot(t(tb), beside = TRUE, col = c("#fc9272", "#74c476"), legend.text = c("Fail", "Pass"), args.legend = list(x = "topleft", bty = "n"), ylab = "Students", main = "Pass / Fail by accommodation"); dev.off()
cat("\nFigures saved.\n")

# ===================== a4 =====================
# TASK A4: Choosing the right t-test - one question, three designs
options(width = 90)
cat("=== 4.1 / 4.2 Test choice and hypotheses (decided before simulating) ===\n")
design <- data.frame(study = c("1", "2", "3"), design = c("one group of 40 patients vs a fixed target", "two independent groups of 35 patients", "30 patients measured twice"),
  test = c("one-sample t-test", "independent two-sample (Welch) t-test", "paired t-test"),
  H0 = c("mu = 130", "mu_new = mu_existing", "mu_d = 0, d = before - after"), H1 = c("mu != 130 (two-tailed)", "mu_new != mu_existing (two-tailed)", "mu_d > 0 (one-tailed)"),
  why_tails = c("the target can be missed in either direction", "either drug could be better; no prior direction", "the question asks only whether BP is REDUCED; harm is checked separately"))
print(design, right = FALSE, row.names = FALSE)
cat("\nWhy the other two tests are wrong: Study 1 has no second group; Study 2 has no pairing (different patients), so a paired test would invent a link; Study 3 readings are linked within a patient, so an independent test would throw away that link and add between-patient noise.\n")

set.seed(404)
study1 <- rnorm(40, mean = 126, sd = 11)
new_drug <- rnorm(35, mean = 128, sd = 10); old_drug <- rnorm(35, mean = 134, sd = 17)
before <- rnorm(30, mean = 148, sd = 12); after <- before - rnorm(30, mean = 7, sd = 6)
cat("\n=== 4.3 Simulated data and assumption checks ===\n")
sw <- function(x) shapiro.test(x)$p.value
assump <- data.frame(check = c("Study 1 readings", "Study 2 new drug", "Study 2 existing drug", "Study 3 differences (before - after)"), shapiro_p = c(sw(study1), sw(new_drug), sw(old_drug), sw(before - after)))
assump$normality <- ifelse(assump$shapiro_p > 0.05, "no evidence against normality", "NON-normal"); print(format(assump, digits = 3), row.names = FALSE)
vt <- var.test(new_drug, old_drug); lv <- car::leveneTest(c(new_drug, old_drug), factor(rep(c("new", "old"), each = 35)))
cat(sprintf("Study 2 equal variances: var.test F = %.3f, p = %.4f; Levene p = %.4f; SDs %.1f vs %.1f -> variances NOT equal, so Welch's test is chosen.\n", vt$statistic, vt$p.value, lv$`Pr(>F)`[1], sd(new_drug), sd(old_drug)))
png("fig/fig_a4_qq.png", width = 1600, height = 1300, res = 150)
par(mfrow = c(2, 2), mar = c(4.5, 4.5, 3, 1)); for (i in 1:4) { z <- list(study1, new_drug, old_drug, before - after)[[i]]; qqnorm(z, main = c("Study 1", "Study 2: new drug", "Study 2: existing drug", "Study 3: paired differences")[i], pch = 16, col = "#3182bd"); qqline(z, col = "red", lwd = 2) }; dev.off()

cat("\n=== 4.4 Tests, effect sizes and plain-language conclusions ===\n")
report <- function(tt, d, label, d_name) cat(sprintf("%s\n  t = %.3f, df = %.2f, p = %s, 95%% CI [%.2f, %.2f], estimate = %s, Cohen's %s = %.3f\n", label, tt$statistic, tt$parameter, format.pval(tt$p.value, digits = 3, eps = 1e-4),
  tt$conf.int[1], tt$conf.int[2], paste(round(tt$estimate, 2), collapse = " / "), d_name, d))
t1 <- t.test(study1, mu = 130); d1 <- (mean(study1) - 130) / sd(study1)
t2 <- t.test(new_drug, old_drug, var.equal = FALSE); d2 <- cohen_d_two(new_drug, old_drug)
t3 <- t.test(before, after, paired = TRUE, alternative = "greater"); d3 <- mean(before - after) / sd(before - after)
report(t1, d1, "STUDY 1  one-sample t-test against 130 mmHg (two-tailed)", "d"); report(t2, d2, "STUDY 2  Welch two-sample t-test, new vs existing (two-tailed)", "d (pooled SD)"); report(t3, d3, "STUDY 3  paired t-test, before > after (one-tailed)", "d_z")
t3b <- t.test(before, after, paired = TRUE); cat(sprintf("  Study 3 two-tailed 95%% CI for the mean reduction: [%.2f, %.2f] mmHg (the one-tailed output above gives only a lower bound)\n", t3b$conf.int[1], t3b$conf.int[2]))
cat(sprintf("\nStudy 2 with the pooled (Student) test instead: t = %.3f, p = %.4f; Welch p = %.4f\n", t.test(new_drug, old_drug, var.equal = TRUE)$statistic, t.test(new_drug, old_drug, var.equal = TRUE)$p.value, t2$p.value))
cat("\n=== The engineered mistake: analysing the paired Study 3 as if the groups were independent ===\n")
wrong <- t.test(before, after, var.equal = FALSE); cat(sprintf("Correct paired test: t = %.2f, p = %s, d_z = %.2f | Wrong independent test: t = %.2f, p = %.4f, d = %.2f\n", t3b$statistic, format.pval(t3b$p.value, digits = 3, eps = 1e-4), d3, wrong$statistic, wrong$p.value, cohen_d_two(before, after)))
cat(sprintf("Correlation between before and after readings = %.2f; the independent test ignores it, so the evidence looks %s.\n", cor(before, after), ifelse(wrong$p.value > t3b$p.value, "weaker", "different")))
cat("\nPlain-language conclusions for the doctor:\n")
cat(sprintf("1. Study 1: the treated group averaged %.1f mmHg, which is %.1f mmHg %s the 130 target (95%% CI %.1f to %.1f); the difference is %s.\n", mean(study1), abs(mean(study1) - 130), ifelse(mean(study1) < 130, "below", "above"), t1$conf.int[1], t1$conf.int[2], ifelse(t1$p.value < 0.05, "statistically clear", "not clear")))
cat(sprintf("2. Study 2: the new drug averaged %.1f mmHg and the existing drug %.1f mmHg, a difference of %.1f (95%% CI %.1f to %.1f); effect size d = %.2f (%s).\n", mean(new_drug), mean(old_drug), mean(new_drug) - mean(old_drug), t2$conf.int[1], t2$conf.int[2], d2, ifelse(abs(d2) >= 0.5, "medium or larger", "small")))
cat(sprintf("3. Study 3: within the same patients BP fell by %.1f mmHg on average (95%% CI %.1f to %.1f); d_z = %.2f (large). Without a control group this cannot prove the drug caused the fall.\n", mean(before - after), t3b$conf.int[1], t3b$conf.int[2], d3))

# ===================== a5 =====================
# TASK A5: Beyond two groups - one-way ANOVA and the multiple-testing problem
options(width = 90)
cat("=== 5.1 Multiple-testing risk ===\n")
k <- 4; m <- choose(k, 2); fw <- 1 - (1 - 0.05)^m
cat(sprintf("Groups k = %d -> pairwise t-tests = k(k-1)/2 = %d; P(at least one false positive) = 1 - (1 - 0.05)^%d = %.4f (assuming independent tests)\n", k, m, m, fw))
set.seed(5001); B <- 5000
sim <- replicate(B, { g <- factor(rep(1:4, each = 20)); y <- rnorm(80); p <- pairwise.t.test(y, g, p.adjust.method = "none")$p.value; pa <- aov(y ~ g); c(raw = any(p < 0.05, na.rm = TRUE), tukey = any(TukeyHSD(pa)$g[, 4] < 0.05), anova = summary(pa)[[1]][["Pr(>F)"]][1] < 0.05) })
cat(sprintf("Simulation of %d experiments with NO true difference: uncorrected pairwise tests flagged a 'difference' in %.1f%% of experiments (formula 26.5%% assumes independence; the 6 tests share data); Tukey %.1f%%; the ANOVA F-test %.1f%%\n", B, 100 * mean(sim["raw", ]), 100 * mean(sim["tukey", ]), 100 * mean(sim["anova", ])))
cat("Why the analyst's plan fails: choosing the 'most significant' pair after 6 looks inflates the Type I error well above 5%, so the winner may be a chance result.\n")

cat("\n=== 5.2 One-way ANOVA ===\n")
set.seed(505); n <- 20
mu <- c(Organic = 38, Urea = 42, NPK = 47, Bio = 48.5)
yield <- data.frame(yield = c(rnorm(n, mu[1], 5), rnorm(n, mu[2], 5), rnorm(n, mu[3], 5), rnorm(n, mu[4], 5)), fertiliser = factor(rep(names(mu), each = n), levels = names(mu)))
cat("Design: 4 fertilisers x 20 plots, independent plots (randomised); true means", paste(names(mu), mu, collapse = ", "), "(Organic and Urea truly lower)\n")
desc <- do.call(rbind, lapply(split(yield$yield, yield$fertiliser), function(z) c(n = length(z), mean = mean(z), median = median(z), sd = sd(z), min = min(z), max = max(z)))); print(round(desc, 2))
cat("\nH0: all four mean yields are equal.  H1: at least one fertiliser has a different mean yield.\n")
fit <- aov(yield ~ fertiliser, data = yield)
cat("\nAssumption checks:\n")
cat(sprintf("  Residual normality: Shapiro-Wilk W = %.3f, p = %.3f\n", shapiro.test(residuals(fit))$statistic, shapiro.test(residuals(fit))$p.value))
cat(sprintf("  Equal variances: Bartlett K2 = %.2f, p = %.3f | Levene F = %.2f, p = %.3f\n", bartlett.test(yield ~ fertiliser, yield)$statistic, bartlett.test(yield ~ fertiliser, yield)$p.value, car::leveneTest(yield ~ fertiliser, yield)$`F value`[1], car::leveneTest(yield ~ fertiliser, yield)$`Pr(>F)`[1]))
cat("  Independence: each plot receives one fertiliser and plots are separate, so observations are independent by design (no repeated measures or shared plots).\n")
tab <- summary(fit)[[1]]; print(tab)
ssb <- tab[["Sum Sq"]][1]; ssw <- tab[["Sum Sq"]][2]; eta2 <- ssb / (ssb + ssw); f_eff <- sqrt(eta2 / (1 - eta2))
cat(sprintf("\nF = MS_between / MS_within = %.1f / %.1f = %.2f on (%d, %d) df, p = %s\n", tab[["Mean Sq"]][1], tab[["Mean Sq"]][2], tab[["F value"]][1], tab[["Df"]][1], tab[["Df"]][2], format.pval(tab[["Pr(>F)"]][1], digits = 3, eps = 1e-4)))
cat(sprintf("Eta-squared = SS_between / SS_total = %.3f (%.1f%% of yield variation is explained by fertiliser; Cohen's f = %.2f, a large effect)\n", eta2, 100 * eta2, f_eff))
tk <- TukeyHSD(fit); cat("\nTukey HSD post-hoc comparisons:\n"); print(round(tk$fertiliser, 3))
sig <- rownames(tk$fertiliser)[tk$fertiliser[, 4] < 0.05]; cat("Significant pairs:", paste(sig, collapse = "; "), "\nNOT significant:", paste(setdiff(rownames(tk$fertiliser), sig), collapse = "; "), "\n")
png("fig/fig_a5_box_qq.png", width = 1800, height = 700, res = 150); par(mfrow = c(1, 2), mar = c(4.5, 4.5, 3, 1))
boxplot(yield ~ fertiliser, yield, col = c("#c7e9c0", "#fdd0a2", "#bcbddc", "#9ecae1"), ylab = "Yield (kg per plot)", main = "Yield by fertiliser"); points(1:4, tapply(yield$yield, yield$fertiliser, mean), pch = 18, col = "red", cex = 1.5)
qqnorm(residuals(fit), pch = 16, col = "#3182bd", main = "Residual Q-Q plot"); qqline(residuals(fit), col = "red", lwd = 2); dev.off()

cat("\n=== 5.3 Assumption violation: Urea group given a much larger variance ===\n")
set.seed(506)
y2 <- data.frame(yield = c(rnorm(n, mu[1], 5), rnorm(n, mu[2], 16), rnorm(n, mu[3], 5), rnorm(n, mu[4], 5)), fertiliser = yield$fertiliser)
fit2 <- aov(yield ~ fertiliser, y2)
cat(sprintf("Group SDs: %s\n", paste(names(mu), round(tapply(y2$yield, y2$fertiliser, sd), 1), collapse = ", ")))
cat(sprintf("Bartlett p = %.5f | Levene p = %.5f -> the variance violation IS detected | residual Shapiro p = %.3f\n", bartlett.test(yield ~ fertiliser, y2)$p.value, car::leveneTest(yield ~ fertiliser, y2)$`Pr(>F)`[1], shapiro.test(residuals(fit2))$p.value))
w <- oneway.test(yield ~ fertiliser, y2, var.equal = FALSE); kw <- kruskal.test(yield ~ fertiliser, y2); cl <- summary(fit2)[[1]]
cmp <- data.frame(test = c("Classical ANOVA (original data)", "Classical ANOVA (unequal variance)", "Welch ANOVA (unequal variance)", "Kruskal-Wallis (unequal variance)"),
  statistic = c(tab[["F value"]][1], cl[["F value"]][1], unname(w$statistic), unname(kw$statistic)), p_value = c(tab[["Pr(>F)"]][1], cl[["Pr(>F)"]][1], w$p.value, kw$p.value))
print(format(cmp, digits = 3), row.names = FALSE)
cat(sprintf("Eta-squared with the unequal-variance data = %.3f (original %.3f)\n", cl[["Sum Sq"]][1] / sum(cl[["Sum Sq"]]), eta2))
ph <- pairwise.t.test(y2$yield, y2$fertiliser, pool.sd = FALSE, p.adjust.method = "holm"); cat("Post-hoc without pooled variance (Welch t-tests, Holm adjustment):\n"); print(round(ph$p.value, 4))
cat("Pairwise Tukey on the same data (assumes equal variance, shown for comparison):\n"); print(round(TukeyHSD(fit2)$fertiliser[, c("diff", "p adj")], 4))

cat("\n=== Recommendation for 500 farmers: NPK Blend versus Bio-Fertiliser (30% dearer) ===\n")
npk <- yield$yield[yield$fertiliser == "NPK"]; bio <- yield$yield[yield$fertiliser == "Bio"]
dt <- t.test(bio, npk); gain <- mean(bio) - mean(npk); pct <- 100 * gain / mean(npk)
cat(sprintf("Bio - NPK: %.2f kg per plot (%.1f%% more), 95%% CI [%.2f, %.2f], Welch p = %.3f, Tukey adjusted p = %.3f, Cohen's d = %.2f\n", gain, pct, dt$conf.int[1], dt$conf.int[2], dt$p.value, tk$fertiliser["Bio-NPK", 4], cohen_d_two(bio, npk)))
cat("Break-even (ASSUMPTIONS: NPK costs Rs 1,000 per plot, Bio costs Rs 1,300, grain sells at Rs 25 per kg):\n")
price <- 25; extra_cost <- 300
be <- data.frame(scenario = c("point estimate", "lower 95% limit", "upper 95% limit"), extra_kg = c(gain, dt$conf.int[1], dt$conf.int[2]))
be$extra_income <- be$extra_kg * price; be$extra_cost <- extra_cost; be$net_gain_per_plot <- be$extra_income - be$extra_cost
be[-1] <- round(be[-1], 1); print(be, row.names = FALSE)
cat(sprintf("Bio needs an extra %.0f kg per plot to pay for itself at Rs %d per kg; the point estimate is %.1f kg and the upper confidence limit %.1f kg.\n", extra_cost / price, price, gain, dt$conf.int[2]))
cat(sprintf("Grain price at which Bio breaks even: Rs %.1f per kg (point estimate), Rs %.1f per kg (upper confidence limit).\n", extra_cost / gain, extra_cost / dt$conf.int[2]))
rec <- ifelse(be$net_gain_per_plot[3] > 0 && dt$p.value < 0.05, "Bio-Fertiliser", "NPK Blend")
cat(sprintf("Statistical result: Bio yields more than NPK (p = %.3f) and both beat Organic. Economic result at the assumed prices: net gain per plot %.0f (point) and %.0f (best case).\nRecommendation: %s.\n", dt$p.value, be$net_gain_per_plot[1], be$net_gain_per_plot[3], rec))

# ===================== a6_eda =====================
# TASK A6 (Design challenge) - Stages 1 to 3: understand, clean and explore a real dataset
options(width = 90)
suppressMessages(library(ggplot2))
cat("=== STAGE 1: UNDERSTAND AND CLEAN ===\n")
cat("Dataset: 'diamonds' from the ggplot2 package (public; 53,940 round-cut diamonds from an online diamond retailer; domain: retail pricing of gemstones).\n")
raw_d <- as.data.frame(diamonds); write.csv(raw_d, "data/diamonds_raw.csv", row.names = FALSE)
cat("\nstr():\n"); str(raw_d)
cat("\nsummary():\n"); print(summary(raw_d))
vt <- data.frame(variable = names(raw_d), meaning = c("weight in carats", "cut quality", "colour grade D (best) to J (worst)", "clarity I1 (worst) to IF (best)", "total depth % = z / mean(x, y)", "width of top relative to widest point (%)", "price in US dollars", "length (mm)", "width (mm)", "depth (mm)"),
  type = c("continuous (ratio)", "ordinal (5 levels)", "ordinal (7 levels)", "ordinal (8 levels)", "continuous", "continuous", "continuous (whole dollars, treated as continuous)", "continuous", "continuous", "continuous"))
cat("\nVariable meaning and type (nominal / ordinal / discrete / continuous):\n"); print(vt, right = FALSE, row.names = FALSE)
cat("\nMissing values per variable:\n"); print(colSums(is.na(raw_d)))
cat("Duplicate rows (identical in all 10 variables):", sum(duplicated(raw_d)), "\n")
cat("Rows with x, y or z equal to 0 (physically impossible):", sum(raw_d$x == 0 | raw_d$y == 0 | raw_d$z == 0), "\n")
imp <- raw_d[raw_d$y > 20 | raw_d$z > 20, c("carat", "x", "y", "z", "price")]; cat("Rows with a dimension above 20 mm (implausible for the stated carat):\n"); print(imp)
iqr_out <- function(x) { q <- quantile(x, c(.25, .75)); sum(x < q[1] - 1.5 * diff(q) | x > q[2] + 1.5 * diff(q)) }
oz <- data.frame(variable = c("price", "carat", "depth", "table"), IQR_rule_outliers = sapply(c("price", "carat", "depth", "table"), function(v) iqr_out(raw_d[[v]])),
  pct = round(100 * sapply(c("price", "carat", "depth", "table"), function(v) iqr_out(raw_d[[v]])) / nrow(raw_d), 2), z_over_3 = sapply(c("price", "carat", "depth", "table"), function(v) sum(abs(scale(raw_d[[v]])) > 3)), row.names = NULL)
cat("\nOutliers by the IQR rule and by |z| > 3:\n"); print(oz, row.names = FALSE)
cat("\nCleaning decisions:\n 1. DROP the rows with a zero dimension and the rows with a dimension above 20 mm: they are recording errors, not rare diamonds.\n 2. DROP exact duplicates: identical in every variable, most likely repeated records (a small risk: two genuinely identical stones).\n 3. KEEP the high-price and high-carat outliers: they are real stones; the right tail is the nature of gem prices. Use log(price) where a symmetric scale is needed.\n 4. KEEP depth and table outliers (real cut proportions), but note them in the interpretation.\n 5. No missing values, so no imputation is needed.\n")
bad <- raw_d$x == 0 | raw_d$y == 0 | raw_d$z == 0 | raw_d$y > 20 | raw_d$z > 20
dd <- raw_d[!bad, ]; dd <- dd[!duplicated(dd), ]; dd$log_price <- log(dd$price); dd$price_per_carat <- dd$price / dd$carat
write.csv(dd, "data/diamonds_clean.csv", row.names = FALSE)
cat(sprintf("\nRows: raw %d -> removed %d invalid -> removed %d duplicates -> clean %d. Cleaned data saved to data/diamonds_clean.csv\n", nrow(raw_d), sum(bad), nrow(raw_d) - sum(bad) - nrow(dd), nrow(dd)))

cat("\n=== STAGE 3: EXPLORATORY DATA ANALYSIS ===\n")
cat("Univariate summaries (cleaned data):\n")
uv <- t(sapply(c("price", "carat", "depth", "table"), function(v) { z <- dd[[v]]; c(mean = mean(z), median = median(z), sd = sd(z), IQR = IQR(z), skewness = shape_stats(z)[[1]], excess_kurtosis = shape_stats(z)[[2]]) })); print(round(uv, 2))
cat(sprintf("log(price): skewness %.2f, excess kurtosis %.2f (price itself: %.2f) -> the log scale is nearly symmetric\n", shape_stats(dd$log_price)[1], shape_stats(dd$log_price)[2], shape_stats(dd$price)[1]))
num <- c("price", "carat", "depth", "table", "x", "y", "z"); cm <- cor(dd[num]); cat("\nCorrelation matrix:\n"); print(round(cm, 2))
cat(sprintf("\nSpearman price-carat = %.3f vs Pearson = %.3f; log(price) vs log(carat) Pearson = %.3f\n", cor(dd$price, dd$carat, method = "spearman"), cor(dd$price, dd$carat), cor(dd$log_price, log(dd$carat))))
fit_ll <- lm(log_price ~ log(carat), dd); cat(sprintf("Log-log slope: a 1%% rise in carat goes with a %.2f%% rise in price (R-squared %.3f)\n", coef(fit_ll)[2], summary(fit_ll)$r.squared))
cat("\nPrice by cut:\n"); bycut <- aggregate(cbind(price, carat, price_per_carat) ~ cut, dd, mean); bycut$n <- as.vector(table(dd$cut)); print(format(bycut, digits = 4), row.names = FALSE)
cat("\nPrice by colour (D best, J worst):\n"); bycol <- aggregate(cbind(price, carat, price_per_carat) ~ color, dd, mean); bycol$n <- as.vector(table(dd$color)); print(format(bycol, digits = 4), row.names = FALSE)
cat("\nCut x clarity contingency table (counts):\n"); tcc <- table(dd$cut, dd$clarity); print(tcc); cat("Row proportions:\n"); print(round(prop.table(tcc, 1), 3))
cat("\nCarat heaping at round values:\n"); hp <- data.frame(carat = c(0.99, 1.00, 1.01, 0.49, 0.50, 0.51)); hp$n <- sapply(hp$carat, function(c) sum(abs(dd$carat - c) < 1e-9)); hp$mean_price <- sapply(hp$carat, function(c) mean(dd$price[abs(dd$carat - c) < 1e-9])); print(format(hp, digits = 5), row.names = FALSE)

png("fig/fig_a6_univariate.png", width = 1800, height = 1100, res = 150); par(mfrow = c(2, 3), mar = c(4.5, 4.5, 3, 1))
hist(dd$price, breaks = 60, col = "#9ecae1", main = "Price (right-skewed)", xlab = "Price (USD)"); hist(dd$log_price, breaks = 60, col = "#a1d99b", main = "log(price): nearly symmetric", xlab = "log(price)")
hist(dd$carat, breaks = 100, col = "#fdd0a2", main = "Carat (spikes at round values)", xlab = "Carat"); boxplot(dd$price, col = "#9ecae1", main = "Price", ylab = "USD")
boxplot(dd$depth, col = "#fcbba1", main = "Depth %", ylab = "%"); boxplot(dd$table, col = "#bcbddc", main = "Table %", ylab = "%"); dev.off()
set.seed(606); sm <- dd[sample(nrow(dd), 6000), ]
png("fig/fig_a6_bivariate.png", width = 1800, height = 700, res = 150); par(mfrow = c(1, 3), mar = c(4.5, 4.5, 3, 1))
plot(sm$carat, sm$price, pch = 16, cex = 0.4, col = rgb(0.2, 0.4, 0.7, 0.35), xlab = "Carat", ylab = "Price (USD)", main = "Price vs carat (curved)")
plot(log(sm$carat), sm$log_price, pch = 16, cex = 0.4, col = rgb(0.2, 0.4, 0.7, 0.35), xlab = "log(carat)", ylab = "log(price)", main = "Log-log: close to a straight line"); abline(fit_ll, col = "red", lwd = 2)
labs <- colnames(cm); image(1:7, 1:7, t(cm)[, 7:1], col = hcl.colors(21, "Blue-Red 3"), zlim = c(-1, 1), axes = FALSE, xlab = "", ylab = "", main = "Correlation matrix"); axis(1, 1:7, labs, las = 2); axis(2, 1:7, rev(labs), las = 1)
for (i in 1:7) for (j in 1:7) text(j, 8 - i, sprintf("%.1f", cm[i, j]), cex = 0.7); dev.off()
png("fig/fig_a6_groups.png", width = 1800, height = 700, res = 150); par(mfrow = c(1, 3), mar = c(4.5, 4.5, 3, 1))
boxplot(price ~ cut, dd, col = "#c6dbef", las = 2, xlab = "", ylab = "Price (USD)", main = "Price by cut"); boxplot(price ~ color, dd, col = "#c7e9c0", xlab = "Colour (D best)", ylab = "Price (USD)", main = "Price by colour"); boxplot(carat ~ color, dd, col = "#fdd0a2", xlab = "Colour (D best)", ylab = "Carat", main = "Carat by colour"); dev.off()
cat("\nFigures saved.\n")

# ===================== a6_test =====================
# TASK A6 (Design challenge) - Stages 2, 4, 5, 6: questions, predictions, tests, defence
options(width = 90)
dd <- read.csv("data/diamonds_clean.csv", stringsAsFactors = FALSE)
dd$cut <- factor(dd$cut, levels = c("Fair", "Good", "Very Good", "Premium", "Ideal"), ordered = TRUE); dd$color <- factor(dd$color, levels = c("D", "E", "F", "G", "H", "I", "J"), ordered = TRUE)
dd$clarity <- factor(dd$clarity, levels = c("I1", "SI2", "SI1", "VS2", "VS1", "VVS2", "VVS1", "IF"), ordered = TRUE)

cat("=== STAGE 2: INVESTIGATION QUESTIONS ===\n")
qs <- data.frame(id = c("T", "A", "C"), question = c("Within the 0.9-1.1 carat class, do Ideal-cut and Premium-cut diamonds differ in mean price?",
  "Does mean price differ across the seven colour grades D to J?", "Is cut quality associated with clarity grade?"),
  response = c("price (continuous)", "price (continuous)", "clarity (categorical)"), explanatory = c("cut: Ideal vs Premium (2 independent groups)", "colour (7 groups)", "cut (5 levels)"),
  test = c("Welch two-sample t-test", "one-way ANOVA (Welch / Kruskal-Wallis if assumptions fail)", "chi-square test of independence"),
  why = c("one numeric response, two independent groups; the carat band controls the weight confounder seen in the EDA", "one numeric response, more than two groups; many t-tests would inflate Type I error",
          "both variables categorical, so means cannot be compared; the question is about association"))
print(qs, right = FALSE, row.names = FALSE)

cat("\n=== STAGE 4: PREDICTIONS (recorded after the EDA and BEFORE any formal test was run) ===\n")
predictions <- data.frame(id = c("T", "A", "C"), expected = c("significant; Premium higher; small effect (|d| < 0.2)", "significant (p < 0.001) but small effect (eta-squared < 0.06); J and I dearer than D and E; D-E not different",
  "significant; weak-to-moderate association (Cramer's V < 0.15)"),
  eda_evidence = c("overall Premium mean $4,578 vs Ideal $3,462, but Ideal stones are smaller (0.70 vs 0.89 ct); per carat Premium is still higher ($4,222 vs $3,922); thousands of stones per group make small gaps detectable",
                   "colour means range $3,080 (E) to $5,326 (J) but the SD inside each grade is about $4,000; D and E means are almost equal ($3,173 vs $3,080)",
                   "row proportions: Fair has 13% I1 but 1% VVS1; Ideal has 9.5% VVS1 and 5.6% IF; the pattern is real but every row is spread over many grades"),
  reasoning = c("same weight removes the size effect, so only a modest cut premium should remain", "colour differs mainly through weight (J stones are heavier), which is a modest share of total price variation",
                "better cuts are made from cleaner stones, but cut and clarity are graded separately so the link is partial"))
print(predictions, right = FALSE, row.names = FALSE)

cat("\n=== STAGE 5: TESTS ===\n")
cat("\n--- Investigation T: Ideal vs Premium, 0.9-1.1 carat ---\n")
cat("H0: mean price(Ideal) = mean price(Premium).  H1: the means differ (two-tailed).\n")
band <- dd[dd$carat >= 0.9 & dd$carat <= 1.1 & dd$cut %in% c("Ideal", "Premium"), ]; band$cut <- droplevels(factor(as.character(band$cut)))
a <- band$price[band$cut == "Ideal"]; b <- band$price[band$cut == "Premium"]
cat(sprintf("Samples: Ideal n = %d (mean %.0f, SD %.0f), Premium n = %d (mean %.0f, SD %.0f)\n", length(a), mean(a), sd(a), length(b), mean(b), sd(b)))
set.seed(6001); sa <- sample(a, 2000); sb <- sample(b, 2000)
cat(sprintf("Assumptions: Shapiro-Wilk on random 2,000 per group: Ideal W = %.3f (p = %.2g), Premium W = %.3f (p = %.2g) -> not normal (right-skewed); with %d and %d observations the sampling distribution of the mean is approximately normal (central limit theorem).\n", shapiro.test(sa)$statistic, shapiro.test(sa)$p.value, shapiro.test(sb)$statistic, shapiro.test(sb)$p.value, length(a), length(b)))
lt <- car::leveneTest(price ~ cut, band); cat(sprintf("Equal variances: SD %.0f vs %.0f, Levene F = %.2f, p = %.3g -> %s, so Welch's test is used.\n", sd(a), sd(b), lt$`F value`[1], lt$`Pr(>F)`[1], ifelse(lt$`Pr(>F)`[1] < 0.05, "unequal", "equal")))
tt <- t.test(price ~ cut, band); dT <- cohen_d_two(a, b)
cat(sprintf("Welch t = %.3f, df = %.0f, p = %s, 95%% CI for (Ideal - Premium) [%.0f, %.0f] USD, Cohen's d = %.3f\n", tt$statistic, tt$parameter, format.pval(tt$p.value, digits = 3, eps = 1e-16), tt$conf.int[1], tt$conf.int[2], dT))
ideal_higher <- mean(a) > mean(b)
cat(sprintf("Direction: %s stones are dearer by USD %.0f (the prediction said Premium would be higher).\n", ifelse(ideal_higher, "Ideal", "Premium"), abs(mean(a) - mean(b))))
cl_good <- function(x) mean(x %in% c("VS2", "VS1", "VVS2", "VVS1", "IF"))
cat(sprintf("Possible explanation inside the band: mean carat Ideal %.3f vs Premium %.3f; share of stones with clarity VS2 or better Ideal %.1f%% vs Premium %.1f%%; mean colour grade (1 = D) %.2f vs %.2f\n",
            mean(band$carat[band$cut == "Ideal"]), mean(band$carat[band$cut == "Premium"]), 100 * cl_good(band$clarity[band$cut == "Ideal"]), 100 * cl_good(band$clarity[band$cut == "Premium"]),
            mean(as.integer(band$color[band$cut == "Ideal"])), mean(as.integer(band$color[band$cut == "Premium"]))))
fb <- lm(log_price ~ cut + carat + clarity + color, band); adj <- -unname(coef(fb)["cutPremium"]); cat(sprintf("After adjusting for carat, clarity and colour the Ideal-minus-Premium difference in log-price is %.3f (unadjusted %.3f): the gap %s.\n", adj, mean(log(a)) - mean(log(b)), ifelse(abs(adj) < abs(mean(log(a)) - mean(log(b))) * 0.5, "mostly disappears, so it reflects clarity and colour mix, not cut itself", ifelse(adj < 0, "reverses sign: once clarity, colour and weight are equal, Premium is dearer than Ideal as predicted", sprintf("shrinks by %.0f%% but persists, so clarity, colour and weight explain only part of it", 100 * (1 - abs(adj) / abs(mean(log(a)) - mean(log(b)))))))))
wt <- wilcox.test(price ~ cut, band); lg <- t.test(log_price ~ cut, band)
cat(sprintf("Sensitivity: Wilcoxon p = %s | Welch on log(price) p = %s, difference in log-price = %.3f (about %.1f%%)\n", format.pval(wt$p.value, digits = 3, eps = 1e-16), format.pval(lg$p.value, digits = 3, eps = 1e-16), diff(rev(lg$estimate)), 100 * (exp(diff(rev(lg$estimate))) - 1)))
png("fig/fig_a6_assump.png", width = 1800, height = 650, res = 150); par(mfrow = c(1, 3), mar = c(4.5, 4.5, 3, 1))
qqnorm(sa, main = "T: Ideal price (2,000 sampled)", pch = 16, cex = 0.5, col = "#3182bd"); qqline(sa, col = "red", lwd = 2); qqnorm(log(sa), main = "T: log(price), Ideal", pch = 16, cex = 0.5, col = "#31a354"); qqline(log(sa), col = "red", lwd = 2)
fitC <- aov(price ~ color, dd); set.seed(6002); ri <- sample(length(residuals(fitC)), 3000); qqnorm(residuals(fitC)[ri], main = "A: ANOVA residuals (3,000 sampled)", pch = 16, cex = 0.5, col = "#756bb1"); qqline(residuals(fitC)[ri], col = "red", lwd = 2); dev.off()

cat("\n--- Investigation A: price across colour grades ---\n")
cat("H0: all seven colour grades have the same mean price.  H1: at least one grade differs.\n")
fit <- aov(price ~ color, dd); tab <- summary(fit)[[1]]
set.seed(6003); sres <- sample(residuals(fit), 5000); lv <- car::leveneTest(price ~ color, dd)
cat(sprintf("Assumptions: residual Shapiro-Wilk (random 5,000) W = %.3f, p = %.2g -> not normal; SD by colour ranges %.0f to %.0f; Levene F = %.1f, p = %.2g -> unequal variances; independence: each row is a different stone, but stones from one catalogue are not a random sample (see limitations).\n", shapiro.test(sres)$statistic, shapiro.test(sres)$p.value, min(tapply(dd$price, dd$color, sd)), max(tapply(dd$price, dd$color, sd)), lv$`F value`[1], lv$`Pr(>F)`[1]))
cat("Classical ANOVA table:\n"); print(tab); eta2 <- tab[["Sum Sq"]][1] / sum(tab[["Sum Sq"]])
w <- oneway.test(price ~ color, dd, var.equal = FALSE); kw <- kruskal.test(price ~ color, dd); fl <- aov(log_price ~ color, dd); eta2l <- summary(fl)[[1]][["Sum Sq"]][1] / sum(summary(fl)[[1]][["Sum Sq"]])
fp <- aov(price_per_carat ~ color, dd); eta2p <- summary(fp)[[1]][["Sum Sq"]][1] / sum(summary(fp)[[1]][["Sum Sq"]])
res <- data.frame(analysis = c("Classical ANOVA, price", "Welch ANOVA, price", "Kruskal-Wallis, price", "ANOVA, log(price)", "ANOVA, price per carat"), statistic = c(tab[["F value"]][1], unname(w$statistic), unname(kw$statistic), summary(fl)[[1]][["F value"]][1], summary(fp)[[1]][["F value"]][1]),
  p_value = c(tab[["Pr(>F)"]][1], w$p.value, kw$p.value, summary(fl)[[1]][["Pr(>F)"]][1], summary(fp)[[1]][["Pr(>F)"]][1]), eta_squared = c(eta2, NA, NA, eta2l, eta2p)); print(format(res, digits = 3), row.names = FALSE)
cat(sprintf("Eta-squared (price) = %.4f: colour explains only %.1f%% of price variation; per-carat price: %.1f%%\n", eta2, 100 * eta2, 100 * eta2p))
tk <- TukeyHSD(fit)$color; cat("\nTukey HSD (all 21 colour pairs):\n"); print(round(tk, 1)); ns <- rownames(tk)[tk[, 4] >= 0.05]; cat("Pairs NOT significantly different:", ifelse(length(ns), paste(ns, collapse = ", "), "none"), "\n")
cat("Games-Howell-style check (Welch t-tests, Holm adjusted) for the pairs not significant in Tukey:\n"); ph <- pairwise.t.test(dd$price, dd$color, pool.sd = FALSE, p.adjust.method = "holm"); print(round(ph$p.value[c("E", "J"), c("D", "E")], 4))
set.seed(6004); sm <- dd[sample(nrow(dd), 300), ]; fs <- summary(aov(price ~ color, sm))[[1]]
cat(sprintf("Sample-size demonstration: the same ANOVA on a random 300 stones gives F = %.2f, p = %.4f, eta-squared = %.3f; on all %d stones p < 1e-16 with eta-squared = %.3f. The effect size barely changes; the p-value does.\n", fs[["F value"]][1], fs[["Pr(>F)"]][1], fs[["Sum Sq"]][1] / sum(fs[["Sum Sq"]]), nrow(dd), eta2))

cat("\n--- Investigation C: cut and clarity ---\n")
cat("H0: cut and clarity are independent.  H1: cut and clarity are associated.\n")
tb <- table(dd$cut, dd$clarity); ch <- chisq.test(tb); cat(sprintf("Assumptions: minimum expected count = %.1f (rule: all >= 5) -> chi-square approximation valid; observations are different stones (independence assumed, see limitations).\n", min(ch$expected)))
cat(sprintf("Chi-square = %.1f, df = %d, p = %s, Cramer's V = %.3f\n", ch$statistic, ch$parameter, format.pval(ch$p.value, digits = 3, eps = 1e-16), cramers_v(tb)))
set.seed(6005); mc <- chisq.test(tb, simulate.p.value = TRUE, B = 5000); cat(sprintf("Monte Carlo check (5,000 simulations): p = %.4f\n", mc$p.value))
sr <- ch$stdres; top <- which(abs(sr) > 15, arr.ind = TRUE); cat("Largest standardised residuals (|z| > 15):\n"); print(data.frame(cut = rownames(sr)[top[, 1]], clarity = colnames(sr)[top[, 2]], std_residual = round(sr[top], 1), observed = tb[top], expected = round(ch$expected[top], 0)), row.names = FALSE)

cat("\n=== Comparison with the predictions (Stage 4) ===\n")
v <- cramers_v(tb)
cmp <- data.frame(id = c("T", "A", "C"), predicted = predictions$expected,
  observed = c(sprintf("p < 1e-16; %s higher by %.0f USD; d = %.2f (medium)", ifelse(ideal_higher, "Ideal", "Premium"), abs(diff(tt$estimate)), abs(dT)), sprintf("p < 1e-16; eta-squared = %.3f; D-E %s", eta2, ifelse("E-D" %in% ns, "not different", "different")), sprintf("p < 1e-16; V = %.3f", v)),
  verdict = c(ifelse(tt$p.value < 0.05 && abs(dT) < 0.2 && !ideal_higher, "SUPPORTED", ifelse(tt$p.value < 0.05, "significance supported; direction and size NOT supported", "NOT supported")), ifelse(eta2 < 0.06 && "E-D" %in% ns, "SUPPORTED", "partly supported"), ifelse(ch$p.value < 0.05 && v < 0.15, "SUPPORTED", "partly supported")))
print(cmp, right = FALSE, row.names = FALSE)
cat("\n=== STAGE 6: DEFENCE ===\n")
cat(sprintf("Statistical versus practical significance: with %d stones every test is significant; the effect sizes tell the real story: cut vs price in the 1-carat band d = %.2f (a gap of about USD %.0f on a mean price near USD %.0f), colour explains %.1f%% of price variation, cut-clarity V = %.2f.\n", nrow(dd), dT, abs(diff(tt$estimate)), mean(band$price), 100 * eta2, v))
cat("Confounding: colour looks 'better when worse' (J dearer than D) only because J stones are heavier; per carat the colour grades differ little (eta-squared per carat above).\n")
cat("Limits of the data: one online retailer's catalogue (sampling bias), asking prices not sale prices, no date, certification or fluorescence variables, round cuts only; stones are not independent random draws.\n")
cat("Decision-maker can conclude: weight (carat) is by far the strongest price driver (log-log slope 1.68, R-squared 0.93); cut and colour grades move prices modestly once weight is controlled; better cuts tend to come with cleaner stones.\n")
cat("Cannot conclude: that changing a stone's colour or cut would change its price by the observed gaps (observational data), that results hold for other retailers or markets, or that small p-values mean large differences.\n")

# ===================== b1 =====================
# TASK B1: Chi-square tests - telecom customer churn
options(width = 90)
cat("=== B1.1 Data and design ===\n")
cat("Business question: is customer churn related to the type of plan? Secondary: does the region mix match the company's claim of 50% / 30% / 20%?\n")
set.seed(1001); n <- 500
plan <- factor(sample(c("Prepaid", "Postpaid", "Family"), n, TRUE, prob = c(0.45, 0.35, 0.20)), levels = c("Prepaid", "Postpaid", "Family"))
p_churn <- c(Prepaid = 0.32, Postpaid = 0.18, Family = 0.12)[as.character(plan)]
churn <- factor(ifelse(runif(n) < p_churn, "Yes", "No"), levels = c("No", "Yes"))
region <- factor(sample(c("Urban", "Suburban", "Rural"), n, TRUE, prob = c(0.44, 0.34, 0.22)), levels = c("Urban", "Suburban", "Rural"))
age <- factor(sample(c("18-25", "26-40", "41-60", "60+"), n, TRUE, prob = c(0.2, 0.4, 0.3, 0.1)), levels = c("18-25", "26-40", "41-60", "60+"))
cust <- data.frame(plan, region, age, churn)
cat("Simulated 500 customers with plan, region, age group and churn status (churn probabilities by plan: Prepaid 32%, Postpaid 18%, Family 12%).\n")
print(head(cust, 5), row.names = FALSE)

cat("\n=== B1.2 Test of independence: plan x churn ===\n")
tb <- table(cust$plan, cust$churn); print(addmargins(tb)); cat("\nRow percentages (churn rate within each plan):\n"); print(round(100 * prop.table(tb, 1), 1))
cat("\nH0: churn is independent of plan type.  H1: churn depends on plan type.\n")
E <- outer(rowSums(tb), colSums(tb)) / sum(tb); cat("Expected counts under H0 = row total x column total / grand total:\n"); print(round(E, 2))
cat(sprintf("Hand calculation for Prepaid/Yes: %d x %d / %d = %.2f ; Family/No: %d x %d / %d = %.2f\n", rowSums(tb)[1], colSums(tb)[2], sum(tb), E[1, 2], rowSums(tb)[3], colSums(tb)[1], sum(tb), E[3, 1]))
chi_manual <- sum((tb - E)^2 / E); df <- (nrow(tb) - 1) * (ncol(tb) - 1); ch <- chisq.test(tb)
cat(sprintf("Chi-square = sum (O - E)^2 / E = %.3f (manual) | chisq.test = %.3f | df = (3 - 1)(2 - 1) = %d | p = %s | smallest expected count = %.1f\n", chi_manual, ch$statistic, df, format.pval(ch$p.value, digits = 3, eps = 1e-4), min(E)))
cat("Standardised residuals (|z| > 2 marks a cell that departs from independence):\n"); print(round(ch$stdres, 2))
V <- cramers_v(tb); cat(sprintf("Cramer's V = sqrt(chi2 / (n x min(r-1, c-1))) = %.3f (%s association)\n", V, ifelse(V < 0.1, "negligible", ifelse(V < 0.3, "weak to moderate", "strong"))))
cat(sprintf("Retention-team view: prepaid churn %.1f%% against %.1f%% for all other plans; odds ratio = %.2f; two-proportion test p = %s\n", 100 * tb[1, 2] / sum(tb[1, ]), 100 * sum(tb[2:3, 2]) / sum(tb[2:3, ]),
  (tb[1, 2] / tb[1, 1]) / (sum(tb[2:3, 2]) / sum(tb[2:3, 1])), format.pval(prop.test(c(tb[1, 2], sum(tb[2:3, 2])), c(sum(tb[1, ]), sum(tb[2:3, ])))$p.value, digits = 3, eps = 1e-4)))

cat("\n=== B1.3 Goodness-of-fit: does the region mix match 50% / 30% / 20% ? ===\n")
ob <- table(cust$region); ex <- 500 * c(0.5, 0.3, 0.2); g <- chisq.test(ob, p = c(0.5, 0.3, 0.2))
print(data.frame(region = names(ob), observed = as.vector(ob), expected = ex, std_residual = round(as.vector(g$stdres), 2)), row.names = FALSE)
cat(sprintf("H0: the region shares are 50/30/20. Chi-square = %.3f, df = %d, p = %.4f -> %s\n", g$statistic, g$parameter, g$p.value, ifelse(g$p.value < 0.05, "reject H0: the actual mix differs from the claim", "no evidence against the claim")))

cat("\n=== B1.4 Small-sample problem: only 30 customers, age group x churn ===\n")
set.seed(1002); sm <- cust[sample(n, 30), ]; ts <- table(sm$age, sm$churn); print(addmargins(ts))
Es <- suppressWarnings(chisq.test(ts)$expected); cat(sprintf("Expected counts below 5: %d of %d cells (smallest %.2f) -> the chi-square approximation is NOT reliable\n", sum(Es < 5), length(Es), min(Es)))
w <- tryCatch({ chisq.test(ts); "no warning" }, warning = function(w) conditionMessage(w)); cat("R warning:", w, "\n")
ps <- suppressWarnings(chisq.test(ts)$p.value); fe <- fisher.test(ts); set.seed(1003); mc <- chisq.test(ts, simulate.p.value = TRUE, B = 10000)
ts2 <- rbind(ts[1:2, ], colSums(ts[3:4, , drop = FALSE])); rownames(ts2) <- c("18-25", "26-40", "41+"); ps2 <- suppressWarnings(chisq.test(ts2)); fe2 <- fisher.test(ts2)
cmp <- data.frame(approach = c("Pearson chi-square, 4 age groups (unreliable)", "Fisher exact, 4 age groups", "Monte Carlo chi-square, 4 age groups", "Merge 41-60 and 60+, Pearson chi-square", "Merge 41-60 and 60+, Fisher exact"),
  p_value = c(ps, fe$p.value, mc$p.value, ps2$p.value, fe2$p.value), valid = c("no", "yes (exact)", "yes", ifelse(min(ps2$expected) >= 5, "yes", "still < 5 in some cells"), "yes (exact)"))
print(format(cmp, digits = 3), right = FALSE, row.names = FALSE); cat(sprintf("Smallest expected count after merging: %.2f\n", min(ps2$expected)))
cat("Conclusion: with 30 customers no approach finds a clear age effect; the larger-sample result for plan x churn must not be compared with this one.\n")
png("fig/fig_b1_churn.png", width = 1800, height = 700, res = 150); par(mfrow = c(1, 3), mar = c(4.5, 4.5, 3, 1))
barplot(t(100 * prop.table(tb, 1)), beside = TRUE, col = c("#9ecae1", "#fc9272"), legend.text = c("Stayed", "Churned"), args.legend = list(x = "topright", bty = "n", cex = 0.8), ylab = "% of plan customers", main = "Churn rate by plan")
mosaicplot(tb, color = c("#9ecae1", "#fc9272"), main = "Mosaic: plan x churn", xlab = "Plan", ylab = "Churn", shade = FALSE)
barplot(rbind(observed = as.vector(ob), expected = ex), beside = TRUE, names.arg = names(ob), col = c("#74c476", "#d9d9d9"), legend.text = c("observed", "claimed 50/30/20"), args.legend = list(x = "topright", bty = "n", cex = 0.8), ylab = "Customers", main = "Region mix versus claim"); dev.off()

# ===================== b2 =====================
# TASK B2: Real-data cleaning and exploratory analysis (Boston housing, MASS package)
options(width = 90)
cat("=== B2.1 Dataset ===\n")
cat("Dataset: Boston from the MASS package (public; 506 census tracts of the Boston area, 1970 census; domain: housing and neighbourhood analysis).\n")
bos <- MASS::Boston; write.csv(bos, "data/boston_raw.csv", row.names = FALSE)
cat("The 'black' variable (a transformed racial composition index) is EXCLUDED from all analysis: it is an ethically problematic, deliberately constructed variable and is not needed for the questions asked.\n")
vt <- data.frame(variable = c("medv", "rm", "lstat", "crim", "nox", "age", "dis", "tax", "ptratio", "indus", "zn", "chas", "rad"),
  meaning = c("median home value (USD 1000s)", "average rooms per dwelling", "% lower-status population", "per-capita crime rate", "nitrogen oxide level", "% homes built before 1940", "distance to job centres",
              "property tax per USD 10,000", "pupil-teacher ratio", "% non-retail business acres", "% large residential lots", "borders Charles River (1 = yes)", "access to radial highways"),
  type = c(rep("continuous", 11), "binary nominal", "ordinal index, 9 values"))
print(vt, right = FALSE, row.names = FALSE)
cat("\nn =", nrow(bos), "tracts; numeric analysis variables:", sum(vt$type == "continuous"), "; categorical variables: chas (2 levels) and access group derived from rad (3 levels)\n")
cat("\n=== B2.2 Data quality ===\n")
cat("Missing values:", sum(is.na(bos)), "| duplicate rows:", sum(duplicated(bos)), "\n")
cat("medv values equal to 50.0 (the maximum, a CENSORING ceiling in the original survey):", sum(bos$medv == 50), "tracts (", round(100 * mean(bos$medv == 50), 1), "% )\n")
iqr_out <- function(x) { q <- quantile(x, c(.25, .75)); sum(x < q[1] - 1.5 * diff(q) | x > q[2] + 1.5 * diff(q)) }
ov <- c("medv", "rm", "lstat", "crim", "nox", "age", "tax", "ptratio"); oz <- data.frame(variable = ov, IQR_outliers = sapply(ov, function(v) iqr_out(bos[[v]])), z_over_3 = sapply(ov, function(v) sum(abs(scale(bos[[v]])) > 3)), row.names = NULL); print(oz, row.names = FALSE)
cat("\nDecisions: (1) no rows removed: there are no missing values or duplicates; (2) the 16 censored medv = 50 tracts are KEPT but flagged, and each medv analysis is repeated without them as a sensitivity check; (3) crime-rate and room outliers are real tracts and are kept (use rank-based methods where needed).\n")
bos$river <- factor(ifelse(bos$chas == 1, "Borders river", "Away from river"), levels = c("Away from river", "Borders river"))
bos$access <- cut(bos$rad, breaks = c(0, 4, 8, 24), labels = c("Low (1-4)", "Medium (5-8)", "High (24)")); bos$censored <- bos$medv == 50
bos$high_value <- factor(ifelse(bos$medv >= median(bos$medv), "Above median", "Below median"), levels = c("Below median", "Above median"))
write.csv(bos[setdiff(names(bos), "black")], "data/boston_clean.csv", row.names = FALSE)
cat("Derived: river (from chas), access (rad grouped 1-4 / 5-8 / 24; group sizes", paste(table(bos$access), collapse = " / "), "), high_value (medv above or below the median)\n")
cat("\n=== B2.3 Univariate analysis ===\n")
uv <- t(sapply(ov, function(v) { z <- bos[[v]]; c(mean = mean(z), median = median(z), sd = sd(z), IQR = IQR(z), skewness = shape_stats(z)[[1]], excess_kurtosis = shape_stats(z)[[2]]) })); print(round(uv, 2))
cat("Strongly right-skewed variables (skewness > 1):", paste(ov[uv[, "skewness"] > 1], collapse = ", "), "\n")
cat("\n=== B2.4 Bivariate analysis ===\n")
num <- c("medv", "rm", "lstat", "crim", "nox", "age", "dis", "tax", "ptratio"); cm <- cor(bos[num]); cs <- cor(bos[num], method = "spearman")
cat("Pearson correlations with medv:\n"); print(round(sort(cm[-1, "medv"], decreasing = TRUE), 3)); cat("Spearman correlations with medv:\n"); print(round(cs[-1, "medv"][names(sort(cm[-1, "medv"], decreasing = TRUE))], 3))
cat(sprintf("\nlstat vs medv: Pearson %.3f, Spearman %.3f (the relationship is curved: R-squared of a line %.3f, of log(lstat) %.3f)\n", cm["lstat", "medv"], cs["lstat", "medv"], summary(lm(medv ~ lstat, bos))$r.squared, summary(lm(medv ~ log(lstat), bos))$r.squared))
cat(sprintf("crim vs medv: Pearson %.3f, Spearman %.3f (extreme crime values distort the Pearson coefficient)\n", cm["crim", "medv"], cs["crim", "medv"]))
cat("\nMedian home value (USD 1000s) by river and by highway access:\n"); print(aggregate(medv ~ river, bos, function(z) c(n = length(z), mean = mean(z), median = median(z), sd = sd(z))))
print(aggregate(medv ~ access, bos, function(z) c(n = length(z), mean = mean(z), median = median(z), sd = sd(z))))
cat("\nOther variables by access group (mean):\n"); print(aggregate(cbind(tax, crim, nox, ptratio, lstat, rm) ~ access, bos, mean), digits = 3)
cat("\nContingency table river x access:\n"); tb <- table(bos$river, bos$access); print(addmargins(tb)); cat("Row percentages:\n"); print(round(100 * prop.table(tb, 1), 1))
cat(sprintf("Share of tracts with crime rate below 1: %.0f%% (median %.2f, mean %.2f, maximum %.1f)\n", 100 * mean(bos$crim < 1), median(bos$crim), mean(bos$crim), max(bos$crim)))
cat(sprintf("Tracts with crime rate above 10: %d, all with access = %s and mean medv %.1f\n", sum(bos$crim > 10), paste(unique(as.character(bos$access[bos$crim > 10])), collapse = "/"), mean(bos$medv[bos$crim > 10])))
png("fig/fig_b2_univariate.png", width = 1800, height = 1100, res = 150); par(mfrow = c(2, 3), mar = c(4.5, 4.5, 3, 1))
hist(bos$medv, breaks = 30, col = "#9ecae1", main = "medv (spike at 50 = censored)", xlab = "Median value (USD 1000s)"); hist(bos$rm, breaks = 30, col = "#a1d99b", main = "rm (rooms)", xlab = "Rooms"); hist(bos$lstat, breaks = 30, col = "#fdd0a2", main = "lstat (right-skewed)", xlab = "% lower status")
hist(bos$crim, breaks = 50, col = "#fcbba1", main = "crim (extreme skew)", xlab = "Crime rate"); boxplot(bos$crim, col = "#fcbba1", main = "crim boxplot", ylab = "Crime rate"); hist(log(bos$crim), breaks = 30, col = "#bcbddc", main = "log(crim)", xlab = "log crime rate"); dev.off()
png("fig/fig_b2_bivariate.png", width = 1800, height = 1100, res = 150); par(mfrow = c(2, 3), mar = c(4.5, 4.5, 3, 1))
plot(bos$rm, bos$medv, pch = 16, col = rgb(0.2, 0.4, 0.7, 0.5), xlab = "Rooms (rm)", ylab = "medv", main = sprintf("medv vs rm (r = %.2f)", cm["rm", "medv"])); abline(lm(medv ~ rm, bos), col = "red", lwd = 2)
plot(bos$lstat, bos$medv, pch = 16, col = rgb(0.2, 0.4, 0.7, 0.5), xlab = "lstat", ylab = "medv", main = sprintf("medv vs lstat (r = %.2f, rho = %.2f)", cm["lstat", "medv"], cs["lstat", "medv"])); abline(lm(medv ~ lstat, bos), col = "red", lwd = 2); lines(lowess(bos$lstat, bos$medv), col = "darkgreen", lwd = 2, lty = 2)
boxplot(medv ~ river, bos, col = c("#c7e9c0", "#9ecae1"), ylab = "medv", main = "medv by river"); boxplot(medv ~ access, bos, col = c("#c6dbef", "#fdd0a2", "#fcbba1"), ylab = "medv", main = "medv by highway access")
boxplot(tax ~ access, bos, col = c("#c6dbef", "#fdd0a2", "#fcbba1"), ylab = "tax", main = "Tax by highway access")
labs <- colnames(cm); image(1:9, 1:9, t(cm)[, 9:1], col = hcl.colors(21, "Blue-Red 3"), zlim = c(-1, 1), axes = FALSE, xlab = "", ylab = "", main = "Correlation matrix"); axis(1, 1:9, labs, las = 2, cex.axis = 0.7); axis(2, 1:9, rev(labs), las = 1, cex.axis = 0.7); dev.off()
cat("\nFigures saved.\n")

# ===================== b3 =====================
# TASK B3: Three statistical investigations on the Boston data
options(width = 90)
bos <- read.csv("data/boston_clean.csv", stringsAsFactors = FALSE)
bos$river <- factor(bos$river, levels = c("Away from river", "Borders river")); bos$access <- factor(bos$access, levels = c("Low (1-4)", "Medium (5-8)", "High (24)"))
bos$high_value <- factor(bos$high_value, levels = c("Below median", "Above median"))

cat("=== STAGE A: QUESTIONS AND TEST CHOICE ===\n")
qs <- data.frame(id = c("T", "A", "C"), question = c("Do tracts bordering the Charles River have a different mean home value (medv)?", "Does mean home value differ among the three highway-access groups?", "Is bordering the river associated with the highway-access group?"),
  variables = c("medv (numeric) by river (2 groups)", "medv (numeric) by access (3 groups)", "river (2 levels) x access (3 levels)"), test = c("Welch two-sample t-test", "one-way ANOVA (Welch ANOVA / Kruskal-Wallis as checks)", "chi-square test of independence"),
  why = c("numeric response and two independent groups of very different size (35 vs 471)", "numeric response and three groups; several t-tests would inflate the Type I error", "two categorical variables; the question is about association, not means"))
print(qs, right = FALSE, row.names = FALSE)
cat("\nFamily-wise note: three tests are run, so a Bonferroni-style threshold would be 0.05 / 3 = 0.0167; conclusions are checked against both 0.05 and 0.0167.\n")

cat("\n=== STAGE B: PREDICTIONS (recorded after the EDA and BEFORE any formal test was run) ===\n")
predictions <- data.frame(id = c("T", "A", "C"), expected = c("significant (p < 0.05): river tracts dearer by roughly USD 4,000 to 8,000; medium effect; the gap is smaller by median than by mean, so a rank test is less extreme",
  "highly significant (p < 0.001) with a large effect (eta-squared about 0.15 to 0.25), driven by the High-access group; Tukey: High differs from Low and Medium; Low vs Medium is borderline",
  "NOT significant (p > 0.05): river tracts are spread across the three access groups much like other tracts; all expected counts above 5"),
  eda_evidence = c("river mean 28.4 vs 22.1 (n = 35 vs 471); medians 23.3 vs 20.9", "access means 23.7 / 25.8 / 16.4; High-access tracts also have tax 666 vs 304 / 331 and crime 12.8 vs 0.3 / 0.5", "river share: 5.7% / 8.8% / 6.1% of Low / Medium / High groups; row percentages 38 / 35 / 26 vs 31 / 46 / 23"))
print(predictions, right = FALSE, row.names = FALSE)

cat("\n=== STAGE C: ASSUMPTION CHECKS ===\n")
a <- bos$medv[bos$river == "Away from river"]; b <- bos$medv[bos$river == "Borders river"]
cat("--- T-test ---\n")
cat(sprintf("Normality: Shapiro-Wilk away n = %d: W = %.3f, p = %.2g; river n = %d: W = %.3f, p = %.3g -> both depart from normality (right-skew and the 50.0 ceiling). Large samples help for the away group (n = %d) but the river group has only %d tracts, so a rank-based check is also reported.\n", length(a), shapiro.test(a)$statistic, shapiro.test(a)$p.value, length(b), shapiro.test(b)$statistic, shapiro.test(b)$p.value, length(a), length(b)))
lv <- car::leveneTest(medv ~ river, bos); cat(sprintf("Equal variances: SD %.2f vs %.2f; Levene F = %.2f, p = %.3f -> %s: Welch's test is used (it does not need equal variances).\n", sd(a), sd(b), lv$`F value`[1], lv$`Pr(>F)`[1], ifelse(lv$`Pr(>F)`[1] < 0.05, "unequal", "not clearly unequal")))
cat("Independence: tracts are geographic neighbours, so neighbouring tracts have similar values (spatial dependence); the river tracts sit along one river. The effective sample size is smaller than 506, so p-values are somewhat optimistic.\n")
cat("--- ANOVA ---\n")
fit <- aov(medv ~ access, bos); tab <- summary(fit)[[1]]; lv2 <- car::leveneTest(medv ~ access, bos); sr <- residuals(fit)
cat(sprintf("Residual normality: Shapiro W = %.3f, p = %.2g (skew + censoring); equal variances: SDs %s; Levene F = %.2f, p = %.3f -> %s.\n", shapiro.test(sr)$statistic, shapiro.test(sr)$p.value, paste(round(tapply(bos$medv, bos$access, sd), 2), collapse = " / "), lv2$`F value`[1], lv2$`Pr(>F)`[1], ifelse(lv2$`Pr(>F)`[1] < 0.05, "variances unequal", "variances similar")))
cat("Group sizes are 192 / 182 / 132 (reasonably balanced); independence has the same spatial caveat. Robust alternatives (Welch ANOVA, Kruskal-Wallis, Holm-adjusted Welch pairs) are reported with the classical result.\n")
cat("--- Chi-square ---\n")
tb <- table(bos$river, bos$access); ch <- chisq.test(tb); cat(sprintf("Expected counts: smallest %.2f (rule: all >= 5) -> approximation valid. Tracts are not independent draws (spatial dependence), a limitation for any test of association.\n", min(ch$expected)))
png("fig/fig_b3_assump.png", width = 1800, height = 700, res = 150); par(mfrow = c(1, 3), mar = c(4.5, 4.5, 3, 1))
qqnorm(a, main = "T: medv, away from river", pch = 16, cex = 0.6, col = "#3182bd"); qqline(a, col = "red", lwd = 2); qqnorm(b, main = "T: medv, borders river", pch = 16, cex = 0.8, col = "#31a354"); qqline(b, col = "red", lwd = 2)
qqnorm(sr, main = "A: ANOVA residuals", pch = 16, cex = 0.6, col = "#756bb1"); qqline(sr, col = "red", lwd = 2); dev.off()

cat("\n=== STAGE D: TESTS, EFFECT SIZES, CONFIDENCE INTERVALS ===\n")
cat("\n--- T: river vs away (Welch, two-tailed) ---\n")
cat("H0: mean medv is equal for the two groups.  H1: the means differ.\n")
tt <- t.test(medv ~ river, bos); d <- cohen_d_two(b, a); wt <- suppressWarnings(wilcox.test(medv ~ river, bos, conf.int = TRUE))
cat(sprintf("Welch t = %.3f, df = %.1f, p = %.4f; difference (borders - away) = %.2f thousand USD, 95%% CI [%.2f, %.2f]; Cohen's d = %.2f\n", tt$statistic, tt$parameter, tt$p.value, mean(b) - mean(a), -tt$conf.int[2], -tt$conf.int[1], d))
cat(sprintf("Rank-based check: Wilcoxon p = %.4f, median shift (borders - away) = %.2f thousand USD\n", wt$p.value, -wt$estimate))
bc <- bos[!bos$censored == "TRUE", ]; tc <- t.test(medv ~ river, bc); cat(sprintf("Sensitivity without the %d censored (medv = 50) tracts: difference (borders - away) %.2f, Welch p = %.4f, d = %.2f\n", sum(bos$censored == "TRUE"), diff(tc$estimate), tc$p.value, cohen_d_two(bc$medv[bc$river == "Borders river"], bc$medv[bc$river == "Away from river"])))
cat(sprintf("Censored tracts: %d of the %d river tracts and %d of the %d other tracts have medv = 50\n", sum(b == 50), length(b), sum(a == 50), length(a)))
cat("\n--- A: ANOVA on access groups ---\n")
cat("H0: all three mean values are equal.  H1: at least one differs.\n"); print(tab)
ssb <- tab[["Sum Sq"]][1]; ssw <- tab[["Sum Sq"]][2]; msw <- tab[["Mean Sq"]][2]; eta2 <- ssb / (ssb + ssw); om2 <- (ssb - 2 * msw) / (ssb + ssw + msw)
w <- oneway.test(medv ~ access, bos, var.equal = FALSE); kw <- kruskal.test(medv ~ access, bos)
cat(sprintf("Eta-squared = %.3f, omega-squared = %.3f (about %.0f%% of the variation in value is associated with highway-access group)\n", eta2, om2, 100 * eta2))
cat(sprintf("Welch ANOVA F = %.2f, p = %s | Kruskal-Wallis chi-square = %.2f, p = %s -> same conclusion as the classical F-test\n", w$statistic, format.pval(w$p.value, digits = 3, eps = 1e-16), kw$statistic, format.pval(kw$p.value, digits = 3, eps = 1e-16)))
tk <- TukeyHSD(fit)$access; cat("Tukey HSD post-hoc:\n"); print(round(tk, 3)); ph <- pairwise.t.test(bos$medv, bos$access, pool.sd = FALSE, p.adjust.method = "holm"); cat("Holm-adjusted Welch pairwise p-values (no equal-variance assumption):\n"); print(round(ph$p.value, 4))
bc2 <- summary(aov(medv ~ access, bc))[[1]]; cat(sprintf("Sensitivity without censored tracts: F = %.1f, p = %s, eta-squared = %.3f\n", bc2[["F value"]][1], format.pval(bc2[["Pr(>F)"]][1], digits = 3, eps = 1e-16), bc2[["Sum Sq"]][1] / sum(bc2[["Sum Sq"]])))
cat("\n--- C: river x access ---\n")
cat("H0: river and access group are independent.  H1: they are associated.\n"); print(addmargins(tb)); print(round(ch$expected, 2))
set.seed(3001); mc <- chisq.test(tb, simulate.p.value = TRUE, B = 10000); V <- cramers_v(tb)
cat(sprintf("Chi-square = %.3f, df = %d, p = %.4f | Monte Carlo p = %.4f | Cramer's V = %.3f | largest |standardised residual| = %.2f\n", ch$statistic, ch$parameter, ch$p.value, mc$p.value, V, max(abs(ch$stdres))))

cat("\n=== Comparison with the predictions (Stage B) ===\n")
cmp <- data.frame(id = c("T", "A", "C"), predicted = c("significant, +4 to +8 thousand USD, medium effect", "p < 0.001, eta-squared 0.15-0.25, High differs from Low and Medium", "NOT significant"),
  observed = c(sprintf("p = %.4f, +%.1f thousand, d = %.2f; Wilcoxon p = %.3f", tt$p.value, mean(b) - mean(a), d, wt$p.value), sprintf("p = %s, eta-squared = %.3f; Tukey Low-Medium p = %.3f", format.pval(tab[["Pr(>F)"]][1], digits = 2, eps = 1e-16), eta2, tk["Medium (5-8)-Low (1-4)", 4]), sprintf("p = %.3f, V = %.3f", ch$p.value, V)),
  verdict = c(ifelse(tt$p.value < 0.05 && (mean(b) - mean(a)) > 4 && (mean(b) - mean(a)) < 8 && abs(d) >= 0.5, "SUPPORTED", "partly supported"), ifelse(tab[["Pr(>F)"]][1] < 0.001 && eta2 > 0.15 && eta2 < 0.25 && all(tk[c("High (24)-Low (1-4)", "High (24)-Medium (5-8)"), 4] < 0.05), "SUPPORTED", "partly supported"), ifelse(ch$p.value > 0.05, "SUPPORTED", "NOT supported")))
print(cmp, right = FALSE, row.names = FALSE)

cat("\n=== STAGE E: DEFENCE ===\n")
cat(sprintf("1. Statistical vs practical: the river difference of %.1f thousand USD is statistically clear (p = %.4f at both 0.05 and 0.0167) and of medium size (d = %.2f), but it rests on only 35 tracts and shrinks to %.1f thousand (p = %.3f, no longer significant) when the censored values are removed, so it is fragile. The access effect (eta-squared %.2f) is both significant and large; the chi-square result (V = %.2f) shows no practical link.\n", mean(b) - mean(a), tt$p.value, d, diff(tc$estimate), tc$p.value, eta2, V))
cat("2. Association is not causation: river tracts are dearer for reasons that travel with location (scenery, older prestigious neighbourhoods); high-access tracts are cheaper together with higher tax, crime and pollution. These are observational tract averages, so no single cause can be isolated.\n")
cat("3. Ecological caution: the unit is a census tract, not a household; findings about tracts must not be applied to individual homes.\n")
cat("4. Limitations: 1970 data; censoring at 50.0 (16 tracts); spatial dependence between neighbouring tracts; only 35 river tracts; the 'black' variable was deliberately not used; the highway index is grouped into three bands, which loses detail.\n")
cat("5. A decision-maker can conclude: highway-access group is strongly associated with lower values (the High group is about USD 7,000 to 9,000 cheaper than the others), river frontage is associated with higher values, and river frontage is unrelated to access group. They cannot conclude that building a highway ramp lowers prices by these amounts.\n")
png("fig/fig_b3_results.png", width = 1800, height = 650, res = 150); par(mfrow = c(1, 3), mar = c(4.5, 4.5, 3, 1))
boxplot(medv ~ river, bos, col = c("#c7e9c0", "#9ecae1"), ylab = "medv (USD 1000s)", main = sprintf("T: Welch p = %.4f", tt$p.value)); points(1:2, tapply(bos$medv, bos$river, mean), pch = 18, col = "red", cex = 1.5)
plot(TukeyHSD(fit), las = 1, cex.axis = 0.7); barplot(t(100 * prop.table(tb, 2)), beside = FALSE, col = c("#c7e9c0", "#9ecae1"), legend.text = rownames(tb), args.legend = list(x = "topright", bty = "n", cex = 0.7), ylab = "% of tracts in access group", main = sprintf("C: p = %.2f", ch$p.value)); dev.off()

# ===================== b4 =====================
# TASK B4: Fertiliser decision for 500 farmers - ANOVA with a cost constraint
options(width = 90)
cat("=== B4.1 Why ANOVA, and the multiple-testing risk ===\n")
k <- 3; m <- choose(k, 2); cat(sprintf("Three fertilisers (Compost, NPK Blend, Bio-Fertiliser) -> %d pairwise t-tests; P(at least one false positive) = 1 - 0.95^%d = %.4f. One-way ANOVA tests all means together at a single 5%% level.\n", m, m, 1 - 0.95^m))
set.seed(4001); n <- 25; mu <- c(Compost = 36, NPK = 44, Bio = 47.5)
fert <- data.frame(yield = c(rnorm(n, mu[1], 6), rnorm(n, mu[2], 6), rnorm(n, mu[3], 6)), fertiliser = factor(rep(names(mu), each = n), levels = names(mu)))
cat("Design: 3 fertilisers x 25 independent plots, randomised allocation; true mean yields (kg per plot) set at Compost 36, NPK 44, Bio 47.5, SD 6 (NPK-Bio gap of 3.5 kg is deliberately modest).\n")
cat("\nPREDICTIONS (before analysis): (1) Compost clearly lowest; (2) NPK and Bio both clearly above Compost; (3) the NPK-Bio gap is too small for 25 plots per group to detect reliably (not significant).\n")
cat("\n=== B4.2 Analysis ===\n")
desc <- do.call(rbind, lapply(split(fert$yield, fert$fertiliser), function(z) c(n = length(z), mean = mean(z), sd = sd(z), median = median(z), min = min(z), max = max(z)))); print(round(desc, 2))
cat("H0: mean yield is the same for all three fertilisers. H1: at least one differs.\n")
fit <- aov(yield ~ fertiliser, fert); tab <- summary(fit)[[1]]; sh <- shapiro.test(residuals(fit)); bt <- bartlett.test(yield ~ fertiliser, fert); lv <- car::leveneTest(yield ~ fertiliser, fert)
cat(sprintf("Assumptions: residual Shapiro p = %.3f (normal); Bartlett p = %.3f, Levene p = %.3f (equal variances); independent randomised plots.\n", sh$p.value, bt$p.value, lv$`Pr(>F)`[1])); print(tab)
eta2 <- tab[["Sum Sq"]][1] / sum(tab[["Sum Sq"]]); cat(sprintf("Eta-squared = %.3f (%.0f%% of yield variation is due to fertiliser)\n", eta2, 100 * eta2))
tk <- TukeyHSD(fit)$fertiliser; cat("Tukey HSD:\n"); print(round(tk, 3))
unc <- pairwise.t.test(fert$yield, fert$fertiliser, p.adjust.method = "none")$p.value; cat("For contrast, UNCORRECTED pairwise p-values:\n"); print(round(unc, 4))
dn <- t.test(fert$yield[fert$fertiliser == "Bio"], fert$yield[fert$fertiliser == "NPK"]); dBN <- cohen_d_two(fert$yield[fert$fertiliser == "Bio"], fert$yield[fert$fertiliser == "NPK"])
cat(sprintf("Prediction check: (1)-(2) %s; (3) %s.\n", ifelse(all(tk[c("NPK-Compost", "Bio-Compost"), 4] < 0.05), "SUPPORTED", "NOT supported"), ifelse(tk["Bio-NPK", 4] >= 0.05, "SUPPORTED", "NOT supported: the sample difference (larger than the true 3.5 kg) was significant at 5%")))
cat(sprintf("Bio - NPK: difference %.2f kg (%.1f%%), 95%% CI [%.2f, %.2f], Welch p = %.3f (uncorrected), Tukey adjusted p = %.3f, Cohen's d = %.2f\n", mean(fert$yield[fert$fertiliser == "Bio"]) - mean(fert$yield[fert$fertiliser == "NPK"]), 100 * (mean(fert$yield[fert$fertiliser == "Bio"]) / mean(fert$yield[fert$fertiliser == "NPK"]) - 1), dn$conf.int[1], dn$conf.int[2], dn$p.value, tk["Bio-NPK", 4], dBN))
png("fig/fig_b4_box.png", width = 2000, height = 650, res = 150); par(mfrow = c(1, 3), mar = c(4.5, 4.5, 3, 1))
boxplot(yield ~ fertiliser, fert, col = c("#c7e9c0", "#9ecae1", "#fdd0a2"), ylab = "Yield (kg per plot)", main = "Yield by fertiliser"); points(1:3, tapply(fert$yield, fert$fertiliser, mean), pch = 18, col = "red", cex = 1.5)
qqnorm(residuals(fit), pch = 16, col = "#3182bd", main = "Residual Q-Q plot"); qqline(residuals(fit), col = "red", lwd = 2); plot(TukeyHSD(fit), las = 1, cex.axis = 0.8); dev.off()

cat("\n=== B4.3 Assumption violation: Bio plots become far more variable (true SD 14) ===\n")
set.seed(4002)
fv <- data.frame(yield = c(rnorm(n, 36, 6), rnorm(n, 44, 6), rnorm(n, 47.5, 14)), fertiliser = fert$fertiliser)
cat(sprintf("Group SDs: %s | Bartlett p = %.4f | Levene p = %.4f | residual Shapiro p = %.3f\n", paste(names(mu), round(tapply(fv$yield, fv$fertiliser, sd), 1), collapse = ", "), bartlett.test(yield ~ fertiliser, fv)$p.value, car::leveneTest(yield ~ fertiliser, fv)$`Pr(>F)`[1], shapiro.test(residuals(aov(yield ~ fertiliser, fv)))$p.value))
f2 <- aov(yield ~ fertiliser, fv); t2 <- summary(f2)[[1]]; w <- oneway.test(yield ~ fertiliser, fv, var.equal = FALSE); kw <- kruskal.test(yield ~ fertiliser, fv)
cat(sprintf("Classical ANOVA F = %.2f, p = %.4g | Welch ANOVA F = %.2f, p = %.4g | Kruskal-Wallis p = %.4g\n", t2[["F value"]][1], t2[["Pr(>F)"]][1], w$statistic, w$p.value, kw$p.value))
cat("Tukey (assumes equal variance):\n"); print(round(TukeyHSD(f2)$fertiliser[, c("diff", "p adj")], 4)); cat("Holm-adjusted Welch pairwise tests (no equal-variance assumption):\n"); print(round(pairwise.t.test(fv$yield, fv$fertiliser, pool.sd = FALSE, p.adjust.method = "holm")$p.value, 4))

cat("\n=== B4.4 Recommendation for the 500 farmers: NPK (base cost) or Bio (30% dearer) ===\n")
bio <- fert$yield[fert$fertiliser == "Bio"]; npk <- fert$yield[fert$fertiliser == "NPK"]; dif <- mean(bio) - mean(npk)
set.seed(4003); bt_d <- replicate(5000, mean(sample(bio, replace = TRUE)) - mean(sample(npk, replace = TRUE))); ci_b <- quantile(bt_d, c(0.025, 0.975))
cat(sprintf("Bootstrap 95%% CI for the Bio - NPK yield difference (5,000 resamples): [%.2f, %.2f] kg per plot; Welch interval [%.2f, %.2f]\n", ci_b[1], ci_b[2], dn$conf.int[1], dn$conf.int[2]))
pw <- power.t.test(delta = 3.5, sd = 6, sig.level = 0.05, power = 0.80); cat(sprintf("Power: with 25 plots per group the chance of detecting a true 3.5 kg gap (SD 6) is %.0f%%; 80%% power needs about %.0f plots per group.\n", 100 * power.t.test(n = 25, delta = 3.5, sd = 6)$power, ceiling(pw$n)))
cat("Economics (ASSUMPTIONS to be replaced by real farm data): NPK costs Rs 1,200 per plot; Bio costs 30% more (Rs 360 extra); grain price Rs 25 per kg.\n")
grid <- expand.grid(price = c(20, 25, 30), premium = c(0.2, 0.3, 0.4)); grid$extra_cost <- 1200 * grid$premium
grid$net_at_estimate <- dif * grid$price - grid$extra_cost; grid$net_at_lower_CI <- dn$conf.int[1] * grid$price - grid$extra_cost; grid$net_at_upper_CI <- dn$conf.int[2] * grid$price - grid$extra_cost
cat("Net gain per plot from choosing Bio (Rs):\n"); print(round(grid, 1), row.names = FALSE)
base <- grid[grid$price == 25 & grid$premium == 0.3, ]; cat(sprintf("At the stated assumptions (price 25, premium 30%%): net gain %.0f at the estimate, %.0f at the lower and %.0f at the upper confidence limit; break-even needs %.1f extra kg per plot (estimate %.2f kg).\n", base$net_at_estimate, base$net_at_lower_CI, base$net_at_upper_CI, 360 / 25, dif))
cat(sprintf("Break-even grain price at the estimated gain: Rs %.1f per kg.\n", 360 / dif))
rec <- ifelse(base$net_at_lower_CI > 0, "Bio-Fertiliser", ifelse(base$net_at_estimate > 0, "Bio is favoured on average but the evidence is uncertain; run a larger trial or pilot first", "NPK Blend"))
cat("Recommendation:", rec, "\n")
cat("Information still needed: real cost and price figures; whether the Bio effect is stable across soils and seasons; per-farm plot size; risk preference; a larger trial (about 48 plots per group for 80% power to resolve a 3.5 kg gap).\n")

# ===================== b5 =====================
# TASK B5: A reusable statistical analysis pipeline with built-in assumption checking, tests and a deliberate-error study
options(width = 90)
suppressMessages(library(car))
compare_groups <- function(y, g, alpha = 0.05) {
  if (!is.numeric(y)) stop("y must be numeric", call. = FALSE)
  ok <- !is.na(y) & !is.na(g); n_removed <- sum(!ok); y <- y[ok]; g <- droplevels(factor(g[ok])); k <- nlevels(g)
  if (k < 2) stop("need at least two groups with data", call. = FALSE)
  sizes <- table(g); if (any(sizes < 2)) stop("every group needs at least 2 observations", call. = FALSE)
  if (any(tapply(y, g, sd) == 0)) stop("a group has zero variance; the tests are undefined", call. = FALSE)
  sh <- sapply(levels(g), function(l) { z <- y[g == l]; if (length(z) >= 3 && length(z) <= 5000) shapiro.test(z)$p.value else NA })
  zres <- ave(y, g, FUN = function(v) (v - mean(v)) / sd(v)); if (length(zres) > 5000) zres <- sample(zres, 5000)
  normal_ok <- shapiro.test(zres)$p.value > alpha   # one pooled Shapiro test on group-standardised residuals: avoids many separate tests and is not fooled by unequal variances
  big <- min(sizes) >= 30
  lev <- car::leveneTest(y, g)$`Pr(>F)`[1]; equal_var <- lev > alpha
  use_param <- normal_ok || big                                   # central limit theorem allows parametric tests when every group has >= 30
  if (k == 2) {
    if (use_param && equal_var) { tt <- t.test(y ~ g, var.equal = TRUE); test <- "Student t-test" }
    else if (use_param) { tt <- t.test(y ~ g); test <- "Welch t-test" }
    else { tt <- suppressWarnings(wilcox.test(y ~ g)); test <- "Wilcoxon rank-sum test" }
    stat <- unname(tt$statistic); p <- tt$p.value; es <- cohen_d_two(y[g == levels(g)[1]], y[g == levels(g)[2]]); es_name <- "Cohen's d"; post <- NULL
  } else {
    fit <- aov(y ~ g); tab <- summary(fit)[[1]]
    if (use_param && equal_var) { test <- "One-way ANOVA + Tukey HSD"; stat <- tab[["F value"]][1]; p <- tab[["Pr(>F)"]][1]; tk <- TukeyHSD(fit)$g; post <- data.frame(pair = rownames(tk), diff = tk[, "diff"], p_adj = tk[, "p adj"], row.names = NULL) }
    else if (use_param) { w <- oneway.test(y ~ g); test <- "Welch ANOVA + Holm-adjusted Welch pairs"; stat <- unname(w$statistic); p <- w$p.value; ph <- pairwise.t.test(y, g, pool.sd = FALSE, p.adjust.method = "holm")$p.value
      post <- data.frame(pair = paste(rep(colnames(ph), each = nrow(ph)), rownames(ph), sep = " vs "), p_adj = as.vector(ph)); post <- post[!is.na(post$p_adj), ]
    } else { kw <- kruskal.test(y ~ g); test <- "Kruskal-Wallis + Holm-adjusted Wilcoxon pairs"; stat <- unname(kw$statistic); p <- kw$p.value; ph <- suppressWarnings(pairwise.wilcox.test(y, g, p.adjust.method = "holm"))$p.value
      post <- data.frame(pair = paste(rep(colnames(ph), each = nrow(ph)), rownames(ph), sep = " vs "), p_adj = as.vector(ph)); post <- post[!is.na(post$p_adj), ] }
    es <- tab[["Sum Sq"]][1] / sum(tab[["Sum Sq"]]); es_name <- "eta-squared"
  }
  size_label <- if (es_name == "eta-squared") ifelse(es < 0.01, "negligible", ifelse(es < 0.06, "small", ifelse(es < 0.14, "medium", "large"))) else ifelse(abs(es) < 0.2, "negligible", ifelse(abs(es) < 0.5, "small", ifelse(abs(es) < 0.8, "medium", "large")))
  list(test = test, k = k, n = as.vector(sizes), n_removed = n_removed, shapiro_p = sh, levene_p = lev, statistic = stat, p_value = p, effect = es, effect_name = es_name, effect_size_label = size_label, posthoc = post,
       decision = sprintf("%s: p = %s, %s = %.3f (%s) -> %s", test, format.pval(p, digits = 3, eps = 1e-4), es_name, es, size_label, ifelse(p < alpha, "statistically significant", "no significant difference")))
}
interpret_result <- function(res, what, unit = "") sprintf("%s: %s (%s). %s", what, ifelse(res$p_value < 0.05, "a statistically clear difference between the groups", "no clear difference between the groups"), res$decision, ifelse(res$p_value < 0.05 && res$effect_size_label %in% c("negligible", "small"), "The difference is real but small in practical terms.", ifelse(res$p_value < 0.05, "The difference is of practical importance.", "The data do not rule out no difference.")))
dump(c("compare_groups", "interpret_result", "cohen_d_two"), file = "R/stats_pipeline.R")
cat("Pipeline functions saved to R/stats_pipeline.R:", length(readLines("R/stats_pipeline.R")), "lines\n")
cat("\n=== B5.1 Pipeline structure ===\n")
print(data.frame(step = 1:6, section = c("Validate input", "Describe the groups", "Check assumptions", "Choose and run the test", "Effect size and post-hoc", "Interpret in plain language"),
  function_part = c("numeric y, NA removal, >= 2 groups, >= 2 observations, zero-variance guard", "group sizes, Shapiro p per group", "pooled Shapiro-Wilk on group-standardised residuals, Levene across groups, size rule (>= 30 per group lets the central limit theorem apply)",
                    "Student / Welch / Wilcoxon (2 groups); ANOVA / Welch ANOVA / Kruskal-Wallis (3+ groups)", "Cohen's d or eta-squared; Tukey or Holm-adjusted pairs", "interpret_result()")), right = FALSE, row.names = FALSE)

cat("\n=== B5.2 Test cases with EXPECTED results written before running ===\n")
set.seed(5001); ex <- function(...) list(...)
cases <- list(
  list(id = "T1 null effect", y = rnorm(60, 50, 10), g = rep(c("A", "B"), each = 30), expect = list(sig = FALSE, test_has = "t-test", note = "no true difference: p > 0.05 and a negligible or small effect")),
  list(id = "T2 strong effect, 3 groups", y = c(rnorm(20, 30, 5), rnorm(20, 40, 5), rnorm(20, 50, 5)), g = rep(c("L", "M", "H"), each = 20), expect = list(sig = TRUE, test_has = "One-way ANOVA", note = "means 10 apart with SD 5: ANOVA + Tukey, large eta-squared")),
  list(id = "T3 variance violation", y = c(rnorm(20, 40, 3), rnorm(20, 40, 3), rnorm(20, 46, 14)), g = rep(c("A", "B", "C"), each = 20), expect = list(sig = NA, test_has = "Welch ANOVA", note = "SDs 3, 3, 14: the pipeline must not use the classical ANOVA")),
  list(id = "T4 skewed, small samples", y = c(rexp(10, 1), rexp(10, 0.5)), g = rep(c("A", "B"), each = 10), expect = list(sig = NA, test_has = "Wilcoxon", note = "n = 10 per group and strongly skewed: a rank test must be chosen")),
  list(id = "T5 missing values", y = c(rnorm(30, 10, 2), rnorm(30, 12, 2)), g = rep(c("A", "B"), each = 30), expect = list(sig = NA, test_has = "t-test", note = "7 values set to NA: the pipeline must report n_removed = 7")),
  list(id = "T6 empty third level", y = c(rnorm(25, 5, 1), rnorm(25, 7, 1)), g = factor(rep(c("A", "B"), each = 25), levels = c("A", "B", "C")), expect = list(sig = TRUE, test_has = "t-test", note = "unused factor level must be dropped: two groups, so a t-test, not ANOVA")))
cases[[5]]$y[sample(60, 7)] <- NA
rows <- lapply(cases, function(cs) { r <- compare_groups(cs$y, cs$g); sig_ok <- is.na(cs$expect$sig) || (r$p_value < 0.05) == cs$expect$sig; test_ok <- grepl(cs$expect$test_has, r$test, fixed = TRUE)
  extra <- if (cs$id == "T5 missing values") r$n_removed == 7 else TRUE
  data.frame(case = cs$id, expected = cs$expect$note, observed_test = r$test, p = signif(r$p_value, 3), effect = sprintf("%s %.2f (%s)", r$effect_name, r$effect, r$effect_size_label), n_removed = r$n_removed, result = ifelse(sig_ok && test_ok && extra, "PASS", "FAIL")) })
res <- do.call(rbind, rows); print(res, right = FALSE, row.names = FALSE)
cat("\nBoundary and invalid inputs (the pipeline must stop with a clear message):\n")
bad <- list("one group only" = list(rnorm(10), rep("A", 10)), "a group with a single observation" = list(c(rnorm(10), 5), c(rep("A", 10), "B")), "a constant group" = list(c(rep(3, 10), rnorm(10)), rep(c("A", "B"), each = 10)), "text instead of numbers" = list(letters[1:10], rep(c("A", "B"), 5)))
bt <- do.call(rbind, lapply(names(bad), function(nm) { m <- tryCatch({ compare_groups(bad[[nm]][[1]], bad[[nm]][[2]]); "NO ERROR" }, error = function(e) conditionMessage(e)); data.frame(input = nm, message = m, result = ifelse(m == "NO ERROR", "FAIL", "PASS")) })); print(bt, right = FALSE, row.names = FALSE)
cat(sprintf("\nAll %d case tests and %d invalid-input tests passed: %s\n", nrow(res), nrow(bt), all(c(res$result, bt$result) == "PASS")))

cat("\n=== Calibration by simulation (does the whole pipeline control errors?) ===\n")
set.seed(5002); R <- 2000
fp <- replicate(R, { y <- rnorm(45); g <- rep(c("A", "B", "C"), each = 15); compare_groups(y, g)$p_value < 0.05 })
cat(sprintf("Type I error: 3 equal groups, n = 15, %d replications: false-positive rate = %.3f (target 0.05)\n", R, mean(fp)))
pw <- replicate(R, { y <- c(rnorm(20), rnorm(20, 0.8)); g <- rep(c("A", "B"), each = 20); compare_groups(y, g)$p_value < 0.05 })
cat(sprintf("Power: two groups, n = 20, true d = 0.8: empirical power = %.3f; theoretical (power.t.test) = %.3f\n", mean(pw), power.t.test(n = 20, delta = 0.8, sd = 1)$power))
fp2 <- replicate(R, { y <- c(rnorm(10, 0, 1), rnorm(10, 0, 4)); g <- rep(c("A", "B"), each = 10); compare_groups(y, g)$p_value < 0.05 })
cat(sprintf("Type I error with very unequal variances (SD 1 vs 4, n = 10): pipeline (auto-selects Welch) = %.3f; classical Student t-test = %.3f\n", mean(fp2), mean(replicate(R, { y <- c(rnorm(10, 0, 1), rnorm(10, 0, 4)); t.test(y ~ rep(c("A", "B"), each = 10), var.equal = TRUE)$p.value < 0.05 }))))

cat("\n=== B5.3 Deliberate analytical error: reading uncorrected pairwise tests after a non-significant ANOVA ===\n")
found <- NULL
for (s in 1:300) { set.seed(s); y <- rnorm(80, 100, 10); g <- factor(rep(c("A", "B", "C", "D"), each = 20)); pa <- summary(aov(y ~ g))[[1]][["Pr(>F)"]][1]; up <- pairwise.t.test(y, g, p.adjust.method = "none")$p.value
  if (pa > 0.10 && min(up, na.rm = TRUE) < 0.02) { found <- s; break } }
set.seed(found); y <- rnorm(80, 100, 10); g <- factor(rep(c("A", "B", "C", "D"), each = 20))
cat(sprintf("Seed %d: four groups all drawn from the SAME population (mean 100, SD 10), so no true difference exists.\n", found))
fa <- summary(aov(y ~ g))[[1]]; cat(sprintf("Overall ANOVA: F = %.2f, p = %.3f (correctly non-significant)\n", fa[["F value"]][1], fa[["Pr(>F)"]][1]))
up <- pairwise.t.test(y, g, p.adjust.method = "none")$p.value; cat("THE ERROR - the analyst scans six uncorrected pairwise p-values and reports the smallest:\n"); print(round(up, 4)); mi <- which(up == min(up, na.rm = TRUE), arr.ind = TRUE)
cat(sprintf("  'Group %s differs from group %s' (uncorrected p = %.4f): a FALSE discovery, since all groups are identical in truth.\n", colnames(up)[mi[2]], rownames(up)[mi[1]], min(up, na.rm = TRUE)))
cat("THE CORRECTION - adjust for six comparisons (Tukey HSD and Holm):\n"); print(round(TukeyHSD(aov(y ~ g))$g[, c("diff", "p adj")], 4)); print(round(pairwise.t.test(y, g, p.adjust.method = "holm")$p.value, 4))
r <- compare_groups(y, g); cat("The pipeline reports instead:", r$decision, "\n")
cat("How the interpretation changes: uncorrected analysis claims a group difference (and a fertiliser/drug 'winner'); the corrected analysis finds none, which is the truth. The error inflates the chance of a false claim from 5% to about 20% when 4 groups are compared (see Task A5 simulation).\n")

cat("\n=== B5.4 Applying the pipeline to the earlier investigations (cross-validation against Tasks B3 and B4) ===\n")
set.seed(4001); n <- 25; mu <- c(Compost = 36, NPK = 44, Bio = 47.5)
fert <- data.frame(yield = c(rnorm(n, mu[1], 6), rnorm(n, mu[2], 6), rnorm(n, mu[3], 6)), fertiliser = factor(rep(names(mu), each = n), levels = names(mu)))
bos <- read.csv("data/boston_clean.csv", stringsAsFactors = FALSE); bos$river <- factor(bos$river, levels = c("Away from river", "Borders river")); bos$access <- factor(bos$access, levels = c("Low (1-4)", "Medium (5-8)", "High (24)"))
r1 <- compare_groups(fert$yield, fert$fertiliser); r2 <- compare_groups(bos$medv, bos$river); r3 <- compare_groups(bos$medv, bos$access)
final <- data.frame(question = c("Fertiliser yield by type (B4)", "Boston home value by river (B3-T)", "Boston home value by highway access (B3-A)"), test_chosen = c(r1$test, r2$test, r3$test),
  statistic = round(c(r1$statistic, r2$statistic, r3$statistic), 3), p_value = signif(c(r1$p_value, r2$p_value, r3$p_value), 3), effect = c(sprintf("eta2 %.3f", r1$effect), sprintf("d %.2f", r2$effect), sprintf("eta2 %.3f", r3$effect)),
  earlier_result = c("ANOVA F = 18.126, p = 4.2e-07", "Welch p = 0.0036 (d = 0.70)", "ANOVA F = 50.319, eta2 = 0.167"))
print(final, right = FALSE, row.names = FALSE)
cat("\nPipeline post-hoc for the fertiliser data:\n"); print(r1$posthoc, row.names = FALSE)
cat("\nPlain-language reports produced by the pipeline:\n"); for (s in c(interpret_result(r1, "Mean yield"), interpret_result(r2, "Mean home value (river)"), interpret_result(r3, "Mean home value (access)"))) cat(" -", s, "\n")
png("fig/fig_b5_calibration.png", width = 1400, height = 650, res = 150); par(mfrow = c(1, 2), mar = c(4.5, 4.5, 3, 1))
barplot(c(mean(fp), 0.05), names.arg = c("pipeline", "target"), col = c("#9ecae1", "#d9d9d9"), ylim = c(0, 0.10), ylab = "False-positive rate", main = "Type I error (equal groups)")
barplot(c(mean(pw), power.t.test(n = 20, delta = 0.8, sd = 1)$power), names.arg = c("pipeline", "theory"), col = c("#a1d99b", "#d9d9d9"), ylim = c(0, 1), ylab = "Power", main = "Power (d = 0.8, n = 20)"); dev.off()

