compare_groups <-
function (y, g, alpha = 0.050000000000000003) 
{
    if (!is.numeric(y)) 
        stop("y must be numeric", call. = FALSE)
    ok <- !is.na(y) & !is.na(g)
    n_removed <- sum(!ok)
    y <- y[ok]
    g <- droplevels(factor(g[ok]))
    k <- nlevels(g)
    if (k < 2) 
        stop("need at least two groups with data", call. = FALSE)
    sizes <- table(g)
    if (any(sizes < 2)) 
        stop("every group needs at least 2 observations", call. = FALSE)
    if (any(tapply(y, g, sd) == 0)) 
        stop("a group has zero variance; the tests are undefined", 
            call. = FALSE)
    sh <- sapply(levels(g), function(l) {
        z <- y[g == l]
        if (length(z) >= 3 && length(z) <= 5000) 
            shapiro.test(z)$p.value
        else NA
    })
    zres <- ave(y, g, FUN = function(v) (v - mean(v))/sd(v))
    if (length(zres) > 5000) 
        zres <- sample(zres, 5000)
    normal_ok <- shapiro.test(zres)$p.value > alpha
    big <- min(sizes) >= 30
    lev <- car::leveneTest(y, g)$`Pr(>F)`[1]
    equal_var <- lev > alpha
    use_param <- normal_ok || big
    if (k == 2) {
        if (use_param && equal_var) {
            tt <- t.test(y ~ g, var.equal = TRUE)
            test <- "Student t-test"
        }
        else if (use_param) {
            tt <- t.test(y ~ g)
            test <- "Welch t-test"
        }
        else {
            tt <- suppressWarnings(wilcox.test(y ~ g))
            test <- "Wilcoxon rank-sum test"
        }
        stat <- unname(tt$statistic)
        p <- tt$p.value
        es <- cohen_d_two(y[g == levels(g)[1]], y[g == levels(g)[2]])
        es_name <- "Cohen's d"
        post <- NULL
    }
    else {
        fit <- aov(y ~ g)
        tab <- summary(fit)[[1]]
        if (use_param && equal_var) {
            test <- "One-way ANOVA + Tukey HSD"
            stat <- tab[["F value"]][1]
            p <- tab[["Pr(>F)"]][1]
            tk <- TukeyHSD(fit)$g
            post <- data.frame(pair = rownames(tk), diff = tk[, 
                "diff"], p_adj = tk[, "p adj"], row.names = NULL)
        }
        else if (use_param) {
            w <- oneway.test(y ~ g)
            test <- "Welch ANOVA + Holm-adjusted Welch pairs"
            stat <- unname(w$statistic)
            p <- w$p.value
            ph <- pairwise.t.test(y, g, pool.sd = FALSE, p.adjust.method = "holm")$p.value
            post <- data.frame(pair = paste(rep(colnames(ph), 
                each = nrow(ph)), rownames(ph), sep = " vs "), 
                p_adj = as.vector(ph))
            post <- post[!is.na(post$p_adj), ]
        }
        else {
            kw <- kruskal.test(y ~ g)
            test <- "Kruskal-Wallis + Holm-adjusted Wilcoxon pairs"
            stat <- unname(kw$statistic)
            p <- kw$p.value
            ph <- suppressWarnings(pairwise.wilcox.test(y, g, 
                p.adjust.method = "holm"))$p.value
            post <- data.frame(pair = paste(rep(colnames(ph), 
                each = nrow(ph)), rownames(ph), sep = " vs "), 
                p_adj = as.vector(ph))
            post <- post[!is.na(post$p_adj), ]
        }
        es <- tab[["Sum Sq"]][1]/sum(tab[["Sum Sq"]])
        es_name <- "eta-squared"
    }
    size_label <- if (es_name == "eta-squared") 
        ifelse(es < 0.01, "negligible", ifelse(es < 0.059999999999999998, 
            "small", ifelse(es < 0.14000000000000001, "medium", 
                "large")))
    else ifelse(abs(es) < 0.20000000000000001, "negligible", 
        ifelse(abs(es) < 0.5, "small", ifelse(abs(es) < 0.80000000000000004, 
            "medium", "large")))
    list(test = test, k = k, n = as.vector(sizes), n_removed = n_removed, 
        shapiro_p = sh, levene_p = lev, statistic = stat, p_value = p, 
        effect = es, effect_name = es_name, effect_size_label = size_label, 
        posthoc = post, decision = sprintf("%s: p = %s, %s = %.3f (%s) -> %s", 
            test, format.pval(p, digits = 3, eps = 0.0001), es_name, 
            es, size_label, ifelse(p < alpha, "statistically significant", 
                "no significant difference")))
}
interpret_result <-
function (res, what, unit = "") 
sprintf("%s: %s (%s). %s", what, ifelse(res$p_value < 0.050000000000000003, 
    "a statistically clear difference between the groups", "no clear difference between the groups"), 
    res$decision, ifelse(res$p_value < 0.050000000000000003 && 
        res$effect_size_label %in% c("negligible", "small"), 
        "The difference is real but small in practical terms.", 
        ifelse(res$p_value < 0.050000000000000003, "The difference is of practical importance.", 
            "The data do not rule out no difference.")))
cohen_d_two <-
function (a, b) 
{
    sp <- sqrt(((length(a) - 1) * var(a) + (length(b) - 1) * 
        var(b))/(length(a) + length(b) - 2))
    (mean(a) - mean(b))/sp
}
