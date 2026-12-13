# =============================================================================
# 04_confirmatory_analysis.R : hypothesis tests for questions raised in EDA.
# Parametric tests are used ONLY when their assumptions are shown to hold.
# =============================================================================
source("R/00_setup.R")
S <- readRDS(file.path(OUT, "imputed_split.rds")); d <- S$dat

two_group <- function(y, g, data, label) {
  f <- as.formula(paste(y, "~", g))
  sw <- data %>% group_by(.data[[g]]) %>% summarise(p = shapiro.test(.data[[y]])$p.value, .groups = "drop")
  lev <- car::leveneTest(f, data = data, center = median)$`Pr(>F)`[1]
  med <- tapply(data[[y]], data[[g]], median); mn <- tapply(data[[y]], data[[g]], mean)
  if (all(sw$p > .05)) {
    tt <- t.test(f, data = data, var.equal = lev > .05)
    test <- ifelse(lev > .05, "Student t", "Welch t"); p <- tt$p.value
    es <- sprintf("d = %.2f", effectsize::cohens_d(f, data = data)$Cohens_d)
  } else {
    wt <- wilcox.test(f, data = data, exact = FALSE); test <- "Mann-Whitney U"; p <- wt$p.value
    es <- sprintf("r = %.2f", abs(qnorm(p / 2)) / sqrt(nrow(data)))  # r = Z / sqrt(N)
  }
  data.frame(Question = label, Shapiro_min_p = signif(min(sw$p), 3), Levene_p = signif(lev, 3),
             Test = test, p.value = signif(p, 3), Effect = es,
             Groups = paste(sprintf("%s: med %.1f / mean %.2f", names(med), med, mn), collapse = "; "))
}
k_group <- function(y, g, data, label) {
  f <- as.formula(paste(y, "~", g)); fit <- aov(f, data = data)
  sw <- shapiro.test(residuals(fit))$p.value
  lev <- car::leveneTest(f, data = data, center = median)$`Pr(>F)`[1]
  med <- tapply(data[[y]], data[[g]], median)
  if (sw > .05 && lev > .05) {
    test <- "One-way ANOVA"; p <- summary(fit)[[1]]$`Pr(>F)`[1]
    es <- sprintf("eta2 = %.3f", effectsize::eta_squared(fit)$Eta2); post <- ""
  } else {
    kw <- kruskal.test(f, data = data); test <- "Kruskal-Wallis"; p <- kw$p.value
    es <- sprintf("eps2 = %.3f", rstatix::kruskal_effsize(data, f)$effsize)
    dn <- rstatix::dunn_test(data, f, p.adjust.method = "holm") %>% filter(p.adj < .05)
    post <- paste(paste(dn$group1, dn$group2, sep = "-"), collapse = ", ")
  }
  data.frame(Question = label, Shapiro_min_p = signif(sw, 3), Levene_p = signif(lev, 3), Test = test,
             p.value = signif(p, 3), Effect = es,
             Groups = paste0(paste(sprintf("%s: med %.1f", names(med), med), collapse = "; "),
                             ifelse(post == "", "", paste0(" | Dunn-Holm sig.: ", post))))
}

d$failures_f <- factor(pmin(d$failures, 2), labels = c("0", "1", "2+"))
d$goout_f <- factor(d$goout)
res <- bind_rows(
  # Q1: paired - do grades change from period 1 to period 2 (same students)?
  {
    dif <- d$G2 - d$G1; sw <- shapiro.test(dif)$p.value
    if (sw > .05) { tt <- t.test(d$G2, d$G1, paired = TRUE); tst <- "Paired t"; p <- tt$p.value }
    else { wt <- wilcox.test(d$G2, d$G1, paired = TRUE, exact = FALSE); tst <- "Wilcoxon signed-rank"; p <- wt$p.value }
    data.frame(Question = "Q1 G1 vs G2 (paired)", Shapiro_min_p = signif(sw, 3), Levene_p = NA, Test = tst,
               p.value = signif(p, 3), Effect = sprintf("median diff = %.1f", median(dif)),
               Groups = sprintf("mean G1 %.2f, mean G2 %.2f", mean(d$G1), mean(d$G2)))
  },
  two_group("G1", "sex", d, "Q2 G1 by sex"),
  two_group("G3", "sex", d, "Q3 G3 by sex"),
  two_group("G3", "higher", d, "Q4 G3 by higher"),
  k_group("G3", "failures_f", d, "Q5 G3 by failures"),
  k_group("G3", "Mjob", d, "Q6 G3 by Mjob"),
  k_group("G3", "goout_f", d, "Q7 G3 by goout"),
  two_group("G3", "schoolsup", d, "Q8 G3 by schoolsup"))
print(res, right = FALSE)
write.csv(res, file.path(OUT, "table_cda.csv"), row.names = FALSE)

# Assumption-check figure
fit5 <- aov(G3 ~ failures_f, data = d)
q1 <- ggplot(data.frame(r = residuals(fit5)), aes(sample = r)) + stat_qq(size = .5) + stat_qq_line(colour = "red") +
  labs(title = "(a) ANOVA resid.", x = "Theoretical", y = "Sample")
q2 <- ggplot(data.frame(r = d$G2 - d$G1), aes(sample = r)) + stat_qq(size = .5) + stat_qq_line(colour = "red") +
  labs(title = "(b) G2 - G1", x = "Theoretical", y = "Sample")
q3 <- ggplot(d, aes(sex, G1)) + geom_boxplot(outlier.shape = NA, fill = "grey90") +
  geom_jitter(width = .2, size = .4, alpha = .5) +
  labs(title = "(c) G1 by sex")
save_fig(q1 + q2 + q3, "fig6_cda_assumptions", w = 3.5, h = 1.9)
