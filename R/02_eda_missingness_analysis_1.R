# =============================================================================
# 02_eda_missingness_analysis.R  (EDA is performed BEFORE imputation)
# =============================================================================
source("R/00_setup.R")
d <- readRDS(file.path(OUT, "data_with_missing.rds"))
qual <- c("sex", "address", "Mjob", "schoolsup", "higher")
num  <- c("age", "Medu", "Fedu", "traveltime", "studytime", "failures", "famrel",
          "freetime", "goout", "Dalc", "Walc", "health", "absences", "G1", "G2", "G3")

# ---- 1. Univariate descriptive statistics -----------------------------------
desc <- psych::describe(d[, num]) %>% as.data.frame() %>%
  mutate(variable = rownames(.), missing = sapply(d[, num], function(x) sum(is.na(x)))) %>%
  transmute(variable, n, missing, mean = round(mean, 2), sd = round(sd, 2), median,
            min, max, skew = round(skew, 2), kurtosis = round(kurtosis, 2))
write.csv(desc, file.path(OUT, "table_descriptives.csv"), row.names = FALSE)
freq <- lapply(c(qual, "pass"), function(v) {
  t <- table(d[[v]], useNA = "ifany")
  data.frame(variable = v, level = names(t), n = as.integer(t), pct = round(100 * prop.table(t), 1))
}) %>% bind_rows()
write.csv(freq, file.path(OUT, "table_frequencies.csv"), row.names = FALSE)
# normality of key continuous variables
norm_tab <- sapply(d[, c("G1", "G2", "G3", "absences", "age")], function(x)
  c(shapiro_p = shapiro.test(na.omit(x))$p.value, ad_p = nortest::ad.test(na.omit(x))$p.value))
write.csv(t(norm_tab), file.path(OUT, "normality_univariate.csv"))

# Figure 1: distributions
p1 <- ggplot(d, aes(G3)) + geom_histogram(binwidth = 1, fill = "grey60", colour = "white") +
  geom_vline(xintercept = 9.5, linetype = 2, colour = COLS["fail"]) +
  labs(title = "(a) Final grade G3", x = "G3 (0-20)", y = "Count")
p2 <- ggplot(d, aes(absences)) + geom_histogram(bins = 30, fill = "grey60", colour = "white") +
  labs(title = sprintf("(b) Absences (skew = %.1f)", desc$skew[desc$variable == "absences"]), x = "Absences", y = "Count")
p3 <- ggplot(d, aes(factor(failures), G3)) + geom_boxplot(outlier.shape = NA, fill = "grey90") +
  geom_jitter(aes(colour = pass), width = .2, size = .5, alpha = .6) + scale_colour_manual(values = COLS) +
  labs(title = "(c) G3 by past failures", x = "Past class failures", y = "G3", colour = NULL)
p4 <- ggplot(d, aes(higher, G3)) + geom_boxplot(outlier.shape = NA, fill = "grey90") +
  geom_jitter(aes(colour = pass), width = .2, size = .5, alpha = .6) + scale_colour_manual(values = COLS) +
  labs(title = "(d) G3 by higher", x = "higher", y = "G3", colour = NULL)
save_fig((p1 | p2) / (p3 | p4) + plot_layout(guides = "collect") & theme(legend.position = "bottom"),
         "fig1_univariate", w = 3.5, h = 3.7)
desc$skew[desc$variable == "absences"]

# ---- 2. Bivariate / multivariate: continuous ---------------------------------
C <- cor(d[, num], use = "pairwise.complete.obs", method = "spearman")
write.csv(round(C, 3), file.path(OUT, "spearman_matrix.csv"))
png(file.path(FIG, "fig2_correlation.png"), width = 3.5, height = 3.5, units = "in", res = 300, family = "serif")
corrplot(C, method = "color", type = "lower", tl.cex = .6, tl.col = "black", cl.cex = .55,
         addCoef.col = "black", number.cex = .38, diag = TRUE)
dev.off()
sc1 <- ggplot(d, aes(G1, G3, colour = pass)) + geom_jitter(size = .6, alpha = .6, width = .2, height = .2) +
  scale_colour_manual(values = COLS) + labs(title = "(a) G1 vs G3")
sc2 <- ggplot(d, aes(log1p(absences), G3, colour = pass)) + geom_jitter(size = .6, alpha = .6, height = .2) +
  geom_smooth(aes(group = 1), method = "loess", se = FALSE, colour = "black", linewidth = .5) +
  scale_colour_manual(values = COLS) + labs(title = "(b) log(1+absences) vs G3", x = "log(1+absences)")
save_fig(sc1 + sc2 + plot_layout(guides = "collect"), "fig_scatter", w = 7, h = 2.6)
cor_tests <- lapply(setdiff(num, "G3"), function(v) {
  ct <- cor.test(d[[v]], d$G3, method = "spearman", exact = FALSE)
  data.frame(variable = v, rho = round(ct$estimate, 3), p.value = signif(ct$p.value, 3))
}) %>% bind_rows() %>% arrange(desc(abs(rho)))
write.csv(cor_tests, file.path(OUT, "spearman_with_G3.csv"), row.names = FALSE)

# Interactive plot for the GitHub page (plotly)
if (requireNamespace("plotly", quietly = TRUE)) {
  ip <- plotly::plot_ly(d, x = ~G1, y = ~G3, color = ~pass, colors = unname(COLS),
                        text = ~paste("failures:", failures, "<br>absences:", absences, "<br>higher:", higher),
                        type = "scatter", mode = "markers") %>%
    plotly::layout(title = "Interactive: first-period vs final grade")
  # one self-contained HTML file when pandoc is available (it comes with RStudio), else HTML + helper folder
  sc <- nzchar(Sys.which("pandoc")) || nzchar(Sys.getenv("RSTUDIO_PANDOC"))
  htmlwidgets::saveWidget(ip, file.path(normalizePath(FIG), "interactive_G1_G3.html"), selfcontained = sc)
}

# ---- 3. Categorical associations: chi-square, Cramer's V, odds ratios -------
assoc <- lapply(qual, function(v) {
  tb <- table(d[[v]], d$pass)
  ch <- suppressWarnings(chisq.test(tb))
  exp_min <- min(ch$expected)
  pv <- if (exp_min < 5) fisher.test(tb, simulate.p.value = TRUE, B = 1e4)$p.value else ch$p.value
  cv <- effectsize::cramers_v(tb, adjust = FALSE)$Cramers_v
  or <- if (all(dim(tb) == 2)) { o <- vcd::oddsratio(tb, log = FALSE); ci <- confint(o)
          sprintf("%.2f (%.2f-%.2f)", coef(o), ci[1], ci[2]) } else NA
  data.frame(variable = v, chisq = round(ch$statistic, 2), df = ch$parameter,
             p.value = signif(pv, 3), cramers_v = round(cv, 3), OR_fail_CI = or)
}) %>% bind_rows()
write.csv(assoc, file.path(OUT, "table_categorical_association.csv"), row.names = FALSE)
# Cramer's V among the qualitative predictors (multicollinearity between groups)
cvm <- outer(qual, qual, Vectorize(function(a, b)
  if (a == b) 1 else effectsize::cramers_v(table(d[[a]], d[[b]]), adjust = FALSE)$Cramers_v))
dimnames(cvm) <- list(qual, qual); write.csv(round(cvm, 3), file.path(OUT, "cramers_v_matrix.csv"))
# Stratified analysis (confounding check): schoolsup x pass by sex
tab3 <- xtabs(~ schoolsup + pass + sex, data = d)
cmh <- mantelhaen.test(tab3); woolf <- vcd::woolf_test(tab3)
or_strata <- apply(tab3, 3, function(t) (t[1, 1] * t[2, 2]) / (t[1, 2] * t[2, 1]))
saveRDS(list(cmh = cmh, woolf = woolf, or_strata = or_strata), file.path(OUT, "cmh.rds"))
print(cmh); print(woolf); print(or_strata)
# Mosaic plots
gg_mosaic <- function(dat, x, title) {
  tb <- table(dat[[x]], dat$pass); res <- suppressWarnings(chisq.test(tb))$residuals
  df <- as.data.frame(tb); names(df) <- c("x", "y", "n")
  w <- prop.table(rowSums(tb)); df$xmax <- cumsum(w)[df$x]; df$xmin <- df$xmax - w[df$x]
  df <- df %>% group_by(x) %>% mutate(ymax = cumsum(n) / sum(n), ymin = ymax - n / sum(n)) %>% ungroup()
  df$res <- as.vector(res[cbind(as.character(df$x), as.character(df$y))])
  ggplot(df) + geom_rect(aes(xmin = xmin, xmax = xmax, ymin = ymin, ymax = ymax, fill = res), colour = "white") +
    geom_text(aes((xmin + xmax) / 2, (ymin + ymax) / 2, label = n), size = 2.4) +
    scale_fill_gradient2(low = "#2471A3", mid = "grey92", high = "#C0392B", limits = c(-3, 3), name = "Pearson residual") +
    scale_x_continuous(breaks = (cumsum(w) - w / 2), labels = names(w), expand = c(0, 0)) +
    scale_y_continuous(breaks = c(.15, .65), labels = c("fail", "pass"), expand = c(0, 0)) +
    labs(title = title, x = x, y = "Outcome")
}
m1 <- gg_mosaic(d, "higher", "(a) higher x pass (p = 0.004)")
m2 <- gg_mosaic(droplevels(d[!is.na(d$Mjob), ]), "Mjob", "(b) Mjob x pass (p = 0.29)") +
  theme(axis.text.x = element_text(size = 6))
save_fig(m1 / m2 + plot_layout(guides = "collect"), "fig3_mosaic", w = 3.5, h = 3.6)
# ---- 4. Missing-data analysis ------------------------------------------------
mv <- names(sort(colSums(is.na(d[, c(qual, num)])), decreasing = TRUE)); mv <- mv[colSums(is.na(d[, mv])) > 0]
ord <- order(rowSums(is.na(d[, mv])), decreasing = TRUE)
mlong <- as.data.frame(is.na(d[ord, mv])) %>% mutate(student = row_number()) %>%
  pivot_longer(-student, names_to = "variable", values_to = "missing") %>%
  mutate(variable = factor(variable, levels = mv))
pm <- ggplot(mlong, aes(variable, student, fill = missing)) + geom_raster() +
  scale_fill_manual(values = c(`FALSE` = "grey88", `TRUE` = "#C0392B"), labels = c("observed", "missing")) +
  scale_y_reverse(expand = c(0, 0)) +
  labs(x = NULL, y = "Students (sorted by # missing)", fill = NULL,
       title = sprintf("%d patterns; %d complete cases", nrow(mdp0 <- mice::md.pattern(d[, c(qual, num)], plot = FALSE)) - 1,
                       sum(complete.cases(d[, c(qual, num)])))) +
  theme(axis.text.x = element_text(angle = 35, hjust = 1, size = 6.5), legend.position = "right")
save_fig(pm, "fig4_missing_pattern", w = 3.5, h = 2.3)
mdp <- mice::md.pattern(d[, c(qual, num)], plot = FALSE)
cat("Number of missingness patterns:", nrow(mdp) - 1, "  complete cases:", sum(complete.cases(d[, c(qual, num)])), "\n")
# Little's MCAR test on the numeric block
lt <- little_mcar(d[, num]); print(lt)
write.csv(lt, file.path(OUT, "little_mcar.csv"), row.names = FALSE)
# Missingness-indicator tests: is P(R_j = 1) related to fully observed variables?
obs_vars <- c("sex", "address", "schoolsup", "higher", "Medu", "traveltime", "failures", "Dalc", "Walc", "G3")
mvars <- names(which(colSums(is.na(d[, c(qual, num)])) > 0))
ind_tests <- lapply(mvars, function(v) {
  R <- factor(is.na(d[[v]]), levels = c(FALSE, TRUE))
  ps <- sapply(obs_vars, function(o) {
    x <- d[[o]]
    if (is.factor(x)) suppressWarnings(chisq.test(table(R, x))$p.value)
    else wilcox.test(x ~ R, exact = FALSE)$p.value
  })
  dd <- d[, obs_vars]; dd$R <- as.integer(is.na(d[[v]]))
  fit  <- glm(as.formula(paste("R ~", paste(obs_vars, collapse = "+"))), data = dd, family = binomial)
  fit0 <- glm(R ~ 1, data = dd, family = binomial)
  lr <- anova(fit0, fit, test = "LRT")$`Pr(>Chi)`[2]
  sig <- names(ps)[p.adjust(ps, "holm") < .05]
  data.frame(variable = v, pct_missing = round(100 * mean(R == "TRUE"), 1),
             global_LRT_p = signif(lr, 3),
             significant_predictors_holm = ifelse(length(sig) == 0, "none", paste(sig, collapse = ", ")),
             min_raw_p = signif(min(ps), 3))
}) %>% bind_rows() %>%
  mutate(conclusion = ifelse(global_LRT_p < .05 | significant_predictors_holm != "none", "MAR (depends on observed)", "consistent with MCAR"))
print(ind_tests)
write.csv(ind_tests, file.path(OUT, "table_missingness_mechanism.csv"), row.names = FALSE)
saveRDS(list(desc = desc, freq = freq, assoc = assoc, cor_tests = cor_tests, lt = lt,
             ind_tests = ind_tests, n_patterns = nrow(mdp) - 1,
             cc = sum(complete.cases(d[, c(qual, num)]))), file.path(OUT, "eda_results.rds"))
