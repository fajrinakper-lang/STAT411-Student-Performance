# =============================================================================
# 05_features_dimred.R
#  - feature creation / transformation + EDA of new features
#  - feature selection: filter, wrapper (stepwise AIC), embedded (lasso) - TRAIN ONLY
#  - dimension reduction: PCA, t-SNE and UMAP with hyper-parameter grids
# =============================================================================
source("R/00_setup.R")
S <- readRDS(file.path(OUT, "imputed_split.rds")); d <- S$dat; tr <- S$train_idx

# ---- Feature engineering (row-wise deterministic transforms: no leakage) -----
d <- d %>% mutate(
  log_abs    = log1p(absences),                       # removes extreme right skew
  zero_abs   = as.integer(absences == 0),             # all 38 dropouts (G3 = 0) have 0 absences -> U-shape
  parent_edu = pmax(Medu, Fedu),                      # highest parental education (Medu-Fedu rho = .62)
  alc        = (5 * Dalc + 2 * Walc) / 7,             # weekly alcohol index (Dalc-Walc rho = .63)
  failures_c = pmin(failures, 2),                     # 0,1,2+ (3 has only 16 cases)
  any_fail   = factor(ifelse(failures > 0, "yes", "no")))
raw_vars <- c("sex", "address", "Mjob", "schoolsup", "higher", "age", "Medu", "Fedu", "traveltime",
              "studytime", "failures", "famrel", "freetime", "goout", "Dalc", "Walc", "health", "absences")
fe_vars  <- c("sex", "address", "Mjob", "schoolsup", "higher", "age", "parent_edu", "traveltime",
              "studytime", "failures_c", "famrel", "freetime", "goout", "alc", "health", "log_abs", "zero_abs")

# EDA of engineered features
cat("skew absences:", psych::skew(d$absences), " skew log_abs:", psych::skew(d$log_abs), "\n")
fe_tests <- lapply(c("log_abs", "parent_edu", "alc", "failures_c"), function(v) {
  w <- wilcox.test(as.formula(paste(v, "~ pass")), data = d, exact = FALSE)
  data.frame(feature = v, median_fail = median(d[[v]][d$pass == "fail"]),
             median_pass = median(d[[v]][d$pass == "pass"]), MW_p = signif(w$p.value, 3),
             skew = round(psych::skew(d[[v]]), 2))
}) %>% bind_rows()
anyf <- table(d$any_fail, d$pass); anyf_or <- vcd::oddsratio(anyf, log = FALSE)
za <- table(d$zero_abs, d$pass)
fe_tests <- bind_rows(fe_tests,
  data.frame(feature = "any_fail", median_fail = NA, median_pass = NA, MW_p = signif(chisq.test(anyf)$p.value, 3),
             skew = NA, fail_rate_if_1 = round(mean(d$pass[d$any_fail == "yes"] == "fail"), 3),
             fail_rate_if_0 = round(mean(d$pass[d$any_fail == "no"] == "fail"), 3)),
  data.frame(feature = "zero_abs", median_fail = NA, median_pass = NA, MW_p = signif(chisq.test(za)$p.value, 3),
             skew = NA, fail_rate_if_1 = round(mean(d$pass[d$zero_abs == 1] == "fail"), 3),
             fail_rate_if_0 = round(mean(d$pass[d$zero_abs == 0] == "fail"), 3)))
abs_bins <- with(d, tapply(pass == "fail", cut(absences, c(-1, 0, 2, 5, 10, 100)), mean)); print(round(abs_bins, 3))
saveRDS(abs_bins, file.path(OUT, "abs_bins.rds"))
print(fe_tests); write.csv(fe_tests, file.path(OUT, "table_fe_eda.csv"), row.names = FALSE)
f1 <- ggplot(d, aes(cut(absences, c(-1, 0, 2, 5, 10, 100), labels = c("0", "1-2", "3-5", "6-10", ">10")), fill = pass)) +
  geom_bar(position = "fill") + scale_fill_manual(values = COLS) +
  labs(title = "(a) Absences", x = "absences", y = "Proportion", fill = NULL)
f2 <- ggplot(d, aes(pass, alc, fill = pass)) + geom_violin(alpha = .4) + geom_boxplot(width = .15, outlier.size = .4) +
  scale_fill_manual(values = COLS) + labs(title = "(b) Alcohol index", x = NULL, y = NULL) + theme(legend.position = "none")
f3 <- ggplot(d, aes(factor(parent_edu), fill = pass)) + geom_bar(position = "fill") + scale_fill_manual(values = COLS) +
  labs(title = "(c) Parental edu.", x = "parent_edu", y = "Proportion", fill = NULL)
f4 <- ggplot(d, aes(factor(failures_c, labels = c("0", "1", "2+")), fill = pass)) + geom_bar(position = "fill") +
  scale_fill_manual(values = COLS) + labs(title = "(d) Failures", x = "failures_c", y = NULL, fill = NULL)
save_fig((f1 | f2) / (f3 | f4) + plot_layout(guides = "collect"), "fig7_fe_eda", w = 3.5, h = 3.2)

train <- d[tr, ]; test <- d[-tr, ]

# ---- Feature selection (training data only) -----------------------------------
# Filter: univariate association with the outcome
filt <- lapply(fe_vars, function(v) {
  x <- train[[v]]
  p <- if (is.factor(x)) suppressWarnings(chisq.test(table(x, train$pass))$p.value)
       else wilcox.test(x ~ train$pass, exact = FALSE)$p.value
  data.frame(feature = v, filter_p = p)
}) %>% bind_rows()
# Wrapper: bidirectional stepwise selection by AIC
f_full <- as.formula(paste("pass == 'fail' ~", paste(fe_vars, collapse = " + ")))
m_full <- glm(f_full, data = train, family = binomial)
m_step <- MASS::stepAIC(m_full, direction = "both", trace = 0)
step_vars <- attr(terms(m_step), "term.labels")
# Embedded: lasso (lambda.1se, 10-fold CV)
Xtr <- model.matrix(f_full, train)[, -1]; ytr <- as.integer(train$pass == "fail")
set.seed(SEED); cvl <- cv.glmnet(Xtr, ytr, family = "binomial", alpha = 1, nfolds = 10)
lasso_coef <- coef(cvl, s = "lambda.1se"); lasso_nz <- rownames(lasso_coef)[as.vector(lasso_coef != 0)][-1]
lasso_vars <- unique(sapply(fe_vars, function(v) if (any(startsWith(lasso_nz, v))) v else NA)); lasso_vars <- na.omit(lasso_vars)
sel_tab <- filt %>% mutate(filter_p = signif(filter_p, 3), filter_keep = filter_p < .05,
                           stepAIC = feature %in% step_vars, lasso_1se = feature %in% lasso_vars)
print(sel_tab); cat("stepAIC:", step_vars, "\nlasso:", lasso_vars, "\n")
write.csv(sel_tab, file.path(OUT, "table_feature_selection.csv"), row.names = FALSE)

# ---- Dimension reduction -------------------------------------------------------
mm <- function(df) model.matrix(~ . - 1, df[, fe_vars] %>% mutate(across(where(is.factor), ~ .x)))
Mtr <- model.matrix(as.formula(paste("~", paste(fe_vars, collapse = "+"))), train)[, -1]
Mte <- model.matrix(as.formula(paste("~", paste(fe_vars, collapse = "+"))), test)[, -1]
pca <- prcomp(Mtr, center = TRUE, scale. = TRUE)          # fitted on TRAIN only
ve <- pca$sdev^2 / sum(pca$sdev^2)
cat("Cumulative variance:", round(cumsum(ve)[1:12], 3), "\n")
k80 <- which(cumsum(ve) >= .80)[1]; kaiser <- sum(pca$sdev^2 > 1)
cat("PCs for 80%:", k80, " Kaiser (eigen>1):", kaiser, "\n")
load_top <- apply(pca$rotation[, 1:3], 2, function(l) paste(names(sort(abs(l), decreasing = TRUE))[1:4], collapse = ", "))
print(load_top)
saveRDS(list(ve = ve, k80 = k80, kaiser = kaiser, load_top = load_top), file.path(OUT, "pca_summary.rds"))

# Visual embeddings on all rows (unsupervised: labels used only for colouring)
Mall <- scale(rbind(Mtr, Mte)); lab <- c(as.character(train$pass), as.character(test$pass))
Mall_u <- unique(Mall); keep <- !duplicated(Mall); lab_u <- lab[keep]
purity <- function(E, y, k = 15) {            # share of k nearest neighbours with the same label
  D <- as.matrix(dist(E)); mean(sapply(seq_len(nrow(E)), function(i) mean(y[order(D[i, ])[2:(k + 1)]] == y[i])))
}
emb <- list(); scores <- data.frame()
pc2 <- predict(pca, rbind(Mtr, Mte))[keep, 1:2]
emb[["PCA (PC1-PC2)"]] <- pc2
# t-SNE / UMAP use random starts that change between package versions:
# the coordinates used in the report are stored in data/frozen/embeddings.csv
FZE <- "data/frozen/embeddings.csv"
if (file.exists(FZE)) {
  ec <- read.csv(FZE, stringsAsFactors = FALSE)
  for (nm in unique(ec$embedding)) if (nm != "PCA (PC1-PC2)") emb[[nm]] <- as.matrix(ec[ec$embedding == nm, c("D1", "D2")])
} else {
  for (pp in c(5, 15, 30, 50)) {
    set.seed(SEED); ts <- Rtsne(Mall_u, perplexity = pp, max_iter = 1500, check_duplicates = FALSE, pca = TRUE)
    emb[[sprintf("t-SNE perplexity=%d", pp)]] <- ts$Y
  }
  for (nn in c(5, 15, 50)) for (md in c(0.01, 0.5)) {
    if (nn == 50 && md == 0.01) next
    set.seed(SEED); emb[[sprintf("UMAP k=%d, min_dist=%.2f", nn, md)]] <- uwot::umap(Mall_u, n_neighbors = nn, min_dist = md)
  }
  ec <- bind_rows(lapply(names(emb), function(nm) data.frame(embedding = nm, D1 = emb[[nm]][, 1], D2 = emb[[nm]][, 2])))
  write.csv(ec, FZE, row.names = FALSE)
}
base_purity <- mean(lab_u == "pass")^2 + mean(lab_u == "fail")^2
for (nm in names(emb)) scores <- rbind(scores, data.frame(embedding = nm, knn_purity = round(purity(emb[[nm]], lab_u), 3)))
scores <- rbind(scores, data.frame(embedding = "random baseline", knn_purity = round(base_purity, 3)))
print(scores); write.csv(scores, file.path(OUT, "table_dr_purity.csv"), row.names = FALSE)
plots <- lapply(names(emb), function(nm) {
  E <- as.data.frame(emb[[nm]]); names(E) <- c("D1", "D2"); E$pass <- lab_u
  ggplot(E, aes(D1, D2, colour = pass)) + geom_point(size = .35, alpha = .7) + scale_colour_manual(values = COLS) +
    labs(title = sprintf("%s\npurity=%.3f", nm, scores$knn_purity[scores$embedding == nm]), x = NULL, y = NULL, colour = NULL) +
    theme(axis.text = element_blank(), axis.ticks = element_blank(), plot.title = element_text(size = 5.5))
})
save_fig(wrap_plots(c(plots, list(guide_area())), ncol = 3) + plot_layout(guides = "collect") & theme(legend.position = "right"), "fig8_dimred", w = 3.5, h = 4.1)
scree <- ggplot(data.frame(PC = 1:length(ve), v = ve, cv = cumsum(ve)), aes(PC)) + geom_col(aes(y = v), fill = "grey60") +
  geom_line(aes(y = cv / 4)) + geom_point(aes(y = cv / 4), size = .6) +
  geom_hline(yintercept = .8 / 4, linetype = 2, colour = "red") +
  scale_y_continuous(sec.axis = sec_axis(~ . * 4, name = "Cumulative")) + labs(y = "Proportion of variance", title = "PCA scree plot (train)")
save_fig(scree, "figB_scree", w = 3.5, h = 2.3)

saveRDS(list(d = d, train = train, test = test, raw_vars = raw_vars, fe_vars = fe_vars,
             step_vars = step_vars, lasso_vars = lasso_vars, k80 = k80), file.path(OUT, "model_data.rds"))
