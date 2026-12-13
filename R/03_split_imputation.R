# =============================================================================
# 03_split_imputation.R
#  - stratified train/test split FIRST (seed 411) to prevent leakage
#  - MICE (pmm / polyreg) fitted on training rows only (mice `ignore` argument)
#  - k-NN imputation (VIM) as comparison
#  - check that distributions are unchanged after imputation
# =============================================================================
source("R/00_setup.R")
d <- readRDS(file.path(OUT, "data_with_missing.rds"))
full <- readRDS(file.path(OUT, "full_complete.rds"))

# FROZEN = TRUE reads the exact split and imputations used in the report (data/frozen/).
# MICE / k-NN draws differ between package versions, so this guarantees identical results.
# Set FROZEN <- FALSE to recompute everything from scratch.
FROZEN <- TRUE
FZ <- "data/frozen"
use_frozen <- FROZEN && file.exists(file.path(FZ, "imputed_m1.csv"))
set.seed(SEED)
train_idx <- caret::createDataPartition(d$pass, p = 0.75, list = FALSE)[, 1]
if (use_frozen) train_idx <- read.csv(file.path(FZ, "train_idx.csv"))$train_idx
is_test <- !(seq_len(nrow(d)) %in% train_idx)
cat("Train:", sum(!is_test), " Test:", sum(is_test), "\n")
print(prop.table(table(d$pass[!is_test]))); print(prop.table(table(d$pass[is_test])))

# Variables used by the imputation model: predictors only (no G1/G2/G3/pass ->
# the outcome is not available at prediction time and must not leak into X)
pred_vars <- c("sex", "address", "Mjob", "schoolsup", "higher", "age", "Medu", "Fedu",
               "traveltime", "studytime", "failures", "famrel", "freetime", "goout",
               "Dalc", "Walc", "health", "absences")
X <- d[, pred_vars]
# absences is extremely right-skewed (skew 3.8, max 75): impute on the log1p scale so that
# the pmm regression model is not driven by a few extreme values, then back-transform
Xm <- X; Xm$absences <- log1p(Xm$absences)
meth <- mice::make.method(Xm)
meth[c("age", "Fedu", "studytime", "famrel", "freetime", "goout", "health", "absences")] <- "pmm"
meth["Mjob"] <- "polyreg"
print(meth)
if (!use_frozen) {
  imp <- mice::mice(Xm, m = 5, maxit = 20, method = meth, seed = SEED, ignore = is_test, printFlag = FALSE)
  png(file.path(FIG, "figA_mice_convergence.png"), width = 7, height = 5, units = "in", res = 200)
  print(plot(imp, c("absences", "studytime", "Fedu", "health")))
  dev.off()
  completed <- lapply(1:5, function(m) { x <- mice::complete(imp, m); x$absences <- round(expm1(x$absences)); x })
  knn_done <- VIM::kNN(X, k = 5, imp_var = FALSE)
  # save the draws so that the results can be reproduced exactly
  write.csv(data.frame(train_idx = train_idx), file.path(FZ, "train_idx.csv"), row.names = FALSE)
  for (m in 1:5) write.csv(completed[[m]], file.path(FZ, paste0("imputed_m", m, ".csv")), row.names = FALSE)
  write.csv(knn_done, file.path(FZ, "imputed_knn.csv"), row.names = FALSE)
}
read_frozen <- function(f) {
  x <- read.csv(file.path(FZ, f), stringsAsFactors = FALSE)
  for (v in names(X)) if (is.factor(X[[v]])) x[[v]] <- factor(x[[v]], levels = levels(X[[v]]))
  x
}
completed <- lapply(1:5, function(m) read_frozen(paste0("imputed_m", m, ".csv")))
saveRDS(completed, file.path(OUT, "mice_completed_list.rds"))

X_mice <- completed[[1]]
# k-NN imputation (k = 5, Gower distance) for comparison
X_knn <- read_frozen("imputed_knn.csv")

# ---- Distribution check: observed (before) vs completed (after) --------------
num_imp <- c("age", "Fedu", "studytime", "famrel", "freetime", "goout", "health", "absences")
dist_tab <- lapply(num_imp, function(v) {
  obs <- X[[v]][!is.na(X[[v]])]
  imp_m <- X_mice[[v]][is.na(X[[v]])]; imp_k <- X_knn[[v]][is.na(X[[v]])]
  data.frame(variable = v,
             mean_before = mean(obs), mean_mice = mean(X_mice[[v]]), mean_knn = mean(X_knn[[v]]),
             sd_before = sd(obs), sd_mice = sd(X_mice[[v]]), sd_knn = sd(X_knn[[v]]),
             KS_p_mice = suppressWarnings(ks.test(obs, imp_m)$p.value),
             KS_p_knn  = suppressWarnings(ks.test(obs, imp_k)$p.value),
             KS_p_complete_mice = suppressWarnings(ks.test(obs, X_mice[[v]])$p.value),
             KS_p_complete_knn  = suppressWarnings(ks.test(obs, X_knn[[v]])$p.value),
             obs_mean_of_hidden = mean(full[[v]][is.na(X[[v]])]),
             mice_mean_of_imputed = mean(imp_m),
             true_mean = mean(full[[v]]))
}) %>% bind_rows() %>% mutate(across(where(is.numeric), ~ round(.x, 3)))
print(dist_tab)
write.csv(dist_tab, file.path(OUT, "table_imputation_distribution.csv"), row.names = FALSE)
# categorical: Mjob proportions before / after (chi-square goodness of fit of imputed values)
mj_obs <- prop.table(table(X$Mjob)); mj_imp <- table(X_mice$Mjob[is.na(X$Mjob)])
mj_gof <- chisq.test(mj_imp, p = mj_obs, simulate.p.value = TRUE, B = 1e4)
mj_tab <- rbind(before = round(mj_obs, 3), mice = round(prop.table(table(X_mice$Mjob)), 3),
                knn = round(prop.table(table(X_knn$Mjob)), 3))
print(mj_tab); print(mj_gof)
saveRDS(list(mj_tab = mj_tab, mj_gof_p = mj_gof$p.value), file.path(OUT, "mjob_imp.rds"))

# Accuracy against the hidden truth (possible only because missingness was injected)
rmse <- sapply(num_imp, function(v) {
  m <- is.na(X[[v]])
  c(mice = sqrt(mean((X_mice[[v]][m] - full[[v]][m])^2)), knn = sqrt(mean((X_knn[[v]][m] - full[[v]][m])^2)))
})
print(round(rmse, 3)); write.csv(round(t(rmse), 3), file.path(OUT, "imputation_rmse_truth.csv"))

# Figure: densities before vs after
long <- bind_rows(
  lapply(c("absences", "studytime", "Fedu", "health"), function(v) bind_rows(
    data.frame(var = v, value = X[[v]][!is.na(X[[v]])], source = "Observed (before)"),
    data.frame(var = v, value = X_mice[[v]], source = "After MICE-pmm"),
    data.frame(var = v, value = X_knn[[v]], source = "After k-NN"))))
long$var <- factor(long$var, levels = c("absences", "studytime", "Fedu", "health"))
pimp <- ggplot(long %>% mutate(value = ifelse(var == "absences", log1p(value), value)),
               aes(value, colour = source, linetype = source)) +
  geom_density(adjust = 1.4, linewidth = .5) + facet_wrap(~ var, nrow = 2, scales = "free",
  labeller = as_labeller(c(absences = "log(1+absences)", studytime = "studytime", Fedu = "Fedu", health = "health"))) +
  scale_colour_manual(values = c("black", "#C0392B", "#2471A3")) + labs(x = NULL, y = "Density", colour = NULL, linetype = NULL)
save_fig(pimp, "fig5_imputation_density", w = 3.5, h = 3.0)

# ---- Final analysis datasets --------------------------------------------------
outcome <- d[, c("G1", "G2", "G3", "pass")]
dat_imp <- cbind(X_mice, outcome)
saveRDS(list(dat = dat_imp, train_idx = train_idx, is_test = is_test, completed = completed),
        file.path(OUT, "imputed_split.rds"))
write.csv(dat_imp, "data/student_mat_imputed.csv", row.names = FALSE)
