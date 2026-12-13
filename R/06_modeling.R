# =============================================================================
# 06_modeling.R : binary logistic regression models (statistical models only)
#  Base (raw / engineered / stepwise / PCA) vs Regularized (ridge, lasso, EN)
#  vs Balanced (SMOTE, ROSE, cost-sensitive). 10-fold CV x 5 repeats on TRAIN;
#  every data-dependent step (scaling, PCA, selection, resampling) is done
#  inside the CV folds -> no data leakage. Final evaluation on the held-out TEST.
# =============================================================================
source("R/00_setup.R")
M <- readRDS(file.path(OUT, "model_data.rds")); train <- M$train; test <- M$test
fe <- M$fe_vars; raw <- M$raw_vars
cat("Train events (fail):", sum(train$pass == "fail"), "/", nrow(train), "\n")

fml <- function(v) as.formula(paste("pass ~", paste(v, collapse = " + ")))
ctrl <- function(sampling = NULL) {
  set.seed(SEED)
  trainControl(method = "repeatedcv", number = 10, repeats = 5, classProbs = TRUE,
               summaryFunction = twoClassSummary, savePredictions = "final", sampling = sampling,
               index = createMultiFolds(train$pass, k = 10, times = 5),
               preProcOptions = list(thresh = 0.80))
}
# x/y interface with dummy-coded design matrices (needed for SMOTE/ROSE inside folds)
Xdes <- function(f, data) as.data.frame(model.matrix(f, data)[, -1])
fit_caret <- function(f, method, sampling = NULL, ...) {
  set.seed(SEED)
  train(x = Xdes(f, train), y = train$pass, method = method, metric = "ROC", trControl = ctrl(sampling), ...)
}
pred_fail <- function(nm) {
  f <- attr(models[[nm]], "f"); predict(models[[nm]], newdata = Xdes(f, test), type = "prob")[, "fail"]
}
lam <- 10^seq(-4, 0, length.out = 40)
# custom ROSE sampler that keeps the original factor-level order (caret's built-in
# "rose" option re-orders the classes and silently inverts predicted probabilities)
rose_ok <- list(name = "ROSE (level-safe)", first = TRUE, func = function(x, y) {
  dat <- if (is.data.frame(x)) x else as.data.frame(x); dat$.y <- y
  out <- ROSE::ROSE(.y ~ ., data = dat, seed = SEED)$data
  list(x = out[, names(out) != ".y", drop = FALSE], y = factor(out$.y, levels = levels(y)))
})

models <- list()
models[["Logistic - all raw features"]] <- fit_caret(fml(raw), "glm", family = binomial)
models[["Logistic - all engineered"]]   <- fit_caret(fml(fe), "glm", family = binomial)
models[["Logistic - stepwise AIC"]]     <- fit_caret(fml(fe), "glmStepAIC", family = binomial, trace = 0)
models[["Logistic - PCA (80% var)"]]    <- fit_caret(fml(fe), "glm", family = binomial,
                                                     preProcess = c("center", "scale", "pca"))
models[["Ridge"]]       <- fit_caret(fml(fe), "glmnet", preProcess = c("center", "scale"),
                                     tuneGrid = expand.grid(alpha = 0, lambda = lam))
models[["Lasso"]]       <- fit_caret(fml(fe), "glmnet", preProcess = c("center", "scale"),
                                     tuneGrid = expand.grid(alpha = 1, lambda = lam))
models[["Elastic Net"]] <- fit_caret(fml(fe), "glmnet", preProcess = c("center", "scale"),
                                     tuneGrid = expand.grid(alpha = seq(.1, .9, .2), lambda = lam))
cat("PCA comps used:", models[["Logistic - PCA (80% var)"]]$preProcess$numComp, "\n")
print(models$Ridge$bestTune); print(models$Lasso$bestTune); print(models[["Elastic Net"]]$bestTune)

for (nm in names(models)) attr(models[[nm]], "f") <- if (grepl("raw", nm)) fml(raw) else fml(fe)
# ---- Balanced models (resampling inside each CV fold) -----------------------
wts <- ifelse(train$pass == "fail", nrow(train) / (2 * sum(train$pass == "fail")),
                                    nrow(train) / (2 * sum(train$pass == "pass")))
bal_base <- fe                               # balanced versions of the full engineered logistic & EN
models[["Logistic + SMOTE"]]          <- fit_caret(fml(bal_base), "glm", sampling = "smote", family = binomial)
models[["Logistic + ROSE"]]           <- fit_caret(fml(bal_base), "glm", sampling = rose_ok, family = binomial)
models[["Logistic + cost-sensitive"]] <- fit_caret(fml(bal_base), "glm", family = binomial, weights = wts)
models[["Elastic Net + SMOTE"]]       <- fit_caret(fml(fe), "glmnet", sampling = "smote", preProcess = c("center", "scale"),
                                                   tuneGrid = expand.grid(alpha = seq(.1, .9, .2), lambda = lam))
models[["Elastic Net + cost-sensitive"]] <- fit_caret(fml(fe), "glmnet", weights = wts, preProcess = c("center", "scale"),
                                                      tuneGrid = expand.grid(alpha = seq(.1, .9, .2), lambda = lam))

for (nm in names(models)) attr(models[[nm]], "f") <- if (grepl("raw", nm)) fml(raw) else fml(fe)
# ---- CV (train) and test performance -------------------------------------------
cv_tab <- lapply(names(models), function(nm) {
  r <- models[[nm]]$results; b <- models[[nm]]$bestTune
  if (!is.null(b) && !all(names(b) == "parameter")) r <- merge(r, b)
  data.frame(Model = nm, CV_AUC = r$ROC[1], CV_AUC_sd = r$ROCSD[1], CV_Sens = r$Sens[1], CV_Spec = r$Spec[1])
}) %>% bind_rows() %>% mutate(across(where(is.numeric), ~ round(.x, 3)))
test_tab <- lapply(names(models), function(nm) {
  p <- pred_fail(nm)
  class_metrics(test$pass, p, model = nm)
}) %>% bind_rows() %>% mutate(across(where(is.numeric), ~ round(.x, 3)))
perf <- left_join(cv_tab, test_tab, by = "Model")
print(perf); write.csv(perf, file.path(OUT, "table_model_performance.csv"), row.names = FALSE)

# ---- Assumption checks (final models refitted on full TRAIN) -------------------
y <- as.integer(train$pass == "fail")
g_raw <- glm(update(fml(raw), I(pass == "fail") ~ .), data = train, family = binomial)
g_fe  <- glm(update(fml(fe),  I(pass == "fail") ~ .), data = train, family = binomial)
g_st  <- MASS::stepAIC(g_fe, direction = "both", trace = 0)
# 1) Linearity of the logit: Box-Tidwell (x*log x terms; strictly positive shift)
box_tidwell <- function(model, vars, data) {
  dd <- data
  out <- lapply(vars, function(v) {
    xs <- dd[[v]] + ifelse(min(dd[[v]]) <= 0, 1, 0); dd[[paste0(v, "_xlx")]] <- xs * log(xs)
    m2 <- update(model, as.formula(paste(". ~ . +", paste0(v, "_xlx"))), data = dd)
    s <- summary(m2)$coefficients; data.frame(variable = v, p.value = signif(s[paste0(v, "_xlx"), 4], 3))
  }) %>% bind_rows()
  out
}
bt_raw <- box_tidwell(g_raw, c("age", "absences", "studytime", "goout", "health", "famrel", "freetime", "Dalc", "Walc"), train)
bt_fe  <- box_tidwell(g_fe,  c("age", "log_abs", "studytime", "goout", "health", "famrel", "freetime", "alc", "parent_edu"), train)
g_fe0 <- glm(update(fml(setdiff(fe, "zero_abs")), I(pass == "fail") ~ .), data = train, family = binomial)
bt_fe0 <- box_tidwell(g_fe0, "log_abs", train) %>% mutate(variable = "log_abs (no zero_abs)")
bt_fe <- bind_rows(bt_fe0, bt_fe)
bt <- full_join(bt_raw %>% rename(p_raw_model = p.value), bt_fe %>% rename(p_fe_model = p.value), by = "variable")
print(bt); write.csv(bt, file.path(OUT, "table_box_tidwell.csv"), row.names = FALSE)
# 2) Multicollinearity
vif_raw <- car::vif(g_raw); vif_fe <- car::vif(g_fe); vif_st <- car::vif(g_st)
gv <- function(v) if (is.matrix(v)) v[, "GVIF^(1/(2*Df))"]^2 else v
vif_tab <- data.frame(model = c("raw", "engineered", "stepwise"),
                      max_VIF = round(c(max(gv(vif_raw)), max(gv(vif_fe)), max(gv(vif_st))), 2),
                      which = c(names(which.max(gv(vif_raw))), names(which.max(gv(vif_fe))), names(which.max(gv(vif_st)))))
print(vif_tab); print(round(gv(vif_raw), 2))
# 3) Influential observations, 4) goodness of fit, 5) events per variable
infl <- function(m) c(cooks_gt_4n = sum(cooks.distance(m) > 4 / nobs(m)), max_cook = round(max(cooks.distance(m)), 3),
                      std_resid_gt3 = sum(abs(rstandard(m)) > 3))
hl <- bind_rows(raw = hosmer_lemeshow(y, fitted(g_raw)), engineered = hosmer_lemeshow(y, fitted(g_fe)),
                stepwise = hosmer_lemeshow(y, fitted(g_st)), .id = "model")
epv <- c(raw = sum(y) / (length(coef(g_raw)) - 1), engineered = sum(y) / (length(coef(g_fe)) - 1),
         stepwise = sum(y) / (length(coef(g_st)) - 1))
assump <- list(bt = bt, vif = vif_tab, infl = rbind(raw = infl(g_raw), engineered = infl(g_fe), stepwise = infl(g_st)),
               hl = hl, epv = round(epv, 1), aic = c(raw = AIC(g_raw), engineered = AIC(g_fe), stepwise = AIC(g_st)))
print(assump)

# ---- Coefficients of the final interpretable model (stepwise) ------------------
ci <- suppressMessages(confint.default(g_st))
coef_tab <- data.frame(term = names(coef(g_st)), beta = coef(g_st), OR = exp(coef(g_st)),
                       lo = exp(ci[, 1]), hi = exp(ci[, 2]), p = summary(g_st)$coefficients[, 4]) %>%
  mutate(across(where(is.numeric), ~ signif(.x, 3)))
# Robustness: pool the same model over the 5 MICE imputations with Rubin's rules
S <- readRDS(file.path(OUT, "imputed_split.rds"))
fits <- lapply(1:5, function(m) {
  x <- S$completed[[m]]
  x <- cbind(x, S$dat[, c("G3", "pass")])[S$train_idx, ] %>%
    mutate(log_abs = log1p(absences), zero_abs = as.integer(absences == 0), failures_c = pmin(failures, 2))
  glm(formula(g_st), data = x, family = binomial)
})
pooled <- summary(mice::pool(mice::as.mira(fits)))
coef_tab$pooled_OR <- signif(exp(pooled$estimate), 3); coef_tab$pooled_p <- signif(pooled$p.value, 3)
print(coef_tab); write.csv(coef_tab, file.path(OUT, "table_coefficients.csv"), row.names = FALSE)
# Regularized coefficients (standardized scale)
# glmnet (caret) models P(second level = "pass"): flip signs so all coefficients are on the log-odds-of-FAIL scale
rc <- -sapply(c("Ridge", "Lasso", "Elastic Net"), function(nm) {
  b <- models[[nm]]$bestTune; as.matrix(coef(models[[nm]]$finalModel, s = b$lambda))[, 1]
})
write.csv(round(rc, 3), file.path(OUT, "table_regularized_coefs.csv"))
print(round(rc, 3))

# ---- Figures: ROC curves (test) and regularization paths -----------------------
sel <- c("Logistic - stepwise AIC", "Logistic - PCA (80% var)", "Ridge", "Elastic Net", "Logistic + SMOTE", "Elastic Net + cost-sensitive")
rocdf <- lapply(sel, function(nm) {
  p <- pred_fail(nm)
  r <- pROC::roc(test$pass, p, levels = c("pass", "fail"), direction = "<", quiet = TRUE)
  data.frame(model = sprintf("%s (AUC %.3f)", nm, as.numeric(r$auc)), fpr = 1 - r$specificities, tpr = r$sensitivities)
}) %>% bind_rows()
proc <- ggplot(rocdf, aes(fpr, tpr, colour = model)) + geom_path(linewidth = .5) + geom_abline(linetype = 3) +
  labs(title = "(a) ROC curves on the test set", x = "1 - Specificity", y = "Sensitivity", colour = NULL) +
  guides(colour = guide_legend(ncol = 1)) + theme(legend.position = c(.66, .26), legend.text = element_text(size = 5.5), legend.key.height = unit(.25, "cm"),
                                                  legend.background = element_blank())
Xs <- scale(model.matrix(fml(fe), train)[, -1])
path <- glmnet(Xs, y, family = "binomial", alpha = models[["Elastic Net"]]$bestTune$alpha)
pdf_ <- as.data.frame(t(as.matrix(path$beta))); pdf_$loglam <- log(path$lambda)
pl <- pdf_ %>% pivot_longer(-loglam) %>% mutate(lab = ifelse(name %in% c("zero_abs", "failures_c", "goout", "log_abs", "schoolsupyes", "higheryes", "famrel", "Mjobhealth", "sexM"), name, "other"))
ppath <- ggplot(pl, aes(loglam, value, group = name, colour = lab)) + geom_line(linewidth = .4) +
  geom_vline(xintercept = log(models[["Elastic Net"]]$bestTune$lambda), linetype = 2) +
  scale_colour_manual(values = c(zero_abs = "#000000", failures_c = "#C0392B", goout = "#D35400", log_abs = "#B7950B",
                                 schoolsupyes = "#8E44AD", higheryes = "#2471A3", famrel = "#16A085", Mjobhealth = "#E91E63",
                                 sexM = "#27AE60", other = "grey85")) +
  labs(title = sprintf("(b) Elastic-net path (alpha = %.1f)", models[["Elastic Net"]]$bestTune$alpha),
       x = "log(lambda)", y = "Std. coefficient", colour = NULL) + guides(colour = guide_legend(ncol = 2)) +
  theme(legend.position = c(.74, .76), legend.text = element_text(size = 5), legend.key.height = unit(.22, "cm"), legend.background = element_blank())
save_fig(proc / ppath, "fig9_roc_path", w = 3.5, h = 5.4)

saveRDS(list(perf = perf, assump = assump, coef_tab = coef_tab, rc = rc,
             tunes = lapply(models[c("Ridge", "Lasso", "Elastic Net", "Elastic Net + SMOTE", "Elastic Net + cost-sensitive")], `[[`, "bestTune"),
             pca_k = models[["Logistic - PCA (80% var)"]]$preProcess$numComp, step_vars = attr(terms(g_st), "term.labels")),
        file.path(OUT, "model_results.rds"))
