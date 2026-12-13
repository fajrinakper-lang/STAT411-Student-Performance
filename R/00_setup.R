# =============================================================================
# STAT 411 Term Project - Student Performance (UCI id 320, Mathematics course)
# 00_setup.R : packages, global options, helper functions
# =============================================================================
suppressPackageStartupMessages({
  library(dplyr); library(tidyr); library(ggplot2); library(patchwork)
  library(mice); library(VIM); library(vcd); library(car); library(MASS)
  library(caret); library(glmnet); library(pROC); library(rstatix)
  library(effectsize); library(Rtsne); library(uwot); library(themis)
  library(ROSE); library(psych); library(corrplot); library(GGally)
  library(lmtest); library(nortest)
})
select <- dplyr::select      # MASS masks dplyr::select

SEED <- 411
FIG  <- "figures"; OUT <- "output"
dir.create(FIG, showWarnings = FALSE); dir.create(OUT, showWarnings = FALSE)

theme_set(theme_bw(base_size = 8, base_family = "serif") +
          theme(plot.title = element_text(size = 9, face = "bold"),
                legend.position = "bottom", legend.key.size = unit(0.3, "cm")))
COLS <- c(fail = "#C0392B", pass = "#2471A3")

save_fig <- function(p, name, w = 3.5, h = 2.6) {
  ggsave(file.path(FIG, paste0(name, ".png")), p, width = w, height = h, dpi = 300)
}

# ---- Little's (1988) MCAR test with EM estimates of mu and Sigma -------------
em_mvn <- function(X, maxit = 500, tol = 1e-6) {
  X <- as.matrix(X); n <- nrow(X); p <- ncol(X)
  mu <- colMeans(X, na.rm = TRUE); S <- cov(X, use = "pairwise.complete.obs")
  for (it in 1:maxit) {
    T1 <- rep(0, p); T2 <- matrix(0, p, p)
    for (i in 1:n) {
      x <- X[i, ]; m <- is.na(x); o <- !m; xh <- x; C <- matrix(0, p, p)
      if (any(m)) {
        B <- S[m, o, drop = FALSE] %*% solve(S[o, o, drop = FALSE])
        xh[m] <- mu[m] + B %*% (x[o] - mu[o])
        C[m, m] <- S[m, m, drop = FALSE] - B %*% S[o, m, drop = FALSE]
      }
      T1 <- T1 + xh; T2 <- T2 + xh %o% xh + C
    }
    mu_new <- T1 / n; S_new <- T2 / n - mu_new %o% mu_new
    if (max(abs(mu_new - mu)) < tol && max(abs(S_new - S)) < tol) break
    mu <- mu_new; S <- S_new
  }
  list(mu = mu_new, S = S_new)
}
little_mcar <- function(X) {
  X <- as.matrix(X); p <- ncol(X); est <- em_mvn(X)
  R <- is.na(X); pat <- apply(R, 1, function(r) paste(as.integer(r), collapse = ""))
  d2 <- 0; df <- 0
  for (k in unique(pat)) {
    idx <- which(pat == k); o <- !R[idx[1], ]
    if (!any(o)) next
    ybar <- colMeans(X[idx, o, drop = FALSE])
    dif <- ybar - est$mu[o]
    d2 <- d2 + length(idx) * t(dif) %*% solve(est$S[o, o, drop = FALSE]) %*% dif
    df <- df + sum(o)
  }
  df <- df - p
  data.frame(statistic = as.numeric(d2), df = df,
             p.value = pchisq(as.numeric(d2), df, lower.tail = FALSE),
             patterns = length(unique(pat)))
}

# ---- Hosmer-Lemeshow goodness-of-fit (g groups) ------------------------------
hosmer_lemeshow <- function(y, p, g = 10) {
  cuts <- unique(quantile(p, probs = seq(0, 1, 1 / g)))
  grp <- cut(p, cuts, include.lowest = TRUE)
  obs <- tapply(y, grp, sum); exp <- tapply(p, grp, sum); n <- tapply(y, grp, length)
  stat <- sum((obs - exp)^2 / (exp * (1 - exp / n)))
  data.frame(HL = stat, df = length(n) - 2, p.value = pchisq(stat, length(n) - 2, lower.tail = FALSE))
}

# ---- Classification metrics with "fail" as the positive (event) class --------
class_metrics <- function(truth, prob_fail, thr = 0.5, model = "") {
  pred <- factor(ifelse(prob_fail >= thr, "fail", "pass"), levels = c("fail", "pass"))
  cm <- caret::confusionMatrix(pred, truth, positive = "fail", mode = "everything")
  auc <- as.numeric(pROC::auc(pROC::roc(truth, prob_fail, levels = c("pass", "fail"),
                                        direction = "<", quiet = TRUE)))
  data.frame(Model = model, Accuracy = cm$overall["Accuracy"], Kappa = cm$overall["Kappa"],
             Sensitivity = cm$byClass["Sensitivity"], Specificity = cm$byClass["Specificity"],
             Precision = cm$byClass["Precision"], F1 = cm$byClass["F1"],
             BalAcc = cm$byClass["Balanced Accuracy"], AUC = auc, row.names = NULL)
}
