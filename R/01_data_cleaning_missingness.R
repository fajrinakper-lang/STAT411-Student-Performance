# =============================================================================
# 01_data_cleaning_missingness.R
#  - read raw UCI file, variable selection (<= 5 qualitative variables)
#  - tidy: duplicates, types, consistency checks
#  - inject 5-10 % missingness (dataset is complete) with a known MCAR/MAR mix
# =============================================================================
source("R/00_setup.R")

raw <- read.csv2("data/student-mat.csv", stringsAsFactors = FALSE)
cat("Raw dimension:", dim(raw), "\n")

# ---- Variable selection ------------------------------------------------------
qual <- c("sex", "address", "Mjob", "schoolsup", "higher")             # 5 qualitative
num  <- c("age", "Medu", "Fedu", "traveltime", "studytime", "failures", "famrel",
          "freetime", "goout", "Dalc", "Walc", "health", "absences", "G1", "G2")
df <- raw[, c(qual, num, "G3")]

# ---- Tidying -----------------------------------------------------------------
tidy_log <- list(
  n_duplicates      = sum(duplicated(df)),
  n_dup_all_columns = sum(duplicated(raw)),
  n_NA_original     = sum(is.na(df)),
  age_range         = range(df$age),
  grade_range       = range(unlist(df[, c("G1", "G2", "G3")])),
  G3_zero           = sum(df$G3 == 0),
  G3_zero_G2_pos    = sum(df$G3 == 0 & df$G2 > 0),
  absences_gt_30    = sum(df$absences > 30))
print(tidy_log)

df <- df %>% distinct() %>%
  mutate(across(all_of(qual), ~ factor(trimws(tolower(.x)))),
         sex = factor(sex, levels = c("f", "m"), labels = c("F", "M")),
         address = factor(address, levels = c("r", "u"), labels = c("Rural", "Urban")),
         Mjob = factor(Mjob, levels = c("at_home", "health", "other", "services", "teacher")),
         pass = factor(ifelse(G3 >= 10, "pass", "fail"), levels = c("fail", "pass")))
# Likert / ordinal items must lie in their documented ranges
stopifnot(all(df$Medu %in% 0:4), all(df$famrel %in% 1:5), all(df$Dalc %in% 1:5),
          all(df$studytime %in% 1:4), all(df$failures %in% 0:3))
# G3 = 0 are students who did not sit the final exam (dropout) -> kept: genuine "fail"
# absences up to 75 are legitimate extreme values (within 93 school days) -> kept, handled later by log1p

full <- df                                  # complete copy (ground truth)
saveRDS(full, file.path(OUT, "full_complete.rds"))

# ---- Missingness injection (seeded) ------------------------------------------
set.seed(SEED)
n <- nrow(df); miss <- df
mcar <- function(x, rate) { x[runif(length(x)) < rate] <- NA; x }
# MCAR
miss$age      <- mcar(miss$age, .10)
miss$Fedu     <- mcar(miss$Fedu, .12)
miss$freetime <- mcar(miss$freetime, .12)
miss$famrel   <- mcar(miss$famrel, .10)
miss$health   <- mcar(miss$health, .14)
# MAR: probability depends on another fully observed variable
p_abs  <- plogis(-2.6 + 0.55 * (df$Walc - 1))            # heavy weekend drinkers hide absences
miss$absences[runif(n) < p_abs] <- NA
p_st   <- ifelse(df$sex == "M", .22, .07)                   # boys skip the study-time item
miss$studytime[runif(n) < p_st] <- NA
p_mjob <- plogis(-0.6 - 0.55 * df$Medu)                     # low maternal education -> Mjob missing
miss$Mjob[runif(n) < p_mjob] <- NA
p_go   <- ifelse(df$address == "Rural", .25, .10)           # rural students skip goout
miss$goout[runif(n) < p_go] <- NA

vars21 <- c(qual, num, "G3")
miss_rate <- sapply(miss[, vars21], function(x) mean(is.na(x)))
cat(sprintf("Overall missing cell rate (21 analysis variables): %.2f%%\n",
            100 * mean(is.na(miss[, vars21]))))
print(round(100 * miss_rate[miss_rate > 0], 1))
write.csv(data.frame(variable = names(miss_rate), pct_missing = round(100 * miss_rate, 2)),
          file.path(OUT, "missing_rates.csv"), row.names = FALSE)
saveRDS(miss, file.path(OUT, "data_with_missing.rds"))
write.csv(miss, "data/student_mat_with_missing.csv", row.names = FALSE)
saveRDS(tidy_log, file.path(OUT, "tidy_log.rds"))
