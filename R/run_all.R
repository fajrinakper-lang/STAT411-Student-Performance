# Run the full STAT 411 pipeline in order (from the project root):  Rscript R/run_all.R
for (f in c("01_data_cleaning_missingness.R", "02_eda_missingness_analysis.R", "03_split_imputation.R",
            "04_confirmatory_analysis.R", "05_features_dimred.R", "06_modeling.R")) {
  message("==== ", f); source(file.path("R", f), echo = FALSE); rm(list = setdiff(ls(), "f"))
}
