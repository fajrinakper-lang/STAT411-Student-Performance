// Builds the IEEE-style project report (Word) from the analysis outputs.
const fs = require("fs");
const path = require("path");
const {
  Document, Packer, Paragraph, TextRun, ImageRun, Table, TableRow, TableCell, WidthType,
  AlignmentType, BorderStyle, SectionType, ShadingType, VerticalAlign, Footer, PageNumber,
} = require("docx");

const ROOT = path.resolve(__dirname, "..");
const FIG = (f) => path.join(ROOT, "figures", f);
const csv = (f) => {
  const lines = fs.readFileSync(path.join(ROOT, "output", f), "utf8").trim().split("\n");
  const parse = (l) => { const o = []; let cur = "", q = false;
    for (const ch of l) { if (ch === '"') q = !q; else if (ch === "," && !q) { o.push(cur); cur = ""; } else cur += ch; }
    o.push(cur); return o; };
  const head = parse(lines[0]);
  return lines.slice(1).map((l) => { const v = parse(l); const o = {}; head.forEach((h, i) => (o[h] = v[i])); return o; });
};
const f3 = (x) => (x === "" || x === "NA" || x === undefined ? "–" : Number(x).toFixed(3));
const pf = (x) => { const v = Number(x); if (x === "NA" || x === "" || isNaN(v)) return "–"; return v < 0.001 ? "<0.001" : v.toFixed(3); };

// ---------- page geometry (US Letter, IEEE conference margins) ----------
const PAGE = { size: { width: 12240, height: 15840 }, margin: { top: 1080, bottom: 1080, left: 900, right: 900 } };
const FULLW = 12240 - 1800;            // 10440 dxa = 7.25 in
const COLSP = 360;                     // 0.25 in
const COLW = (FULLW - COLSP) / 2;      // 5040 dxa = 3.5 in
const FONT = "Times New Roman";

// ---------- text helpers: **bold**, ~italic~ ----------
function runs(text, opts = {}) {
  const out = []; let bold = false, ital = false, buf = "";
  const flush = () => { if (buf) out.push(new TextRun({ text: buf, bold: bold || opts.bold, italics: ital || opts.italics, size: opts.size, font: FONT })); buf = ""; };
  for (let i = 0; i < text.length; i++) {
    if (text.startsWith("**", i)) { flush(); bold = !bold; i++; continue; }
    if (text[i] === "~") { flush(); ital = !ital; continue; }
    buf += text[i];
  }
  flush(); return out;
}
const P = (text, o = {}) => new Paragraph({
  children: runs(text, o), alignment: o.align || AlignmentType.JUSTIFIED,
  indent: o.noIndent ? undefined : { firstLine: 202 }, spacing: { after: o.after ?? 40, line: 240 },
});
let secNo = 0; const ROMAN = ["I", "II", "III", "IV", "V", "VI", "VII", "VIII"];
const H1 = (t) => new Paragraph({ children: [new TextRun({ text: `${ROMAN[secNo++]}. ${t.toUpperCase()}`, font: FONT, size: 24 })],
  alignment: AlignmentType.CENTER, spacing: { before: 160, after: 80 }, keepNext: true });
const H2 = (t) => new Paragraph({ children: [new TextRun({ text: t, italics: true, font: FONT, size: 24 })],
  spacing: { before: 100, after: 40 }, keepNext: true });

// ---------- figures & tables ----------
let figNo = 0, tabNo = 0;
const pngSize = (f) => { const b = fs.readFileSync(f); return { w: b.readUInt32BE(16), h: b.readUInt32BE(20) }; };
function figure(file, caption, widthIn) {
  figNo++; const s = pngSize(FIG(file)); const w = widthIn * 96, h = (w * s.h) / s.w;
  return [
    new Paragraph({ children: [new ImageRun({ type: "png", data: fs.readFileSync(FIG(file)), transformation: { width: w, height: h } })],
      alignment: AlignmentType.CENTER, spacing: { before: 60, after: 20 }, keepNext: true }),
    new Paragraph({ children: runs(`**Figure ${figNo}:** ${caption}`, { size: 18 }), alignment: AlignmentType.JUSTIFIED, spacing: { after: 100 } }),
  ];
}
const thin = { style: BorderStyle.SINGLE, size: 4, color: "000000" }, none = { style: BorderStyle.NONE, size: 0, color: "FFFFFF" };
function table(caption, header, rows, widths, opts = {}) {
  tabNo++; const total = widths.reduce((a, b) => a + b, 0); const sz = opts.size || 16;
  const cell = (t, i, isHead, last) => new TableCell({
    width: { size: widths[i], type: WidthType.DXA }, verticalAlign: VerticalAlign.CENTER,
    margins: { top: 20, bottom: 20, left: 50, right: 50 },
    shading: isHead ? { type: ShadingType.CLEAR, fill: "E8E8E8", color: "auto" } : undefined,
    borders: { top: isHead ? thin : none, bottom: isHead || last ? thin : none, left: none, right: none },
    children: [new Paragraph({ children: runs(String(t) === "" ? "–" : String(t), { size: sz, bold: isHead }), alignment: i === 0 ? AlignmentType.LEFT : AlignmentType.CENTER })],
  });
  return [
    new Paragraph({ children: runs(`**Table ${tabNo}:** ${caption}`, { size: 18 }), alignment: AlignmentType.CENTER, spacing: { before: 80, after: 40 }, keepNext: true }),
    new Table({ width: { size: total, type: WidthType.DXA }, columnWidths: widths, alignment: AlignmentType.CENTER,
      rows: [new TableRow({ tableHeader: true, children: header.map((h, i) => cell(h, i, true, false)) }),
        ...rows.map((r, ri) => new TableRow({ cantSplit: true, children: r.map((t, i) => cell(t, i, false, ri === rows.length - 1)) }))] }),
    new Paragraph({ children: [], spacing: { after: 60 } }),
  ];
}

// ---------- data ----------
const perf = csv("table_model_performance.csv");
const coefs = csv("table_coefficients.csv");
const rc = csv("table_regularized_coefs.csv");
const cda = csv("table_cda.csv");
const mech = csv("table_missingness_mechanism.csv");
const impd = csv("table_imputation_distribution.csv");
const assoc = csv("table_categorical_association.csv");
const fsel = csv("table_feature_selection.csv");
const desc = csv("table_descriptives.csv");

// ======================= CONTENT =======================
const title = [
  new Paragraph({ children: [new TextRun({ text: "Early Identification of Students at Risk of Failing Secondary-School Mathematics: A Statistical Data-Mining Pipeline on the UCI Student Performance Data", font: FONT, size: 40 })],
    alignment: AlignmentType.CENTER, spacing: { after: 160 } }),
  new Paragraph({ children: runs("[Student Name Surname], [Student ID]", { size: 22 }), alignment: AlignmentType.CENTER }),
  new Paragraph({ children: runs("~Department of Statistics, Middle East Technical University, Ankara, Türkiye~", { size: 20 }), alignment: AlignmentType.CENTER }),
  new Paragraph({ children: runs("STAT 411 – Statistical Data Mining, Term Project, Fall 2026", { size: 20 }), alignment: AlignmentType.CENTER, spacing: { after: 200 } }),
];

const body = [];
body.push(P("**~Abstract~—In this project we try to find, early in the school year, the students who will fail their final mathematics grade (G3 < 10 out of 20). We use only background information about the students, such as family, habits and past failures. We do not use their earlier grades. The data are the UCI Student Performance data with 395 Portuguese students. We cleaned the data, made 5.74% of the values missing as the project asks, and filled them with multiple imputation (MICE). The analysis showed that past failures, not wanting to go to university, mother’s job, going out often and getting school support are linked to failing. We fixed a problem in the model caused by a U-shaped effect of absences. We compared normal, stepwise, PCA, ridge, lasso and elastic-net logistic regression models, with and without balancing the classes (SMOTE, ROSE and class weights). All models had a test AUC of about 0.75. Balancing increased the share of failing students that the model finds from about 40% to about 70%.**", { noIndent: true, size: 20 }));
body.push(P("**~Index Terms~—educational data mining, multiple imputation, logistic regression, regularization, SMOTE, t-SNE, UMAP.**", { noIndent: true, size: 20, after: 100 }));

// ---- I. Introduction
body.push(H1("Introduction"));
body.push(P("Students who fail mathematics in secondary school often leave school later. For this reason, schools want to find students at risk early, before any grades are given. This project has two goals: (i) to find which student characteristics are linked to failing the final mathematics grade, and (ii) to build and compare simple statistical models that predict ~fail~ (G3 < 10) or ~pass~."));
body.push(P("The data come from the UCI Machine Learning Repository (dataset 320, mathematics course) [1], [2]. They were collected with questionnaires and school records in two schools in Portugal. The original file has 395 students and 33 variables. The guideline allows at most five qualitative variables, so we kept 21 variables (Table 1). In the outcome, 265 students passed (67.1%) and 130 failed (32.9%), so the classes are not balanced. The period grades G1 and G2 are very close to the final grade G3 (correlations 0.88 and 0.96). If we used them, the model would almost know the answer (data leakage) and it could not warn early. So we used G1 and G2 only in the exploratory analysis, not in the models."));
body.push(...table("Description of the analyzed variables",
  ["Variable", "Type", "Description (coding)"],
  [["sex", "Nominal", "F / M"], ["address", "Nominal", "Rural / Urban home"], ["Mjob", "Nominal", "Mother’s job: at_home, health, other, services, teacher"],
   ["schoolsup", "Binary", "Extra educational support (yes/no)"], ["higher", "Binary", "Wants higher education (yes/no)"],
   ["age", "Numeric", "15–22 years"], ["Medu, Fedu", "Ordinal", "Mother’s/father’s education 0–4"],
   ["traveltime, studytime", "Ordinal", "Home–school travel 1–4; weekly study 1–4"], ["failures", "Count", "Past class failures 0–3"],
   ["famrel, freetime, goout", "Likert", "Family relations, free time, going out 1–5"], ["Dalc, Walc, health", "Likert", "Workday/weekend alcohol, health 1–5"],
   ["absences", "Count", "School absences 0–93"], ["G1, G2", "Numeric", "1st/2nd period grade 0–20 (EDA only)"],
   ["G3 → pass", "Target", "Final grade 0–20; fail if G3 < 10"]],
  [1500, 800, 2740], { size: 16 }));

// ---- II. Methods
body.push(H1("Methods"));
body.push(H2("A. Tidying and Missingness Generation"));
body.push(P("We checked for repeated rows, wrong labels, impossible values and grades that do not make sense. The data had no missing values, so we deleted some values on purpose (seed 411) until 5.74% of all cells were missing. In five variables (age, Fedu, famrel, freetime, health) the values were deleted completely at random (MCAR). In four variables the chance of a missing value depended on another variable (MAR): absences on Walc, studytime on sex, Mjob on Medu and goout on address. We did not delete any outcome values. Because we know how the values were deleted, we can see whether the tests find the right reason."));
body.push(H2("B. Exploratory Data Analysis (before imputation)"));
body.push(P("As the guideline says, we did the EDA on the data with missing values, before filling them. For single variables we used summary statistics, normality tests, histograms and box plots with points. For two numeric variables we used a Spearman correlation matrix, which is suitable for ratings, and scatter plots. For categorical variables we used chi-square tests, Cramér’s V (strength of the relation, from 0 to 1), odds ratios with 95% confidence intervals and mosaic plots. A Cochran–Mantel–Haenszel (CMH) test checked for a hidden third variable (confounding). An interactive ~plotly~ plot is in the GitHub repository."));
body.push(H2("C. Missing-Data Analysis and Imputation"));
body.push(P("First we looked at the patterns of missing values. Then Little’s test [3] checked if the values could be missing completely at random. For each variable with missing values, we also tested if other fully observed variables can predict where the missing values are. Before filling, we split the data into a training set (297 students) and a test set (98 students), keeping the same pass/fail ratio (seed 411). We fitted MICE [4] (5 imputations, predictive mean matching) on the training students only. The imputation model used only the 18 predictors: the outcome G3 and the earlier grades G1 and G2 were not used, because they are not known at the start of the year. The test students were filled with the model fitted on the training students (the mice “ignore” option). This stops information from the test set from leaking into training. All later analyses use the first filled dataset (m = 1); the five datasets are used together only to pool the final model (Table IX). We also tried k-nearest-neighbour (k-NN) imputation. To check that filling did not change the data, we used Kolmogorov–Smirnov (KS) tests, means, standard deviations and density plots."));
body.push(H2("D. Confirmatory Data Analysis"));
body.push(P("Each question from the EDA was tested with a statistical test. Before using a t-test or ANOVA, we checked normality (Shapiro–Wilk test and QQ plots) and equal variances (Levene test). When a rule was not met, we used the non-parametric test instead: Mann–Whitney, Wilcoxon signed-rank or Kruskal–Wallis with Dunn’s test. Effect sizes (r, ε²) show how big each difference is. For past failures we joined 2 and 3 failures into one group “2+”, because only 16 students have 3 failures. These tests use the first filled dataset (n = 395)."));
body.push(H2("E. Feature Engineering, Selection and Dimension Reduction"));
body.push(P("We made six new features: log_abs = log(1 + absences); zero_abs = 1 if absences = 0; parent_edu = the higher of Medu and Fedu; alc = (5·Dalc + 2·Walc)/7; failures_c = failures with 2 and 3 joined as “2+” (coded 0, 1, 2); and any_fail = 1 if the student failed at least once. any_fail was used only to describe the data; the models use failures_c, which carries the same information and more. For feature selection we used three methods on the training set: a filter (each variable tested alone, p < 0.05), a wrapper (stepwise selection with AIC) and an embedded method (lasso). For dimension reduction, we fitted PCA on the standardized training data. We also drew t-SNE (perplexity 5–50) and UMAP (n_neighbors 5–50, min_dist 0.01 and 0.5) maps with different settings. We scored each map with kNN purity: the share of a student’s 15 nearest neighbours that have the same outcome."));
body.push(H2("F. Statistical Modeling"));
body.push(P("The outcome has two classes, so all models are logistic regressions (the event is “fail”). We fitted four basic models: with all original features, with all new features, with the stepwise features, and with the principal components that explain 80% of the variance. Then we fitted ridge, lasso and elastic net (glmnet [5]). These add a penalty that stops the model from learning the training data too closely (overfitting). For the class imbalance we used SMOTE [6], ROSE [7] and class weights. All settings were chosen by 10-fold cross-validation repeated five times on the training set (caret [8]). Scaling, PCA, feature selection and resampling were done inside each fold, so there was no data leakage. We checked the logistic assumptions with Box–Tidwell tests [9], VIF, Cook’s distance, the Hosmer–Lemeshow test [10] and events per variable (EPV). On the test set we report accuracy, κ, sensitivity, specificity, precision, F1, balanced accuracy and AUC."));

// ---- III. Results
body.push(H1("Results"));
body.push(H2("A. Tidying"));
body.push(P("**Main result:** the data were clean, and the unusual values were real, so we kept them. There were no repeated rows, wrong labels or impossible values. 38 students have a final grade of 0, and 25 of them had a grade above 0 in the second term. These students left the course before the final exam, so they really failed, and we kept them. Five students have more than 30 absences (the highest is 75). This is possible in a school year of 93 days, so we did not delete them. Instead we used a log transform to reduce their effect."));
body.push(H2("B. Exploratory Data Analysis"));
body.push(P("**Main result:** most variables are not symmetric, so we need non-parametric methods. Table 2 shows the summary statistics. The mean of G3 is 10.42 (SD 4.58), and the histogram has two peaks, one of them at zero (Fig. 1a). Absences are very skewed to the right (skewness 3.8; Fig. 1b). The Shapiro–Wilk test shows that G1, G2, G3, absences and age are not normal (all p < 0.001). Only 20 students (5.1%) do not want to go to university, and 51 students (12.9%) get extra school support."));
body.push(...figure("fig1_univariate.png", "(a) Histogram of G3 (dashed line = pass mark 10); (b) histogram of absences; (c) G3 by number of past failures; (d) G3 by wish to go to university. Box plots show each student as a point (red = fail, blue = pass).", 3.4));
const descRows = desc.map((r) => [r.variable, r.missing, Number(r.mean).toFixed(2), Number(r.sd).toFixed(2), r.median, `${r.min}–${r.max}`, Number(r.skew).toFixed(2)]);
body.push(...table("Summary statistics of the numeric variables before imputation (n = 395)", ["Variable", "NA", "Mean", "SD", "Med.", "Range", "Skew"], descRows, [1180, 520, 660, 640, 620, 760, 660], { size: 16 }));
body.push(P("**Main result:** past failures have the strongest link with the final grade. In the Spearman matrix (Fig. 2), G3 has a correlation of 0.96 with G2 and 0.88 with G1. This shows again that G1 and G2 must not be used as predictors. Among the predictors, G3 is related to failures (−0.36), Medu (0.23), Fedu (0.20), age (−0.17), goout (−0.13) and Dalc (−0.12), all with p < 0.02. Absences have almost no relation with G3 (ρ = 0.01). The strongest relations between predictors are Dalc–Walc (0.64) and Medu–Fedu (0.63), so later we joined each pair into one feature."));
body.push(...figure("fig2_correlation.png", "Spearman correlation matrix of the numeric variables. Blue = positive, red = negative; the diagonal is each variable with itself (1).", 3.1));
body.push(P("**Main result:** among the categorical variables, only the wish to go to university is clearly related to failing. Students who do not want to go to university have 4.1 times higher odds of failing (95% CI 1.6–10.5; p = 0.004). 13 of these 20 students failed (Table 3, Fig. 3a). Students with school support have 1.8 times higher odds of failing (Table III gives 0.55 for “no” vs. “yes”, which is 1/1.82), but this is only borderline (p = 0.068). The CMH test, done separately for girls and boys, showed that sex does not change this result (common OR 0.58 for “no” vs. “yes”, i.e. 1.72 for supported students; p = 0.10; Woolf p = 0.56). Sex, address and Mjob are not significant, but children of mothers who work in health pass more often (Fig. 3b). The categorical predictors are only weakly related to each other (Cramér’s V ≤ 0.23)."));
body.push(...table("Association of qualitative predictors with failing", ["Variable", "χ² (df)", "p", "V", "OR fail (95% CI)"],
  assoc.map((r) => [r.variable, `${r.chisq} (${r.df})`, pf(r["p.value"]), Number(r.cramers_v).toFixed(2), r.OR_fail_CI === "NA" ? "–" : r.OR_fail_CI]), [1000, 900, 720, 620, 1800], { size: 16 }));
body.push(P("OR = odds of failing in the first group (F, Rural, no) compared with the second group. For 2×2 tables, χ² uses Yates’ continuity correction (e.g. schoolsup: 3.33 corrected, 3.94 uncorrected).", { noIndent: true, size: 16 }));

body.push(...figure("fig3_mosaic.png", "Mosaic plots of (a) higher and (b) mother’s job against pass/fail. Tile width = group size, numbers = counts, red = more students than expected, blue = fewer.", 3.4));

body.push(H2("C. Missingness Mechanism and Imputation"));
body.push(P("**Main result:** the values are not missing completely at random, so we need multiple imputation. Only 111 students (28.1%) have no missing values, and there are 88 different patterns (Fig. 4). If we deleted all students with a missing value, we would lose 72% of the data. Little’s test shows that the values are not MCAR (χ² = 1036.6, df = 904, p = 0.0014). The tests in Table 4 found all four MAR patterns that we created, for example absences depending on Walc (p = 2×10⁻⁶). Four of the five MCAR variables showed no pattern. freetime was flagged by mistake (a Type I error), and we treated it as MAR to be safe. MNAR (values missing because of their own value) cannot be tested with the observed data. For example, students who drink a lot may hide their absences. Because we observe many related variables, the MAR assumption of MICE is reasonable."));
const impMap = Object.fromEntries(impd.map((r) => [r.variable, r]));
body.push(...table("Missingness diagnostics and MICE distribution check", ["Var.", "%NA", "LRT p", "Holm-sig. predictors", "Mech.", "Mean obs→MICE", "KS p"],
  mech.map((r) => { const i = impMap[r.variable];
    return [r.variable, r.pct_missing, pf(r.global_LRT_p), r.significant_predictors_holm, r.conclusion.startsWith("MAR") ? "MAR" : "MCAR",
      i ? `${Number(i.mean_before).toFixed(2)}→${Number(i.mean_mice).toFixed(2)}` : "±1.2 pp", i ? pf(i.KS_p_complete_mice) : "0.167*"]; }),
  [800, 450, 560, 1220, 560, 920, 530], { size: 15 }));
body.push(P("LRT p: one global likelihood-ratio test of a logistic model with all observed variables (many degrees of freedom, so less power). Holm-sig.: variables significant in single-variable tests after Holm correction. KS p: observed values vs. the full column after filling (the filled values alone differ for absences, KS p = 0.009, see text); for 1–5 ratings, the many ties make KS p close to 1. *Mjob: chi-square test of the filled categories (proportions changed by at most 1.2 points).", { noIndent: true, size: 15 }));
body.push(...figure("fig4_missing_pattern.png", "Map of missing values in the nine variables (each row is a student, sorted by number of missing values; red = missing).", 3.3));
body.push(P("**Main result:** MICE did not change the distributions. For every variable, the data before and after filling look the same (KS p ≥ 0.97; Table 4, Fig. 5). The Mjob proportions changed by at most 1.2 points. The filled absences are higher than the observed ones (KS p = 0.009). This direction is correct, because the hidden values were also higher (true mean 6.40, observed mean 5.57). But MICE filled them too high (mean of the filled values 9.65). The full column is still close to the observed one (mean 6.24, KS p = 0.97). k-NN made the data less spread out (SD of freetime 0.97 → 0.93), and its filled values were different from the observed ones for age and freetime (KS p = 0.044 and 0.033). So we used MICE."));
body.push(...figure("fig5_imputation_density.png", "Distribution of four variables before filling (observed) and after filling with MICE and k-NN.", 3.4));

body.push(H2("D. Confirmatory Data Analysis"));
body.push(P("**Main result:** past failures, the wish to go to university, school support, mother’s job and sex all have a significant effect on the final grade. Table 5 shows the tests. Normality was not met in any case (Shapiro p < 10⁻⁴), mostly because of the zero grades of the students who left (Fig. 6). So we could not use parametric tests, and we used non-parametric tests. ~Students with past failures have much lower final grades (Kruskal–Wallis, p < 0.0001, ε² = 0.13)~: the medians are 11, 9 and 7 for 0, 1 and 2+ failures. Dunn’s test (Holm-adjusted) shows that all three failure groups differ from each other. Students who want to go to university have higher grades (median 11 vs. 8; Mann–Whitney p = 0.0006). Students with school support have lower grades (p = 0.003). Boys have slightly higher grades (p = 0.041, small effect r = 0.10). Children of mothers who work in health have the highest grades (median 13; Kruskal–Wallis p = 0.005); Dunn’s test shows that the health group differs from the at_home and other groups. Going out (p = 0.16) and the change from G1 to G2 (p = 0.42) were not significant. If we correct for the 8 tests in Table V (Holm), the effect of sex is no longer significant (adjusted p = 0.16), while failures, higher, school support and Mjob stay significant."));
const tabbr = { "Wilcoxon signed-rank": "WSR", "Mann-Whitney U": "MW", "Kruskal-Wallis": "KW" };
body.push(...table("Confirmatory tests on the imputed data (n = 395)", ["Question", "SW p", "Lev. p", "Test", "p-value", "Effect"],
  cda.map((r) => [r.Question.replace(/^Q\d /, "").replace("G3 by failures", "G3 by failures (0/1/2+)"), pf(r.Shapiro_min_p), pf(r.Levene_p), tabbr[r.Test] || r.Test, pf(r["p.value"]), r.Effect.replace("median diff", "Δmed").replace("eps2", "ε²")]),
  [1350, 650, 650, 600, 750, 1040], { size: 15 }));
body.push(P("SW: smallest Shapiro–Wilk p; Lev.: Levene test p; WSR: Wilcoxon signed-rank; MW: Mann–Whitney; KW: Kruskal–Wallis.", { noIndent: true, size: 15 }));
body.push(...figure("fig6_cda_assumptions.png", "Checking normality: QQ plots of (a) ANOVA residuals of G3 by failures and (b) G2 − G1 differences; (c) G1 by sex (not normal either, Mann–Whitney p = 0.060).", 3.4));

body.push(H2("E. Engineered Features, Selection and Dimension Reduction"));
body.push(P("**Main result:** absences have a U-shaped relation with failing. After filling the missing values, the log transform reduced the skewness of absences from 3.50 to 0.04. The plots of the new features (Fig. 7) showed that students with zero absences fail most often (43.0%). The fail rate is lowest for 1–2 absences (22.5%) and goes up again above 10 absences (40.3%). The reason is that all 38 students who left the course originally had zero absences, because absences are not counted after a student leaves (33 of them still have 0 after filling). So we added the zero_abs feature (χ² p = 0.018). Failing is also more common after a past failure (62.7% vs. 25.0%) and less common when the parents have more education (p = 0.006). The alcohol index is not related to the outcome (p = 0.34)."));
body.push(...figure("fig7_fe_eda.png", "New features: share of fail and pass by (a) absence group, (c) highest parental education, (d) past failures; (b) alcohol index for fail and pass.", 3.4));
const fig8 = figure("fig8_dimred.png", "2-D maps of the students coloured by outcome: PCA, t-SNE (four perplexities) and UMAP (five settings), with kNN purity (random value 0.558 = 0.671² + 0.329²; all 395 students).", 3.4);
body.push(P("**Main result:** stepwise AIC kept nine features, and lasso kept only one. The filter kept five features (Table 6). Stepwise AIC kept nine, and its model has a lower AIC than the full model (337.4 vs. 346.5). Lasso kept only failures_c. This shows that the signal is weak without the earlier grades. Stepwise AIC removed ~higher~, because only 20 students answered “no”, and part of its information is already in failures and age."));
body.push(...table("Feature selection on the training set", ["Feature", "Filter p", "Filter", "Step-AIC", "Lasso 1se"],
  fsel.map((r) => [r.feature, pf(r.filter_p), r.filter_keep === "TRUE" ? "yes" : "", r.stepAIC === "TRUE" ? "yes" : "", r.lasso_1se === "TRUE" ? "yes" : ""]), [1300, 1000, 900, 950, 890], { size: 16 }));
body.push(P("**Main result:** dimension reduction did not separate passing and failing students. In PCA, the first two components explain only 11.5% and 10.5% of the variance, and we need 12 of the 20 components to explain 80%. PCA was fitted on the 297 training students (this gives the numbers above), and then all 395 students were placed on its first two axes for Fig. 8; t-SNE and UMAP were run on all 395 students. All three used the same 20 standardized columns as the regression models (categories as 0/1 dummy columns). t-SNE and UMAP show groups (Fig. 8), but these groups come from yes/no variables like sex, not from pass or fail. For all settings, kNN purity is only 0.585–0.611, which is close to the random value of 0.558 (0.671² + 0.329²). With Euclidean distance, the 0/1 dummy columns dominate the maps, which explains why the groups follow variables like sex; a mixed-data method such as FAMD would treat categorical and numeric variables more evenly. Small perplexity or n_neighbors values split the students into many small groups, and large values give one big cloud. Principal components can be used in a model, because the same rotation can be used on the test data, but they are hard to explain. t-SNE and UMAP results cannot be used as model inputs: they cannot place new students well, they change in every run, and they carry almost no pass/fail information. So we used only PCA in the models."));
body.push(...fig8);


body.push(H2("F. Logistic Regression Assumptions"));
body.push(P("**Main result:** after adding the new features, all logistic regression assumptions are met. Table 7 shows the checks. In the model with the original features, the Box–Tidwell test shows that the effect of absences is not linear on the log-odds scale (p = 0.036). Using only log_abs made it worse (p = 0.0006) because of the U shape. Adding zero_abs solved the problem (p = 0.74), and all other numeric predictors pass (p ≥ 0.08). There is no strong multicollinearity (VIF ≤ 3.6). No standardized residual is larger than 3, and the largest Cook’s distance is 0.04, so no single student controls the model. The Hosmer–Lemeshow tests show a good fit. The full models have only about five failing students per variable, which is less than the usual 10. This is a reason to use fewer variables (stepwise, EPV = 8.2) or penalized models."));
body.push(...table("Assumption checks on the training fits", ["Model", "Box–Tidwell (worst)", "Max VIF", "Max Cook", "HL p", "EPV", "AIC"],
  [["Raw (18 var.)", "absences p = 0.036", "3.06", "0.042", "0.846", "4.7", "363.5"],
   ["Engineered", "freetime p = 0.082", "3.56", "0.040", "0.533", "4.9", "346.5"],
   ["Stepwise", "all p > 0.08", "3.27", "0.038", "0.867", "8.2", "337.4"]], [1150, 1600, 650, 650, 550, 450, 560], { size: 16 }));

body.push(H2("G. Model Comparison"));
body.push(P("**Main result:** without balancing, all models give similar results. Table 8 and Fig. 9 compare the models. The new features helped: the CV AUC increased from 0.653 to 0.696, and the test AUC from 0.729 to 0.751. The models without balancing have test AUCs between 0.741 and 0.758. This range is smaller than the CV standard deviation (0.08–0.10), so these differences are not important. The test AUCs are about 0.05 higher than the CV AUCs; this is also within one CV standard deviation and comes from the small test set (98 students). The PCA model has the highest accuracy (0.786) only because it rarely predicts “fail” (specificity 0.970). Ridge, lasso and elastic net chose small penalties and had the same CV AUC (about 0.70) as the full model. In Table VIII, lasso is tuned for the highest CV AUC and chose a very small penalty (λ = 0.001), so it keeps almost all features; Table VI used the stricter λ1se rule, which kept only failures_c. Because the penalties are so small, the engineered logistic model, lasso and elastic net give the same test predictions at the 0.5 cut-off. The predictors were not strongly correlated and there were about 13 students per parameter, so there was little overfitting to fix. We chose the stepwise model as the best simple model: its test AUC (0.748) is close to ridge (0.758), it uses half of the parameters, and it has the lowest AIC."));
body.push(P("**Main result:** balancing almost doubled the number of failing students found. Without balancing, the models find only 34–41% of the failing students. With balancing inside the CV folds, Logistic + SMOTE found 71.9% (F1 0.657, κ 0.469). The cost-sensitive elastic net had the highest AUC (0.768), with sensitivity 0.688 and specificity 0.773. The AUC did not change much, because balancing mainly moves the cut-off point and does not change the order of the students by risk. ROSE was the worst (AUC 0.681), because its random noise creates unrealistic students when many variables are yes/no. There are only 32 failing students in the test set, so one student changes the sensitivity by 3.1 points. Small differences should not be over-interpreted. We chose the cost-sensitive elastic net as the final model: it had the highest CV AUC (0.699) and test AUC (0.768), and it does not need made-up students, which ROSE showed can be unrealistic. Logistic + SMOTE was slightly better on accuracy, κ, sensitivity and F1, but the difference is only one student (23 vs. 22 of the 32 failing students)."));
const perfRows = perf.map((r) => [r.Model.replace("Logistic - all raw features", "Logit: raw").replace("Logistic - all engineered", "Logit: engineered").replace("Logistic - stepwise AIC", "Logit: stepwise").replace("Logistic - PCA (80% var)", "Logit: PCA").replace("Logistic + ", "Logit + ").replace("Elastic Net", "EN").replace("cost-sensitive", "cost-sens."),
  f3(r.CV_AUC), f3(r.Accuracy), f3(r.Kappa), f3(r.Sensitivity), f3(r.Specificity), f3(r.Precision), f3(r.F1), f3(r.BalAcc), f3(r.AUC)]);
body.push(...table("Cross-validated (training) and test-set performance; positive class = fail", ["Model", "CV AUC", "Acc.", "κ", "Sens.", "Spec.", "Prec.", "F1", "Bal. Acc.", "Test AUC"],
  perfRows, [1260, 420, 420, 420, 420, 420, 420, 420, 420, 420], { size: 14 }));
body.push(...figure("fig9_roc_path.png", "(a) ROC curves of selected models on the test set; (b) elastic-net coefficients as the penalty changes (dashed line = penalty chosen by CV; nine key coefficients are labelled, the rest are grey).", 3.4));

body.push(H2("H. Interpretation of Coefficients"));
body.push(P("**Main result:** the coefficients agree with the EDA and make sense. Table 9 shows the stepwise model as odds ratios for failing (the reference groups are girls, mother at home and no support). It also shows the same model averaged over the five filled datasets (Rubin’s rules) and the elastic-net coefficients. All three give the same directions. Each past failure (failures_c, coded 0, 1, 2) multiplies the odds of failing by 2.8 (95% CI 1.7–4.5). This is the strongest and most stable effect. Each step on the going-out scale increases the odds by 46%. Going out was not significant alone in Table 5 (p = 0.16), but it becomes significant when past failures and the other factors are held fixed. Better family relations decrease the odds (OR 0.72). Children of mothers who work in health or services have lower odds than children of mothers at home (OR 0.24 and 0.36). School support has OR 3.1. This does not mean that support is bad: schools give support to students who already have problems (reverse causation). Zero absences (OR 7.6) mostly shows the students who left. For the other students, more absences increase the risk (OR 1.54 per log unit). The effects of sex and age are not significant, but they have the same direction as in the EDA. After averaging over the five datasets, the effects of services, famrel and log_abs are no longer significant (p = 0.13, 0.08, 0.09), so we should be careful with them. The p-values in Table IX come after stepwise selection on the same training data, so they are a little optimistic; this is one more reason to check them with pooling and with the elastic net. ~higher~ keeps a protective sign in the elastic net (−0.16)."));
const coefMap = Object.fromEntries(rc.map((r) => [r[""], r]));
body.push(...table("Final stepwise logistic model (odds of failing) and coefficients of the unweighted elastic net (all predictors, including 0/1 dummies, standardized)", ["Term", "OR (95% CI)", "p", "Pooled OR (p)", "EN β (std)"],
  coefs.filter((r) => r.term !== "(Intercept)").map((r) => [({sexM:"Male (vs F)",Mjobhealth:"Mjob: health",Mjobother:"Mjob: other",Mjobservices:"Mjob: services",Mjobteacher:"Mjob: teacher",schoolsupyes:"School support",age:"Age (year)",failures_c:"Failures (each)",famrel:"Family relations",goout:"Going out",log_abs:"log(1+absences)",zero_abs:"Zero absences"})[r.term] || r.term, `${Number(r.OR).toFixed(2)} (${Number(r.lo).toFixed(2)}–${Number(r.hi).toFixed(2)})`, pf(r.p),
    `${Number(r.pooled_OR).toFixed(2)} (${pf(r.pooled_p)})`, coefMap[r.term] ? Number(coefMap[r.term]["Elastic Net"]).toFixed(2) : "–"]),
  [1250, 1350, 650, 1150, 640], { size: 16 }));

// ---- IV. Conclusion
body.push(H1("Conclusion"));
body.push(P("**Can we predict which students will fail using only background information?** Yes, but not perfectly. We tested the final model (cost-sensitive elastic net) on 98 new students, and 32 of them failed. The model marked 37 students as at risk. 22 of them really failed, and 15 were false alarms. The model missed 10 of the 32 failing students. So the model finds about 7 out of 10 failing students, and about 6 out of 10 marked students really fail. It ranks students by risk much better than chance (AUC 0.77), but it is not perfect."));
body.push(P("**Who is at risk?** The data show a clear picture of a student who may fail mathematics. The strongest sign is failing a class before: each past failure almost triples the odds of failing (OR 2.8). Students who go out with friends a lot (OR 1.46 per step), who have weak family relations, who already get extra school support, or who do not want to go to university (OR 4.1 in the EDA; in the elastic net, wanting to go to university has a protective coefficient of −0.16) are also more at risk. Students with zero absences are a special group: most of them left school during the year. Students whose mother works in health and students with good family relations have the lowest risk."));
body.push(P("**What does not matter?** Address, travel time, study time, free time, health and alcohol use had no clear relation with failing when the other factors were known. Boys and older students showed a direction, but these effects were not certain."));
body.push(P("**What does this mean for a school?** A school can use this model at the start of the year, before any grades, as a first check. Teachers can look at the marked students and help them early, starting with students who failed before. A false alarm costs little (some extra help for a student who would pass), but a missed student may fail. So it is more important to find failing students than to avoid false alarms. This is why we chose a balanced model. The models without balancing were more accurate but found only about 4 out of 10 failing students."));
body.push(P("**Limits.** Background information alone cannot predict failing perfectly; when first-term grades are known, prediction is much better. The data come from 395 students in two Portuguese schools, so the results show relations, not causes, and they should be checked in other schools. The test set is small (one student changes sensitivity by about 3 points), and the missing values in this project were created by us."));
body.push(H1("AI Tool Usage Statement"));
body.push(P("[Edit before submission so that it states your actual use.] Claude (Anthropic) was used as a coding and writing assistant: to draft and debug the R scripts, to suggest the structure of this report and to proof-read the text. All analysis choices, outputs and interpretations were checked by the author, who takes responsibility for the content."));
body.push(H1("Reproducibility"));
body.push(P("All code (R 4.3; mice, VIM, vcd, caret, glmnet, themis, ROSE, Rtsne, uwot), the data with missing values, the figures and an interactive plot are in the project’s GitHub repository [link]. The full analysis runs with one command, Rscript R/run_all.R (seed 411)."));
body.push(new Paragraph({ children: [new TextRun({ text: "References", font: FONT, size: 24 })], alignment: AlignmentType.CENTER, spacing: { before: 160, after: 60 } }));
const refs = [
  "P. Cortez and A. Silva, “Using data mining to predict secondary school student performance,” in Proc. 5th Future Business Technology Conf. (FUBUTEC), Porto, Portugal, 2008, pp. 5–12.",
  "P. Cortez, “Student Performance,” UCI Machine Learning Repository, 2008. doi: 10.24432/C5TG7T.",
  "R. J. A. Little, “A test of missing completely at random for multivariate data with missing values,” J. Amer. Statist. Assoc., vol. 83, no. 404, pp. 1198–1202, 1988.",
  "S. van Buuren and K. Groothuis-Oudshoorn, “mice: Multivariate imputation by chained equations in R,” J. Statist. Softw., vol. 45, no. 3, pp. 1–67, 2011.",
  "J. Friedman, T. Hastie, and R. Tibshirani, “Regularization paths for generalized linear models via coordinate descent,” J. Statist. Softw., vol. 33, no. 1, pp. 1–22, 2010.",
  "N. V. Chawla, K. W. Bowyer, L. O. Hall, and W. P. Kegelmeyer, “SMOTE: Synthetic minority over-sampling technique,” J. Artif. Intell. Res., vol. 16, pp. 321–357, 2002.",
  "G. Menardi and N. Torelli, “Training and assessing classification rules with imbalanced data,” Data Min. Knowl. Discov., vol. 28, no. 1, pp. 92–122, 2014.",
  "M. Kuhn, “Building predictive models in R using the caret package,” J. Statist. Softw., vol. 28, no. 5, pp. 1–26, 2008.",
  "G. E. P. Box and P. W. Tidwell, “Transformation of the independent variables,” Technometrics, vol. 4, no. 4, pp. 531–550, 1962.",
  "D. W. Hosmer, S. Lemeshow, and R. X. Sturdivant, Applied Logistic Regression, 3rd ed. Hoboken, NJ, USA: Wiley, 2013.",
  "L. van der Maaten and G. Hinton, “Visualizing data using t-SNE,” J. Mach. Learn. Res., vol. 9, pp. 2579–2605, 2008.",
  "L. McInnes, J. Healy, and J. Melville, “UMAP: Uniform manifold approximation and projection for dimension reduction,” arXiv:1802.03426, 2018.",
  "STAT 411 Lecture Notes 1–8 (Introduction, EDA, Preprocessing, Missing Data, Feature Selection, Dimension Reduction, Regularization, Categorical Data Analysis), METU, 2026.",
];
refs.forEach((r, i) => body.push(new Paragraph({ children: runs(`[${i + 1}] ${r}`, { size: 16 }), indent: { left: 360, hanging: 360 }, alignment: AlignmentType.JUSTIFIED, spacing: { after: 20 } })));

// ======================= LAYOUT =======================
// Body is two-column; wide figures/tables break out into single-column continuous sections.
// Each wide item is placed after a chosen paragraph marker in the body.
const sections = [];
const sec = (children, cols, first) => ({ properties: { type: first ? undefined : SectionType.CONTINUOUS, page: PAGE,
  column: cols === 2 ? { count: 2, space: COLSP, equalWidth: true } : { count: 1 } },
  footers: { default: new Footer({ children: [new Paragraph({ alignment: AlignmentType.CENTER, children: [new TextRun({ children: [PageNumber.CURRENT], font: FONT, size: 18 })] })] }) },
  children });
sections.push(sec(title, 1, true));
let cur = [];
for (const el of body) {
  if (el && el.wide) { if (cur.length) sections.push(sec(cur, 2)); sections.push(sec(Array.isArray(el.wide) ? el.wide : [el.wide], 1)); cur = []; }
  else cur.push(el);
}
if (cur.length) sections.push(sec(cur, 2));
const doc = new Document({
  styles: { default: { document: { run: { font: FONT, size: 24 } } } },
  sections,
});
Packer.toBuffer(doc).then((buf) => {
  const out = path.join(ROOT, "report", "STAT411_Term_Project_Report.docx");
  fs.writeFileSync(out, buf); console.log("written", out);
});
