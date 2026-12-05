#' ---
#' title: "Evaluating Changes in Balance Performance During Photobiomodulation Treatment"
#' author: "Leslie Hazel"
#' date: "December 2026"
#' output:
#'   html_document:
#'     toc: true
#'     toc_float: true
#'     theme: flatly
#'     self_contained: true
#' ---
#' 
## ----setup, include=FALSE-----------------------------
knitr::opts_chunk$set(echo = FALSE, warning = FALSE, message = FALSE,
  fig.width = 8, fig.height = 4.5, fig.align = "center",
  out.width = "100%", dpi = 150, cache = FALSE)
library(tidyverse)

# Aggregate snapshot from the verified private analysis; no patient records.
# Rounded values are used where full precision was not supplied.
balance_summary <- tibble(Sample_Size = 139L, Mean_Initial = 220.5,
  Mean_Final = 185.2, SD_Initial = 114, SD_Final = 87,
  Mean_Improvement = 35.31655, SD_Improvement = 76.8)
statistical_results <- tibble(Mean_Improvement = 35.31655,
  CI_Lower = 22.43643, CI_Upper = 48.19667, T_Statistic = 5.4217,
  Degrees_of_Freedom = 138, P_Value = 2.564e-7,
  Effect_Size = 0.4598585, Percent_Improvement = 16.0184)
gender_results <- tibble(Gender = c("Female", "Male"),
  Sample_Size = c(75L, 64L), Mean_Improvement = c(24.93333, 47.48438),
  SD_Improvement = c(73.5, 79.3))
outcome_results <- tibble(Outcome = c("Improved", "Worsened"),
  Count = c(103L, 36L)) %>% mutate(Percentage = 100 * Count / sum(Count))
model_results <- tibble(Model = c("Model 1", "Model 2", "Model 3"),
  AIC = c(1603.280, 1532.573, 1528.747),
  R_Squared = c(.0216, .420, .4825), Adjusted_R_Squared = c(.0144, .412, .4506))
stopifnot(sum(outcome_results$Count) == balance_summary$Sample_Size,
          sum(gender_results$Sample_Size) == balance_summary$Sample_Size,
          abs(sum(outcome_results$Percentage) - 100) < 1e-8)

navy <- "#24465F"
teal <- "#368B87"
terracotta <- "#C47C60"
website_theme <- theme_minimal(base_size = 14) +
  theme(plot.title = element_text(face = "bold", color = navy),
        plot.subtitle = element_text(size = 11, color = "gray40"),
        axis.title = element_text(face = "bold"),
        panel.grid.minor = element_blank(),
        panel.grid.major.x = element_blank(),
        legend.position = "bottom",
        plot.background = element_rect(fill = "white", color = NA),
        plot.caption = element_text(hjust = 0, color = "gray40"))

# Figure 1: Overall balance performance
balance_plot <- tibble(
  Stage = factor(c("Baseline", "Post-baseline"),
                 levels = c("Baseline", "Post-baseline")),
  Mean = c(balance_summary$Mean_Initial, balance_summary$Mean_Final)
) %>%
  ggplot(aes(Stage, Mean, fill = Stage)) +
  geom_col(width = 0.55) +
  geom_text(aes(label = round(Mean, 1)), vjust = -0.5) +
  scale_fill_manual(values = c("Baseline" = navy, "Post-baseline" = teal)) +
  scale_y_continuous(expand = expansion(mult = c(0, 0.15))) +
  labs(title = "Balance Performance During PBM Treatment",
       subtitle = "Lower CTSIB scores indicate better balance",
       x = NULL, y = "Mean CTSIB score",
       caption = paste(balance_summary$Sample_Size, "paired assessments")) +
  website_theme + theme(legend.position = "none")

# Figure 2: Patient outcomes
outcome_plot <- outcome_results %>%
  mutate(Outcome = factor(Outcome, levels = c("Improved", "Worsened", "No Change"))) %>%
  ggplot(aes(Outcome, Percentage, fill = Outcome)) +
  geom_col(width = 0.6) +
  geom_text(aes(label = sprintf("%.1f%% (n = %d)", Percentage, Count)), vjust = -0.5) +
  scale_fill_manual(values = c("Improved" = teal, "Worsened" = terracotta, "No Change" = "gray60")) +
  scale_y_continuous(breaks = seq(0, 100, 25), limits = c(0, 100), expand = expansion(mult = c(0, 0.05))) +
  labs(title = "Patient Balance Outcomes", subtitle = "Change from baseline", x = NULL, y = "Patients (%)", caption = "Improvement means any reduction in CTSIB score.") +
  website_theme + theme(legend.position = "none")

# Figure 3: Mean paired improvement and 95% confidence interval
improvement_plot <- statistical_results %>%
  ggplot(aes(x = "All patients", y = Mean_Improvement)) +
  geom_hline(yintercept = 0, linetype = "dashed", color = "gray50") +
  geom_errorbar(aes(ymin = CI_Lower, ymax = CI_Upper), width = 0.15, color = teal) +
  geom_point(size = 4, color = navy) +
  expand_limits(y = 0) +
  coord_flip() +
  labs(title = "Mean Paired Improvement", subtitle = sprintf("Mean improvement: %.1f points (95%% CI: %.1f to %.1f)", statistical_results$Mean_Improvement, statistical_results$CI_Lower, statistical_results$CI_Upper),
       x = NULL, y = "Improvement in CTSIB score", caption = "95% paired t confidence interval; positive values indicate improvement.") +
  website_theme + theme(panel.grid.major.y = element_blank())

# Figure 4: Unadjusted mean improvement by gender
# Confidence intervals use the t distribution within each group.
gender_plot <- gender_results %>%
  mutate(SE = SD_Improvement / sqrt(Sample_Size),
         Margin = qt(0.975, df = Sample_Size - 1) * SE,
         Lower = Mean_Improvement - Margin,
         Upper = Mean_Improvement + Margin) %>%
  ggplot(aes(Gender, Mean_Improvement)) +
  geom_hline(yintercept = 0, linetype = "dashed", color = "gray50") +
  geom_errorbar(aes(ymin = Lower, ymax = Upper), width = 0.15, color = teal) +
  geom_point(size = 4, color = navy) +
  coord_flip() +
  geom_text(aes(label = round(Mean_Improvement, 1)), vjust = -1.5, color = navy, size = 4) +
  labs(title = "Mean Improvement by Gender", subtitle = "Unadjusted comparison between groups", x = NULL, y = "Improvement in CTSIB score",
       caption = "Approximate 95% group mean intervals (rounded SDs).") +
  website_theme + theme(panel.grid.major.y = element_blank())

# Figure 5: Model comparison
model_plot <- model_results %>%
  mutate(Model = factor(Model, levels = c("Model 1", "Model 2", "Model 3"))) %>%
  select(Model, R_Squared, Adjusted_R_Squared) %>%
  pivot_longer(-Model, names_to = "Metric", values_to = "Value") %>%
  mutate(Metric = recode(Metric, R_Squared = "R-squared", Adjusted_R_Squared = "Adjusted R-squared")) %>%
  ggplot(aes(Model, Value, fill = Metric)) +
  geom_col(position = position_dodge(width = 0.75), width = 0.65) +
  scale_fill_manual(values = c("R-squared" = navy, "Adjusted R-squared" = teal)) +
  scale_y_continuous(labels = scales::label_percent(), expand = expansion(mult = c(0, 0.1))) +
  labs(title = "Regression Model Comparison", x = NULL, y = "Explained variation", fill = NULL,
       caption = "Model 1: gender; Model 2: + initial score; Model 3: + age group") +
  website_theme



#' 
#' <style>
#' body { color: #263746; line-height: 1.65; }
#' h1, h2, h3 { color: #24465F; }
#' h2 { border-bottom: 1px solid #dce5e8; padding-bottom: .35em; margin-top: 1.5em; }
#' .metric-grid { display: flex; flex-wrap: wrap; gap: 12px; margin: 20px 0; }
#' .metric { flex: 1 1 145px; border: 1px solid #dce5e8; border-top: 4px solid #368B87; padding: 15px; border-radius: 5px; }
#' .metric strong { display: block; font-size: 28px; color: #24465F; }
#' </style>
#' 
#' **BIOL 3100 | Final research project**
#' 
#' *Private working draft — aggregate disclosure approval is required before publication.*
#' 
#' ## Abstract
#' 
#' This project evaluated changes in balance performance between baseline and post-baseline assessments during photobiomodulation (PBM) treatment. Among 139 patients with paired assessments, mean Clinical Test of Sensory Interaction on Balance (CTSIB) scores decreased from 220.5 to 185.2. The mean paired improvement was 35.3 points (95% confidence interval [CI]: 22.4–48.2; paired t-test, p = 2.56 × 10^-7). Overall, 74.1% of patients had lower scores at follow-up. Exploratory regression indicated associations with baseline score and age group, but not with recorded gender after adjustment. These findings describe observed changes during treatment and do not establish a causal treatment effect.
#' 
#' <div class="metric-grid">
#' <div class="metric"><strong>139</strong>Paired patients</div>
#' <div class="metric"><strong>74.1%</strong>Improved scores</div>
#' <div class="metric"><strong>16.0%</strong>Reduction in group mean</div>
#' </div>
#' 
#' ## Introduction
#' 
#' Balance depends on the integration of visual, vestibular and somatosensory information. Disruption of these systems, including following concussion, can impair postural stability and everyday function. The CTSIB evaluates balance under differing sensory conditions (Shumway-Cook & Horak, 1986). In this dataset, higher total scores represent greater movement during testing, and lower scores indicate better measured balance performance.
#' 
#' Photobiomodulation uses light to influence biological processes. Proposed mechanisms include changes in mitochondrial signaling, cellular metabolism and redox signaling (de Freitas & Hamblin, 2016). These mechanisms provide a rationale for studying PBM, but do not establish that it improves balance in this patient population. Examining paired assessments can help characterize changes and identify factors associated with those changes.
#' 
#' ## Research questions and hypotheses
#' 
#' 1. Do balance scores change between baseline and post-baseline assessments? The null hypothesis is that the mean paired difference equals zero; the two-sided alternative is that it differs from zero.
#' 2. What proportion of patients show a reduction in CTSIB scores?
#' 3. Are recorded gender, initial balance score and age group associated with improvement? These analyses are exploratory.
#' 
#' ## Materials and methods
#' 
#' ### Study sample and data preparation
#' 
#' The analysis used existing clinical assessment records. Records without valid identifiers, assessment types, dates or finite nonnegative total scores were removed, and duplicate records were consolidated. The latest baseline and latest post-baseline assessment were selected for each patient. Conflicting same-date endpoint records and pairs without a strictly later post-baseline date were excluded under the implemented rules. Only patients with both assessments were retained. The resulting dataset contained 139 unique patients with no missing values in the retained analysis variables. Direct identifiers and exact dates were not included in the final analysis table; the patient-level table remains confidential.
#' 
#' Age at baseline was grouped into seven categories. The source field `Sex` was labeled `Gender` in the analysis; its collection definition has not been confirmed. The clinical population, PBM device, wavelength, dose, treatment schedule, CTSIB equipment and units, control group status, exclusion counts and supervisor approval of endpoint rules remain to be confirmed. Concussion is background context, not a confirmed inclusion criterion.
#' 
#' ### Outcome definition
#' 
#' Improvement was calculated as baseline CTSIB score minus post-baseline CTSIB score. Positive values indicate lower follow-up scores, negative values indicate higher follow-up scores, and zero indicates no change. This definition does not establish clinically meaningful recovery.
#' 
#' ### Statistical analysis
#' 
#' A two-sided paired t-test assessed mean within-patient change. Cohen's paired effect size (d_z) was calculated as mean improvement divided by the standard deviation of paired differences. A Wilcoxon signed-rank test provided a complementary rank-based analysis. A Welch two-sample t-test compared mean improvement between recorded gender groups.
#' 
#' Three nested linear regression models predicted improvement: Model 1 included gender, Model 2 added initial score, and Model 3 added age group. Models were compared using AIC, R-squared, adjusted R-squared and nested F-tests. Residual plots, Q-Q plots and Cook's distance were examined privately. HC3 heteroskedasticity-consistent standard errors and robust Wald F-tests were used to assess predictors. A sensitivity model temporarily omitted the observation with the largest Cook's distance; the primary model retained all patients.
#' 
#' ## Results
#' 
#' ### Overall balance performance
#' 
## ----figure-balance-----------------------------------
balance_plot

#' 
#' Mean CTSIB scores decreased from 220.5 to 185.2, a 16.0% reduction in the group mean. This percentage is not the mean of individual percentage improvements.
#' 
## ----figure-outcomes----------------------------------
outcome_plot

#' 
#' Of 139 patients, 103 (74.1%) improved and 36 (25.9%) worsened; none had exactly unchanged scores. Improvement was not universal.
#' 
## ----figure-paired, fig.height=2.8--------------------
improvement_plot

#' 
#' The mean paired improvement was 35.3 points (SD approximately 76.8; 95% CI 22.4–48.2). The paired t-test was significant, t(138) = 5.42, p = 2.564 × 10^-7, with Cohen's d_z = 0.46. Median improvement was 27 points (IQR = 60.5). The Wilcoxon signed-rank test also indicated a difference (V = 7942, p = 9.891 × 10^-11). This rank-based test is complementary and does not directly test the same mean-difference estimand.
#' 
#' ### Improvement by recorded gender
#' 
## ----figure-gender, fig.height=3.5--------------------
gender_plot

#' 
#' Male patients (n = 64) had a mean improvement of 47.5 points, compared with 24.9 points among female patients (n = 75). The unadjusted Welch test did not establish a difference (t = -1.73, df = 129.84, p = 0.08642; female-minus-male 95% CI: -48.37 to 3.27). After adjustment, the estimated male-minus-female difference was 0.93 points (HC3 p = 0.920).
#' 
#' ### Regression model comparison
#' 
## ----figure-model-------------------------------------
model_plot

#' 
## ----table-model--------------------------------------
model_results %>% mutate(Delta_AIC = AIC - min(AIC)) %>%
  knitr::kable(digits = 3, col.names = c("Model", "AIC", "R-squared", "Adjusted R-squared", "Delta AIC"),
               caption = "Comparison of the three candidate regression models")

#' 
#' Model 3 had the lowest AIC among these candidates and explained 48.25% of the observed variation in improvement (adjusted R-squared = 45.06%). Adding age group improved fit (ordinary nested F(6, 130) = 2.61, p = 0.02006). This is an in-sample comparison, not evidence of predictive performance on new patients or proof that the full model is optimal among all possible models.
#' 
#' ### Robust regression inference
#' 
## ----table-robust-------------------------------------
tibble(Predictor = c("Recorded gender", "Initial CTSIB score", "Age group (overall)"),
       Ordinary_p = c("0.92665", "< 2e-16", "0.02006"),
       HC3_p = c("0.91965", "1.346e-14", "0.003264")) %>%
  knitr::kable(col.names = c("Predictor", "Ordinary p-value", "HC3 robust p-value"),
               caption = "Predictor tests in the full model")

#' 
#' Initial score was positively associated with improvement (coefficient = 0.489; HC3 SE = 0.056; p = 1.346 × 10^-14). Age group was associated with improvement overall (robust F(6, 130) = 3.469, p = 0.003264). Gender was not significantly associated after adjustment. Individual age-group estimates are not displayed because some groups are small and individual comparisons are exploratory.
#' 
#' ### Diagnostics and sensitivity analysis
#' 
#' Residual diagnostics suggested unequal variance, departures from normality and possible nonlinearity. Nine observations exceeded the Cook's distance screening threshold of 4/n, and two had absolute standardized residuals above three. The primary model retained all observations. Temporarily omitting the most influential observation increased R-squared from 0.483 to 0.543; the overall age association remained significant (ordinary p = 0.02384), and gender remained nonsignificant (p = 0.70209). One individual age contrast was sensitive to this omission. This check does not establish robustness to all influential observations.
#' 
#' ## Discussion
#' 
#' The paired results show lower balance scores on average during the observed treatment period. Most patients improved, but approximately one quarter worsened. The significant paired and rank-based tests support an observed change, while the confidence interval quantifies uncertainty in the mean improvement. Clinical significance cannot be determined without an established meaningful-change threshold for this measure.
#' 
#' The apparent unadjusted gender difference became much smaller after accounting for initial score and age group. Age group showed an overall exploratory association. Initial score was the strongest statistical predictor, but it is also part of the improvement calculation itself. Mathematical coupling and regression to the mean may therefore explain part of this relationship; it should not be interpreted as evidence that patients with worse initial scores biologically respond better to PBM.
#' 
#' ### Limitations
#' 
#' Although the paired analysis demonstrated a statistically significant improvement in balance performance, these findings do not establish a causal relationship between photobiomodulation (PBM) treatment and improved balance. The treatment methods used are proprietary; therefore, specific treatment protocols, parameters, and procedures are not available for disclosure in this paper. This limits the reproducibility of the study and the ability to evaluate the relationship between treatment exposure and patient outcomes.
#' 
#' Other factors, including concurrent treatments, natural recovery over time, practice effects, and assessment timing, may have contributed to the observed improvements. The absence of an established comparison group in this analysis also limits causal interpretation. Additionally, the selection of patients with available paired assessments may introduce selection bias, while small age groups and multiple comparisons limit the interpretation of demographic differences.
#' 
#' Although HC3 robust standard errors were used to account for unequal error variance, this method does not address potential confounding, nonlinearity, dependence, or measurement error. The sensitivity analysis was also limited to the removal of a single influential observation.
#' 
#' Future research should incorporate appropriate comparison groups, standardized assessment intervals, and clinically validated measures of improvement to better understand the relationship between PBM treatment and balance recovery in patients with concussions.
#' 
#' ## Conclusion
#' 
#' In this paired sample, mean CTSIB scores decreased by 35.3 points and 74.1% of patients showed lower scores during the observed PBM treatment period. Exploratory models identified associations with initial score and age group, while evidence for an independent gender association was insufficient. These findings motivate further investigation but do not demonstrate treatment efficacy.
#' 
#' ## Data availability and reproducibility
#' 
#' This self-contained draft recreates five figures and summary tables from a manually entered aggregate snapshot of the private analysis. Some descriptive values and group standard deviations are rounded, so group confidence intervals are approximate. It does not independently refit the clinical models or require the original spreadsheet. The original analysis remains private; full reproduction requires authorized access to the clinical data. No patient-level records, identifiers, exact dates or individual trajectories are embedded. Before public release, obtain approval for all displayed aggregate values and replace the snapshot with approved exports if required.
#' 
#' ## References
#' 
#' Shumway-Cook, A., & Horak, F. B. (1986). Assessing the influence of sensory interaction on balance: Suggestion from the field. *Physical Therapy, 66*(10), 1548–1550. <https://doi.org/10.1093/ptj/66.10.1548>
#' 
#' de Freitas, L. F., & Hamblin, M. R. (2016). Proposed mechanisms of photobiomodulation or low-level light therapy. *IEEE Journal of Selected Topics in Quantum Electronics, 22*(3). <https://doi.org/10.1109/JSTQE.2016.2561201>
#' 
#' MacKinnon, J. G., & White, H. (1985). Some heteroskedasticity-consistent covariance matrix estimators with improved finite sample properties. *Journal of Econometrics, 29*(3), 305–325. <https://doi.org/10.1016/0304-4076(85)90158-7>
#' 
#' *Reference details should be checked against the original publications before submission; equipment-specific and population-specific references remain to be added once confirmed.*
