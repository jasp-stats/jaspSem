# jaspSem Changelog

> **HOW TO READ AND UPDATE THIS CHANGELOG:**
> 
> This document follows a modified [Keep a Changelog](https://keepachangelog.com/) format adapted for the R/JASP ecosystem. Releases are listed in reverse chronological order (newest first).
> As an example see [jaspModuleTemplate](https://github.com/jasp-stats/jaspModuleTemplate/blob/master/NEWS.md)
> * **Adding New Changes (For Contributors):** All new commits should be logged at the very top of the file under the `# jaspSem (development version)` header. Place your bullet point under the appropriate category (`## Added`, `## Fixed`, etc.). 
> * **Issue References:** Please reference the relevant GitHub Issue (if any) at the end of your line (e.g., `([Issue #19](https://github.com/jasp-stats/jaspSem/issues/19)`). 
> * **Format Categories:**
>   * **Added:** New features, analyses, or options.
>   * **Changed:** Updates to default configurations, existing behaviour, or dependencies.
>   * **Fixed:** Bug fixes.
>   * **Deprecated / Removed:** Removed features or legacy code.


---

# jaspSem (development version)

## Added
* The MNLFA **Global Invariance Fit** table shows one model per row by default. Select **Transpose fit table** to show one model per column.
* MNLFA: models are now estimated with the MoFIA package (marginal maximum likelihood with adaptive quadrature) instead of OpenMx/mxsem. The results are shown in the **Global Invariance Fit** table, the **Parameter Estimates** tables and the **Parameter Plots**.
* MNLFA: ordinal indicators (binary or ordered categories) are supported; **Categorical indicator link** chooses Logit (default) or Probit. For Linear or Log-linear spacing, the **Threshold spacing** tab in Moderation Options lets you choose which moderators affect the gaps between thresholds.
* MNLFA: **Standard errors** (Estimation Options): Huber-White sandwich (default), Huber-White sandwich (reduced information), or Standard (from the inverse observed information). If the reduced information matrix of a model is not positive definite, that model shows its estimates without standard errors, confidence intervals, p-values or scaled tests, and a footnote gives the reason and points to the default standard errors.
* MNLFA: **Save factor scores to data** adds one column per factor with the scores of the chosen **Model** (name: **Column name prefix**, default `FS_`, followed by the factor title). Cases excluded from the analysis get empty cells. Scores are written only for a converged model. **Method**: EAP (default) scores include the moderated factor means and variances; WLE scores (Warm's weighted likelihood estimates) use only the responses and the moderated indicator parameters, and are available when each indicator loads on one factor. **Also save standard errors** adds the standard error of each score (column name of the score followed by `_SE`): the posterior standard deviation for EAP, 1/√I for WLE; neither includes the uncertainty of the parameter estimates.
* MNLFA: **Show syntax** shows, for each fitted model, R code for the MoFIA package that reproduces the fit from the original data, including the exclusions, coding and preprocessing.
* MNLFA: **Parameter Plots** show each moderated parameter as a function of the moderators, with confidence bands for the chosen standard errors. Ordinal indicators are plotted as effective thresholds, one line per threshold. An interaction term chosen as Moderator 1 is plotted with its first moderator on the x-axis and lines for the second.
* MNLFA: with several moderators, a loading or an intercept (thresholds) can be moderated by single moderators (boxes next to **Include**). Squares and cubes follow their moderator; an interaction applies to an indicator only if both of its moderators are ticked.
* MNLFA: new notes under the tables, always shown: cases excluded because of a missing moderator value or no observed indicator; how the moderators are coded; the quadrature (nodes and refits); fits that did not converge, ended at a saddle point or have a singular information matrix; identification warnings and errors checked before fitting; the reason when a test cannot be computed. **Show warnings** lists the remaining MoFIA and JASP warnings per model.
* MNLFA: notes on single parameters, always shown. Separation (a threshold shift without a finite estimate): its estimate is shown without standard error, test or interval. Heywood case (a residual variance practically 0; once MoFIA reports the parameters concerned): the same. Large threshold shift (that may diverge): inference is kept, with a note. The notes mark affected rows in the parameter tables. The plots show no band where such a parameter enters, and the fit table names the models and parameters concerned, also under the comparisons. A singular fit is explained by a Heywood case or by separation where these occur, and a moderator coded far from 0 is named. A factor with only two indicators gets a translated identification error or warning. When the 2010 scaled test is used, its note gives the larger model's scaling factors at both estimates.
* MIMIC: residual variances and predictor covariances tables ([PR #365](https://github.com/jasp-stats/jaspSem/pull/365))
* MIMIC: option to freely estimate exogenous predictor variances and covariances (`fixed.x`) ([PR #365](https://github.com/jasp-stats/jaspSem/pull/365), [#4120](https://github.com/jasp-stats/jasp-issues/issues/4120))
* All analyses: added contextual help text to all output tables, containers, and QML controls ([PR #360](https://github.com/jasp-stats/jaspSem/pull/360))

## Fixed
* SEM now reports omega total and omega hierarchical for each second-order factor. Since the update to semTools 0.5-8, the Reliability table could omit these factors and count only the higher-order contribution to each subscale. Subscale omega again includes the common variance specific to that subscale ([#4777](https://github.com/jasp-stats/jasp-issues/issues/4777)).
* SEM now uses the bootstrap draws for unstandardized indirect, total and user-defined effect standard errors, including models with binary ordinal mediators. Previously these could retain the original standard error or show zero. The selected seed now controls the resamples. Estimates remain available if bias-corrected intervals fail. Model Fit reports failed bootstrap samples and explains how to handle missing data with ordered outcomes ([#4001](https://github.com/jasp-stats/jasp-issues/issues/4001)).
* MIMIC models with a binary nominal predictor could fail to converge when no predictor covariances were specified. These predictors now use 0/1 coding, with the first level as the reference ([#4733](https://github.com/jasp-stats/jasp-issues/issues/4733)).
* Mediation analysis now shows the underlying lavaan error when estimation fails ([#4296](https://github.com/jasp-stats/jasp-issues/issues/4296)). A footnote explains when lavaan uses two-stage estimation for missing values with GLS, WLS or ULS.
* The transposed MNLFA **Global Invariance Fit** table now leaves the header above the fit measures blank.
* MNLFA now keeps the Scalar and Strict equivalence note when spacing settings differ only for items with two observed categories. The Invariance Tests help clarifies that an anchor's average threshold stays fixed even when the gaps vary.
* Structural Equation Modeling with a variance-covariance matrix as input used the wrong rows of the matrix unless the model contained the first variables of the matrix, which gave wrong results without an error. Data that is not a square, symmetric matrix now gives an error.
* SEM: sampling weights dropdown now only offers scale variables, and negative or missing weights give a clear error.
* MNLFA: unmoderated residual variances (Strict and Custom models) are displayed on the variance scale; they were shown exponentiated.
* MNLFA: missing moderator values no longer stop the analysis: those cases are excluded and a note says how many.
* MNLFA: moderator names that contain ":" no longer stop the analysis when an interaction term is included.
* MNLFA: moderation choices are kept when a factor is renamed, an indicator is added or removed, or the moderators are reordered; when the first indicator of a factor changes, its loading and intercept boxes follow the new default anchor. An indicator removed and assigned again in the same session gets its last choices back.
* SEM: indirect effects table showed encoded column names instead of variable names in path models ([#4219](https://github.com/jasp-stats/jasp-issues/issues/4219))
* SEM: path plot for simple regression model across SEM, MIMIC, LGCM, and Mediation Analysis ([PR #365](https://github.com/jasp-stats/jaspSem/pull/365), [#4109](https://github.com/jasp-stats/jasp-issues/issues/4109))
* SEM: AVE and CR values regression ([PR #365](https://github.com/jasp-stats/jaspSem/pull/365), [#4201](https://github.com/jasp-stats/jasp-issues/issues/4201))
* PLSSEM: fixed untranslated column headers ([PR #360](https://github.com/jasp-stats/jaspSem/pull/360))
* PLSSEM: removed memory cap in parallel model fitting ([PR #360](https://github.com/jasp-stats/jaspSem/pull/360))

## Changed
* MNLFA: removed dead dependencies (`factorsUncorrelated`, `interceptsFixedToZero`, `packageMimiced`, `estimator`, `naAction`) from the main container — they were listed but never read anywhere in MNLFA code.
* MNLFA has new defaults under **Include Individual Moderations**. Saved analyses keep their selections. Configural keeps the loading and intercept or average threshold of each factor's anchor fixed. Metric also fixes the other loadings. With Linear or Log-linear spacing, both presets allow threshold gaps to vary, including for anchors. Scalar also fixes intercepts and thresholds, including the gaps. Strict additionally fixes residual variances. Custom starts with no moderation.
* MNLFA: the fit table compares each model with the smallest larger model in which it is nested. With a sandwich standard-error choice it shows the Satorra–Bentler (2001) scaled likelihood-ratio test, or the 2010 version when the 2001 scaling factor is not positive or not finite; if neither can be computed, no p-value is shown and a note says why. With Standard errors it shows the ordinary likelihood-ratio test. A note under the table names the test. Models that are not nested get no test.
* MNLFA: the **Global Invariance Fit** table is shown from the start, empty with one row per selected model: before the variables are assigned, while **Start/Sync Analysis** is unchecked, and while the models are being fitted.
* MNLFA: **Fit per Group Test**: nominal moderators form groups by their levels (before, moderators with text levels or value labels formed a single group); squares, cubes and interactions no longer form groups; cases with a missing moderator value are in no group, with a note (before, the analysis stopped or they formed a group of their own); a group that cannot be fitted or does not converge no longer hides the other groups; notes say where continuous moderators were split and how many cases are left out.
* MNLFA: with ordinal indicators, the **Fit per Group Test** fits them as ordered categories (lavaan, WLSMV) and shows the scaled and shifted χ² with its p-value and the robust RMSEA and CFI for categorical data (Savalei, 2021).
* MNLFA: the **Fit per Group Test** splits continuous moderators at quantiles (groups of equal size; by default a median split) instead of into ranges of equal width, and regresses the indicators on the continuous moderators within each group before fitting, so that trends of the item and factor means within a group, which the MNLFA models itself, do not show as misfit. With ordinal indicators the regression is part of the model; RMSEA and CFI are then left empty, with a note. A new table, **Largest Residual Correlations per Group**, lists the three largest residual correlations of each group's fit. Analyses saved with an earlier build recompute the table.
* MNLFA: continuous moderators are standardized on the analysed cases, so their effects are per standard deviation; moderators with two values (0/1) are used as coded; nominal moderators are dummy coded against their first level. Moderator terms are labelled, e.g., `Age`, `Age²`, `Age³`, `Gender (female)`, `Age × Gender (female)`.
* MNLFA: **Indicator preprocessing** (Center / Z-standardize) applies only to continuous indicators and uses the mean and standard deviation of the analysed cases; ordinal indicators are never transformed.
* MNLFA: variance tables show baseline values on the variance scale and moderation effects as multiplicative ratios; a baseline residual variance has a standard error and interval but no z or p (a test of variance = 1 depends on the scale of the indicator). With two factors the factor correlation can be moderated (coefficients on the Fisher z scale); with three or more factors each pair has a constant correlation.
* MNLFA: analyses saved with an earlier version of the module are fitted again with MoFIA when they run. Expected differences:
  * continuous indicators, one or two factors, nominal moderators (if any) coded 0/1, no missing data: the same maximum-likelihood solution, up to numerical precision;
  * Metric (and the other presets) in saved files: the saved boxes are restored, so the same model is fitted and gives the same fit;
  * nominal moderators with three or more levels: now dummy coded (different estimates and fit);
  * 0/1 moderators stored as scale variables: now used as coded, with effects per unit and the baseline at 0 (before: standardized);
  * missing moderator values: the analysis runs with those cases excluded and a note (before: an error);
  * three or more factors with moderated factor variances: constant correlations between the factors (before: constant covariances);
  * indicators that load on more than one factor: a free loading per factor (before: forced equal);
  * unmoderated residual variances (Strict and Custom): corrected display (see Fixed);
  * pairs of models that are not nested, such as Configural vs Metric with the boxes of the earlier version: no test is shown (before: a test);
  * plots, syntax, warnings and convergence notes look different.
* MNLFA: analyses saved with an earlier version open with **Standard** errors (from the inverse observed information), the type that version reported; new analyses default to Huber-White sandwich. Choose under Estimation Options → **Standard errors**. The estimates, −2LL and information criteria do not depend on this choice; standard errors, confidence intervals, p-values and the fit-table tests do.
* Updated `semTools` from 0.5-8 to 0.5-10 and `lavaan` from 0.6-21 to 0.7-2 in the lockfile (`semTools` 0.5-10 requires `lavaan >= 0.7-2`). Fixes `compRelSEM()` failing when the first composite has ordinal indicators. SEM, LGCM, and MIMIC continue to report the LISREL goodness-of-fit index (GFI) where available. Robust RMSEA can change slightly for ordinal WLSMV models. Multigroup SEM standardized residuals use lavaan’s updated standard errors.

## Removed
* MNLFA no longer offers **Add group variable to data**. The group labels alone cannot reproduce the within-group adjustment for continuous moderators. When an older analysis runs again, it removes its previously generated group column.
* MNLFA: the OpenMx/mxsem code and its versions of the **Global Invariance Fit** table, the parameter tables, plots and syntax (replaced by the MoFIA output); OpenMx and mxsem are no longer direct dependencies of jaspSem (OpenMx is still installed with semPlot, which the path diagrams of other analyses use).


---

# jaspSem 0.19.2

## Added
* SEM: full support for ordinal data ([PR #248](https://github.com/jasp-stats/jaspSem/pull/248))
* SEM: expanded estimator and test options ([PR #248](https://github.com/jasp-stats/jaspSem/pull/248))
* SEM: CIs for standardized estimates, including bootstrapped CIs ([PR #248](https://github.com/jasp-stats/jaspSem/pull/248))
* SEM: thresholds table ([PR #248](https://github.com/jasp-stats/jaspSem/pull/248))

## Changed
* SEM: restructured estimation options for conciseness ([PR #248](https://github.com/jasp-stats/jaspSem/pull/248))
* SEM: restructured additional fit measures table ([PR #248](https://github.com/jasp-stats/jaspSem/pull/248))
* SEM: lavaan warnings surfaced in output ([PR #248](https://github.com/jasp-stats/jaspSem/pull/248))

## Fixed
* SEM: various bug fixes ([PR #248](https://github.com/jasp-stats/jaspSem/pull/248)):
  [#2644](https://github.com/jasp-stats/jasp-issues/issues/2644),
  [#1259](https://github.com/jasp-stats/jasp-issues/issues/1259),
  [#959](https://github.com/jasp-stats/jasp-issues/issues/959),
  [#1484](https://github.com/jasp-stats/jasp-issues/issues/1484),
  [#2740](https://github.com/jasp-stats/jasp-issues/issues/2740),
  [#1102](https://github.com/jasp-stats/jasp-issues/issues/1102),
  [#2182](https://github.com/jasp-stats/INTERNAL-jasp/issues/2182),
  [#2879](https://github.com/jasp-stats/jasp-issues/issues/2879),
  [#2905](https://github.com/jasp-stats/jasp-issues/issues/2905),
  [#2908](https://github.com/jasp-stats/jasp-issues/issues/2908)
