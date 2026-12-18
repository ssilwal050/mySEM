# SEM Studio

[Open SEM Studio](https://ssilwal050.shinyapps.io/sem-studio/) · An interactive Shiny workbench for structural equation modeling in R. Fit a model with lavaan, select coefficients on the path diagram, read the explanation of each estimate and export a standalone report, CSV estimates or reproducible R code.

[Read the model guides](GUIDE.md) for step-by-step instructions, assumptions and tips on interpreting results. In the app, open **How to run this model** to see guidance for your current analysis.

## Run locally

Unzip the project, open SEM-Studio.Rproj in RStudio and run these commands in the R console. The app was tested on R 4.5.0.

```r
source("install.R")
shiny::runApp(".")
```

Run the installer again after pulling an upgrade. The new workspaces use plspm and officer. Restart a running Shiny process after updating the source.

The first fit uses 450 simulated cases. Switch to the Holzinger–Swineford CFA, ordinal CFA or observed mediation example and click **Run model**. Open **Data** for screening. **Reset** restores the current template. For your own file use CSV, the first sheet of an XLSX, SAV or DTA. Each row represents one independent case. See **Data** for converted column names. Supply numeric codes for ordered variables and declare the ordered outcomes when using WLSMV. Recode missing-value sentinels as NA before upload. Check scale direction, reverse scoring and category counts yourself.

## Data review and competing models

- **Data** profiles every column and suggests an estimator using the proposed model, measurement levels, missingness and study design. Types are heuristics. Numeric variables with two values or 3–10 integer levels prompt a review. Use the scale override for continuous measurements. Only confirmed actions alter settings. Likely IDs are provisionally excluded and uploaded EFA items require explicit selection. Use the codebook to review potential sentinels before recoding selected columns.
- Numeric checks use 2–30 variables. The Pearson screen includes KMO, Bartlett, VIF, the condition index, Mardia, Henze–Zirkler and Mahalanobis distances. Pairwise distances are limited to 1,500 cases and robust MCD to 15 variables. Little’s MCAR test uses unrestricted ML moments from incomplete observations with up to 15 columns and 60 nonempty patterns, each represented by at least five cases. Its normal-theory reference cannot confirm MAR. Other joint checks use complete rows. Spearman and polychoric screens provide correlations and KMO. No screen automatically removes unusual observations.
- **Compare** fits a second specification to the same data and shows descriptive fit, information criteria where available and a near-tie warning. A formal lavaan difference test requires user-confirmed nesting, different degrees of freedom and a non-bootstrap fit. The app cannot prove nesting or equivalent population structures from observed fit. Comparison and screening are on-screen tools. Standard exports describe Model A.
- **Political democracy · SEM** reproduces the [75-country lavaan example](https://lavaan.ugent.be/tutorial/sem.html) with conventional ML, χ²(35) ≈ 38.125. Use it to check direct, indirect and total effects on real data. The ordered and student examples are simulated.
- See [the upload walkthrough and paired comparison](GUIDE.md#using-your-own-file) for worked steps. Clustered, repeated or complex survey rows need a design-aware model outside these workspaces.

## Workspaces

| Workspace | Example workflow | Scope |
|---|---|---|
| SEM & CFA | Run Student engagement, select a path, switch to loadings, then review Diagnostics | Standardized estimates, fit and residuals. For eligible models this includes arithmetic HTMT and comparisons with square roots of AVE. Continuous models with up to 20 measured variables also show modification indices. |
| Factor analysis | Select Student engagement, nine items, three factors and Promax | ML extraction with optional rotation. KMO and a 200-draw normal parallel analysis use complete cases. Compare candidate solutions and validate on another sample. |
| PLS-SEM | Use the default measurement and structural syntax | Reflective Mode A composites, path weighting and descriptive in-sample estimates. No formative blocks, bootstrap significance tests or causal claims. |
| Groups | Use Cognitive abilities with school, or Student engagement with cohort | For 2–6 groups compare configural, metric, scalar and strict models. Where regressions exist, test path equality against the scalar model. Continuous ML with listwise deletion. |
| Moderation | Use s1, p1 and context. Optionally select e1 as mediator | Continuous observed-variable interaction with fixed predictors, MLR, simple slopes or first-stage moderated mediation with delta-method intervals. |
| Power | Adjust paths, starting sample size, increment and target | Monte Carlo planning for observed Gaussian mediation, with a fixed seed and the Sobel test. The first grid point reaching the target is an estimate, not a guaranteed minimum. |

Choose **Run analysis** after changing settings. The non-SEM tools use complete continuous data and report case counts. Power generates its own samples. The simulated cohort assignment and moderator provide examples of how to run an analysis. They carry no intended population differences. Treat the ordinal example as ordered in SEM & CFA. PLS and Groups use first-order measurement models with at least two unique indicators per factor, no explicit covariance statements, and paths only between factors. They ignore user labels and derived effects. For a second-order model, use the Higher-order CFA template. With three first-order factors its upper level is just identified.

Use **Visual builder** to drag variables into the draft, add factors, choose the relationship type, then click two nodes in order. Apply the draft and fit the model. Node positions are temporary. Save the fitted view as vector SVG or high-resolution PNG. Export produces APA-style Word and PDF summaries with method references. The full HTML report, CSV estimates and reproducible R analysis script apply to the main SEM & CFA workspace.

## Syntax

One relationship per line. The builder can append terms. Labels such as a and b define paths for mediation.

```
Support =~ s1 + s2 + s3
Engagement =~ e1 + e2 + e3
Performance =~ p1 + p2 + p3
Engagement ~ a*Support
Performance ~ b*Engagement + c*Support
indirect := a*b
total := c + a*b
```

The indirect effect is the product of the two paths. The total combines the direct path and this product. This decomposition assumes the specified linear system. Causal mediation needs additional assumptions about timing and confounding. A cross-sectional association alone cannot establish those assumptions.

Names begin with a letter and may contain letters, digits, periods and underscores. Supported operators are =~, ~, ~~ and := with labels, sums, products and differences of labels. Multilevel and complex survey designs are outside this implementation. The editor accepts model statements only. Limits of 30 observed variables, 10 factors, 20,000 rows, 200 input columns and 5 MB keep this teaching deployment compact. Larger or sensitive analyses should run locally. These limits are computational, not sample size guidance. The diagram shows fitted paths and covariances separately from loadings. Larger models use one row per relation. All estimates are in Estimates.

## Inference and validation

- MLR uses sandwich SEs and scaled tests for continuous measures. ML offers case bootstrap percentile intervals (500 exploratory or 2,000 draws). WLSMV uses ordered responses and complete cases. ML and MLR also support full information ML. Continuous SEM treats exogenous variables as random. WLSMV with observed exogenous predictors conditions on them as fixed covariates. Moderation treats predictors as fixed. Incomplete observations still require defensible assumptions.
- Prefer robust CFI, TLI and RMSEA when available, with a labeled scaled fallback. SRMR is reported separately. No global fit verdict for zero degrees of freedom. Examine convergence, warnings, uncertainty, residuals and theory. Avoid fit-driven revisions without independent validation.
- From the project root run `Rscript tests/run.R`. Set LONG_TEST=true for the bootstrap check. The benchmark uses the lavaan tutorial ML result for 301 cases, chi-square 85.306 on 24 df. Tested with R 4.5.0, lavaan 0.6-19, semTools 0.5-7 and Shiny 1.10.0. Installation resolves available CRAN versions.
- Full references appear in explain.R, methods.R and insights.R, the References tab and reports. Core sources include [Rosseel (2012)](https://doi.org/10.18637/jss.v048.i02), [lavaan estimation](https://lavaan.ugent.be/tutorial/est.html), [semTools](https://cran.r-project.org/package=semTools), [Groskurth et al. (2024)](https://doi.org/10.3758/s13428-023-02193-3) and [MacKinnon et al. (2004)](https://doi.org/10.1207/s15327906mbr3901_4). The engagement and ordinal teaching examples are synthetic. The cognitive scores come from lavaan.

## Publish to shinyapps.io

1. In the mySEM GitHub repository open Settings → Secrets and variables → Actions. Add repository secrets SHINYAPPS_ACCOUNT, SHINYAPPS_TOKEN and SHINYAPPS_SECRET. Use the individual values from your [shinyapps.io dashboard](https://www.shinyapps.io/admin/) under Account → Tokens. Never paste the command or secrets into source, commits, chat or logs. The source repository is public. Restrict who can edit deployment code and run the workflow only after reviewing it.
2. On the main branch choose Actions → Publish SEM Studio → Run workflow. The manual workflow runs the tests and deploys only the runtime files listed in [deploy.R](deploy.R). This workflow targets [SEM Studio](https://ssilwal050.shinyapps.io/sem-studio/) with app ID 18660024. The deployment script verifies the app name and ID against the authenticated account. Forks must configure their own deployment target.
3. Alternatively, connect the account privately in RStudio and run `Sys.setenv(SEM_STUDIO_APP_ID="18660024")` followed by `source("deploy.R")` from the project root to update this app. If more than one account is registered, select it with SHINYAPPS_ACCOUNT.
4. Verify the deployed example, navigation, file import and downloads. Check the visibility and usage limits on your hosting plan. The app has no built-in login. Shiny processes uploads on the server in session temporary storage. Only use de-identified data cleared for the host. Reports contain parameter names and estimates. Long bootstrap jobs can occupy a worker. Use local execution for heavy jobs and do not expose this teaching app to untrusted high-volume traffic without resource controls.
