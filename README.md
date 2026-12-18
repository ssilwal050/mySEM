# SEM Studio

An interactive Shiny workbench for single-group covariance-based structural equation modeling in R. Fit a model with lavaan, select coefficients on the path diagram, read the explanation of each estimate and export a standalone report, CSV estimates or reproducible R code.

## Run locally

Unzip the project, open SEM-Studio.Rproj in RStudio and run these commands in the R console. The app was tested on R 4.5.0.

```r
source("install.R")
shiny::runApp(".")
```

The first fit uses 450 simulated cases. Switch to the Holzinger–Swineford CFA, ordinal CFA or observed mediation example and click **Run model**. Open **Data** for screening. **Reset** restores the current template. For your own file use CSV, the first sheet of an XLSX, SAV or DTA. Each row represents one independent case. See **Data** for converted column names. Supply numeric codes for ordered variables and declare the ordered outcomes when using WLSMV. Recode missing-value sentinels as NA before upload. Check scale direction, reverse scoring and category counts yourself.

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

Names begin with a letter and may contain letters, digits, periods and underscores. Supported operators are =~, ~, ~~ and := with labels, sums, products and differences of labels. No arbitrary R, multilevel, survey design, multi-group invariance or PLS estimation. Limits of 30 observed variables, 10 factors, 20,000 rows, 200 input columns and 5 MB keep this teaching deployment compact. Larger or sensitive analyses should run locally. These limits are computational, not sample size guidance. The diagram shows fitted paths and covariances separately from loadings. Larger models use one row per relation. All estimates are in Estimates.

## Inference and validation

- MLR uses sandwich SEs and scaled tests for continuous measures. ML offers case bootstrap percentile intervals (500 exploratory or 2,000 draws). WLSMV uses ordered responses and complete cases. ML and MLR also support full information ML. Exogenous variables are random. Incomplete observations still require defensible assumptions.
- Prefer robust CFI, TLI and RMSEA when available, with a labeled scaled fallback. SRMR is reported separately. No global fit verdict for zero degrees of freedom. Examine convergence, warnings, uncertainty, residuals and theory. Avoid fit-driven revisions without independent validation.
- From the project root run `Rscript tests/run.R`. Set LONG_TEST=true for the bootstrap check. The benchmark uses the lavaan tutorial ML result for 301 cases, chi-square 85.306 on 24 df. Tested with R 4.5.0, lavaan 0.6-19, semTools 0.5-7 and Shiny 1.10.0. Installation resolves available CRAN versions.
- Full references appear in explain.R, the References tab and reports. Core sources include [Rosseel (2012)](https://doi.org/10.18637/jss.v048.i02), [lavaan estimation](https://lavaan.ugent.be/tutorial/est.html), [semTools](https://cran.r-project.org/package=semTools), [Groskurth et al. (2024)](https://doi.org/10.3758/s13428-023-02193-3) and [MacKinnon et al. (2004)](https://doi.org/10.1207/s15327906mbr3901_4). The engagement and ordinal teaching examples are synthetic. The cognitive scores come from lavaan.

## Publish to shinyapps.io

1. In the mySEM GitHub repository open Settings → Secrets and variables → Actions. Add repository secrets SHINYAPPS_ACCOUNT, SHINYAPPS_TOKEN and SHINYAPPS_SECRET. Use the individual values from your [shinyapps.io dashboard](https://www.shinyapps.io/admin/) under Account → Tokens. Never paste the command or secrets into source, commits, chat or logs. The source repository is public. Restrict who can edit deployment code and run the workflow only after reviewing it.
2. On the main branch choose Actions → Publish SEM Studio → Run workflow. The manual workflow runs the tests and deploys only the five allowlisted runtime files. This workflow targets [SEM Studio](https://ssilwal050.shinyapps.io/sem-studio/) with app ID 18660024. The deployment script verifies the app name and ID against the authenticated account. Forks must configure their own deployment target.
3. Alternatively, connect the account privately in RStudio and run `Sys.setenv(SEM_STUDIO_APP_ID="18660024")` followed by `source("deploy.R")` from the project root to update this app. If more than one account is registered, select it with SHINYAPPS_ACCOUNT.
4. Verify the deployed example, navigation, file import and downloads. Check the visibility and usage limits on your hosting plan. The app has no built-in login. Shiny processes uploads on the server in session temporary storage. Only use de-identified data cleared for the host. Reports contain parameter names and estimates. Long bootstrap jobs can occupy a worker. Use local execution for heavy jobs and do not expose this teaching app to untrusted high-volume traffic without resource controls.

## Upload the source from a ZIP

If the existing ssilwal050/mySEM repository is still empty, open a terminal in the unzipped folder that contains app.R. With Git configured for your GitHub account, run the following. The push is intentionally non-forcing.

```sh
git init -b main
git add app.R engine.R explain.R install.R deploy.R www/studio.css www/graph.js tests/run.R README.md .gitignore .github/workflows/publish.yml SEM-Studio.Rproj
git commit -m "Build SEM Studio"
git remote add origin https://github.com/ssilwal050/mySEM.git
git push -u origin main
```
