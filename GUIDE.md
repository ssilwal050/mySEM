# SEM Studio · Model guides

[Open SEM Studio](https://ssilwal050.shinyapps.io/sem-studio/)

Choose **Model guides** to browse every example. Open **How to run this model** beside your analysis for help with your current settings. Try an example before uploading data. Remove names and other identifying information from your file.

These checks help you decide whether the method suits your study. A model can run successfully even when its assumptions are wrong.

### Find your model

- [Using your own file](#using-your-own-file)
- [Comparing two models](#comparing-two-models)
- [Political democracy in 75 countries](#political-democracy-in-75-countries)
- [Mediation with hidden factors](#mediation-with-hidden-factors)
- [Confirmatory factor analysis (CFA)](#confirmatory-factor-analysis-cfa)
- [CFA for ordered responses](#cfa-for-ordered-responses)
- [Mediation with observed scores](#mediation-with-observed-scores)
- [Higher-order factor analysis](#higher-order-factor-analysis)
- [Your own SEM or CFA](#your-own-sem-or-cfa)
- [Exploratory factor analysis (EFA)](#exploratory-factor-analysis-efa)
- [Partial least squares SEM](#partial-least-squares-sem)
- [Group comparisons and measurement invariance](#group-comparisons-and-measurement-invariance)
- [Moderation](#moderation)
- [Moderated mediation](#moderated-mediation)
- [Sample size and statistical power](#sample-size-and-statistical-power)
- [Choosing an estimator](#choosing-an-estimator)

## Using your own file

1. Leave names, addresses and other identifiers out of the file. On the hosted app, the server processes uploads. Use a local copy for sensitive work. Put one independent case on each row.
2. Choose **Upload my data** and open **Data**. Review the suggested types against your codebook. A small number of values can mean ratings, counts or arbitrary labels. Only you can confirm their meaning.
3. Open **Review columns & missing codes**. Likely IDs are excluded initially. You can restore a mistakenly excluded column. If −99 represents missing answers on specific questions, enter `-99` and select those columns. Watch the count of recoded cells. An empty selection leaves the values unchanged. Set the sampling design. These models assume independent, unweighted rows.
4. Enter the factor definitions and arrows you intended to study. Use the names shown under **Name**. The last column gives the original header. Check the proposed method again as the syntax changes. Confirm any ordered responses and their direction before applying WLSMV. Keep predictor codes out of the ordered response list.
5. In **Assumption checks**, select a meaningful set of columns. Pearson provides continuous-data diagnostics. Use predictor sets for VIF, survey item sets for factorability and polychoric correlations for ordered items. Inspect the histogram, normal Q–Q plot and category counts under **Inspect a variable**. A flagged observation needs investigation before removal.
6. Select **Run model**. Check warnings and sample size. **Model fit** shows identification information. **Estimates** offers beginner, researcher and technical explanations. **Diagnostics** helps you locate poorly reproduced relationships. Refresh your results after changing settings.

## Comparing two models

Fit the current specification as A, then open **Compare**. Copy it to B and make a theoretically motivated change. Both specifications must use the same observed variables, cases and estimator. With Student engagement, try the correlated-factor alternative. Equally close fit leaves the proposed direction of influence uncertain.

For a nested example, copy Student engagement into B. Remove `+ c*Support` from the performance regression and remove the entire `total := c + a*b` line. B fixes one direct path at zero. Confirm nesting and run the test. A small p suggests the restriction harms fit. The app relies on your assessment of nesting. A different causal ordering or equal degrees of freedom alone never justifies a difference test.

## Political democracy in 75 countries

How is industrialization in 1960 associated with democracy in 1960 and 1965?

### How to run it

1. Choose Political democracy · SEM. The 75 countries are observations from Bollen’s published study. Keep ML to reproduce the reference example. [32]
2. Select Run model. The loadings link x1–x3 to industrialization and y1–y8 to the two democracy measures. Some item errors are allowed to covary.
3. Open Model fit and check for χ² near 38.125 on 35 degrees of freedom. In Estimates compare the direct path to dem65 with indirect and total.

### What to check first

- This example treats the indicators as continuous. With only 75 cases, inspect influential observations, sampling dependence and uncertainty.
- Shared measurement errors need a substantive reason. Check whether the same construct is being measured at both times before interpreting changes.

### Reading the result

The indirect estimate near 1.24 combines two associations through democracy in 1960. It cannot establish causality. Changing to MLR changes the uncertainty calculation and the test statistic.

[Published example and source data](https://lavaan.ugent.be/tutorial/sem.html)

## Mediation with hidden factors

Could support be related to performance through student engagement?

### How to run it

1. Choose Student engagement in SEM & CFA. The nine scores come from a simulated survey.
2. Keep MLR for these continuous scores. Select Run model and open Loadings to see how each question measures its factor.
3. In Estimates, find indirect under Defined effects. Compare it with the direct Support → Performance path.

### What to check first

- Each row should be one independent student. Items in each set should measure the same idea and vary across students.
- The paths assume roughly straight-line relationships. A causal explanation needs support to come first, engagement next and performance last. Consider other explanations, such as prior achievement.

### Reading the result

The indirect estimate multiplies the two paths through engagement. If its interval includes zero, the direction is uncertain. Survey associations alone cannot prove a causal chain.

## Confirmatory factor analysis (CFA)

Do the nine test scores measure the three abilities you expected?

### How to run it

1. Choose Cognitive abilities · CFA. The example groups x1–x3 under Visual, x4–x6 under Verbal and x7–x9 under Speed.
2. Choose MLR for continuous scores and select Run model. Switch the diagram to Loadings.
3. Open Model fit and Diagnostics. Compare the proposed groups with the observed pattern of scores.

### What to check first

- Decide which items belong together before fitting. Use independently observed scores with variation and enough distinct items to identify each ability. Three or more per ability is a useful starting point.
- Within a factor, an item should relate to its ability in a roughly linear way. Pairs of items should not share extra influences, such as identical wording, unless you account for them.

### Reading the result

A larger absolute loading means an item tracks its ability more closely. Check unusual signs, low loadings and large residuals together. A single fit score cannot confirm the theory.

## CFA for ordered responses

Do ordered answers, such as ratings from strongly disagree to strongly agree, reflect the intended factors?

### How to run it

1. Choose Ordinal items · CFA, or upload ratings coded as numbers in their natural order.
2. Select WLSMV. Under Ordered items, include all ordered indicators in your model. The example already selects its nine items.
3. Select Run model. Review Loadings and the Thresholds section in Estimates.

### What to check first

- A higher code must consistently mean a higher response. Reverse-score items when needed. Category numbers do not have to be equally spaced.
- Use independent respondents and inspect the number of responses in each category. Rare or empty categories can make estimates unstable. The model assumes continuous, normally distributed responses behind the categories. Incomplete rows are dropped.

### Reading the result

A threshold is a boundary between neighboring categories on an underlying scale. A loading describes that underlying response. It cannot be read as a change of one rating point.

## Mediation with observed scores

Does the association between two measured scores pass through a third score?

### How to run it

1. Choose Observed mediation in SEM & CFA. This example uses three averages, one for each survey topic.
2. Select Run model. For a resampled interval, choose ML and 2,000 draws, then run again. This can take time.
3. In Estimates, compare the direct path with indirect and total under Defined effects.

### What to check first

- Use independent rows, meaningful continuous scores and roughly straight relationships. Averages are treated as measured without a separate error model.
- For causal claims, justify the time order and rule out important common causes. Ordinary case resampling assumes the rows can be sampled independently.

### Reading the result

Direct is the association left after accounting for the middle variable. Indirect is the route through it. This example has zero degrees of freedom, so overall fit cannot test your explanation.

## Higher-order factor analysis

Can several specific factors be summarized by one broader idea?

### How to run it

1. Choose Higher-order CFA in SEM & CFA. The example uses Support, Engagement and Performance as three parts of Experience.
2. Select Run model. In Loadings, examine the items for each part first.
3. In Estimates, locate the three links from Experience. Compare their strength and direction.

### What to check first

- Each specific factor needs a defensible measurement model and should share variation with the others. Choose the broader concept on substantive grounds.
- Use independent observations and check for negative variances or factors that are nearly identical. Three first-order factors leave no extra test of the upper level in this example.

### Reading the result

Strong links can support a broad summary. This example can fit as well as a model with three correlated factors, so the fit alone cannot choose between them.

## Your own SEM or CFA

How can you fit a model to your own survey or study?

### How to run it

1. Choose Upload my data. Remove personal identifiers first. Put variable names in the first row and one independent case in each following row. Review the Data tab.
2. In Visual builder, add a factor and at least three relevant questions where possible. Choose Factor → Indicator, then select the factor and each item in turn. For a prediction, select the predictor first and the outcome second.
3. Choose Apply syntax, select the estimator and click Run model. Check warnings before reading paths. Use Export for a copy.

### What to check first

- Check missing codes, reverse-scored items, unusual values, duplicate columns and sample size. If people are clustered within schools or measured repeatedly, this single-level model may be unsuitable.
- Use MLR for continuous outcomes or WLSMV for ordered responses. Confirm that your theory gives enough information to estimate all the paths. If a model fails, simplify it for a substantive reason.

### Reading the result

Compare the estimate, its interval and the size that matters in your field. Use the residuals to find patterns your model misses. Validate any changes on a separate sample.

## Exploratory factor analysis (EFA)

Which questions tend to move together when you are unsure how to group them?

### How to run it

1. In Factor analysis, choose Student engagement. Select the nine survey items. Leave out identifiers, group labels and the extra context variable.
2. Try three factors and Promax if the underlying ideas may be related. Select Run analysis.
3. Compare the observed and simulated lines. Try a nearby number of factors and compare which solution groups items most clearly.

### What to check first

- Use continuous items from independent people. The items should share some information without duplicating each other. ML extraction assumes a roughly normal joint distribution.
- Check unusual responses and missing rows. There must be enough distinct items for the requested number of factors. Promax allows related factors. Varimax assumes unrelated factors.

### Reading the result

Start with items that load strongly on one factor. An item with high uniqueness is poorly explained by the common factors. The simulated line is a guide to the number of dimensions. Confirm the pattern in fresh data.

## Partial least squares SEM

How are weighted scores for different concepts related to each other?

### How to run it

1. Choose PLS-SEM and Student engagement. Keep the three item groups and the arrows connecting them for the first run.
2. For your own model, define each factor with its items and connect factors using predictor → outcome arrows. Choose Run analysis.
3. Read the item loadings before the paths and R². Compare the estimates with your expectations.

### What to check first

- Use independent cases and continuous scores. Each set of questions should reflect one underlying idea. This tool needs at least two unique items per factor.
- Paths must run in one direction without loops. Avoid near-duplicate predictors and check reverse-coded items. A small sample can still give unstable results.

### Reading the result

Weights build each score. A path describes how scores vary together after the other predictors are taken into account. R² describes this sample. This tool gives no significance test or evidence of performance on new data.

## Group comparisons and measurement invariance

Does a test measure the same thing in two or more groups?

### How to run it

1. In Groups, choose Cognitive abilities · CFA and select school. Select Run analysis.
2. Read the rows in order. Configural checks the same item groups. Metric asks whether item relationships are equally strong. Scalar adds equal starting levels. Strict adds equal leftover variation.
3. To compare paths, choose Student engagement and cohort. Run again and compare Paths with Scalar.

### What to check first

- Each person should belong to one independent group. Use the same continuous items, scoring rules and meaning across groups, with enough observations and variation in each.
- Check whether the basic model fits each group. Comparing factor means generally requires support for equal loadings and starting levels. The app tests these restrictions. It does not report a factor-mean comparison.

### Reading the result

If fit gets materially worse at one step, examine that assumption before moving on. A negative change in CFI and positive change in RMSEA can signal deterioration. Avoid a rigid pass or fail rule.

## Moderation

Does the relationship between X and Y change depending on another variable W?

### How to run it

1. In Moderation, choose Student engagement. Set X to s1, Y to p1 and W to context. Leave Mediator at No mediator.
2. Choose Run analysis. Locate the XW → Y row. XW combines the predictor and moderator.
3. Read the three conditional estimates at a low, typical and high value of W.

### What to check first

- Use distinct continuous variables and independent observations. The model assumes a straight-line relationship at each moderator value and a linear change in slope.
- Check that the data cover the combinations of X and W you want to discuss. An extreme observation can make a product term look important.

### Reading the result

A positive interaction means the X slope increases as W increases. Check the interval for the interaction itself. One slope being significant while another is uncertain does not establish a difference.

## Moderated mediation

Does the indirect route from X through M to Y change across values of W?

### How to run it

1. In Moderation, choose Student engagement. Use s1 for X, p1 for Y, context for W and e1 for M.
2. Choose Run analysis. Check how X and W together relate to M, then how M relates to Y.
3. Compare the three conditional indirect estimates and the index in the final row.

### What to check first

- Use four distinct continuous variables from independent cases. This model lets W change the first step from X to M. It assumes the M to Y slope stays constant.
- Support the proposed time order and account for important common causes before interpreting mechanisms. Check that data exist around all three W values.

### Reading the result

The index describes the change in the indirect estimate for one standard deviation of W. If its interval includes zero, the data leave the direction uncertain. These are approximate intervals, which can be imprecise for products.

## Sample size and statistical power

How many participants might you need to detect an indirect relationship?

### How to run it

1. Open Power. Enter plausible standardized paths from a pilot study or published research. The defaults are illustrations. No upload is needed.
2. Choose the smallest sample to try, how much to add each time and the target chance of detecting the effect. For example, 0.80 means 80%.
3. Select Run analysis. Find the first sample size reaching the target, then try weaker effects and a finer range.

### What to check first

- The simulation assumes independent people, three continuous normally distributed scores, no missing data and straight-line effects. The path values must leave some unexplained variation.
- It uses a two-sided Sobel test at the 5% level. Results apply to this observed mediation design. Other tests, ordered items, hidden factors or clustered samples need their own simulation.

### Reading the result

Power is the proportion of simulated studies detecting the assumed effect. Monte Carlo SE measures uncertainty due to simulation. Plan for dropouts separately. A tested sample size is a planning estimate, not a guarantee.

## Choosing an estimator

- MLR is for continuous outcomes. It adjusts uncertainty for some non-normality. Check for extreme points, repeated observations and wrongly specified relationships.
- ML assumes continuous variables and, for conventional inference, a roughly multivariate normal distribution. Bootstrap intervals resample complete people and may take several minutes.
- WLSMV is for ordered outcomes. Select all ordered indicators or outcomes and check their category counts. The app uses only complete rows.

Full information ML uses available answers and assumes missingness can be explained by observed information in the model. Complete-case analysis drops people with missing data on the variables used. Check whether those people differ systematically from the rest.
