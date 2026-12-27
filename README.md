# PLS Studio

A desktop application for structural equation modeling. You import data, draw a path model, calculate, and read or export the report. The statistics run in R.

PLS Studio is independent software. It is not affiliated with or endorsed by SmartPLS GmbH, and it contains none of its code, icons or branding.

## Start

1. Install [R](https://cran.r-project.org/) 4.1 or newer and [Node.js](https://nodejs.org/) 22 or newer.
2. In R, run `install.packages(c("lavaan", "cSEM", "REndo", "jsonlite"))`. To run the validation scripts as well, add `"seminr"`.
3. Double-click `PLS Studio.cmd`, or run `npm start`.

The app opens in its own window using Chrome or Edge. Projects are saved in `PLS-Studio-Workspace` in your user folder. Data stays on your computer: the server only accepts connections from the same machine.

## What it calculates

| Area | Methods |
|---|---|
| PLS-SEM | PLS algorithm, consistent PLS, weighted PLS, bootstrapping (percentile, Student-t, BCa), exact fit test |
| Assessment | Reliability, AVE, HTMT, Fornell-Larcker, cross loadings, VIF, f², SRMR, d_ULS, d_G, NFI, GoF, BIC and related criteria |
| Prediction | PLSpredict, CVPAT, blindfolding |
| Effects | Mediation, moderation (two-way and three-way), quadratic effects, simple slopes, higher-order models |
| Groups | Bootstrap MGA, parametric and Welch tests, permutation, MICOM, FIMIX-PLS, PLS-POS |
| Further | IPMA, NCA, CTA-PLS, Gaussian copula, PCA, sample size and power |
| Other models | CB-SEM and CFA (lavaan), GSCA (cSEM), PROCESS-style path analysis, linear and logistic regression |

## Working with a model

- Drag indicators onto the canvas, or double-click an empty space, to create a construct. A construct stays salmon with an exclamation mark until it has indicators and a path.
- Whole questionnaire texts become short codes made from the construct name (Herding gives HER1, HER2, …). The full question appears when you point at a box and in the data view.
- **Recalculate automatically** repeats the PLS-SEM or CB-SEM algorithm after every change.
- **Convert** copies a model to another method and lists what that method cannot use.
- CB-SEM models show error terms, and **Correlation** connects two constructs or two error terms.
- **Tools** arranges the model, changes indicator sides, and switches to black and white for print.
- **Themes** has light, dark, and a classic blue and green look. **Accessibility** has larger text, high contrast, and ✓/✗ marks next to colored results.

## Not available yet

- CB-SEM with interaction terms, and likelihood ratio comparison of two saved CB-SEM models
- CVPAT comparison of two competing PLS models
- Import of covariance matrices and of SmartPLS project files
- Choice of unstandardized or mean-centered scores for PLS interaction terms (standardized scores are used)
- Pre-specified outer weights, pairwise deletion, and the NCA-ESSE extension
- Consistent PLS, IPMA, NCA, blindfolding, PLS-POS and Gaussian copula for models with interaction terms

## How the results were checked

| Result | Compared with |
|---|---|
| Weights, loadings, paths, R², reliability, HTMT, PLSc | seminr |
| PLSpredict (RMSE and MAE for PLS and the linear model) | seminr reference files |
| SRMR, d_ULS, d_G, NFI, MICOM step 2, GSCA paths | cSEM |
| Bootstrap standard errors and intervals | seminr, 5,000 samples each |
| Regression, moderation, IPMA, PROCESS | `lm()` and `glm()` |
| Gaussian copula | REndo, within 0.05 because the two use different distribution estimates |

| BCa intervals | `boot::boot.ci`, 4,000 samples each |
| CVPAT losses | prediction errors from seminr |
| Three-way interactions and their simple slopes | `lm()` and `predict()` |
| CB-SEM paths and error correlations | lavaan, model written by hand |
| Blindfolding, parametric and Welch group tests, CR-FDH, GoF | a second, plain implementation of the published formulas |

FIMIX-PLS and PLS-POS were tested on simulated data with known segments. CTA-PLS was checked for the number of tetrads only, and the NCA ceiling zone against one hand-calculated example.

**Comparison with SmartPLS 4:** 47 values of the extended corporate reputation model (paths, R², weights and loadings) were read from one SmartPLS 4 screenshot. All 47 are identical to three decimals. The screenshot is small, so single digits could be misread. Bootstrapping, prediction, group and segmentation results have not been compared with SmartPLS. Check your own model before you report numbers in a thesis or paper. Bootstrap, permutation and cross-validation results always differ slightly between programs because they use random samples.

## Development

```
engine/    R code: core.R (estimator), methods.R, other_models.R, report.R, worker.R (entry point)
server/    Local server, file import, Excel export, project storage (Node, no packages)
ui/        Interface (plain JavaScript modules)
desktop/   Window launcher
tests/     Validation and tests
```

```
Rscript tests/validate_core.R       # estimator against seminr and cSEM
Rscript tests/validate_methods.R    # other methods against independent tools
Rscript tests/validate_smartpls.R  # values read from a SmartPLS 4 screenshot
Rscript tests/validate_more.R       # BCa, CVPAT, three-way, blindfolding, group tests, CB-SEM
python tests/methods_smoke.py       # every calculation once
npm test                            # server, import, export
node tests/ui_smoke.mjs             # full interface run in headless Chrome
```

## Licence

GPL-3.0. The sample data set (corporate reputation) comes from the seminr package, also GPL-3.
