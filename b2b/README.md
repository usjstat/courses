# Biology-to-Bayes | Interactive teaching laboratory

## Run in RStudio
Install dependencies once:
```r
install.packages(c("shiny", "ggplot2", "posterior", "rsconnect"))
```
Open app.R and click Run App, or use:
```r
shiny::runApp("path/to/B2B")
```
The posterior package provides rank-normalized R-hat and bulk/tail ESS; without it those diagnostics are NA. rsconnect is needed only for publishing. Internet is not required once packages are installed.

## Publish
Connect an existing shinyapps.io account using its dashboard-generated rsconnect::setAccountInfo command locally. Do not share the secret. In RStudio open app.R and use Publish, or run `rsconnect::deployApp("path/to/B2B", appFiles=c("app.R"))`. No credentials are stored in the app.

## Teaching sequence (suggested 90 minutes)
* 10 min: Start page, biological questions versus null-model questions.
* 20 min: Ecology. Elicit independent priors, explain their means and concentration, examine prior predictive differences, reveal observations. Compare all three presets and move the threshold.
* 15 min: Forestry. Discuss transferability, known SD assumption, direction versus management threshold. Compare both priors.
* 15 min: Microbiology. Interpret Gamma shape/rate, inspect both prior choices and the 25% reduction threshold. Discuss overdispersion.
* 20 min: Computation. Run direct draws and four Metropolis chains, change proposal SD and inspect traces, acceptance, R-hat and ESS. Re-run after modifying model inputs.
* 10 min: BBL assessment. Export written reasoning and evaluate the seven competencies. The suggested rubric is a teaching addition, not a validated instrument.

Each scenario resets the data-reveal gate. The prior predictive plot uses the paper's planned sample sizes (20 per habitat, 10 trees or 5 samples), and SD 0.8 for forestry. Posterior predictive simulations use the current data size and model. Predictive checks compare a mean or proportion difference, not all aspects of fit. Ecology probabilities use numerical quadrature; the credible interval and effect density use independent simulation. Forestry and microbiology probabilities use analytical CDFs. The MCMC exercise targets the conjugate posterior on unconstrained scales with Jacobian adjustments. It is not a fitted hierarchical model. Diagnostics are for the displayed effect, not every latent parameter. Data, notes and assessment are session-local, not stored centrally.

## Independently verified reference results
| Scenario / prior | Direction | Meaningful effect | p-value |
|---|---:|---:|---:|
| Ecology Beta(4,2), Beta(2,5) | .997156 | .900816 | .048372 |
| Ecology uniform | .987656 | .808133 | .048372 |
| Ecology Beta(10,10) both | .945320 | .413742 | .048372 |
| Forestry Normal(3.2, SD .4) | .945595 | .231179 | .113846 |
| Forestry Normal(2.8, SD .2) | .577740 | .001391 | .113846 |
| Microbiology Gamma(12, rate 2) | .977700 | .520522 | .061694 |
| Microbiology Gamma(40, rate 5) | .881403 | .111790 | .061694 |

The values were independently computed with SciPy and agree with manuscript rounding. The app source was checked for balanced delimiters, but R and Shiny were unavailable in the authoring environment, so runtime and browser testing remain necessary before classroom use.

Source: From Biology to Bayes and Beyond P-Values in Biological Education, supplied opinion manuscript. Sections 2–7 and Figure 1. All examples are hypothetical. The B2B and BBL frameworks are proposed, not empirically validated.
