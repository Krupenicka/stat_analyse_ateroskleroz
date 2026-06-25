# atherosclerosis-gene-expression-stats

Statistical analysis (in **R**) of a coronary-artery-disease (CAD)
gene-expression cohort, examining how **sex, BMI, hypertension and the
chemokine CXCL5** relate to atherosclerosis severity.

## Data

`dataset.txt` — one row per patient with clinical variables
(`cad.class` = atherosclerosis grade 0–4, `gender`, `bmi`, `diabetes`,
`hyperlipid`, `hypertension`, `cxcl5.rank`) plus ~100 microarray
gene-expression probes.

## Methods

- Descriptive statistics and frequency tables
- **Wilcoxon** rank-sum test — atherosclerosis grade by sex
- **t-test** (with `var.test` for equality of variances) — BMI by sex
- **Kruskal–Wallis** + **Shapiro–Wilk** — CXCL5 across risk groups
- **Chi-square** — atherosclerosis grade vs hypertension
- **Spearman** correlation — grade vs CXCL5 and BMI
- Visualisation with **ggplot2** / `ggExtra` (boxplots, marginal histograms)

## Key findings

| Question | Test | Result |
|----------|------|--------|
| Does atherosclerosis grade differ by sex? | Wilcoxon | **Yes**, p = 0.0004 |
| Does CXCL5 differ across risk groups? | Kruskal–Wallis | **Yes**, p = 0.0021 |
| Grade vs CXCL5 rank | Spearman | **Negative** correlation |
| Grade vs hypertension | Chi-square | No association (p = 0.97) |

## Run

```r
# from the repository folder, with dataset.txt present
source("code.R")
```

Requires R with the `ggplot2` and `ggExtra` packages.

## Files

- `code.R` — full analysis script
- `dataset.txt` — input data
- `results.docx` — written report with figures

## License

MIT — see [LICENSE](LICENSE).
