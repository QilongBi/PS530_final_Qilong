# Replication of Jiang & Yang (2016)

An R replication of:

> Jiang, J., & Yang, D. L. (2016). Lying or Believing? Measuring Preference Falsification From a Political Purge in China. *Comparative Political Studies, 49*(5), 600–634. https://doi.org/10.1177/0010414015626450

The original analysis was written in Stata. This project re-estimates the main results and both placebo tests in R.

## Contents

| Item | Description |
|---|---|
| `lying_or_believing_replication_materials/` | Original code and data from the authors (unmodified) |
| `figure/` | Figures |
| `data_description.qmd` | Describes the CGSS 2006 sample: size, key variables, missing values |
| `data_description.tex` | One-page written version of the data description |
| `main_full_sample.qmd` | Main analysis (Table 2, single-item outcomes) on the full sample, with and without entropy balancing |
| `main_shanghai.qmd` | The same outcomes using Shanghai respondents only, with and without weights |
| `placebo05.qmd` | Placebo 1 (Figure 5, alternative cutoff dates), including entropy balancing recomputed for every cutoff, and Placebo 2 (Table 3, CGSS 2005) |

The paper (PDF) and the original zip archive of the replication materials are also in this folder.

## How to run

1. Install R and [Quarto](https://quarto.org). The files were tested with R 4.6.1.
2. Install the packages:

   ```r
   install.packages(c("tidyverse", "haven", "fixest", "WeightIt", "cobalt"))
   ```

3. Keep the folder structure as it is, since the data are read through relative paths. Then render any file from this folder:

   ```
   quarto render placebo05.qmd
   ```

The `.qmd` files are independent and can be run in any order. `placebo05.qmd` takes one to two minutes.

## Notes

- The 2006 entropy balancing weights (`ebal2`), the synthetic indices, and the imputed values are used as supplied by the authors.
- The released 2006 data contain no survey weights. The weights recomputed for each cutoff in `placebo05.qmd` therefore start from equal weights.
- Columns of Table 2 restricted to interviews before November 1 are not replicated.
