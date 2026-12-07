# SDGs Trajectory

Code for Table 1, country classifications and Figures 1, 3 and 4.

## Run

Set the working directory to this project, then run in R or RStudio:

```r
source("run.R")
```

## Dependencies

The following package versions were used with R 4.5.2.

| Package      | Version |
| ------------ | ------- |
| dplyr        | 1.2.1   |
| tidyr        | 1.3.2   |
| purrr        | 1.2.2   |
| tibble       | 3.3.1   |
| igraph       | 2.3.4   |
| Hmisc        | 5.3.1   |
| ggplot2      | 4.0.4   |
| car          | 3.1.5   |
| rstatix      | 1.1.0   |
| multcompView | 0.1.12  |
| sf           | 1.1.0   |
| ragg         | 1.5.0   |
| scales       | 1.4.0   |
| its.analysis | 1.6.0   |
| stringi      | 1.8.7   |

## Inputs and outputs

`input.rds` contains the input tables, map geometry.
The script saves `Fig1.png`, `Fig3.png` and `Fig4.png` under `result/`.
