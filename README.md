# SPIDER – FinalProject-Group2

## Project Overview

This repository contains the development of `spider`, an R package implementing the SPIDER model-search algorithm for sparse regression models.

The algorithm screens predictors, constructs candidate models, evaluates model performance, and retains competitive models at each dimension. The package also investigates the Rashomon effect, where structurally different regression models can achieve similar performance.

This project is developed as part of the R Programming for Data Science course at Auburn University.

## Group Members

| Member | Responsibility |
|---|---|
| Conley | Baseline algorithm, SPIDER variant and technical design |
| Emir | Package engineering, documentation, methods and testing |
| Dawson | Simulation, real-data analysis and final report |

## Installation

Once development is complete and the repository is publicly available, the package can be installed using:

```r
install.packages("remotes")

remotes::install_github(
  "AU-R-Programming/FinalProject-Group2"
)
```

## Planned Usage

The following example illustrates the intended package interface. It will be verified against the completed implementation before submission.

```r
library(spider)

y <- mtcars$mpg
X <- as.matrix(mtcars[, 2:8])

result <- spider(
  y = y,
  X = X,
  p_max = 3,
  q = 0.5,
  m = 100,
  seed = 123
)

print(result)
summary(result)
plot(result)

extract_models(result)
```

## Package Components

- `spider()`: Baseline SPIDER model-search algorithm.
- `spider_diversity()`: Diversity-based SPIDER variant.
- `print.spider()`: Displays a concise search overview.
- `summary.spider()`: Summarizes model-search results.
- `plot.spider()`: Visualizes model-search results.
- `extract_models()`: Converts model-search results into a tidy table.

## Repository Structure

- `R/`: Package functions and algorithm implementation.
- `man/`: Generated function documentation.
- `tests/`: Automated tests and invariant verification.
- `vignettes/`: Simulation, real-data analysis and final report.
- `DESCRIPTION`: Package metadata and dependencies.
- `NAMESPACE`: Package exports and method registrations.
- `DESIGN.md`: Algorithm design and implementation decisions.
- `AI_USAGE.md`: AI assistance, attribution and validation.

## Project Status

The package is currently under development. Functionality, documentation, examples and statistical analyses will be verified before the final submission.

## License

MIT License.
