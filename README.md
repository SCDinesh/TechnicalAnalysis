# TechnicalAnalysis

Stock technical analysis in R for **BDA400: Data Science Tools and Techniques** (CDI College).
This repository holds the three-stage technical analysis project, with one folder per assignment.

| Folder | Assignment | Status |
|--------|------------|--------|
| [`A02/`](A02) | Assignment 2: Technical Analysis using R, Preliminary Stage | Complete |
| [`A05/`](A05) | Assignment 5: Technical Analysis using R, Development Phase | Complete |
| (later) | Final stage of the project | Not started |

Assignment 1 (Markdown Buddy) is in its own repository: [markdown-buddy-dinesh](https://github.com/SCDinesh/markdown-buddy-dinesh).

## Requirements

- R 4.1 or later and RStudio
- R packages: `quantmod`, `TTR`, `xts`, `zoo`, `rmarkdown`, `knitr` (A05's indicators use base R only; quantmod is only used to download the data and TTR only in the tests)

```r
install.packages(c("quantmod", "TTR", "xts", "zoo", "rmarkdown", "knitr"))
```

## Author

**Dinesh Samanthipudi Chinnikrishnan**
