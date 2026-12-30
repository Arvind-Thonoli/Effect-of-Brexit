# Brexit and Changes in UK University Enrolment by Subject: A Difference-in-Differences Study

An applied microeconometrics project comparing changes in university student enrolment by subject group in the United Kingdom and Germany around the Brexit period.

## Research question

The analysis explores whether the composition of university enrolment across subject groups changed differently in the UK relative to Germany around the period treated as post-Brexit in the scripts.

## Methodology

The R scripts:
1. Import and aggregate UK and German university-enrolment data into comparable subject groups.
2. Construct annual enrolment totals and, in one specification, subject shares.
3. Compare trends across countries and subject groups.
4. Estimate linear models with country, post-period and subject-group interactions.
5. Include a common-trends/lead-style specification as an additional diagnostic.

## Technology

- R
- dplyr and tidyverse
- stringr
- readxl and readr
- ggplot2

## Repository contents

- `DiD Regression.R`: analysis using enrolment counts.
- `DiD Regression (By share).R`: analysis using subject-group shares.

The scripts refer to external UK and German source files and subject-group mapping text files that are not currently included in this repository.

## Running the analysis

Open either script in RStudio after obtaining the required source datasets and mapping files. Update the working-directory path and ensure the expected files are available before running the script.

## Important interpretation notes

This is an observational difference-in-differences exercise. A causal interpretation requires a defensible treatment definition, comparable outcome construction and a credible parallel-trends assumption. The scripts use period cut-offs that should be checked for consistency before interpreting estimates. No causal conclusion is asserted in this README.
