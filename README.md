# Monte Carlo Comparison of Sampling Designs

## Project Overview

This project compares eight sampling designs across three sampling methods (SRSWOR, stratified sampling, and systematic sampling) for estimating mean household income in a synthetic finite population of 10,000 households across 30 neighborhoods.

Monte Carlo simulations are conducted with 10,000 repetitions for sample sizes of 200 and 500. The sampling designs are evaluated based on bias, variance, mean squared error (MSE), design effect (DEFF), Monte Carlo standard error (MCSE), and 95% confidence interval coverage.


## Data

All household data used in this project are synthetically generated. No personal or confidential information is included.


## Repository Structure

- `01_SyntheticFinitePopulationGeneration.R`: Generates the synthetic finite population and population summaries.

- `02_SamplingDesignFunctions.R`: Defines sampling design functions and theoretical sampling variances.

- `03_MonteCarloSimulation.R`: Conducts the Monte Carlo simulations for all eight sampling designs.

- `04_ResultsAnalysis.R`: Evaluates and compares the performance of sampling designs.

- `05_AdditionalCalculationsOrFigures.R`: Conducts supplementary analyses to explain differences in sampling performance, including:
  - Extreme income contributions to population variance.
  - Within-stratum and between-stratum variance decomposition.
  - Proportional and Neyman sample allocation comparisons.
  - Exact systematic sampling variances and the effect of random starts.
  - Sampling efficiency and variance reduction comparisons.
  - Empirical and theoretical variance validation.
  - Additional analysis of bias, MSE, and MCSE.

- `run_all.R`: Runs the complete analysis.

- `data/`: Synthetic population and simulation data.

- `tables/`: Summary tables and numerical results.

- `figures/`: Figures generated throughout the analysis.

- `presentation/`: Final project presentation.


## How to Run 
To run the complete analysis, run `run_all.R` from the repository root.
Alternatively, run the five R scripts individually in numerical order.

The analysis requires the `ggplot2` package. 
A fixed random seed of 410 is used for reproducibility.


## Generated Outputs

| R Script | Data | Tables | Figures |
|---|---|---|---|
| `01_SyntheticFinitePopulationGeneration.R` | Synthetic population | Tables 01–04 | Figures 01–03 |
| `02_SamplingDesignFunctions.R` | — | — | — |
| `03_MonteCarloSimulation.R` | Monte Carlo results, theoretical variances, and simulation settings | — | — |
| `04_ResultsAnalysis.R` | — | Tables 05–08 | Figures 04–07 |
| `05_AdditionalCalculationsOrFigures.R` | — | Tables 09–12 | Figures 08–14 |

All generated data, tables, and figures are saved in the `data/`, `tables/`, and `figures/` directories, respectively.