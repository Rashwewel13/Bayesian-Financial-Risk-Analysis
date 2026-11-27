
# Bayesian Modelling with Laplace Approximation for Financial Returns in the Sri Lankan Banking Sector

## Project Overview

This undergraduate research project investigates the application of Bayesian statistical methods to financial risk assessment in the Sri Lankan banking sector.

The study evaluates the Laplace Approximation as a computationally efficient alternative to Markov Chain Monte Carlo (MCMC) and compares its performance with Maximum Likelihood Estimation (MLE).

## Research Objectives

- Apply Bayesian statistical modelling to financial returns.
- Compare Laplace Approximation, MCMC and MLE.
- Evaluate statistical accuracy and computational efficiency.
- Estimate Value at Risk (VaR) and Expected Shortfall (ES).
- Investigate portfolio diversification benefits.
- Assess financial risk during the COVID-19 stress period.

## Dataset

- Study period: 2014–2025
- Observations: 10,923 daily log-returns
- Market: Colombo Stock Exchange, Sri Lanka

The study includes five listed banks:

- Amana Bank
- Commercial Bank
- Hatton National Bank (HNB)
- Sampath Bank
- Seylan Bank

## Methodology

1. Data cleaning and preprocessing
2. Exploratory data analysis
3. Financial log-return calculation
4. Maximum Likelihood Estimation
5. Bayesian estimation using Laplace Approximation
6. Markov Chain Monte Carlo simulation
7. Model comparison and posterior analysis
8. Financial risk estimation using VaR and ES
9. Portfolio diversification analysis
10. COVID-19 stress testing

## Key Findings

- Laplace Approximation produced posterior and financial risk estimates closely aligned with MCMC.
- Laplace Approximation required approximately 0.10 seconds, compared with 15.11 seconds for MCMC, representing a speed improvement of approximately 151 times.
- Bayesian methods produced more conservative risk estimates than MLE by accounting for parameter uncertainty.
- Portfolio diversification reduced overall financial risk, with a 95% VaR magnitude of 2.23% for the equally weighted portfolio.
- Financial volatility increased by approximately 39% during the COVID-19 stress period.
- The findings demonstrate the potential of Laplace Approximation for computationally efficient Bayesian financial risk assessment.

## Tools and Technologies

- R Programming
- RStan
- Bayesian Statistics
- Statistical Modelling
- Numerical Optimization
- Financial Risk Analysis
- Data Visualization

## Repository Structure

    Bayesian-Financial-Risk-Analysis/
    ├── Data/
    ├── Research/
    ├── Script/
    └── README.md

- **Data:** Financial datasets used in the analysis.
- **Research:** Research report, abstract, extended abstract and presentation.
- **Script:** R scripts for statistical modelling and financial risk analysis.

## Limitations and Future Work

- The model may underestimate extreme financial returns.
- The analysis is limited to five Sri Lankan banks.
- Future research could incorporate heavy-tailed distributions and time-varying volatility models.

## Publication and Presentation

Presented at RIUSS 2026, University of Ruhuna, on 4 November 2026.

- Abstract ID: 49
- Presentation Type: Oral Presentation
- Role: Presenting Author
- Achievement: Best Presenting Author Award

## Research Team

- W. R. P. Weweldeniya
- M. A. H. N. Manathunga
- H. H. L. Rangana
- R. M. E. S. Rathnayaka

**Supervisor:** Dr. A. W. L. P. Thilan

Department of Mathematics  
Faculty of Science  
University of Ruhuna, Sri Lanka

## Academic Context

Case Study II – BSc (Honours) in Financial Mathematics and Industrial Statistics, 2026.

This repository is intended for academic and professional portfolio purposes.
