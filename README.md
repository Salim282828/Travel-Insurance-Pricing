# Travel Insurance Risk Analysis & Premium Pricing
[🌐 Try the Interactive Travel Insurance Calculator](https://salim282828.github.io/Travel-Insurance-Pricing/)

**Salim Ouled-Mohamed | Actuarial Mathematics, Concordia University**

## Project Overview

This project investigates travel insurance risk through
statistical analysis, actuarial pricing and Monte Carlo
simulation using 63,326 insurance records.

## Tools and Technologies

- SQL (SQLite)
- R (ggplot2, dplyr)
- Microsoft Excel

## Methodology

- Data cleaning and validation
- Conditional claim probability estimation
- Exploratory data analysis
- Risk-based premium calculation
- Monte Carlo simulation
- Financial stress testing
- Break-even analysis

## Key Findings

- 62,643 insurance records retained after initial cleaning.
- Overall observed claim probability of 1.475%.
- Longer travel durations were associated with higher claim rates.
- Modelled premiums ranged from approximately $18 to $96.
- Average simulated portfolio profit of $415,519 across
  1,000 simulations of 100,000 policies.

## Monte Carlo Simulation

![Portfolio Profit Distribution](monte_carlo_profit_distribution.png)

## Model Assumptions

- Average claim severity of $2,000
- Operating expense ratio of 20%
- Target profit margin of 10%
- Independent Bernoulli claim occurrences
- Exponentially distributed claim severity

## Model Limitations

Historical claim payout amounts were unavailable.
Claim severity and financial assumptions are illustrative.
The model is intended for educational purposes and
would require further validation before commercial use.

## Dataset

[Travel Insurance Dataset — Kaggle](https://www.kaggle.com/datasets/mhdzahier/travel-insurance)
