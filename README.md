[![Review Assignment Due Date](https://classroom.github.com/assets/deadline-readme-button-22041afd0340ce965d47ae6ef1cefeee28c7c493a6346c4f15d667ab976d596c.svg)](https://classroom.github.com/a/PwJeIu68)
# FFCM - Smart Beta Assignment

## Instructions & Guidelines

- [Getting Started](#getting-started-read-first)
- [Overview](#overview)
- [Deliverables](#deliverables)
- [Code Implementation](#code-implementation)
- [Submission](#submission)

## Getting Started <br> (READ FIRST)

### Grading Rubric

Please review the [grading rubric](doc/RUBRIC.md) to understand the evaluation criteria and learn best practices for Git commits.

## Overview

The case provides useful information/context for the assignment. You may, but are NOT required to address questions from the case. Address tasks from this assignment instead.

The goal of this assignment is to develop, backtest, and pitch a strategy for an active ETF. You will have access to daily stock data from 2010-2015. Your strategy will then be evaluated on its performance from 2015-2020 after submission (grades not based on performance).

### Tasks

You need to develop an actively managed ETF for Factor Funds Capital Management (HBS Case: FFCM) with the following considerations:

- The goal is to maximize the information ratio
  ```math
  \begin{align}
  IR &= \frac{\alpha}{\sigma[\epsilon_t]}\cdot \sqrt{252}
  \\ R_t-R_f &= \alpha + \beta \cdot (R_{M,t}-R_f) + \epsilon_t
  \end{align}
  ```

  IR is the Sharpe Ratio concept applied to alpha. Maximizing IR is the same as maximizing SR after hedging out beta exposure to market risk.
    
- Hold only long positions in US equity (the provided CRSP universe), no position in the risk-free asset.

- Incorporate a dynamic mix of exposures to value, size, and momentum factors (factor timing / card counting / ``Smart Beta'')

- You are interested in limiting your transaction cost. One way to estimate transaction cost is to measure your portfolio turnover / average holding period.

  ```math
  \begin{align}
  trades_t &= \sum_i{|w_{i,t}-w_{i,t-1}|}
  \\ turnover_t &= \frac{trades_t}{2}
  \\ averageTurnover &= \frac{252}{T}\sum_t{turnover_t}
  \\ &= 252\cdot mean(turnover_t)
  \\ averageHoldingPeriod &= \frac{1}{averageTurnover}
  \end{align}
  ```

  As a benchmark, a value-weighted market portfolio has almost no turnover and earns a SR of about 0.3. If your strategy has an average holding period of a day, your boss might need SRs above 2 to justify the trading costs. If you stretch your holding periods out to 5 days, then a Sharpe Ratio of 0.8 - 1 might do. At 20 - 60 trading days, even Sharpe Ratios around 0.4 - 0.5 could be interesting.


## Deliverables

This assignment will count towards 35\% of your final grade, distributed as follows:

- **20\% Group Coding** ([see details listed below](#code-implementation))

  - Create your own trading strategies:
    - Ensure your strategies are **long-only** (portfolio weights sum to 1).
    - Each group member should develop a strategy using different combinations of factors.
    - As a group, select one main strategy to emphasize and feature in your presentation.

  - Portfolio and Backtesting:
    - Generate your portfolio with return, weights, and turnover.
    - Evaluate your portfolio's performance with the following metrics
      - Sharpe Ratio, Average Holding Period, Average Turnover
      - CAPM alpha, beta, information ratio
      - FF3 alpha, betas, information ratio
    
  - Plot the following:
    - Strategy cumulative log returns
    - Market cumulative log returns

  - This portion of the grade is based on the quality of your code and whether it does what it claims to do.

- **10\% Pitch (Submit PDF on D2L)**

  - 20 minute presentation
  
    - Brief summary of context and goal. What type of ETF are you building? Describe the investors that make up your target market.

    - Describe your strategy (preferably with plots/figures, with formulas when needed, never with actual code)

    - Describe how your strategy performs (SR, AHP, alphas and betas)

    - Explain your investment decisions. Why do you trade a certain way? Why is your strategy is profitable?

    - What are the risks involved? When might your strategy fail?

  - You are graded on the quality of your strategy, analysis, and presentation.

- **5\% Due Diligence Memo (Submit PDF on D2L)** 

  - You will take on the role of an investor with a randomly assigned team from your class.

  - You will be responsible for attending and asking questions during their pitch.

  - You will need to submit a $\frac{1}{2}$ to $1$ page memo on your analysis of the other teams strategy (strengths, concerns..etc), and whether you would invest.

## Code Implementation

For this assignment, you (as a team) will create several new R files for your trading strategies. Be sure to **commit and push 
your changes to GitHub regularly** to keep your work safe and track your progress.

### Data Structure

You have access to data similar to the momentum assignment: 

- You have daily data on all US, public common stock: [`stock.csv`](http://evan-jo.com/data/stock.csv)
  - `ticker`: stock ticker
  - `permno`:  identifies the security in the CRSP database
  - `ret`: total return (including dividends)
  - `retx`: return excluding dividends
  - `prc`: price
  - `vol`: trading volume
  - `be`: book value of equity, for the value factor (HML)
  - `me`: market capitalization, useful for the size factor (SMB)
  - `roe`: profitability
  - `i2a`: investment to asset ratio
  - Note that size and value (or anything involving prices) should be lagged at least 2 trading days before they can be used as inputs to your strategy.

- Fama-French factor returns as well as the risk-free rate: [`ff_factors_daily.csv`](http://evan-jo.com/data/ff_factors_daily.csv)
  - `mrp`: market excess return $R_{M,t}-R_f$
  - `smb`: size factor return
  - `hml`: value factor return
  - `rf`: risk-free rate $R_f$


### Project Structure
```
ffcm-assignment/
├── main.R                           # Main execution script
├── data/                            # Downloaded data files
├── output/                          # Generated plots and performance results
├── src/
│   ├── load_data.R                  # Data loading utilities
│   ├── util_functions.R             # Portfolio construction and analysis functions
│   ├── parallel.R                   # Parallel processing utilities
│   └── traders/
│       ├── sample/                  # Sample traders for reference
│       └── custom/                   
│           ├── trader_main.R        # Your main strategy (create this)
│           └── ...                  # Your other strategy scripts (create this, see below)
```

### Key Files

1. **`main.R`** - Main execution script
   - No changes needed other than replacing trader names with your own
   - Loads data and calculates lagged variables
   - Runs portfolio construction and performance analysis
   - Generates plots and saves results

2. **`src/util_functions.R`** - Utilities functions
   - `get_portfolio()`: Constructs portfolios
   - `get_performance()`: Calculates performance metrics
   - `plot_portfolio()`: Creates visualizations - customize as needed
   - Other helper functions as needed for trader functions 

3. **`src/traders/custom/trader_···.R`** - Your trading strategies
   - Each team member should develop a strategy using different combinations of factors.
      - Create a separate file for each strategy: `trader_[strategy_name].R`  in the `src/traders/custom/` folder.

   - The group should develop one "main" strategy (the best-performing one) for pitching.
      - Save this main strategy as `src/traders/custom/trader_main.R`.

   - Refer to the examples in `src/traders/sample` and follow the same function input and return structure. Each strategy function must return a list with `ret`, `turnover`, and `w` components.

   - All strategies must be long-only (portfolio weights sum to 1 and are non-negative).

### Running the Analysis

1. Execute main.R file
2. Check plots and performance in `output/` folder
3. Continue optimizing your trading algorithms based on performance plot and metrics

## Submission

- **Group Code**: All team members should contribute to the coding. 
    - Tutorial will be given in class on how to avoid conflict when using git in a team. 
    - Frequently commit and push your files listed above to GitHub. 
    - Your commit messages should summarize your steps of implementation. 
    - Ensure that your code is well-commented and follows R programming best practices. See [rubric](doc/RUBRIC.md) for more detail.  

- **Presentation**: Upload your presentation slide deck to D2L. PDF format required.

- **Due Diligence Memo**: Upload your memo to D2L. PDF format required. 
