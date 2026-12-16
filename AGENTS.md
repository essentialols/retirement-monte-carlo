# AGENTS.md

## What this is

An R Shiny app that runs a Monte Carlo simulation of a retirement portfolio: a contribution phase followed by a withdrawal phase, in monthly steps, with random returns and inflation. The simulation loop is a single C++ function compiled through Rcpp; everything else (UI, server, plots, tables) is in one R file.

It is a learning tool with a deliberately simple model. The README carries a "Not financial advice" notice; keep it.

## Commands

| Task | Command | Source |
| --- | --- | --- |
| Install R packages | `install.packages(c("shiny", "shinythemes", "ggplot2", "scales", "Rcpp"))` | README; the same five packages are loaded by `library()` at the top of `app.R` |
| Run the app | `shiny::runApp("app.R")` from the repository folder | README and the header comment of `app.R` |

There is no test suite, no lint configuration, no build script, no CI and no deployment configuration. There is no `DESCRIPTION`, `renv.lock` or other dependency lockfile, so package versions are not pinned. A C++ compiler usable by Rcpp is needed, because `app.R` calls `sourceCpp("simulatePortfolio.cpp")` at startup.

## Layout

| Path | Purpose |
| --- | --- |
| `app.R` | The whole app. `ui()`, the `simulate_portfolio()` R wrapper, `server()`, then plotting, table and printing helpers, then `shinyApp(ui = ui, server = server)` |
| `simulatePortfolio.cpp` | `simulatePortfolio()`, exported with `// [[Rcpp::export]]`. Returns one list per simulated path |
| `Retirement Monte Carlo Simulation.Rproj` | RStudio project file (two-space indentation, UTF-8) |
| `README.md` | User documentation, including the modelling assumptions |
| `LICENSE` | MIT |
| `.gitignore` | R session files, `.DS_Store`, `*.o`, `*.so` |

## How the pieces connect

- `app.R` compiles the C++ file with a relative path, so the working directory must be the repository folder when the app starts.
- The server calls `simulate_portfolio()` inside `eventReactive(input$run_sim, ...)`, after `validate(need(...))` checks on every numeric input.
- `simulate_portfolio()` passes thirteen positional arguments to the C++ function and renames the returned camelCase fields to snake_case (`balanceAtRetirementReal` becomes `balance_at_retirement_real`, and so on). The order of arguments and the field names must match on both sides.
- `withdrawalType` in C++ is a boolean: `true` means percentage of balance, `false` means the fixed inflation-indexed amount. R passes `input$withdrawal_type == 'percent'`.
- Every per-path result has a nominal field and a `Real` / `_real` twin. The sidebar radio `dollars` picks which one the four charts use; the text statistics always print both.

## Model rules encoded in the C++

These are also described in the README. If one changes, change both.

- Everything is simulated in nominal dollars. Real values are the nominal value divided by the cumulative inflation index of the same month (index 1 at month 0).
- Monthly mean is `(1 + annual)^(1/12) - 1`; monthly standard deviation is `annual / sqrt(12)`. Returns and inflation are independent normal draws from `R::rnorm`.
- The contribution is stepped up by the annual increase at months 13, 25, ... while contributions last.
- Withdrawals start at month `contributionMonths + 1`. Fixed mode: `fixedWithdrawal * cumulativeInflation`. Percentage mode: previous nominal balance times `withdrawalRate / 100 / 12`.
- Balances are not floored at zero.
- The contribution table and the two withdrawal tables in `app.R` are deterministic and use the mean inflation input, not the simulated draws.

## Conventions

- R: snake_case names, two-space indentation, `ggplot2` with `theme_minimal()` and `scales::dollar_format()` axes, `linewidth` (not `size`) for line widths.
- C++: camelCase names, inputs as annual percentages converted inside the function.
- Input IDs in `ui()` are snake_case and are referenced by the same names in `server()` and in the `conditionalPanel` conditions.

## Generated files

`sourceCpp()` builds the shared library at run time. `*.o` and `*.so` are git-ignored; do not commit compiled output or `.Rproj.user`, `.Rhistory`, `.RData`.

## Gotchas found by reading

- Each path vector has `totalMonths` entries and index 0 is the start, so the loop runs `totalMonths - 1` steps. The withdrawal phase is therefore `retirement_years * 12 - 1` months, one month short of the label.
- The validation rejects a negative mean return and a negative mean inflation. It also checks both `fixed_withdrawal` and `withdrawal_rate`, whichever withdrawal mode is selected.
- The two withdrawal tables and their summary lines do not depend on the "Run Simulation" button. They render from the inputs directly, always use the `fixed_withdrawal` input even in percentage mode, and are gated only by `req()` on the withdrawal, mean inflation and the two year inputs.
- The contribution table calls `results()` only to wait for a run; it does not use the simulated data.
- The share of negative end balances is computed from the nominal end balance.
- The statistics are labelled "Confidence Interval" but are 2.5%/97.5% and 5%/95% quantiles of the simulated paths.
- Unused code: `create_contrib_table()` returns its argument unchanged, the `inflationIndex` vector returned by C++ is not read in R, and `Mean_Inflation_Adjusted_Withdrawal` from `generate_withdrawal_table()` is not used (the caller recomputes the mean).
- No seed is set anywhere; each run differs.
- The README states R 4.0 or newer and ggplot2 3.4 or newer. Nothing in the repo enforces either; the `linewidth` argument in `app.R` is what ties the code to a recent ggplot2.
- Git history shows several earlier app iterations were consolidated into this single app. Do not look for other entry points.

## Do not do without the owner

- Change the model (return or inflation conversion, contribution timing, withdrawal rules, horizon) without updating the "Modelling assumptions" section of the README in the same change.
- Remove or weaken the "Not financial advice" notice.
- Add deployment (for example a hosted Shiny service); none is configured.

Nothing in this repo reads environment variables, calls a network service or stores data. There are no secrets.
