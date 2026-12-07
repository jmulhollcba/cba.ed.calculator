# Change log: Graduate School Payoff & Budget Calculator (R Shiny)

Changes made to `app.R` during development, oldest first, with what each one does.

## Version 4.1 (ED Calculator_4.1.R, also saved as app.R)
- **Brand colors**: navy `#012169`, blue `#418FDE` and accent `#FDB827` in the `PAL` block (header, headings, sliders, links and the header rule).
- **School dropdown prompt**: the empty option now reads "Start typing to seach for your school" (was "Enter values manually").
- **New starting values**: years in school 2 (was 4), scholarships and grants $0 (was $20,000), savings and family contributions $0 (was $10,000).
- **Not changed**: the `CHART` colors for the payoff lines and bars still use the earlier palette.
- Files were saved with Unix line endings so the diff shows only these changes.
- **Data file added**: `grad.school.data.csv` (7,354 rows, 1,283 schools; columns `INSTNM`, `CIPDESC`, `CREDDESC`, `EARN_MDN_*`) sits next to `app.R`. The hidden byte-order mark at the start of the file was removed so R reads the first column name correctly.

## Fixes to the original app
- **Load `openxlsx` properly / drop `install.packages()`**: the app no longer reinstalls packages on every launch. Shinyapps.io installs from `library()` calls.
- **Consistent column names**: the UI and server now use the same columns (`INSTNM`, `CIPDESC`, `EARN_MDN_4YR`) through constants at the top of the file.
- **School -> program dropdown**: the program list fills with the `CIPDESC` values for the chosen school (unique, sorted) and resets when the school changes.
- **Safer pre-fill**: cost, years and earnings only pre-fill when the column exists and the value is not `NA`.
- **RAP fixes**: RAP payment follows the salary slider; "Total interest paid" can no longer go negative.

## Features added
- **Current salary slider** (Income section) and an expected-change row in the monthly summary.
- **Work-while-in-school option** with a "share of current income kept" slider.
- **Payoff chart** (replaced "Total balance over time"): cumulative after-tax earnings for three paths (stay in current job, school and stop working, school and keep working) with a 2.5% annual raise. Subtracts loan payments (after school plus grace period) and out-of-pocket school costs.
- **Payoff years**: first year after graduation when each school path catches up to staying put. The x-axis of the chart ends at the "stop working" payoff year.
- **Top boxes** now show years to payoff (stop working), years to payoff (keep working), and monthly take-home left over.
- **Funding messages** (gap or over-borrowing) show in `#C00000`.

## Simplifications
- **Tax slider removed**: replaced by `TAX_RATE <- 22` near the top of the file.
- **"Years to project" slider removed**: replaced by `HORIZON <- 40`.
- **Total monthly loan payment box removed** (still in the budget chart and tables).
- **Layout order**: payoff chart, monthly income chart, loan details, monthly summary.

## Data file
- The app reads `grad.school.data.csv` from the same folder as `app.R` and stops with a clear message if it is missing.

## Look and feel
- Navy header band, card layout, branded sliders, tables and chart colors. All colors live in the `PAL` and `CHART` blocks at the top of `app.R`.
- An HTML-example-inspired style was tried and dropped.
