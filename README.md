# cba.ed.calculator
This code contains both UI and server code separately and combined. 
It is an RShiny app that dsplays a calculator. 
The calculator pulls from College Scorecard data to input projected earnings and cost of attendance figures for a user's selected college and program.
Monthly budget outlay data is pulled using user's selected post-college county
The calculator allows the user to input figures for loans and other budget variables.
The calculator outputs the monthly budget outlays including net savings based on these inputs including timeline to pay off any loans

## Running the latest version
The latest version is `Ed Funding Calculator/ED Calculator_4.2.R`. It needs the `shiny` and `ggplot2` packages and reads `grad.school.data.csv` from the same folder. That file must include the `INSTNM`, `CREDDESC`, `CIPDESC` and `EARN_MDN_4YR` columns.

## Changelog

### 4.2
**Degree type selection**
- Added a **Degree type** dropdown between School and Program. Its values come from the `CREDDESC` column of `grad.school.data.csv`.
- The dropdowns now narrow in order: picking a school lists that school's degree types, and picking a degree type lists only the programs (`CIPDESC`) offered at that degree level.
- Earnings, cost and program-length pre-fills now match on school, degree type and program together. Before, the app used the first row with a matching program name, which could come from the wrong degree level.

**Federal loan limits under OBBBA**
- Federal Direct Unsubsidized loans are now capped at the One Big Beautiful Bill Act limits for students starting on or after July 1, 2026:

  | Degree level | Annual limit | Aggregate limit |
  |---|---|---|
  | Graduate (e.g. master's) | $20,500 | $100,000 |
  | Professional (e.g. MD, JD, PharmD) | $50,000 | $200,000 |

  All federal student loans together, including undergraduate loans, are also capped at a $257,500 lifetime limit.
- A new **Degree level for federal loan limits** setting (Graduate / Professional) is set automatically when a degree type is picked: "First Professional Degree" counts as Professional and everything else as Graduate. Users can change it by hand, for example for a Clinical Psychology PhD.
- A new **Existing federal student loans** input counts prior borrowing, such as undergraduate loans, against the lifetime limit.
- The federal cap for a program is the smallest of: the annual limit × years in school, the aggregate limit, or what's left of the lifetime limit.
- When the federal amounts entered are over the cap, the loans are filled in order (Loan 1 first) and the excess is left out of the calculations. A red note under the loan inputs shows the amount over, the loan table shows "capped from $X", and the funding message counts the excess as a funding gap to be covered privately.
- All limits are set as constants (`FED_LIMITS`, `FED_LIFETIME`, `PROF_PATTERN`) near the top of the file.
- Not modeled: reduced limits for part-time students, legacy rules for students who borrowed before July 1, 2026, and lower limits set by individual schools.
