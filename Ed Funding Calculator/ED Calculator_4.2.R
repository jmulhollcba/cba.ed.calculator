# Post-Graduation Monthly Budget Calculator
# -----------------------------------------
# Install dependencies once:
#   install.packages(c("shiny", "ggplot2"))
# Run with: shiny::runApp("app.R")

library(shiny)
library(ggplot2)

# ---- Lookup table -----------------------------------------------------------
# The file must be in the same folder as app.R (and included when deploying).
DATA_FILE <- "grad.school.data.csv"
if (!file.exists(DATA_FILE)) {
  stop("Data file not found. Put ", DATA_FILE, " in the same folder as app.R. ",
       "Current working directory: ", getwd())
}
school_data <- read.csv(DATA_FILE, stringsAsFactors = FALSE)

# Column names in the lookup file
COL_SCHOOL  <- "INSTNM"
COL_DEGREE  <- "CREDDESC"
COL_PROGRAM <- "CIPDESC"
EARN_COL    <- "EARN_MDN_4YR"

# Assumed total tax rate (federal + state + FICA, %). Used in the budget and
# payoff calculations. Change this one number to adjust it everywhere.
TAX_RATE <- 22

# Years projected in the payoff chart (replaces the old "years to project" slider)
HORIZON <- 40

# Federal Direct Unsubsidized loan limits under OBBBA (new borrowers starting
# on or after July 1, 2026). Grad PLUS is eliminated for new borrowers.
# Graduate (master's etc.): $20,500/yr, $100,000 aggregate.
# Professional (MD, JD, PharmD, DDS, etc.): $50,000/yr, $200,000 aggregate.
# Lifetime cap across all federal student loans (incl. undergrad, excl. Parent
# PLUS): $257,500.
FED_LIMITS <- list(
  Graduate     = list(annual = 20500, aggregate = 100000),
  Professional = list(annual = 50000, aggregate = 200000)
)
FED_LIFETIME <- 257500

# A degree type (CREDDESC) is treated as "Professional" for loan limits if it
# matches this pattern (e.g. "First Professional Degree"). The user can
# override the classification in the app.
PROF_PATTERN <- "professional degree"

# Optional columns used to pre-fill school costs. If a name below isn't in your
# file, that pre-fill is simply skipped (no error). Edit to match your headers.
COL_TUITION    <- "tuition_per_year"
COL_ROOM_BOARD <- "room_board_per_year"
COL_YEARS      <- "program_years"

# Safely read a numeric value from a one-row data frame (NA if missing)
get_num <- function(row, col) {
  if (!(col %in% names(row))) return(NA_real_)
  suppressWarnings(as.numeric(row[[col]][1]))
}

# ---- Helper functions -------------------------------------------------------

# Standard amortized monthly payment
monthly_payment <- function(principal, annual_rate, years) {
  n <- years * 12
  r <- annual_rate / 100 / 12
  if (n <= 0) return(0)
  if (r == 0) return(principal / n)
  principal * r / (1 - (1 + r)^(-n))
}

# Balance when repayment starts. If interest accrues during school and the
# grace period, it is added to the principal (capitalized) using simple interest.
starting_balance <- function(principal, annual_rate, accrue, years_in_school, grace_months) {
  if (!accrue) return(principal)
  years_accruing <- years_in_school + grace_months / 12
  principal * (1 + (annual_rate / 100) * years_accruing)
}

# RAP monthly payment (whole AGI x rate that rises 1 point per $10,000 band:
# $10,001-20,000 = 1% ... over $100,000 = 10%). AGI <= $10,000 pays $10/month.
# Annual amount / 12, minus $50 per dependent, $10/month minimum.
rap_payment <- function(agi, dependents = 0) {
  agi <- max(agi, 0)
  if (agi <= 10000) return(10)
  pct <- min(ceiling(agi / 10000) - 1, 10)
  max(10, agi * pct / 100 / 12 - 50 * dependents)
}

# Month-by-month balance for one RAP loan (30-year cap).
# Interest not covered by the payment is waived (balance never grows), and the
# principal match raises the principal reduction to at least `min_prin`.
rap_schedule <- function(start, annual_rate, payment, min_prin, max_months = 360) {
  r <- annual_rate / 100 / 12
  bal <- numeric(max_months + 1)
  paid <- numeric(max_months)
  bal[1] <- start
  for (m in seq_len(max_months)) {
    b <- bal[m]
    if (b <= 0.005) break
    interest <- b * r
    if (payment >= b + interest) {
      paid[m] <- b + interest
      bal[m + 1] <- 0
      next
    }
    principal <- max(payment - interest, min_prin, 0)
    bal[m + 1] <- max(b - principal, 0)
    paid[m] <- payment
  }
  list(bal = bal, paid = paid, n_paid = sum(paid > 0))
}

fmt_money <- function(x) paste0(ifelse(x < 0, "-$", "$"), formatC(abs(x), format = "f", digits = 0, big.mark = ","))

# ---- Look & feel ------------------------------------------------------------
# One place to change the colors. These are approximations of a navy/blue
# association style; replace the hex codes with your official brand colors and
# the whole app (page, cards, sliders, charts) updates.
PAL <- list(
  navy   = "#012169",  # header, headings, table headers
  blue   = "#418FDE",  # buttons, sliders, links, focus rings
  sky    = "#E8EFF8",  # light tint for nested panels and callouts
  bg     = "#F3F5F9",  # page background
  card   = "#FFFFFF",  # card background
  ink    = "#1B2430",  # body text
  muted  = "#5B6676",  # secondary text
  line   = "#D9DFE8",  # borders and gridlines
  accent = "#FDB827",  # thin accent rule under the header
  good   = "#1B7F3B",  # positive numbers
  bad    = "#C00000"   # warnings and negative numbers
)

# Chart colors (kept separate so the three payoff lines stay distinguishable)
CHART <- c(stay = "#C8A24A", stop = "#0B2A4A", work = "#2F80D0",
           expenses = "#1F5FA8", loans = "#0B2A4A", left = "#1B7F3B")

theme_app <- function() {
  theme_minimal(base_size = 13) +
    theme(
      text = element_text(color = PAL$ink),
      axis.text = element_text(color = PAL$muted),
      panel.grid.minor = element_blank(),
      panel.grid.major = element_line(color = PAL$line, linewidth = 0.4),
      legend.text = element_text(color = PAL$ink),
      plot.background = element_rect(fill = PAL$card, color = NA)
    )
}

app_css <- paste0(
  ":root{",
  "--navy:", PAL$navy, ";--blue:", PAL$blue, ";--sky:", PAL$sky, ";--bg:", PAL$bg, ";",
  "--card:", PAL$card, ";--ink:", PAL$ink, ";--muted:", PAL$muted, ";--line:", PAL$line, ";",
  "--accent:", PAL$accent, ";--good:", PAL$good, ";--bad:", PAL$bad, ";}",
  "
  body{background:var(--bg); color:var(--ink);
       font-family:'Source Sans 3','Segoe UI',Helvetica,Arial,sans-serif; font-size:15px;}
  .container-fluid{padding-left:0; padding-right:0;}

  /* Header band */
  .app-header{background:var(--navy); color:#fff; padding:26px 32px 22px;
              border-bottom:4px solid var(--accent); margin-bottom:26px;}
  .app-header .eyebrow{text-transform:uppercase; letter-spacing:.14em; font-size:12px;
                       font-weight:700; color:var(--accent); margin-bottom:6px;}
  .app-header h1{margin:0; font-size:30px; font-weight:700; letter-spacing:-.01em; color:#fff;}
  .app-header .tagline{margin:8px 0 0; font-size:15px; color:#C9D6E8; max-width:760px;}

  /* Layout gutters */
  .row{margin-left:0; margin-right:0; padding:0 24px;}
  .col-sm-4, .col-sm-8{padding-left:12px; padding-right:12px;}

  /* Sidebar */
  .well{background:var(--card); border:1px solid var(--line); border-radius:12px;
        box-shadow:0 1px 3px rgba(11,42,74,.06); padding:20px;}
  .well h4{margin:22px 0 12px; padding-bottom:8px; font-size:13px; font-weight:700;
           text-transform:uppercase; letter-spacing:.09em; color:var(--navy);
           border-bottom:2px solid var(--sky);}
  .well h4:first-child{margin-top:0;}
  .well hr{display:none;}
  .well .well{background:var(--sky); border:none; box-shadow:none; border-radius:10px; padding:14px;}
  .control-label{font-weight:600; font-size:13px; color:var(--ink);}
  .form-control, .selectize-input{border:1px solid var(--line); border-radius:8px; box-shadow:none;}
  .form-control:focus, .selectize-input.focus{border-color:var(--blue);
        box-shadow:0 0 0 3px rgba(31,95,168,.15);}
  input[type=radio], input[type=checkbox]{accent-color:var(--blue);}

  /* Sliders */
  .irs--shiny .irs-bar{background:var(--blue); border-color:var(--blue);}
  .irs--shiny .irs-handle{border-color:var(--blue); background:#fff;}
  .irs--shiny .irs-from, .irs--shiny .irs-to, .irs--shiny .irs-single{background:var(--blue);}
  .irs--shiny .irs-line{background:var(--line); border-color:var(--line);}

  /* KPI cards */
  .metric{background:var(--card); border:1px solid var(--line); border-top:4px solid var(--blue);
          border-radius:12px; padding:18px 14px 16px; margin-bottom:20px; text-align:center;
          box-shadow:0 1px 3px rgba(11,42,74,.06);}
  .metric h3{margin:0 0 4px; font-size:34px; font-weight:700; color:var(--navy); letter-spacing:-.02em;}
  .metric p{margin:0; color:var(--muted); font-size:12px; font-weight:600;
            text-transform:uppercase; letter-spacing:.07em;}
  .metric.good{border-top-color:var(--good);} .metric.good h3{color:var(--good);}
  .metric.bad{border-top-color:var(--bad);}   .metric.bad h3{color:var(--bad);}

  /* Content cards */
  .card-box{background:var(--card); border:1px solid var(--line); border-radius:12px;
            padding:20px 22px; margin-bottom:20px; box-shadow:0 1px 3px rgba(11,42,74,.06);}
  .card-box h4{margin:0 0 14px; font-size:18px; font-weight:700; color:var(--navy);}
  .funding-note{background:var(--sky); border-left:4px solid var(--blue); border-radius:8px;
                padding:12px 16px; margin-bottom:20px; color:var(--ink); font-size:14px;}
  .note-small{font-size:12px; color:var(--muted); margin-top:6px;}

  /* Tables */
  .card-box table{width:100%; border-collapse:collapse; font-size:14px;}
  .card-box th{background:var(--navy); color:#fff; font-weight:600; padding:9px 12px; text-align:left;
               border:none;}
  .card-box td{padding:8px 12px; border-top:1px solid var(--line);}
  .card-box tr:nth-child(even) td{background:#F8FAFC;}
  .card-box table.table{margin-bottom:0;}

  /* Footer */
  .app-footer{padding:8px 32px 32px; color:var(--muted); font-size:12px; max-width:900px;}

  @media (max-width: 767px){
    .app-header{padding:20px 18px;} .app-header h1{font-size:24px;}
    .row{padding:0 12px;} .metric h3{font-size:28px;}
  }
  ")

# ---- UI ---------------------------------------------------------------------

ui <- fluidPage(
  title = "Graduate School Payoff & Budget Calculator",
  tags$head(
    tags$link(rel = "preconnect", href = "https://fonts.googleapis.com"),
    tags$link(rel = "stylesheet",
              href = "https://fonts.googleapis.com/css2?family=Source+Sans+3:wght@400;600;700&display=swap"),
    tags$style(HTML(app_css))
  ),
  div(class = "app-header",
      div(class = "eyebrow", "Education Funding"),
      h1("Post-Graduation Payoff & Budget Calculator"),
      p(class = "tagline",
        "Compare staying in your current job with going back to school, see how long it takes ",
        "to pay off, and check what a typical month looks like once loans begin.")),
  sidebarLayout(
    sidebarPanel(
      width = 4,
      
      h4("1. School & Program (optional)"),
      selectInput("school",
                  "School",
                  choices = c("Start typing to seach for your school" = "",
                              sort(unique(school_data[[COL_SCHOOL]])))),
      selectInput("degree",
                  "Degree type",
                  choices = c("Select a school first" = "")),
      selectInput("program",
                  "Program",
                  choices = c("Select a degree type first" = "")),
      uiOutput("lookup_note"),
      
      hr(),
      h4("2. Income"),
      sliderInput("current_salary", "Current annual gross salary ($)", 0, 500000, 50000, step = 5000),
      sliderInput("salary", "Expected annual gross salary (slider set to Median Earnings for graduates of your Selected school and program)", 0, 500000, 75000, step = 5000),
      sliderInput("retirement", "Pre-tax retirement contribution (% of gross)", 0, 20, 3, step = 0.5),
      radioButtons("work_school", "Will you keep working while in school?",
                   choices = c("No", "Yes"), selected = "No", inline = TRUE),
      conditionalPanel(
        condition = "input.work_school == 'Yes'",
        sliderInput("work_pct", "Share of current income you'll keep earning while in school (%)",
                    0, 100, 100, step = 5)
      ),
      
      hr(),
      h4("3. School Costs"),
      numericInput("cost_per_year", "Total cost of attendance per year ($)", 30000, min = 0, step = 500),
      numericInput("years_school", "Years in school", 2, min = 1, max = 10, step = 0.5),
      numericInput("grants", "Total scholarships & grants ($)", 0, min = 0, step = 500),
      numericInput("savings", "Savings / family contributions / work earnings ($)", 0, min = 0, step = 500),
      
      hr(),
      h4("4. Loans"),
      radioButtons("fed_level", "Degree level for federal loan limits",
                   choices = c("Graduate (e.g. master's)" = "Graduate",
                               "Professional (e.g. MD, JD, PharmD)" = "Professional"),
                   selected = "Graduate"),
      numericInput("prior_fed", "Existing federal student loans, e.g. undergrad ($)",
                   0, min = 0, step = 500),
      numericInput("n_loans", "Number of loans", 2, min = 0, max = 6, step = 1),
      checkboxInput("accrue", "Interest accrues while in school (unsubsidized / private)", TRUE),
      numericInput("grace", "Grace period after graduation (months)", 6, min = 0, max = 24, step = 1),
      uiOutput("loan_inputs"),
      uiOutput("fed_limit_note"),

      hr(),
      h4("5. Monthly Expenses"),
      numericInput("rent", "Rent ($)", 1500, min = 0, step = 25),
      numericInput("utilities", "Utilities & internet ($)", 150, min = 0, step = 10),
      numericInput("groceries", "Groceries ($)", 400, min = 0, step = 10),
      numericInput("transport", "Transportation (car, gas, transit) ($)", 250, min = 0, step = 10),
      numericInput("insurance", "Health / renter's / car insurance ($)", 200, min = 0, step = 10),
      numericInput("phone", "Phone ($)", 60, min = 0, step = 5),
      numericInput("subs", "Subscriptions & entertainment ($)", 100, min = 0, step = 5),
      numericInput("dining", "Dining out & misc. ($)", 250, min = 0, step = 10),
      numericInput("other", "Other ($)", 100, min = 0, step = 10)
    ),
    
    mainPanel(
      width = 8,
      fluidRow(
        column(4, uiOutput("box_payoff_stop")),
        column(4, uiOutput("box_payoff_work")),
        column(4, uiOutput("box_left"))
      ),
      uiOutput("funding_msg"),
      div(class = "card-box",
          h4("Payoff: cumulative net earnings over time"),
          plotOutput("payoff_plot", height = "360px"),
          uiOutput("payoff_msg")),
      div(class = "card-box",
          h4("Where your monthly income goes"),
          plotOutput("budget_plot", height = "320px")),
      div(class = "card-box",
          h4("Loan details"),
          tableOutput("loan_table")),
      div(class = "card-box",
          h4("Monthly summary"),
          tableOutput("summary_table"))
    )
  ),
  div(class = "app-footer",
      "For illustration only. Results are estimates based on the figures you enter, a flat ",
      "assumed tax rate and a 2.5% annual raise, and are not financial advice.")
)

# ---- Server -----------------------------------------------------------------

server <- function(input, output, session) {
  
  # --- School / program lookup ---
  
  # When the school changes, update the degree-type dropdown and reset program
  observeEvent(input$school, {
    degs <- sort(unique(school_data[[COL_DEGREE]][school_data[[COL_SCHOOL]] == input$school]))
    label <- if (length(degs) == 0) "Select a school first" else "Select a degree type"
    updateSelectInput(session, "degree", choices = c(setNames("", label), degs))
    updateSelectInput(session, "program", choices = c("Select a degree type first" = ""))
  })

  # When the degree type changes, update the program dropdown
  observeEvent(input$degree, {
    progs <- sort(unique(school_data[[COL_PROGRAM]][school_data[[COL_SCHOOL]] == input$school &
                                                      school_data[[COL_DEGREE]] == input$degree]))
    label <- if (length(progs) == 0) "Select a degree type first" else "Select a program"
    updateSelectInput(session, "program", choices = c(setNames("", label), progs))
    # Set the federal loan-limit level from the degree type (user can override)
    if (nzchar(input$degree)) {
      lvl <- if (grepl(PROF_PATTERN, input$degree, ignore.case = TRUE)) "Professional" else "Graduate"
      updateRadioButtons(session, "fed_level", selected = lvl)
    }
  })

  # The matching row of the lookup table (only when all three are chosen)
  selected_row <- reactive({
    req(input$school, input$degree, input$program)
    rows <- school_data[school_data[[COL_SCHOOL]] == input$school &
                          school_data[[COL_DEGREE]] == input$degree &
                          school_data[[COL_PROGRAM]] == input$program, ]
    req(nrow(rows) > 0)
    rows[1, ]
  })
  
  # Populate the manual inputs with the looked-up values.
  # The user can still edit them afterward.
  observeEvent(selected_row(), {
    r <- selected_row()
    
    earn <- get_num(r, EARN_COL)
    if (!is.na(earn)) updateSliderInput(session, "salary", value = earn)
    
    cost <- get_num(r, COL_TUITION) + get_num(r, COL_ROOM_BOARD)
    if (!is.na(cost)) updateNumericInput(session, "cost_per_year", value = cost)
    
    yrs <- get_num(r, COL_YEARS)
    if (!is.na(yrs)) updateNumericInput(session, "years_school", value = yrs)
  })
  
  output$lookup_note <- renderUI({
    req(selected_row())
    div(style = "font-size:12px; color:#666; margin-bottom:8px;",
        "Pre-filled from lookup table where data is available. You can edit any value below.")
  })
  
  # Dynamic loan inputs
  output$loan_inputs <- renderUI({
    n <- input$n_loans
    req(n)
    if (n < 1) return(NULL)
    defaults_amt  <- c(5500, 5000, 0, 0, 0, 0)
    defaults_rate <- c(6.5, 7.5, 6.5, 6.5, 6.5, 6.5)
    lapply(seq_len(n), function(i) {
      type_id <- paste0("loan_type_", i)
      plan_id <- paste0("loan_plan_", i)
      wellPanel(
        strong(paste("Loan", i)),
        selectInput(type_id, "Loan type", choices = c("Federal", "Private")),
        conditionalPanel(
          condition = sprintf("input.%s == 'Federal'", type_id),
          selectInput(plan_id, "Repayment plan",
                      choices = c("Standard" = "Standard", "RAP" = "RAP"))
        ),
        numericInput(paste0("loan_amt_", i), "Amount borrowed ($)", defaults_amt[i], min = 0, step = 500),
        numericInput(paste0("loan_rate_", i), "Annual interest rate (%)", defaults_rate[i], min = 0, max = 30, step = 0.1),
        # RAP has no fixed term (30-year cap), so hide the term for RAP loans
        conditionalPanel(
          condition = sprintf("!(input.%s == 'Federal' && input.%s == 'RAP')", type_id, plan_id),
          numericInput(paste0("loan_term_", i), "Repayment term (years)", 10, min = 1, max = 30, step = 1)
        )
      )
    })
  })
  
  # Maximum federal borrowing for this program under OBBBA:
  # the smallest of (annual limit x years in school), the aggregate limit for
  # the degree level, and what's left under the $257,500 lifetime cap.
  fed_cap <- reactive({
    lvl <- if (is.null(input$fed_level)) "Graduate" else input$fed_level
    lim <- FED_LIMITS[[lvl]]
    yrs <- if (is.na(input$years_school)) 0 else input$years_school
    prior <- if (is.na(input$prior_fed)) 0 else input$prior_fed
    by_year  <- lim$annual * yrs
    lifetime <- max(FED_LIFETIME - prior, 0)
    list(level = lvl, annual = lim$annual, aggregate = lim$aggregate,
         by_year = by_year, lifetime = lifetime,
         cap = min(by_year, lim$aggregate, lifetime))
  })

  output$fed_limit_note <- renderUI({
    fc <- fed_cap()
    l <- loans()
    fed <- l$Plan != "Private"
    requested <- sum(l$Requested[fed])
    allowed   <- sum(l$Borrowed[fed])
    base <- paste0(fc$level, " limit: ", fmt_money(fc$annual), "/yr, ",
                   fmt_money(fc$aggregate), " aggregate. Max federal for this program: ",
                   fmt_money(fc$cap), ".")
    over <- if (requested - allowed > 0.5) {
      span(style = paste0("color:", PAL$bad, "; font-weight:600;"),
           " Federal amounts entered exceed the limit by ", fmt_money(requested - allowed),
           ". Only ", fmt_money(allowed), " is used; cover the rest with a private loan or other funds.")
    }
    div(class = "note-small", style = "margin-bottom:8px;", base, over)
  })

  # Loan table
  loans <- reactive({
    n <- input$n_loans
    req(n)
    if (n < 1) {
      return(data.frame(Loan = character(), Plan = character(), Requested = numeric(),
                        Borrowed = numeric(),
                        Rate = numeric(), Term = numeric(), StartBal = numeric(),
                        Payment = numeric(), MinPrin = numeric(), TotalInterest = numeric()))
    }
    # Federal amounts are capped at the OBBBA limit, filled in loan order
    # (Loan 1 first). Anything above the cap is dropped from the calculation.
    fed_room <- fed_cap()$cap
    rows <- lapply(seq_len(n), function(i) {
      type <- input[[paste0("loan_type_", i)]]
      amt  <- input[[paste0("loan_amt_", i)]]
      rate <- input[[paste0("loan_rate_", i)]]
      term <- input[[paste0("loan_term_", i)]]
      req(type, amt, rate, term)
      requested <- amt
      if (type == "Federal") {
        amt <- min(amt, fed_room)
        fed_room <<- fed_room - amt
      }
      plan <- if (type == "Federal") input[[paste0("loan_plan_", i)]] else "Private"
      if (is.null(plan)) plan <- "Standard"
      start <- starting_balance(amt, rate, input$accrue, input$years_school, input$grace)
      pay   <- monthly_payment(start, rate, term)
      data.frame(
        Loan = paste("Loan", i),
        Plan = plan,
        Requested = requested,
        Borrowed = amt,
        Rate = rate,
        Term = term,
        StartBal = start,
        Payment = pay,
        MinPrin = 0,
        TotalInterest = pay * term * 12 - amt  # includes interest accrued in school
      )
    })
    out <- do.call(rbind, rows)
    
    # RAP loans: one RAP payment (no dependents, AGI = expected salary) covers
    # all RAP loans, split by starting balance.
    is_rap <- out$Plan == "RAP"
    if (any(is_rap)) {
      total_pay <- rap_payment(input$salary, dependents = 0)
      rap_total_bal <- sum(out$StartBal[is_rap])
      for (i in which(is_rap)) {
        share <- if (rap_total_bal > 0) out$StartBal[i] / rap_total_bal else 0
        sch <- rap_schedule(out$StartBal[i], out$Rate[i], total_pay * share, min(50, total_pay) * share)
        out$Payment[i] <- total_pay * share
        out$MinPrin[i] <- min(50, total_pay) * share
        out$Term[i] <- as.numeric(sch$n_paid) / 12
        out$TotalInterest[i] <- max(0, sum(sch$paid) - out$Borrowed[i])
      }
    }
    out
  })
  
  # Core budget calculations
  budget <- reactive({
    gross_m      <- input$salary / 12
    retirement_m <- gross_m * input$retirement / 100
    taxable_m    <- gross_m - retirement_m
    tax_m        <- taxable_m * TAX_RATE / 100
    net_m        <- taxable_m - tax_m
    loan_pay_m   <- sum(loans()$Payment)
    expenses     <- c(
      Rent = input$rent, Utilities = input$utilities, Groceries = input$groceries,
      Transportation = input$transport, Insurance = input$insurance, Phone = input$phone,
      Subscriptions = input$subs, Dining = input$dining, Other = input$other
    )
    expenses_m <- sum(expenses)
    list(
      gross = gross_m, retirement = retirement_m, tax = tax_m, net = net_m,
      loan_pay = loan_pay_m, expenses = expenses, expenses_total = expenses_m,
      left = net_m - loan_pay_m - expenses_m
    )
  })
  
  # Metric boxes
  output$box_left <- renderUI({
    b <- budget()
    div(class = paste("metric", ifelse(b$left >= 0, "good", "bad")),
        h3(fmt_money(b$left)), p("Monthly take-home left over"))
  })
  
  # Years (from today) until each school path catches up to staying in the
  # current job. NA means it doesn't catch up within the projection period.
  breakeven <- reactive({
    d <- payoff_data()
    first_year <- function(s) {
      i <- which(d$Year > input$years_school & s >= d$stay)
      if (length(i) == 0) NA_real_ else d$Year[i[1]]
    }
    list(nowork = first_year(d$school_nowork), work = first_year(d$school_work))
  })
  
  show_years <- function(x) if (is.na(x)) paste0(HORIZON, "+ yrs") else sprintf("%.1f yrs", x)
  
  output$box_payoff_stop <- renderUI({
    div(class = "metric", h3(show_years(breakeven()$nowork)),
        p("Years to payoff: stop working"))
  })
  output$box_payoff_work <- renderUI({
    div(class = "metric", h3(show_years(breakeven()$work)),
        p("Years to payoff: keep working"))
  })
  
  # Funding check
  output$funding_msg <- renderUI({
    total_cost <- input$cost_per_year * input$years_school
    need <- total_cost - input$grants - input$savings
    borrowed <- sum(loans()$Borrowed)
    gap <- need - borrowed
    msg <- paste0(
      "Total cost: ", fmt_money(total_cost),
      " | After grants & savings, you need to cover: ", fmt_money(max(need, 0)),
      " | Borrowed: ", fmt_money(borrowed)
    )
    warn <- if (gap > 1) {
      paste0(" \u26A0 You have a ", fmt_money(gap), " funding gap (unaccounted-for costs).")
    } else if (gap < -1) {
      paste0(" You're borrowing ", fmt_money(-gap), " more than needed.")
    } else ""
    # Both funding warnings (gap or over-borrowing) show in red
    div(class = "funding-note", msg,
        strong(span(style = paste0("color:", PAL$bad, ";"), warn)))
  })
  
  # Budget plot
  output$budget_plot <- renderPlot({
    b <- budget()
    df <- data.frame(
      Category = c(names(b$expenses), "Student loans", "Left over"),
      Amount = c(unname(b$expenses), b$loan_pay, max(b$left, 0))
    )
    df$Category <- factor(df$Category, levels = rev(df$Category))
    df$Type <- ifelse(df$Category == "Left over", "Left over",
                      ifelse(df$Category == "Student loans", "Loans", "Expenses"))
    ggplot(df, aes(Category, Amount, fill = Type)) +
      geom_col() +
      geom_text(aes(label = fmt_money(Amount)), hjust = -0.1, size = 3.5) +
      coord_flip() +
      scale_fill_manual(values = c(Expenses = CHART[["expenses"]], Loans = CHART[["loans"]],
                                   `Left over` = CHART[["left"]])) +
      scale_y_continuous(expand = expansion(mult = c(0, 0.2))) +
      labs(x = NULL, y = "Dollars per month", fill = NULL) +
      theme_app()
  })
  
  # Summary table
  output$summary_table <- renderTable({
    b <- budget()
    dti <- if (b$gross > 0) b$loan_pay / b$gross * 100 else NA
    change <- input$salary - input$current_salary
    change_pct <- if (input$current_salary > 0) change / input$current_salary * 100 else NA
    data.frame(
      Item = c("Gross monthly income", "Pre-tax retirement", "Estimated taxes",
               "Net (take-home) income", "Student loan payments", "Living expenses",
               "Left over", "Loan payment as % of gross income",
               "Current annual salary", "Expected salary change vs. current"),
      Amount = c(fmt_money(b$gross), paste0("-", fmt_money(b$retirement)), paste0("-", fmt_money(b$tax)),
                 fmt_money(b$net), paste0("-", fmt_money(b$loan_pay)),
                 paste0("-", fmt_money(b$expenses_total)), fmt_money(b$left),
                 sprintf("%.1f%%", dti),
                 fmt_money(input$current_salary),
                 paste0(fmt_money(change),
                        ifelse(is.na(change_pct), "", sprintf(" (%+.1f%%)", change_pct))))
    )
  }, striped = TRUE, spacing = "s", width = "100%")
  
  # Loan detail table
  output$loan_table <- renderTable({
    l <- loans()
    if (nrow(l) == 0) return(data.frame(Message = "No loans entered."))
    out <- data.frame(
      Loan = l$Loan,
      `Type / plan` = ifelse(l$Plan == "Private", "Private", paste("Federal -", l$Plan)),
      Borrowed = ifelse(l$Requested - l$Borrowed > 0.5,
                        paste0(fmt_money(l$Borrowed), " (capped from ", fmt_money(l$Requested), ")"),
                        fmt_money(l$Borrowed)),
      `Rate (%)` = sprintf("%.2f", l$Rate),
      `Term (yrs)` = ifelse(l$Plan == "RAP", sprintf("%.1f", l$Term), as.character(l$Term)),
      `Balance at repayment start` = fmt_money(l$StartBal),
      `Monthly payment` = fmt_money(l$Payment),
      `Total interest paid` = fmt_money(l$TotalInterest),
      check.names = FALSE
    )
    out
  }, striped = TRUE, spacing = "s", width = "100%")
  
  # ---- Payoff model ---------------------------------------------------------
  # Monthly cash-flow model for three paths, accumulated over the horizon
  payoff_data <- reactive({
    req(input$work_school)
    l <- loans()
    N <- round(HORIZON * 12)
    t <- seq_len(N)
    S <- max(round(input$years_school * 12), 1)   # months in school
    G <- input$grace
    keep  <- 1 - TAX_RATE / 100
    raise <- 1.025
    in_school <- t <= S
    work_share <- if (input$work_school == "Yes") input$work_pct / 100 else 1
    
    # Monthly after-tax earnings
    earn_stay <- input$current_salary / 12 * raise^((t - 1) %/% 12) * keep
    earn_post <- input$salary / 12 * raise^pmax((t - S - 1) %/% 12, 0) * keep
    
    # Loan payments start after school + grace period and run for each loan's term
    loan_pay <- numeric(N)
    for (i in seq_len(nrow(l))) {
      idx <- t >= S + G + 1 & t <= S + G + round(l$Term[i] * 12)
      loan_pay[idx] <- loan_pay[idx] + l$Payment[i]
    }
    
    # Costs not covered by grants or loans, spread over the school months
    total_cost <- input$cost_per_year * input$years_school
    out_of_pocket <- max(total_cost - input$grants - sum(l$Borrowed), 0)
    school_cost <- ifelse(in_school, out_of_pocket / S, 0)
    
    net_nowork <- ifelse(in_school, 0, earn_post) - school_cost - loan_pay
    net_work   <- ifelse(in_school, earn_stay * work_share, earn_post) - school_cost - loan_pay
    
    data.frame(
      Year = c(0, t / 12),
      stay = c(0, cumsum(earn_stay)),
      school_nowork = c(0, cumsum(net_nowork)),
      school_work = c(0, cumsum(net_work))
    )
  })
  
  output$payoff_plot <- renderPlot({
    d <- payoff_data()
    chosen <- if (input$work_school == "Yes") "School + keep working" else "School, stop working"
    lv <- c("Stay in current job", "School, stop working", "School + keep working")
    long <- data.frame(
      Year = rep(d$Year, 3),
      Cumulative = c(d$stay, d$school_nowork, d$school_work),
      Scenario = factor(rep(lv, each = nrow(d)), levels = lv)
    )
    long$Chosen <- long$Scenario == chosen
    
    # X-axis ends at the "stop working" payoff year (falls back to the full
    # projection if that path never catches up). Trimming the data, rather than
    # just zooming, lets the y-axis fit the visible range.
    x_max <- breakeven()$nowork
    if (is.na(x_max)) x_max <- HORIZON
    long <- long[long$Year <= x_max, ]
    
    ggplot(long, aes(Year, Cumulative, color = Scenario, linewidth = Chosen)) +
      geom_hline(yintercept = 0, color = "grey60") +
      geom_line() +
      scale_x_continuous(limits = c(0, x_max), expand = expansion(mult = c(0, 0.02))) +
      scale_linewidth_manual(values = c(`TRUE` = 1.6, `FALSE` = 0.8), guide = "none") +
      scale_color_manual(values = c("Stay in current job" = CHART[["stay"]],
                                    "School, stop working" = CHART[["stop"]],
                                    "School + keep working" = CHART[["work"]])) +
      scale_y_continuous(labels = function(x) fmt_money(x)) +
      labs(x = "Years from today",
           y = "Cumulative net earnings (after tax, loan payments, school costs)",
           color = NULL) +
      theme_app() +
      theme(legend.position = "bottom")
  })
  
  output$payoff_msg <- renderUI({
    d <- payoff_data()
    end <- nrow(d)
    be_all <- breakeven()
    be <- function(x) {
      if (is.na(x)) "does not catch up within the projection period"
      else sprintf("catches up to staying put after about %.1f years", x)
    }
    tagList(
      p(strong("School, stop working: "), be(be_all$nowork),
        "; difference at year ", HORIZON, ": ",
        fmt_money(d$school_nowork[end] - d$stay[end])),
      p(strong("School + keep working: "), be(be_all$work),
        "; difference at year ", HORIZON, ": ",
        fmt_money(d$school_work[end] - d$stay[end])),
      p(class = "note-small",
        "Assumes a 2.5% annual raise in every scenario, your tax rate applied to all earnings, ",
        "and the same living expenses across paths.")
    )
  })
}

shinyApp(ui, server)