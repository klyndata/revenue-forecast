source("global.R")

slider <- function(id, label, min, max, step, pre = NULL, post = NULL) {
  sliderInput(id, label, min = min, max = max, value = defaults[[id]], step = step,
              pre = pre, post = post, sep = ",", ticks = FALSE)
}

# A slider with its one-line explanation underneath
assumption <- function(slider, note) div(slider, p(class = "note", note))

card <- function(...) div(class = "card", ...)

chart_card <- function(id, title, subtitle, color) {
  div(class = "card chart", style = paste0("border-top-color:", color),
      h3(title), p(class = "note", subtitle),
      plotly::plotlyOutput(id, height = "280px"))
}

milestone <- function(year, title, ...) {
  tags$tr(tags$td(class = "when", year), tags$td(tags$b(title), tags$ul(...)))
}

# Top command bar
top_bar <- tags$header(
  class = "topbar",
  span(class = "brand", "Example Business"),
  span(class = "app-name", "Financial Model"),
  div(class = "commands",
      actionLink("reset", "Reset", icon = icon("rotate-left")),
      downloadLink("download", tagList(icon("download"), "Download CSV")))
)

after_ivd <- tabPanel(
  "After IVD", icon = icon("chart-line"),
  div(class = "page-title", h1("After IVD"),
      span("Revenue from Test A and Test B after regulatory clearance")),

  card(
    h2("Assumptions"),
    p(class = "note", "Sliders start at the projected case. Move them to build your own scenario."),
    div(class = "sliders",
        assumption(slider("reimbursement_per_test", "Reimbursement per test", 2000, 8000, 100, pre = "$"),
                   "What labs are paid."),
        assumption(slider("share_of_reimbursement", "Share of reimbursement", 50, 80, 1, post = "%"),
                   "The part labs pay to Example Business."),
        assumption(slider("reimburse_code_months", "Reimbursement code", 6, 30, 1, post = " mo"),
                   "Until it\u2019s in place, revenue is $1,000 per test."),
        assumption(slider("market_pen", "Market penetration", 1, 5, 0.5, post = "%"),
                   "Eligible patients added each year."),
        assumption(slider("cogs_per_test", "COGS per test", 4, 15, 1, pre = "$"),
                   "Cost to make each test."),
        assumption(slider("customer_support_costs", "Sales & support per test", 10, 250, 10, pre = "$"),
                   "Includes marketing.")),
    div(class = "result",
        span(class = "value", textOutput("revenue_per_test", inline = TRUE)),
        "revenue per test once the code is in place (reimbursement \u00d7 share)")
  ),

  div(class = "section-head",
      h2("Annual revenue"),
      div(class = "key",
          span(span(class = "k k-band"), "Low to high range"),
          span(span(class = "k k-proj"), "Projected"),
          span(span(class = "k k-you"), "Your scenario"),
          span(class = "unit", "$ millions, log scale"))),
  div(class = "charts",
      chart_card("dat_plotly", "Gross revenue", "All revenue", measures$AGR$color),
      chart_card("dat_plotly_anr1", "Net revenue 1", "Revenue \u2212 COGS", measures$ANR$color),
      chart_card("dat_plotly_anr2", "Net revenue 2", "Revenue \u2212 COGS \u2212 sales & support",
                 measures$`ANR 2`$color)),

  card(
    h2("All numbers by year"),
    div(class = "table-wrap", uiOutput("dat_table")),
    p(class = "note", "Assumes 800,000 breast cancer diagnoses a year, growing 0.5% a year, with 80% eligible. ",
      "Each patient takes both tests. Year 0 is the same in every case.")
  )
)

before_ivd <- tabPanel(
  "Before IVD", icon = icon("flag"),
  div(class = "page-title", h1("Before IVD"), span("Expected milestones for Test A and Test B")),
  card(tags$table(
    class = "milestones",
    milestone("Year 1", "Launch as a Lab Developed Test (LDT) with clinical labs",
              tags$li("Expected to break even with two CLIA labs.")),
    milestone("Year 2", "Launch as Clinical Trial Assays (CTA) for pharma trials",
              tags$li("Establishes the tests in major medical centers and adds a second revenue stream.")),
    milestone("Year 3", "Full commercial IVD launch in the US and Europe",
              tags$li("Clinical study of about 30\u201340 patients in Year 1, submission in Year 2, clearance expected in Year 3."),
              tags$li("Already in place: CE IVD for the software, an ISO 13485 quality system, and kit manufacturing experience."))
  ))
)

ui <- fluidPage(
  title = "Example Business \u2013 Financial Model",
  tags$head(tags$link(rel = "stylesheet", href = "report.css"), visit_beacon("revenue-forecast")),
  error_cathing_mod_ui("error_catching"),
  top_bar,
  # Left menu and pages
  div(class = "shell", navlistPanel(id = "page", well = FALSE, widths = c(2, 10), after_ivd, before_ivd)),
  tags$footer(class = "source",
              "Source: Example Business internal financial model (2023). Forecasts, not results.",
              more_work("revenue"))
)
