options(shiny.sanitize.errors = FALSE)
source("global.R")

slider <- function(id, label, min, max, step, pre = NULL, post = NULL, sep = ",") {
  sliderInput(id, label, min = min, max = max, value = defaults[[id]], step = step,
              pre = pre, post = post, sep = sep, ticks = FALSE, width = "100%")
}

note <- function(title, ...) tags$details(class = "note", tags$summary(title), div(...))

ui <- bslib::page_fluid(
  title = "Example Business – Patients and revenue after clearance",
  theme = bslib::bs_theme(
    version = 5, bg = "#ffffff", fg = viz$ink, primary = viz$scenario,
    base_font = bslib::font_collection("-apple-system", "BlinkMacSystemFont", "Segoe UI",
                                       "Helvetica Neue", "Arial", "sans-serif"),
    "font-size-base" = "0.94rem", "border-radius" = "4px"
  ),
  tags$head(tags$link(rel = "stylesheet", href = "report.css"), visit_beacon("revenue-forecast")),
  error_cathing_mod_ui("error_catching"),

  div(class = "report",
      # ---------------------------------------------------------------- Masthead
      tags$header(class = "masthead",
                  div(class = "kicker", tags$strong("Example Business"), " · Forecast"),
                  h1("Patients reached and revenue in the eight years after clearance"),
                  p(class = "dek",
                    "Example Business sells two diagnostic tests, Test A and Test B. ",
                    "Change the assumptions on the left to compare your own forecast with the company’s.")),

      bslib::navset_underline(
        id = "tabs",
        # ============================================================ After clearance
        bslib::nav_panel(
          "After clearance",
          div(class = "layout",

              # ---- Assumptions (sticky on wide screens)
              tags$aside(class = "controls",
                         h2("Your assumptions"),
                         actionLink("reset", "Reset to the company’s projected case"),
                         div(class = "group-label", "Price"),
                         slider("reimbursement_per_test", "Insurer payment per test", 2000, 8000, 100, pre = "$"),
                         slider("share_of_reimbursement", "Share kept by Example Business", 50, 80, 1, post = "%"),
                         div(class = "equation", uiOutput("unit_equation")),
                         div(class = "group-label", "Growth"),
                         slider("reimburse_code_months", "Months until insurers set a dedicated payment code", 6, 30, 1, post = " mo"),
                         slider("market_pen", "Share of eligible patients added each year", 1, 5, 0.5, post = "%"),
                         div(class = "group-label", "Costs per test"),
                         slider("cogs_per_test", "Cost to make", 4, 15, 1, pre = "$"),
                         slider("customer_support_costs", "Sales, marketing and support", 10, 250, 10, pre = "$")),

              div(class = "results",
                  # ---- The finding, in words and three numbers
                  tags$section(class = "lead", uiOutput("headline")),

                  # ---- Patients
                  tags$section(class = "fig",
                               h2("Share of eligible patients tested in Year 8"),
                               uiOutput("waffles")),

                  # ---- Revenue
                  tags$section(
                    class = "fig",
                    h2("Revenue per year, $ millions"),
                    div(class = "key",
                        span(class = "ki", span(class = "k k-band"), "Company’s low-to-high range"),
                        span(class = "ki", span(class = "k k-proj"), "Company’s projected case"),
                        span(class = "ki", span(class = "k k-you"), "Your scenario")),
                    plotly::plotlyOutput("dat_plotly", height = "300px"),
                    p(class = "caption", uiOutput("caption", inline = TRUE))
                  ),

                  # ---- Table view: every plotted value
                  tags$section(class = "fig",
                               tags$details(class = "numbers",
                                            tags$summary("All numbers by year"),
                                            div(class = "table-wrap", uiOutput("dat_table")),
                                            p(class = "caption",
                                              "Revenue after costs and the inputs for every case are in the ",
                                              downloadLink("download", "CSV download"), "."))),

                  # ---- Method & sources
                  tags$section(
                    class = "method",
                    h2("How the forecast works"),
                    tags$ul(
                      tags$li("These are forecasts, not results."),
                      tags$li("Every patient takes both tests, so revenue counts two tests per patient."),
                      tags$li("Eligible patients: 800,000 breast cancer diagnoses a year, growing 0.5% a year, of which 80% are assumed eligible."),
                      tags$li("Each year adds your chosen share of eligible patients to those already being tested."),
                      tags$li("Low case: 1% a year at $1,000 a test. Projected case: 2.5% a year at $1,000 a test, rising to $3,250 once the payment code is in place. High case: 5% a year at $6,400 a test. The low and high cases do not depend on the payment code timeline."),
                      tags$li("Until the payment code is in place, your scenario earns $1,000 a test and costs $8 a test to make."),
                      tags$li("Year 0 comes from the company’s operating plan and is the same in every case.")
                    ),
            h2("The company’s reasoning, in its own words"),
            note("Revenue per test",
                 "Example Business sells test kits and software to labs. Our revenue comes directly from the labs that purchase our products. Labs are responsible for performing the tests and obtaining reimbursement. We can estimate the amount of revenue that we will generate from each test from the reimbursement amount (what our customers are paid) and the share of the reimbursement that we target. The most likely scenario is that we will generate $3,250 in revenue per test."),
            note("Insurer payment per test",
                 HTML("Reimbursement for a multiple-gene cancer panel with a machine-learning algorithm currently ranges from $1,500 - $5,000. We will start by using a generic Current Procedural Terminology (CPT) code to obtain a reimbursement of ~$2,000 because so-called 'Multianalyte Assays with Algorithmic Analyses' qualify for a high level of reimbursement under the Clinical Lab Fee Schedule.<br/><br/>We can work to increase the reimbursement by obtaining a dedicated CPT code. This involves clinical and economic impact studies and Medical Liason outreach to Key Opinion Leaders. We are optimistic that we can justify a higher reimbursement rate for two key reasons. First, tests for minimal residual disease improve outcomes and reduce the cost of treating expensive cancer patients. At $1,950, residual disease tests for multiple myeloma provided lifetime savings of $916,000 per patient and $181,000,000 for an annual cohort at one academic medical center (<a href='https://doi.org/10.1182/blood-2020-143234' target='_blank'>doi:10.1182/blood-2020-143234</a>). Second, existing tests for minimal residual disease detect blood cancers and are used ~4 times a year. Payers are resistant to increasing the per-test reimbursement rate for tests that can be used sequentially. These concerns are less relevant for Test A and Test B, which are used once per patient. We think the most likely scenario is that each of our tests will be reimbursed for $5,000.")),
            note("Share kept by Example Business",
                 "The revenue that we generate for each test is dependent on the share of the reimbursement that we can negotiate with clinical labs. We think there's a bullish case here because PCR labs currently generate $50 net revenue (revenue - COGS) for performing a Covid or Flu PCR test. Our tests provide the opportunity for our customers to generate $1,000 - $2,000 in net revenue for performing a similar amount of work. This creates the opportunity to charge 80% of the reimbursement amount. On the other hand, our customers will have full transparency into the prices we charge and the amount they're reimbursed. Customers may be reluctant to pay us $6,000 even if we earn a CPT code with a reimbursement of $8,000. We are currently fundraising to launch in two clinical labs so that we can validate this economic factor. We think the most likely scenario is that we can price our tests and software to target 65% of the reimbursement amount."),
            note("Eligible patients",
                 "693,000 women are diagnosed with breast cancer in North America and Europe each year. We estimate that 80% (554,000) of new diagnoses in developed countries benefit from residual disease testing."),
            note("Share of eligible patients added each year",
                 "We can grow faster by investing in marketing (peer-reviewed publications, inclusion in clinical guidelines) and sales. We are also pursuing sales and distribution partnerships as a means to grow faster. We do not include partnerships in this model because the impacts are difficult to quantify at this stage. Excluding partnerships, the most likely scenario is that we will take an additional 2.5% of the market each year."),
            note("Cost to make each test",
                 "Based on our experience manufacturing Covid tests during the pandemic, we expect to manufacture tests for $8. We currently manufacture our research-grade tests for $10. During the pandemic, we got our costs down to $3.50 per test. But our cancer tests examine more genes and involve more controls than our Covid tests and will likely have somewhat higher COGS."),
            note("Sales, marketing and support per test",
                 "We can grow faster by investing in marketing (peer-reviewed publications, inclusion in clinical guidelines) and sales. We know that customer retention in this space is high, but we do not yet know the relationship between sales staff and sales volume. Growth occurs both by increasing the number of customers and by selling more tests to each customer as we work to make our test the standard of care. Additional customer support will help to rapidly onboard a large number of labs. Some of these costs, like custom software integrations, will generate revenue and offset the cost of customer support. We currently estimate that we will spend $50 per test sold on sales, marketing and support staff.")
          )
              )
          )
        ),

        # ============================================================ Before clearance
        bslib::nav_panel(
          "Before clearance",
          tags$section(
            class = "timeline",
            h2("Expected milestones for Test A and Test B"),
            tags$ol(
              tags$li(div(class = "when", "Pre-IVD Year 1"),
                      div(class = "what",
                          h3("Launch as a Lab Developed Test (LDT) with clinical lab partners"),
                          p("We expect to reach breakeven by launching LDTs in two CLIA labs."))),
              tags$li(div(class = "when", "Pre-IVD Year 2"),
                      div(class = "what",
                          h3("Launch as Clinical Trial Assays (CTA) for pharma clinical trial biomarkers"),
                          tags$ul(tags$li("Establishes our tests as the gold standard in major medical centers that run clinical trials for pharma."),
                                  tags$li("Pharma partnerships provide another revenue stream.")))),
              tags$li(div(class = "when", "Pre-IVD Year 3"),
                      div(class = "what",
                          h3("Full commercial IVD launch in the US and Europe"),
                          p("A prospective clinical study in Year 1 (~30–40 patients) supports IVD submission in the US and Europe in Year 2, with expected clearance and commercial launch in Year 3."),
                          tags$ul(class = "done",
                                  tags$li("CE IVD already obtained for our diagnostic software."),
                                  tags$li("ISO-13485 quality management system already established."),
                                  tags$li("Experience manufacturing diagnostic kits with contract manufacturers.")))))
          )
        )
      ),
      tags$footer(class = "source",
                  "Source: Example Business internal financial model (2023). All figures after Year 0 are projections.",
                  more_work("revenue"))
  )
)
