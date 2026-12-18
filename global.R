# ---------------------------- libraries (only what the app uses)
suppressPackageStartupMessages({
  library(shiny)
  library(shinydisconnect)
  library(dplyr)
  library(plotly)
})

# ---------------------------------- The three measures: label and chart colors (Fluent palette)
measures <- list(
  AGR     = list(label = "Gross revenue",  color = "#0078d4", band = "rgba(0,120,212,0.14)"),
  ANR     = list(label = "Net revenue 1",  color = "#038387", band = "rgba(3,131,135,0.14)"),
  `ANR 2` = list(label = "Net revenue 2",  color = "#8764b8", band = "rgba(135,100,184,0.16)")
)

# Projected-case defaults (also what "Reset" returns the sliders to)
defaults <- list(reimbursement_per_test = 5000, share_of_reimbursement = 65,
                 reimburse_code_months = 12, market_pen = 2.5,
                 cogs_per_test = 8, customer_support_costs = 50)

# ---------------------------------- Run all functions in the 'modules' folder
source("modules/error_catching_mod.R")
source("more_work.R")

round_to_12 <- function(x) {
  var <- (x %/% 12) + 1
  return(var)
}

# ---------------------------------- Static inputs to the model (computed once)
pre_dat <- data.frame(
  Year_after_IVD = paste0("Y", 1:8, " (Post IVD)"),
  Annual_Diagnoses = 800000 * 1.005^(0:7),
  stringsAsFactors = FALSE
)

y0_dat <- dplyr::tibble(
  `Year After IVD` = "Y0 (Post IVD)",
  `Annual Diagnoses` = NA,
  `Eligible Patients` = NA,
  `MP - Low` = NA,
  `MP - Projected` = NA,
  `MP - High` = NA,
  `AGR - Low` = 23927325,
  `AGR - Projected` = 23927325,
  `AGR - High` = 23927325,
  `ANR - Low` = 23382982,
  `ANR - Projected` = 23382982,
  `ANR - High` = 23382982,
  `ANR 2 - Low` = 13220553,
  `ANR 2 - Projected` = 13220553,
  `ANR 2 - High` = 13220553,
  `MP - Variable` = NA,
  `AGR - Variable` = 23927325,
  `ANR - Variable` = 23382982,
  `ANR 2 - Variable` = 13220553
)

# ---------------------------------- Projection model (pure function, same formulas as before)
build_projections <- function(reimburse_code_months, market_pen,
                              reimbursement_per_test, share_of_reimbursement,
                              cogs_per_test, customer_support_costs = 50) {
  reimburse_year <- round_to_12(reimburse_code_months)
  pre_dat %>%
    dplyr::mutate(
      `Eligible Patients` = Annual_Diagnoses * 0.8,
      `MP - Low` = (`Eligible Patients` * 0.01) + cumsum(lag(`Eligible Patients` * 0.01, default = 0)),
      `MP - Projected` = (`Eligible Patients` * (2.5 / 100)) + cumsum(lag(`Eligible Patients` * (2.5 / 100), default = 0)),
      `MP - High` = (`Eligible Patients` * 0.05) + cumsum(lag(`Eligible Patients` * 0.05, default = 0)),
      `AGR - Low` = `MP - Low` * 1000 * 2,
      `AGR - Projected` = ifelse(reimburse_year < dplyr::row_number(), `MP - Projected` * 3250 * 2, `MP - Projected` * 1000 * 2),
      `AGR - High` = `MP - High` * 6400 * 2,
      `ANR - Low` = `AGR - Low` - (`MP - Low` * 15),
      `ANR - Projected` = `AGR - Projected` - (`MP - Projected` * 8),
      `ANR - High` = `AGR - High` - (`MP - High` * 4), # yes, the lesser value is correct (i.e. not 15)
      `ANR 2 - Low` = `ANR - Low` - (`MP - Low` * 250),
      `ANR 2 - Projected` = `ANR - Projected` - (`MP - Projected` * 50),
      `ANR 2 - High` = `ANR - High` - (`MP - High` * 10), # yes, the lesser value is correct (i.e. not 250)
      #### Slider input values ####
      `MP - Variable` = (`Eligible Patients` * (market_pen / 100)) + cumsum(lag(`Eligible Patients` * (market_pen / 100), default = 0)),
      `AGR - Variable` = ifelse(reimburse_year < dplyr::row_number(), `MP - Variable` * (reimbursement_per_test * (share_of_reimbursement / 100)) * 2, `MP - Variable` * 1000 * 2),
      `ANR - Variable` = ifelse(reimburse_year < dplyr::row_number(), `AGR - Variable` - (`MP - Variable` * cogs_per_test), `AGR - Variable` - (`MP - Variable` * 8)),
      `ANR 2 - Variable` = `ANR - Variable` - (`MP - Variable` * customer_support_costs)
    ) %>%
    dplyr::rename(`Year After IVD` = Year_after_IVD,
                  `Annual Diagnoses` = Annual_Diagnoses) %>%
    dplyr::union(y0_dat) %>%
    dplyr::arrange(`Year After IVD`)
}

# ---------------------------------- One chart per measure, all on the same log axis
# Trace order matters: "Your scenario" is trace index 3 and is updated in place via plotlyProxy.
short_year <- function(x) sub(" \\(Post IVD\\)", "", x)

panel_plot <- function(d, prefix) {
  m <- measures[[prefix]]
  y <- function(col) d[[paste(prefix, "-", col)]] / 1e6
  add <- function(p, col, name, ...) {
    add_trace(p, y = y(col), type = "scatter", mode = "lines", name = name,
              hovertemplate = paste0(name, ": $%{y:,.0f}M<extra></extra>"), ...)
  }
  plotly::plot_ly(x = short_year(d$`Year After IVD`)) %>%
    add("High", "High", line = list(color = "transparent")) %>%
    add("Low", "Low", fill = "tonexty", fillcolor = m$band, line = list(color = "transparent")) %>%
    add("Projected", "Projected", line = list(color = m$color, width = 2.5)) %>%
    add("Variable", "Your scenario", line = list(color = "#323130", width = 2, dash = "dash")) %>%
    layout(
      showlegend = FALSE,
      paper_bgcolor = "#ffffff", plot_bgcolor = "#ffffff",
      font = list(family = "Segoe UI, -apple-system, Helvetica Neue, sans-serif", size = 12, color = "#605e5c"),
      margin = list(l = 52, r = 8, t = 8, b = 40),
      hovermode = "x unified",
      xaxis = list(title = list(text = "Years after IVD", font = list(size = 12)),
                   gridcolor = "#edebe9", zeroline = FALSE, fixedrange = TRUE),
      yaxis = list(title = "", type = "log", range = c(0.9, 3.7), tickvals = c(10, 100, 1000),
                   tickprefix = "$", ticksuffix = "M", tickformat = ",.0f",
                   gridcolor = "#edebe9", zeroline = FALSE, fixedrange = TRUE)
    ) %>%
    config(displayModeBar = FALSE)
}
