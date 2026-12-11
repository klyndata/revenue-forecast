# ---------------------------- libraries (only what the app uses)
suppressPackageStartupMessages({
  library(shiny)
  library(bslib)
  library(shinydisconnect)
  library(dplyr)
  library(plotly)
})

# ---------------------------------- Visual standard (one place for every color/size the app uses)
viz <- list(
  ink       = "#1d1d1f",  # primary text
  ink_2     = "#6e6e73",  # secondary text, axis labels
  rule      = "#e5e5ea",  # axis lines, table rules
  grid      = "#f0f0f3",  # gridlines (recessive)
  band      = "#ececf0",  # low-high range
  projected = "#48484a",  # Example Business's projected case (neutral reference)
  scenario  = "#4f46a5",  # the reader's scenario (the one accent; brand purple, darkened for contrast)
  font      = "-apple-system, BlinkMacSystemFont, 'Segoe UI', 'Helvetica Neue', Arial, sans-serif"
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

variable_cols <- c("MP - Variable", "AGR - Variable", "ANR - Variable", "ANR 2 - Variable")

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

# ---------------------------------- Small-multiple panel
# One panel per measure, all on the same y-axis so they can be compared directly.
# Trace order matters: the reader's scenario is trace index 3 and is updated in place via plotlyProxy.
fmt_m <- function(x, digits = 1) paste0("$", formatC(x / 1e6, format = "f", digits = digits, big.mark = ","), "M")

panel_plot <- function(d, prefix, y_max, log_scale, reimburse_year, height = 250) {
  x <- sub(" \\(Post IVD\\)", "", d$`Year After IVD`)
  y <- function(col) d[[paste(prefix, "-", col)]] / 1e6
  hov <- function(lab) paste0(lab, ": $%{y:,.1f}M<extra></extra>")
  step_x <- reimburse_year + 0.5   # code takes effect from year (reimburse_year + 1)
  yaxis <- list(title = NULL, gridcolor = viz$grid, zeroline = FALSE, showline = FALSE,
                tickprefix = "$", tickformat = ",.0f", ticks = "", fixedrange = TRUE)
  yaxis <- if (log_scale) {
    c(yaxis, list(type = "log", range = log10(c(5, y_max / 1e6 * 1.15)),
                  tickvals = c(10, 30, 100, 300, 1000, 3000)))
  } else {
    c(yaxis, list(range = c(0, y_max / 1e6 * 1.05)))
  }
  plotly::plot_ly(x = x, height = height) %>%
    add_trace(y = y("High"), type = "scatter", mode = "lines", name = "High case",
              line = list(color = "transparent"), hovertemplate = hov("High case")) %>%
    add_trace(y = y("Low"), type = "scatter", mode = "lines", name = "Low case",
              fill = "tonexty", fillcolor = viz$band, line = list(color = "transparent"),
              hovertemplate = hov("Low case")) %>%
    add_trace(y = y("Projected"), type = "scatter", mode = "lines", name = "Projected",
              line = list(color = viz$projected, width = 1.5), hovertemplate = hov("Projected")) %>%
    add_trace(y = y("Variable"), type = "scatter", mode = "lines", name = "Your scenario",
              line = list(color = viz$scenario, width = 2.5), hovertemplate = hov("Your scenario")) %>%
    layout(
      showlegend = FALSE,
      font = list(family = viz$font, size = 11, color = viz$ink_2),
      paper_bgcolor = "#ffffff", plot_bgcolor = "#ffffff",
      margin = list(l = 52, r = 8, t = 22, b = 28),
      hovermode = "x unified",
      hoverlabel = list(font = list(family = viz$font, size = 12)),
      xaxis = list(title = NULL, showgrid = FALSE, zeroline = FALSE, fixedrange = TRUE,
                   showline = TRUE, linecolor = viz$rule, ticks = ""),
      yaxis = yaxis,
      shapes = list(list(type = "line", xref = "x", yref = "paper", x0 = step_x, x1 = step_x,
                         y0 = 0, y1 = 1, line = list(color = viz$rule, width = 1))),
      annotations = list(list(xref = "x", yref = "paper", x = step_x, y = 1.0, yanchor = "bottom",
                              xanchor = "left", showarrow = FALSE,
                              text = "\u2192 payment code in place", font = list(size = 10, color = viz$ink_2)))
    ) %>%
    config(displayModeBar = FALSE)
}
