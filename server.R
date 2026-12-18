server <- function(input, output, session) {

  output$revenue_per_test <- renderText({
    paste0("$", prettyNum(input$reimbursement_per_test * input$share_of_reimbursement / 100, big.mark = ","))
  })

  observeEvent(input$reset, {
    for (id in names(defaults)) updateSliderInput(session, id, value = defaults[[id]])
  })

  # Full model: depends on every slider
  dat <- reactive({
    build_projections(input$reimburse_code_months, input$market_pen,
                      input$reimbursement_per_test, input$share_of_reimbursement,
                      input$cogs_per_test, input$customer_support_costs)
  })

  # ---- Charts ---------------------------------------------------------------
  # Drawn in full only when the reimbursement timeline changes. The other
  # sliders only move "Your scenario", which is updated in place in the browser.
  charts <- c(dat_plotly = "AGR", dat_plotly_anr1 = "ANR", dat_plotly_anr2 = "ANR 2")

  lapply(names(charts), function(id) {
    output[[id]] <- plotly::renderPlotly({
      input$reimburse_code_months
      panel_plot(isolate(dat()), charts[[id]])
    })
  })

  observeEvent(
    list(input$market_pen, input$reimbursement_per_test, input$share_of_reimbursement,
         input$cogs_per_test, input$customer_support_costs),
    {
      d <- dat()
      for (id in names(charts)) {
        y <- d[[paste(charts[[id]], "- Variable")]] / 1e6
        plotly::plotlyProxy(id, session) %>%
          plotly::plotlyProxyInvoke("restyle", list(y = list(y)), list(3L))
      }
    },
    ignoreInit = TRUE
  )

  # ---- Table ----------------------------------------------------------------
  output$dat_table <- renderUI({
    d <- dat()
    cases <- c(Low = "Low", Projected = "Projected", High = "High", Yours = "Variable")
    head1 <- tags$tr(tags$th(""), lapply(measures, function(m)
      tags$th(class = "gs", colspan = 4, style = paste0("color:", m$color), paste0(m$label, " ($M)"))))
    head2 <- tags$tr(tags$th("Year"), lapply(measures, function(m) lapply(names(cases), function(k)
      tags$th(class = if (k == "Low") "gs", k))))
    rows <- lapply(seq_len(nrow(d)), function(r) {
      tags$tr(tags$td(short_year(d$`Year After IVD`[r])),
              lapply(names(measures), function(p) lapply(names(cases), function(k)
                tags$td(class = if (k == "Low") "gs" else if (k == "Yours") "you",
                        formatC(d[[paste(p, "-", cases[[k]])]][r] / 1e6, format = "f", digits = 0, big.mark = ",")))))
    })
    tags$table(class = "num", tags$thead(head1, head2), tags$tbody(rows))
  })

  output$download <- downloadHandler(
    filename = function() "Example Business - Financial Projections.csv",
    content = function(fname) {
      d <- dat()
      names(d) <- sub(" - Variable$", " - Your scenario", names(d))
      write.csv(d, fname, row.names = FALSE)
    }
  )
}
