server <- function(input, output, session) {

  # Revenue per test once the reimbursement code is in place (what the model applies from then on).
  rev_per_test_num <- shiny::reactive({
    input$reimbursement_per_test * (input$share_of_reimbursement / 100)
  })

  output$unit_equation <- renderUI({
    HTML(sprintf("$%s &times; %s%% = <b>$%s per test</b> to Example Business once the payment code is in place",
                 prettyNum(input$reimbursement_per_test, big.mark = ","),
                 input$share_of_reimbursement,
                 prettyNum(rev_per_test_num(), big.mark = ",", scientific = FALSE)))
  })

  observeEvent(input$reset, {
    for (id in names(defaults)) updateSliderInput(session, id, value = defaults[[id]])
  })

  # Full model: depends on every slider (your scenario, headline, table, download)
  dat <- reactive({
    build_projections(input$reimburse_code_months, input$market_pen,
                      input$reimbursement_per_test, input$share_of_reimbursement,
                      input$cogs_per_test, input$customer_support_costs)
  })

  # Low / Projected / High cases only depend on the reimbursement timeline,
  # so chart bands are rebuilt only when that slider moves.
  base_dat <- reactive({
    build_projections(input$reimburse_code_months, 2.5, 5000, 65, 8) %>%
      dplyr::select(-dplyr::all_of(variable_cols))
  })

  # Fixed y-axis: the largest value any case can reach,
  # so the scale never jumps while sliders move.
  y_max <- max(build_projections(6, 5, 8000, 80, 4, 10)$`AGR - High`, na.rm = TRUE)

  # ---- Lead: the finding in words + three figures -------------------------
  output$headline <- renderUI({
    d <- dat(); y8 <- d[d$`Year After IVD` == "Y8 (Post IVD)", ]
    pts <- function(x) formatC(round(x, -2), format = "d", big.mark = ",")
    you <- y8$`AGR - Variable`; proj <- y8$`AGR - Projected`
    at_default <- all(vapply(names(defaults), function(id) isTRUE(all.equal(input[[id]], defaults[[id]])), logical(1)))
    tagList(
      if (at_default) p(class = "hint", "The sliders start at the company\u2019s projected case, so your scenario and the projected case are the same. Move any slider to compare."),
      p(HTML(sprintf(
        "With your assumptions, <b>%s patients</b> are tested in Year 8 after clearance, %s%% of the %s eligible that year. Example Business\u2019s own cases range from %s to %s patients.",
        pts(y8$`MP - Variable`), round(100 * y8$`MP - Variable` / y8$`Eligible Patients`),
        pts(y8$`Eligible Patients`), pts(y8$`MP - Low`), pts(y8$`MP - High`)))),
      div(class = "figures",
          div(class = "figure-stat",
              div(class = "v", pts(y8$`MP - Variable`)),
              div(class = "l", "Patients tested, Year 8"),
              div(class = "c", paste("Projected case:", pts(y8$`MP - Projected`)))),
          div(class = "figure-stat",
              div(class = "v", fmt_m(you, 0)),
              div(class = "l", "Revenue, Year 8"),
              div(class = "c", paste("Projected case:", fmt_m(proj, 0)))),
          div(class = "figure-stat",
              div(class = "v", fmt_m(y8$`ANR 2 - Variable`, 0)),
              div(class = "l", "Revenue after making, selling and supporting tests, Year 8"),
              div(class = "c", paste("Projected case:", fmt_m(y8$`ANR 2 - Projected`, 0)))))
    )
  })

  # ---- Patients: unit chart, one square per 1% of eligible patients in Year 8
  output$waffles <- renderUI({
    d <- dat(); y8 <- d[d$`Year After IVD` == "Y8 (Post IVD)", ]
    elig <- y8$`Eligible Patients`
    cases <- list(c("Low case", "Low", ""), c("Projected", "Projected", ""),
                  c("High case", "High", ""), c("Your scenario", "Variable", "you"))
    tagList(
      p(class = "panel-sub", sprintf(
        "Each square is 1%% of the %s patients eligible in Year 8, about %s people. Shares are rounded to the nearest square.",
        formatC(round(elig, -2), format = "d", big.mark = ","),
        formatC(round(elig / 100, -2), format = "d", big.mark = ","))),
      div(class = "waffles",
          lapply(cases, function(cs) {
            n <- y8[[paste("MP -", cs[2])]]
            k <- round(100 * n / elig)
            div(class = paste("waffle-case", cs[3]),
                div(class = "waffle", role = "img",
                    `aria-label` = sprintf("%s: %d%% of eligible patients", cs[1], k),
                    lapply(seq_len(100), function(i) span(class = if (i <= k) "on" else NULL))),
                div(class = "waffle-label", tags$b(paste0(k, "%")), " ", cs[1]),
                div(class = "waffle-sub", paste(formatC(round(n, -2), format = "d", big.mark = ","), "patients")))
          }))
    )
  })

  output$caption <- renderUI({
    ry <- round_to_12(input$reimburse_code_months)
    HTML(sprintf(
      "Revenue is what labs pay Example Business. The vertical line marks Year %d, when the payment code is in place: from then on your scenario earns $%s per test instead of $1,000 (the projected case earns $3,250). Hover over the chart for exact values.",
      ry + 1, prettyNum(rev_per_test_num(), big.mark = ",")))
  })

  # ---- Table: every plotted value ------------------------------------------
  output$dat_table <- renderUI({
    d <- dat()
    groups <- list(c("Patients tested (thousands)", "MP", 1e3), c("Revenue ($ millions)", "AGR", 1e6))
    cases <- c(Low = "Low", Projected = "Projected", High = "High", You = "Variable")
    num <- function(x, div) ifelse(is.na(x), "\u2013", formatC(x / div, format = "f", digits = 1, big.mark = ","))
    cls <- function(i) paste(if (i == 1) "gs", if (i == 4) "you")
    head1 <- tags$tr(tags$th(""), lapply(groups, function(g) tags$th(class = "gs", colspan = 4, g[1])))
    head2 <- tags$tr(tags$th("Year"), lapply(groups, function(g) lapply(seq_along(cases), function(i)
      tags$th(class = cls(i), names(cases)[i]))))
    rows <- lapply(seq_len(nrow(d)), function(r) {
      tags$tr(class = if (r == 1) "y0",
              tags$td(sub(" \\(Post IVD\\)", "", d$`Year After IVD`[r])),
              lapply(groups, function(g) lapply(seq_along(cases), function(i)
                tags$td(class = cls(i), num(d[[paste(g[2], "-", cases[i])]][r], as.numeric(g[3]))))))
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

  # ---- Revenue chart -------------------------------------------------------
  # Drawn in full only when the payment code timeline changes.
  # The other sliders only move "Your scenario", which is updated in place in the browser.
  charts <- c(dat_plotly = "AGR")

  lapply(names(charts), function(id) {
    prefix <- charts[[id]]
    output[[id]] <- plotly::renderPlotly({
      d <- base_dat()
      d[[paste(prefix, "- Variable")]] <- isolate(dat())[[paste(prefix, "- Variable")]]
      panel_plot(d, prefix, y_max, FALSE, round_to_12(input$reimburse_code_months), height = 300)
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
}
