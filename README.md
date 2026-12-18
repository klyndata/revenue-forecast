# Revenue forecast

An interactive financial model for a diagnostics company. Move the sliders to see how price, market share and costs change revenue over eight years.

**Live:** https://jakeklyn.shinyapps.io/revenue-forecast/

- Six assumptions in one row, with the resulting revenue per test right below.
- Three charts on the same log scale: gross revenue, revenue after COGS, and revenue after COGS, sales and support. Each shows the low-to-high range, the projected case and your scenario.
- Slider changes update the charts in place instead of redrawing them.
- Every projection is also in a table and a CSV download.

The look is inspired by Appsilon's [shiny.fluent](https://github.com/Appsilon/shiny.fluent) demo, done here with plain Shiny and CSS.

The company and its products are anonymized ("Example Business", "Test A", "Test B"). The underlying financial data is not included.

Built with R, Shiny and plotly. Run locally with `shiny::runApp()`.

More work: https://jakeklyn.com/
