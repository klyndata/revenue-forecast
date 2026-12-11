# Revenue forecast

An interactive revenue forecast for a diagnostics company, redesigned after an audit of the original model.

**Live:** https://jakeklyn.shinyapps.io/revenue-forecast/

- Patients first: the headline and the waffle grids show how many eligible patients are tested before any revenue figure.
- Honest scales: one linear axis, the company's low-to-high range as a band, and the reader's scenario as the single accent line.
- Every number was checked against the original model across 192 slider combinations; the only intended change wires up the support-cost slider, which previously did nothing.
- Slider changes update the chart in place (about 5 ms instead of 86 ms).

The company and its products are anonymized ("Example Business", "Test A", "Test B"). The underlying financial data is not included.

Built with R, Shiny, bslib and plotly. Run locally with `shiny::runApp()`.

More work: https://jakeklyn.shinyapps.io/portfolio/
