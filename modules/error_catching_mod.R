error_cathing_mod_ui <- function(id) {
  ns <- NS(id)
  shinydisconnect::disconnectMessage(refresh = "",
                                     background = "#342777",
                                     colour = "white")
}


error_catching_mod <-
  function(input,
           output,
           session) {
    ns <- session$ns
    
    observeEvent(input$error_catching, {
      session$close()
    })
  }
