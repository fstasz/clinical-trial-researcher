# app.R
source("ui.R")
source("server.R")
source("helpers.R")
source("config.R")

shinyApp(ui = ui, server = server)
