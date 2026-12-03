# Standalone preview; the team can use data2UI/data2Server in the main app.
library(shiny)
source("data2.R",encoding="UTF-8")
cache <- data2Load("data2_cache.rds")
ui <- fluidPage(title="Data 2 preview", data2UI("data2"))
server <- function(input,output,session) data2Server("data2",cache)
shinyApp(ui,server)
