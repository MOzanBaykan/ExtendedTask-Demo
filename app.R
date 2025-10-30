library(shiny)
library(bslib)
library(future)
library(promises)
future::plan(multisession)

ui <- page_fluid(
  p("The time is ", textOutput("current_time", inline=TRUE)),
  hr(),
  numericInput("x", "x", value = 1),
  numericInput("y", "y", value = 2),
  input_task_button("btn", "Add numbers"),
  textOutput("message"),
  textOutput("sum"),
  textOutput("product")
)

server <- function(input, output, session) {
  waitmessage <- reactiveVal()
  a <- 5
  
  output$current_time <- renderText({
    invalidateLater(1000)
    format(Sys.time(), "%H:%M:%S %p")
  })
  
  sum_values <- ExtendedTask$new(function(x, y) {
    future_promise({
      Sys.sleep(3)
      x + y + a
    })
  }) |> bind_task_button("btn")
  
  multiply_values <- ExtendedTask$new(function(x, y) {
    future_promise({
      Sys.sleep(1)
      x * y
    })
  }) |> bind_task_button("btn")
  
  observeEvent(input$btn, {
    waitmessage("Result coming through...")
    sum_values$invoke(input$x, input$y)
    multiply_values$invoke(input$x, input$y)
    waitmessage("Done!")
  })
  
  output$message <- renderText({
    waitmessage()
  })
  
  output$sum <- renderText({
    sum_values$result()
  })
  
  output$product <- renderText({
    multiply_values$result()
  })
}

shinyApp(ui, server)