#
# This is a Shiny web application. You can run the application by clicking
# the 'Run App' button above.
#
# Find out more about building applications with Shiny here:
#
#    https://shiny.posit.co/
#

library(shiny)

# Define UI for application that draws a histogram
ui <- fluidPage(

    # Application title
    titlePanel("Sales Performance Dashboard"),
    tags$style(HTML("
  .well h4 {
    font-size: 16px;
  }
  .well .shiny-text-output {
    font-size: 24px;
    font-weight: bold;
  }
")),

    # Sidebar with a slider input for number of bins 
    sidebarLayout(
        sidebarPanel(
           selectInput(
             inputId = "region",
             label = "Select Region",
             choices =c("All Regions","West","East","Central","South"),
             selected = "All Regions"
           ),
           
           selectInput(
             inputId = "category",
             label = "Select Category",
             choices = c("All Categories", "Furniture","Office Supplies","Technology"),
             selected="All Categories"
             )
        ),

        
        # Show a plot of the generated distribution
        mainPanel(
          fluidRow(
            column(4,
                   wellPanel(
                     h4("Total Sales"),
                     textOutput("total_sales")
                   )
            ),
            column(4,
                     wellPanel(
                       h4("Total Profit"),
                       textOutput("total_profit")
                     )
            ),
          column(4, wellPanel(
            h4("Order Count"),
            textOutput("order_count")
          ))
          )
        )
    ),
    
    fluidRow(
    column(6,
    plotOutput("sales_by_category", height="300px", width="400px"),
    ),
    column(6,
    plotOutput("profit_by_region", height="300px", width="400px")
    )
    )
)

# Define server logic required to draw a histogram
server <- function(input, output) {
  
  filtered_data <- reactive({
    data %>% 
      filter(
        if(input$region != "All Regions") 
          Region == input$region 
        else TRUE,
        
        if(input$category !="All Categories")
          Category == input$category
        else TRUE
      )
  })
  
  
    output$total_sales <- renderText({ 
      format(round(sum(filtered_data()$Sales)),
             big.mark =",")
      })

    output$total_profit <- renderText({
      format(round(sum(filtered_data()$Profit)),
             big.mark =",")
    })
    
    output$order_count <- renderText({
      format(n_distinct(filtered_data()$`Order ID`),
      big.mark=",")
    })
    
    
    output$sales_by_category <- renderPlot({
      ggplot(filtered_data(), aes(x=Category, y=Sales)) + 
        scale_y_continuous(labels=scales::label_number(big.mark=",", accuracy=1))+
        geom_col(fill = "steelblue")+
        labs(title = "Sales by Category")
    })

    output$profit_by_region <- renderPlot({
      ggplot(filtered_data(), aes(x=Region, y=Profit)) + 
        scale_y_continuous(labels=scales::label_number(big.mark=",", accuracy=1))+
        geom_col(fill = "steelblue")+
        labs(title = "Profit by Region")
         })
    
}

# Run the application 
shinyApp(ui = ui, server = server)
