Sys.setenv(LANG = "en")
library(ggvis)
library(dplyr)

skills <- read.csv("skills.csv")
server_improvement <- readRDS("server_improvement.RDS")
returner_improvement <- readRDS("returner_improvement.RDS")
server_rally <- read.csv("server_rally.csv")
returner_rally <- read.csv("returner_rally.csv")

ui <- fluidPage(
  h1("Using Server Advantage to Assess Tennis Skill"),
  tags$head(
    tags$style(HTML("
      .container-fluid {
        max-width: 70%;   /* Adjust this value to control the width */
        margin: 0 auto;   /* This centers the container */
      }
    "))
  ),
  titlePanel("Ranking Players & Efficient Frontier"),
  fluidRow(
    column(4,
           selectInput("total_pts",
                       "Filter for total points played greater than:",
                       c("All",
                         "1000",
                         "3000",
                         "10000",
                         "Custom")),
           conditionalPanel(
             condition = "input.total_pts == 'Custom'",
             textInput("custom_value", "Enter custom value:")
           )
           ),
  ),
  DT::dataTableOutput("table"),
  
  fluidRow(style = "padding-bottom: 20px", column(12)),
  
  fluidRow(
    column(3),
    column(4,
           ggvisOutput("plot1")
    )
  ),
  
  fluidRow(
    titlePanel("Player Improvement over Time")
  ),
  fluidRow(
    column(4,
           selectInput("name_player_improvement", "Player name:",
                       choices = union(names(server_improvement), names(returner_improvement)),
                       selected = "Novak Djokovic"
           )
           )
  ),
  fluidRow(
    column(6,
           plotOutput("server_improvement")
           ),
    column(6,
           plotOutput("returner_improvement")
           )
  ),
  
  fluidRow(
    titlePanel("Rally Strength Comparison")
  ),
  fluidRow(
    column(4,
           selectInput("name_rally_comp", "Player name(s):",
                       choices = union(unique(server_rally$name), unique(returner_rally$name)),
                       multiple = TRUE,
                       selected = c("Novak Djokovic", "Sebastian Baez", "John Isner")
           ),
           numericInput("xlim_max", "Max rally count:", 
                        value = 12, min = 1, max = 40
           )
           )
  ),
  fluidRow(
    column(6,
           plotOutput("rally_comp_servers")
    ),
    column(6,
           plotOutput("rally_comp_returners")
    )
  )
)

server <- function(input, output) {
  
  # Filter data based on selections
  output$table <- DT::renderDataTable(DT::datatable({
    data <- skills
    
    ##### Skills datatable #####
    filtered_data <- reactive({
      if (input$total_pts == "All") {
        return(data)
      } else if (input$total_pts == "Custom") {
        custom_value <- as.numeric(input$custom_value)
        return(data[data$total_pts >= custom_value, ])
      } else {
        threshold <- as.numeric(input$total_pts)
        return(data[data$total_pts >= threshold, ])
      }
    })
    
    output$table <- DT::renderDataTable({
      DT::datatable(filtered_data())
    })
    
    ##### Skills scatterplot #####
    player_tooltip <- function(x) {
      if (is.null(x)) return (NULL)
      if (is.null(x$player_name)) return (NULL)
      
      # Pick out the player with this player_name
      player <- data[data$player_name == x$player_name, ]
      
      paste0("<b>", player$player_name, "</b><br>",
             "Net_sa_skill: ", player$net_sa_skill, "<br>",
             "Total_pts: ", format(player$total_pts, big.mark=",", scientific=FALSE)
      )
    }
    
    vis <- reactive({
      data <- filtered_data()
      
      # Labels for axes
      xvar_name <- "sa_server_total"
      yvar_name <- "sa_returner_total"
      
      xvar <- as.numeric(data$sa_server_total)
      yvar <- as.numeric(data$sa_returner_total)
      
      data %>% 
        ggvis(x = ~xvar, y = ~yvar) %>% 
        layer_points(size := 50, size.hover := 200,
                     fill := "black",
                     fillOpacity := 0.2, fillOpacity.hover := 0.5,
                     #stroke = ~has_oscar,
                     key := ~player_name) %>%
        add_tooltip(player_tooltip, "hover") %>%
        add_axis("x", title = xvar_name) %>%
        add_axis("y", title = yvar_name) %>%
        #add_legend("stroke", title = "Won Oscar", values = c("Yes", "No")) %>%
        #scale_nominal("stroke", domain = c("Yes", "No"),
        #range = c("orange", "#aaa")) %>%
        set_options(width = 500, height = 400)
    })
    
    vis %>% bind_shiny("plot1")
    
    ##### Player improvements line charts #####
    output$server_improvement <- renderPlot({
      if (is.null(server_improvement[[input$name_player_improvement]]) || nrow(server_improvement[[input$name_player_improvement]]) == 0) {
        plot.new()
        text(0.5, 0.5, "No data available for serving improvement", cex = 1.5)
      } else {
        plot(server_improvement[[input$name_player_improvement]]$Year, 
             server_improvement[[input$name_player_improvement]]$sa_server_total,
             type = "o", # or "l" for just lines
             xlab = "Year", 
             ylab = "sa_serving_total", 
             main = paste("Serving improvement for", input$name_player_improvement),
             col = "blue",
             lwd = 2) # line width
      }
    })
    
    output$returner_improvement <- renderPlot({
      if (is.null(returner_improvement[[input$name_player_improvement]]) || nrow(returner_improvement[[input$name_player_improvement]]) == 0) {
        plot.new()
        text(0.5, 0.5, "No data available for returning improvement", cex = 1.5)
      } else {
        # Plotting as a line chart
        plot(returner_improvement[[input$name_player_improvement]]$Year, 
             returner_improvement[[input$name_player_improvement]]$sa_returner_total,
             type = "o", # or "l" for just lines
             xlab = "Year", 
             ylab = "sa_returning_total", 
             main = paste("Returning improvement for", input$name_player_improvement),
             col = "red",
             lwd = 2) # line width
      }
    })
    
    ##### Rally strength comparison line charts #####
    output$rally_comp_servers <- renderPlot({
      if (length(input$name_rally_comp) == 0) {
        plot.new()
        text(0.5, 0.5, "Please select one or more players.", cex = 1.5)
        return()
      }
      
      hold <- TRUE  # Variable to hold the plot for multiple lines
      colors <- rainbow(length(input$name_rally_comp))
      for (player in input$name_rally_comp) {
        filtered_data <- subset(server_rally, name == player)
        
        if (is.null(filtered_data) || nrow(filtered_data) == 0) {
          next  # Skip this iteration if data is empty
        }
        
        if (hold) {
          plot(filtered_data$rallyCount, 
               filtered_data$sa_scaled,
               type = "o",  # or "l" for just lines
               xlab = "Rally Count", 
               ylab = "sa_serving",
               xlim = c(0, input$xlim_max),  # adjust as needed
               ylim = range(server_rally$sa_scaled, na.rm = TRUE),  # Set dynamic ylim
               main = "Rally strength on serve",
               col = colors[which(input$name_rally_comp == player)],
               lwd = 2)  # line width
          hold <- FALSE  # Subsequent plots should add to this
        } else {
          lines(filtered_data$rallyCount, 
                filtered_data$sa_scaled,
                type = "o",  # or "l"
                col = colors[which(input$name_rally_comp == player)],
                lwd = 2)
        }
      }
      
      legend("topright",  # Legend position
             legend = input$name_rally_comp,  # Names of the players
             col = colors,  # Colors used in the plot
             lty = 1,  # Line type, 1 for solid
             lwd = 2,  # Line width
             pch = 20)  # Type of point
    })
    
    output$rally_comp_returners <- renderPlot({
      if (length(input$name_rally_comp) == 0) {
        plot.new()
        text(0.5, 0.5, "Please select one or more players.", cex = 1.5)
        return()
      }
      
      hold <- TRUE  # Variable to hold the plot for multiple lines
      colors <- rainbow(length(input$name_rally_comp))
      for (player in input$name_rally_comp) {
        filtered_data <- subset(returner_rally, name == player)
        
        if (is.null(filtered_data) || nrow(filtered_data) == 0) {
          next  # Skip this iteration if data is empty
        }
        
        if (hold) {
          plot(filtered_data$rallyCount, 
               -filtered_data$sa_scaled,
               type = "o",  # or "l" for just lines
               xlab = "Rally Count", 
               ylab = "sa_returning",
               xlim = c(0, input$xlim_max),  # adjust as needed
               ylim = range(returner_rally$sa_scaled, na.rm = TRUE),  # Set dynamic ylim
               main = "Rally strength on return",
               col = colors[which(input$name_rally_comp == player)],
               lwd = 2)  # line width
          hold <- FALSE  # Subsequent plots should add to this
        } else {
          lines(filtered_data$rallyCount, 
                -filtered_data$sa_scaled,
                type = "o",  # or "l"
                col = colors[which(input$name_rally_comp == player)],
                lwd = 2)
        }
      }
      
      legend("topright",  # Legend position
             legend = input$name_rally_comp,  # Names of the players
             col = colors,  # Colors used in the plot
             lty = 1,  # Line type, 1 for solid
             lwd = 2,  # Line width
             pch = 20)  # Type of point
    })
    
  }))
  
}

shinyApp(ui=ui, server=server)
