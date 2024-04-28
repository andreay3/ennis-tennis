Sys.setenv(LANG = "en")
library(ggvis)
library(dplyr)

skills <- read.csv("skills.csv")
server_improvement <- readRDS("server_improvement.RDS")
returner_improvement <- readRDS("returner_improvement.RDS")
server_rally <- read.csv("server_rally.csv")
returner_rally <- read.csv("returner_rally.csv")

ui <- fluidPage(
  fluidRow(h1("Measuring ''Advantage'' to Assess Tennis Skill Among ATP Players"),
           align = "center"),
  fluidRow(h4("On serve, players try to preserve advantage. On return, they pick it apart.", align = "center")),
  tags$head(
    tags$style(HTML("
      .container-fluid {
        max-width: 70%;   /* Adjust this value to control the width */
        margin: 0 auto;   /* This centers the container */
      }
    "))
  ),
  fluidRow(
    titlePanel("Ranking Players & Efficient Frontier"),
    align = "center"
  ),
  fluidRow(
    column(4),
    column(4,
           selectInput("total_pts",
                       "Filter Total Pts Greater Than:",
                       c("All",
                         "1000",
                         "3000",
                         "10000",
                         "Custom"),
                       selected = "3000"
                       ),
           conditionalPanel(
             condition = "input.total_pts == 'Custom'",
             textInput("custom_value", "Enter custom value:")
           )
           ),
    align = "center"
  ),
  DT::dataTableOutput("table"),
  
  fluidRow(style = "padding-bottom: 20px", column(12)),
  
  fluidRow(
    column(2),
    column(4,
           ggvisOutput("plot1")
    )
  ),
  
  fluidRow(
    titlePanel("Player Improvement Over Time"),
    align = "center"
  ),
  fluidRow(column(4),
    column(4,
           selectInput("name_player_improvement", "Player Name:",
                       choices = union(names(server_improvement), names(returner_improvement)),
                       selected = "Novak Djokovic"
           ),
           align = "center"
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
    titlePanel("Rally Strength Comparison"),
    align = "center"
  ),
  fluidRow(column(2),
           fluidRow(
             column(4,
                    selectInput("name_rally_comp", "Player Name(s):",
                                choices = union(unique(server_rally$name), unique(returner_rally$name)),
                                multiple = TRUE,
                                selected = c("Novak Djokovic", "Sebastian Baez", "John Isner")
                    ),
                    align = "center"
             ),
             column(4,
                    numericInput("xlim_max", "Max Rally Count:", 
                                 value = 10, min = 1, max = 40
                    ),
                    align = "center"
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
  ),
  fluidRow(
           column(12,
                  h4("Last updated 4/28/2024."),
                  p("Pt-by-pt data retrieved from the", a("Match Charting Project", href="https://github.com/JeffSackmann/tennis_MatchChartingProject", target="_blank"), "and current rankings scraped from ATPTour."),
                  p(a("License", href="https://creativecommons.org/licenses/by-nc-sa/4.0/", target="_blank")),
                  align = "center"
                  ))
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
             main = paste("Serving Improvement for", input$name_player_improvement),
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
             main = paste("Returning Improvement for", input$name_player_improvement),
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
      
      # Filter data for all selected players
      filtered_data <- server_rally[server_rally$name %in% input$name_rally_comp, ]
      
      if (nrow(filtered_data) == 0) {
        plot.new()
        text(0.5, 0.5, "No data available for the selected players.", cex = 1.5)
        return()
      }
      
      # Define colors and ylim for the plot
      colors <- rainbow(length(input$name_rally_comp))
      ylim_all <- range(filtered_data$sa_scaled, na.rm = TRUE)
      
      # Initialize the plot with the first player's data to set axes and main title
      first_player <- filtered_data$name[1]
      first_player_data <- subset(filtered_data, name == first_player)
      
      plot(first_player_data$rallyCount,
           first_player_data$sa_scaled,
           type = "o",
           xlab = "Rally Count",
           ylab = "sa_serving",
           xlim = c(0, input$xlim_max),
           ylim = ylim_all,
           main = "Rally Strength on Serve",
           col = colors[which(input$name_rally_comp == first_player)],
           lwd = 2)
      
      # Add lines for the remaining players
      for (player in input$name_rally_comp[-1]) {  # Skip the first already plotted player
        player_data <- subset(filtered_data, name == player)
        lines(player_data$rallyCount,
              player_data$sa_scaled,
              type = "o",
              col = colors[which(input$name_rally_comp == player)],
              lwd = 2)
      }
      
      # Add a legend to the plot
      legend("topright", 
             legend = input$name_rally_comp, 
             col = colors, 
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
      
      # Filter data for all selected players
      filtered_data <- returner_rally[returner_rally$name %in% input$name_rally_comp, ]
      filtered_data$sa_scaled <- -filtered_data$sa_scaled
      
      if (nrow(filtered_data) == 0) {
        plot.new()
        text(0.5, 0.5, "No data available for the selected players.", cex = 1.5)
        return()
      }
      
      # Define colors and ylim for the plot
      colors <- rainbow(length(input$name_rally_comp))
      ylim_all <- range(filtered_data$sa_scaled, na.rm = TRUE)
      
      # Initialize the plot with the first player's data to set axes and main title
      first_player <- filtered_data$name[1]
      first_player_data <- subset(filtered_data, name == first_player)
      
      plot(first_player_data$rallyCount,
           first_player_data$sa_scaled,
           type = "o",
           xlab = "Rally Count",
           ylab = "sa_returning",
           xlim = c(0, input$xlim_max),
           ylim = ylim_all,
           main = "Rally Strength on Return",
           col = colors[which(input$name_rally_comp == first_player)],
           lwd = 2)
      
      # Add lines for the remaining players
      for (player in input$name_rally_comp[-1]) {  # Skip the first already plotted player
        player_data <- subset(filtered_data, name == player)
        lines(player_data$rallyCount,
              player_data$sa_scaled,
              type = "o",
              col = colors[which(input$name_rally_comp == player)],
              lwd = 2)
      }
      
      # Add a legend to the plot
      legend("bottomright", 
             legend = input$name_rally_comp, 
             col = colors, 
             lty = 1,  # Line type, 1 for solid
             lwd = 2,  # Line width
             pch = 20)  # Type of point
    })
    
  }))
  
}

shinyApp(ui=ui, server=server)
