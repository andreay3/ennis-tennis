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
    titlePanel("Ranking Players & Efficient Frontier (All-Time)"),
    align = "center"
  ),
  fluidRow(
    column(2),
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
    column(4,
           selectInput("plot_players",
                       "Plot the Following Players:",
                       c("All",
                         "In Current ATP Top 100",
                         "In Career ATP Serve Leaderboard Top 100",
                         "In Career ATP Return Leaderboard Top 100"),
                       selected = "All-Time"
           )
           ),
    align = "center"
  ),
  DT::dataTableOutput("table"),
  
  fluidRow(style = "padding-bottom: 20px", column(12)),
  
  fluidRow(
    column(12,
           ggvisOutput("plot1"),
           align="center"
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
           plotOutput("combined_improvement")
           ),
    column(6,
           plotOutput("net_improvement")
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
                    numericInput("xlim_max", "Max Rally Length:", 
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
                  h4("Last updated 4/30/2024"),
                  p("Historical point-by-point data retrieved from the", a("Match Charting Project", href="https://github.com/JeffSackmann/tennis_MatchChartingProject", target="_blank"), "and current rankings/ratings scraped from ATPTour"),
                  p(a("License", href="https://creativecommons.org/licenses/by-nc-sa/4.0/", target="_blank"), "- App design inspired by", a("gridwar.xyz", href="https://gridwar.xyz/", target="_blank")),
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
      
      player <- data[data$player_name == x$player_name, ]
      
      tooltip_content <- paste0("<b>", player$player_name, "</b><br>",
                                "Net Advantage: ", player$net_adv, "<br>",
                                "Total Pts: ", format(player$total_pts, big.mark=",", scientific=FALSE))
      
      if (!is.na(player$ATP_rank) && !is.na(player$ATP_pts)) {
        atp_info <- paste0("<br>ATP Rank (Pts): ", player$ATP_rank, " (", format(player$ATP_pts, big.mark=",", scientific=FALSE), ")")
        tooltip_content <- paste0(tooltip_content, atp_info)
      }
      
      return(tooltip_content)
    }
    
    vis <- reactive({
      data <- filtered_data()

      # Labels for axes
      xvar_name <- "Adv on Serve"
      yvar_name <- "Adv on Return"

      if (input$plot_players == "All") {
        data$rank_or_rating <- 0
        color_range <- c("grey", "grey")
      } else if (input$plot_players == "In Current ATP Top 100") {
        data <- data %>% filter(!is.na(ATP_rank))
        data$rank_or_rating <- data$ATP_rank
        color_range <- c("blue", "red")
      } else if (input$plot_players == "In Career ATP Serve Leaderboard Top 100") {
        data <- data %>% filter(!is.na(serve_rating))
        data$rank_or_rating <- data$serve_rating
        color_range <- c("red", "blue")
      } else if (input$plot_players == "In Career ATP Return Leaderboard Top 100") {
        data <- data %>% filter(!is.na(return_rating))
        data$rank_or_rating <- data$return_rating
        color_range <- c("red", "blue")
      }
      
      xvar <- as.numeric(data$adv_serv)
      yvar <- as.numeric(data$adv_ret)

      data %>%
        ggvis(x = ~xvar, y = ~yvar, fill = ~rank_or_rating) %>%
        layer_points(size := 50, size.hover := 200,
                     fillOpacity := 0.7, fillOpacity.hover := 0.9,
                     key := ~player_name) %>%
        add_tooltip(player_tooltip, "hover") %>%
        add_axis("x", title = xvar_name) %>%
        add_axis("y", title = yvar_name) %>%
        # color_scale %>%
        #add_legend("stroke", title = "Won Oscar", values = c("Yes", "No")) %>%
        #scale_nominal("stroke", domain = c("Yes", "No"),
        #range = c("orange", "#aaa")) %>%
        set_options(width = 600, height = 400) %>%
        scale_numeric("fill", domain = c(min(data$rank_or_rating), max(data$rank_or_rating)), range = color_range)

    })
    
    vis %>% bind_shiny("plot1")
    
    ##### Player improvements line charts #####
    output$combined_improvement <- renderPlot({
      # Plot for server improvement
      plot(server_improvement[[input$name_player_improvement]]$Year, 
           server_improvement[[input$name_player_improvement]]$sa_server_total,
           type = "o", 
           xlab = "Year", 
           ylab = "Adv on Serve", 
           main = paste("Improvement on Serve/Return for", input$name_player_improvement),
           col = "blue",
           lwd = 2, # line width
           ylim = range(c(server_improvement[[input$name_player_improvement]]$sa_server_total)))
      
      # Adding a secondary y-axis for returner improvement
      par(new = TRUE)
      plot(returner_improvement[[input$name_player_improvement]]$Year, 
           returner_improvement[[input$name_player_improvement]]$sa_returner_total,
           type = "o", 
           xlab = "", 
           ylab = "",
           axes = FALSE,
           lty = 1, # line type
           col = "red",
           lwd = 2) # line width
      
      # Adding right-side y-axis
      axis(side = 4, at = pretty(returner_improvement[[input$name_player_improvement]]$sa_returner_total))
      mtext("Adv on Return", side = 4, line = -1.5)
      
      legend("bottomright", 
             legend = c("adv_serv", "adv_ret"),
             col = c("blue", "red"), 
             lty = 1:1, 
             lwd = 2)
      grid(nx = NULL, ny = NULL, col = "gray", lty = "dotted")
    })
    
    output$net_improvement <- renderPlot({
      server_df <- server_improvement[[input$name_player_improvement]]
      returner_df <- returner_improvement[[input$name_player_improvement]]
      
      # Merge the data frames by 'Year'
      merged_df <- merge(server_df, returner_df, by = "Year", all = FALSE) # all = FALSE ensures only matching years are considered
      
      # Calculate the sum of sa_server_total and sa_returner_total
      merged_df$net_improvement <- with(merged_df, sa_server_total + sa_returner_total)
      
      plot(merged_df$Year,
           merged_df$net_improvement,
           type = "o", # or "l" for just lines
           xlab = "Year",
           ylab = "Net Advantage",
           main = paste("Net Improvement for", input$name_player_improvement),
           col = "purple",
           lwd = 2) # line width
      
      # Add a grid for better visibility
      grid(nx = NULL, ny = NULL, col = "gray", lty = "dotted")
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
           xlab = "Shot # of Rally",
           ylab = "Adv on Serve",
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
      grid(nx = NULL, ny = NULL, col = "gray", lty = "dotted")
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
           xlab = "Shot # of Rally",
           ylab = "Adv on Return",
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
      grid(nx = NULL, ny = NULL, col = "gray", lty = "dotted")
    })
    
  }))
  
}

shinyApp(ui=ui, server=server)
