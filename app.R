# ============================================================
# CLUSTER SAMPLING – POPULATION MEAN (R SHINY APP)
# ============================================================

library(shiny)
library(ggplot2)
library(dplyr)

# ---------------- UI ----------------
ui <- fluidPage(
  
  titlePanel("Cluster Sampling for Population Mean"),
  
  sidebarLayout(
    
    sidebarPanel(
      h4("Input Parameters"),
      
      numericInput("N", "Total Population Size (N)", value = 1000),
      numericInput("M", "Units per Cluster (M)", value = 20),
      numericInput("sigma", "Population Std Deviation (σ)", value = 15),
      numericInput("error", "Allowable Error (d)", value = 2),
      numericInput("z", "Z value (Confidence Level)", value = 1.96),
      
      hr(),
      numericInput("cost", "Cost per Cluster (₹)", value = 500),
      numericInput("time", "Time per Cluster (hours)", value = 2),
      
      actionButton("calc", "Run Sampling Design")
    ),
    
    mainPanel(
      h4("Results"),
      verbatimTextOutput("results"),
      hr(),
      h4("Experimental Design Plot"),
      plotOutput("clusterPlot")
    )
  )
)

# ---------------- SERVER ----------------
server <- function(input, output) {
  
  calc_values <- eventReactive(input$calc, {
    
    # Total clusters
    K <- input$N / input$M
    
    # Required clusters (approx formula)
    n_clusters <- ceiling((input$z^2 * input$sigma^2) /
                            (input$error^2 * input$M))
    
    # Approx sampling bias (cluster sampling vs SRS)
    bias <- (input$sigma^2 / input$M) * 0.05
    
    # Expected cost & time
    total_cost <- n_clusters * input$cost
    total_time <- n_clusters * input$time
    
    list(
      K = K,
      n_clusters = n_clusters,
      bias = bias,
      cost = total_cost,
      time = total_time
    )
  })
  
  output$results <- renderText({
    req(calc_values())
    
    paste(
      "Total Number of Clusters (K):", calc_values()$K,
      "\nRequired Number of Sampled Clusters:", calc_values()$n_clusters,
      "\nApproximate Sampling Bias:", round(calc_values()$bias, 3),
      "\nExpected Survey Cost (₹):", calc_values()$cost,
      "\nExpected Survey Time (hours):", calc_values()$time
    )
  })
  
  output$clusterPlot <- renderPlot({
    req(calc_values())
    
    clusters <- data.frame(
      cluster = 1:calc_values()$K,
      sampled = ifelse(1:calc_values()$K <= calc_values()$n_clusters,
                       "Sampled", "Not Sampled")
    )
    
    ggplot(clusters, aes(x = cluster, y = 1, color = sampled)) +
      geom_point(size = 4) +
      scale_color_manual(values = c("Sampled" = "blue",
                                    "Not Sampled" = "grey")) +
      labs(
        title = "Cluster Sampling Design",
        x = "Cluster Number",
        y = ""
      ) +
      theme_minimal() +
      theme(axis.text.y = element_blank(),
            axis.ticks.y = element_blank())
  })
}

# ---------------- RUN APP ----------------
shinyApp(ui = ui, server = server)
