library(shiny)
library(shinydashboard)
library(dplyr)
library(ggplot2)
library(plotly)
library(reshape2)

# Data Creation
# --------------------------
set.seed(123)
Person_ID <- 1:50
Impairment_Type <- sample(c("Visual", "Hearing"), 50, replace = TRUE)
Difficulty_Level <- sample(c("Low", "Medium", "High"), 50, replace = TRUE, prob = c(0.3,0.4,0.3))
Public_Place <- sample(c("Hospital","Bank","Bus Station","Railway Station","Government Office","Shopping Mall"),50,replace=TRUE)
Waiting_Time_Min <- sample(5:60,50,replace=TRUE)
Needed_Assistance <- sample(c("Yes","No"),50,replace=TRUE,prob=c(0.6,0.4))
Gesture_Accuracy <- ifelse(Impairment_Type=="Hearing",sample(70:100,50,replace=TRUE),sample(50:75,50,replace=TRUE))

accessibility_data <- data.frame(
  Person_ID, Impairment_Type, Difficulty_Level,
  Public_Place, Waiting_Time_Min, Needed_Assistance, Gesture_Accuracy
)

# --------------------------
# UI
# --------------------------
ui <- dashboardPage(
  dashboardHeader(title = "Accessibility Dataset Dashboard"),
  
  dashboardSidebar(
    sidebarMenu(
      menuItem("Filters", tabName = "filters", icon = icon("filter")),
      checkboxGroupInput("impairment_filter", "Impairment Type:", 
                         choices = unique(accessibility_data$Impairment_Type),
                         selected = unique(accessibility_data$Impairment_Type)),
      checkboxGroupInput("place_filter", "Public Place:", 
                         choices = unique(accessibility_data$Public_Place),
                         selected = unique(accessibility_data$Public_Place)),
      checkboxGroupInput("difficulty_filter", "Difficulty Level:", 
                         choices = unique(accessibility_data$Difficulty_Level),
                         selected = unique(accessibility_data$Difficulty_Level))
    )
  ),
  
  dashboardBody(
    fluidRow(
      box(plotlyOutput("plot1"), width = 6, title = "Boxplot: Gesture Accuracy by Impairment Type", status = "primary", solidHeader = TRUE),
      box(plotlyOutput("plot2"), width = 6, title = "Line Chart: Avg Gesture Accuracy by Difficulty", status = "primary", solidHeader = TRUE)
    ),
    fluidRow(
      box(plotlyOutput("plot3"), width = 6, title = "Bar Chart: Gesture Accuracy by Public Place", status = "success", solidHeader = TRUE),
      box(plotlyOutput("plot4"), width = 6, title = "Grouped Bar Chart: Gesture Accuracy vs Assistance & Difficulty", status = "success", solidHeader = TRUE)
    ),
    fluidRow(
      box(plotlyOutput("plot5"), width = 6, title = "Scatter Plot: Waiting Time vs Gesture Accuracy", status = "warning", solidHeader = TRUE),
      box(plotlyOutput("plot6"), width = 6, title = "Heatmap: Gesture Accuracy by Place & Difficulty", status = "warning", solidHeader = TRUE)
    ),
    fluidRow(
      box(plotlyOutput("plot7"), width = 12, title = "Violin Plot: Distribution of Gesture Accuracy by Public Place", status = "danger", solidHeader = TRUE)
    ),
    fluidRow(
      box(verbatimTextOutput("insights"), width = 12, title = "Real-World Insights", status = "info", solidHeader = TRUE)
    )
  )
)

# --------------------------
# Server
# --------------------------
server <- function(input, output) {
  
  filtered_data <- reactive({
    accessibility_data %>%
      filter(Impairment_Type %in% input$impairment_filter,
             Public_Place %in% input$place_filter,
             Difficulty_Level %in% input$difficulty_filter)
  })
  
  # Plot 1: Boxplot
  output$plot1 <- renderPlotly({
    p <- ggplot(filtered_data(), aes(x=Impairment_Type, y=Gesture_Accuracy, fill=Impairment_Type)) +
      geom_boxplot(alpha=0.8) +
      labs(title="Boxplot: Gesture Accuracy by Impairment Type", y="Gesture Accuracy (%)", x="Impairment Type") +
      scale_fill_manual(values=c("#FF9999","#66CC99")) +
      theme_minimal(base_size=14)
    ggplotly(p)
  })
  
  # Plot 2: Line Chart
  output$plot2 <- renderPlotly({
    avg_acc <- filtered_data() %>% group_by(Difficulty_Level) %>% summarise(Avg_Gesture=mean(Gesture_Accuracy))
    p <- ggplot(avg_acc, aes(x=Difficulty_Level, y=Avg_Gesture, group=1)) +
      geom_line(color="#3366CC", size=1.5) +
      geom_point(color="#FF6600", size=4) +
      labs(title="Line Chart: Avg Gesture Accuracy by Difficulty", y="Average Accuracy (%)", x="Difficulty Level") +
      theme_minimal(base_size=14)
    ggplotly(p)
  })
  
  # Plot 3: Bar Chart
  output$plot3 <- renderPlotly({
    p <- ggplot(filtered_data(), aes(x=Public_Place, y=Gesture_Accuracy, fill=Public_Place)) +
      geom_bar(stat="summary", fun="mean") +
      scale_fill_brewer(palette="Set2") +
      theme_minimal(base_size=14) +
      theme(axis.text.x=element_text(angle=45, hjust=1)) +
      labs(title="Bar Chart: Gesture Accuracy by Public Place", y="Average Accuracy (%)", x="Public Place")
    ggplotly(p)
  })
  
  # Plot 4: Grouped Bar Chart
  output$plot4 <- renderPlotly({
    avg_data <- filtered_data() %>% group_by(Difficulty_Level, Needed_Assistance) %>% summarise(Avg_Gesture=mean(Gesture_Accuracy))
    p <- ggplot(avg_data, aes(x=Difficulty_Level, y=Avg_Gesture, fill=Needed_Assistance)) +
      geom_bar(stat="identity", position="dodge") +
      scale_fill_manual(values=c("#FF6666","#66CCFF")) +
      labs(title="Grouped Bar Chart: Gesture Accuracy vs Assistance & Difficulty", y="Average Accuracy (%)", x="Difficulty Level") +
      theme_minimal(base_size=14)
    ggplotly(p)
  })
  
  # Plot 5: Scatter Plot
  output$plot5 <- renderPlotly({
    p <- ggplot(filtered_data(), aes(x=Gesture_Accuracy, y=Waiting_Time_Min, color=Impairment_Type)) +
      geom_point(size=3, alpha=0.8) +
      geom_smooth(method="lm", se=FALSE, linetype="dashed", color="black") +
      scale_color_manual(values=c("#FF6666","#66CC99")) +
      labs(title="Scatter Plot: Waiting Time vs Gesture Accuracy", y="Waiting Time (min)", x="Gesture Accuracy (%)") +
      theme_minimal(base_size=14)
    ggplotly(p)
  })
  
  # Plot 6: Heatmap
  output$plot6 <- renderPlotly({
    heat_data <- filtered_data() %>% group_by(Public_Place,Difficulty_Level) %>% summarise(Avg_Gesture=mean(Gesture_Accuracy)) %>% ungroup()
    p <- ggplot(heat_data, aes(x=Difficulty_Level, y=Public_Place, fill=Avg_Gesture)) +
      geom_tile(color="white") +
      scale_fill_gradient(low="#FF6666", high="#66CC66") +
      labs(title="Heatmap: Gesture Accuracy by Place & Difficulty", y="Public Place", x="Difficulty Level", fill="Avg Accuracy (%)") +
      theme_minimal(base_size=14)
    ggplotly(p)
  })
  
  # Plot 7: Violin Plot
  output$plot7 <- renderPlotly({
    p <- ggplot(filtered_data(), aes(x=Public_Place, y=Gesture_Accuracy, fill=Public_Place)) +
      geom_violin(trim=FALSE, alpha=0.7) +
      geom_jitter(width=0.1, alpha=0.5) +
      scale_fill_brewer(palette="Pastel1") +
      labs(title="Violin Plot: Distribution of Gesture Accuracy by Public Place", y="Gesture Accuracy (%)", x="Public Place") +
      theme_minimal(base_size=14) +
      theme(axis.text.x=element_text(angle=45, hjust=1))
    ggplotly(p)
  })
  
  # Insights
  output$insights <- renderPrint({
    data <- filtered_data()
    cat("===== Real-World Insights =====\n\n")
    most_common_impairment <- data %>% count(Impairment_Type) %>% arrange(desc(n)) %>% slice(1)
    cat("1. Most common impairment type:", most_common_impairment$Impairment_Type, "\n\n")
    
    longest_wait_place <- data %>% group_by(Public_Place) %>% summarise(Avg_Wait = mean(Waiting_Time_Min)) %>% arrange(desc(Avg_Wait)) %>% slice(1)
    cat("2. Public place with highest average waiting time:", longest_wait_place$Public_Place, "(", round(longest_wait_place$Avg_Wait,2), "min)\n\n")
    
    most_assistance_difficulty <- data %>% filter(Needed_Assistance=="Yes") %>% count(Difficulty_Level) %>% arrange(desc(n)) %>% slice(1)
    cat("3. Difficulty level requiring most assistance:", most_assistance_difficulty$Difficulty_Level, "\n\n")
    
    best_gesture_impairment <- data %>% group_by(Impairment_Type) %>% summarise(Avg_Gesture = mean(Gesture_Accuracy)) %>% arrange(desc(Avg_Gesture)) %>% slice(1)
    cat("4. Impairment type with highest gesture accuracy:", best_gesture_impairment$Impairment_Type, "(", round(best_gesture_impairment$Avg_Gesture,2), "% )\n\n")
    
    best_gesture_place <- data %>% group_by(Public_Place) %>% summarise(Avg_Gesture = mean(Gesture_Accuracy)) %>% arrange(desc(Avg_Gesture)) %>% slice(1)
    cat("5. Best gesture performance in public place:", best_gesture_place$Public_Place, "(", round(best_gesture_place$Avg_Gesture,2), "% )\n\n")
    
    avg_gesture_difficulty <- data %>% group_by(Difficulty_Level) %>% summarise(Avg_Gesture = mean(Gesture_Accuracy))
    cat("6. Average Gesture Accuracy by Difficulty Level:\n")
    print(avg_gesture_difficulty)
    cat("\nObservation: Higher difficulty levels tend to reduce gesture accuracy, indicating more assistance may be needed.\n")
  })
}

# --------------------------
# Run App
# --------------------------
shinyApp(ui = ui, server = server)
