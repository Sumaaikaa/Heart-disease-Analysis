library(RMariaDB)
library(shiny)
library(shinydashboard)
library(ggplot2)
library(dplyr)
library(plotly)
library(GGally)
library(corrplot)
library(DT)

getwd()
setwd("C:/Users/SHOP WITH HOPE/Desktop/workingwithR")
path1 <- "C:/ProgramData/MySQL/MySQL Server 8.0/Uploads/user1.cnf"
database1 <- "heart_data"
con1 <- dbConnect(RMariaDB :: MariaDB(), default.file=path1,group=database1)
dbListTables(con1)


dataset <- dbReadTable(con1,"heart_table")
num_1 <- 
  dataset%>%
  mutate(num = ifelse(num == 0, "No Disease", "Disease"))
dataset <- dataset %>%
  mutate(cp = recode(cp,
                     `0` = "typical angina",
                     `1` = "atypical angina",
                     `2` = "non-anginal",
                     `3` = "asymptomatic"))


age_cpdata <- dataset %>%
  mutate(age_group = cut(
    age,
    breaks = c(20, 30, 40, 50, 60, 70, 80),
    labels = c("20-29", "30-39", "40-49", "50-59", "60-69", "70-79"),
    right = FALSE
  )) %>%
  group_by(age_group, cp) %>%
  summarise(`total` = n(), .groups = "drop")

Chol_cleaned <- num_1 %>%
  mutate(chol = ifelse(chol == 0, NA, chol))

data_lollipop <- dataset %>%
  group_by(cp) %>%
  summarise(mean_chol = mean(chol, na.rm = TRUE)) %>%
  arrange(mean_chol)

dataset <- dataset %>%
  mutate(age_group = cut(
    age,
    breaks = c(0, 39, 49, 59, Inf),
    labels = c("<40", "40-49", "50-59", "60+")
  ))
age_cpdata <- dataset %>%
  group_by(age_group, cp) %>%
  summarise(`total_patients` = n(), .groups = 'drop')


ui <- dashboardPage(
  dashboardHeader(title = "Heart Disease Dashboard"),
  dashboardSidebar(
    sidebarMenu(
      menuItem("Overview", tabName = "overview", icon = icon("dashboard")),
      menuItem("Cholesterol Analysis", tabName = "cholesterol", icon = icon("tint")),
      menuItem("Heart-rate Analysis", tabName = "heartrate", icon = icon("heartbeat")),
      menuItem("Blood Pressure Analysis", tabName = "bp", icon = icon("tint-slash")),
      menuItem("Summary", tabName = "summary", icon = icon("chart-bar")),
      selectInput("sex_input", "Select Gender:", choices = c("All", "Male", "Female"), selected = "All"),
      sliderInput("age_input", "Age Range:", min = 20, max = 80, value = c(30, 70)),
      checkboxGroupInput("cp_input", "Chest Pain Types:", 
                         choices = unique(dataset$cp), selected = unique(dataset$cp))
    )
  ),
  
  dashboardBody(
    tabItems(
      # OVERVIEW
      tabItem(tabName = "overview",
              fluidRow(
                valueBoxOutput("avg_chol"),
                valueBoxOutput("avg_hr"),
                valueBoxOutput("avg_bp"),
                valueBoxOutput("total_patients")
              ),
              fluidRow(
                box(title = "Division of chest pain by Age group",solidHeader = TRUE,plotlyOutput("overview_plot1", height = "350px"), width = 6),
                
                box(title = "Violin Chart",solidHeader = TRUE,plotlyOutput("overview_plot2", height = "350px"), width = 6)
              ),
              
              
              fluidRow(
                box(plotlyOutput("pie1", height = "300px"), width = 4),
                
                box(plotlyOutput("pie2", height = "300px"), width = 4),
                
                box(plotlyOutput("slop1", height = "300px"), width = 4)
              )
      ),
      
      # CHOLESTEROL
      tabItem(tabName = "cholesterol",
              fluidRow(
                box(plotlyOutput("chol_dist"), width = 6),
                box(plotlyOutput("chol_rib"), width = 6),
                box(plotlyOutput("chol_bub"), width = 8),
                box(plotlyOutput("chol_li"),width=4)
                
                
                
              )
      ),
      
      # HEART RATE
      tabItem(tabName = "heartrate",
              fluidRow(
                box(plotlyOutput("hr_dist"), width = 6),
                box(plotlyOutput("hr_vs_disease"), width = 6),
                box(plotlyOutput("hr"),width =6),
                box(plotlyOutput("den"),width =6)
                
                
              )
      ),
      
      # BLOOD PRESSURE
      tabItem(tabName = "bp",
              fluidRow(
                box(plotlyOutput("bp_dist"), width = 6),
                box(plotlyOutput("bp_d"), width = 6),
                box(plotlyOutput("bp"), width = 6),
                box(plotlyOutput("bp_t"), width = 6)
                
              )
      ),
      
      # SUMMARY
      tabItem(tabName = "summary",
              fluidRow(
                valueBoxOutput("total_patients"),
                valueBoxOutput("heart_disease_rate"),
                valueBoxOutput("avg_cholesterol")
              ),
              fluidRow(
                column(6, plotlyOutput("bar_by_sex")),
                column(6, plotlyOutput("cp_pie"))
              ),
              fluidRow(
                column(12, verbatimTextOutput("summary_text"))
              ),
              fluidRow(
                column(12, DT::dataTableOutput("summary_table"))
              )
      )
      
   
    )
  )
  
)


# SERVER
server <- function(input, output,session) {
  
  selected_data <- reactive({
    click_data <- event_data("plotly_click", source = "overview_plot1")
    if (is.null(click_data)) return(Chol_cleaned)
    click_cp <- levels(factor(age_cpdata$cp))[click_data$curveNumber + 1]
    Chol_cleaned %>% filter(cp == click_cp)
  })
  selected_data2 <- reactive({
    click_data <- event_data("plotly_click", source = "hr_dist")
    if (is.null(click_data)) return(dataset)
    
    clicked_thal <- Chol_cleaned %>%
      count(thal) %>%
      arrange(thal) %>%
      pull(thal) %>%
      .[click_data$curveNumber + 1]
    
    Chol_cleaned %>% filter(thal == clicked_thal)
  })
  
  selected_data3 <- reactive({
    click_data <- event_data("plotly_click", source = "chol_dist")
    if (is.null(click_data)) return(Chol_cleaned)
    
    disease_status_levels <- c("Disease", "No Disease")  
    clicked_status <- disease_status_levels[click_data$curveNumber + 1]
    
    Chol_cleaned %>%
      filter(num == clicked_status)
  })
  
  # Value Boxes
  output$avg_chol <- renderValueBox({
    valueBox(round(mean(dataset$chol, na.rm = TRUE), 1), "Avg Cholesterol", icon = icon("tint"), color = "purple")
  })
  
  output$avg_hr <- renderValueBox({
    valueBox(round(mean(dataset$thalach, na.rm = TRUE), 1), "Avg Heart Rate", icon = icon("heartbeat"), color = "fuchsia")
  })
  
  output$avg_bp <- renderValueBox({
    valueBox(round(mean(dataset$trestbps, na.rm = TRUE), 1), "Avg Blood Pressure", icon = icon("tint-slash"), color = "aqua")
  })
  
  output$total_patients <- renderValueBox({
    valueBox(nrow(dataset), "Total Patients", icon = icon("users"), color = "maroon")
  })
  
  # Overview Plots
  output$overview_plot1 <- renderPlotly({
    
    p1 <- ggplot(age_cpdata, aes(x = age_group, y = total_patients, fill = cp)) +
      geom_col() +
      coord_flip() +
      scale_fill_manual(values = c(
        "asymptomatic" = "#4E1E55",
        "atypical angina" = "#73307D",
        "non-anginal" = "#9F48AC",
        "typical angina" = "#DD61EF"
      )) +
      labs(title = "Division of Chest-pain", x = "Age Group", y = "Number of Patients") +
      theme_minimal()
    
    p1_g <- ggplotly(p1, source = "overview_plot1")
    
    p1_g
  })
  
  output$overview_plot2 <- renderPlotly({
  
    p2 <- ggplot(selected_data(), aes(x = cp, y = trestbps, fill = cp)) +
      geom_violin(trim = FALSE, alpha = 0.7) +
      facet_wrap(~cp) +
      scale_fill_manual(values = c(
        "asymptomatic" = "#4E1E55",
        "atypical angina" = "#73307D",
        "non-anginal" = "#9F48AC",
        "typical angina" = "#DD61EF"
      )) +
      labs(title = "Blood Pressure by Chest Pain", x = "Chest Pain Type", y = "Blood Pressure") +
      theme_minimal()
    ggplotly(p2)
  })
  
  session$onSessionEnded(function() {
    dbDisconnect(con1)
  })
  
  output$pie1 <- renderPlotly({
    
    gender_data <- dataset %>% count(sex) %>%
      mutate(label = ifelse(sex == "Male", "Male", "Female"))
    plot_ly(
      gender_data,
      labels = ~label,
      values = ~n,
      type = "pie",
      textinfo = "label+percent",
      insidetextorientation = "radial",
      marker = list(colors = c("#A8337D", "#F3B4DC"))
    ) %>%
      layout(
        title = list(
          text = "Gender Distribution",
          font = list(size = 17, color = "#4E1E55", family = "Arial"),
          x = 0.5
        ),
        showlegend = TRUE
      )
  })
  
  
  output$pie2 <- renderPlotly({
    
    plot_data <- dataset %>%
      mutate(disease_status = ifelse(num == 0, "No Disease", "Disease")) %>%
      count(disease_status)
    
    plot_ly(
      plot_data,  
      labels = ~disease_status,
      values = ~n,
      type = "pie",
      textinfo = "label+percent",
      marker = list(colors = c("#A8337D", "#F3B4DC"))
    ) %>%
      layout(
        title = list(
          text = "Disease Distribution",
          font = list(size = 17, color = "#4E1E55", family = "Arial"),
          x = 0.5
        ),
        showlegend = TRUE
        
      )
   
    
  })
  
  output$slop1 <- renderPlotly({
   
    slope_data <- Chol_cleaned %>%
     group_by(sex, num) %>%
      summarise(mean_chol = mean(chol, na.rm = TRUE), .groups = "drop")
    
    
    p <- ggplot(slope_data, aes(x = num, y = mean_chol, group = sex, color = sex)) +
      geom_line(size = 1.5) +
      geom_point(size = 4) +
      scale_color_manual(values = c("Male" = "#A8337D", "Female" = "#F3B4DC")) +
      labs(title = "Change in Mean Cholesterol",
           x = "", y = "Mean Cholesterol") +
      theme_minimal() +
      theme(plot.title = element_text(size = 12, hjust = 0.5),
            legend.title = element_blank())
    
    ggplotly(p)
  })
  
  
  
  # Cholesterol Histogram
  output$chol_dist <- renderPlotly({
    p <- ggplot(selected_data3(), aes(x = chol, fill = num) )+
      geom_histogram(binwidth = 10, color = '#F5F5F5', alpha = 0.7, position = "identity") + 
      scale_fill_manual(values = c("No Disease" = "#F3B4DC", "Disease" = "#A8337D")) + 
      coord_cartesian(ylim = c(0, 40)) +
      labs(
        title = "Cholesterol Distribution by Disease Status",
        x = "Cholesterol",
        y = "Number of Patients",
        fill = "Disease Status"
      ) +
      theme_minimal()
    
    s1 <- ggplotly(p, source = "chol_dist")
    #event_register(s1, 'plotly_click')
    s1
  })
  
  # Rib Plot
  output$chol_rib <- renderPlotly({
    p <- ggplot(selected_data3(), aes(x = age, y = chol, 
                                      color = num, 
                                      fill = num)) +
      geom_point(alpha = 0.3, size = 1) +
      geom_smooth(method = "loess", se = TRUE, alpha = 0.3, size = 1.2) +
      scale_color_manual(values = c("No Disease" = "#F3B4DC", "Disease" = "#A8337D")) +
      scale_fill_manual(values = c("No Disease" = "#F3B4DC", "Disease" = "#A8337D")) +
      labs(
        title = "Cholesterol Trends by Disease Status",
        x = "Age",
        y = "Cholesterol Level",
        color = "Disease Status",
        fill = "Disease Status"
      ) +
      theme_minimal() +
      theme(
        plot.title = element_text(face = "bold", color = "#A8337D", size = 18, hjust = 0.5),
        axis.title = element_text(face = "bold"),
        legend.position = "top"
      )
    
    ggplotly(p)
  })
  
  # Bubble Chart
  output$chol_bub <- renderPlotly({
    p <- ggplot(selected_data3(), aes(
      x = age,
      y = chol,
      size = thalach,
      color = num
    )) +
      geom_point(alpha = 0.6) +
      scale_color_manual(values = c("No Disease" = "#F3B4DC", "Disease" = "#A8337D")) +
      scale_size(range = c(1, 5)) +
      labs(
        title = "Bubble Chart: Age vs Cholesterol",
        x = "Age",
        y = "Cholesterol",
        size = "Max HR",
        color = "Disease Status"
      ) +
      theme_minimal() +
      theme(
        plot.title = element_text(face = "bold", color = "#A8337D", size = 20, hjust = 0.6),
        axis.title = element_text(face = "bold"),
        legend.position = "top"
      )
    
    ggplotly(p)
  })
  
  # Density Plot
  output$chol_li <- renderPlotly({
    c1 <- ggplot(selected_data3(), aes(x = chol, fill = num)) +
      geom_density(alpha = 0.6) +
      scale_fill_manual(values = c("No Disease" = "#F3B4DC", "Disease" = "#A8337D")) +
      labs(
        title = "Cholesterol Dist by Disease Status",
        x = "Cholesterol",
        y = "Density",
        fill = "Disease Status"
      ) +
      theme_minimal(base_size = 10) +
      theme(
        plot.title = element_text(face = "bold", color = "#A8337D", size = 13, hjust = 0.6),
        axis.title = element_text(face = "bold"),
        legend.position = "top"
      )
    ggplotly(c1)
  })
  
  
  output$hr_dist <- renderPlotly({
    p <-ggplot(dataset, aes(x = thalach,fill=thal))+geom_histogram(binwidth = 10, color = '#F5F5F5', alpha = 0.7, position = "identity" )+ 
      scale_fill_manual(values=c("fixed defect" = "#C7B8E7", "normal" = "#9F48AC", "reversable defect" = "#9071CE")) + 
      coord_cartesian(ylim = c(0, 100))+
      labs(
        title = "Heart-rate Dist. by Chest-Pain",
        x = "Heart-Rate",
        y = "Number of Patients",
        fill = "Chest-pain"
      ) +
      theme_minimal(base_size = 16)
    
    s1 <- ggplotly(p, source = "hr_dist")
    s1
    
  })
  
  output$hr_vs_disease <- renderPlotly({
    p <- ggplot(selected_data2(), aes(x = factor(num), y = thalach, fill = thal)) +
      geom_boxplot() + scale_fill_manual(values=c("fixed defect" = "#C7B8E7", "normal" = "#9F48AC", "reversable defect" = "#9071CE"))+
      labs(title = "Heart Rate by Disease Status", x = "Heart Disease", y = "Max Heart Rate") +
      theme_minimal()
    ggplotly(p)
  })
  output$hr<- renderPlotly({
    h<-ggplot(selected_data2(), aes(x = age, y = thalach, fill = thal)) +
      geom_area(alpha = 0.6, position = "identity") +
      scale_fill_manual(values=c("fixed defect" = "#C7B8E7", "normal" = "#9F48AC", "reversable defect" = "#9071CE"))+
      labs(title = "Area chart: Age vs Heart-rate", x = "Age", y = "Heart-rate",  color = "Chest Pain")+
      theme_minimal()
    ggplotly(h)
    
  })
  output$den<- renderPlotly({
    p <- ggplot(num_1, aes(x = thalach, fill = num)) +
      geom_density(alpha = 0.5) +
      scale_fill_manual(values = c("No Disease" = "#F3B4DC", "Disease" = "#A8337D")) +
      labs(
        title = "Density of Heart Rates by Disease Status",
        x = "Maximum Heart Rate",
        y = "Density",
        fill = "Disease Status"
      ) +
      theme_minimal(base_size = 14)
    
    ggplotly(p)
    
  })
  
  # Blood Pressure Tab
  output$bp_dist <- renderPlotly({
    p <- ggplot(selected_data(), aes(x = trestbps,fill=cp))+geom_histogram(binwidth = 10, color = '#F5F5F5', alpha = 0.7, position = "identity" )+ 
      scale_fill_manual(values= c("asymptomatic" = "#4E1E55", "atypical angina" = "#73307D", "non-anginal" = "#9F48AC","typical angina"= "#DD61EF")) + 
      coord_cartesian(ylim = c(0, 100))+
      labs(
        title = "Heart-rate Dist. by Chest-Pain",
        x = "Heart-Rate",
        y = "Number of Patients",
        fill = "Chest-pain"
      ) +
      theme_minimal()+
      theme(
        plot.title = element_text(face = "bold", color = "#A8337D", size = 20, hjust = 0.6),
        axis.title = element_text(face = "bold"),
        legend.position = "top"
      )
    ggplotly(p)
  })
 
  output$bp_d <- renderPlotly({
    p <- ggplot(selected_data(), aes(x = trestbps, fill = cp)) +
      geom_density(alpha = 0.5) +
      scale_fill_manual(values= c("asymptomatic" = "#4E1E55", "atypical angina" = "#73307D", "non-anginal" = "#9F48AC","typical angina"= "#DD61EF")) +
      labs(
        title = "Density of Blood pressure by Chest-pain",
        x = "Maximum Heart Rate",
        y = "Density",
        fill = "Disease Status"
      ) +
      theme_minimal()
    
    ggplotly(p)
  })
  output$bp<- renderPlotly({
    p <- ggplot(selected_data(), aes(x = cp, y = trestbps, fill = cp)) +
      geom_boxplot(alpha = 0.7, outlier.color = "gray30", outlier.shape = 16) +  
      facet_wrap(~cp) +
      scale_fill_manual(values = c(
        "asymptomatic" = "#4E1E55",
        "atypical angina" = "#73307D",
        "non-anginal" = "#9F48AC",
        "typical angina" = "#DD61EF"
      ))+
      theme_minimal() +
      labs(
        title = "Boxplot of Blood Pressure by Chest Pain Type",
        x = "Chest Pain Type",
        y = "Resting Blood Pressure (trestbps)"
      ) 
    
    ggplotly(p)
    
  })
  
  output$bp_t <- renderPlotly({
    bp_data <- selected_data() %>%
      group_by(sex, num,cp) %>%
      summarise(mean_bp = mean(trestbps, na.rm = TRUE), .groups = "drop")
    
    p <- ggplot(bp_data, aes(x = cp, y = mean_bp, group = cp, color = cp)) +
      geom_line(size = 1.5) +
      geom_point(size = 4) +
      scale_color_manual(values= c("asymptomatic" = "#4E1E55", "atypical angina" = "#73307D", "non-anginal" = "#9F48AC","typical angina"= "#DD61EF")) +
      labs(title = "Change in Mean Blood Pressure",
           x = "Heart Disease Status",
           y = "Mean Resting BP (mm Hg)") +facet_wrap(~sex)+
      theme_minimal()
    ggplotly(p)})
    
    #sumarry
    output$total_patients <- renderValueBox({
      valueBox(
        value = nrow(Chol_cleaned),
        subtitle = "Total Patients",
        icon = icon("users"),
        color = "purple"
      )
    })
    
  
  output$heart_disease_rate <- renderValueBox({
    rate <- mean((Chol_cleaned$num == "Disease") * 100)
    valueBox(
      value = paste0(round(rate, 1), "%"),
      subtitle = "Heart Disease Rate",
      icon = icon("heartbeat"),
      color = "purple"
    )
  })
  output$avg_cholesterol <- renderValueBox({
    avg_chol <- mean(Chol_cleaned$chol, na.rm = TRUE)
    valueBox(
      value = paste0(round(avg_chol, 1), " mg/dL"),
      subtitle = "Average Cholesterol",
      icon = icon("tint"),
      color = "purple"
    )
  })
  output$bar_by_sex <- renderPlotly({
    plot_data <- Chol_cleaned %>%
      group_by(sex, num) %>%
      summarise(count = n(), .groups = "drop")
    
    p <- ggplot(plot_data, aes(x = sex, y = count, fill = factor(num))) +
      geom_bar(stat = "identity", position = "dodge") +
      scale_fill_manual(values = c("No Disease" = "#F3B4DC", "Disease" = "#A8337D")) +
      labs(
        x = "Sex", y = "Count",
        fill = "Heart Disease",
        title = "Heart Disease Cases by Sex"
      ) +
      theme_minimal()
    
    ggplotly(p)
  })
  
  output$cp_pie <- renderPlotly({
    cp_data <- Chol_cleaned %>%
      count(cp) %>%
      arrange(factor(cp, levels = c("asymptomatic", "atypical angina", "non-anginal", "typical angina")))
    
    plot_ly(cp_data, labels = ~cp, values = ~n, type = "pie",
            textinfo = "label+percent", insidetextorientation = 'radial',
            marker = list(colors = c("#4E1E55", "#73307D", "#9F48AC", "#DD61EF"))) %>%
      layout(title = "Chest Pain Type Distribution")
  })
  

 output$summary_text <- renderText({
  total <- nrow(Chol_cleaned)
  hd_rate <- round(mean(Chol_cleaned$num == 1) * 100, 1)
  avg_age <- round(mean(Chol_cleaned$age, na.rm = TRUE), 1)
  avg_bp <- round(mean(Chol_cleaned$trestbps, na.rm = TRUE), 1)
  most_cp <- Chol_cleaned %>%
    count(cp) %>%
    arrange(desc(n)) %>%
    slice(1) %>%
    pull(cp)
  
  paste0(
    "Out of ", total, " patients, ", hd_rate, "% are diagnosed with heart disease.\n",
    "The average age is ", avg_age, " years and average resting BP is ", avg_bp, " mm Hg.\n",
    "The most common chest pain type is: ", most_cp, "."
  )
})
output$summary_table <- DT::renderDataTable({
  Chol_cleaned %>%
    group_by(num) %>%
    summarise(
      Mean_Age = round(mean(age, na.rm = TRUE), 1),
      Mean_BP = round(mean(trestbps, na.rm = TRUE), 1),
      Mean_Chol = round(mean(chol, na.rm = TRUE), 1),
      Mean_HR = round(mean(thalach, na.rm = TRUE), 1),
      Count = n()
    )
})
}


shinyApp(ui, server)

