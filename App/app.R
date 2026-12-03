

library(shiny)
library(tidyverse)
library(DT)
library(survival)
library(plotly)
library(bslib)
# I only selected the variables from our previous assignment but we can change this to include all the others maybe
# just picking these for now
dig <- read.csv("DIG.csv") %>%
  select(ID, TRTMT, AGE, SEX, BMI, KLEVEL, CREAT, DIABP, SYSBP,
         HYPERTEN, CVD, WHF, DIG, HOSP, HOSPDAYS, DEATH, DEATHDAY)

# this is how I labelled the factor variables in the previous assignment
dig <-dig %>%
  mutate(
    TRTMT    = factor(TRTMT, levels = c(0, 1), labels = c("Placebo", "Digoxin")),
    SEX      = factor(SEX, levels = c(1, 2), labels = c("Male", "Female")),
    HYPERTEN = factor(HYPERTEN, levels = c(0, 1), labels = c("No", "Yes")),
    CVD      = factor(CVD,levels = c(0, 1), labels = c("No", "Yes")),
    WHF      = factor(WHF,levels = c(0, 1), labels = c("No", "Yes")),
    DIG      = factor(DIG,levels = c(0, 1), labels = c("No", "Yes")),
    HOSP     = factor(HOSP,levels = c(0, 1), labels = c("No", "Yes")),
    DEATH    = factor(DEATH,levels = c(0, 1), labels = c("Alive", "Dead")),
    Month = round(DEATHDAY / 30)
  )









# UI
ui <- navbarPage("DIG Data",
                 theme = bs_theme(
                   primary = "#b320d7",
                   base_font = font_google("Poppins"),
                   "navbar-bg" = "#b320d7"
                 ),
                 
                 tabPanel("Data Info Tab",
                          sidebarLayout(
                            sidebarPanel(style = "background-color: #f6ecfa;", 
                                         h3("Welcome to the DIG app by Cormac and Raquel"),
                              p("This app can be used to explore the DIG dataset. The DIG dataset contains the data from the DIG trial which was done to examine the safety and efficacy of Digoxin in treating patients with congestive heart failure in sinus rhythm.
                                The table to the right shows the variables contained in the dataset. The Summary Statistics tab allows the user to look at the summary statistics of a chosen variablle.
                                The Variable Distributions tab allows the user to look at the histogram of a chosen variable's distribution. They can also use a bar plot for the count of factor variables.
                                We chose to use only the variables we used for the previous assignment which used DIG as we felt these were the most relevant and if
                                we used all the variables in the dataset it would involve a lot of searching for variables for the user when using the app.")
                            ),
                            mainPanel(
                              DT :: dataTableOutput("dataDisplay")
                            )
                          )
                 ),
                 
                 #summary statistics tab
                 tabPanel("Summary Statistics",
                          selectInput("summary_var", "Select Variable:", choices = names(dig)),
                          DTOutput("SummaryStatsTable")
                          
                 ),
                 
                 
                 
                 # Application title
                 tabPanel("Variable Distributions",
                          
                          # Sidebar with a slider input for number of bins 
                          sidebarLayout(
                            sidebarPanel(
                              sliderInput("bins",
                                          "Number of bins:",
                                          min = 1,
                                          max = 50,
                                          value = 30),
                              selectInput("HistogramVariable", "Histogram Variable:",
                                          choices = names(dig)[sapply(dig, is.numeric)]),
                              selectInput("BarChartVariable", "Bar Chart Variable:",
                                          choices = names(dig)[sapply(dig, is.factor)])
                              
                            ),
                            
                            # Show a plot of the generated distribution
                            mainPanel(
                              plotlyOutput("distPlot"),
                              plotlyOutput("BarPlot")
                            )
                          )
                 ),
                 
                 
                 
                 
                 tabPanel("Box Plot",
                          
                          sidebarLayout(
                            sidebarPanel(
                              selectInput("Y_VariableBoxPlot", "Y Variable:",
                                          choices = names(dig)[sapply(dig, is.numeric)]),
                              selectInput("X_VariableBoxPlot", "X Variable:",
                                          choices = names(dig)[sapply(dig, is.factor)])
                              
                            ),
                            
                            # Show a plot of the generated distribution
                            mainPanel(
                              plotlyOutput("BoxPlot")
                            )
                          )
                          
                 ),
                 
                 
                 tabPanel("Regression Analysis",
                          
                          sidebarLayout(
                            sidebarPanel(
                              selectInput("Y_Variable", "Y Variable:",
                                          choices = names(dig)[sapply(dig, is.numeric)]),
                              selectInput("X_Variable", "X Variable:",
                                          choices = names(dig)[sapply(dig, is.numeric)]),
                              selectInput("Reg_Group", "Compare by Group:",
                                          choices = c("None", "TRTMT", "HYPERTEN", "SEX"))
                              
                            ),
                            
                            # Show a plot of the generated distribution
                            mainPanel(
                              plotlyOutput("ScatterPlot"),
                              
                              verbatimTextOutput("RegressionOutput")
                            )
                          )
                          
                 ),
                 
                 
                 
                 
                 tabPanel("Survival Analysis",
                          sidebarLayout(
                            sidebarPanel(
                              selectInput("surv_group", "Compare survival by:",
                                          choices = c("TRTMT", "SEX", "HYPERTEN", "CVD", "WHF", "DIG", "HOSP")),
                              sliderInput("surv_month", "Choose a month:", min = 0, max = max(dig$Month), value = 0, step = 1, animate = animationOptions (interval = 500)),
                              radioButtons(inputId = "surv_sex", label = "Sex:", choices = c("All", "Male", "Female")),
                              radioButtons(inputId = "surv_trtmt", label = "Treatment:", choices = c("All", "Placebo", "Digoxin")),
                              radioButtons(inputId = "surv_hyperten", label = "History of Hypertension:", choices = c("All", "No", "Yes")),
                              radioButtons(inputId = "surv_cvd", label = "Hospitalised for CVD:", choices = c("All", "No", "Yes")),
                              radioButtons(inputId = "surv_whf", label = "Hospitalised for Worsening Heart failure:", choices = c("All", "No", "Yes")),
                              radioButtons(inputId = "surv_dig", label = "Previous digoxin use:", choices = c("All", "No", "Yes")),
                              radioButtons(inputId = "surv_hosp", label = " Any hospitalisation:", choices = c("All", "No", "Yes")),
                              sliderInput("surv_age", "Select Age Range:", min = min(dig$AGE), max= max(dig$AGE), value = c(min(dig$AGE), max(dig$AGE)))
                            ),
                            
                            mainPanel(
                              plotOutput("KaplanMeier"),
                              tableOutput("SurvivalAtMonth"),
                              verbatimTextOutput("LogRank")
                            )
                          )
                 )

)

# Server
server <- function(input, output) {
  
  output$distPlot <- renderPlotly({
    req(input$HistogramVariable)
    x    <- dig[[input$HistogramVariable]]
    p <- ggplot(dig, aes(x = .data[[input$HistogramVariable]]))+
      geom_histogram(bins = input$bins, fill = "purple", colour = "black", na.rm = TRUE)+
      labs(title = "Histogram of Chosen Variable")
    ggplotly(p)
 
  })
  
  output$BarPlot <- renderPlotly({
    req(input$BarChartVariable)
    p <- ggplot(dig, aes(x = .data[[input$BarChartVariable]]))+
      geom_bar(fill = "purple",colour = "black", na.rm = TRUE)+
      labs(title = "Bar Plot of chosen variable")
    ggplotly(p)
  })
  
  
  output$BoxPlot <- renderPlotly({
    req(input$X_VariableBoxPlot, input$Y_VariableBoxPlot)
    p <-ggplot(dig, aes(x = .data[[input$X_VariableBoxPlot]], y = .data[[input$Y_VariableBoxPlot]]))+
      geom_boxplot(colour = "purple", na.rm = TRUE)+
      labs(title = "Box Plot of chosen variables")
    ggplotly(p)
  })
  
  
  
  output$dataDisplay <- DT :: renderDataTable({
    datatable(
      dig,
      options = list(
        pageLength = 5,      # Set rows per page
        autoWidth = TRUE,    # Auto-adjust column widths
        searching = TRUE,    # Enable data filtering
        ordering = TRUE    # Enable column sorting,
      ))
    
    
  })
  
  output$SummaryStatsTable <- renderDT({
    selected_var <- input$summary_var
    summary_data <- summary(dig[[selected_var]])
    summary_df <- data.frame(Statistic = names(summary_data), Value = as.numeric(summary_data))
    datatable(summary_df, options = list(pageLength = 5))
  })
  
  output$ScatterPlot <- renderPlotly({
    req(input$X_Variable, input$Y_Variable)
    if (input$Reg_Group == "None") {
      p <- ggplot(dig, aes(x = .data[[input$X_Variable]], y = .data[[input$Y_Variable]])) +
      geom_point(colour = "purple", na.rm = TRUE)+
      geom_smooth(method = "lm", colour = "#f7cd55", na.rm = TRUE)+
      labs(title = "Scatter Plot of chosen variables")
      ggplotly(p)
    } else {
     p <- ggplot(dig, aes(x= .data [[input$X_Variable]], y = .data[[input$Y_Variable]],
                      colour = .data[[input$Reg_Group]])) +
        geom_point(alpha = 0.5, na.rm = TRUE) +
        geom_smooth (method = "lm", na.rm = TRUE) +
        scale_colour_manual(values = c("#b320d7", "#f7cd55")) +
        labs(title = paste("Scatter Plot", input$Reg_Group))
     ggplotly(p)
    }
  })
  output$RegressionOutput = renderPrint ({
    req(input$X_Variable, input$Y_Variable)
    if (input$Reg_Group == "None") {
      formula = as.formula(paste(input$Y_Variable, "~", input$X_Variable))
    } else {
      formula = as.formula(paste(input$Y_Variable, "~", input$X_Variable, "*", input$Reg_Group))
    }
  
    summary(lm(formula, data =dig))
  })
  surv_data = reactive({
    dig %>%
      filter(input$surv_sex == "All" | SEX == input$surv_sex, 
             input$surv_trtmt == "All" | TRTMT == input$surv_trtmt,
             input$surv_hyperten == "All" | HYPERTEN == input$surv_hyperten,
             input$surv_cvd == "All" | CVD == input$surv_cvd,
             input$surv_whf == "All" | WHF == input$surv_whf,
             input$surv_dig == "All" | DIG == input$surv_dig,
             input$surv_hosp == "All" | HOSP == input$surv_hosp,
             AGE >= input$surv_age[1], AGE <= input$surv_age[2])
  }) 
  output$KaplanMeier <- renderPlot({
    formula <- as.formula(paste("Surv(Month, DEATH == 'Dead') ~", input$surv_group))
    fit <- survfit(formula, data = dig)
    fit_user = survfit(Surv(Month, DEATH == "Dead") ~ 1, data = surv_data())
    
    plot(fit, xlab = "Month", ylab = "Probability of Survival",
         main = paste("Kaplan Meier Curve by", input$surv_group),
         col = c("#b320d7", "#f7cd55"), lwd = 2)
    if (nrow(surv_data()) < nrow(dig)) {
      lines(fit_user, col = "#2a9d8f", lwd = 3, conf.int = FALSE)
      legend("bottomleft",
             legend = c(names(fit$strata), "Your selection"),
             col = c("#b320d7", "#f7cd55", "#2a9d8f"), lwd = 2)
    } else {
      legend("bottomleft", 
             legend = names(fit$strata),
             col = c("#b320d7", "#f7cd55"), lwd =2)
    }
    
    abline(v = input$surv_month, lty = 4, col = "red")
  
  })
  
  output$SurvivalAtMonth <- renderTable({
    formula <- as.formula(paste("Surv(Month, DEATH == 'Dead') ~", input$surv_group))
    fit <- survfit(formula, data = dig)
    fit_user = survfit(Surv(Month, DEATH == "Dead") ~ 1, data = surv_data())
    
    s <- summary(fit, times = input$surv_month, extend = TRUE)
    s_user = summary(fit_user, times = input$surv_month, extend = TRUE)
    
    results = data.frame(
      Group = as.character(s$strata),
      At_risk = s$n.risk,
      Survival_percent = round(s$surv * 100, 1))
  
    if (nrow(surv_data()) < nrow(dig)) {
      results = rbind(results, data.frame(
        Group = "Your selection",
        At_risk = s_user$n.risk,
        Survival_percent = round(s_user$surv * 100, 1)
      ))
    }
  results
  })
  output$LogRank = renderPrint({
    formula = as.formula(paste("Surv(Month, DEATH == 'Dead') ~", input$surv_group))
    survdiff(formula, data = dig)

  })
  
  output$LinearModel <- renderPlot({
    ggplot(dig, aes(x = SYSBP, y = DIABP)) +
      geom_point(alpha=0.5, colour = "#b320d7") +
      geom_smooth(method = "lm", colour = "#f7cd55") +
      labs(title = "Systolic vs Diastolic Blood Pressure",
           x = "Systolic BP", y = "Diastolic BP")
  })
  
}



# testing






# Run the application 
shinyApp(ui = ui, server = server)