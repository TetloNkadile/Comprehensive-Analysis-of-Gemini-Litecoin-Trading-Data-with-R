
                          #QUESTION 1 [DATA EXPLORATION AND CLEANINNG ]

#data imported using the built in import function

#Before doing anything packages need to be installed
#packages that create visuals
install.packages("ggplot2") # creates visuals
install.packages("plotly") # makes plots and  visuals created by ggplot interactive
install.packages("leaflet") # creates maps for geological visualization 
install.packages("dplyr") # allows for filtering,selection and summarizing of data
install.packages("readr") # used to read flat(csv,tsv) and delimited files
install.packages("readxl") #reads excel files
install.packages("rvest") # allows the ability to extract data from websites
install.packages("shiny") #allows for creation and building of interactive web applications
install.packages("zoo")
install.packages("lubricate")  # For date and time manipulation
install.packages("forecast") # Time series forecasting methods 

  
  # A. EXPLORATION
  #assigning the data set a new name
  gemini_data_1 <- gemini_LTCUSD_2020_1min
  library(tidyverse)
  str(gemini_data_1) # displaying the structure of the data set
    # 658,011 observations 
    # 8 variables
  summary(gemini_data_1) # summary of the data set variables (mean,mode,median, missing values)
  head(gemini_data_1) # displaying the firs 6 rows og observations
  dim(gemini_data_1)
  
  # B. Treating anomolies
  library(tidyverse)
  
  # missing values
  # 1.  Check for missing values across all columns
  colSums(is.na(gemini_data_1))
  #there are no missing values
  
  # 2.  checking for duplicate rows 
  # Check for and remove duplicates
  duplicates_before <- sum(duplicated(gemini_data_1))
  cat("Number of duplicate rows before cleaning: ", duplicates_before, "\n")
  gemini_data_1 <- gemini_data_1[!duplicated(gemini_data_1), ]
  # there are no duplicates
  
  # C. Ouliers
   
  # 1. Identifying Outliers
  # Load necessary library
  library(ggplot2)
  
  # Create box plots for selected numeric variables (Close, Open, Volume) to identify outliers
  par(mfrow = c(1, 3), mar = c(4, 4, 2, 1)) # Adjust layout for a single row of 3 plots
  
  # Plotting selected numeric variables with boxplot to check for outliers
  boxplot(gemini_data_1$Close, main = "Boxplot of Close", 
          ylab = "Close", col = "lightblue", border = "black")
  
  boxplot(gemini_data_1$Open, main = "Boxplot of Open", 
          ylab = "Open", col = "lightgreen", border = "black")
  
  # 2. Dealing with outliers
  # because this is cryptocurrency data outliers show a spike or a decline in market value at the time so i did not remove them
  
  
  
                              # QUESTION 2 [ADVANCED R PROGRAMMING]
  
  # Load necessary libraries
  library(dplyr)
  library(tidyr)
  
  # Load necessary libraries
  library(dplyr)
  
  # 1. Custom Function to Calculate Moving Average
  calc_moving_avg <- function(data, column, n = 5) {
    data %>%
      mutate(!!paste0(column, "_Moving_AVG_", n) := stats::filter(.[[column]], rep(1/n, n), sides = 1, circular = FALSE))
  }
  
  # Example: Apply 5-period moving average on "Close" column
  gemini_data_2_sma <- calc_moving_avg(gemini_data_1, "Close", 5)
  
  # View the data to ensure the moving average has been added
  head(gemini_data_2_sma)
  
  # 2. Custom Function to Calculate Return on Investment (ROI)
  calc_roi_all_rows <- function(data) {
    data %>%
      mutate(ROI = (Close - Open) / Open * 100)  # Calculating ROI for all rows
  }
  
  # Calculate ROI for all rows
  gemini_data_2_roi <- calc_roi_all_rows(gemini_data_1)  # Calculate ROI for all rows
  
  # View the updated dataset with ROI
  head(gemini_data_2_roi)
  
  # 3. Function to calculate the mode
  calculate_mode <- function(x) {
    uniq_x <- unique(x)
    uniq_x[which.max(tabulate(match(x, uniq_x)))]
  }
  
  # 4. Custom Function to Summarize Key Statistics for a Given Column (with Mode)
  summarize_stats <- function(data, column) {
    data %>%
      summarise(
        mean = mean(.data[[column]], na.rm = TRUE),
        median = median(.data[[column]], na.rm = TRUE),
        mode = calculate_mode(.data[[column]]),    # Add mode using the custom function
        sd = sd(.data[[column]], na.rm = TRUE),
        min = min(.data[[column]], na.rm = TRUE),
        max = max(.data[[column]], na.rm = TRUE)
      )
  }
  
  # Example Usage: Summary statistics for 'Close' column
  close_stats <- summarize_stats(gemini_data_1, "Close")  # Create a summary statistics table
  print(close_stats)
  
  # 5. Custom Function to Calculate Exponential Moving Average (EMA)
  calc_ema <- function(data, column, n = 10) {
    alpha <- 2 / (n + 1)
    
    # Initialize EMA with the first value of the column
    ema <- rep(NA, nrow(data))
    ema[1] <- data[[column]][1]
    
    # Calculate EMA for each row
    for (i in 2:nrow(data)) {
      ema[i] <- alpha * data[[column]][i] + (1 - alpha) * ema[i - 1]
    }
    
    # Add EMA column to the dataset
    data <- mutate(data, !!paste0(column, "_EMA_", n) := ema)
    
    return(data)
  }
  
  # Example: Apply 10-period Exponential Moving Average (EMA) on "Close" column
  gemini_data_2_ema <- calc_ema(gemini_data_1, "Close", 10)
  
  # Final Output
  # Combine all tables into a single final table (if needed)
  # This step assumes you want to keep the original dataset and just add new calculated columns
  gemini_data_2 <- gemini_data_1 %>%
    left_join(gemini_data_2_sma, by = "Date") %>%  # Adjust join key as needed
    left_join(gemini_data_2_roi, by = "Date") %>%
    left_join(gemini_data_2_ema, by = "Date")
  
  # View the final combined dataset
  head(gemini_data_2)
  
  # B. DATA WRANGLING
  
  # 1. Filtering Data
  # Filter rows where Close price is greater than Open price
  profitable_days <- gemini_data_2_roi %>%
    filter(Close > Open)
  
  print("Profitable Days:")
  print(profitable_days)
  
  # Filter rows where Close price is less than Open price (Loss Days)
  loss_days <- gemini_data_2_roi %>%
    filter(Close < Open)
  
  print("Loss Days:")
  print(loss_days)
  
  # 2. Pivoting
  
  # Calculate ROI and add it to gemini_data_1
  gemini_data_1 <- calc_roi_all_rows(gemini_data_1)
  
  # Now pivot the dataset to a longer format for better analysis
  gemini_data_3 <- gemini_data_1 %>%
    pivot_longer(cols = c(Open, Close, Volume, ROI),  # Now ROI should exist
                 names_to = "Metric", 
                 values_to = "Value")
  
  # View the reshaped data
  head(gemini_data_3)
  
  # 3. Group By and Summarize
  # Calculate average Open, Close, and Volume by day
  daily_summary <- gemini_data_1 %>%
    group_by(Date) %>%
    summarise(
      Average_Open = mean(Open, na.rm = TRUE),
      Average_Close = mean(Close, na.rm = TRUE),
      Total_Volume = sum(Volume, na.rm = TRUE)
    )
  
  print("Daily Summary:")
  print(daily_summary)
  
  
  # C. FUNCTIONAL PROGRAMMING
  
  # 1. Higher-Order Functions
  
  # A function that accepts another function as an argument
  calculate_metric <- function(data, metric_function) {
    data %>%
      summarise(Metric = metric_function(Close, Open))
  }
  
  # Example of a metric function for percentage change
  percentage_change <- function(close, open) {
    (mean(close, na.rm = TRUE) - mean(open, na.rm = TRUE)) / mean(open, na.rm = TRUE) * 100
  }
  
  # Using the higher-order function
  metric_result <- calculate_metric(gemini_data_1, percentage_change)
  print("Percentage Change Metric:")
  print(metric_result)
  
  
  # 2. Chaining Functions
  # Chaining multiple operations together
  final_result <- gemini_data_1 %>%
    mutate(Return = (Close - Open) / Open * 100) %>%
    filter(Return > 0) %>%
    select(Date, Open, Close, Return)
  
  print("Final Dataset with Positive Returns:")
  print(final_result)
  
  
  
                                  # QUESTION 3  [VISUALIZATION]
  
  # Preparing for data visualization by creating a data frame that allows for the visualization
  
  # Load necessary libraries
  library(dplyr)
  
  # Step 1: Ensure 'Date' is in Date format if not already
  gemini_data_4 <- gemini_data_1 %>%
    mutate(Date = as.Date(Date, format = "%m/%d/%Y"))  # Adjust format if necessary
  
  
  # Step 2: Group by Date and calculate the average closing price for each day
  daily_average <- gemini_data_4 %>%
    group_by(Date) %>%
    summarise(Daily_Average_Close = mean(Close, na.rm = TRUE))  # Calculate daily average closing price
  
  
  # Step 3: Display the daily averages
  print(daily_average)
  
  

  # A. LINE PLOT
  
  # Load necessary libraries
  library(dplyr)
  library(ggplot2)
  library(lubridate)  # To handle date-time objects
  
  
  # Creating a continuous line plot for the daily average close prices using DateTime
  line_plot <- ggplot(daily_average, aes(x = Date, y = Daily_Average_Close, group = 1)) + 
    geom_line(linewidth = 1, color = "grey") +  # Line for daily average close prices
    geom_point(color = "red", size = 2) +       # Add points to show individual daily averages
    labs(title = "Litecoin Daily Average Closing Prices", 
         x = "Date", 
         y = "Average Close Price (USD)") +
    theme_minimal() +
    theme(legend.position = "none", 
          axis.text.x = element_text(angle = 90, hjust = 1, vjust = 1)) +  # Rotate x-axis labels
    scale_x_date(date_breaks = "2 months", date_labels = "%b %Y")  # Adjust x-axis to show labels every 2 months
  
  # Display the plot
  print(line_plot)
  
  
  
  # B) BAR CHART
  # Creating the bar chart to compare daily average closing prices with 2-month labeling on x-axis
  ggplot(daily_average, aes(x = Date, y = Daily_Average_Close)) +
    geom_bar(stat = "identity", fill = "blue") +
    labs(title = "Average Daily Closing Prices of Litecoin", 
         x = "Date", 
         y = "Average Close Price (USD)") +
    theme_minimal() +
    theme(axis.text.x = element_text(angle = 90, hjust = 1)) +  # Rotate x-axis labels for better visibility
    scale_x_date(date_breaks = "2 months", date_labels = "%b %Y")  # Adjust the x-axis to show labels every 2 months
  
  
  
  # C) HISTOGRAM
  
  #To make it more accurate i used the whole dataset
  # Creating a histogram of the closing prices to see their distribution
  ggplot(gemini_data_4, aes(x = Close)) +
    geom_histogram(binwidth = 5, fill = "lightblue", color = "orange") +
    labs(title = "Distribution of Closing Prices", x = "Closing Price (USD)", y = "Frequency") +
    theme_minimal()



  # Load necessary library
  library(ggplot2)
  
  # D) SCATTER PLOT
  scatter_plot <- ggplot(gemini_data_5, aes(x = Open, y = Close)) +
    geom_point(alpha = 0.5, color = "darkred") +
    geom_smooth(method = "lm", se = FALSE, color = "blue", linetype = "solid") +  # Add regression line
    labs(title = "Scatter Plot of Opening vs Closing Prices", 
         x = "Opening Price (USD)", 
         y = "Closing Price (USD)") +
    theme_minimal()  # Use a minimal theme for better aesthetics
  
  # Display the scatter plot
  print(scatter_plot)
  
# E) TIME SERIES PLOT
# Creating a time series plot to visualize low prices over time
ggplot(gemini_data_4, aes(x = Date)) +
  geom_line(aes(y = Low, color = "Low"), size = 1) +
  labs(title = "High and Low Prices of Litecoin Over Time", x = "Date", y = "Price (USD)") +
  scale_color_manual(values = c("Low" = "blue")) +
  scale_x_date(date_breaks = "2 months", date_labels = "%b %Y") +  # Set x-axis to 2-month intervals
  theme_minimal()


# QUESTION 4 [INTERACTIVE VISUALISATIONS]

# Load necessary libraries
library(dplyr)
library(ggplot2)
library(plotly)
library(lubridate)  # To handle date-time objects

# A) Interactive Line Plot for Daily Average Close Prices
line_plot <- ggplot(daily_average, aes(x = Date, y = Daily_Average_Close, group = 1)) + 
  geom_line(linewidth = 1, color = "grey") +  # Line for daily average close prices
  geom_point(color = "red", size = 2) +       # Add points to show individual daily averages
  labs(title = "Litecoin Daily Average Closing Prices", 
       x = "Date", 
       y = "Average Close Price (USD)") +
  theme_minimal() +
  theme(legend.position = "none", 
        axis.text.x = element_text(angle = 90, hjust = 1, vjust = 1)) +  # Rotate x-axis labels
  scale_x_date(date_breaks = "2 months", date_labels = "%b %Y")  # Adjust x-axis to show labels every 2 months

# Convert to interactive plotly plot
interactive_line_plot <- ggplotly(line_plot) %>%
  layout(title = "Interactive Litecoin Daily Average Closing Prices",
         xaxis = list(title = "Date", rangeslider = list(type = "date")),
         yaxis = list(title = "Average Close Price (USD)"))

# Display the interactive line plot
print(interactive_line_plot)



library(ggplot2)
library(plotly)

# B) BAR CHART
# Creating the bar chart to compare daily average closing prices with 2-month labeling on x-axis
bar_chart <- ggplot(daily_average, aes(x = Date, y = Daily_Average_Close, text = paste("Date:", Date, "<br>Average Close Price (USD):", Daily_Average_Close))) +
  geom_bar(stat = "identity", fill = "blue") +
  labs(title = "Average Daily Closing Prices of Litecoin", 
       x = "Date", 
       y = "Average Close Price (USD)") +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 90, hjust = 1)) +  # Rotate x-axis labels for better visibility
  scale_x_date(date_breaks = "2 months", date_labels = "%b %Y")  # Adjust the x-axis to show labels every 2 months

# Convert to interactive plotly bar chart
interactive_bar_chart <- ggplotly(bar_chart, tooltip = "text") %>%
  layout(
    title = list(text = "Interactive Average Daily Closing Prices of Litecoin"),
    xaxis = list(title = "Date", rangeslider = list(visible = TRUE)),
    yaxis = list(title = "Average Close Price (USD)")
  )

# Display the interactive bar chart
print(interactive_bar_chart)


# C) Interactive Histogram of Closing Prices with Range Slider
histogram_plot <- ggplot(gemini_data_4, aes(x = Close)) +
  geom_histogram(binwidth = 5, fill = "lightblue", color = "orange") +
  labs(title = "Distribution of Closing Prices", x = "Closing Price (USD)", y = "Frequency") +
  theme_minimal()

# Convert to interactive plotly plot with range slider on the x-axis
interactive_histogram <- ggplotly(histogram_plot) %>%
  layout(title = "Interactive Distribution of Closing Prices",
         xaxis = list(
           title = "Closing Price (USD)",
           rangeslider = list(type = "x")  # Add range slider on the x-axis
         ),
         yaxis = list(title = "Frequency"))

# Display the interactive histogram
print(interactive_histogram)

# D) Interactive Scatter Plot of Opening vs Closing Prices
scatter_plot <- ggplot(gemini_data_5, aes(x = Open, y = Close)) +
  geom_point(aes(text = paste("Opening Price:", Open, "<br>Closing Price:", Close)), 
             alpha = 0.5, color = "darkred") +
  geom_smooth(method = "lm", se = FALSE, color = "blue", linetype = "solid") +  # Add regression line
  labs(title = "Scatter Plot of Opening vs Closing Prices", 
       x = "Opening Price (USD)", 
       y = "Closing Price (USD)") +
  theme_minimal()

# Convert to interactive plotly plot
interactive_scatter_plot <- ggplotly(scatter_plot, tooltip = "text") %>%
  layout(title = "Interactive Scatter Plot of Opening vs Closing Prices",
         xaxis = list(title = "Opening Price (USD)"),
         yaxis = list(title = "Closing Price (USD)"))

# Display the interactive scatter plot
print(interactive_scatter_plot)

#QUESTION 5 [DASHBOARD]
# Load required libraries
library(shiny)
library(ggplot2)
library(plotly)
library(dplyr)  # Load dplyr for data manipulation

# Sample Data Preparation
# Replace 'daily_average' and 'gemini_data_4' with your actual data frames
# daily_average <- data.frame(Date = ..., Daily_Average_Close = ...)
# gemini_data_4 <- data.frame(Date = ..., Open = ..., Close = ...)

# Assuming gemini_data_1 is your main dataset
# Create a daily summary for average Open, Close, and Volume
daily_summary <- gemini_data_1 %>%
  summarise(
    Average_Open = mean(Open, na.rm = TRUE),
    Average_Close = mean(Close, na.rm = TRUE),
    Total_Volume = sum(Volume, na.rm = TRUE)
  )

# Define Shiny App
shinyApp(
  ui = fluidPage(
    titlePanel("LITECOIN ANALYSIS DASHBOARD"),
    
    sidebarLayout(
      sidebarPanel(
        h4("Data Overview"),
        p("Explore interactive insights into daily average close prices, monthly trends, price distributions, price correlations, and daily summaries.")
      ),
      
      mainPanel(
        tabsetPanel(
          # Tab A: Interactive Line Plot for Daily Average Close Prices
          tabPanel("Daily Trend",
                   h3("Daily Average Close Prices"),
                   plotlyOutput("interactive_line_plot")
          ),
          
          # Tab B: Interactive Bar Chart for Daily Average Closing Prices
          tabPanel("Monthly Comparison",
                   h3("Monthly Average Close Prices"),
                   plotlyOutput("interactive_bar_chart")
          ),
          
          # Tab C: Interactive Histogram of Closing Prices
          tabPanel("Price Distribution",
                   h3("Distribution of Closing Prices"),
                   plotlyOutput("interactive_histogram")
          ),
          
          # Tab D: Interactive Scatter Plot of Opening vs Closing Prices
          tabPanel("Price Correlation",
                   h3("Opening vs Closing Prices"),
                   plotlyOutput("interactive_scatter_plot")
          ),
          
          # New Tab E: Daily Summary Table
          tabPanel("Daily Summary",
                   h3("Daily Summary of Prices and Volume"),
                   tableOutput("daily_summary_table")
          )
        )
      )
    )
  ),
  
  server = function(input, output) {
    
    # A) Interactive Line Plot for Daily Average Close Prices
    output$interactive_line_plot <- renderPlotly({
      line_plot <- ggplot(daily_average, aes(x = Date, y = Daily_Average_Close, group = 1)) + 
        geom_line(linewidth = 1, color = "grey") +  # Line for daily average close prices
        geom_point(color = "red", size = 2) +       # Points to show daily averages
        labs(title = "Litecoin Daily Average Closing Prices", x = "Date", y = "Average Close Price (USD)") +
        theme_minimal() +
        theme(axis.text.x = element_text(angle = 90, hjust = 1)) +
        scale_x_date(date_breaks = "2 months", date_labels = "%b %Y")
      
      ggplotly(line_plot) %>%
        layout(
          title = "Interactive Litecoin Daily Average Closing Prices",
          xaxis = list(title = "Date", rangeslider = list(type = "date")),
          yaxis = list(title = "Average Close Price (USD)")
        )
    })
    
    # B) Interactive Bar Chart for Daily Average Closing Prices
    output$interactive_bar_chart <- renderPlotly({
      bar_chart <- ggplot(daily_average, aes(x = Date, y = Daily_Average_Close, 
                                             text = paste("Date:", Date, "<br>Average Close Price (USD):", Daily_Average_Close))) +
        geom_bar(stat = "identity", fill = "blue") +
        labs(title = "Average Daily Closing Prices of Litecoin", x = "Date", y = "Average Close Price (USD)") +
        theme_minimal() +
        theme(axis.text.x = element_text(angle = 90, hjust = 1)) +
        scale_x_date(date_breaks = "2 months", date_labels = "%b %Y")
      
      ggplotly(bar_chart, tooltip = "text") %>%
        layout(
          title = list(text = "Interactive Average Daily Closing Prices of Litecoin"),
          xaxis = list(title = "Date", rangeslider = list(visible = TRUE)),
          yaxis = list(title = "Average Close Price (USD)")
        )
    })
    
    # C) Interactive Histogram of Closing Prices
    output$interactive_histogram <- renderPlotly({
      histogram_plot <- ggplot(gemini_data_4, aes(x = Close)) +
        geom_histogram(binwidth = 5, fill = "lightblue", color = "orange") +
        labs(title = "Distribution of Closing Prices", x = "Closing Price (USD)", y = "Frequency") +
        theme_minimal()
      
      ggplotly(histogram_plot) %>%
        layout(
          title = "Interactive Distribution of Closing Prices",
          xaxis = list(title = "Closing Price (USD)", rangeslider = list(type = "x")),
          yaxis = list(title = "Frequency")
        )
    })
    
    # D) Interactive Scatter Plot of Opening vs Closing Prices
    output$interactive_scatter_plot <- renderPlotly({
      scatter_plot <- ggplot(gemini_data_5, aes(x = Open, y = Close, 
                                                text = paste("Opening Price:", Open, "<br>Closing Price:", Close))) +
        geom_point(alpha = 0.5, color = "darkred") +
        labs(title = "Scatter Plot of Opening vs Closing Prices", x = "Opening Price (USD)", y = "Closing Price (USD)") +
        theme_minimal()
      
      ggplotly(scatter_plot, tooltip = "text") %>%
        layout(
          title = "Interactive Scatter Plot of Opening vs Closing Prices",
          xaxis = list(title = "Opening Price (USD)"),
          yaxis = list(title = "Closing Price (USD)")
        )
    })
    
    # E) Daily Summary Table
    output$daily_summary_table <- renderTable({
      daily_summary
    })
  }
)

# Load required libraries
library(shiny)
library(ggplot2)
library(plotly)
library(dplyr)

# Sample Data Preparation
# Replace 'datar' with your actual data frame
# datar <- read.csv("path/to/your/dataset.csv")

# Create a daily summary including avg_open, avg_close, avg_high, avg_low, total_volume, and avg_normalized_volume
# Create a daily summary with the specified fields, ensuring Date is displayed as is
daily_summary <- gemini_data_5 %>%
  summarize(
    avg_open = mean(Open, na.rm = TRUE),     # Calculate average daily open price
    avg_close = mean(Close, na.rm = TRUE),   # Calculate average daily close price
    avg_high = mean(High, na.rm = TRUE),     # Calculate average daily high price
    avg_low = mean(Low, na.rm = TRUE),       # Calculate average daily low price
    total_volume = sum(Volume, na.rm = TRUE),   # Calculate total volume for the day
  ) 

# Define Shiny App
shinyApp(
  ui = fluidPage(
    titlePanel("LITECOIN ANALYSIS DASHBOARD"),
    
    sidebarLayout(
      sidebarPanel(
        h4("Data Overview"),
        p("Explore interactive insights into daily average close prices, monthly trends, price distributions, price correlations, and daily summaries.")
      ),
      
      mainPanel(
        tabsetPanel(
          # Tab A: Interactive Line Plot for Daily Average Close Prices
          tabPanel("Daily Trend",
                   h3("Daily Average Close Prices"),
                   plotlyOutput("interactive_line_plot")
          ),
          
          # Tab B: Interactive Bar Chart for Daily Average Closing Prices
          tabPanel("Monthly Comparison",
                   h3("Monthly Average Close Prices"),
                   plotlyOutput("interactive_bar_chart")
          ),
          
          # Tab C: Interactive Histogram of Closing Prices
          tabPanel("Price Distribution",
                   h3("Distribution of Closing Prices"),
                   plotlyOutput("interactive_histogram")
          ),
          
          # Tab D: Interactive Scatter Plot of Opening vs Closing Prices
          tabPanel("Price Correlation",
                   h3("Opening vs Closing Prices"),
                   plotlyOutput("interactive_scatter_plot")
          ),
          
          # New Tab E: Daily Summary Table
          tabPanel("Daily Summary",
                   h3("Daily Summary of Prices and Volume"),
                   tableOutput("daily_summary_table")
          )
        )
      )
    )
  ),
  
  server = function(input, output) {
    
    # A) Interactive Line Plot for Daily Average Close Prices
    output$interactive_line_plot <- renderPlotly({
      line_plot <- ggplot(gemini_data_5, aes(x = Date, y = Close, group = 1)) + 
        geom_line(linewidth = 1, color = "grey") +
        geom_point(color = "red", size = 2) +
        labs(title = "Litecoin Daily Average Closing Prices", x = "Date", y = "Average Close Price (USD)") +
        theme_minimal() +
        theme(axis.text.x = element_text(angle = 90, hjust = 1)) +
        scale_x_date(date_breaks = "2 months", date_labels = "%b %Y")
      
      ggplotly(line_plot) %>%
        layout(
          title = "Interactive Litecoin Daily Average Closing Prices",
          xaxis = list(title = "Date", rangeslider = list(type = "date")),
          yaxis = list(title = "Average Close Price (USD)")
        )
    })
    
    # B) Interactive Bar Chart for Daily Average Closing Prices
    output$interactive_bar_chart <- renderPlotly({
      bar_chart <- ggplot(gemini_data_5, aes(x = Date, y = Close, 
                                             text = paste("Date:", Date, "<br>Average Close Price (USD):", Close))) +
        geom_bar(stat = "identity", fill = "blue") +
        labs(title = "Average Daily Closing Prices of Litecoin", x = "Date", y = "Average Close Price (USD)") +
        theme_minimal() +
        theme(axis.text.x = element_text(angle = 90, hjust = 1)) +
        scale_x_date(date_breaks = "2 months", date_labels = "%b %Y")
      
      ggplotly(bar_chart, tooltip = "text") %>%
        layout(
          title = list(text = "Interactive Average Daily Closing Prices of Litecoin"),
          xaxis = list(title = "Date", rangeslider = list(visible = TRUE)),
          yaxis = list(title = "Average Close Price (USD)")
        )
    })
    
    # C) Interactive Histogram of Closing Prices
    output$interactive_histogram <- renderPlotly({
      histogram_plot <- ggplot(gemini_data_4, aes(x = Close)) +
        geom_histogram(binwidth = 5, fill = "lightblue", color = "orange") +
        labs(title = "Distribution of Closing Prices", x = "Closing Price (USD)", y = "Frequency") +
        theme_minimal()
      
      ggplotly(histogram_plot) %>%
        layout(
          title = "Interactive Distribution of Closing Prices",
          xaxis = list(title = "Closing Price (USD)", rangeslider = list(type = "x")),
          yaxis = list(title = "Frequency")
        )
    })
    
   # D) Interactive Scatter Plot of Opening vs Closing Prices
output$interactive_scatter_plot <- renderPlotly({
  scatter_plot <- ggplot(gemini_data_5, aes(x = Open, y = Close, 
                                        text = paste("Opening Price:", Open, "<br>Closing Price:", Close))) +
    geom_point(aes(text = paste("Opening Price:", Open, "<br>Closing Price:", Close)), 
               alpha = 0.5, color = "darkred") +
    geom_smooth(method = "lm", se = FALSE, color = "blue", linetype = "solid") +  # Add regression line
    labs(title = "Scatter Plot of Opening vs Closing Prices", 
         x = "Opening Price (USD)", 
         y = "Closing Price (USD)") +
    theme_minimal()
  
  ggplotly(scatter_plot, tooltip = "text") %>%
    layout(
      title = "Interactive Scatter Plot of Opening vs Closing Prices",
      xaxis = list(title = "Opening Price (USD)"),
      yaxis = list(title = "Closing Price (USD)")
    )
})
    # E) Daily Summary Table
    output$daily_summary_table <- renderTable({
      daily_summary
    })
  }
)

# Load necessary libraries
library(tidyverse)
library(lubridate)
library(forecast)
library(ggplot2)
library(tseries)
library(prophet)  # Ensure prophet is loaded
library(plotly)   # Load plotly for interactivity

# Assuming you have a dataset named 'daily_average' with columns 'Date' and 'Daily_Average_Close'
# Ensure 'Date' is in Date format
daily_average$Date <- as.Date(daily_average$Date)

# Step 1: Define a function to calculate Exponential Moving Average (EMA)
calc_ema <- function(data, column, n = 10) {
  alpha <- 2 / (n + 1)
  ema <- rep(NA, nrow(data))
  ema[1] <- data[[column]][1]
  
  for (i in 2:nrow(data)) {
    ema[i] <- alpha * data[[column]][i] + (1 - alpha) * ema[i - 1]}
}
  
  # Add the EMA column to the dataset
  data <- mutate(data, !!paste0(column, "_EMA_", n) := ema)
  return(data)

# QUESTION 6 [TIME SERIES]  
  
  # Load necessary libraries
  library(forecast)
  library(ggplot2)
  
  
  # Load necessary libraries
  library(dplyr)
  
  # Step 1: Ensure 'Date' is in Date format if not already
  gemini_data_4 <- gemini_data_1 %>%
    mutate(Date = as.Date(Date, format = "%m/%d/%Y"))  # Adjust format if necessary
  
  # Step 2: Group by Date and calculate the average for each specified column
  daily_average <- gemini_data_4 %>%
    group_by(Date) %>%
    summarise(
      Daily_Average_Close = mean(Close, na.rm = TRUE),    # Calculate daily average closing price
      Daily_Average_Volume = mean(Volume, na.rm = TRUE),  # Calculate daily average volume
      Daily_Average_High = mean(High, na.rm = TRUE),      # Calculate daily average high
      Daily_Average_ROI = mean(ROI, na.rm = TRUE),        # Calculate daily average ROI
      Daily_Average_Open = mean(Open, na.rm = TRUE),
      Daily_Average_Low = mean(Low, na.rm = TRUE )# Calculate daily average open
    )
  
  # Step 3: Display the daily averages
  print(daily_average)
  
# PREDICTIVE MODELING
  
  # Load necessary libraries
  library(tidyverse)
  library(lubridate)
  library(forecast)
  library(ggplot2)
  library(tseries)
  library(prophet)  # Ensure prophet is loaded
  library(plotly)   # Load plotly for interactivity
  
  
  # Assuming 'daily_average_2' is your dataset
  # Ensure 'daily_average_2' contains 'Daily_Average_Close_EMA_10', 'Volume', 'High', and 'Low'
  
  # 1. Extract the necessary columns
  closing_price <- daily_average_1$Daily_Average_Close_EMA_10
  volume <- daily_average_1$Daily_Average_Volume
  high <- daily_average_1$Daily_Average_High
  low <- daily_average_1$Daily_Average_Low
  
  # 2. Create a time series object using the average closing prices
  # Assuming daily data, set the frequency accordingly (e.g., daily frequency = 365)
  avg_ts <- ts(closing_price, start = c(2020, 1), frequency = 365)
  
  # 3. Fit an ARIMA model to the time series using volume, high, and low as regressors
  arima_model <- auto.arima(avg_ts, xreg = cbind(volume, high, low))
  
  # 4. Forecast with the ARIMA model
  forecast_length <- 285  # Specify the length of the forecast period (e.g., 30 days)
  future_volume <- tail(volume, forecast_length) # You need future values for volume
  future_high <- tail(high, forecast_length)     # You need future values for high
  future_low <- tail(low, forecast_length)       # You need future values for low
  
  # Prepare the regressors for the forecast
  future_regressors <- cbind(future_volume, future_high, future_low)
  
  # Forecast using the fitted model and future regressors
  avg_forecast <- forecast(arima_model, xreg = future_regressors, h = forecast_length)
       
  
  
                  # PLOTTING THE FORECAST
  
  # Load necessary libraries
  library(ggplot2)
  library(forecast)
  library(dplyr)
  library(scales)  # For date breaks
  
  # Assuming avg_forecast is already created and contains the forecasted values
  # and avg_ts is the original time series data
  
  # Create a date sequence for the original time series data
  start_date <- as.Date("2020-01-01")  # Adjust this according to your start date
  original_dates <- seq.Date(from = start_date, by = "day", length.out = length(avg_ts))
  
  # Create a data frame for the original time series data
  original_data_df <- data.frame(
    Date = original_dates,  # Create a Date column
    Closing_Price = as.numeric(avg_ts)  # Original closing prices
  )
  
  # Load necessary libraries
  library(plotly)
  
  # Create a line plot using ggplot2
  forecast_plot <- ggplot() +
    geom_line(data = original_data_df, aes(x = Date, y = Closing_Price, text = "Original Data"), color = "black", linewidth = 1) +  # Historical data
    geom_line(data = forecast_df, aes(x = Date, y = Point.Forecast, text = "Forecast"), color = "blue", linewidth = 1) +  # Forecasted values
    ggtitle("ARIMA Forecast of Average Litecoin Closing Price") +
    ylab("Closing Price (USD)") +
    xlab("Date") +
    theme_minimal() +
    theme(
      plot.title = element_text(hjust = 0.5),
      axis.text.x = element_text(angle = 90, hjust = 1)  # Rotate x-axis labels 90 degrees
    ) +
    scale_x_date(date_labels = "%Y-%m", breaks = scales::date_breaks("2 months"))  # Set x-axis labels with 2-month intervals
  
  # Convert the ggplot to an interactive plotly plot
  interactive_plot <- ggplotly(forecast_plot) %>%
    layout(
      xaxis = list(
        rangeslider = list(visible = TRUE)  # Add range slider
      ),
      legend = list(title = list(text = "<b>Legend</b>"))  # Legend title
    )
  
  # Add annotations for the lines
  interactive_plot <- interactive_plot %>%
    add_trace(data = original_data_df, x = ~Date, y = ~Closing_Price, mode = 'lines', name = 'Original Data', line = list(color = 'black')) %>%
    add_trace(data = forecast_df, x = ~Date, y = ~Point.Forecast, mode = 'lines', name = 'Forecast', line = list(color = 'blue'))
  
  # Print the interactive plot
  interactive_plot
  
  
# EVALUATION  
  # Load necessary libraries
  library(forecast)
  library(dplyr)
  
  # Step 1: Ensure 'Close' is present in your original data
  # Assuming your actual closing prices are in 'gemini_data_4'
  # We should filter based on the forecast dates
  
  # Create a sequence of forecast dates
  forecast_dates <- seq.Date(from = max(original_dates) + 1, by = "day", length.out = forecast_length)
  
  # Step 2: Extract actual closing prices for the forecasted dates
  actual_values <- gemini_data_4 %>%
    filter(Date %in% forecast_dates) %>%
    select(Date, Close)
  
  # Step 3: Prepare the forecasted values for comparison
  forecast_df <- forecast_df %>%
    rename(Forecasted = Point.Forecast)
  
  # Check lengths
  cat("Length of forecasted values:", nrow(forecast_df), "\n")
  cat("Length of actual values:", nrow(actual_values), "\n")
  
  # Step 4: Merge the actual and forecasted values
  forecast_accuracy_df <- forecast_df %>%
    left_join(actual_values, by = "Date")
  
  # Check the resulting data frame
  print(forecast_accuracy_df)
  
  # Step 5: Ensure that both forecasted and actual values are available
  if (nrow(forecast_accuracy_df) > 0) {
    # Step 6: Calculate accuracy metrics
    accuracy_metrics <- accuracy(forecast_accuracy_df$Forecasted, forecast_accuracy_df$Close)
    
    # Print the accuracy metrics
    print(accuracy_metrics)
    
    # Calculate additional metrics manually (optional)
    mae <- mean(abs(forecast_accuracy_df$Forecasted - forecast_accuracy_df$Close), na.rm = TRUE)  # Mean Absolute Error
    mse <- mean((forecast_accuracy_df$Forecasted - forecast_accuracy_df$Close)^2, na.rm = TRUE)  # Mean Squared Error
    rmse <- sqrt(mse)  # Root Mean Squared Error
    
    # Print the calculated metrics
    cat("Mean Absolute Error (MAE):", mae, "\n")
    cat("Mean Squared Error (MSE):", mse, "\n")
    cat("Root Mean Squared Error (RMSE):", rmse, "\n")
  } else {
    cat("No matching actual values found for the forecast dates.\n")
  }
  
  
  # Step 1: Convert DateTime column to Date format if necessary
  gemini_data_4 <- gemini_data_4 %>%
    mutate(Date = as.Date(Date))  # Convert to Date format for grouping
  
  # Step 2: Create daily summary by grouping by Date
  gemini_data_5 <- gemini_data_4 %>%
    group_by(Date) %>%
    summarize(
      Open = first(Open),  # Open price of the first hour of the day
      Close = last(Close),  # Close price of the last hour of the day
      High = max(High, na.rm = TRUE),  # Highest price of the day
      Low = min(Low, na.rm = TRUE),  # Lowest price of the day
      Volume = sum(Volume, na.rm = TRUE),  # Total volume for the day
      
    )
  
  # View the summarized data
  head(gemini_data_5)