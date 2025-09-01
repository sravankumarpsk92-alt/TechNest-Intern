setwd("C:/Users/dell/Desktop/DA Intern")
getwd()

#Data entry

data=read.csv("Retail Sales Analysis_utf.CSV", header=TRUE, sep=","); data

##OBJECTIVE-1: UNDERSTANDING AND SUMMARIZATION OF RAW RETAIL SALES DATA

summary(data)
str(data)

#Removing missing values

data=na.omit(data); data

##OBJECTIVE-2: IDENTIFYING SALES TRENDS, PATTERNS AND SEASONALITY USING GRAPHS

library(readxl)
library(dplyr)
library(ggplot2)
library(lubridate)

data.df = data %>%
  mutate(
    sale_date = as.Date(sale_date, format = "%m/%d/%Y"),  # This line fixes the error
    month = month(sale_date, label = TRUE),
    year = year(sale_date),
    day = day(sale_date),
    weekday = wday(sale_date, label = TRUE),
    date = sale_date); data.df

#Total sales over time (line plot)

ggplot(data.df, aes(x = date, y = total_sale)) +
  geom_point(color = "blue") +
  labs(title = "Daily Total Sales Over Time", x = "Date", y = "Total Sale") +
  theme_minimal() + 
  theme(plot.title = element_text(hjust = 0.5))

#Monthly trend (aggregated by month)

df.monthly = data.df %>%
  group_by(year, month) %>%
  summarise(monthly_sales = sum(total_sale), .groups = 'drop'); df.monthly

ggplot(df.monthly, aes(x = interaction(year, month), y = monthly_sales, group = 1)) +
  geom_line(color = "darkgreen") +
  labs(title = "Monthly Sales Trend", x = "Month-Year", y = "Sales") +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 90)) + 
  theme(plot.title = element_text(hjust = 0.5))

#Sales by weekday (seasonality by week)

ggplot(data.df, aes(x = weekday, y = total_sale)) +
  geom_boxplot(fill = "skyblue") +
  labs(title = "Sales Distribution by Weekday", x = "Day of Week", y = "Total Sale") +
  theme_minimal() +
  theme(plot.title = element_text(hjust = 0.5))

#Sales by category over time

ggplot(data.df, aes(x = date, y = total_sale, color = category)) +
  geom_line() +
  labs(title = "Sales Trends by Category", x = "Date", y = "Total Sale") +
  theme_minimal() +
  theme(plot.title = element_text(hjust = 0.5))

##OBJECTIVE-4: PRESENTING KPI's 

library(dplyr)
library(knitr)

# 1. Total Sales
total.sales = sum(data.df$total_sale); total.sales

# 2. Average Order Value (AOV)
avg.order.value =  mean(data.df$total_sale); avg.order.value

# 3. Revenue by Category (rbc)
rbc = data.df %>%
  group_by(category) %>%
  summarise(revenue = sum(total_sale), .groups = 'drop'); rbc

# Calculate KPIs per category
kpi = data.df %>%
  group_by(category) %>%
  summarise(
    `Total Sales` = sum(total_sale),
    `Avg Order Value` = mean(total_sale),
    `Number of Orders` = n(),
    .groups = 'drop')

kable(kpi, digits = 2, format = "markdown")




