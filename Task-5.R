setwd("C:/Users/dell/Desktop/DA Intern")
getwd()

#Data entry

data.df=read.csv("Retail Sales Analysis_utf.CSV"); data.df

data=na.omit(data.df); data

library(ggplot2)
library(dplyr)

##Q1: Retrieve all sales made on '2022-11-05'

# Convert sale_date to proper Date format

data$sale_date = as.Date(data$sale_date, format = "%m/%d/%Y")

q1.sales = subset(data, sale_date == as.Date("2022-11-05"));
q1.sales

ggplot(q1_sales, aes(x = category, y = total_sale, fill = category)) +
  geom_bar(stat = "identity") +
  labs(title = "Sales on 5 November 2022", y = "Total Sales", x = "Category") +
  theme(plot.title = element_text(hjust = 0.5))

##Q2: Retrieve all transactions where category = 'Clothing' 
#and quantity > 10 in Nov 2022

q2.sales = subset(data, 
                   category == "Clothing" & 
                   quantity > 10 & 
                   format(sale_date, "%Y-%m") == "2022-11");
q2.sales

#Checking max quantity in Nov 2022 for Clothing

max(subset(data, category == "Clothing" & format(sale_date, "%Y-%m") == "2022-11")$quantity, na.rm = TRUE)

##Q3: Calculate the total sales (total_sale) for each category

q3.totals = aggregate(total_sale ~ category, data = data, sum); 
q3.totals

ggplot(q3.totals, aes(x = category, y = total_sale, fill = category)) +
  geom_col() +
  labs(title = "Total Sales per Category", y = "Total Sales", x = "Category") +
  theme(plot.title = element_text(hjust = 0.5))

##Q4: Find the average age of customers who purchased items from the 'Beauty' category

q4.avg.age = mean(subset(data, category == "Beauty")$age, na.rm = TRUE);
q4.avg.age

##Q5: Retrieve all transactions where total_sale is greater than 1000

q5.sales = subset(data, total_sale > 1000);
q5.sales

ggplot(q5.sales, aes(x = category, y = total_sale, color = gender)) +
  geom_bar(stat = "identity") +
  labs(title = "Transactions with Total Sales more than 1000", y = "Total Sale", x = "Category") +
  theme(plot.title = element_text(hjust = 0.5))

##Q6: Find the total number of transactions (transaction_id) made by each gender in each category

q6.counts = aggregate(transactions_id ~ gender + category, data = data, length);
q6.counts

ggplot(q6.counts, aes(x = category, y = transactions_id, fill = gender)) +
  geom_col(position = "dodge") +
  labs(title = "Transactions by Gender in Each Category", y = "Number of Transactions") +
  theme(plot.title = element_text(hjust = 0.5))

##Q7: Calculate the average sale for each month and find the best-selling month in each year

# Extract year-month info
data$Year = format(data$sale_date, "%Y"); data$Year
data$Month = format(data$sale_date, "%m"); data$Month

#Average sale by Year-Month
q7.avg.monthly = aggregate(total_sale ~ Year + Month, data = data, mean); q7.avg.monthly

#Best-selling month in each year (based on average sale)
best.months = do.call(rbind, lapply(split(q7.avg.monthly, q7.avg.monthly$Year), function(df) {
  df[which.max(df$total_sale), ]}));
best.months

#Average monthly sale (line chart)
ggplot(q7.avg.monthly, aes(x = Month, y = total_sale, color = Year, group = Year)) +
  geom_line(size=1) +
  labs(title = "Average Monthly Sales per Year", y = "Avg Sale") +
  theme(plot.title = element_text(hjust = 0.5))

#Highlight best month per year (scatter overlay)
ggplot(best.months, aes(x = Month, y = total_sale, color = Year)) +
  geom_point(size=4) +
  labs(title = "Best-Selling Month Each Year", y = "Avg Sale") + 
  theme(plot.title = element_text(hjust = 0.5))

##Q8: Find the top 5 customers based on the highest total sales

top.customers = aggregate(total_sale ~ customer_id, data = data, sum); top.customers
q8.top.customers = top.customers[order(-top.customers$total_sale), ][1:5, ];
q8.top.customers

ggplot(q8.top.customers, aes(x = reorder(customer_id, total_sale), y = total_sale, fill = customer_id)) +
  geom_col() +
  coord_flip() +
  labs(title = "Top 5 Customers by Total Sales", x = "Customer ID", y = "Total Sales") +
  theme(plot.title = element_text(hjust = 0.5))


##Q9: Find the number of unique customers who purchased items from each category

q9.unique.customers = aggregate(customer_id ~ category, data = data, function(x) length(unique(x)));
q9.unique.customers

ggplot(q9.unique.customers, aes(x = category, y = customer_id, fill = category)) +
  geom_col() +
  labs(title = "Unique Customers by Category", y = "Unique Customers", x = "Category") +
  theme(plot.title = element_text(hjust = 0.5))

##Q10: Create each shift and count the number of orders (Morning <=12, Afternoon Between 12 & 17, Evening >17)

#Convert sale_time to proper time
data$sale_time = as.POSIXct(data$sale_time, format="%H:%M:%S"); data$sale_time

#Extract hour
data$Hour = as.numeric(format(data$sale_time, "%H")); data$Hour

#Define shifts
data$Shift = ifelse(data$Hour <= 12, "Morning",
                     ifelse(data$Hour <= 17, "Afternoon", "Evening"));
data$Shift

#Count orders per shift
q10.shift.counts = aggregate(transactions_id ~ Shift, data = data, length);
q10.shift.counts

ggplot(q10.shift.counts, aes(x = 2, y = transactions_id, fill = Shift)) +
  geom_bar(stat = "identity", width = 1) +
  coord_polar("y") +
  xlim(0.5, 2.5) +
  labs(title = "Orders by Shift") +
  theme_void() +
  theme(plot.title = element_text(hjust = 0.5))		#DONUT CHART

